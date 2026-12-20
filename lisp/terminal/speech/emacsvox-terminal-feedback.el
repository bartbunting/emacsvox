;;; emacsvox-terminal-feedback.el --- Retain terminal results for review  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop eat
;; URL: https://github.com/bartbunting/emacsvox

;; This file is part of Emacsvox.
;;
;; Emacsvox is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 2, or (at your option)
;; any later version.
;;
;; Emacsvox is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with Emacsvox.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Keep the latest redacted change and its interpretation even when speech
;; is muted.  Diagnostic records contain fixed reasons and numeric identities.

;;; Code:

(require 'emacsvox-preamble)
(require 'emacsvox-terminal-capture)
(require 'emacsvox-terminal-focus)
(eval-when-compile (require 'cl-lib))


(defvar-local emacsvox-eat--last-screen-diff nil
  "Most recent quiesced screen diff retained for explicit review.")

(defvar-local emacsvox-eat--last-changed-screen nil
  "Screen snapshot belonging to `emacsvox-eat--last-screen-diff'.")

(defvar-local emacsvox-eat--last-likely-focus nil
  "Latest bounded terminal focus object retained for explicit review.")

(defvar-local emacsvox-eat--last-decision nil
  "Fixed reason for the latest EAT speech decision, without terminal text.")

(defvar-local emacsvox-eat--last-status-text nil
  "Latest conservatively classified terminal status or progress row.")

(defvar-local emacsvox-eat--last-bell-at nil
  "Time at which EAT most recently delivered a terminal bell.")

(defvar-local emacsvox-eat--last-metadata-change nil
  "Latest bounded title or working-directory change retained for review.")

(defun emacsvox-eat--diagnose-output (decision reason)
  "Record content-free output DECISION and REASON when diagnostics are enabled.
These adapter decisions establish neither successful transport nor playback."
  ;; Collection can be ineligible on every alternate-screen refresh.
  ;; Preserve the last meaningful result across those routine checks.
  (unless (memq reason '(collection-ineligible no-ordinary-output))
    (setq emacsvox-eat--last-decision reason))
  (emacsvox-aural-diagnostic-log-event
   'eat-output-decision :decision decision :reason reason
   :terminal-id emacsvox-eat--terminal-id
   :generation emacsvox-eat--generation :update-serial emacsvox-eat--update-serial))

(defun emacsvox-eat--status-text-p (text)
  "Return non-nil when terminal TEXT has conservative status syntax."
  (let ((case-fold-search t))
    (or
     (string-match-p
      (concat
       "[0-9]+\\(?:\\.[0-9]+\\)?%"
       "\\|\\_<\\(?:progress\\|loading\\|downloading"
       "\\|uploading\\|processing\\|complete\\|completed"
       "\\|done\\|failed\\|error\\)\\_>")
      text)
     (string-match-p "\\`[[:space:]]*--.+--[[:space:]]*\\'" text))))

(defun emacsvox-eat--changed-cursor-row (diff snapshot)
  "Return the last changed main-screen row when it contains the cursor.
Exclude user input and screen changes.  The row may be new, so it
cannot establish a spoken status on its own."
  (when-let* (((plist-get diff :text-changed))
              ((not (or (plist-get diff :user-input) (plist-get diff :size-changed)
                        (plist-get diff :alternate-screen-changed)
                        (plist-get snapshot :alternate-screen))))
              (change (plist-get diff :row-change))
              (rows (plist-get change :new-rows))
              (cursor (plist-get snapshot :cursor-row))
              ((= (1+ cursor) (+ (plist-get change :start) (length rows)))))
    (car (last rows))))

(defun emacsvox-eat--status-row (diff snapshot)
  "Return a conservative automatic main-screen status from DIFF at SNAPSHOT."
  (when-let* ((change (plist-get diff :row-change))
              ((length= (plist-get change :old-rows) 1))
              ((length= (plist-get change :new-rows) 1))
              (row (emacsvox-eat--changed-cursor-row diff snapshot))
              ((emacsvox-eat--status-text-p row)))
    row))

(defun emacsvox-eat--application-status-row (diff snapshot)
  "Return a styled bottom-row application status retained for review.
Unlike `emacsvox-eat--status-row', this never authorizes automatic speech."
  (when (and (plist-get diff :text-changed)
             (not (plist-get diff :size-changed))
             (not (plist-get diff :alternate-screen-changed))
             (plist-get snapshot :alternate-screen))
    (when-let* ((change (plist-get diff :row-change))
                (old-rows (plist-get change :old-rows))
                (new-rows (plist-get change :new-rows))
                ((= (length old-rows) 1))
                ((= (length new-rows) 1))
                (row-index (plist-get change :start))
                ((= row-index (1- (length (plist-get snapshot :rows)))))
                ((not (equal row-index (plist-get snapshot :cursor-row))))
                (row (car new-rows))
                ((emacsvox-eat--status-text-p row))
                ((seq-some
                  (lambda (region)
                    (<= (plist-get region :row-start)
                        row-index
                        (plist-get region :row-end)))
                  (emacsvox-eat--highlight-regions snapshot))))
      row)))

(defun emacsvox-eat--retained-status-row (diff snapshot)
  "Return a conservative status from DIFF at SNAPSHOT for explicit review."
  (or (emacsvox-eat--status-row diff snapshot)
      (emacsvox-eat--application-status-row diff snapshot)))

(defun emacsvox-eat--prompt-status-text (status)
  "Return a content-free description of EAT prompt STATUS."
  (pcase status
    ('running "Shell command running")
    ('success "Shell command succeeded")
    ('failure "Shell command failed")))

(defun emacsvox-eat--metadata-change (diff snapshot)
  "Return bounded changed terminal metadata from DIFF and SNAPSHOT."
  (when (or (plist-get diff :title-changed)
            (plist-get diff :cwd-changed))
    (list
     :generation (plist-get snapshot :generation)
     :observed-at (float-time)
     :title-changed (not (null (plist-get diff :title-changed)))
     :title (plist-get snapshot :title)
     :cwd-changed (not (null (plist-get diff :cwd-changed)))
     :cwd (plist-get snapshot :cwd))))

(defun emacsvox-eat--retain-metadata-change (diff snapshot)
  "Retain bounded terminal metadata changed in DIFF at SNAPSHOT."
  (when-let* ((change (emacsvox-eat--metadata-change diff snapshot)))
    (setq emacsvox-eat--last-metadata-change change)))

(defun emacsvox-eat--forget-feedback (boundary)
  "Forget review data invalidated by BOUNDARY.
A new key supersedes the decision alone.  A reader switch clears its
status and focus.  Keep the reason for a change of pane or screen."
  (unless (memq boundary '(pane screen))
    (setq emacsvox-eat--last-decision nil))
  (unless (eq boundary 'input)
    (setq emacsvox-eat--last-likely-focus nil
          emacsvox-eat--last-status-text nil))
  (when (memq boundary '(pane screen protected process))
    (setq emacsvox-eat--last-screen-diff nil
          emacsvox-eat--last-changed-screen nil))
  (when (memq boundary '(protected process)) (setq emacsvox-eat--last-metadata-change nil))
  (when (eq boundary 'process) (setq emacsvox-eat--last-bell-at nil)))

(defun emacsvox-eat--retain-status (text)
  "Keep a confirmed status or pending question TEXT available for review."
  (setq emacsvox-eat--last-status-text text))

(defun emacsvox-eat--retain-bell ()
  "Record the observed bell independently of its presentation."
  (setq emacsvox-eat--last-bell-at (float-time)))

(defun emacsvox-eat--retain-focus (diff focus)
  "Keep FOCUS and the matching terminal change in DIFF consistent."
  (setq emacsvox-eat--last-likely-focus focus)
  (setf (plist-get diff :likely-focus) focus))

(defun emacsvox-eat--remember-screen-change (diff snapshot)
  "Retain terminal DIFF ending at SNAPSHOT for explicit review."
  (setq emacsvox-eat--last-screen-diff diff
        emacsvox-eat--last-changed-screen snapshot)
  (if-let* ((focus (plist-get diff :likely-focus)))
      (setq emacsvox-eat--last-likely-focus focus)
    (when (or (plist-get diff :text-changed)
              (plist-get diff :style-changed)
              (plist-get diff :cursor-moved)
              (plist-get diff :size-changed)
              (plist-get diff :alternate-screen-changed)
              (plist-get diff :generation-changed))
      (setq emacsvox-eat--last-likely-focus nil)))
  (emacsvox-eat--retain-metadata-change diff snapshot)
  (cond
   ((not (eq emacsvox-eat-application-profile 'terminal)) nil)
   ((plist-get diff :prompt-status-changed)
    (setq emacsvox-eat--last-status-text
          (emacsvox-eat--prompt-status-text
           (plist-get diff :new-prompt-status))))
   (t
    (when-let* ((status (emacsvox-eat--retained-status-row diff snapshot)))
      (setq emacsvox-eat--last-status-text status)))))

(defun emacsvox-eat--retire-stale-focus ()
  "Forget focus if the screen changed without a foreground presentation."
  (when (and emacsvox-eat--last-likely-focus
             (cl-some (lambda (key)
                        (not (equal (plist-get emacsvox-eat--last-changed-screen key)
                                    (plist-get emacsvox-eat--screen-snapshot key))))
                      '(:cursor-offset :size :text :styles :display-beginning)))
    (setq emacsvox-eat--last-likely-focus nil)
    t))

(provide 'emacsvox-terminal-feedback)
;;; emacsvox-terminal-feedback.el ends here

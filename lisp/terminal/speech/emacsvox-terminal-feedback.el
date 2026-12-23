;;; emacsvox-terminal-feedback.el --- Retain terminal results for review  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Bart Bunting
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Bart Bunting <bart@ursys.com.au>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, Audio Desktop, terminals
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
(require 'emacsvox-terminal-recording)
(eval-when-compile (require 'cl-lib))


(defvar-local emacsvox-terminal--last-screen-diff nil
  "Most recent quiesced screen diff retained for explicit review.")

(defvar-local emacsvox-terminal--last-changed-screen nil
  "Screen snapshot belonging to `emacsvox-terminal--last-screen-diff'.")

(defvar-local emacsvox-terminal--last-likely-focus nil
  "Latest bounded terminal focus object retained for explicit review.")

(defvar-local emacsvox-terminal--last-focus-presentation-identity nil
  "Identity of the retained focus last selected for speech.")

(defvar-local emacsvox-terminal--last-decision nil
  "Latest reason, optionally paired with an interruption or local edit result.
Keep only categories.  The next input or decision retires both together.")

(defvar-local emacsvox-terminal--last-status-text nil
  "Latest conservatively classified terminal status or progress row.")

(defvar-local emacsvox-terminal--last-bell-at nil
  "Time at which the adapter last reported a terminal bell.")

(defvar-local emacsvox-terminal--last-metadata-change nil
  "Latest bounded title or working-directory change retained for review.")

(defun emacsvox-terminal--decision-reason ()
  "Return the fixed reason for the last meaningful speech decision."
  (or (car-safe emacsvox-terminal--last-decision) emacsvox-terminal--last-decision))

(defun emacsvox-terminal--decision-interruption ()
  "Return the last decision's (CAUSE . SUBJECT) symbols, if any."
  (let ((detail (cdr-safe emacsvox-terminal--last-decision)))
    (when (consp detail) detail)))

(defun emacsvox-terminal--line-result ()
  "Return the last local edit category until another decision supersedes it."
  (when (eq (car-safe emacsvox-terminal--last-decision) 'line-edit)
    (cdr emacsvox-terminal--last-decision)))

(defun emacsvox-terminal--remember-line-result (result)
  "Keep only a known line editing RESULT for review.
A nil result clears a prior local edit and leaves program decisions alone."
  (cond ((memq result '(deleted-character deleted-text history empty-history
                        completed unchanged no-match completion corfu indent miss-indent retry failed))
         (setq emacsvox-terminal--last-decision (cons 'line-edit result)))
        ((emacsvox-terminal--line-result) (setq emacsvox-terminal--last-decision nil))))

(defun emacsvox-terminal--diagnose-output (decision reason &optional interruption)
  "Record content-free output DECISION and REASON when diagnostics are enabled.
Keep optional INTERRUPTION with the reason for explicit review only.
These adapter decisions establish neither successful transport nor playback."
  ;; Collection can be ineligible on every alternate-screen refresh.
  ;; Preserve the last meaningful result across those routine checks.
  (unless (memq reason '(collection-ineligible no-ordinary-output))
    (setq emacsvox-terminal--last-decision
          (if interruption (cons reason interruption) reason)))
  (when emacsvox-terminal--recording
    (emacsvox-terminal--record-event 'decision decision reason interruption))
  (emacsvox-aural-diagnostic-log-event
   'terminal-output-decision :decision decision :reason reason
   :terminal-id emacsvox-terminal--id
   :generation emacsvox-terminal--generation :update-serial emacsvox-terminal--update-serial))

(defun emacsvox-terminal--status-text-p (text)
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

(defun emacsvox-terminal--changed-cursor-row (diff snapshot)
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

(defun emacsvox-terminal--status-row (diff snapshot)
  "Return a conservative automatic main-screen status from DIFF at SNAPSHOT."
  (when-let* ((change (plist-get diff :row-change))
              ((length= (plist-get change :old-rows) 1))
              ((length= (plist-get change :new-rows) 1))
              (row (emacsvox-terminal--changed-cursor-row diff snapshot))
              ((emacsvox-terminal--status-text-p row)))
    row))

(defun emacsvox-terminal--application-status-row (diff snapshot)
  "Return a styled bottom-row application status retained for review.
Unlike `emacsvox-terminal--status-row', this never authorizes automatic speech."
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
                ((emacsvox-terminal--status-text-p row))
                ((seq-some
                  (lambda (region)
                    (<= (plist-get region :row-start)
                        row-index
                        (plist-get region :row-end)))
                  (emacsvox-terminal--highlight-regions snapshot))))
      row)))

(defun emacsvox-terminal--retained-status-row (diff snapshot)
  "Return a conservative status from DIFF at SNAPSHOT for explicit review."
  (or (emacsvox-terminal--status-row diff snapshot)
      (emacsvox-terminal--application-status-row diff snapshot)))

(defun emacsvox-terminal--metadata-change (diff snapshot)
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

(defun emacsvox-terminal--retain-metadata-change (diff snapshot)
  "Retain bounded terminal metadata changed in DIFF at SNAPSHOT."
  (when-let* ((change (emacsvox-terminal--metadata-change diff snapshot)))
    (setq emacsvox-terminal--last-metadata-change change)))

(defun emacsvox-terminal--retained-focus ()
  "Return the current focus for review, even when automatic speech is muted."
  emacsvox-terminal--last-likely-focus)

(defun emacsvox-terminal--retain-focus (focus &optional diff)
  "Keep FOCUS for review and release the previous identity when it changes.
A reader can supply DIFF to add a focus discovered after the screen change."
  (setq emacsvox-terminal--last-likely-focus focus)
  (unless (equal (plist-get focus :identity) emacsvox-terminal--last-focus-presentation-identity)
    (setq emacsvox-terminal--last-focus-presentation-identity nil))
  (when diff (setf (plist-get diff :likely-focus) focus)))

(defun emacsvox-terminal--claim-focus (&optional repeat)
  "Return the retained focus once if eligible, allowing an explicit REPEAT."
  (when-let* ((focus emacsvox-terminal--last-likely-focus)
              ((emacsvox-terminal--automatic-focus-p focus))
              (identity (plist-get focus :identity))
              ((or repeat (not (equal identity emacsvox-terminal--last-focus-presentation-identity)))))
    (setq emacsvox-terminal--last-focus-presentation-identity identity)
    focus))

(defun emacsvox-terminal--forget-feedback (expired)
  "Remove the EXPIRED parts of terminal review history."
  (when (memq 'decision expired) (setq emacsvox-terminal--last-decision nil))
  (when (memq 'focus expired)
    (emacsvox-terminal--retain-focus nil)
    (setq emacsvox-terminal--last-status-text nil))
  (when (memq 'change expired)
    (setq emacsvox-terminal--last-screen-diff nil
          emacsvox-terminal--last-changed-screen nil))
  (when (memq 'metadata expired) (setq emacsvox-terminal--last-metadata-change nil))
  (when (memq 'bell expired) (setq emacsvox-terminal--last-bell-at nil)))

(defun emacsvox-terminal--retain-status (text)
  "Keep a confirmed status or pending question TEXT available for review."
  (setq emacsvox-terminal--last-status-text text))

(defun emacsvox-terminal--retain-bell ()
  "Record the observed bell independently of its presentation."
  (setq emacsvox-terminal--last-bell-at (float-time)))

(defun emacsvox-terminal--remember-screen-change (diff snapshot)
  "Retain terminal DIFF ending at SNAPSHOT for explicit review."
  (setq emacsvox-terminal--last-screen-diff diff
        emacsvox-terminal--last-changed-screen snapshot)
  (when (or (plist-get diff :likely-focus)
            (plist-get diff :text-changed)
            (plist-get diff :style-changed)
            (plist-get diff :cursor-moved)
            (plist-get diff :size-changed)
            (plist-get diff :alternate-screen-changed)
            (plist-get diff :generation-changed))
    (emacsvox-terminal--retain-focus (plist-get diff :likely-focus)))
  (emacsvox-terminal--retain-metadata-change diff snapshot)
  (cond
   ((not (eq emacsvox-terminal-application-profile 'terminal)) nil)
   ((plist-get diff :prompt-status-changed)
    (setq emacsvox-terminal--last-status-text
          (emacsvox-terminal--prompt-status-text
           (plist-get diff :new-prompt-status))))
   (t
    (when-let* ((status (emacsvox-terminal--retained-status-row diff snapshot)))
      (setq emacsvox-terminal--last-status-text status)))))

(defun emacsvox-terminal--discard-stale-focus ()
  "Forget focus if the screen changed without a foreground presentation."
  (when (and emacsvox-terminal--last-likely-focus
             (cl-some (lambda (key)
                        (not (equal (plist-get emacsvox-terminal--last-changed-screen key)
                                    (plist-get emacsvox-terminal--screen-snapshot key))))
                      '(:cursor-offset :size :text :styles :display-beginning)))
    (emacsvox-terminal--retain-focus nil)))

(provide 'emacsvox-terminal-feedback)
;;; emacsvox-terminal-feedback.el ends here

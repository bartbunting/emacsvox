;;; emacsvox-terminal-deletion.el --- Verify terminal deletions  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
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

;; Associate a delivered edit with the removal visible at the cursor.
;; If the edit cannot be confirmed, keep any feedback content-free.

;;; Code:

(require 'emacsvox-terminal-keys)
(require 'emacsvox-terminal-editing)
(require 'emacsvox-terminal-presentation)
(eval-when-compile (require 'cl-lib))

(defvar-local emacsvox-terminal--deletion-intent nil
  "Observed main-screen deletion awaiting its rendered terminal result.")

(defvar-local emacsvox-terminal--deletion-serial 0
  "Monotonic identity for terminal deletion transactions in this buffer.")

(defun emacsvox-terminal--cancel-deletion ()
  "Cancel and forget the current observed terminal deletion."
  (emacsvox-terminal--disarm 'emacsvox-terminal--deletion-timer)
  (setq emacsvox-terminal--deletion-intent nil))

(defun emacsvox-terminal--deletion-intent-current-p (intent)
  "Return non-nil when observed terminal deletion INTENT is current."
  (when intent
    (let ((generation (plist-get intent :generation))
          (deadline (plist-get intent :deadline)))
      (and (integerp generation)
           (= generation emacsvox-terminal--generation)
           (numberp deadline)
           (<= (float-time) deadline)))))

(defun emacsvox-terminal--current-deletion-intent ()
  "Return the current terminal deletion intent, cueing stale ambiguity."
  (if (emacsvox-terminal--deletion-intent-current-p
       emacsvox-terminal--deletion-intent)
      emacsvox-terminal--deletion-intent
    (emacsvox-terminal--resolve-deletion-as-cue)
    nil))

(defun emacsvox-terminal--present-deletion-cue ()
  "Present an action-only cue for an ambiguous terminal deletion."
  (emacsvox-aural-submit-actions
   :facts
   (append
    (emacsvox-terminal--facts
     'command-input 'object-changed nil
     '(:command-input-origin current))
    '(:edit-operation deletion))
   :module 'eat
   :occasion 'edit
   :delivery-policy 'replaceable
   :replacement-key
   (emacsvox-terminal--delivery-key 'deletion)))

(defun emacsvox-terminal--deletion-cue-allowed-p (intent)
  "Return non-nil when INTENT warrants a cue without a visible removal.
Shell editing shortcuts can signal end of input or an application command."
  (and (not (plist-get (plist-get intent :screen) :alternate-screen))
       (not (memq (plist-get intent :action) '(backward-kill delete-or-eof)))))

(defun emacsvox-terminal--resolve-deletion-as-cue ()
  "Resolve a transported deletion as a cue, or clear it when ineligible."
  (when-let* ((intent emacsvox-terminal--deletion-intent))
    (let ((present-p
           (and (plist-get intent :transported)
                (emacsvox-terminal--deletion-cue-allowed-p intent)
                (emacsvox-terminal--raw-input-feedback-eligible-p))))
      (emacsvox-terminal--cancel-deletion)
      (when present-p (emacsvox-terminal--present-deletion-cue)))))

(defun emacsvox-terminal--begin-deletion (action count &optional prefix)
  "Begin an observed terminal deletion for ACTION repeated COUNT times.
Return its serial, or nil during a multiplexer PREFIX or unsafe input."
  (when (and (memq action emacsvox-terminal--deletion-actions)
             (not (plist-get emacsvox-terminal--screen-snapshot :activity))
             (not (or prefix (plist-get emacsvox-terminal--screen-snapshot :mux-control)))
             (eq emacsvox-eat-application-profile 'terminal)
             (emacsvox-terminal--raw-input-feedback-eligible-p))
    (when-let* ((screen (ignore-errors (emacsvox-terminal--capture-view))))
      (let* ((now (float-time))
             (old (emacsvox-terminal--current-deletion-intent))
             (merge-p (and old (eq action (plist-get old :action))))
             (normalized-count
              (if (integerp count) (max 1 (abs count)) 1)))
        (unless merge-p (emacsvox-terminal--resolve-deletion-as-cue))
        (emacsvox-terminal--disarm 'emacsvox-terminal--deletion-timer)
        (setq emacsvox-terminal--deletion-serial
              (1+ emacsvox-terminal--deletion-serial)
              emacsvox-terminal--deletion-intent
              (list
               :generation emacsvox-terminal--generation
               :serial emacsvox-terminal--deletion-serial
               :action action
               :count
               (+ normalized-count
                  (if merge-p (or (plist-get old :count) 1) 0))
               :started-at (if merge-p (plist-get old :started-at) now)
               :deadline (+ now emacsvox-terminal--deletion-timeout)
               :screen (if merge-p (plist-get old :screen) screen)
               :wrap-start (if merge-p (plist-get old :wrap-start)
                             (when (memq action '(backspace backward-kill))
                               (emacsvox-terminal--wrapped-row-limit screen)))
               :transported nil))
        emacsvox-terminal--deletion-serial))))

(defun emacsvox-terminal--expire-deletion (buffer generation serial)
  "Expire BUFFER's observed deletion identified by GENERATION and SERIAL."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (and emacsvox-terminal--deletion-intent
                 (= generation emacsvox-terminal--generation)
                 (= serial (plist-get emacsvox-terminal--deletion-intent :serial)))
        (emacsvox-terminal--resolve-deletion-as-cue)))))

(defun emacsvox-terminal--commit-deletion (serial)
  "Mark observed terminal deletion SERIAL as transported and arm its timer."
  (when (and serial emacsvox-terminal--deletion-intent
             (= serial (plist-get emacsvox-terminal--deletion-intent :serial)))
    (setq emacsvox-terminal--deletion-intent
          (plist-put emacsvox-terminal--deletion-intent :transported t))
    (emacsvox-terminal--arm 'emacsvox-terminal--deletion-timer
          (max 0.0 (- (plist-get emacsvox-terminal--deletion-intent :deadline) (float-time)))
          #'emacsvox-terminal--cancel-deletion #'emacsvox-terminal--expire-deletion
          (current-buffer) emacsvox-terminal--generation serial)))

(defun emacsvox-terminal--snapshot-row-local-cursor (snapshot row)
  "Return SNAPSHOT's logical cursor offset relative to ROW, or nil."
  (when-let* ((offset (plist-get snapshot :cursor-offset))
              ((integerp offset))
              (cursor-row (plist-get snapshot :cursor-row))
              ((integerp cursor-row))
              ((<= row cursor-row))
              (start (emacsvox-terminal--snapshot-row-start snapshot row)))
    ;; A pending wrap leaves the displayed cursor on the last character.
    (+ (- offset start) (if (plist-get snapshot :cursor-past-margin) 1 0))))

(defun emacsvox-terminal--rows-equal-except-p (old-rows new-rows first last &optional area)
  "Check OLD-ROWS against NEW-ROWS outside FIRST to LAST within AREA."
  (and (= (length old-rows) (length new-rows))
       (cl-loop
        for old in old-rows
        for new in new-rows
        for index from 0
        always (or (<= first index last) (equal old new)
                   (and area (or (< index (plist-get area :top))
                                 (>= index (plist-get area :bottom))))))))

(defun emacsvox-terminal--edit-rows (rows first last)
  "Keep screen offsets intact in ROWS from FIRST through LAST."
  (if (= first last) (nth first rows)
    (string-join (seq-subseq rows first (1+ last)) "\n")))

(defun emacsvox-terminal--observed-deleted-text (intent snapshot)
  "Return text unambiguously deleted between INTENT and rendered SNAPSHOT.
A backward edit may span confirmed wraps.  Ignore right-side blank
padding and a known outer status row.  Require other rows to match."
  (when-let* ((old (plist-get intent :screen))
              ((equal (plist-get old :generation)
                      (plist-get snapshot :generation)))
              ((eq (plist-get old :alternate-screen)
                   (plist-get snapshot :alternate-screen)))
              ((or (not (plist-get snapshot :alternate-screen))
                   (and (emacsvox-terminal--alternate-editing-p)
                        (equal (plist-get old :size) (plist-get snapshot :size)))))
              (last (plist-get old :cursor-row))
              (row (plist-get snapshot :cursor-row))
              ((integerp last)) ((integerp row))
              ((or (= row last)
                   (and (memq (plist-get intent :action) '(backspace backward-kill))
                        (<= (or (plist-get intent :wrap-start) last) row last)
                        (equal (plist-get old :size) (plist-get snapshot :size))
                        (equal (plist-get old :display-beginning)
                               (plist-get snapshot :display-beginning)))))
              (old-rows (plist-get old :rows))
              (new-rows (plist-get snapshot :rows))
              ((<= 0 row last (1- (length old-rows))))
              ((emacsvox-terminal--rows-equal-except-p
                old-rows new-rows row last (emacsvox-terminal--shared-edit-area old snapshot)))
              (old-row (emacsvox-terminal--edit-rows old-rows row last))
              (new-row (emacsvox-terminal--edit-rows new-rows row last))
              ((not (equal old-row new-row)))
              (old-cursor
               (emacsvox-terminal--snapshot-row-local-cursor old row))
              (new-cursor
               (emacsvox-terminal--snapshot-row-local-cursor snapshot row))
              (row-start (emacsvox-terminal--snapshot-row-start old row)))
    (pcase (plist-get intent :action)
      ((or 'backspace 'backward-kill)
       (when (and (< new-cursor old-cursor)
                  (<= 0 new-cursor old-cursor (length old-row)))
         (let* ((candidate
                 (string-replace "\n" "" (substring old-row new-cursor old-cursor)))
                (expected
                 (concat
                  (substring old-row 0 new-cursor)
                  (substring old-row old-cursor))))
           (when (and
                  (not (string-empty-p candidate))
                  (equal (string-trim-right expected)
                         (string-trim-right new-row))
                  (not
                   (emacsvox-terminal--snapshot-range-concealed-p
                    old (+ row-start new-cursor) (+ row-start old-cursor))))
             candidate))))
      ((or 'delete 'kill 'delete-or-eof)
       (when (and (= new-cursor old-cursor)
                  (<= 0 old-cursor (length old-row)))
         ;; A longest common prefix can pass the cursor when neighbouring
         ;; characters match.  Verify the entire edit at the observed cursor.
         (when-let* ((before (string-trim-right old-row))
                     ((<= old-cursor (length new-row)))
                     (after (concat (substring new-row 0 new-cursor)
                                    (string-trim-right (substring new-row new-cursor))))
                     (removed (- (length before) (length after)))
                     ((> removed 0))
                     ((or (not (eq (plist-get intent :action) 'delete-or-eof))
                          (<= removed (plist-get intent :count))))
                     (end (+ old-cursor removed))
                     ((equal after (concat (substring before 0 old-cursor)
                                           (substring before end))))
                     ((not (emacsvox-terminal--snapshot-range-concealed-p
                            old (+ row-start old-cursor) (+ row-start end)))))
           (substring before old-cursor end)))))))

(defun emacsvox-terminal--present-removed-text (text intent)
  "Present verified deletion of TEXT for INTENT using ordinary edit feedback."
  (if (length= text 1)
      (emacsvox-terminal--speak-deleted-character (aref text 0))
    (emacsvox-terminal--submit
     (emacsvox-terminal--deleted-text-content text intent)
     (emacsvox-terminal--facts 'command-input 'object-changed nil
             '(:command-input-origin current :edit-operation deletion))
     'edit nil 'replaceable (emacsvox-terminal--delivery-key 'deletion))))

(defun emacsvox-terminal--deletion-response (intent snapshot)
  "Resolve INTENT against SNAPSHOT, falling through on an unconfirmed edit."
  (when (and (emacsvox-terminal--deletion-intent-current-p intent)
             (plist-get intent :transported)
             (not (emacsvox-terminal--status-refresh-p (plist-get intent :screen) snapshot)))
    (let ((text (emacsvox-terminal--observed-deleted-text intent snapshot)))
      (emacsvox-terminal--cancel-deletion)
      (cond
       (text (list 'removed 'deletion (cons text intent)))
       ((emacsvox-terminal--deletion-cue-allowed-p intent) '(deletion-cue deletion))))))

(provide 'emacsvox-terminal-deletion)
;;; emacsvox-terminal-deletion.el ends here

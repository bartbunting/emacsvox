;;; emacsvox-eat-deletion.el --- Verify terminal deletions  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, Audio Desktop, eat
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

(require 'emacsvox-eat-editing)
(eval-when-compile (require 'cl-lib))
(defvar emacsvox-eat-application-profile)

(defvar-local emacsvox-eat--deletion-intent nil
  "Observed main-screen deletion awaiting its rendered terminal result.")

(defvar-local emacsvox-eat--deletion-timer nil
  "Timer that resolves an unobserved terminal deletion with a cue.")

(defvar-local emacsvox-eat--deletion-serial 0
  "Monotonic identity for terminal deletion transactions in this buffer.")

(defconst emacsvox-eat--maximum-deletion-characters 32
  "Maximum characters spoken from one observed deletion burst.")

(defun emacsvox-eat--cancel-deletion ()
  "Cancel and forget the current observed terminal deletion."
  (when (timerp emacsvox-eat--deletion-timer)
    (cancel-timer emacsvox-eat--deletion-timer))
  (setq emacsvox-eat--deletion-intent nil
        emacsvox-eat--deletion-timer nil))

(defun emacsvox-eat--deletion-intent-current-p (intent)
  "Return non-nil when observed terminal deletion INTENT is current."
  (when intent
    (let ((generation (plist-get intent :generation))
          (deadline (plist-get intent :deadline)))
      (and (integerp generation)
           (= generation emacsvox-eat--generation)
           (numberp deadline)
           (<= (float-time) deadline)))))

(defun emacsvox-eat--current-deletion-intent ()
  "Return the current terminal deletion intent, cueing stale ambiguity."
  (if (emacsvox-eat--deletion-intent-current-p
       emacsvox-eat--deletion-intent)
      emacsvox-eat--deletion-intent
    (emacsvox-eat--resolve-deletion-as-cue)
    nil))

(defun emacsvox-eat--present-deletion-cue ()
  "Present an action-only cue for an ambiguous terminal deletion."
  (emacsvox-aural-submit-actions
   :facts
   (append
    (emacsvox-eat--facts
     'command-input 'object-changed nil
     '(:command-input-origin current))
    '(:edit-operation deletion))
   :module 'eat
   :occasion 'edit
   :delivery-policy 'replaceable
   :replacement-key
   (emacsvox-eat--terminal-delivery-key 'deletion)))

(defun emacsvox-eat--deletion-cue-allowed-p (intent)
  "Return non-nil when INTENT warrants a cue without a visible removal.
Shell editing shortcuts can signal end of input or an application command."
  (and (not (plist-get (plist-get intent :screen) :alternate-screen))
       (not (memq (plist-get intent :action) '(backward-kill delete-or-eof)))))

(defun emacsvox-eat--resolve-deletion-as-cue ()
  "Resolve a transported deletion as a cue, or clear it when ineligible."
  (when-let* ((intent emacsvox-eat--deletion-intent))
    (let ((present-p
           (and (plist-get intent :transported)
                (emacsvox-eat--deletion-cue-allowed-p intent)
                (emacsvox-eat--raw-input-feedback-eligible-p))))
      (emacsvox-eat--cancel-deletion)
      (when present-p (emacsvox-eat--present-deletion-cue)))))

(defun emacsvox-eat--begin-deletion (action count &optional prefix)
  "Begin an observed terminal deletion for ACTION repeated COUNT times.
Return its serial, or nil during a multiplexer PREFIX or unsafe input."
  (when (and (memq action emacsvox-eat--deletion-actions)
             (not (plist-get emacsvox-eat--screen-snapshot :activity))
             (not (or prefix (plist-get emacsvox-eat--screen-snapshot :mux-control)))
             (not (eq emacsvox-eat-application-profile 'vim))
             (emacsvox-eat--raw-input-feedback-eligible-p))
    (when-let* ((screen (ignore-errors (emacsvox-eat--capture-view))))
      (let* ((now (float-time))
             (old (emacsvox-eat--current-deletion-intent))
             (merge-p (and old (eq action (plist-get old :action))))
             (normalized-count
              (if (integerp count) (max 1 (abs count)) 1)))
        (unless merge-p (emacsvox-eat--resolve-deletion-as-cue))
        (when (timerp emacsvox-eat--deletion-timer)
          (cancel-timer emacsvox-eat--deletion-timer))
        (setq emacsvox-eat--deletion-timer nil
              emacsvox-eat--deletion-serial
              (1+ emacsvox-eat--deletion-serial)
              emacsvox-eat--deletion-intent
              (list
               :generation emacsvox-eat--generation
               :serial emacsvox-eat--deletion-serial
               :action action
               :count
               (+ normalized-count
                  (if merge-p (or (plist-get old :count) 1) 0))
               :started-at (if merge-p (plist-get old :started-at) now)
               :deadline (+ now emacsvox-eat--deletion-timeout)
               :screen (if merge-p (plist-get old :screen) screen)
               :wrap-start (if merge-p (plist-get old :wrap-start)
                             (when (memq action '(backspace backward-kill))
                               (emacsvox-eat--wrapped-row-limit screen)))
               :transported nil))
        emacsvox-eat--deletion-serial))))

(defun emacsvox-eat--expire-deletion (buffer generation serial)
  "Expire BUFFER's observed deletion identified by GENERATION and SERIAL."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (and emacsvox-eat--deletion-intent
                 (= generation emacsvox-eat--generation)
                 (= serial (plist-get emacsvox-eat--deletion-intent :serial)))
        (emacsvox-eat--resolve-deletion-as-cue)))))

(defun emacsvox-eat--commit-deletion (serial)
  "Mark observed terminal deletion SERIAL as transported and arm its timer."
  (when (and serial emacsvox-eat--deletion-intent
             (= serial (plist-get emacsvox-eat--deletion-intent :serial)))
    (setq emacsvox-eat--deletion-intent
          (plist-put emacsvox-eat--deletion-intent :transported t))
    (when (timerp emacsvox-eat--deletion-timer)
      (cancel-timer emacsvox-eat--deletion-timer))
    (setq emacsvox-eat--deletion-timer
          (run-at-time
           (max
            0.0
            (- (plist-get emacsvox-eat--deletion-intent :deadline)
               (float-time)))
           nil #'emacsvox-eat--expire-deletion
           (current-buffer) emacsvox-eat--generation serial))))

(defun emacsvox-eat--snapshot-row-local-cursor (snapshot row)
  "Return SNAPSHOT's logical cursor offset relative to ROW, or nil."
  (when-let* ((offset (plist-get snapshot :cursor-offset))
              ((integerp offset))
              (cursor-row (plist-get snapshot :cursor-row))
              ((integerp cursor-row))
              ((<= row cursor-row))
              (start (emacsvox-eat--snapshot-row-start snapshot row)))
    ;; A pending wrap leaves the displayed cursor on the last character.
    (+ (- offset start) (if (plist-get snapshot :cursor-past-margin) 1 0))))

(defun emacsvox-eat--rows-equal-except-p (old-rows new-rows first last &optional area)
  "Check OLD-ROWS against NEW-ROWS outside FIRST to LAST within AREA."
  (and (= (length old-rows) (length new-rows))
       (cl-loop
        for old in old-rows
        for new in new-rows
        for index from 0
        always (or (<= first index last) (equal old new)
                   (and area (or (< index (plist-get area :top))
                                 (>= index (plist-get area :bottom))))))))

(defun emacsvox-eat--edit-rows (rows first last)
  "Keep screen offsets intact in ROWS from FIRST through LAST."
  (if (= first last) (nth first rows)
    (string-join (seq-subseq rows first (1+ last)) "\n")))

(defun emacsvox-eat--observed-deleted-text (intent snapshot)
  "Return text unambiguously deleted between INTENT and rendered SNAPSHOT.
A backward edit may span confirmed wraps.  Ignore right-side blank
padding and a known outer status row.  Require other rows to match."
  (when-let* ((old (plist-get intent :screen))
              ((equal (plist-get old :generation)
                      (plist-get snapshot :generation)))
              ((eq (plist-get old :alternate-screen)
                   (plist-get snapshot :alternate-screen)))
              ((or (not (plist-get snapshot :alternate-screen))
                   (and (emacsvox-eat--alternate-editing-p)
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
              ((emacsvox-eat--rows-equal-except-p
                old-rows new-rows row last (emacsvox-eat--shared-edit-area old snapshot)))
              (old-row (emacsvox-eat--edit-rows old-rows row last))
              (new-row (emacsvox-eat--edit-rows new-rows row last))
              ((not (equal old-row new-row)))
              (old-cursor
               (emacsvox-eat--snapshot-row-local-cursor old row))
              (new-cursor
               (emacsvox-eat--snapshot-row-local-cursor snapshot row))
              (row-start (emacsvox-eat--snapshot-row-start old row)))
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
                   (emacsvox-eat--snapshot-range-concealed-p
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
                     ((not (emacsvox-eat--snapshot-range-concealed-p
                            old (+ row-start old-cursor) (+ row-start end)))))
           (substring before old-cursor end)))))))

(defun emacsvox-eat--deleted-character-name (character)
  "Return a nonempty spoken name for deleted CHARACTER."
  (let ((name (and character (tts-char-to-speech character))))
    (if (and name (not (string-empty-p (string-trim name))))
        (string-trim name)
      (char-to-string character))))

(defun emacsvox-eat--deleted-text-content (text intent)
  "Return bounded spoken deletion TEXT described by INTENT."
  (let* ((length (length text))
         (limit (min length emacsvox-eat--maximum-deletion-characters))
         (additional (- length limit))
         (count (or (plist-get intent :count) 1))
         (action (plist-get intent :action))
         (bounded
          (if (eq action 'backspace)
              (substring text (- length limit))
            (substring text 0 limit)))
         (content
          (cond
           ((and (> count 1) (memq action '(backspace delete)))
            (let ((characters (string-to-list bounded)))
              (when (eq action 'backspace)
                (setq characters (nreverse characters)))
              (mapconcat
               (lambda (char)
                 (if (emacsvox-is-alpha-p char)
                     (char-to-string char)
                   (emacsvox-eat--deleted-character-name char)))
               characters " ")))
           (t
            (let ((sanitized
                   (emacsvox-eat--sanitize-output-row bounded)))
              (if (string-empty-p (string-trim sanitized))
                  (mapconcat
                   #'emacsvox-eat--deleted-character-name
                   (string-to-list sanitized) " ")
                sanitized))))))
    (when (> additional 0)
      (setq content
            (format "%s, %d additional characters deleted"
                    content additional)))
    content))

(defun emacsvox-eat--present-removed-text (text intent)
  "Present verified deletion of TEXT for INTENT using ordinary edit feedback."
  (if (length= text 1)
      (emacsvox-eat--speak-deleted-character (aref text 0))
    (emacsvox-eat--submit
     (emacsvox-eat--deleted-text-content text intent)
     (emacsvox-eat--facts 'command-input 'object-changed nil
             '(:command-input-origin current :edit-operation deletion))
     'edit nil 'replaceable (emacsvox-eat--terminal-delivery-key 'deletion))))

(defun emacsvox-eat--present-observed-deletion (intent snapshot)
  "Present INTENT from SNAPSHOT and return non-nil if this handled the update."
  (let ((text (emacsvox-eat--observed-deleted-text intent snapshot)))
    (emacsvox-eat--cancel-deletion)
    (when (or text (emacsvox-eat--deletion-cue-allowed-p intent))
      (if text (emacsvox-eat--present-removed-text text intent) (emacsvox-eat--present-deletion-cue))
      t)))

(provide 'emacsvox-eat-deletion)
;;; emacsvox-eat-deletion.el ends here

;;; emacsvox-terminal-editing.el --- Track pending keys and shell drafts  -*- lexical-binding: t; -*-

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

;; Track pending typing and the start of an editable shell draft across
;; redraws and soft wraps.  Keep a partial echo only until the original
;; deadline.  The echo reader checks the visible text before speaking.

;;; Code:

(require 'emacsvox-terminal-activity)
(require 'emacsvox-terminal-results)
(require 'emacsvox-terminal-capture)
(require 'emacsvox-terminal-layout)
(eval-when-compile (require 'cl-lib))

(defvar emacsvox-character-echo)
(defvar emacsvox-word-echo)

(defvar-local emacsvox-terminal--recent-input nil
  "Generation, last key, deadline, digest of earlier keys, key count and
number of characters seen from the group so far.")

(defvar-local emacsvox-terminal--paused-typing-serial nil
  "Display serial at the last typing key delivered with speech paused.")

(defvar-local emacsvox-terminal--alternate-multiline-input-p nil
  "Whether the next reply may contain a multiline input echo.")

(defvar-local emacsvox-terminal--input-row-offset nil
  "Character offset where editable input starts on its prompt row.")

(defvar-local emacsvox-terminal--input-start-row nil
  "Screen row on which the current editable input starts.")

(defvar-local emacsvox-terminal--input-row-anchor nil
  "Marker at the start of the prompt row on the scrolling main screen.")

(defun emacsvox-terminal--capture-view ()
  "Return the active view for input without replacing retained review data."
  (when-let* ((raw (emacsvox-terminal--capture-screen))
              ((not (plist-get raw :review-only))))
    (plist-get (emacsvox-terminal--layout-views raw) :active)))

(defun emacsvox-terminal--alternate-editing-p ()
  "Whether this session's Terminal profile follows alternate-screen edits."
  (and (eq emacsvox-eat-application-profile 'terminal)
       (emacsvox-terminal--display-policy-p emacsvox-terminal--alternate-screen-editing emacsvox-terminal--screen-snapshot)
       (or (eq emacsvox-terminal--alternate-screen-editing t)
           (plist-get (plist-get emacsvox-terminal--screen-snapshot :activity) :field)
           (emacsvox-terminal--shell-editing-row-p emacsvox-terminal--screen-snapshot))))

(defun emacsvox-terminal--raw-input-feedback-eligible-p ()
  "Return non-nil when raw input feedback is safe and useful."
  (and (not emacsvox-terminal--interpretation-paused)
       (not emacsvox-terminal--secure-input-active-p)
       (not (emacsvox-terminal--protected-row-p))
       (not (emacsvox-terminal--matching-paste-p))
       (emacsvox-terminal--selected-buffer-p)
       (ignore-errors
         (and (emacsvox-terminal--live-p)
              (or (not (emacsvox-terminal--alternate-p))
                  (and (emacsvox-terminal--alternate-editing-p)
                       (emacsvox-terminal--foreground-p)))
              (emacsvox-terminal--following-live-p)))))

(defun emacsvox-terminal--wrapped-row-limit (screen &optional forward)
  "Locate the first row joined to the cursor row of SCREEN, or last if FORWARD.
Check rendered wraps before a key can change the display."
  (when-let* ((row (plist-get screen :cursor-row))
              (width (car (plist-get screen :size)))
              ((emacsvox-terminal--live-p))
              (cursor (emacsvox-terminal--cursor)))
    (save-excursion
      (goto-char cursor)
      (if forward
          (let ((end (or (emacsvox-terminal--call :display-end)
                         (plist-get screen :display-end) (point-max))))
            (while (and (< (pos-eol) end)
                        (emacsvox-terminal--output-wrap-p (pos-eol) width))
              (forward-line 1)
              (cl-incf row)))
        (while (and (> row 0) (> (pos-bol) (point-min))
                    (emacsvox-terminal--output-wrap-p (1- (pos-bol)) width))
          (goto-char (1- (pos-bol)))
          (cl-decf row)))
      row)))

(defun emacsvox-terminal--forget-input-row ()
  "Release the marker and offsets for the previous editable prompt."
  (when (markerp emacsvox-terminal--input-row-anchor) (set-marker emacsvox-terminal--input-row-anchor nil))
  (setq emacsvox-terminal--input-row-offset nil
        emacsvox-terminal--input-start-row nil
        emacsvox-terminal--input-row-anchor nil))

(defun emacsvox-terminal--take-input-echo ()
  "Consume any pending keyboard echo, leaving navigation intact."
  (prog1 emacsvox-terminal--recent-input (setq emacsvox-terminal--recent-input nil)))

(defun emacsvox-terminal--reset-typing (&optional boundary)
  "Discard typing that cannot cross BOUNDARY.
A new row also releases the prompt marker.  Only a new display or
process ends the exclusion of a multiline alternate input."
  (emacsvox-terminal--take-input-echo)
  (setq emacsvox-terminal--paused-typing-serial nil)
  (when boundary (emacsvox-terminal--forget-input-row))
  (when (memq boundary '(process screen))
    (setq emacsvox-terminal--alternate-multiline-input-p nil)))

(defun emacsvox-terminal--remember-input-row-offset (&optional snapshot)
  "Remember the input start at the cursor in the editable SNAPSHOT.
Do nothing when an input start is already known for the current prompt."
  (setq snapshot (or snapshot emacsvox-terminal--screen-snapshot))
  ;; Interrupts can start a new prompt without sending Return.  Reuse
  ;; the previous boundary only while its row is part of this input.
  (when-let* ((row emacsvox-terminal--input-start-row)
              (cursor-row (plist-get snapshot :cursor-row))
              ((< row cursor-row))
              (first (emacsvox-terminal--wrapped-row-limit snapshot))
              ((< row first)))
    (emacsvox-terminal--forget-input-row))
  (unless emacsvox-terminal--input-row-offset
    (let* ((text (plist-get snapshot :text))
           (offset (plist-get snapshot :cursor-offset))
           (row (plist-get snapshot :cursor-row)))
      (when (and text
                 (integerp offset)
                 (integerp row)
                 (or (not (plist-get snapshot :alternate-screen))
                     (emacsvox-terminal--alternate-editing-p)))
        (let ((starts (emacsvox-terminal--row-start-offsets text)))
          (when (< -1 row (length starts))
            (setq emacsvox-terminal--input-row-offset
                  (+ (- offset (aref starts row))
                     (if (plist-get snapshot :cursor-past-margin) 1 0))
                  emacsvox-terminal--input-start-row row
                  emacsvox-terminal--input-row-anchor
                  (when-let* (((not (plist-get snapshot :alternate-screen)))
                              (beginning (plist-get snapshot :display-beginning)))
                    (save-excursion
                      (goto-char beginning)
                      (forward-line row)
                      (point-marker)))))))))
  emacsvox-terminal--input-row-offset)

(defvar emacsvox-terminal--submitted-draft nil
  "Kind of line input supplied by a sender that owns its draft.
Only the distinction between empty, clear, command and multiline is needed.")

(defun emacsvox-terminal--submission-prompt (screen draft pending joined)
  "Identify a single shell command on SCREEN, excluding questions and pastes.
DRAFT locates an editable line.  PENDING allows a delayed key echo.
JOINED identifies a prompt sharing the last reply's final line."
  (unless (or emacsvox-terminal--submitted-paste (emacsvox-terminal--paste-input-p)
              (plist-get screen :reader-field) (plist-get screen :reply-question))
    (when (cond
           (emacsvox-terminal--submitted-draft (memq emacsvox-terminal--submitted-draft '(command clear)))
           (draft (and (< draft (point-max))
                       (save-excursion (goto-char draft) (not (re-search-forward "[\r\n]" nil t)))))
           (t (or pending (not (emacsvox-terminal--alternate-prompt screen)))))
      (emacsvox-terminal--result-prompt screen (or emacsvox-terminal--submitted-draft draft pending) joined))))

(defun emacsvox-terminal--remember-draft-interrupt ()
  "Watch for a fresh shell prompt after interrupting a visible input row.
The draft was never submitted.  It cannot launch a reader or start a result."
  (when-let* ((screen (emacsvox-terminal--uncovered-view emacsvox-terminal--screen-snapshot))
              ((eq emacsvox-eat-application-profile 'terminal))
              ((not (or emacsvox-terminal--secure-input-active-p emacsvox-terminal--alternate-multiline-input-p
                        (emacsvox-terminal--paste-input-p) (plist-get screen :reader-field)
                        (plist-get screen :reply-question))))
              ((emacsvox-terminal--automatic-eligible-p))
              ((or (not (plist-get screen :alternate-screen))
                   (emacsvox-terminal--display-policy-p emacsvox-terminal--alternate-screen-output screen)))
              (start (emacsvox-terminal--shell-input-start screen))
              (line (nth (plist-get screen :cursor-row) (plist-get screen :rows)))
              (prompt (substring line (or (car (plist-get screen :shell-start)) 0) start))
              (before (append (list :interrupt-prompt prompt) screen))
              (serial emacsvox-terminal--update-serial))
    (emacsvox-terminal--stage-input
     (lambda ()
       (emacsvox-terminal--expect-shell-reply before)
       ;; A prompt drawn during delivery already passed the result observer.
       (unless (= serial emacsvox-terminal--update-serial)
         (emacsvox-terminal--refresh-interrupted-shell before emacsvox-terminal--screen-snapshot)))
     nil (lambda ()
           (and (emacsvox-terminal--automatic-eligible-p)
                (not (or emacsvox-terminal--secure-input-active-p (emacsvox-terminal--protected-row-p)))
                (emacsvox-terminal--redrawn-prompt before emacsvox-terminal--screen-snapshot))))))

(defun emacsvox-terminal--remember-alternate-submit (&optional unpainted)
  "Remember eligible alternate replies and commands that replace the display.
UNPAINTED means typing preceded Return on a paused, unchanged display."
  (when (and (eq emacsvox-eat-application-profile 'terminal)
             (plist-get emacsvox-terminal--screen-snapshot :alternate-screen)
             (not (emacsvox-terminal--display-policy-p emacsvox-terminal--alternate-screen-output emacsvox-terminal--screen-snapshot))
             (not (plist-get (plist-get emacsvox-terminal--screen-snapshot :activity) :direct))
             (emacsvox-terminal--automatic-eligible-p))
    (emacsvox-terminal--diagnose-output 'retained 'alternate-output-off))
  (when (and (not emacsvox-terminal--alternate-multiline-input-p)
             (eq emacsvox-eat-application-profile 'terminal)
             (not (plist-get emacsvox-terminal--screen-snapshot :activity))
             (not (emacsvox-terminal--protected-row-p))
             (not emacsvox-terminal--secure-input-active-p))
    ;; Line mode keeps the draft outside the display.  Remember only the
    ;; visible prompt when the single command will erase its own row.
    (let* ((view (emacsvox-terminal--uncovered-view emacsvox-terminal--screen-snapshot))
           (joined (emacsvox-terminal--joined-prompt view))
           (screen (emacsvox-terminal--joined-view view joined))
           (automatic (and (emacsvox-terminal--automatic-eligible-p)
                           (or (not (plist-get emacsvox-terminal--screen-snapshot :alternate-screen))
                               (emacsvox-terminal--display-policy-p emacsvox-terminal--alternate-screen-output emacsvox-terminal--screen-snapshot))))
           (command "clear")
           (input (emacsvox-terminal--alternate-shell-input screen))
           (pending (and emacsvox-terminal--recent-input (<= (float-time) (caddr emacsvox-terminal--recent-input))))
           (draft (emacsvox-terminal--call :draft-start))
           (result (emacsvox-terminal--submission-prompt screen draft (or pending unpainted) joined))
           (prompt
            (cond
             ((eq emacsvox-terminal--submitted-draft 'clear) (emacsvox-terminal--alternate-prompt screen))
             (draft
              (when (and (= (- (point-max) draft) (length command))
                         (equal (buffer-substring-no-properties draft (point-max)) command))
                (emacsvox-terminal--alternate-prompt screen)))
             (t (emacsvox-terminal--alternate-prompt screen command)))))
      (when (or automatic result emacsvox-terminal--result-pending)
        (emacsvox-terminal--when-delivered
         (lambda ()
           (if result (emacsvox-terminal--begin-result screen result prompt)
             (emacsvox-terminal--result-input))
           (when automatic (emacsvox-terminal--commit-submission screen prompt input pending)))))))
  (setq emacsvox-terminal--alternate-multiline-input-p nil))

(defun emacsvox-terminal--paused-input (event action count)
  "Track submissions for explicit review without retaining EVENT for speech.
ACTION identifies Return.  COUNT is the number of copies being sent."
  (let ((typing (eql emacsvox-terminal--paused-typing-serial emacsvox-terminal--update-serial)))
    (setq emacsvox-terminal--paused-typing-serial nil)
    (unless (or emacsvox-terminal--secure-input-active-p (emacsvox-terminal--protected-row-p))
      (cond
       ((and (eq action 'submit) (= (or count 1) 1))
        (emacsvox-terminal--remember-alternate-submit typing))
       ((and (not action) (characterp event) (>= event 32) (> (or count 1) 0))
        (emacsvox-terminal--when-delivered
         (lambda () (setq emacsvox-terminal--paused-typing-serial emacsvox-terminal--update-serial))))))))

(defun emacsvox-terminal--check-line-draft ()
  "Exclude a multiline draft before the terminal sends its first row."
  (when-let* ((start (emacsvox-terminal--call :draft-start))
              ((plist-get emacsvox-terminal--screen-snapshot :alternate-screen))
              ((<= start (point))))
    (save-excursion
      (goto-char start)
      (when (re-search-forward "[\r\n]" nil t)
        (setq emacsvox-terminal--alternate-multiline-input-p t)))))

(defun emacsvox-terminal--observe-paste (text)
  "Record a paste of TEXT for echo exclusion in the current terminal."
  (when (and (stringp text) (string-match-p "[\r\n]" text)
             (not emacsvox-terminal--secure-input-active-p)
             (not (emacsvox-terminal--protected-row-p)))
    (if (emacsvox-terminal--alternate-p)
        (setq emacsvox-terminal--alternate-multiline-input-p t)
      (when-let* ((cursor (emacsvox-terminal--cursor)))
        (emacsvox-terminal--remember-paste-echo
         text (emacsvox-terminal--rendered-cursor-end cursor)
         (emacsvox-terminal--property :replaces-rows))))))

(defconst emacsvox-terminal--maximum-echo-keys 32
  "Maximum number of rapid keys to confirm together from one screen update.")

(defun emacsvox-terminal--extend-input-digest (digest char)
  "Include CHAR in DIGEST without keeping an unconfirmed input string."
  (secure-hash 'sha256 (concat digest (number-to-string char))))

(defun emacsvox-terminal--remember-typing (event)
  "Track EVENT for echo after the caller excludes edits and submissions."
  (let* ((basic (and event (event-basic-type event)))
         (recordable-p
          (and
           ;; C-h is terminal erase on some peers and cursor movement on
           ;; others.  Either way, adjacent screen text is not typed echo.
           (not (eq event 8))
           (or
            (and (integerp event) (>= event 32))
            (and (symbolp basic)
                 (not (memq basic '(tab return linefeed escape))))))))
    (when recordable-p (emacsvox-terminal--remember-input-row-offset))
    (setq emacsvox-terminal--recent-input
          (when recordable-p
            (let* ((prior emacsvox-terminal--recent-input)
                   (now (float-time))
                   (group (and (not emacsvox-terminal--secure-input-active-p)
                               (or emacsvox-word-echo emacsvox-character-echo)
                               (characterp event) (characterp (cadr prior))
                               (= (car prior) emacsvox-terminal--generation)
                               (<= now (caddr prior)))))
              (list emacsvox-terminal--generation (if (characterp event) event basic)
                    (+ now 0.5)
                    (when group
                      (emacsvox-terminal--extend-input-digest (nth 3 prior) (cadr prior)))
                    (if group (1+ (or (nth 4 prior) 1)) 1)
                    (if group (or (nth 5 prior) 0) 0)))))))

(defun emacsvox-terminal--track-input-row (previous snapshot)
  "Follow the prompt row and return the surviving start in PREVIOUS.
EAT can trim scrollback during redisplay.  Follow the marker even when
the display beginning stays put.  Discard the boundary if the original
prompt no longer occupies that row in SNAPSHOT."
  (if (not (and emacsvox-terminal--input-row-anchor emacsvox-terminal--input-start-row))
      0
    (let* ((old emacsvox-terminal--input-start-row)
           (anchor (marker-position emacsvox-terminal--input-row-anchor))
           (beginning (plist-get snapshot :display-beginning))
           (end (plist-get snapshot :display-end))
           (row (and anchor beginning end (<= beginning anchor end)
                     (car (emacsvox-terminal--cursor-coordinates anchor beginning end))))
           (offset emacsvox-terminal--input-row-offset))
      (cond
       ((eq row old) 0)
       ((and row (< row old)
             (let ((before (nth old (plist-get previous :rows)))
                   (after (nth row (plist-get snapshot :rows))))
               (and before after (<= offset (min (length before) (length after)))
                    (eq t (compare-strings before 0 offset after 0 offset)))))
        (setq emacsvox-terminal--input-start-row row)
        (emacsvox-terminal--snapshot-row-start previous (- old row)))
       (t (setq emacsvox-terminal--input-start-row nil
                emacsvox-terminal--input-row-anchor nil))))))

(defun emacsvox-terminal--pending-input-echo (cursor previous snapshot)
  "Return the pending input eligible for echo at CURSOR in SNAPSHOT.
Keep the keys pending if only the status or cursor visibility changed
since PREVIOUS.  A change to the draft consumes them."
  (let* ((input emacsvox-terminal--recent-input)
         (current (and input cursor previous snapshot
                       (= (car input) emacsvox-terminal--generation)
                       (<= (float-time) (caddr input))
                       (characterp (cadr input))
                       (or emacsvox-character-echo
                           (and emacsvox-word-echo
                                (or (nth 3 input) (eq (cadr input) ?\s))))
                       (emacsvox-terminal--raw-input-feedback-eligible-p))))
    ;; Wait through a clock or cursor visibility update without
    ;; extending the deadline for a terminal echo.
    (setq emacsvox-terminal--recent-input
          (and current
               (emacsvox-terminal--foreground-p)
               (or (cl-every (lambda (key)
                               (equal (plist-get previous key) (plist-get snapshot key)))
                             '(:text :cursor-offset :cursor-past-margin :display-beginning
                               :size :styles :prompt-status :prompt-result-serial))
                   (emacsvox-terminal--status-refresh-p previous snapshot))
               input))
    (and current input)))

(defun emacsvox-terminal--retain-partial-input (input seen)
  "Retain INPUT with SEEN characters drawn, without saving screen text."
  (setf (nth 5 input) seen)
  (setq emacsvox-terminal--recent-input input))

(provide 'emacsvox-terminal-editing)
;;; emacsvox-terminal-editing.el ends here

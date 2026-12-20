;;; emacsvox-eat-editing.el --- Track terminal edits and navigation  -*- lexical-binding: t; -*-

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

;; Track keyboard echo and live input rows across redraws, including
;; wrapped lines.  Release markers and key evidence at their own boundaries.

;;; Code:

(require 'emacsvox-eat-activity)
(eval-when-compile (require 'cl-lib))

(defvar eat-terminal)
(declare-function eat-term-live-p "eat" (object))
(declare-function eat-term-end "eat" (terminal))
(declare-function eat-term-display-cursor "eat" (terminal))
(declare-function eat-term-in-alternative-display-p "eat" (terminal))
(defvar emacsvox-character-echo)
(defvar emacsvox-word-echo)

(defvar-local emacsvox-eat--recent-input nil
  "Generation, last key, deadline, digest of earlier keys, key count and
number of characters seen from the group so far.")

(defvar-local emacsvox-eat--recent-navigation-intent nil
  "Content-free terminal navigation intent awaiting its first screen update.")

(defvar-local emacsvox-eat--pending-navigation-intent nil
  "Content-free terminal navigation intent for the current update burst.")

(defvar-local emacsvox-eat--alternate-multiline-input-p nil
  "Whether the next reply may contain a multiline input echo.")

(defvar-local emacsvox-eat--input-row-offset nil
  "Character offset where editable input starts on its prompt row.")

(defvar-local emacsvox-eat--input-start-row nil
  "Screen row on which the current editable input starts.")

(defvar-local emacsvox-eat--input-row-anchor nil
  "Marker at the start of the prompt row on the scrolling main screen.")

(defun emacsvox-eat--alternate-editing-p ()
  "Whether this session's Terminal profile follows alternate-screen edits."
  (and (eq emacsvox-eat-application-profile 'terminal)
       (emacsvox-eat--display-policy-p emacsvox-eat--alternate-screen-editing emacsvox-eat--screen-snapshot)
       (or (eq emacsvox-eat--alternate-screen-editing t)
           (plist-get (plist-get emacsvox-eat--screen-snapshot :activity) :field)
           (emacsvox-eat--shell-editing-row-p emacsvox-eat--screen-snapshot))))

(defun emacsvox-eat--tab-event-p (event)
  "Return non-nil when EVENT is a Tab key event."
  (and event
       (or (eq event 9)
           (memq (event-basic-type event) '(9 tab)))))

(defun emacsvox-eat--navigation-direction (event)
  "Return a normalized terminal navigation direction for EVENT."
  (when event
    ;; Parse modifiers first: a fresh symbol has no cached basic type yet.
    (let* ((modifiers (event-modifiers event))
           (basic (event-basic-type event)))
      (or
       (and (or (memq 'meta modifiers)
                (and (memq 'control modifiers)
                     (memq basic '(left right))))
            (pcase basic
              ((or ?b 'left) 'backward)
              ((or ?f 'right) 'forward)))
       (pcase event
         (16 'up)
         (14 'down)
         (2 'left)
         (6 'right)
         (9 'forward))
       (pcase basic
         ((or 'up 'prior) 'up)
         ((or 'down 'next) 'down)
         ((or 'left 'home) 'left)
         ((or 'right 'end) 'right)
         ('tab 'forward)
         ((or 'backtab 'iso-lefttab) 'backward))))))

(defun emacsvox-eat--navigation-unit (event)
  "Return `word' when EVENT conventionally moves by a terminal word."
  (when event
    (let* ((modifiers (event-modifiers event))
           (basic (event-basic-type event)))
      (when (or (and (memq 'meta modifiers)
                     (memq basic '(?b ?f left right)))
                (and (memq 'control modifiers)
                     (memq basic '(left right))))
        'word))))

(defun emacsvox-eat--input-navigation-unit (event count)
  "Classify COUNT copies of EVENT for the navigation reader."
  (cond ((and (memq event '(up down)) (equal count 1)) 'arrow)
        ((memq event '(?\C-p ?\C-n)) 'history)
        (t (emacsvox-eat--navigation-unit event))))

(defconst emacsvox-eat--deletion-actions
  '(backspace delete kill backward-kill delete-or-eof)
  "Actions that may cause a visible deletion.")

(defun emacsvox-eat--raw-input-action (event)
  "Return the submit or deletion action represented by EVENT."
  (when event
    (let* ((modifiers (event-modifiers event))
           (basic (event-basic-type event)))
      (cond
       ((or (memq event '(10 13))
            (memq basic '(linefeed return)))
        'submit)
       ((eq event ?\C-d) 'delete-or-eof)
       ((or (memq event '(?\C-w ?\C-u))
            (and (memq 'meta modifiers) (memq basic '(127 backspace))))
        'backward-kill)
       ((or (eq event 127) (eq basic 'backspace)) 'backspace)
       ((memq basic '(delete deletechar)) 'delete)
       ((or (eq event 11)
            (and (memq 'control modifiers) (eq basic ?k))
            (and (memq 'meta modifiers) (eq basic ?d)))
        'kill)))))

(defun emacsvox-eat--raw-input-feedback-eligible-p ()
  "Return non-nil when raw input feedback is safe and useful."
  (and (not emacsvox-eat--interpretation-paused)
       (not emacsvox-eat--secure-input-active-p)
       (not (eq emacsvox-eat--output-skip-row-p 'protected))
       (not (emacsvox-eat--matching-paste-p))
       (emacsvox-eat--selected-buffer-p)
       (ignore-errors
         (and (emacsvox-terminal--live-p)
              (or (not (emacsvox-terminal--alternate-p))
                  (and (emacsvox-eat--alternate-editing-p)
                       (emacsvox-eat--foreground-p)))
              (emacsvox-eat--following-live-p)))))

(defun emacsvox-eat--wrapped-row-limit (screen &optional forward)
  "Locate the first row joined to the cursor row of SCREEN, or last if FORWARD.
Check rendered wraps before a key can change the display."
  (when-let* ((row (plist-get screen :cursor-row))
              (width (car (plist-get screen :size)))
              ((emacsvox-terminal--live-p))
              (cursor (emacsvox-terminal--cursor)))
    (save-excursion
      (goto-char cursor)
      (if forward
          (let ((end (if emacsvox-terminal--adapter
                         (or (plist-get screen :display-end) (point-max))
                       (eat-term-end eat-terminal))))
            (while (and (< (pos-eol) end)
                        (emacsvox-eat--output-wrap-p (pos-eol) width))
              (forward-line 1)
              (cl-incf row)))
        (while (and (> row 0) (> (pos-bol) (point-min))
                    (emacsvox-eat--output-wrap-p (1- (pos-bol)) width))
          (goto-char (1- (pos-bol)))
          (cl-decf row)))
      row)))

(defun emacsvox-eat--forget-input-row ()
  "Release the marker and offsets for the previous editable prompt."
  (when (markerp emacsvox-eat--input-row-anchor) (set-marker emacsvox-eat--input-row-anchor nil))
  (setq emacsvox-eat--input-row-offset nil
        emacsvox-eat--input-start-row nil
        emacsvox-eat--input-row-anchor nil))

(defun emacsvox-eat--take-input-echo ()
  "Consume any pending keyboard echo, leaving navigation intact."
  (prog1 emacsvox-eat--recent-input (setq emacsvox-eat--recent-input nil)))

(defun emacsvox-eat--take-navigation ()
  "Consume the motion associated with the current screen burst."
  (prog1 emacsvox-eat--pending-navigation-intent (setq emacsvox-eat--pending-navigation-intent nil)))

(defun emacsvox-eat--cancel-navigation ()
  "Forget both unobserved keys and motion awaiting a settled display."
  (setq emacsvox-eat--recent-navigation-intent nil
        emacsvox-eat--pending-navigation-intent nil))

(defun emacsvox-eat--reset-editing (&optional boundary)
  "Discard typing and navigation that cannot cross BOUNDARY.
A new row also releases the prompt marker.  Only a new display or
process ends the exclusion of a multiline alternate input."
  (emacsvox-eat--take-input-echo)
  (emacsvox-eat--cancel-navigation)
  (when boundary (emacsvox-eat--forget-input-row))
  (when (memq boundary '(process screen))
    (setq emacsvox-eat--alternate-multiline-input-p nil)))

(defun emacsvox-eat--remember-input-row-offset (&optional snapshot)
  "Remember the input start at the cursor in the editable SNAPSHOT.
Do nothing when an input start is already known for the current prompt."
  (setq snapshot (or snapshot emacsvox-eat--screen-snapshot))
  ;; Interrupts can start a new prompt without sending Return.  Reuse
  ;; the previous boundary only while its row is part of this input.
  (when-let* ((row emacsvox-eat--input-start-row)
              (cursor-row (plist-get snapshot :cursor-row))
              ((< row cursor-row))
              (first (emacsvox-eat--wrapped-row-limit snapshot))
              ((< row first)))
    (emacsvox-eat--forget-input-row))
  (unless emacsvox-eat--input-row-offset
    (let* ((text (plist-get snapshot :text))
           (offset (plist-get snapshot :cursor-offset))
           (row (plist-get snapshot :cursor-row)))
      (when (and text
                 (integerp offset)
                 (integerp row)
                 (or (not (plist-get snapshot :alternate-screen))
                     (emacsvox-eat--alternate-editing-p)))
        (let ((starts (emacsvox-eat--row-start-offsets text)))
          (when (< -1 row (length starts))
            (setq emacsvox-eat--input-row-offset
                  (+ (- offset (aref starts row))
                     (if (plist-get snapshot :cursor-past-margin) 1 0))
                  emacsvox-eat--input-start-row row
                  emacsvox-eat--input-row-anchor
                  (when-let* (((not (plist-get snapshot :alternate-screen)))
                              (beginning (plist-get snapshot :display-beginning)))
                    (save-excursion
                      (goto-char beginning)
                      (forward-line row)
                      (point-marker)))))))))
  emacsvox-eat--input-row-offset)

(defun emacsvox-eat--remember-alternate-submit ()
  "Remember eligible alternate replies and commands that replace the display."
  (when (and (eq emacsvox-eat-application-profile 'terminal)
             (plist-get emacsvox-eat--screen-snapshot :alternate-screen)
             (not (emacsvox-eat--display-policy-p emacsvox-eat--alternate-screen-output emacsvox-eat--screen-snapshot))
             (not (plist-get (plist-get emacsvox-eat--screen-snapshot :activity) :direct))
             (emacsvox-eat--automatic-eligible-p))
    (emacsvox-eat--diagnose-output 'retained 'alternate-output-off))
  (when (and (not emacsvox-eat--alternate-multiline-input-p)
             (eq emacsvox-eat-application-profile 'terminal)
             (not (plist-get emacsvox-eat--screen-snapshot :activity))
             (not (eq emacsvox-eat--output-skip-row-p 'protected))
             (not emacsvox-eat--secure-input-active-p)
             (emacsvox-eat--automatic-eligible-p)
             (or (not (plist-get emacsvox-eat--screen-snapshot :alternate-screen))
                 (emacsvox-eat--display-policy-p emacsvox-eat--alternate-screen-output emacsvox-eat--screen-snapshot)))
    ;; Line mode keeps the draft outside the display.  Remember only the
    ;; visible prompt when the single command will erase its own row.
    (let* ((screen (emacsvox-eat--uncovered-view emacsvox-eat--screen-snapshot))
           (command "clear")
           (input (emacsvox-eat--alternate-shell-input screen))
           (prompt
            (if (bound-and-true-p eat--line-mode)
                (let ((start (eat-term-end eat-terminal)))
                  (when (and (= (- (point-max) start) (length command))
                             (equal (buffer-substring-no-properties start (point-max))
                                    command))
                    (emacsvox-eat--alternate-prompt screen)))
              (emacsvox-eat--alternate-prompt screen command))))
      (emacsvox-eat--when-delivered
       #'emacsvox-eat--commit-submission screen prompt input
       (and emacsvox-eat--recent-input (<= (float-time) (caddr emacsvox-eat--recent-input))))))
  (setq emacsvox-eat--alternate-multiline-input-p nil))

(defun emacsvox-eat--check-line-draft ()
  "Exclude a multiline draft before EAT sends the first input row."
  (when (and eat-terminal (bound-and-true-p eat--line-mode)
             (plist-get emacsvox-eat--screen-snapshot :alternate-screen)
             (<= (eat-term-end eat-terminal) (point))
             (save-excursion
               (goto-char (eat-term-end eat-terminal))
               (re-search-forward "[\r\n]" nil t)))
    (setq emacsvox-eat--alternate-multiline-input-p t)))

(defun emacsvox-terminal--observe-paste (text)
  "Record a paste of TEXT for echo exclusion in the current terminal."
  (when (and (stringp text) (string-match-p "[\r\n]" text)
             (not emacsvox-eat--secure-input-active-p)
             (not (eq emacsvox-eat--output-skip-row-p 'protected)))
    (if (emacsvox-terminal--alternate-p)
        (setq emacsvox-eat--alternate-multiline-input-p t)
      (when-let* ((cursor (emacsvox-terminal--cursor)))
        (emacsvox-eat--remember-paste-echo
         text (emacsvox-eat--rendered-cursor-end cursor) emacsvox-terminal--adapter)))))

(defun emacsvox-eat--navigation-intent-current-p (intent)
  "Return non-nil when content-free navigation INTENT is still current."
  (and intent
       (= (plist-get intent :generation) emacsvox-eat--generation)
       (<= (float-time) (plist-get intent :deadline))))

(defun emacsvox-eat--current-navigation-intent ()
  "Return current terminal navigation intent, clearing it when stale."
  (if (emacsvox-eat--navigation-intent-current-p
       emacsvox-eat--recent-navigation-intent)
      emacsvox-eat--recent-navigation-intent
    (setq emacsvox-eat--recent-navigation-intent nil)))

(defun emacsvox-eat--merge-pending-navigation-intent (intent)
  "Merge content-free navigation INTENT into the current update burst."
  (if (null emacsvox-eat--pending-navigation-intent)
      (setq emacsvox-eat--pending-navigation-intent (copy-sequence intent))
    (if (and
         (eq (plist-get emacsvox-eat--pending-navigation-intent :direction)
             (plist-get intent :direction))
         (eq (plist-get emacsvox-eat--pending-navigation-intent :unit)
             (plist-get intent :unit)))
        (progn
          (setq emacsvox-eat--pending-navigation-intent
                (plist-put
                 emacsvox-eat--pending-navigation-intent :count
                 (1+
                  (or
                   (plist-get
                    emacsvox-eat--pending-navigation-intent :count)
                   1))))
          (setq emacsvox-eat--pending-navigation-intent
                (plist-put
                 emacsvox-eat--pending-navigation-intent :deadline
                 (max
                  (plist-get
                   emacsvox-eat--pending-navigation-intent :deadline)
                  (plist-get intent :deadline)))))
      (setq emacsvox-eat--pending-navigation-intent
            (plist-put
             emacsvox-eat--pending-navigation-intent :ambiguous t)))))

(defun emacsvox-eat--record-navigation-intent (direction &optional unit view)
  "Record content-free terminal navigation in DIRECTION and optional UNIT on VIEW."
  (let* ((now (float-time))
         (screen
          (or view emacsvox-eat--screen-snapshot
              (ignore-errors (emacsvox-eat--capture-view)))))
    (setq emacsvox-eat--recent-input nil
          emacsvox-eat--recent-navigation-intent
          (list
           :generation emacsvox-eat--generation
           :direction direction
           :unit unit
           :wrap-limit (when (eq unit 'word)
                         (emacsvox-eat--wrapped-row-limit screen (eq direction 'forward)))
           :started-at now
           :deadline (+ now emacsvox-eat--navigation-timeout)
           :count 1
           :cursor-offset (plist-get screen :cursor-offset)
           :cursor-row (plist-get screen :cursor-row)
           :cursor-column (plist-get screen :cursor-column)
           :cursor-past-margin (plist-get screen :cursor-past-margin)
           :input-row-offset emacsvox-eat--input-row-offset
           :input-start-row emacsvox-eat--input-start-row))))

(defun emacsvox-eat--navigation-for-update (old new navigation)
  "Return NAVIGATION when the change from OLD to NEW can consume it."
  ;; A status row or menu style can refresh before the application moves.
  ;; Reserve the arrow until that move or its original deadline.
  (if (or (and navigation
               (or (memq (plist-get navigation :direction) '(up down))
                   (emacsvox-eat--alternate-editing-p))
               (emacsvox-eat--status-refresh-p old new))
          (and (memq (plist-get navigation :direction) '(up down))
               (emacsvox-eat--automatic-eligible-p)
               (not (plist-get new :alternate-screen))
               (equal (car (plist-get old :size)) (car (plist-get new :size)))
               (equal (plist-get old :text) (plist-get new :text))
               (emacsvox-eat--question-menu (plist-get new :rows)
                                            (plist-get new :cursor-row)
                                            (car (plist-get new :size)))))
      nil
    (setq emacsvox-eat--recent-navigation-intent nil)
    navigation))

(defconst emacsvox-eat--maximum-echo-keys 32
  "Maximum number of rapid keys to confirm together from one screen update.")

(defun emacsvox-eat--extend-input-digest (digest char)
  "Include CHAR in DIGEST without keeping an unconfirmed input string."
  (secure-hash 'sha256 (concat digest (number-to-string char))))

(defun emacsvox-eat--record-input (event)
  "Record one non-completion terminal input EVENT for correlated feedback."
  (let* ((basic (and event (event-basic-type event)))
         (recordable-p
          (and
           (not (emacsvox-eat--raw-input-action event))
           ;; C-h is terminal erase on some peers and cursor movement on
           ;; others.  Either way, adjacent screen text is not typed echo.
           (not (eq event 8))
           (or
            (and (integerp event) (>= event 32))
            (and (symbolp basic)
                 (not (memq basic '(tab return linefeed escape))))))))
    (when recordable-p (emacsvox-eat--remember-input-row-offset))
    (setq emacsvox-eat--recent-navigation-intent nil
          emacsvox-eat--pending-navigation-intent nil
          emacsvox-eat--recent-input
          (when recordable-p
            (let* ((prior emacsvox-eat--recent-input)
                   (now (float-time))
                   (group (and (not emacsvox-eat--secure-input-active-p)
                               (or emacsvox-word-echo emacsvox-character-echo)
                               (characterp event) (characterp (cadr prior))
                               (= (car prior) emacsvox-eat--generation)
                               (<= now (caddr prior)))))
              (list emacsvox-eat--generation (if (characterp event) event basic)
                    (+ now 0.5)
                    (when group
                      (emacsvox-eat--extend-input-digest (nth 3 prior) (cadr prior)))
                    (if group (1+ (or (nth 4 prior) 1)) 1)
                    (if group (or (nth 5 prior) 0) 0)))))))

(defun emacsvox-eat--track-input-row (previous snapshot)
  "Follow the prompt row and return the surviving start in PREVIOUS.
EAT can trim scrollback during redisplay.  Follow the marker even when
the display beginning stays put.  Discard the boundary if the original
prompt no longer occupies that row in SNAPSHOT."
  (if (not (and emacsvox-eat--input-row-anchor emacsvox-eat--input-start-row))
      0
    (let* ((old emacsvox-eat--input-start-row)
           (anchor (marker-position emacsvox-eat--input-row-anchor))
           (beginning (plist-get snapshot :display-beginning))
           (end (plist-get snapshot :display-end))
           (row (and anchor beginning end (<= beginning anchor end)
                     (car (emacsvox-eat--cursor-coordinates anchor beginning end))))
           (offset emacsvox-eat--input-row-offset))
      (cond
       ((eq row old) 0)
       ((and row (< row old)
             (let ((before (nth old (plist-get previous :rows)))
                   (after (nth row (plist-get snapshot :rows))))
               (and before after (<= offset (min (length before) (length after)))
                    (eq t (compare-strings before 0 offset after 0 offset)))))
        (setq emacsvox-eat--input-start-row row)
        (emacsvox-eat--snapshot-row-start previous (- old row)))
       (t (setq emacsvox-eat--input-start-row nil
                emacsvox-eat--input-row-anchor nil))))))

(defun emacsvox-eat--visible-input (previous snapshot cursor index input from)
  "Return visible text and its echo start for INPUT through INDEX at CURSOR.
For an incomplete group return only the number of characters seen so far.
Require the prefix FROM the surviving part of PREVIOUS through its cursor
to match SNAPSHOT, apart from a confirmed outer status row.  Join only
real wraps, since a full-width row can also end in a hard newline."
  (when-let* ((before (plist-get previous :text))
              (after (plist-get snapshot :text))
              (from)
              (old-end (+ (- (plist-get previous :cursor-offset) from)
                          (if (plist-get previous :cursor-past-margin) 1 0)))
              ((<= 0 old-end index))
              ((or (eq t (compare-strings before from (+ from old-end) after 0 old-end))
                   (when-let* (((zerop from))
                               (area (emacsvox-eat--shared-edit-area previous snapshot))
                               ((= (plist-get area :top) 1))
                               (start (1+ (length (car (plist-get previous :rows)))))
                               ((<= start old-end)))
                     (eq t (compare-strings before start old-end after start old-end)))))
              ((or (> from 0)
                   (equal (plist-get previous :display-beginning)
                          (plist-get snapshot :display-beginning))))
              (row emacsvox-eat--input-start-row)
              (offset emacsvox-eat--input-row-offset)
              (start (emacsvox-eat--snapshot-row-start snapshot row))
              ((<= 0 offset))
              ((<= (+ start offset) old-end))
              ((not (emacsvox-eat--snapshot-range-concealed-p
                     snapshot (+ start offset) (1+ index))))
              ((save-excursion
                 (goto-char (plist-get snapshot :display-beginning))
                 ;; The EAT buffer still contains every pane.
                 (forward-line (+ row (cl-loop for layer in (plist-get snapshot :layout)
                                               sum (nth 2 layer))))
                 (not (emacsvox-eat--forward-output-line
                       cursor (car (plist-get snapshot :size))))))
              (extra (string-replace "\n" "" (substring after old-end index)))
              (seen (+ (or (nth 5 input) 0) (length extra) 1))
              (count (or (nth 4 input) 1))
              ((<= seen count emacsvox-eat--maximum-echo-keys)))
    (if (< seen count)
        seen
      ;; Check the entire group against the current screen, including
      ;; characters first drawn in an earlier update.
      (let* ((text (string-replace "\n" "" (substring after (+ start offset) (1+ index))))
             (begin (- (length text) seen)))
        (when (and (>= begin 0) (eq (aref after index) (cadr input))
                   (equal (nth 3 input)
                          (seq-reduce #'emacsvox-eat--extend-input-digest
                                      (substring text begin -1) nil)))
          (cons text begin))))))

(defun emacsvox-eat--word-start (text end)
  "Return the start of the word ending just before END in TEXT."
  (while (and (> end 0)
              (let ((char (aref text (1- end))))
                (or (eq char ?_) (eq (char-syntax char) ?w))))
    (cl-decf end))
  end)

(defun emacsvox-eat--typing-feedback (text start)
  "Return word or grouped typing feedback for confirmed TEXT from START.
Leave an isolated character to the standard character reader."
  (let ((pos start) (from start) words)
    (when emacsvox-word-echo
      (while (setq pos (string-match " " text pos))
        (let ((begin (emacsvox-eat--word-start text pos)))
          (when (< begin pos)
            (setq from (min from begin))
            (push (substring text begin pos) words)))
        (cl-incf pos)))
    (cond
     ((and emacsvox-character-echo (> (- (length text) start) 1))
      ;; Include the beginning of a completed word, but keep punctuation
      ;; and any partial word in the same group of echoed characters.
      (let ((echo (substring text from)))
        (if (string-blank-p echo)
            (format "%d spaces" (length echo))
          (emacsvox-eat--bounded-output (list (string-trim-right echo))))))
     (words
      (emacsvox-eat--bounded-output (list (string-join (nreverse words) " ")))))))

(defun emacsvox-eat--speak-input-correlated-update (cursor previous diff)
  "Echo verified input at CURSOR after DIFF from PREVIOUS."
  (let* ((input emacsvox-eat--recent-input)
         (snapshot emacsvox-eat--screen-snapshot)
         (from (emacsvox-eat--track-input-row previous snapshot))
         (current (and input cursor previous snapshot
                       (= (car input) emacsvox-eat--generation)
                       (<= (float-time) (caddr input))
                       (characterp (cadr input))
                       (or emacsvox-character-echo
                           (and emacsvox-word-echo
                                (or (nth 3 input) (eq (cadr input) ?\s))))
                       (emacsvox-eat--raw-input-feedback-eligible-p))))
    ;; Wait through a clock or cursor visibility update without
    ;; extending the deadline for a terminal echo.
    (setq emacsvox-eat--recent-input
          (and current
               (emacsvox-eat--foreground-p)
               (or (cl-every (lambda (key)
                               (equal (plist-get previous key) (plist-get snapshot key)))
                             '(:text :cursor-offset :cursor-past-margin :display-beginning
                               :size :styles :prompt-status :prompt-result-serial))
                   (emacsvox-eat--status-refresh-p previous snapshot))
               input))
    (when-let* ((current)
                (diff)
                (text (plist-get snapshot :text))
                (old-offset (plist-get previous :cursor-offset))
                (offset (plist-get snapshot :cursor-offset))
                ;; EAT can leave the cursor on the last cell pending a
                ;; wrap, or Bash can force the wrap and return to column
                ;; zero. In both cases the last cell holds the echo.
                (index (cond
                        ((plist-get snapshot :cursor-past-margin) offset)
                        ((and (> offset 1) (eq (char-before cursor) ?\n)
                              (emacsvox-eat--output-wrap-p
                               (1- cursor) (car (plist-get snapshot :size))))
                         (- offset 2))
                        (t (1- offset))))
                ((<= 0 index (1- (length text))))
                ;; A redraw elsewhere can leave the same letter behind
                ;; a stationary cursor.  Scrolling shifts the origin.
                ((or (>= index (- old-offset (or from 0)))
                     (not (equal (plist-get previous :display-beginning)
                                 (plist-get snapshot :display-beginning)))))
                ((or (nth 3 input) (eq (aref text index) (cadr input))))
                ((not (emacsvox-eat--snapshot-range-concealed-p
                       snapshot index (1+ index)))))
      (let* ((alternate (plist-get snapshot :alternate-screen))
             (changed (not (equal text (plist-get previous :text))))
             ;; Bash can prefill the first blank on a continuation row.
             ;; Accept movement alone only for a single Space completing
             ;; a visible word across a verified wrap on the main screen.
             (wrapped-space
              (and (not changed) (not alternate) emacsvox-word-echo
                   (eq (cadr input) ?\s) (not (nth 3 input))
                   (= old-offset index) (= offset (1+ index))
                   (eq (plist-get previous :cursor-column) 0)
                   (eq (plist-get snapshot :cursor-column) 1)
                   (equal (plist-get previous :cursor-row)
                          (plist-get snapshot :cursor-row))))
             (visible (and (or changed wrapped-space)
                           (or alternate (nth 3 input)
                               (and emacsvox-word-echo (eq (aref text index) ?\s)))
                           (emacsvox-eat--visible-input
                            previous snapshot cursor index input from)))
             (feedback (and (consp visible)
                            (emacsvox-eat--typing-feedback (car visible) (cdr visible)))))
        (cond
         ((integerp visible)
          ;; Preserve the deadline and fingerprint without retaining text.
          (setf (nth 5 input) visible)
          (setq emacsvox-eat--recent-input input)
          nil)
         (feedback
          (emacsvox-eat--diagnose-output 'presentation-selected 'typing)
          (emacsvox-eat--submit
           feedback (emacsvox-eat--facts 'command-input 'object-changed nil
                                         '(:command-input-origin current))
           'edit nil 'replaceable (emacsvox-eat--terminal-delivery-key 'word))
          t)
         ((and changed emacsvox-character-echo (eq (aref text index) (cadr input))
               (or (not alternate) visible))
          (emacsvox-eat--diagnose-output 'presentation-selected 'typing)
          (emacsvox-speak-this-char (aref text index))
          t))))))

(provide 'emacsvox-eat-editing)
;;; emacsvox-eat-editing.el ends here

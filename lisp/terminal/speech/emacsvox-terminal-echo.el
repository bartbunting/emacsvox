;;; emacsvox-terminal-echo.el --- Echo visible terminal edits  -*- lexical-binding: t; -*-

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

;; A shell and an editable field expose different evidence for an edit.
;; Check each against the delivered keys and use the same word and
;; character feedback once the visible change agrees.

;;; Code:

(require 'emacsvox-terminal-mux-input)
(require 'emacsvox-terminal-deletion)
(require 'emacsvox-terminal-editing)
(require 'emacsvox-terminal-keys)
(require 'emacsvox-terminal-presentation)

(eval-when-compile (require 'cl-lib))

(defvar emacsvox-character-echo)
(defvar emacsvox-word-echo)

(defun emacsvox-terminal--matching-echo-p (input text start end)
  "Whether TEXT from START to END confirms the whole group of keys in INPUT.
Compare the last key and the fingerprint of all earlier keys.  Both the
shell and a reader field must confirm keys drawn in an earlier update."
  (and (<= 0 start end (length text))
       (<= 1 (- end start) emacsvox-terminal--maximum-echo-keys)
       (= (- end start) (or (nth 4 input) 1))
       (eq (aref text (1- end)) (cadr input))
       (equal (nth 3 input)
              (seq-reduce #'emacsvox-terminal--extend-input-digest
                          (substring text start (1- end)) nil))))

(defun emacsvox-terminal--word-start (text end)
  "Return the start of the word ending just before END in TEXT."
  (while (and (> end 0)
              (let ((char (aref text (1- end))))
                (or (eq char ?_) (eq (char-syntax char) ?w))))
    (cl-decf end))
  end)

(defun emacsvox-terminal--typing-feedback (text start)
  "Return word or grouped typing feedback for confirmed TEXT from START.
Leave an isolated character to the standard character reader."
  (let ((pos start) (from start) words)
    (when emacsvox-word-echo
      (while (setq pos (string-match " " text pos))
        (let ((begin (emacsvox-terminal--word-start text pos)))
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
          (emacsvox-terminal--bounded-output (list (string-trim-right echo))))))
     (words
      (emacsvox-terminal--bounded-output (list (string-join (nreverse words) " ")))))))

(defun emacsvox-terminal--present-typing (text start character report)
  "Echo confirmed TEXT from START or read a single verified CHARACTER.
When REPORT is non-nil, record typing as the reason for the announcement."
  (let ((feedback (and text (emacsvox-terminal--typing-feedback text start))))
    (when (or feedback (and emacsvox-character-echo character))
      (when report (emacsvox-terminal--diagnose-output 'presentation-selected 'typing))
      (if feedback
          (emacsvox-terminal--submit
           feedback (emacsvox-terminal--facts 'command-input 'object-changed nil
                                              '(:command-input-origin current))
           'edit nil 'replaceable (emacsvox-terminal--delivery-key 'word))
        (emacsvox-speak-this-char character))
      t)))

(defun emacsvox-terminal--visible-input (previous snapshot cursor index input from)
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
                               (area (emacsvox-terminal--shared-edit-area previous snapshot))
                               ((= (plist-get area :top) 1))
                               (start (1+ (length (car (plist-get previous :rows)))))
                               ((<= start old-end)))
                     (eq t (compare-strings before start old-end after start old-end)))))
              ((or (> from 0)
                   (equal (plist-get previous :display-beginning)
                          (plist-get snapshot :display-beginning))))
              (row emacsvox-terminal--input-start-row)
              (offset emacsvox-terminal--input-row-offset)
              (start (emacsvox-terminal--snapshot-row-start snapshot row))
              ((<= 0 offset))
              ((<= (+ start offset) old-end))
              ((not (emacsvox-terminal--snapshot-range-concealed-p
                     snapshot (+ start offset) (1+ index))))
              ((save-excursion
                 (goto-char (plist-get snapshot :display-beginning))
                 ;; The terminal buffer still contains every pane.
                 (forward-line (+ row (cl-loop for layer in (plist-get snapshot :layout)
                                               sum (nth 2 layer))))
                 (not (emacsvox-terminal--forward-output-line
                       cursor (car (plist-get snapshot :size))))))
              (extra (string-replace "\n" "" (substring after old-end index)))
              (seen (+ (or (nth 5 input) 0) (length extra) 1))
              (count (or (nth 4 input) 1))
              ((<= seen count emacsvox-terminal--maximum-echo-keys)))
    (if (< seen count)
        seen
      ;; Check the entire group against the current screen, including
      ;; characters first drawn in an earlier update.
      (let* ((text (string-replace "\n" "" (substring after (+ start offset) (1+ index))))
             (begin (- (length text) seen)))
        (when (emacsvox-terminal--matching-echo-p input text begin (length text))
          (cons text begin))))))

(defun emacsvox-terminal--speak-input-correlated-update (cursor previous diff)
  "Echo verified input at CURSOR after DIFF from PREVIOUS."
  (let* ((snapshot emacsvox-terminal--screen-snapshot)
         (from (emacsvox-terminal--track-input-row previous snapshot)))
    (when-let* ((input (emacsvox-terminal--pending-input-echo cursor previous snapshot))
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
                              (emacsvox-terminal--output-wrap-p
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
                ((not (emacsvox-terminal--snapshot-range-concealed-p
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
                           (emacsvox-terminal--visible-input
                            previous snapshot cursor index input from))))
        (if (integerp visible)
            (progn
              (emacsvox-terminal--retain-partial-input input visible)
              nil)
          (emacsvox-terminal--present-typing
           (car visible) (cdr visible)
           (and changed (eq (aref text index) (cadr input))
                (or (not alternate) visible) (aref text index))
           t))))))

(defun emacsvox-terminal--speak-field-motion (before after direction)
  "Read the character reached from BEFORE to AFTER in DIRECTION."
  (when-let* ((field (plist-get after :field))
              ((equal field (plist-get before :field)))
              ((equal (plist-get before :heading) (plist-get after :heading)))
              (from (plist-get before :point)) (to (plist-get after :point))
              ((if (eq direction 'left) (< to from) (> to from))))
    (emacsvox-terminal--cancel-activity-action)
    (emacsvox-terminal--diagnose-output 'presentation-selected 'input-movement)
    (if (< to (length field))
        (emacsvox-speak-this-char (aref field to))
      (emacsvox-terminal--submit
       "End of field" (emacsvox-terminal--facts 'command-input 'focus-entered 'command-navigation
                                             '(:command-input-origin current))
       'navigation nil 'replaceable (emacsvox-terminal--delivery-key 'main-navigation)))))

(defun emacsvox-terminal--speak-field-change (old new)
  "Confirm an input echo between the active fields of OLD and NEW.
The surrounding list and preview may have changed independently."
  (let ((control (plist-get new :mux-control)))
    (when-let* ((action (if control (emacsvox-terminal--mux-current-request) emacsvox-terminal--activity-action))
                (operation (plist-get action :operation))
                ((memq operation '(left right edit)))
                ((< (float-time) (plist-get action :deadline)))
                (before (cond (control (plist-get action :control))
                              (emacsvox-terminal--recent-input (plist-get action :before))
                              (t (plist-get old :activity))))
                (after (or control (plist-get new :activity)))
                ((if control
                     (and emacsvox-terminal--alternate-screen-editing
                          (eq (plist-get before :kind) (plist-get after :kind)))
                   (or (plist-get after :direct) (emacsvox-terminal--alternate-editing-p))))
                ((emacsvox-terminal--foreground-p)) ((emacsvox-terminal--following-live-p))
                (a (plist-get before :field)) (b (plist-get after :field))
                (left (plist-get before :point)) (right (plist-get after :point)))
      (cond
       ((memq operation '(left right))
        (emacsvox-terminal--speak-field-motion before after operation))
       ((not (equal a b))
        ;; A field can start with its whole value selected. Verify the
        ;; replacement as an insertion at zero, including the usual
        ;; digest check for keys that arrived together.
        (if (and (plist-get before :replace-field) (plist-get after :replace-field)
                 (plist-get before :selection-id)
                 (equal (plist-get before :selection-id) (plist-get after :selection-id))
                 emacsvox-terminal--recent-input (not (plist-get action :edit))
                 (= left (length a)) (= right (length b))
                 (<= 1 right (nth 4 emacsvox-terminal--recent-input)))
            (emacsvox-terminal--verify-field-edit action after "" b 0 right)
          (emacsvox-terminal--verify-field-edit action after a b left right)))))))

(defun emacsvox-terminal--verify-field-edit (action after a b left right)
  "Check ACTION against field AFTER, from A at LEFT to B at RIGHT."
  (let* ((input emacsvox-terminal--recent-input)
         (edit (plist-get action :edit))
         (size (- (length a) (length b)))
         (added (- right left))
         (partial (and input (not edit) (< 0 added (nth 4 input)) (= added (- size))
                       (equal a (concat (substring b 0 left) (substring b right))))))
    ;; A split echo keeps the original fingerprint and deadline.
    (unless partial (emacsvox-terminal--take-input-echo))
    (unless (emacsvox-terminal--record-mux-field-echo action partial)
      (emacsvox-terminal--record-action-evidence action (list :partial partial)))
    (cond
     (partial nil)
     ((and input (not edit) (> added 0) (= added (- size))
           (= (car input) emacsvox-terminal--generation)
           (equal a (concat (substring b 0 left) (substring b right)))
           (emacsvox-terminal--matching-echo-p input b left right))
      (let ((report (or (plist-get action :control)
                        (emacsvox-terminal--reader-property after :field-feedback))))
        (when report (emacsvox-terminal--cancel-activity-action))
        (emacsvox-terminal--present-typing (substring b 0 right) left (cadr input) report)))
     ((and (> size 0) (memq edit emacsvox-terminal--deletion-actions)
           (if (memq edit '(backspace backward-kill)) (= left (+ right size)) (= left right))
           (equal b (concat (substring a 0 right) (substring a (+ right size)))))
      (when (or (plist-get action :control) (emacsvox-terminal--reader-property after :field-feedback))
        (emacsvox-terminal--cancel-activity-action)
        (emacsvox-terminal--diagnose-output 'presentation-selected 'deletion))
      (emacsvox-terminal--present-removed-text
       (substring a right (+ right size)) (list :action edit :count (plist-get action :count)))))))

(provide 'emacsvox-terminal-echo)
;;; emacsvox-terminal-echo.el ends here

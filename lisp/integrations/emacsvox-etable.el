;;; emacsvox-etable.el --- Speech enable table.el  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: emacsvox, audio interface to emacs Tables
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
;; table.el provides rich table editing for emacs.
;; this module speech-enables table.el
;;; Code:

;;  required modules 

(require 'emacsvox-preamble)

(require 'emacsvox-advice-editing)
(require 'emacsvox-table-reader)
(require 'rect)
(require 'table)

;;;  Update command remap list.

(defun emacsvox--advice-table--make-cell-map-after (&rest _)
  "Set up emacsvox for table.el"
  
  (when table-cell-map
    (cl-loop for k in
             (where-is-internal 'emacsvox-self-insert-command
                                (list table-cell-map))
             do
             (define-key table-cell-map k
                         '*table--cell-self-insert-command))
    (cl-loop for k in
             '(("S-TAB" table-backward-cell)
               ("." emacsvox-etable-speak-cell))
             do (emacsvox-keymap-update table-cell-map k))))

(advice-add
 'table--make-cell-map :after
 #'emacsvox--advice-table--make-cell-map-after
 '((name . emacsvox)))

;;;  Advice edit commands

(defun emacsvox-etable--source-line (end)
  "Return table text matching the current cache line from point to END.
Take overlays from the document only while it is up to date.  Before
redisplay, identical letters can have different voices or marks."
  (unless table-update-timer
    (let ((coord (table--transcoord-cache-to-table))
          (line (buffer-substring-no-properties (point) end)))
      (with-current-buffer table-cell-buffer
        (save-excursion
          (goto-char (point-min))
          (when (and (zerop (forward-line (cdr coord)))
                     (= (move-to-column (car coord)) (car coord)))
            (let ((limit (+ (point) (length line))))
              (when (and (<= limit (line-end-position))
                         (equal line (buffer-substring-no-properties (point) limit)))
                (emacsvox-aural-source-substring (point) limit)))))))))

(defun emacsvox-etable--deleted-text (start end)
  "Read the cache range START to END without adjacent cells or padding."
  (let (pieces)
    (save-excursion
      (goto-char start)
      (while (< (point) end)
        (let ((to (min end (line-end-position))))
          (when (< (point) to)
            (push (or (emacsvox-etable--source-line to)
                      (emacsvox-aural-source-substring (point) to))
                  pieces))
          (goto-char to)
          (when (< to end) (push "\n" pieces) (forward-char)))))
    (apply #'concat (nreverse pieces))))

(defun emacsvox-etable--delete-around (target original args)
  "Report the characters TARGET removes while calling ORIGINAL with ARGS.
Table edits the cell cache, trimming padding before deletion and
potentially reflowing the remaining text afterwards.  Overwrite mode
can remove several characters one at a time, moving backwards."
  (if (not (ems-interactive-p target))
      (apply original args)
    (let* ((source (current-buffer))
           (count (if (eq target '*table--cell-delete-char)
                      (car args) (- (car args))))
           (replace (and overwrite-mode (< count 0)))
           pieces
           (result
            (let ((emacsvox--delete-char-observer
                   (lambda (n)
                     (when (and (eq (current-buffer) (get-buffer table-cache-buffer-name))
                                (eq table-cell-buffer source)
                                (if replace
                                    (= (abs n) 1)
                                  (and (not pieces) (/= n 0) (= n count)))
                                (<= (point-min) (+ (point) n) (point-max)))
                       (push (emacsvox-etable--deleted-text
                              (+ (point) (min 0 n)) (+ (point) (max 0 n)))
                             pieces)))))
              (apply original args))))
      (when (and pieces (eq source (current-buffer)))
        (let ((text (apply #'concat pieces)))
          (if (emacsvox--horizontal-deletion-p text)
              (emacsvox--present-whitespace-deletion text)
            (emacsvox--present-deletion 'delete-char text))))
      result)))

(defun emacsvox--advice-*table--cell-delete-char-around (orig-fun &rest args)
  "Read the text removed by forward deletion."
  (emacsvox-etable--delete-around '*table--cell-delete-char orig-fun args))

(advice-add
 '*table--cell-delete-char :around
 #'emacsvox--advice-*table--cell-delete-char-around
 '((name . emacsvox)))

(defun emacsvox--advice-*table--cell-delete-backward-char-around
    (orig-fun &rest args)
  "Read the text removed by Backspace."
  (emacsvox-etable--delete-around '*table--cell-delete-backward-char orig-fun args))

(advice-add
 '*table--cell-delete-backward-char :around
 #'emacsvox--advice-*table--cell-delete-backward-char-around
 '((name . emacsvox)))

(declare-function emacsvox-post-self-insert-hook "emacsvox-speak-characters")
(declare-function emacsvox-speak--inserted-character "emacsvox-speak-characters")

(defun emacsvox-etable--echo-insertion (&optional quoted)
  "Echo the latest cell edit, using the character reader for QUOTED input.
Read the cell cache directly.  A forced redraw replaces the source
rectangle and can return point to the beginning of the cell."
  (when (and (eq (current-buffer) table-cell-buffer)
             (get-buffer table-cache-buffer-name))
    (let ((words emacsvox-word-echo) (letters emacsvox-character-echo)
          (voices (emacsvox-aural-voice-lock-enabled-p)))
      (with-current-buffer table-cache-buffer-name
        (let ((emacsvox-word-echo words) (emacsvox-character-echo letters)
              (voice-lock-mode voices))
          (save-excursion
            (when (and (table--goto-coordinate table-cell-cache-point-coordinate t t)
                       (> (point) (point-min)))
              (if quoted (emacsvox-speak--inserted-character (preceding-char))
                (emacsvox-post-self-insert-hook)))))))))

(defun emacsvox--advice-*table--cell-self-insert-command-after (&rest _)
  "Apply the document's typing echo preferences inside the current cell."
  (when (ems-interactive-p '*table--cell-self-insert-command)
    (emacsvox-etable--echo-insertion)))

(advice-add
 '*table--cell-self-insert-command :after
 #'emacsvox--advice-*table--cell-self-insert-command-after
 '((name . emacsvox)))

(defun emacsvox--advice-*table--cell-quoted-insert-after (count &rest _)
  "Read the quoted character once after a positive COUNT."
  (when (and (ems-interactive-p '*table--cell-quoted-insert) (> count 0))
    (emacsvox-etable--echo-insertion t)))

(advice-add
 '*table--cell-quoted-insert :after
 #'emacsvox--advice-*table--cell-quoted-insert-after
 '((name . emacsvox)))

(defun emacsvox--advice-*table--cell-newline-before (&rest _)
  "Speak the previous line if line echo is on.\nSee command \\[emacsvox-toggle-line-echo].  Otherwise cue the user to\nthe newly created blank line."
  
  (when (ems-interactive-p '*table--cell-newline)
    (table--finish-delayed-tasks)
    (cond (emacsvox-line-echo (emacsvox-speak-line))
          (t (if tts-stop-immediately (tts-stop))
             (emacsvox-speak-edit-operation 'line-created)))))

(advice-add
 '*table--cell-newline :before
 #'emacsvox--advice-*table--cell-newline-before
 '((name . emacsvox)))

(defun emacsvox--advice-*table--cell-newline-and-indent-around
    (orig-fun &rest args)
  "Speak the previous line if line echo is on.\nSee command \\[emacsvox-toggle-line-echo].\nOtherwise cue user to the line just created."
  (when (ems-interactive-p '*table--cell-newline-and-indent)
    (cond
     (emacsvox-line-echo (emacsvox-speak-line))
     (t
      (tts-speak
       (propertize (format "indent %s" (current-column))
                   'personality 'voice-annotate)))))
  (apply orig-fun args))

(advice-add
 '*table--cell-newline-and-indent :around
 #'emacsvox--advice-*table--cell-newline-and-indent-around
 '((name . emacsvox)))

(defun emacsvox--advice-*table--cell-open-line-after (count &rest _)
  "speak."
  (when (ems-interactive-p '*table--cell-open-line)
    (emacsvox-icon 'open-object)
    (message "Opened %s blank line%s" (if (= count 1) "a" count)
             (if (= count 1) "" "s"))))

(advice-add
 '*table--cell-open-line :after
 #'emacsvox--advice-*table--cell-open-line-after
 '((name . emacsvox)))

;;;  speak cell contents:

(defun emacsvox-etable--read-cell (moving)
  "Read the current cell and include the selection cue when MOVING."
  (table--finish-delayed-tasks)
  (let ((cell (table--probe-cell 'no-error)))
    (unless cell (user-error "Can't identify cell."))
    (let* ((source
            (mapconcat
             (lambda (span)
               (string-trim
                (emacsvox-aural-source-substring (car span) (cdr span))))
             (extract-rectangle-bounds (car cell) (cdr cell)) " "))
           (text (if (string-blank-p source)
                     (emacsvox-table-reader--empty-cell-text "blank")
                   (emacsvox-aural--describe-folds
                    (emacsvox-aural--describe-passwords (string-trim source) t)))))
      (emacsvox-table-reader--submit-source
       (if (eq (get-text-property 0 'emacsvox-aural--folded text) 'cue-only)
           (propertize " " 'emacsvox-aural--folded t)
         text)
       'etable '(:role field :events (focus-entered))
       (if moving 'navigation 'inspection) (when moving 'select-object) 'main))))

(defun emacsvox-etable-speak-cell ()
  "Speak current cell."
  (interactive)
  (emacsvox-etable--read-cell nil))

(cl-loop for target in '(table-forward-cell table-backward-cell)
         for function = (intern (format "emacsvox--advice-%s-around" target))
         do
         (eval
          `(progn
             (defun ,function (original &rest args)
               "Read the destination after an interactive move to another cell."
               (if (not (ems-interactive-p ',target))
                   (apply original args)
                 (let ((start (point)))
                   (prog1 (apply original args)
                     (unless (= start (point))
                       (emacsvox-etable--read-cell t))))))
             (advice-add ',target :around #',function '((name . emacsvox))))))

(provide  'emacsvox-etable)

;;; emacsvox-etable.el ends here

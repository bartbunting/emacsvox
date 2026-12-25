;;; emacsvox-mines.el --- Speech-enable MINES  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2007, 2011, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop mines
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
;; MINES == Minesweeper game in emacs. The game itself provides a
;; fully keyboard driven interface. In addition, Emacsvox provides
;; these additional interactive commands:
;; @itemize @bullet
;; @item @kbd{SPC} Speak current cell.
;; @item @kbd{.} Speak neighbors of current cell.
;; @item @kbd{,} Speak number of marks
;; @item @kbd{a} Move to beginning of row.
;; @item @kbd{e} Move to end of row.
;; @item @kbd{g} Move to specified cell 
;; @item @kbd{s} Move to next uncovered cell.
;; @item @kbd{/} Speak number of remaining uncovered cells.
;; @item @kbd{'} Speaks entire board.
;; @end itemize
;; 
;; Speaking cell neighbors uses appropriate clause boundaries to group
;; related cells --- neighbors are read left-to-right, top-to-bottom.
;; Moving to the left/right edge of the board produces an appropriate
;; auditory icon.

;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'mines "mines" 'no-error)

(defvar mines-flagged-cell-char)
(defvar mines-game-over)
(defvar mines-grid)
(defvar mines-mode-map)
(defvar mines-number-cols)
(defvar mines-number-mines)
(defvar mines-state)
(declare-function mines-current-pos "ext:mines" ())
(declare-function mines-get-neighbours "ext:mines" (idx))
(declare-function mines-goto "ext:mines" (idx))
(declare-function mines-index-2-matrix "ext:mines" (idx))

;;;  Interactive Commands:

(defun emacsvox-mines-speak-cell ()
  "Speak current cell."
  (interactive)
  (let* ((pos (mines-index-2-matrix (mines-current-pos)))
         (row (cl-first pos))
         (column (cl-second pos)))
    (when (= 0 column) (emacsvox-icon 'left))
    (when (= 7 column) (emacsvox-icon 'right))
    (when (or (= row 0) (= row 7)) (emacsvox-icon 'large-movement))
    (tts-speak
     (format "%c in row %s column %s" (following-char) row column))))

(defun emacsvox-mines-speak-uncovered-count ()
  "Speak number of uncovered cells."
  (interactive)
  
  
  (tts-speak
   (format "%d mines with %d uncovered cells remaining."
           mines-number-mines (cl-count-if #'null mines-state))))

(defun emacsvox-mines-jump-to-uncovered-cell (from-beginning)
  "Jump to next uncovered cell. With interactive prefix-arg, jump
to beginning of board before searching."
  (interactive "P")
  (when from-beginning (mines-goto 0))
  (forward-char 1)
  (let ((found (search-forward "."nil t)))
    (when found (backward-char 1))
    (if found
        (emacsvox-mines-speak-cell)
      (message "No uncovered cell here. "))))

(defun emacsvox-mines-goto (index)
  "Move to specified cell."
  (interactive "nCell: ")
  (mines-goto index)
  (emacsvox-mines-speak-cell))

(defun emacsvox-mines-speak-mark-count  ()
  "Count and speak number of marks."
  (interactive)
  
  (let ((count 0) ;;; fix over-counting 
        (m (format "%c" mines-flagged-cell-char)))
    (save-excursion
      (goto-char (point-min))
      (while (search-forward  m nil t) (cl-incf count) (forward-char 1)))
    (message "%d marks" count)))
(defun emacsvox-mines-speak-board ()
  "Speak the board."
  (interactive)
  
  (let ((cells nil))
    (save-excursion
      (setq cells
            (cl-loop
             for i from 0 to (1- (length mines-state)) collect
             (progn
               (mines-goto i)
               (let ((v (aref mines-state i))
                     (n (aref mines-grid i)))
                 (cond
                  ((and (null v)(get-text-property (point) 'flag))
                   " M")
                  ((null v) "dot")
                  ((and v (numberp n))  (format "%d" n))
                  ((eq '@ v)  "at")
                  (t (message "Should not  get here"))))))))
    (tts-speak-list cells mines-number-cols)))

(defun emacsvox-mines-init ()
  "Setup additional keys for playing minesweeper."
  
  (setq mines-flagged-cell-char ?M)
  (cl-loop
   for b in
   '(("." emacsvox-mines-speak-neighbors)
     ("," emacsvox-mines-speak-mark-count)
     ("SPC" emacsvox-mines-speak-cell)
     ("/" emacsvox-mines-speak-uncovered-count)
     ("'" emacsvox-mines-speak-board)
     ("a" emacsvox-mines-beginning-of-row)
     ("e" emacsvox-mines-end-of-row)
     ("g" emacsvox-mines-goto)
     ("s" emacsvox-mines-jump-to-uncovered-cell))
   do
   (define-key mines-mode-map (kbd (cl-first b)) (cl-second b))))

(eval-after-load  "mines"
  `(progn (emacsvox-mines-init)))

(defun emacsvox-mines-cell-flagged-p (c)
  "Predicate to check if cell at index c is flagged."
  (save-excursion
    (mines-goto c)
    (get-text-property (point) 'flag)))

(defun emacsvox-mines-speak-neighbors ()
  "Speak neighboring cells in sorted order."
  (interactive)
  
  (let* ((current (mines-current-pos))
         (cells (sort (mines-get-neighbours current) #'<))
         (pos (mines-index-2-matrix current))
         (row (cl-first pos))
         (count (length cells))
         (values (mapcar #'(lambda (c) (aref mines-state c)) cells))
         (numbers (mapcar #'(lambda (c) (aref mines-grid c)) cells))
         (result nil)
         (group nil))
    (cl-loop
     for c in cells
     and v in values
     and n in numbers do
     (cond
      ((and (null v) (emacsvox-mines-cell-flagged-p c))
       (push "M" result))
      ((null v) (push "dot" result))
      ((and v (numberp n)) (push (format "%d" n) result))
      ((eq '@ v) (push "at" result))
      (t (message "Should not  get here"))))
    (setq
     group
     (cond
      ((and (= 3 count) (= 0 row)) ;;; top corners
       '(1 2))
      ((and (= 3 count) (= 7 row)) ;;; bottom corners
       '(2 1))
      ((and (= 5 count) (= 0 row)) ;;; top
       '(2 3))
      ((and (= 5 count) (= 7 row)) ;;; bottom
       '(3 2))
      ((= 5 count) ;;; left/right edge
       '(2 1 2))
      (t '(3 2 3))))
    (tts-speak-list (nreverse result) group)))
(defun emacsvox-mines-beginning-of-row  ()
  "Move to beginning of row"
  (interactive)
  (let ((row (cl-first (mines-index-2-matrix (mines-current-pos)))))
    (mines-goto (* row mines-number-cols))
    (emacsvox-mines-speak-cell)))

(defun emacsvox-mines-end-of-row  ()
  "Move to end of row"
  (interactive)
  (let ((row (cl-first (mines-index-2-matrix (mines-current-pos)))))
    (mines-goto (+ (1- mines-number-cols)(* row mines-number-cols)))
    (emacsvox-mines-speak-cell)))

;;;  Advice Interactive Commands

(defvar emacsvox-mines--advice nil
  "Current Mines targets and their native advice functions.")
(setq emacsvox-mines--advice nil)

(defun emacsvox--advice-mines-after (&rest _)
  "speak."
  (when (ems-interactive-p 'mines)
    (tts-speak "New Minesweeper game") (emacsvox-icon 'open-object)))

(push '(mines :after emacsvox--advice-mines-after)
      emacsvox-mines--advice)

(dolist (target '(mines-go-down mines-go-left mines-go-right mines-go-up))
  (let ((advice-function
         (intern (format "emacsvox--advice-%s-after" target))))
    (eval
     `(defun ,advice-function (&rest _)
        ,(format "Speak the cell selected by `%s'." target)
        (when (ems-interactive-p ',target)
          (emacsvox-mines-speak-cell))))
    (push (list target :after advice-function) emacsvox-mines--advice)))

(defun emacsvox--advice-mines-dig-after (&rest _)
  "speak."
  (when (ems-interactive-p 'mines-dig)
    (emacsvox-icon 'open-object)
    (unless mines-game-over (emacsvox-mines-speak-cell))))

(push '(mines-dig :after emacsvox--advice-mines-dig-after)
      emacsvox-mines--advice)

(defun emacsvox--advice-mines-flag-cell-after (&rest _)
  "speak."
  (when (ems-interactive-p 'mines-flag-cell)
    (if (eq t (aref mines-grid (mines-current-pos)))
        (emacsvox-icon 'close-object)
      (emacsvox-icon 'mark-object))
    (emacsvox-mines-speak-cell)))

(push '(mines-flag-cell :after emacsvox--advice-mines-flag-cell-after)
      emacsvox-mines--advice)

(defun emacsvox--advice-mines-game-over-after (&rest _)
  "Play the shutdown icon when an interactive dig ends the game."
  (when (ems-interactive-p 'mines-dig)
    (emacsvox-icon 'shutdown)))

(push '(mines-game-over :after emacsvox--advice-mines-game-over-after)
      emacsvox-mines--advice)

(defun emacsvox--advice-mines-game-completed-after (&rest _)
  "Provide an auditory icon." (emacsvox-icon 'task-done))

(push '(mines-game-completed :after
        emacsvox--advice-mines-game-completed-after)
      emacsvox-mines--advice)

(defun emacsvox-mines--install-advice ()
  "Install native advice after Mines loads."
  (dolist (entry emacsvox-mines--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target where function '((name . emacsvox)))))))

(with-eval-after-load 'mines
  (emacsvox-mines--install-advice))

(provide 'emacsvox-mines)

;;; emacsvox-mines.el ends here

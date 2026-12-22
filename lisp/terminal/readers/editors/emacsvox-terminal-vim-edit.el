;;; emacsvox-terminal-vim-edit.el --- Interpret Vim edits and Visual selections  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Emacsvox contributors
;; Maintainer: Emacsvox contributors
;; Keywords: accessibility, terminals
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

;; Confirm changes from the rendered text, including yanks and replays.
;; Track both the active anchor and the last known endpoints for gv.

;;; Code:

(require 'emacsvox-terminal-vim-command)
(require 'emacsvox-terminal-vim-motion)
(require 'emacsvox-terminal-comparison)
(eval-when-compile (require 'cl-lib))

(defvar-local emacsvox-terminal--vim-anchor nil
  "File or screen coordinates at the observed start of a Visual selection.")
(defvar-local emacsvox-terminal--vim-last-selection nil
  "Mode and endpoints of the last observed Visual selection, for gv.")

(defun emacsvox-terminal--vim-normal-edit (keys a b i j next status)
  "Describe a Normal command in KEYS using rows A, B, indexes I, J and NEXT.
STATUS contains Vim's rendered command row."
  (setq keys (emacsvox-terminal--vim-command-tail keys))
  (let ((a (string-trim-right a)) (b (string-trim-right b))
        (command (when (cl-every #'characterp keys) (apply #'string keys))))
    (when command
      (cond
       ((and (or (and (length= keys 2) (eq (car keys) ?r)) (equal command "~"))
             (< i (length a)) (< i (length b)) (/= (aref a i) (aref b i))
             (or (equal command "~") (= (cadr keys) (aref b i)))
             (equal (substring a 0 i) (substring b 0 i))
             (equal (substring a (1+ i)) (substring b (1+ i))))
        (if (equal command "~")
            (list (if (= (upcase (aref b i)) (aref b i)) 'uppercase 'lowercase)
                  (emacsvox-terminal--editor-character (aref b i)))
          (format "Replaced %s with %s" (emacsvox-terminal--editor-character (aref a i))
                  (emacsvox-terminal--editor-character (aref b i)))))
       ((and (member command '("D" "d$")) (< i (length a)) (equal (string-trim-right (substring a 0 i)) b))
        (emacsvox-terminal--editor-deletion (substring a i)))
       ((and (equal command "diw") (<= j i) (< i (length a)))
        (let ((end (+ j (- (length a) (length b)))))
          (when (and (< i end) (<= end (length a))
                     (equal b (concat (substring a 0 j) (substring a end))))
            (emacsvox-terminal--editor-deletion (substring a j end)))))
       ((and (string-match-p (rx string-start (+ digit) "dd" string-end) command)
             (string-match (rx string-start (group (+ digit)) " fewer lines" string-end)
                           (plist-get status :text)))
        (list 'deletion (format "%s lines deleted, %s" (match-string 1 (plist-get status :text))
                                (emacsvox-terminal--editor-row-text b))))
       ((and (equal command "J") next (not (equal a b)) (string-prefix-p a b)
             (string-suffix-p (string-trim next) b))
        (concat "Joined, " (emacsvox-terminal--editor-row-text b)))
       ((and (member command '(">>" "<<")) (not (equal a b))
             (equal (string-trim-left a) (string-trim-left b)))
        (list 'indent (format "Column %d" (1+ (- (string-width b) (string-width (string-trim-left b)))))))))))

(defun emacsvox-terminal--vim-edit (keys old new before after inserting status)
  "Describe an edit confirmed between OLD and NEW at BEFORE and AFTER.
INSERTING means the visible mode or command prompt accepts text.
STATUS describes the command row on NEW."
  (let* ((key (car (last keys))) (row (plist-get before :row)) (target (plist-get after :row))
         (a (plist-get before :line)) (b (plist-get after :line))
         (i (plist-get before :index)) (j (plist-get after :index))
         (window (plist-get after :text-window))
         (next (emacsvox-terminal--editor-line old (1+ row) window))
         (same-row (= row target))
         (delete-word (and (not inserting) (eq (car (last keys 2)) ?d)
                           (memq key '(?w ?W ?e ?E ?b ?B))))
         (change (and same-row (emacsvox-terminal--sequence-change (string-trim-right a)
                                                             (string-trim-right b)))))
    (cond
     ((and (not inserting) same-row
           (emacsvox-terminal--vim-normal-edit keys a b i j next status)))
     ((and same-row (equal (plist-get status :mode) "Insert")
           (memq key '(21 23)) (< j i) (<= i (length a))
           (equal (string-trim-right (concat (substring a 0 j) (substring a i)))
                  (string-trim-right b)))
      (emacsvox-terminal--editor-deletion (substring a j i)))
     ((and (equal (plist-get status :mode) "Insert") (memq key '(9 tab))
           (emacsvox-terminal--editor-indent-p before after))
      (list 'indent (format "Column %d" (or (cdr (plist-get status :ruler)) (1+ (plist-get after :column))))))
     ((and (not inserting) (memq key '(?x ?X)) same-row
           (string-empty-p (string-trim a)) (not (string-empty-p (string-trim b))))
      ;; A terminal can leave a row empty until Vim edits it after closing a split.
      (concat "Current row, " (emacsvox-terminal--editor-row-text b)))
     ((and (not inserting) (equal (emacsvox-terminal--vim-command-tail keys) '(?x))
           same-row (= j (1- i)) (<= i (length a))
           (string-match-p (rx string-start (* space) string-end) (substring a i))
           (equal (string-trim-right a) (string-trim-right b)))
      ;; Normal x steps back when it removes the last character.  The
      ;; final space can be indistinguishable from terminal padding.
      (emacsvox-terminal--editor-deletion " "))
     ((and (eq key 'backspace) (equal (plist-get status :mode) "Insert")
           same-row (< j i) (<= i (length a)) (equal a b)
           (string-match-p (rx string-start (+ space) string-end) (substring a j)))
      ;; Erasing trailing spaces can leave identical blank terminal cells.
      (emacsvox-terminal--editor-deletion (substring a j i)))
     ((and (or delete-word (memq key '(backspace delete ?x ?X)))
           (or (not inserting) (memq key '(backspace delete)))
           same-row (not (equal a b)))
      (emacsvox-terminal--editor-row-deletion before after (memq key '(backspace ?X ?b ?B))))
     ((and inserting (eq key 'backspace) (emacsvox-terminal--editor-joined-p before after))
      (emacsvox-terminal--editor-deletion "\n"))
     ((and inserting (eq key 'return)
           (when-let* ((line (emacsvox-terminal--editor-split-line before after old new)))
             (list 'new-line line))))
     ((and (not inserting) (equal (last keys 2) '(?d ?d))
           (or (and same-row next (equal (string-trim-right b) (string-trim-right next)))
               (and (= (1+ target) row)
                    (equal b (emacsvox-terminal--editor-line old target window)))))
      (list 'deletion (emacsvox-terminal--editor-row-text a)))
     ((and (not inserting) (memq key '(?p ?P)))
      (when-let* ((added
                   (cond
                    ((and change (= (plist-get change :start) (plist-get change :old-end)))
                     (substring b (plist-get change :start) (plist-get change :new-end)))
                    ((and (or (= target (1+ row)) (and same-row change))
                          (equal (emacsvox-terminal--editor-line old target window)
                                 (emacsvox-terminal--editor-line new (1+ target) window))) b))))
        (list 'paste (emacsvox-terminal--editor-row-text added))))
     ((and (not inserting) (memq key '(?u 18 ?.)) (or change (not same-row)))
      (if (eq key ?.) (concat "Repeated change, " (emacsvox-terminal--editor-row-text b))
        (list 'row (emacsvox-terminal--editor-row-text b)))))))

(defun emacsvox-terminal--vim-yank-feedback (keys before after from to normal)
  "Check a yank in KEYS against cursors BEFORE and AFTER and footers FROM and TO.
NORMAL records an earlier confirmed Normal mode action."
  (when-let* ((command (emacsvox-terminal--vim-yank-command (emacsvox-terminal--vim-command-tail keys)))
              ((not (plist-get to :pending-yank)))
              ((not (or (plist-get from :mode) (plist-get to :mode) (plist-get from :prompt)
                        (plist-get to :prompt) (plist-get to :message))))
              ((or normal (plist-get to :ruler) (plist-get from :pending-yank)))
              ((= (plist-get before :row) (plist-get after :row)))
              (line (plist-get before :line))
              (motion (car command)) (count (cdr command))
              (index (plist-get before :index))
              ((or (memq motion '(?0 ?^)) (= index (plist-get after :index))))
              ((or (equal (string-trim-right line) (string-trim-right (plist-get after :line)))
                   (and (memq motion '(?0 ?^)) (plist-get from :ruler) (plist-get to :ruler)
                        (= (car (plist-get from :ruler)) (car (plist-get to :ruler)))))))
    (let* ((status (plist-get to :text))
           (label
            (cond
             ((and (string-match-p (rx string-start (+ digit) " lines yanked" string-end) status)
                   (not (equal status (plist-get from :text)))) status)
             ((and (> count 1) (memq motion '(?y ?w ?$)))
              (format (pcase motion (?y "Yank %d lines") (?w "Yank %d words") (?$ "Yank through %d lines")) count))
             ((eq motion ?y) (concat "Yank line, " (emacsvox-terminal--editor-row-text line)))
             ((eq motion ?w) (concat "Yank word, " (emacsvox-terminal--vim-word (substring line index) 0 nil)))
             (t
              (let* ((direction (pcase motion (?$ "end") (?0 "start") (?^ "first nonblank")))
                     (label (concat "Yank to " direction))
                     (ruler (plist-get from :ruler))
                     (left-visible (and ruler (= (cdr ruler) (1+ (plist-get before :column)))))
                     (target (pcase motion
                               (?$ (length line))
                               (?0 (and left-visible 0))
                               (?^ (and left-visible (string-match "[^ ]" line)))))
                     (text (and target (/= index target)
                                (substring line (min index target) (max index target)))))
                (if (and text (not (and (eq motion ?$) (string-blank-p text))))
                    (concat label ", " (emacsvox-terminal--editor-row-text
                                        (if (eq motion ?$) text (emacsvox-terminal--vim-selection-row-text text))))
                  label))))))
      (list 'copy label))))

(defun emacsvox-terminal--vim-replay-result (label old new before after from to)
  "Describe the visible result of LABEL between OLD and NEW.
BEFORE and AFTER are cursor views.  FROM and TO describe their command rows."
  (if (or (not (equal before after)) (not (equal (plist-get from :ruler) (plist-get to :ruler))))
      (concat label ", " (emacsvox-terminal--editor-row-text (plist-get after :line)))
    (let ((window (plist-get after :text-window)) changes)
      (dotimes (row (emacsvox-terminal--vim-status-index new))
        (let ((a (emacsvox-terminal--editor-line old row window)) (b (emacsvox-terminal--editor-line new row window)))
          (when (and a b (not (equal (string-trim-right a) (string-trim-right b))))
            (push (cons (1+ row) b) changes))))
      (when changes
        (let ((first (car (last changes))))
          (format "%s, %d visible %s changed. Row %d, %s" label (length changes)
                  (if (length= changes 1) "row" "rows") (car first)
                  (emacsvox-terminal--editor-row-text (cdr first))))))))

(defun emacsvox-terminal--vim-selection (mode position visible status)
  "Describe the selected extent using Vim's STATUS, anchor and VISIBLE rows."
  (let* ((anchor (and (eq (car position) (car emacsvox-terminal--vim-anchor))
                      emacsvox-terminal--vim-anchor))
         (rows (and anchor (1+ (abs (- (nth 1 position) (nth 1 anchor))))))
         (cols (and anchor (1+ (abs (- (nth 2 position) (nth 2 anchor))))))
         (text (plist-get status :text)))
    ;; A restored selection may have started outside the visible window.
    (cond
     ((string-suffix-p "line" mode)
      (when (string-match (rx "--" (+ blank) (group (+ digit)) string-end) text)
        (setq rows (string-to-number (match-string 1 text)))))
     ((string-suffix-p "block" mode)
      (when (string-match (rx "--" (+ blank) (group (+ digit)) "x" (group (+ digit)) string-end) text)
        (setq rows (string-to-number (match-string 1 text))
              cols (string-to-number (match-string 2 text))))))
    (cond ((string-suffix-p "block" mode)
           (when (and rows cols) (format "Selection, %d by %d" rows cols)))
          ((or (string-suffix-p "line" mode) (and rows (> rows 1)))
           (when rows (format "%d %s selected" rows (if (= rows 1) "line" "lines"))))
          ((and rows cols)
           (when (and (length= visible 1) (not (string-empty-p (car visible))))
             (setq cols (string-width (car visible))))
           (format "%d %s selected" cols (if (= cols 1) "column" "columns"))))))

(defun emacsvox-terminal--vim-forget-selection (&optional all)
  "Forget the saved endpoints for gv. With ALL release the active anchor too."
  (setq emacsvox-terminal--vim-last-selection nil)
  (when all (setq emacsvox-terminal--vim-anchor nil)))

(defun emacsvox-terminal--vim-update-selection (keys baseline previous to after)
  "Track entry to and exit from selection mode after KEYS.
Compare BASELINE and its PREVIOUS footer with footer TO and cursor AFTER."
  (let ((mode (plist-get to :mode)) (prior-mode (plist-get previous :mode)))
    (unless (equal mode prior-mode)
      (let ((selecting (rx string-start (or "Visual" "Select"))))
        (cond
         ((and prior-mode (string-match-p selecting prior-mode)
               (not (and mode (string-match-p selecting mode))))
          (setq emacsvox-terminal--vim-last-selection
                (when-let* ((anchor emacsvox-terminal--vim-anchor)
                            (point (emacsvox-terminal--vim-point baseline previous)))
                  (list prior-mode (emacsvox-terminal--vim-selection-position previous point) anchor))
                emacsvox-terminal--vim-anchor nil))
         ((and after mode (string-match-p selecting mode)
               (not (and prior-mode (string-match-p selecting prior-mode))))
          (let ((position (emacsvox-terminal--vim-selection-position to after)))
            (setq emacsvox-terminal--vim-anchor
                  (if (equal (last keys 2) '(?g ?v))
                      (pcase emacsvox-terminal--vim-last-selection
                        (`(,(pred (equal mode)) ,(pred (equal position)) ,anchor) anchor))
                    position)))))))))

(defun emacsvox-terminal--vim-visual-edit (key old after)
  "Describe the yank or deletion by KEY using OLD and the cursor AFTER."
  (if (eq key ?y)
      (list 'copy "Yanked selection")
    (let* ((window (plist-get after :text-window)) (row (plist-get after :row))
           (line (plist-get after :line)) (original (emacsvox-terminal--editor-line old row window))
           (change (and original (emacsvox-terminal--sequence-change
                                  (string-trim-right original) (string-trim-right line)))))
      (when change
        (if (= (plist-get change :start) (plist-get change :new-end))
            (emacsvox-terminal--editor-deletion (substring original (plist-get change :start)
                                                   (plist-get change :old-end)))
          (list 'deletion (concat "Selection deleted. " (emacsvox-terminal--editor-row-text line))))))))

(defun emacsvox-terminal--vim-selection-move (keys new before after from to mode)
  "Describe movement in selection MODE on NEW after KEYS.
BEFORE and AFTER are cursors. FROM and TO are the observed footers."
  (when (eq (car (last keys)) ?o)
    (setq emacsvox-terminal--vim-anchor (emacsvox-terminal--vim-selection-position from before)))
  (let* ((rows (emacsvox-terminal--vim-selection-rows new to emacsvox-terminal--vim-anchor))
         (position (emacsvox-terminal--vim-selection-position to after))
         (extent (emacsvox-terminal--vim-selection mode position rows to)))
    (when extent
      (list 'navigation
            (if (and rows (<= (length rows) 2)
                     emacsvox-terminal--vim-anchor
                     (< (abs (- (nth 1 position) (nth 1 emacsvox-terminal--vim-anchor))) 2)
                     (<= (apply #'+ (mapcar #'length rows)) 48))
                (concat extent ", " (string-join (mapcar #'emacsvox-terminal--vim-selection-row-text rows) ". "))
              extent)))))

(provide 'emacsvox-terminal-vim-edit)
;;; emacsvox-terminal-vim-edit.el ends here

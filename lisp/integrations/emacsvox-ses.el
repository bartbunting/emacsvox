;;; emacsvox-ses.el --- Speech-enable ses -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, ses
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
;; ses implements a simple spread sheet and is part of Emacs
;; This module speech-enables ses
;;; Code:

;;  required modules

;;; Code:
(require 'emacsvox-preamble)
(require 'emacsvox-aural-submission)
(require 'emacsvox-advice-editing)
(require 'emacsvox-table-speech)
(require 'cursor-sensor)
(require 'ses)

(defvar emacsvox--message-presenter)
(defvar emacsvox--quiet-progress-text)
(defvar ses--curcell)

(defvar ses--cells)
(defvar ses--named-cell-hashmap)
(defvar ses--numrows)
(defvar ses--numcols)

;;;  emacsvox ses accessors 

;; these additional accessors are defined in terms of the
;; earlier helpers by Emacsvox.
(defun emacsvox-ses-current-cell-symbol ()
  "Return symbol for current cell."
  (or 
   (get-text-property (point) 'cursor-intangible)
   (get-text-property (point) 'intangible)))

(defun emacsvox-ses-current-cell-value ()
  "Return current cell value."
  
  (ses-cell-value
   (car (ses-sym-rowcol (emacsvox-ses-current-cell-symbol)))
   (cdr (ses-sym-rowcol (emacsvox-ses-current-cell-symbol)))))

(defun emacsvox-ses-get-cell-value-by-name (cell-name)
  "Return current  value of cell specified by name."
  
  (ses-cell-value
   
   (car (ses-sym-rowcol cell-name))
   (cdr (ses-sym-rowcol cell-name))))

(defun emacsvox-ses--print-range (name)
  "Find NAME in the print area, excluding the space or newline between cells."
  (let ((coord (ses-sym-rowcol name)))
    (save-excursion
      (ses-goto-print (car coord) (cdr coord))
      (when (eq name (emacsvox-ses-current-cell-symbol))
        (cons (point) (1- (next-single-property-change
                           (point) 'cursor-intangible nil (point-max))))))))

(defun emacsvox-ses--marked-value-p (value)
  "Return non-nil if VALUE carries a speech mark SES removes on printing."
  (and (stringp value)
       (or (text-property-not-all 0 (length value) 'personality nil value)
           (emacsvox-aural--marked-string-p value))))

(defun emacsvox--advice-ses-print-cell-after (row col)
  "Restore speech marks in the printed cell at ROW and COL."
  (let ((value (ses-cell-value row col)))
    (when (emacsvox-ses--marked-value-p value)
      (when-let* ((range (emacsvox-ses--print-range (ses-cell-symbol row col))))
        (with-silent-modifications
          (emacsvox--mark-printed-value (car range) (cdr range) value))))))

(advice-add 'ses-print-cell :after #'emacsvox--advice-ses-print-cell-after)

(defun emacsvox--advice-ses-setup-after ()
  "Retain speech marks when SES rebuilds its read-only print area."
  (let ((pos (point-min)) name)
    (with-silent-modifications
      (while (setq name (get-text-property pos 'cursor-intangible))
        (let ((end (next-single-property-change pos 'cursor-intangible nil (point-max)))
              (value (symbol-value name)))
          (when (emacsvox-ses--marked-value-p value)
            (emacsvox--mark-printed-value pos (1- end) value))
          (setq pos end))))))

(advice-add 'ses-setup :after #'emacsvox--advice-ses-setup-after)

;;;  emacsvox ses summarizers 

(defun emacsvox-ses--value-text (name)
  "Read NAME's complete value with the printed cell's voices and marks."
  (let* ((value (format "%s" (emacsvox-ses-get-cell-value-by-name name)))
         (range (emacsvox-ses--print-range name)))
    (or (when range
          (let* ((printed (emacsvox-aural-source-substring (car range) (cdr range)))
                 (start (string-search value printed)))
            (cond
             (start (substring printed start (+ start (length value))))
             ;; A number or custom print format can change the spelling.
             ((emacsvox-aural--marked-string-p printed)
              (propertize value 'emacsvox-aural--password-source t)))))
        value)))

(defun emacsvox-ses--selectable-column (row column step)
  "Skip cells in ROW covered by another cell, starting at COLUMN.
Move by STEP until reaching a selectable column or the edge."
  (while (and (< -1 column ses--numcols)
              (eq (ses-cell-value row column) '*skip*))
    (setq column (+ column step)))
  (and (< -1 column ses--numcols) column))

(defun emacsvox-ses--description (name)
  "Describe the value of NAME, including empty or covered cells."
  (let ((value (emacsvox-ses-get-cell-value-by-name name)))
    (cond
     ((or (null value) (and (stringp value) (string-blank-p value)))
      (emacsvox-table-reader--empty-cell-text "blank"))
     ((eq value '*skip*)
      (let* ((coord (ses-sym-rowcol name))
             (owner (emacsvox-ses--selectable-column (car coord) (cdr coord) -1)))
        (if owner (format "covered by %s" (ses-cell-symbol (car coord) owner))
          "covered")))
     (t (emacsvox-ses--value-text name)))))

(defun emacsvox-ses--present (cell-name &optional icon)
  "Read CELL-NAME and its value with an optional ICON."
  (if (not (and (derived-mode-p 'ses-mode) (ses-is-cell-sym-p cell-name)))
      (message "No cell here")
    (let ((text (format "%s: %s" cell-name (emacsvox-ses--description cell-name))))
      (if icon
          (emacsvox-aural-submit
           text :module 'ses
           :occasion (pcase icon ('task-done 'state-change)
                       ('modified-object 'edit) (_ 'navigation))
           :compatibility-actions (list (emacsvox-aural-compatibility-icon icon)))
        (tts-speak text)))))

(defun emacsvox-ses-summarize-cell (cell-name)
  "Summarize specified  cell."
  (interactive
   (list
    (read-minibuffer "Cell: ")))
  (emacsvox-ses--present cell-name))

(defun emacsvox-ses-summarize-current-cell (&rest _ignore)
  "Summarize current cell."
  (interactive)
  (emacsvox-ses-summarize-cell
   (emacsvox-ses-current-cell-symbol)))

;;;  advice internals

;;;  new navigation commands 

(defun emacsvox-ses--move (rows columns)
  "Move by ROWS and COLUMNS in the print area and read the destination."
  (let* ((cell (emacsvox-ses-current-cell-symbol))
         (coordinates (or (ses-sym-rowcol cell) (user-error "No cell here")))
         (row (+ (car coordinates) rows))
         ;; A vertical step reaches the owner of a spanning field.
         ;; Horizontal steps cross the entire field in either direction.
         (column (and (< -1 row ses--numrows)
                      (emacsvox-ses--selectable-column
                       row (+ (cdr coordinates) columns) (if (> columns 0) 1 -1)))))
    (unless column (user-error "Edge of spreadsheet"))
    (ses-goto-print row column)
    (emacsvox-ses-summarize-current-cell)))

(defun emacsvox-ses-forward-column-and-summarize ()
  "Move to next column and summarize."
  (interactive)
  (emacsvox-ses--move 0 1))

(defun emacsvox-ses-backward-column-and-summarize ()
  "Move to previous column and summarize."
  (interactive)
  (emacsvox-ses--move 0 -1))

(defun emacsvox-ses-forward-row-and-summarize ()
  "Move to next row and summarize."
  (interactive)
  (emacsvox-ses--move 1 0))

(defun emacsvox-ses-backward-row-and-summarize ()
  "Move to previous row  and summarize."
  (interactive)
  (emacsvox-ses--move -1 0))

;;;  advice interactive commands

(defun emacsvox-ses-setup ()
  "Setup SES for use with emacsvox."
  
  )

(defun emacsvox-ses--destination ()
  "Return the cell that will receive the cursor on redisplay."
  (let* ((window (selected-window))
         ;; SES steps one character.  The cursor leaves the rest of
         ;; the cell just before redisplay, after post-command hooks.
         (destination
          (and cursor-intangible-mode (not cursor-sensor-inhibit)
               (eq (window-buffer window) (current-buffer))
               (integerp (window-parameter window 'cursor-intangible--last-point))
               (cursor-sensor-tangible-pos (point) window))))
    (save-excursion
      (when destination (goto-char destination))
      (emacsvox-ses-current-cell-symbol))))

(defun emacsvox--advice-ses-forward-or-insert-after (&optional count)
  "Read the cell that will receive the cursor after Tab."
  (when (and (ems-interactive-p 'ses-forward-or-insert)
             (> (or count 1) 0))
    (emacsvox-ses--present (emacsvox-ses--destination) 'large-movement)))

(advice-add 'ses-forward-or-insert :after
            #'emacsvox--advice-ses-forward-or-insert-after)

(dolist (command '(left-char right-char backward-char forward-char
                   next-line previous-line beginning-of-line move-beginning-of-line
                   end-of-line move-end-of-line ses-end-of-line))
  (let ((target command))
    (advice-add
     target :after
     (lambda (&rest args)
       ;; Keep ordinary reading outside the print area and when the
       ;; cursor can move among individual characters within a cell.
       (when (and (eq ems--interactive-fn-name target)
                  (derived-mode-p 'ses-mode)
                  cursor-intangible-mode (not cursor-sensor-inhibit))
         (when-let* ((name (emacsvox-ses--destination))
                     ((ses-is-cell-sym-p name))
                     ((ems-interactive-p target))
                     ((not (equal (car args) 0))))
           (emacsvox-ses--present
            name (cond
                  ((memq target '(beginning-of-line move-beginning-of-line)) 'left)
                  ((memq target '(end-of-line move-end-of-line ses-end-of-line)) 'right)
                  (t 'select-object))))))
     ;; Claim only SES moves before the shared line or character reader.
     '((name . emacsvox-ses-movement) (depth . 10)))))

(defun emacsvox-ses--present-range (range icon)
  "Announce the endpoints of RANGE with ICON."
  (emacsvox-aural-submit
   (format "%s to %s" (car range) (cdr range))
   :module 'ses :occasion 'state-change
   :compatibility-actions (list (emacsvox-aural-compatibility-icon icon))))

(defun emacsvox-ses--mark-after ()
  "Read the range selected by the interactive row or column command."
  (when (or (ems-interactive-p 'ses-mark-row) (ems-interactive-p 'ses-mark-column))
    (let ((range (ses--curcell)))
      (when (consp range)
        (emacsvox-ses--present-range range 'mark-object)))))

(advice-add 'ses-mark-row :after #'emacsvox-ses--mark-after)
(advice-add 'ses-mark-column :after #'emacsvox-ses--mark-after)

(defconst emacsvox-ses--edit-progress
  '("Inserting row..." "Inserting column..." "Deleting column..."
    "Collecting named cell in deleted rows..." "Relocating formulas..."
    "Relocating variables..." "Finding cells..." "Reprinting...")
  "SES progress messages covered by one row or column edit.")

(defun emacsvox-ses--resize (target original args)
  "Report the change in sheet size after TARGET runs ORIGINAL with ARGS."
  (if (not (eq ems--interactive-fn-name target))
      (apply original args)
    (let* ((outer emacsvox--message-presenter)
           (emacsvox--message-presenter
            (lambda (arguments output)
              (or (and (equal (car arguments) "%sdone")
                       (member (cadr arguments) emacsvox-ses--edit-progress))
                  (and outer (funcall outer arguments output)))))
           (emacsvox--quiet-progress-text emacsvox-ses--edit-progress)
           (rows ses--numrows) (cols ses--numcols))
      ;; Tab already reads the cell that receives the cursor.
      (if (eq target 'ses-forward-or-insert)
          (apply original args)
        (ems-interactive-p target)
        (prog1 (apply original args)
          (let* ((rowp (/= rows ses--numrows))
                 (delta (if rowp (- ses--numrows rows) (- ses--numcols cols)))
                 (count (abs delta))
                 (name (emacsvox-ses--destination)))
            (when (> count 0)
              (emacsvox-aural-submit
               (concat (format "%s %d %s%s" (if (> delta 0) "Inserted" "Deleted")
                               count (if rowp "row" "column") (if (= count 1) "" "s"))
                       (when (ses-is-cell-sym-p name)
                         (format ", %s: %s" name (emacsvox-ses--description name))))
               :module 'ses :occasion 'edit
               :compatibility-actions
               (list (emacsvox-aural-compatibility-icon
                      (if (> delta 0) 'open-object 'delete-object)))))))))))

(dolist (command '(ses-insert-row ses-delete-row ses-append-row-jump-first-column
                   ses-insert-column ses-delete-column ses-forward-or-insert))
  (let ((target command))
    (advice-add target :around
                (lambda (original &rest args)
                  (emacsvox-ses--resize target original args))
                '((name . emacsvox-ses-resize)))))

(defun emacsvox-ses--clear (original &rest args)
  "Report only cells whose formula or printer ORIGINAL cleared with ARGS."
  (if (not (or (ems-interactive-p 'ses-clear-cell-forward)
               (ems-interactive-p 'ses-clear-cell-backward)))
      (apply original args)
    ;; A counted step can revisit the same cell before redisplay.
    (let ((clear (symbol-function 'ses-clear-cell))
          cleared)
      (prog1
          (cl-letf (((symbol-function 'ses-clear-cell)
                     (lambda (row col)
                       (let ((changed (or (ses-cell-formula row col)
                                          (ses-cell-printer row col))))
                         (prog1 (funcall clear row col)
                           (when (and changed (not (ses-cell-formula row col))
                                      (not (ses-cell-printer row col)))
                             (push (ses-cell-symbol row col) cleared)))))))
            (apply original args))
        (when cleared
          (emacsvox-aural-submit
           (if (cdr cleared) (format "Cleared %d cells" (length cleared))
             (format "Cleared %s" (car cleared)))
           :module 'ses :occasion 'edit
           :compatibility-actions (list (emacsvox-aural-compatibility-icon 'delete-object))))))))

(advice-add 'ses-clear-cell-forward :around #'emacsvox-ses--clear)
(advice-add 'ses-clear-cell-backward :around #'emacsvox-ses--clear)

(defvar emacsvox-replace--template)
(defvar ses-read-string-history)
(declare-function emacsvox-replace--read-template "emacsvox-advice-search")
(declare-function emacsvox-replace--mark-template "emacsvox-advice-search")

(defun emacsvox-ses--printed (text values)
  "Keep the speech marks of VALUES on their printed forms in TEXT."
  (if (not (and (stringp text)
                (cl-some (lambda (value)
                           (or (emacsvox-ses--marked-value-p value)
                               (emacsvox-aural--private-printed-value-p value)))
                         values)))
      text
    (with-temp-buffer
      (insert (substring-no-properties text))
      (dolist (value values)
        (emacsvox--mark-printed-value (point-min) (point-max) value))
      (buffer-string))))

(defun emacsvox-ses--read-string (original &rest args)
  "Keep speech marks on the string entered through ORIGINAL with ARGS."
  (if (not (eq (nth 2 args) 'ses-read-string-history))
      (apply original args)
    (emacsvox-replace--read-template
     (lambda ()
       (let ((value (apply original args)))
         (when (bound-and-true-p ses-read-string-history)
           (emacsvox-replace--mark-template (car ses-read-string-history)))
         (emacsvox-replace--mark-template value))))))

(advice-add 'read-string :around #'emacsvox-ses--read-string)

(defun emacsvox-ses--literals (formula)
  "Return string literals in FORMULA in input order without evaluating it."
  (let ((pending (list formula)) (seen (make-hash-table :test #'eq)) strings)
    (while pending
      (let ((item (pop pending)))
        (cond
         ((stringp item) (push item strings))
         ((and (or (consp item) (vectorp item)) (not (gethash item seen)))
          (puthash item t seen)
          (if (consp item)
              (setq pending (cons (car item) (cons (cdr item) pending)))
            (setq pending (append item pending)))))))
    (nreverse strings)))

(defun emacsvox-ses--confirm (original formula checker)
  "Keep the marks on FORMULA in the question from ORIGINAL and CHECKER."
  (let ((values (emacsvox-ses--literals formula))
        (ask (symbol-function 'y-or-n-p)))
    (if (not (cl-some #'emacsvox-ses--marked-value-p values))
        (funcall original formula checker)
      (cl-letf (((symbol-function 'y-or-n-p)
                 (lambda (prompt)
                   (funcall ask (emacsvox-ses--printed prompt values)))))
        (funcall original formula checker)))))

(advice-add 'ses-warn-unsafe :around #'emacsvox-ses--confirm)

(defun emacsvox-ses--restore-literal (literal source)
  "Keep marks from SOURCE on LITERAL without rewriting existing properties."
  (when (equal source literal)
    (let ((marked (emacsvox-aural--mark-visible-secrets literal)))
      (pcase-dolist (`(,start ,end ,props) (object-intervals source))
        (dolist (key '(emacsvox-aural--password-source personality))
          (when-let* ((value (plist-get props key)))
            (let ((pos start))
              (while (setq pos (text-property-any pos end key nil marked))
                (let ((next (next-single-property-change pos key marked end)))
                  (put-text-property pos next key value literal)
                  (setq pos next))))))))))

(defun emacsvox-ses--restore-literals (formula)
  "Restore marks from the input of the Lisp reader on strings in FORMULA."
  (when (emacsvox-ses--marked-value-p emacsvox-replace--template)
    (let ((start 0))
      (dolist (literal (emacsvox-ses--literals formula))
        (let* ((printed (prin1-to-string (substring-no-properties literal)))
               (pos (string-search printed emacsvox-replace--template start)))
          (when pos
            (setq start (+ pos (length printed)))
            (let ((quoted (substring emacsvox-replace--template (1+ pos) (1- start))))
              (emacsvox-ses--restore-literal
               literal (if (equal quoted literal) quoted
                         (replace-regexp-in-string
                          (rx "\\" (group (any "\\\""))) "\\1" quoted t))))))))))

(defun emacsvox-ses--read-formula (original &rest args)
  "Keep the marks of a printed cell formula in the prompt, answer and history.
Pass ARGS to the original Lisp reader ORIGINAL.  Never evaluate the input."
  (if (not (and (eq (nth 4 args) 'ses-read-cell-history)
                (derived-mode-p 'ses-mode) (ses-is-cell-sym-p ses--curcell)))
      (apply original args)
    (let* ((coord (ses-sym-rowcol ses--curcell))
           (literals (emacsvox-ses--literals (ses-cell-formula (car coord) (cdr coord))))
           (initial (nth 1 args)))
      ;; A typed formula starts with a character and has a default.
      ;; Return opens the old formula, sometimes with a cursor position.
      (if (nth 5 args)
          (setf (nth 5 args) (emacsvox-ses--printed (nth 5 args) literals))
        (setf (nth 1 args)
              (if (consp initial)
                  (cons (emacsvox-ses--printed (car initial) literals) (cdr initial))
                (emacsvox-ses--printed initial literals))))
      (emacsvox-replace--read-template
       (lambda ()
         (let ((value (apply original args)))
           (when (car ses-read-cell-history)
             (emacsvox-replace--mark-template (car ses-read-cell-history)))
           (emacsvox-ses--restore-literals value)
           value))))))

(advice-add 'read-from-minibuffer :around #'emacsvox-ses--read-formula)

(declare-function emacsvox--protect-logged-message "emacsvox-advice-messages" (text))
(declare-function emacsvox--format-command-error "emacsvox-advice-messages" (data))

(defun emacsvox-ses--protect-echo (printed values)
  "Restore speech marks from VALUES in the SES result PRINTED by Emacs."
  (when (cl-some #'emacsvox-ses--marked-value-p values)
    (let ((text (emacsvox-ses--printed printed values)))
      (when message-log-max
        ;; `princ' leaves a result without a final newline.  Avoid
        ;; carrying its protection into the next message.
        (with-current-buffer (messages-buffer)
          (save-restriction
            (widen)
            (let ((start (- (point-max) (length text))))
              (if (and (>= start (point-min))
                       (equal text (buffer-substring-no-properties start (point-max))))
                  (with-silent-modifications
                    (emacsvox--mark-printed-value start (point-max) text))
                (emacsvox--protect-logged-message text))))))
      ;; SES restores the previous echo after temporary progress.
      (when (equal printed (current-message))
        (let ((message-log-max nil) (emacsvox-speak-messages nil))
          (message "%s" text))))))

(defun emacsvox-ses--report-error (name signal)
  "Read the failure SIGNAL at NAME once."
  ;; SES appends the cell name to the signal, sometimes twice.
  (while (and (cdr signal) (eq name (car (last signal))))
    (setq signal (butlast signal)))
  (let ((detail
         (if (and (eq (car signal) 'error) (equal (cadr signal) "Too wide")
                  (stringp (nth 2 signal)))
             (concat "Too wide: " (emacsvox-aural--replay-copy (nth 2 signal) t))
           (emacsvox--format-command-error signal))))
    (tts-speak (format "%s: %s" name detail))))

(defun emacsvox-ses--calculate (original args &optional edited)
  "Run ORIGINAL with ARGS and observe each cell result once.
After a cell edit, wait for SES to update EDITED.  During an explicit
recalculation SES can report success even when an earlier cell failed."
  (let* ((sheet (current-buffer))
         (calculate (symbol-function 'ses-calculate-cell))
         (outer emacsvox--message-presenter)
         updated failures report
         (result
          (let ((emacsvox--message-presenter
                 (if edited outer
                   (lambda (arguments output)
                     ;; SES restores the previous echo and can print an
                     ;; error with the same format.  Only read the result.
                     (or (and (eq (current-buffer) sheet)
                              (equal (car arguments) "%s") (stringp output)
                              (setq report output))
                         (and outer (funcall outer arguments output)))))))
            (cl-letf (((symbol-function 'ses-calculate-cell)
                       (lambda (row col force)
                         (let* ((emacsvox--message-presenter outer)
                                (problem (funcall calculate row col force)))
                           (when (and (eq sheet (current-buffer)) (or problem edited))
                             (let ((name (ses-cell-symbol row col)))
                               (when (eq name edited) (setq updated t))
                               (when problem (push (cons name problem) failures))))
                           problem))))
              (apply original args))))
         (target (or edited ses--curcell))
         (first (car (last failures)))
         (error-text (and report (eq result report)
                          (not (and (symbolp target) (eq (symbol-value target) result)))
                          report)))
    (cond
     (error-text
      (when-let* ((entry (cl-find error-text failures :test #'equal
                                  :key (lambda (item) (error-message-string (cdr item))))))
        (emacsvox-ses--protect-echo error-text (cddr entry))))
     ((and (not edited) (ses-is-cell-sym-p target))
      (let ((value (emacsvox-ses--value-text target)))
        (emacsvox-ses--protect-echo value (list value)))))
    (cond
     (edited
      ;; A speech failure must not remove the spreadsheet's own
      ;; post-command hook.  It writes the data area on every edit.
      (when updated
        (condition-case-unless-debug nil
            (if first (emacsvox-ses--report-error (car first) (cdr first))
              (emacsvox-ses--present edited 'modified-object))
          (error nil))))
     (first (emacsvox-ses--report-error (car first) (cdr first)))
     (error-text (tts-speak error-text))
     ((consp target) (emacsvox-ses--present-range target 'task-done))
     (t (emacsvox-ses--present target 'task-done)))
    result))

(defvar-local emacsvox-ses--edited-cell nil
  "Interactive command and cell awaiting the next SES update.")

(defun emacsvox-ses--edit (original row column value)
  "Track a change accepted by ORIGINAL at ROW and COLUMN for VALUE."
  (let ((command ems--interactive-fn-name))
    (if (not (and (memq command '(ses-edit-cell ses-read-cell ses-read-symbol))
                  (ems-interactive-p command)))
        (funcall original row column value)
      (let* ((before (ses-cell-formula row column))
             (accepted (funcall original row column value)))
        (when (and accepted
                   (not (equal-including-properties before (ses-cell-formula row column))))
          (setq emacsvox-ses--edited-cell (cons command (ses-cell-symbol row column))))
        accepted))))

(defun emacsvox-ses--update (original)
  "Report an interactive edit only when ORIGINAL calculates the changed cell."
  ;; String and number entry run this hook before moving.  Return
  ;; leaves the work to the regular post-command hook.
  (let ((edit emacsvox-ses--edited-cell))
    (when edit (setq emacsvox-ses--edited-cell nil))
    (if (and edit (eq (car edit) this-command)
             (eq (current-buffer) (window-buffer (selected-window))))
        (emacsvox-ses--calculate original nil (cdr edit))
      (funcall original))))

(advice-add 'ses-edit-cell :around #'emacsvox-ses--edit)
(advice-add 'ses-command-hook :around #'emacsvox-ses--update)

(defun emacsvox--advice-ses-recalculate-cell-around (original &rest args)
  "Report a completed cell or range only if every calculation succeeds."
  (let ((command ems--interactive-fn-name))
    (if (and (memq command '(ses-recalculate-cell ses-recalculate-all))
             (ems-interactive-p command))
        (emacsvox-ses--calculate original args)
      (apply original args))))

;; `ses-recalculate-all' calls this command with the whole sheet as its range.
(advice-add 'ses-recalculate-cell :around
            #'emacsvox--advice-ses-recalculate-cell-around)

(defun emacsvox--advice-ses-jump-after (&rest _)
  "Read the destination after an interactive jump."
  (when (ems-interactive-p 'ses-jump)
    (emacsvox-ses--present (emacsvox-ses-current-cell-symbol) 'large-movement)))

(advice-add 'ses-jump :after #'emacsvox--advice-ses-jump-after)

;;;  Setup:

(emacsvox-ses-setup)

(provide 'emacsvox-ses)

;;; emacsvox-ses.el ends here

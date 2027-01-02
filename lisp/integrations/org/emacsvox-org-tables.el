;;; emacsvox-org-tables.el --- Org table reading and editing  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, org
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

;; Read cells for native Org commands and the shared table reader.
;; The Org entry point installs the advice and registers the reader.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'emacsvox-preamble)
(require 'emacsvox-input-protection)
(require 'emacsvox-table-reader)
(require 'emacsvox-org-presentation)
(require 'org)
(require 'org-element)
(require 'org-table "org-table" 'no-error)

(defvar emacsvox-speak-messages)
(defvar emacsvox--message-presenter)

(defcustom emacsvox-org-table-after-movement-function
  #'emacsvox-org-table-speak-current-element
  "The function to call after moving in a table"
  :type
  '(choice
    (const :tag "speak cell contents only"
           emacsvox-org-table-speak-current-element)
    (const :tag "speak column header" emacsvox-org-table-speak-column-header)
    (const :tag "speak row header" emacsvox-org-table-speak-row-header)
    (const :tag "speak cell contents and column header"
           emacsvox-org-table-speak-column-header-and-element)
    (const :tag "speak cell contents and row header"
           emacsvox-org-table-speak-row-header-and-element)
    (const :tag "speak column contents and both headers"
           emacsvox-org-table-speak-both-headers-and-element))
  :group 'emacsvox-org)

(defvar emacsvox-org--table-presentation-occasion 'inspection
  "Occasion captured by an Org table presentation command.")

(defun emacsvox-org--table-facts
    (presentation &optional action event cell)
  "Return semantic facts for Org table PRESENTATION at CELL or at point.

ACTION defaults to navigation or inspection according to the captured
occasion.  EVENT defaults to `focus-entered'."
  (append
   (emacsvox-org--feedback-facts
    'org-table (or event 'focus-entered)
    (or
     action
     (if (eq emacsvox-org--table-presentation-occasion 'navigation)
         'table-navigation
       'table-inspection)))
   (when (or cell (and (org-at-table-p 'any) (not (org-at-table-hline-p))))
     (list
      :org-table-row (if cell (1+ (plist-get cell :row-index)) (org-table-current-line))
      :org-table-column (if cell (1+ (plist-get cell :column-index)) (org-table-current-column))
      :org-table-presentation presentation))))

(defun emacsvox-org--submit-table-text (text presentation)
  "Display and submit Org table TEXT described by PRESENTATION."
  (emacsvox-org--submit-message-feedback
   (emacsvox-org--table-facts presentation)
   emacsvox-org--table-presentation-occasion nil
   (cond ((org-at-table-hline-p) "Table separator")
         (text)
         (t (emacsvox-table-reader--empty-cell-text "space")))))

(defun emacsvox-org--present-table-after-movement ()
  "Present the configured Org table information after navigation."
  (let ((emacsvox-org--table-presentation-occasion 'navigation))
    (funcall emacsvox-org-table-after-movement-function)))

(defun emacsvox-org--table-field-source (&optional row column)
  "Read ROW and COLUMN with the field's current speech marks.
Both default to the cell at point.  Keep overlays from the source
even when the header is on another line."
  (save-excursion
    (save-match-data
      (let ((target (or column (and row (org-table-current-column)))))
        (when (or (null row) (org-table-goto-line row))
          (when target (org-table-goto-column target))
          (skip-chars-backward "^|\n")
          (if (bolp) ""
            (let ((start (point)))
              (skip-chars-forward "^|\r\n")
              (string-trim (emacsvox-aural-source-substring start (point))))))))))

(defun emacsvox-org--table-field-text ()
  "Return the spoken field value without moving point."
  (let ((field (emacsvox-org--table-field-source)))
    (if (string-empty-p field)
        (emacsvox-table-reader--empty-cell-text "space")
      field)))

(defun emacsvox-org--table-cell-content ()
  "Return the spoken field or separator, or nil outside a table."
  (when (org-at-table-p 'any)
    (if (org-at-table-hline-p) "Table separator" (emacsvox-org--table-field-text))))

(defun emacsvox-org-table-speak-current-element ()
  "Speak the current Org table cell."
  (interactive)
  (emacsvox-org--submit-table-text (emacsvox-org--table-field-text) 'cell))

(defun emacsvox-org--table-header (row column face)
  "Return a nonempty title at ROW and COLUMN with FACE, or nil."
  (when-let* ((title (emacsvox-org--table-field-source row column))
              ((not (string-blank-p title))))
    (propertize title 'face face)))

(defun emacsvox-org-table-speak-column-header ()
  "Speak the current Org table column header."
  (interactive)
  (emacsvox-org--submit-table-text
   (emacsvox-org--table-header 1 nil 'bold)
   'column-header))

(defun emacsvox-org-table-speak-row-header ()
  "Speak the current Org table row header."
  (interactive)
  (emacsvox-org--submit-table-text
   (emacsvox-org--table-header nil 1 'italic)
   'row-header))

(defun emacsvox-org-table-speak-coordinates ()
  "Speak the current Org table coordinates."
  (interactive)
  (emacsvox-org--submit-table-text
   (format "row %d, column %d"
           (org-table-current-line)
           (org-table-current-column))
   'coordinates))

(defun emacsvox-org--table-with-headers (row column)
  "Read the current field with distinct ROW and COLUMN headers when requested."
  ;; Compare coordinates.  Two different cells can contain the same word.
  (let ((row-header (when (and row (> (org-table-current-column) 1))
                      (emacsvox-org--table-header nil 1 'italic)))
        (column-header (when (and column (> (org-table-current-line) 1))
                         (emacsvox-org--table-header 1 nil 'bold))))
    (emacsvox-org--submit-table-text
     (string-join (delq nil (list row-header column-header (emacsvox-org--table-field-text))) " ")
     (cond ((and row-header column-header) 'cell-with-both-headers)
           (row-header 'cell-with-row-header)
           (column-header 'cell-with-column-header)
           (t 'cell)))))

(defun emacsvox-org-table-speak-both-headers-and-element ()
  "Speak both headers and the current Org table cell."
  (interactive)
  (emacsvox-org--table-with-headers t t))

(defun emacsvox-org-table-speak-row-header-and-element ()
  "Speak the row header and current Org table cell."
  (interactive)
  (emacsvox-org--table-with-headers t nil))

(defun emacsvox-org-table-speak-column-header-and-element ()
  "Speak the column header and current Org table cell."
  (interactive)
  (emacsvox-org--table-with-headers nil t))

(defun emacsvox-org--move-in-field (target move arguments)
  "Read the destination of an interactive TARGET after MOVE with ARGUMENTS."
  (if (ems-interactive-p target)
      (prog1
          ;; Intermediate field moves also use the table reader.
          (let ((emacsvox-org-table-after-movement-function #'ignore))
            (apply move arguments))
        (save-excursion (emacsvox-org--present-table-after-movement)))
    (apply move arguments)))

(defun emacsvox-org--table-moved (_target)
  "Read the new cell even when another command requested the move."
  (emacsvox-org--present-table-after-movement))

(defun emacsvox-org--previous-table-row ()
  "Move up a data row in the current column, realigning the table if needed."
  (org-table-maybe-eval-formula)
  (org-table-maybe-recalculate-line)
  (when (and org-table-automatic-realign org-table-may-need-update)
    (org-table-align))
  (let ((column (org-table-current-column)))
    ;; Check the destination before leaving the original field.  An
    ;; unaligned table can have a shorter row above the current one.
    (goto-char
     (save-excursion
       (org-table-goto-line (1- (org-table-current-line)))
       (org-table-goto-column column)
       (org-table-check-inside-data-field)
       (point)))))

(defun emacsvox--advice-org-table-previous-row-around (move &rest arguments)
  "Report the upper edge in place or read the field reached by MOVE."
  (org-table-check-inside-data-field)
  (if (= (org-table-current-line) 1)
      (emacsvox-org--submit-message-feedback
       (emacsvox-org--table-facts 'cell 'table-navigation 'operation-failed)
       'navigation nil "First row")
    (prog1 (apply move arguments)
      (emacsvox-org--present-table-after-movement))))

(defun emacsvox--advice-orgtbl-mode-after (&rest _)
  "Report the new state after interactively toggling Org table mode."
  (when (ems-interactive-p 'orgtbl-mode)
    (let* ((state (if orgtbl-mode 'on 'off))
           (text (format "Turned %s org table mode." state)))
      (emacsvox-org--submit-message-feedback
       (emacsvox-org--feedback-facts
        'org-table 'state-changed 'table-mode-toggled)
       'state-change state text))))

;;;  Table editing and inspection:

(defun emacsvox-org--present-table-change (action icon)
  "Present the current table cell after ACTION, with compatibility ICON."
  (setq emacsvox-org--context-feedback-pending nil)
  (emacsvox-org--submit-text
   (or (emacsvox-org--table-cell-content)
       (and (not (eobp)) (emacsvox-org--line-content))
       "Table changed")
   (emacsvox-org--table-facts 'cell action 'state-changed)
   'state-change icon))

(defun emacsvox-org--table-sum (original arguments)
  "Keep the speech marks of the numbers summed by ORIGINAL with ARGUMENTS.
Org first copies a rectangle, then skips headings and other non-numbers.
Keep marks by cell identity so equal values in other cells stay independent."
  (let* ((source (current-buffer))
         (read-field (symbol-function 'org-table-get-field))
         (parse (symbol-function 'org-table--number-for-summing))
         (fields (make-hash-table :test #'eq))
         mask muted
         (transform kill-transform-function)
         (kill-transform-function
          (lambda (text)
            ;; Org uses the same new string for the kill, message and result.
            (let ((kill-transform-function transform))
              (when mask
                (put-text-property 0 (length text) 'emacsvox-aural--password-source mask text))
              (when muted
                (put-text-property 0 (length text) 'personality 'inaudible text))
              (when (or mask muted)
                (emacsvox--overlay-nonsticky
                 0 (length text) '(emacsvox-aural--password-source personality) text))
              (cond
               ((not transform) text)
               ((not (or mask muted)) (funcall transform text))
               (t
                (let ((saved (emacsvox--filter-kill
                              0 (length text) (lambda () (funcall transform text)) text)))
                  (if (and muted (equal text saved))
                      (propertize saved 'personality 'inaudible)
                    saved))))))))
    (cl-letf (((symbol-function 'org-table-get-field)
               (lambda (&rest args)
                 (let* ((field (apply read-field args))
                        ;; The reader leaves point one character into the field.
                        (beg (1- (point))) (end (+ beg (length field))))
                   (when-let* (((eq source (current-buffer))) ((not (cadr args)))
                               ((< beg end)) ((<= (point-min) beg end (point-max)))
                               (marks (emacsvox-org--field-protection beg end)))
                     (puthash field marks fields))
                   field)))
              ((symbol-function 'org-table--number-for-summing)
               (lambda (field)
                 (let ((number (funcall parse field)))
                   (when-let* (number (marks (gethash field fields)))
                     (unless (eq mask 'concealed-text)
                       (setq mask (or (plist-get marks 'emacsvox-aural--password-source) mask)))
                     (when (plist-get marks 'personality) (setq muted t)))
                   number))))
      (apply #'funcall-interactively original arguments))))

(defun emacsvox-org--copy-field (read-field source &optional column replace)
  "Read COLUMN in SOURCE using READ-FIELD, preserving marks before REPLACE."
  (if (not (eq source (current-buffer)))
      (funcall read-field column replace)
    (let ((copy
           (save-excursion
             (save-match-data
               (when column (org-table-goto-column column))
               (skip-chars-backward "^|\n")
               (let ((start (point)))
                 (skip-chars-forward "^|\r\n")
                 (emacsvox-org--marked-copy
                  (buffer-substring start (point)) start (point)))))))
      (let ((field (funcall read-field column replace)))
        (if (equal field copy) copy field)))))

(defun emacsvox-org--table-step-pattern (text)
  "Identify compatible numbers, numbered labels and dates in TEXT.
Only matching fields contribute to a step inferred by Copy Down."
  (cond
   ((string-match-p (rx string-start (opt (any "+-"))
                        (or (seq (+ digit) (opt ".")) (seq (* digit) "." (+ digit)))
                        (opt (any "eE") (opt (any "+-")) (+ digit)) string-end)
                    text) 'number)
   ((string-match (rx string-start (+ digit)) text)
    (cons 'prefix (substring text (match-end 0))))
   ((string-match (rx (+ digit) string-end) text)
    (cons 'suffix (substring text 0 (match-beginning 0))))
   ((string-match-p org-ts-regexp3 text) 'date)))

(defun emacsvox-org--increment-field (increment field previous)
  "Use marks from FIELD and any PREVIOUS value used by INCREMENT."
  (let ((result (funcall increment field previous)))
    (if (or (null result) (eq result field)) result
      (let* ((input (if (and previous
                             (save-match-data
                               (equal (emacsvox-org--table-step-pattern field)
                                      (emacsvox-org--table-step-pattern previous))))
                        (concat field previous) field))
             (size (length input))
             (key 'emacsvox-aural--password-source)
             (mask (cond ((text-property-any 0 size key 'concealed-text input) 'concealed-text)
                         ((text-property-not-all 0 size key nil input) 'hidden)))
             (muted (text-property-any 0 size 'personality 'inaudible input)))
        (when mask (put-text-property 0 (length result) key mask result))
        (when muted (put-text-property 0 (length result) 'personality 'inaudible result))
        (when (or mask muted)
          (emacsvox--overlay-nonsticky 0 (length result) (list key 'personality) result))
        result))))

(defun emacsvox-org--copy-table-region (target original arguments)
  "Keep marks on the rectangle copied by interactive TARGET.
Use ORIGINAL and ARGUMENTS to populate Org's separate table clipboard."
  (if (not (ems-interactive-p target))
      (apply original arguments)
    (let* ((cut (or (eq target 'org-table-cut-region) (nth 2 arguments)))
           (messages (and emacsvox-speak-messages (not inhibit-message)))
           (emacsvox-speak-messages nil)
           notice
           (emacsvox--message-presenter
            (lambda (_args text)
              (when (and messages (stringp text) (string-prefix-p "Cells in the region copied" text))
                (setq notice text))))
           (clip
            (cl-letf (((symbol-function 'org-table-get-field)
                       (apply-partially #'emacsvox-org--copy-field
                                        (symbol-function 'org-table-get-field) (current-buffer))))
              (apply #'funcall-interactively original arguments))))
      (when (and (consp clip) (eq clip org-table-clip))
        (let* ((deleted (and cut (cl-some (lambda (row) (not (cl-every #'string-blank-p row)))
                                         clip)))
               (icon (if deleted 'delete-object 'mark-object))
               (facts (emacsvox-org--feedback-facts
                       'org-table (and deleted 'object-changed) (and deleted 'table-changed))))
          (if notice
              (emacsvox-org--submit-text notice facts 'edit icon)
            (emacsvox-org--submit-actions facts 'edit icon))))
      clip)))

(defun emacsvox-org--copy-down (original arguments)
  "Let ORIGINAL copy or increment the field with ARGUMENTS and its marks."
  (cl-letf (((symbol-function 'org-table-get-field)
             (apply-partially #'emacsvox-org--copy-field
                              (symbol-function 'org-table-get-field) (current-buffer)))
            ((symbol-function 'org-table--increment-field)
             (apply-partially #'emacsvox-org--increment-field
                              (symbol-function 'org-table--increment-field))))
    (apply #'funcall-interactively original arguments)))

(defvar emacsvox--secret-overlays)
(declare-function emacsvox--refresh-overlay-secrets "emacsvox-advice")

(defun emacsvox-org--table-speech-overlay-p (overlay)
  "Return non-nil for an OVERLAY used only to mark or mute speech."
  (and (or (overlay-get overlay 'secret)
           (emacsvox-aural-voice-inaudible-p (overlay-get overlay 'personality)))
       (cl-loop for (property _) on (overlay-properties overlay) by #'cddr
                always (memq property '(personality priority secret)))))

(defun emacsvox-org--place-table-mark (entry)
  "Move the live speech overlay described by ENTRY with its text."
  (pcase-let ((`(,overlay ,start ,end ,token) entry))
    (when (<= (point-min) start end (point-max))
      (when (and (eq (overlay-buffer overlay) (current-buffer))
                 (emacsvox-org--table-speech-overlay-p overlay))
        (move-overlay overlay start end))
      ;; The moved overlay has a new token.  Also release the old copy
      ;; when the overlay has since been removed, leaving other marks alone.
      (when token (emacsvox--refresh-overlay-secrets start end token)))))

(defun emacsvox-org--undo-table-marks (entries restore)
  "Restore ENTRIES after a table move is undone, or prepare its inverse.
The two undo entries bracket Org's text change.  Before the change,
record the current mask tokens for redo.  After it, RESTORE the overlays."
  (if restore (mapc #'emacsvox-org--place-table-mark entries)
    (setq entries
          (cl-loop for (overlay start end) in entries
                   collect (list overlay start end
                                 (alist-get overlay emacsvox--secret-overlays)))))
  (when (and entries (listp buffer-undo-list))
    (push (list 'apply #'emacsvox-org--undo-table-marks entries (not restore))
          buffer-undo-list)))

(defun emacsvox-org--table-overlay-offset (start)
  "Return the row, column and offset of START from the unpadded cell."
  (save-excursion
    (goto-char start)
    (let ((col (org-table-current-column)))
      (skip-chars-backward "^|\n")
      (skip-chars-forward " \t")
      (list (copy-marker (line-beginning-position)) col (- start (point))))))

(defun emacsvox-org--table-destination (where old new)
  "Locate WHERE after swapping columns OLD and NEW and aligning the table."
  (pcase-let ((`(,line ,column ,offset) where))
    (save-excursion
      (goto-char line)
      (org-table-goto-column (cond ((= column old) new) ((= column new) old) (t column)))
      (skip-chars-backward "^|\n")
      (skip-chars-forward " \t")
      (+ (point) offset))))

(defvar emacsvox-org--tracking-table-move nil
  "Buffer whose row or column command already tracks alignment.")

(defun emacsvox--advice-org-table-align-around (original &rest arguments)
  "Keep speech overlays on their cells when ORIGINAL aligns with ARGUMENTS."
  (if (or (eq emacsvox-org--tracking-table-move (current-buffer))
          (not (org-at-table-p 'any)))
      (apply original arguments)
    (emacsvox-org--move-table-cells nil original arguments t)))

(defun emacsvox-org--move-table-cells (row original arguments &optional align)
  "Keep standalone speech overlays on cells moved by ORIGINAL with ARGUMENTS.
Org deletes and reinserts a ROW.  A column swap leaves overlays behind
and alignment can replace entire rows.  When only aligning the table,
ALIGN keeps all columns in place.  Verify the final cell text."
  (let* ((emacsvox-org--tracking-table-move (current-buffer))
         (start (if row (line-beginning-position) (org-table-begin)))
         (end (if row (line-end-position) (org-table-end)))
         (column (unless row (org-table-current-column)))
         (tick (buffer-chars-modified-tick))
         (marks
          (cl-loop for ov in (overlays-in start end)
                   for a = (overlay-start ov) for b = (overlay-end ov)
                   when (and (<= start a b end) (< a b)
                             (emacsvox-org--table-speech-overlay-p ov))
                   collect (list ov a b (alist-get ov emacsvox--secret-overlays)
                                 (unless row (emacsvox-org--table-overlay-offset a))
                                 (buffer-substring-no-properties a b))))
         (entry (when (and marks (listp buffer-undo-list))
                  (list 'apply #'emacsvox-org--undo-table-marks nil t)))
         before after)
    (when entry (push entry buffer-undo-list))
    (unwind-protect
        (prog1
            (cond
             (align (apply original arguments))
             ((or row (not marks) (not emacsvox--secret-overlays))
              (apply #'funcall-interactively original arguments))
             (t
              ;; During the swap, the marks travel with the characters.
              ;; Avoid mirroring them onto the cells passing underneath.
              (let ((emacsvox--secret-overlays
                     (mapcar (lambda (pair)
                               (if (assq (car pair) marks) (list (car pair)) pair))
                             emacsvox--secret-overlays)))
                (apply #'funcall-interactively original arguments))))
          (when (and marks (/= tick (buffer-chars-modified-tick)))
            (let ((delta (- (line-beginning-position) start))
                  (new (if align column (unless row (org-table-current-column)))))
              (cl-loop for (ov a b token where text) in marks
                       for from = (if row (+ a delta)
                                  (emacsvox-org--table-destination where column new))
                       for to = (+ from (- b a))
                       when (and (<= (point-min) from to (point-max))
                                 (equal text (buffer-substring-no-properties from to)))
                       do (push (list ov a b token) before)
                       (push (list ov from to token) after)
                       (emacsvox-org--place-table-mark (car after))))))
      (cl-loop for (_ _ _ _ where) in marks when where do (set-marker (car where) nil))
      (when (and entry (listp buffer-undo-list))
        (cond ((eq entry (car buffer-undo-list)) (pop buffer-undo-list))
              (after
               (setf (nth 2 entry) before)
               (push (list 'apply #'emacsvox-org--undo-table-marks after nil)
                     buffer-undo-list)))))))

(defun emacsvox-org--same-row-marks (form)
  "Collect marks from local dollar references in the expanded FORM.
Org reads the whole row without properties before converting numbers
and durations.  It reads remote and explicit row ranges separately."
  (save-excursion
    (save-match-data
      (let ((column (org-table-current-column))
            (offset 0) marks)
        (setq form (replace-regexp-in-string "\\<remote([^\n)]*)" " " form)
              form (replace-regexp-in-string org-table-range-regexp " " form))
        (cl-labels
            ((resolve (n)
               (let* ((s (match-string n form))
                      (i (+ (string-to-number s)
                            (if (memq (aref s 0) '(?+ ?-)) column 0))))
                 (if (zerop i) column (max 1 i)))))
          (while (string-match
                  "\\$\\([-+]?[0-9]+\\)\\(?:\\.\\.\\$\\([-+]?[0-9]+\\)\\)?" form offset)
            (setq offset (match-end 0))
            (let* ((first (resolve 1))
                   (last (if (match-end 2) (resolve 2) first)))
              (org-table-goto-column first)
              (skip-chars-backward "^|\n")
              (let ((beg (point)))
                (when (> last first) (org-table-goto-column last))
                (skip-chars-forward "^|\n")
                (when-let* (((< beg (point)))
                            (protection (emacsvox-org--field-protection beg (point))))
                  (push protection marks))))))
        marks))))

(defun emacsvox-org--read-formula (read-formula args)
  "Call READ-FORMULA with ARGS, retaining marks on an accepted default.
The minibuffer can return plain text even when the initial value had
properties.  Compare the internal formulas in either reference style."
  (let ((display (symbol-function 'org-table-formula-to-user))
        (convert (symbol-function 'org-table-formula-from-user))
        initial)
    (cl-letf (((symbol-function 'org-table-formula-to-user)
               (lambda (text)
                 (setq initial text)
                 (funcall display text)))
              ((symbol-function 'org-table-formula-from-user)
               (lambda (text)
                 (let ((answer (funcall convert text)))
                   (if (equal initial answer) initial answer)))))
      (emacsvox-org--read-table-definitions read-formula args t))))

(defun emacsvox-org--formula-protection (text)
  "Collect speech properties on the internal formula TEXT."
  (when (stringp text)
    (let ((key 'emacsvox-aural--password-source) (len (length text)))
      (append (cond ((text-property-any 0 len key 'concealed-text text)
                     (list key 'concealed-text))
                    ((text-property-not-all 0 len key nil text) (list key 'hidden)))
              (when (text-property-any 0 len 'personality 'inaudible text)
                '(personality inaudible))))))

(defun emacsvox-org--table-constants ()
  "Copy Org's cached constants with marks on matching local definitions.
Do not reread setup files or change the values Org has already parsed."
  (when org-table-formula-constants-local
    (save-excursion
      (save-restriction
        (save-match-data
          (widen)
          (goto-char (point-min))
          (let ((entries (copy-alist org-table-formula-constants-local))
                (case-fold-search t))
            (while (re-search-forward "^[ \t]*#\\+CONSTANTS:[ \t]*" nil t)
              (let ((end (line-end-position)))
                (while (re-search-forward "\\([^ \t=\n]+\\)=\\([^ \t\n]+\\)" end t)
                  (when-let* ((pair (assoc (match-string-no-properties 1) entries))
                              ((equal (cdr pair) (match-string-no-properties 2))))
                    (setcdr pair (emacsvox-org--marked-copy
                                  (match-string-no-properties 2)
                                  (match-beginning 2) (match-end 2)))))))
            entries))))))

(defun emacsvox-org--inspect-with-constants (target original arguments)
  "Use marked constants for TARGET when calling ORIGINAL with ARGUMENTS."
  (let* ((editor (current-buffer))
         (source (and (eq target 'org-table-show-reference)
                      (if (car arguments) editor
                        (and (markerp org-pos) (marker-buffer org-pos))))))
    (if (not (and source (buffer-local-value 'org-table-formula-constants-local source)
                  (save-match-data (org-in-regexp "\\$[a-zA-Z][a-zA-Z0-9]*"))))
        (apply original arguments)
      (with-current-buffer source
        (let ((org-table-formula-constants-local (emacsvox-org--table-constants)))
          (with-current-buffer editor (apply original arguments)))))))

(defun emacsvox-org--evaluate-table-field (original arguments &optional interactive)
  "Let ORIGINAL evaluate ARGUMENTS and protect each resulting field.
Preserve an INTERACTIVE call.  Observe Org's references without putting
properties on the values passed to Calc or to a Lisp formula."
  (let ((source (current-buffer))
        (org-table-formula-constants-local
         (if (nth 3 arguments) org-table-formula-constants-local
           (emacsvox-org--table-constants)))
        (expand (symbol-function 'org-table-remote-reference-indirection))
        (read-field (symbol-function 'org-table-get-field))
        (justify (symbol-function 'org-table-justify-field-maybe))
        (read-formula (symbol-function 'org-table-get-formula))
        (equation (cadr arguments))
        marks)
    (cl-letf
        (((symbol-function 'org-table-get-formula)
          (lambda (&rest args)
            (setq equation (emacsvox-org--read-formula read-formula args))))
         ((symbol-function 'org-table-remote-reference-indirection)
          (lambda (form)
            (when (eq source (current-buffer))
              (setq marks (emacsvox-org--same-row-marks form))
              (dolist (text (list equation form))
                (when-let* ((protection (emacsvox-org--formula-protection text)))
                  (push protection marks))))
            (funcall expand form)))
         ((symbol-function 'org-table-get-field)
          (lambda (&rest args)
            ;; Both a single row reference and a rectangular range use this reader.
            (let* ((field (apply read-field args))
                   (beg (1- (point))) (end (+ beg (length field))))
              (when-let* (((not (cadr args))) ((< beg end))
                          ((<= (point-min) beg end (point-max)))
                          (protection (save-match-data (emacsvox-org--field-protection beg end))))
                (push protection marks))
              field)))
         ((symbol-function 'org-table-justify-field-maybe)
          (lambda (&optional new)
            (if (not (and new marks (eq source (current-buffer))))
                (funcall justify new)
              (let ((column (org-table-current-column)))
                (prog1 (funcall justify new)
                  ;; The old and new text may be identical.  Org can skip
                  ;; replacing it, so mark the field in its final position.
                  (save-excursion
                    (save-match-data
                      (org-table-goto-column column)
                      (skip-chars-backward "^|\n")
                      (let ((beg (point)))
                        (skip-chars-forward "^|\n")
                        (dolist (protection marks)
                          (emacsvox-org--protect-agenda-field beg (point) protection)))))
                  (setq marks nil)))))))
      (if interactive (apply #'funcall-interactively original arguments)
        (apply original arguments)))))

(defvar emacsvox-org--plain-table nil
  "Buffer recalculating a plain local table, if any.")

(defun emacsvox-org--recalculate-table (original arguments &optional indirect)
  "Recalculate using ORIGINAL and ARGUMENTS, preserving an INDIRECT call.
Skip tracking individual fields when both the table and its formulas
are unmarked and only use local values.  Lisp and remote references
can bring marks in from elsewhere."
  (let ((org-table-formula-constants-local (emacsvox-org--table-constants))
        (emacsvox-org--plain-table
         (save-match-data
           (save-excursion
             (when (org-at-table-p)
               (let ((start (org-table-begin)))
                 (goto-char (org-table-end))
                 (skip-chars-forward " \t\n")
                 (when (and (looking-at-p "#\\+TBLFM:")
                            (not (re-search-forward "\\<remote(\\|'(" (line-end-position) t))
                            (not (emacsvox-org--field-protection start (line-end-position))))
                   (current-buffer))))))))
    (cond ((not emacsvox-org--plain-table)
           (emacsvox-org--read-table-definitions original arguments indirect))
          (indirect (apply original arguments))
          (t (apply #'funcall-interactively original arguments)))))

(defun emacsvox-org--edit-table (target original arguments action icon)
  "Report ACTION and ICON at the final cell after interactive TARGET.
Call ORIGINAL with ARGUMENTS, suppressing intermediate field feedback."
  (if (not (or (eq ems--interactive-fn-name target)
               (and (eq target 'org-table-paste-rectangle)
                    emacsvox-org--context-feedback-pending
                    (eq ems--interactive-fn-name 'org-paste-special))))
      (pcase target
        ('org-table-recalculate (emacsvox-org--recalculate-table original arguments t))
        ('org-table-eval-formula
         (if (and (eq emacsvox-org--plain-table (current-buffer))
                  (nth 5 arguments) (stringp (cadr arguments))
                  (not (emacsvox-org--formula-protection (cadr arguments))))
             (apply original arguments)
           (when emacsvox-org--plain-table (setq emacsvox-org--plain-table nil))
           (emacsvox-org--evaluate-table-field original arguments)))
        (_ (apply original arguments)))
    (let* ((emacsvox-speak-messages nil)
           (tick (buffer-chars-modified-tick))
           ;; Copy Down visits the old cell before replacing its contents.
           ;; Blank Field only clears a selection on an interactive call.
           (result (let ((emacsvox-org-table-after-movement-function #'ignore))
                     (pcase target
                       ('org-table-recalculate (emacsvox-org--recalculate-table original arguments))
                       ('org-table-eval-formula (emacsvox-org--evaluate-table-field original arguments t))
                       ('org-table-copy-down (emacsvox-org--copy-down original arguments))
                       ((or 'org-table-move-row 'org-table-move-row-up 'org-table-move-row-down)
                        (emacsvox-org--move-table-cells t original arguments))
                       ((or 'org-table-move-column 'org-table-move-column-left
                            'org-table-move-column-right)
                        (emacsvox-org--move-table-cells nil original arguments))
                       (_ (apply #'funcall-interactively original arguments))))))
      (if (or (= tick (buffer-chars-modified-tick))
              ;; Blank Field replaces even empty cells with fresh spaces.
              (and (eq target 'org-table-blank-field)
                   (if (stringp result) (string-blank-p result)
                     (cl-every (lambda (row) (cl-every #'string-blank-p row)) result))))
          (progn
            (setq emacsvox-org--context-feedback-pending nil)
            (emacsvox-org--submit-text
             (emacsvox-org--table-cell-content)
             (emacsvox-org--table-facts 'cell 'table-inspected) 'inspection))
        (emacsvox-org--present-table-change action icon))
      result)))

(defun emacsvox-org--read-table-definitions (original arguments &optional indirect)
  "Let ORIGINAL read names and formulas with speech marks using ARGUMENTS.
Keep INDIRECT calls from Lisp noninteractive.
Org splits the matched definition line into fields or equations.  Formula
text has already lost its properties, and names can lack overlay voices."
  (let ((source (current-buffer)) (split (symbol-function 'org-split-string)))
    (cl-letf (((symbol-function 'org-split-string)
               (lambda (text &optional separator)
                 (when (and (eq (current-buffer) source)
                            (member separator '(" *| *" " *:: *"))
                            (eq source (car (last (match-data t)))))
                   (save-match-data
                     (when-let* ((group (cl-find-if
                                         (lambda (n)
                                           (and (match-beginning n)
                                                (equal text (match-string-no-properties n))))
                                         '(1 2))))
                       (setq text (emacsvox-org--marked-copy
                                   text (match-beginning group) (match-end group))))))
                 (funcall split text separator))))
      (if indirect (apply original arguments)
        (apply #'funcall-interactively original arguments)))))

(defun emacsvox-org--inspect-table (target original arguments fallback)
  "Call ORIGINAL with ARGUMENTS for TARGET and read its result or FALLBACK."
  (if (not (eq ems--interactive-fn-name target))
      (apply original arguments)
    (let* ((prior-message (current-message))
           (emacsvox-speak-messages nil)
           (sum (eq target 'org-table-sum))
           notice
           ;; Most commands return their own message even on a repeat.
           ;; Sum returns the number and displays a separate yank hint.
           (emacsvox--message-presenter
            (if sum (lambda (_args text) (setq notice text))
              emacsvox--message-presenter))
           (result (cond (sum (emacsvox-org--table-sum original arguments))
                         ((eq target 'org-table-field-info)
                          (emacsvox-org--read-table-definitions original arguments))
                         (t (apply #'funcall-interactively original arguments)))))
      (emacsvox-org--submit-text
       (or (and (stringp result) (not (eq target 'orgtbl-ascii-plot))
                (if (and sum (equal (car kill-ring) result)
                         (stringp notice) (string-search result notice))
                    notice
                  result))
           (emacsvox-org--new-current-message prior-message) fallback)
       (emacsvox-org--table-facts 'cell 'table-inspected) 'inspection)
      result)))

(defun emacsvox-org--present-table-editor-line
    (action occasion &optional icon)
  "Present the current table editor line for ACTION and OCCASION.

Use optional compatibility ICON before the line."
  (emacsvox-org--submit-text
   (if (eobp) (emacsvox-org--buffer-summary) (emacsvox-org--line-content))
   (emacsvox-org--feedback-facts
    'org-edit-buffer
    (if (eq occasion 'state-change) 'state-changed 'focus-entered)
    action)
   occasion icon))

(defvar-local emacsvox-org--table-draft nil
  "Content check for a field or formula editor as Org opened it.")

(defvar-local emacsvox-org--field-paused nil
  "Non-nil after reporting that an edited field has paused automatic updates.")

(defun emacsvox-org--table-value-check (&optional start end)
  "Check the text and speech marks between START and END, or the whole draft.
Record changes of protection only.  Highlighting and fontification
can split a run without changing its speech."
  (save-restriction
    (widen)
    (let* ((first (or start (point-min))) (last (or end (point-max)))
           (pos first) previous spans)
      (while (< pos last)
        (let* ((next (next-char-property-change pos last))
               (marks (emacsvox-org--field-protection pos next)))
          (unless (equal marks previous)
            (push (cons (- pos first) marks) spans)
            (setq previous marks))
          (setq pos next)))
      (cons (secure-hash 'sha256 (current-buffer) first last) spans))))

(defun emacsvox-org--draft-open-p (name)
  "Return non-nil if reusing editor NAME would overwrite an unfinished draft.
Org marks even a freshly opened editor as modified."
  (when-let* ((editor (get-buffer name)))
    (with-current-buffer editor
      (if emacsvox-org--table-draft
          (not (equal (emacsvox-org--table-value-check) emacsvox-org--table-draft))
        (and (buffer-modified-p) (> (buffer-size) 0))))))

(defun emacsvox-org--check-field-draft ()
  "Keep Org from replacing or killing an edited field."
  (when (emacsvox-org--draft-open-p "*Org Table Edit Field*")
    (user-error "Finish or cancel the open field draft first")))

(defun emacsvox--advice-org-table-follow-fields-with-editor-around (original &rest arguments)
  "Let ORIGINAL follow with ARGUMENTS unless the field editor has a draft."
  (if (not (emacsvox-org--draft-open-p "*Org Table Edit Field*"))
      (apply original arguments)
    ;; This hook also runs when leaving the table, which can kill the draft.
    (with-current-buffer "*Org Table Edit Field*"
      (unless emacsvox-org--field-paused
        (setq emacsvox-org--field-paused t)
        (message "Follow Field paused. Finish or cancel the open field draft")))))

(defvar-local emacsvox-org--formula-original nil
  "Original definition and table contents for the active formula editor.")

(defun emacsvox-org--formula-state (origin)
  "Check the definition at ORIGIN and the cells an application can change.
Org edits the first formula after a table unless the editor was
opened on a specific definition line."
  (save-excursion
    (save-match-data
      (when (<= (point-min) origin (point-max))
        (goto-char origin)
        (let ((direct (org-at-TBLFM-p)))
          (when (if direct (re-search-backward "^[ \t]*|" nil t) (org-at-table-p))
            (let ((start (org-table-begin)) (end (org-table-end))
                  (case-fold-search t))
              (goto-char (if direct origin end))
              (list (and direct t)
                    (when (looking-at "\\(?:[ \t]*\n\\)*[ \t]*#\\+TBLFM:.*")
                      (emacsvox-org--table-value-check (match-beginning 0) (match-end 0)))
                    (emacsvox-org--table-value-check start end)))))))))

(defun emacsvox-org--check-formula-source (recalculate)
  "Check for stale definitions or cells at risk from RECALCULATE.
Return the live source buffer, keeping the editor selected on failure."
  (let* ((original emacsvox-org--formula-original)
         (origin org-table--fedit-source)
         (source (marker-buffer origin)))
    (unless (buffer-live-p source)
      (user-error "Original table is closed. Formula draft kept"))
    (with-current-buffer source
      (let ((state (emacsvox-org--formula-state origin)))
        (when (and (buffer-narrowed-p)
                   (not (equal state (save-restriction
                                       (widen) (emacsvox-org--formula-state origin)))))
          (user-error "Table or formula is outside the narrowed section. Formula draft kept"))
        (unless state
          (user-error "Original table is missing. Formula draft kept"))
        (when buffer-read-only
          (user-error "Table is read-only. Formula draft kept"))
        (unless (and (eq (car original) (car state))
                     (equal (cadr original) (cadr state)))
          (user-error "Formula changed since editing began. Formula draft kept"))
        (when (and recalculate (not (equal (nth 2 original) (nth 2 state))))
          (user-error "Table changed since editing began. Formula draft kept"))))
    source))

(defun emacsvox--advice-org-table-edit-formulas-around
    (original &rest arguments)
  "Open the interactive Org formula editor quietly and present its formula."
  (when (emacsvox-org--draft-open-p "*Edit Formulas*")
    (user-error "Finish or cancel the open formula draft first"))
  (let* ((report (eq ems--interactive-fn-name 'org-table-edit-formulas))
         (emacsvox-speak-messages (and (not report) emacsvox-speak-messages)))
    (prog1
        (emacsvox-org--read-table-definitions original arguments (not report))
      (when (eq (current-buffer) (get-buffer "*Edit Formulas*"))
        (let ((origin org-table--fedit-source))
          (setq emacsvox-org--table-draft (emacsvox-org--table-value-check)
                emacsvox-org--formula-original
                (with-current-buffer (marker-buffer origin)
                  (emacsvox-org--formula-state origin)))))
      (when report
        (emacsvox-org--present-table-editor-line
         'table-editor-opened 'navigation 'open-object)))))

(defun emacsvox-org--field-follow (target original arguments)
  "Report the state reached by TARGET through ORIGINAL with ARGUMENTS."
  (emacsvox-org--check-field-draft)
  (if (not (ems-interactive-p target))
      (apply original arguments)
    (let ((before org-table-follow-field-mode)
          (emacsvox-speak-messages nil))
      (prog1 (apply original arguments)
        (let ((changed (not (eq before org-table-follow-field-mode))))
          (emacsvox-org--submit-message-feedback
           (emacsvox-org--feedback-facts
            'org-table (if changed 'state-changed 'focus-entered)
            (if changed 'table-mode-toggled 'table-inspected))
           (if changed 'state-change 'inspection)
           (and changed (if org-table-follow-field-mode 'on 'off))
           (format "Org-Table-Follow-Field mode %s in current buffer"
                   (if org-table-follow-field-mode "enabled" "disabled"))))))))

(defun emacsvox-org--hidden-field-size ()
  "Count the hidden characters in the current field."
  (save-excursion
    (skip-chars-backward "^|\n")
    (let ((start (point)))
      (skip-chars-forward "^|\n\r")
      (cl-loop for pos = start then next while (< pos (point))
               for next = (next-char-property-change pos (point))
               when (invisible-p pos) sum (- next pos)))))

(defvar-local emacsvox-org--field-start nil
  "Start of the editable cell text below Org's instructions.")

(defvar-local emacsvox-org--field-original nil
  "Column and content check for the field being edited.")

(defun emacsvox-org--field-signature ()
  "Identify the cell at point without keeping another copy of its value."
  (save-excursion
    (save-match-data
      (when (org-table-check-inside-data-field t)
        (let ((column (org-table-current-column)))
          (skip-chars-backward "^|\n")
          (skip-chars-forward " \t")
          (let ((start (point)))
            (skip-chars-forward "^|\n\r")
            (skip-chars-backward " \t" start)
            (cons column (emacsvox-org--table-value-check start (point)))))))))

(defun emacsvox-org--field-body ()
  "Join the draft lines as one cell, keeping leading number signs and speech marks."
  (let* ((start (marker-position emacsvox-org--field-start))
         (end (point-max))
         (text (emacsvox-org--marked-copy (buffer-substring start end) start end)))
    (org-trim (replace-regexp-in-string "[ \t]*\n[ \t\n]*" " " text t t))))

(defun emacsvox--advice-org-table-finish-edit-field-around (original &rest arguments)
  "Save or cancel the open field.  Leave other calls to ORIGINAL with ARGUMENTS.
Org normally kills the draft before checking the source or aligning
the table.  Keep the editor open until both operations succeed."
  (if (not emacsvox-org--field-start)
      (apply original arguments)
    (let* ((editor (current-buffer))
           (position org-field-marker)
           (source (and (markerp position) (marker-buffer position)))
           (windows org-window-configuration)
           (signature emacsvox-org--field-original)
           (cancel org-note-abort)
           (text (unless cancel (save-restriction (widen) (emacsvox-org--field-body))))
           destination)
      (unless (buffer-live-p source)
        (user-error "Original table is closed. Field draft kept"))
      (with-current-buffer source
        (save-excursion
          (unless (<= (point-min) position (point-max))
            (user-error "Original cell is outside the narrowed section. Field draft kept"))
          (goto-char position)
          (unless (org-table-check-inside-data-field t)
            (user-error "Original cell is missing. Field draft kept"))
          (unless (or cancel (equal signature (emacsvox-org--field-signature)))
            (user-error "Cell changed since editing began. Field draft kept"))
          (condition-case nil
              (atomic-change-group
                (unless cancel
                  (org-table-get-field nil text)
                  (org-table-align))
                (setq destination (point))
                (unless (kill-buffer editor)
                  (user-error "Editor could not close. Field draft kept")))
            ((text-read-only buffer-read-only)
             (user-error "Table is read-only. Field draft kept")))))
      (set-window-configuration windows)
      (if-let* ((window (get-buffer-window source)))
          (select-window window)
        (pop-to-buffer-same-window source))
      (goto-char destination)
      (set-marker position nil)
      (if cancel
          (when (eq ems--interactive-fn-name 'org-kill-note-or-show-branches)
            (emacsvox-org--present-table-change 'table-editor-closed 'close-object))
        (message "New field value inserted")))))

(defun emacsvox--advice-org-table-edit-field-around
    (original &rest arguments)
  "Open or reveal a field, or report the new Follow Field mode state."
  (cond
   ((equal (car arguments) '(16))
    (emacsvox-org--field-follow 'org-table-edit-field original arguments))
   ((car arguments)
    (if (not (ems-interactive-p 'org-table-edit-field))
        (apply original arguments)
      (let ((before (emacsvox-org--hidden-field-size))
            (emacsvox-speak-messages nil))
        (prog1 (apply original arguments)
          (if (< (emacsvox-org--hidden-field-size) before)
              (emacsvox-org--present-table-change 'display-changed 'button)
            (emacsvox-org--submit-text
             (emacsvox-org--table-cell-content)
             (emacsvox-org--table-facts 'cell 'table-inspected) 'inspection))))))
   (t
    ;; Follow Field uses the same editor without asking for speech.
    (emacsvox-org--check-field-draft)
    (let* ((report (ems-interactive-p 'org-table-edit-field))
           (signature (emacsvox-org--field-signature))
           (emacsvox-speak-messages (and (not report) emacsvox-speak-messages)))
      (prog1
          (cl-letf (((symbol-function 'org-table-get-field)
                     (apply-partially #'emacsvox-org--copy-field
                                      (symbol-function 'org-table-get-field) (current-buffer))))
            (apply original arguments))
        (when (eq (current-buffer) (get-buffer "*Org Table Edit Field*"))
          (setq emacsvox-org--table-draft (emacsvox-org--table-value-check)
                emacsvox-org--field-start (point-marker)
                emacsvox-org--field-original signature))
        (when report
          (emacsvox-org--present-table-editor-line
           'table-editor-opened 'navigation 'open-object)))))))

(defun emacsvox-org--store-formula (original arguments)
  "Keep a formula draft until ORIGINAL finishes installing with ARGUMENTS.
Org converts references in the editor and closes it before recalculating.
Defer closing it until the table update succeeds.  On failure, restore
the draft in its original notation, the table and the selected window."
  (let* ((editor (current-buffer))
         (source (emacsvox-org--check-formula-source (car arguments)))
         (windows (current-window-configuration))
         (start (point))
         (position org-pos)
         (origin org-table--fedit-source)
         (draft (prepare-change-group))
         done)
    ;; Org closes the editor by name.  Never close a different open draft.
    (when-let* ((other (get-buffer "*Edit Formulas*")) ((not (eq editor other))))
      (user-error "Another formula editor is open. Both drafts kept"))
    (unwind-protect
        (with-current-buffer source
          (atomic-change-group
            (prog1
                (with-current-buffer editor
                  (let ((org-pos (copy-marker position))
                        (org-table--fedit-source (copy-marker origin))
                        (org-table-buffer-is-an org-table-buffer-is-an)
                        (kill-buffer-query-functions
                         (cons (lambda () (not (eq editor (current-buffer))))
                               kill-buffer-query-functions)))
                    (unwind-protect
                        (progn
                          (activate-change-group draft)
                          (apply original arguments))
                      (cancel-change-group draft))))
              (unless (kill-buffer editor)
                (user-error "Editor could not close. Formula draft kept"))
              (set-marker position nil)
              (set-marker origin nil)
              (setq done t))))
      (unless done
        (set-window-configuration windows)
        (when (eq editor (current-buffer)) (goto-char start))))))

(defun emacsvox-org--finish-formula (target original arguments)
  "Run ORIGINAL with ARGUMENTS in the notation selected for TARGET.
Even with spreadsheet input disabled, the editor can switch to A1
notation.  Org would then skip those formulas and empty the definition."
  (cond
   ((eq target 'org-table-fedit-abort)
    ;; Aborting leaves the editor buffer alive.  Its draft was discarded.
    (let ((editor (current-buffer)))
      (prog1 (apply original arguments)
        (when (buffer-live-p editor)
          (with-current-buffer editor
            (setq emacsvox-org--table-draft (emacsvox-org--table-value-check)))))))
   (t
    (let ((org-table-use-standard-references
           (or org-table-use-standard-references (and org-table-buffer-is-an 'from))))
      (if (not emacsvox-org--table-draft)
          (apply original arguments)
        (condition-case nil
            (emacsvox-org--store-formula original arguments)
          ((text-read-only buffer-read-only)
           (user-error "Table is read-only. Formula draft kept"))))))))

(defun emacsvox-org--close-formula-editor (target original arguments)
  "Report the result of closing the formula editor with TARGET.
ORIGINAL with ARGUMENTS returns to the row start on installation, and
to the exact field on cancellation.  A prefix also applies the formulas."
  (if (not (ems-interactive-p target))
      (emacsvox-org--finish-formula target original arguments)
    (let* ((emacsvox-speak-messages nil)
           (install (eq target 'org-table-fedit-finish))
           (column (when-let* (install ((car arguments))
                               (origin org-pos) ((markerp origin))
                               (source (marker-buffer origin)))
                     (with-current-buffer source
                       (save-excursion
                         (when (<= (point-min) origin (point-max))
                           (goto-char origin)
                           (when (org-at-table-p) (org-table-current-column)))))))
           (result (emacsvox-org--finish-formula target original arguments)))
      (if (and install (not (car arguments)) (stringp result))
          (emacsvox-org--submit-text
           result (emacsvox-org--feedback-facts 'org-table 'state-changed 'table-editor-closed)
           'state-change 'close-object)
        (save-excursion
          (when (and column (> column 0) (org-at-table-p))
            (org-table-goto-column column))
          (emacsvox-org--present-table-change 'table-editor-closed 'close-object)))
      result)))

(defun emacsvox-org--reference-spans (text)
  "Locate column and cell references in either notation in TEXT."
  (let ((start 0) spans)
    (while (string-match
            "@[0-9]+\\$[0-9]+\\|\\$[0-9]+\\|[a-zA-Z]+\\(?:[0-9]+\\|&\\)" text start)
      (push (cons (match-beginning 0) (match-end 0)) spans)
      (setq start (match-end 0)))
    (nreverse spans)))

(defun emacsvox-org--convert-references (convert text)
  "Keep the marks on each reference when CONVERT rewrites line TEXT.
Org changes reference notation in place and leaves literals alone."
  (let* ((line (emacsvox-org--marked-copy text (point) (line-end-position)))
         (result (funcall convert line)))
    (when-let* (((not (equal result line)))
                (protection (emacsvox-org--formula-protection line)))
      (save-match-data
        (let ((before (emacsvox-org--reference-spans line))
              (after (emacsvox-org--reference-spans result)))
          ;; If the correspondence is ambiguous, protect the formula.
          (if (/= (length before) (length after))
              (add-text-properties 0 (length result) protection result)
            (cl-loop for (a . b) in before for (c . d) in after
                     for old = (substring line a b)
                     unless (equal old (substring result c d))
                     do (when-let* ((marks (emacsvox-org--formula-protection old)))
                          (add-text-properties c d marks result)
                          (emacsvox--overlay-nonsticky
                           c d '(emacsvox-aural--password-source personality) result)))))))
    result))

(defun emacsvox--advice-org-table-fedit-convert-buffer-around (original convert)
  "Let ORIGINAL apply CONVERT with speech marks on the translated references."
  (funcall original (apply-partially #'emacsvox-org--convert-references convert)))

(defun emacsvox-org--move-formula-row (original arguments)
  "Read the source cell reached by ORIGINAL with ARGUMENTS.
Org switches windows before moving and can signal a boundary error
before switching back.  Leave both points intact in that case."
  (let* ((origin org-pos)
         (source (and (markerp origin) (marker-buffer origin)))
         (window (and source (get-buffer-window source)))
         (before (and source (marker-position origin)))
         finished)
    (unwind-protect
        (prog1 (save-selected-window
                 ;; Org calls line motions interactively, including on
                 ;; separators it skips.  Only report the final field.
                 (cl-letf (((symbol-function 'emacsvox-speak-line) #'ignore)
                           ((symbol-function 'emacsvox-speak-visual-line) #'ignore))
                   (apply original arguments)))
          (setq finished t)
          (when (and source (eq source (marker-buffer origin)))
            (with-current-buffer source
              (save-excursion
                (goto-char origin)
                (if (= before (point))
                    (emacsvox-org--submit-text
                     (emacsvox-org--table-cell-content)
                     (emacsvox-org--table-facts 'cell 'table-navigation 'operation-failed)
                     'navigation)
                  (emacsvox-org--present-table-after-movement))))))
      (when (and (not finished) (window-live-p window)
                 (eq (window-buffer window) source))
        (set-window-point window before)))))

(defun emacsvox-org--shift-reference (shift ref &rest args)
  "Apply SHIFT to REF with ARGS, keeping marks on the changed part."
  (let* ((protection
          (save-match-data
            (when (and (match-beginning 0) (equal ref (match-string-no-properties 0)))
              (emacsvox-org--field-protection (match-beginning 0) (match-end 0)))))
         (result (apply shift ref args)))
    (if (not protection) result
      (setq result (apply #'propertize result protection))
      (emacsvox--overlay-nonsticky
       0 (length result) '(emacsvox-aural--password-source personality) result)
      result)))

(defun emacsvox-org--edit-formula-reference (target original arguments)
  "Report the source row or formula after TARGET runs ORIGINAL with ARGUMENTS."
  (if (not (eq ems--interactive-fn-name target))
      (apply original arguments)
    (let ((emacsvox-speak-messages nil))
      (if (memq target '(org-table-fedit-line-up org-table-fedit-line-down))
          (emacsvox-org--move-formula-row original arguments)
        (let ((before (buffer-substring-no-properties (line-beginning-position)
                                                      (line-end-position))))
          (prog1 (cl-letf (((symbol-function 'org-table-shift-refpart)
                            (apply-partially #'emacsvox-org--shift-reference
                                             (symbol-function 'org-table-shift-refpart))))
                   (apply original arguments))
            (if (equal before (buffer-substring-no-properties (line-beginning-position)
                                                              (line-end-position)))
                (emacsvox-org--present-table-editor-line 'table-inspected 'inspection)
              (emacsvox-org--present-table-editor-line
               'table-reference-changed 'state-change 'button))))))))

(defun emacsvox-org--highlighted-reference (source fallback)
  "Read the field highlighted in SOURCE, or use FALLBACK for a range.
Org also highlights the formula destination, even on a literal.  Use
only the secondary selection in the source table."
  (let ((fields (cl-loop for ov in org-table-rectangle-overlays
                         when (and (eq (overlay-buffer ov) source)
                                   (eq (overlay-get ov 'face) 'secondary-selection))
                         collect ov)))
    (when (and fields (buffer-live-p source))
      (with-current-buffer source
        (save-excursion
          (let ((start (overlay-start (car fields))) (end (overlay-end (car fields))))
            (when (<= (point-min) start end (point-max))
              (goto-char start)
              (if (or (cdr fields) (search-forward "|" end t))
                  fallback
                (emacsvox-org--table-cell-content)))))))))

(defun emacsvox-org--inspect-formula (target original arguments fallback)
  "Read TARGET's message or selected field after ORIGINAL with ARGUMENTS.
Use FALLBACK for a highlighted range or a toggle without a message."
  (let* ((show (eq target 'org-table-show-reference))
         (muted (and show (save-match-data
                            (and (org-in-regexp "\\$[0-9]+")
                                 (plist-get (emacsvox-org--field-protection
                                             (match-beginning 0) (match-end 0))
                                            'personality))))))
    (if (not (ems-interactive-p target))
        ;; The editor highlights the reference again after each command.
        ;; Keep automatic highlighting quiet after an explicit lookup.
        (let ((emacsvox-speak-messages
               (and emacsvox-speak-messages (not muted)
                    (not (and show (eq this-command target)
                              (bound-and-true-p org-table--fedit-source))))))
          (emacsvox-org--inspect-with-constants target original arguments))
      (let* ((source (and show (markerp org-pos) (marker-buffer org-pos)))
             (emacsvox-speak-messages nil)
             notice
             (emacsvox--message-presenter
              (lambda (_args text)
                (when (and (stringp text) (not (string-empty-p text)))
                  (setq notice text))))
             (result (save-selected-window
                       (emacsvox-org--inspect-with-constants target original arguments))))
        (emacsvox-org--submit-text
         (or (and muted notice (string-prefix-p "Column " notice)
                  (propertize notice 'personality 'inaudible))
             notice (and (stringp result) result)
             (if show (or (emacsvox-org--highlighted-reference source fallback)
                          (emacsvox-org--line-content))
               fallback))
         (emacsvox-org--feedback-facts
          'org-edit-buffer 'focus-entered 'table-inspected)
         'inspection)
        result))))

;;; Explicit table reading, separate from native editing feedback:

(defun emacsvox-org--table-link-text (link text start end)
  "Keep the source spans when reading or copying an unlabeled table LINK.
START and END bound the link in TEXT, excluding trailing space."
  (let* ((raw (org-element-property :raw-link link))
         (target (pcase (org-element-property :format link)
                   ('bracket (org-link-unescape (substring text (+ start 2) (- end 2))))
                   ('angle (substring text (1+ start) (1- end)))
                   (_ (substring text start end)))))
    (if (equal raw target) target
      ;; Expansion of a link abbreviation can change all the offsets.
      (emacsvox--filter-kill start end (lambda () raw) text))))

(defun emacsvox-org--table-objects-text (text objects offset)
  "Read Org OBJECTS from cell TEXT, starting at zero-based OFFSET.
Org parses a separate string without the original voices or visibility.
Use the parsed positions to take each spoken part from the same source."
  (mapconcat
   (lambda (object)
     (if (stringp object)
         (substring text offset (cl-incf offset (length object)))
       (let* ((start (1- (org-element-begin object)))
              (blank (or (org-element-property :post-blank object) 0))
              (contents (org-element-contents object)))
         (setq offset (1- (org-element-end object)))
         (concat
          (cond
           (contents
            (emacsvox-org--table-objects-text
             text contents (1- (org-element-contents-begin object))))
           ((memq (org-element-type object) '(code verbatim))
            (substring text (1+ start) (- offset blank 1)))
           ((eq (org-element-type object) 'link)
            (emacsvox-org--table-link-text object text start (- offset blank))))
          (make-string blank ?\s)))))
   objects ""))

(defun emacsvox-org--table-plain-text (text)
  "Return logical Org cell TEXT, using link labels and literal code values.
Formulas are not evaluated.  Unrecognized syntax remains literal."
  (if (not (string-match-p "[][*/_=~+]" text)) text
    (emacsvox-org--table-objects-text
     text (org-element-parse-secondary-string
           text '(bold italic underline strike-through code verbatim link))
     0)))

(defun emacsvox-org--table-snapshot ()
  "Return a fresh logical Org table cell, excluding source/example blocks."
  (when (and (org-at-table-p)
             (org-element-lineage (org-element-at-point) '(table) t))
    (emacsvox-table-reader--source-cell
     (cons (org-table-begin) (org-table-end)) nil
     #'emacsvox-org--table-plain-text
     (lambda (line) (string-match-p "\\`[ \t]*|[-+|]+[ \t]*\\'" line)))))

(defun emacsvox-org--table-submit (text occasion presentation icon)
  "Submit reader TEXT under Org OCCASION, PRESENTATION and ICON."
  (let* ((emacsvox-org--table-presentation-occasion occasion)
         (facts (emacsvox-org--table-facts
                 (if (memq presentation '(context dimensions)) 'coordinates 'cell)
                 (if (eq occasion 'navigation) 'table-navigation 'table-inspection)
                 (if (eq occasion 'state-change) 'state-changed 'focus-entered)
                 emacsvox-table-reader--presentation-cell)))
    ;; Existing cell/header options keep their registered meanings.  Whole
    ;; row/column speech carries coordinates without pretending to be a cell.
    (when (memq presentation '(row column))
      (setq facts (cl-loop for (key value) on facts by #'cddr
                           unless (eq key :org-table-presentation)
                           append (list key value))))
    (emacsvox-table-reader--submit-source text 'org facts occasion icon)))

(provide 'emacsvox-org-tables)

;;; emacsvox-org-tables.el ends here

;;; emacsvox-forms.el --- Speech enable  forms mode -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1996 by T. V. Raman
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: emacsvox, audio interface to emacs forms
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
;; Provide additional advice to forms-mode 
;;; Code:

;;; Dependencies and declarations:

(require 'forms)
(require 'emacsvox-preamble)
(require 'emacsvox-aural-submission)

(declare-function emacsvox--restore-inserted-masks "emacsvox-advice-editing")
(declare-function emacsvox--restore-inserted-voices "emacsvox-advice-editing")
(declare-function emacsvox--text-for-insertion "emacsvox-advice-editing")
(declare-function emacsvox-advice-completion--typed-text "emacsvox-advice-completion")

;;; Forward variable declarations:

(defvar forms--current-record)
(defvar forms--markers)
(defvar forms--elements)
(defvar forms--dyntexts)
(defvar forms--mode-setup)
(defvar forms--the-record-list)
(defvar forms--rw-face)
(defvar forms-format-list)
(defvar forms--file-buffer)
(defvar forms--total-records)
(defvar forms-file)
(defvar forms-read-only)

;;;  Helper functions

(defvar emacsvox-forms-current-record-summarizer
  'emacsvox-forms-speak-field
  "Summarizer function for summarizing a record. Default is to
speak the first field")
(make-variable-buffer-local
 emacsvox-forms-current-record-summarizer)

(defun emacsvox-forms--no-records ()
  "Report an empty view without naming a record or field."
  (emacsvox-aural-submit
   "No records" :module 'forms :occasion 'navigation
   :facts '(:role field :states (empty) :events (operation-failed))))

(defun emacsvox-forms-summarize-current-record ()
  "Summarize current record"
  (interactive)
  (if (zerop forms--total-records) (emacsvox-forms--no-records)
    (funcall emacsvox-forms-current-record-summarizer)))

(defun emacsvox-forms-summarize-current-position ()
  "Summarize current position in list of records"
  (interactive)
  (if (zerop forms--total-records) (emacsvox-forms--no-records)
    (tts-speak
     (format "Record %s of %s from %s"
             forms--current-record forms--total-records forms-file))))

(defvar emacsvox-forms-rw-voice 'paul
  "Personality for read-write fields. ")

(defvar emacsvox-forms-ro-voice 'voice-annotate
  "Personality for read-only fields. ")

(defun emacsvox-forms--first-field ()
  "Place point at the first displayed value if the form has a record."
  (when (and (> forms--total-records 0) (> (length forms--markers) 0))
    (goto-char (aref forms--markers 0))))

(defun emacsvox-forms--label-widths ()
  "Return the widths of the labels before, between and after values.
Forms records the start of each value.  Use the text it has already
rendered for computed labels so that review cannot run the code again."
  (let ((widths (make-vector (1+ (length forms--markers)) 0))
        (field 0) (dynamic 0))
    (dolist (part forms-format-list)
      (if (numberp part)
          (cl-incf field)
        (let ((label (if (stringp part) part
                       (prog1 (aref forms--dyntexts dynamic) (cl-incf dynamic)))))
          (cl-incf (aref widths field) (if (characterp label) 1 (length label))))))
    widths))

(defun emacsvox-forms--record-text (start end)
  "Copy START to END with its explicit voices and masks."
  (emacsvox--text-for-insertion
   (emacsvox-advice-completion--typed-text
    (buffer-substring-no-properties start end) start end)))

(defun emacsvox-forms--carry-fields (&optional to-data)
  "Keep masks and deliberate voices on corresponding fields.
Forms discards properties in both directions.  TO-DATA transfers them
from the form to its record, otherwise use the rendered form as target.
A field may move or be omitted in the display."
  (let* ((values (vconcat forms--the-record-list))
         (offsets (make-vector (length values) nil))
         (pos (with-current-buffer forms--file-buffer (line-beginning-position)))
         (source (if to-data (current-buffer) forms--file-buffer))
         (target (if to-data forms--file-buffer (current-buffer)))
         (sep (and forms-multi-line (string-to-char forms-multi-line))))
    (dotimes (i (length values))
      (aset offsets i pos)
      (cl-incf pos (+ (length (aref values i)) (length forms-field-sep))))
    (dotimes (i (length forms--markers))
      (let* ((index (aref forms--elements i))
             (size (length (aref values index)))
             (displayed (marker-position (aref forms--markers i)))
             (stored (aref offsets index))
             (from (if to-data displayed stored))
             (to (if to-data stored displayed)))
        (when-let* (((> size 0))
                    (copy (with-current-buffer source
                            (when (<= (point-min) from (+ from size) (point-max))
                              (emacsvox-forms--record-text from (+ from size))))))
          (when sep
            (subst-char-in-string (if to-data ?\n sep) (if to-data sep ?\n) copy t))
          (with-current-buffer target
            (when (and (<= (point-min) to (+ to size) (point-max))
                       (equal copy (buffer-substring-no-properties to (+ to size))))
              (emacsvox--restore-inserted-masks to (emacsvox-aural--mask-passwords copy))
              (emacsvox--restore-inserted-voices to (+ to size) copy))))))))

(defun emacsvox-forms--displayed-record (_record)
  "Restore speech marks after Forms has applied its own formatting."
  (emacsvox-forms--carry-fields))

(defun emacsvox-forms--updated-record ()
  "Keep the edited fields' speech marks on the in-memory record."
  (emacsvox-forms--carry-fields t))

(advice-add 'forms--show-record :after #'emacsvox-forms--displayed-record)
(advice-add 'forms--update :after #'emacsvox-forms--updated-record)

(defun emacsvox-forms--text (start end voice)
  "Read START through END with VOICE on ordinary text."
  (let ((text (emacsvox-aural-source-substring start end))
        (pos 0))
    (while (< pos (length text))
      (let* ((next (next-property-change pos text (length text)))
             (faces (get-text-property pos emacsvox-aural-source-faces-property text))
             (style (emacsvox-aural--string-style text pos faces)))
        ;; Forms uses the region face as the background of every editable
        ;; field.  Keep the configured field voice on that background.
        (when (and (not (get-text-property pos 'personality text))
                   (or (not style)
                       (and (eq forms--rw-face 'region)
                            (equal '(region) (emacsvox-aural--source-face-names faces))
                            (not (emacsvox-aural-voice-inaudible-p style)))))
          (put-text-property pos next 'personality voice text))
        (setq pos next)))
    (emacsvox-aural--describe-passwords text t)))

(defun emacsvox-forms--read-field (&optional icon)
  "Read the field containing point, including ICON on navigation."
  (when (and (> forms--total-records 0) (> (length forms--markers) 0))
    (let* ((i (or (cl-position-if (lambda (m) (<= m (point)))
                                  forms--markers :from-end t) 0))
           (widths (emacsvox-forms--label-widths))
           (marker (marker-position (aref forms--markers i)))
           (next (if (< (1+ i) (length forms--markers))
                     (marker-position (aref forms--markers (1+ i)))
                   (save-restriction (widen) (point-max))))
           (start (min (point-max) (max (point-min) marker)))
           (end (min (point-max) (max start (- next (aref widths (1+ i))))))
           ;; The first label can include several lines of instructions.
           (label-start (max (- marker (aref widths i))
                             (save-excursion (goto-char start) (line-beginning-position))))
           (label (and (<= marker (point-max))
                       (string-trim (emacsvox-forms--text
                                     label-start start emacsvox-forms-ro-voice))))
           (value (emacsvox-forms--text start end emacsvox-forms-rw-voice))
           (empty (string-blank-p value))
           (spoken (if empty "blank" value))
           (text (if (or (not label) (string-empty-p label)) spoken
                   (concat label " " spoken)))
           (args (list :module 'forms :occasion (if icon 'navigation 'inspection)
                       :facts (append '(:role field)
                                      (when empty '(:states (empty)))
                                      (when icon '(:events (focus-entered))))
                       :compatibility-actions
                       (when icon (list (emacsvox-aural-compatibility-icon icon))))))
      (apply #'emacsvox-aural-submit
             (propertize text emacsvox-aural-object-property
                         (list 'forms 'record forms--current-record 'field (1+ i)))
             args))))

(defun emacsvox-forms-speak-field ()
  "Read the current field name and value from anywhere in the field."
  (interactive)
  (if (zerop forms--total-records) (emacsvox-forms--no-records)
    (emacsvox-forms--read-field)))

;;;  Advise interactive  commands
(cl-loop
 for target in
 '(forms-search-forward forms-search-backward)
 for function = (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(progn
     (defun ,function (&rest _)
       "Cue and speak after an interactive Forms search."
       (when (ems-interactive-p ',target)
         (emacsvox-icon 'search-hit)
         (emacsvox-speak-line)))
     (advice-add
      ',target :after #',function '((name . emacsvox))))))

(defvar emacsvox-forms--deleting nil
  "Form in which an interactive deletion is in progress.")

(defun emacsvox-forms--empty-form ()
  "Leave a fresh insertion position after removing the only record."
  (let ((inhibit-read-only t))
    (erase-buffer)
    (insert "No records\n"
            (substitute-command-keys "Use \\[forms-insert-record] to create new records.\n"))
    (goto-char (point-min))
    (setq forms--current-record 1
          forms-fields nil forms--the-record-list nil
          buffer-read-only t)
    (fillarray forms--markers nil)
    (fillarray forms--dyntexts nil)
    (set-buffer-modified-p nil)))

(defun emacsvox-forms--jump (original number &optional relative)
  "Report a failed step to NUMBER or let ORIGINAL handle the jump.
Forms checks the range here, including after recounting the records."
  (cond
   ;; Emacs 30 and 31 ask for record zero after deleting the final row.
   ((and (eq emacsvox-forms--deleting (current-buffer))
         (zerop forms--total-records) (zerop number))
    (emacsvox-forms--empty-form))
   ((and (or (zerop forms--total-records)
             (and relative (not (<= 1 number forms--total-records))))
         (memq ems--interactive-fn-name
               '(forms-next-record forms-prev-record forms-first-record
                 forms-last-record forms-jump-record))
         (ems-interactive-p ems--interactive-fn-name))
    (if (zerop forms--total-records)
        (emacsvox-forms--no-records)
      (emacsvox-aural-submit
       (if (< number 1) "First record" "Last record")
       :module 'forms :occasion 'navigation :facts '(:events (operation-failed)))))
   (t (funcall original number relative))))

(advice-add 'forms-jump-record :around #'emacsvox-forms--jump)

(cl-loop
 for target in '(forms-next-record forms-prev-record
                 forms-first-record forms-last-record forms-jump-record)
 for function = (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(progn
     (defun ,function (&rest _)
       "Select the first field and summarize the record reached."
       (when (and (ems-interactive-p ',target) (emacsvox-forms--first-field))
         (if (eq emacsvox-forms-current-record-summarizer 'emacsvox-forms-speak-field)
             (emacsvox-forms--read-field 'select-object)
           (emacsvox-icon 'select-object)
           (emacsvox-forms-summarize-current-record))))
     (advice-add
      ',target :after #',function '((name . emacsvox))))))

(defun emacsvox--advice-forms-exit-after (&rest _)
  "Cue and speak the mode line after interactively exiting Forms."
  (when (ems-interactive-p 'forms-exit)
    (emacsvox-icon 'close-object)
    (emacsvox-speak-mode-line)))

(advice-add
 'forms-exit :after #'emacsvox--advice-forms-exit-after
 '((name . emacsvox)))

(defun emacsvox-forms--move-field (original &rest args)
  "Read the field reached by ORIGINAL when the form has a record."
  (cond
   ((not (and (memq ems--interactive-fn-name '(forms-next-field forms-prev-field))
              (ems-interactive-p ems--interactive-fn-name)))
    (apply original args))
   ((zerop forms--total-records) (emacsvox-forms--no-records))
   (t (prog1 (apply original args)
        (emacsvox-forms--read-field 'large-movement)))))

(dolist (command '(forms-next-field forms-prev-field))
  (advice-add command :around #'emacsvox-forms--move-field))

(defun emacsvox-forms--confirm (icon)
  "Present ICON for a completed Forms operation."
  (emacsvox-aural-submit-actions
   :module 'forms :occasion 'state-change :facts '(:events (operation-completed))
   :compatibility-actions (list (emacsvox-aural-compatibility-icon icon))))

(defun emacsvox--advice-forms-delete-record-around (original &rest args)
  "Confirm a record removed by ORIGINAL with ARGS."
  (cond
   ((not (ems-interactive-p 'forms-delete-record)) (apply original args))
   ((zerop forms--total-records) (emacsvox-forms--no-records))
   (t
    (let ((before forms--total-records)
          (emacsvox-forms--deleting (current-buffer)))
      (prog1 (apply original args)
        (when (< forms--total-records before)
          (emacsvox-forms--confirm 'delete-object)))))))

(advice-add
 'forms-delete-record :around #'emacsvox--advice-forms-delete-record-around
 '((name . emacsvox)))

(defun emacsvox--advice-forms-insert-record-after (&rest _)
  "Cue after interactively inserting a Forms record."
  (when (ems-interactive-p 'forms-insert-record)
    (emacsvox-forms--confirm 'open-object)))

(advice-add
 'forms-insert-record :after #'emacsvox--advice-forms-insert-record-after
 '((name . emacsvox)))

(defvar-local emacsvox-forms--filtered-data nil
  "Private, non-file data buffer belonging to a filtered form.")

(defvar-local emacsvox-forms--private-records nil
  "Non-nil only in a copy of the records prepared for filtering.")

(defvar emacsvox--batch-save-observer)

(defun emacsvox--advice-forms-save-buffer-around (original &rest args)
  "Confirm a write to the data file by ORIGINAL with ARGS."
  (when emacsvox-forms--filtered-data
    (signal 'buffer-read-only (list (current-buffer))))
  (if (not (ems-interactive-p 'forms-save-buffer))
      (apply original args)
    (let* ((data forms--file-buffer)
           saved
           (emacsvox--batch-save-observer
            (lambda () (when (eq (current-buffer) data) (setq saved t)))))
      (prog1 (apply original args)
        (when saved (emacsvox-forms--confirm 'save-object))))))

(advice-add
 'forms-save-buffer :around #'emacsvox--advice-forms-save-buffer-around
 '((name . emacsvox)))

;;;  smart filters

(defun emacsvox-forms--dispose-data ()
  "Release the form's private copy if Forms has not already done so."
  (when (buffer-live-p emacsvox-forms--filtered-data)
    (kill-buffer emacsvox-forms--filtered-data)))

(defun emacsvox-forms--copy-records (source)
  "Get a separate copy of the records in SOURCE, a buffer or file."
  (let ((data (generate-new-buffer " *Filtered records*")))
    (condition-case err
        (with-current-buffer data
          (buffer-disable-undo)
          (if (bufferp source)
              (insert (with-current-buffer source
                        (emacsvox-forms--record-text (point-min) (point-max))))
            (insert-file-contents source))
          (goto-char (point-min))
          (set-buffer-modified-p nil)
          (setq buffer-read-only t emacsvox-forms--private-records t)
          data)
      ((error quit) (kill-buffer data) (signal (car err) (cdr err))))))

(defun emacsvox-forms--setup (original &rest args)
  "Give ORIGINAL private data when a control uses the Emacsvox filter.
Forms normally transforms the actual visiting buffer and may save it
on exit.  Only substitute the form's own data file during setup."
  (let ((form (current-buffer))
        (control buffer-file-name)
        (visit (symbol-function 'find-file-noselect))
        created)
    (unwind-protect
        (prog1
            (cl-letf (((symbol-function 'find-file-noselect)
                       (lambda (file &rest options)
                         (if (and (eq form (current-buffer))
                                  forms--mode-setup (equal forms-file file)
                                  (or emacsvox-forms--filtered-data
                                      (memq #'emacsvox-forms-flush-unwanted-records
                                            (ensure-list forms-read-file-filter))))
                             (progn
                               (unless emacsvox-forms--filtered-data
                                 (setq created (emacsvox-forms--copy-records
                                                (or (find-buffer-visiting file) file))
                                       emacsvox-forms--filtered-data created))
                               (setq forms-read-only t forms-write-file-filter nil)
                               (add-hook 'kill-buffer-hook #'emacsvox-forms--dispose-data nil t)
                               emacsvox-forms--filtered-data)
                           (apply visit file options)))))
              (apply original args))
          (when (and emacsvox-forms--filtered-data (zerop forms--total-records))
            (let ((inhibit-read-only t))
              (erase-buffer)
              (insert "0 records after filtering\n")
              (goto-char (point-min))
              (set-buffer-modified-p nil)))
          (setq created nil))
      (when (buffer-live-p created)
        (kill-buffer created)
        (when (buffer-live-p form)
          (with-current-buffer form
            (setq emacsvox-forms--filtered-data nil)
            ;; Forms has detached and emptied the control before it asks
            ;; for the initial filter.  Do not leave an unusable form.
            (when (and control (not buffer-file-name) (zerop (buffer-size)))
              (kill-buffer form))))))))

(advice-add 'forms-mode :around #'emacsvox-forms--setup)

(defun emacsvox-forms--exclude (data pattern)
  "Remove records matching PATTERN from the private DATA copy."
  (with-current-buffer data
    (let ((inhibit-read-only t))
      (flush-lines pattern (point-min) (point-max)))
    (goto-char (point-min))
    (set-buffer-modified-p nil)))

(defun emacsvox-forms-flush-unwanted-records ()
  "Exclude matching records from a read-only copy.
Use this as a Forms read filter or call it from a form."
  (interactive)
  (if (derived-mode-p 'forms-mode)
      (emacsvox-forms-rerun-filter)
    (let ((pattern (read-from-minibuffer "Specify filter pattern: ")))
      (unless (string-empty-p pattern)
        (if (or (not emacsvox-forms--private-records)
                (called-interactively-p 'interactive))
            (let ((data (emacsvox-forms--copy-records (current-buffer))))
              (unwind-protect
                  (progn
                    (emacsvox-forms--exclude data pattern)
                    (switch-to-buffer data)
                    (rename-buffer "*Filtered records*" t)
                    (special-mode)
                    (setq data nil))
                (when (buffer-live-p data) (kill-buffer data))))
          (emacsvox-forms--exclude (current-buffer) pattern))))))

(defun emacsvox-forms--view (data)
  "Show DATA using the current form's prepared layout and fresh markers."
  (let ((view (generate-new-buffer (format "*Filtered %s*" (buffer-name))))
        (locals (buffer-local-variables))
        success)
    (unwind-protect
        (progn
          (with-current-buffer view
            ;; Reuse the validated layout.  Evaluating the control a second
            ;; time can ask for a different data file.
            (dolist (binding locals)
              (when (and (consp binding)
                         (or (string-prefix-p "forms-" (symbol-name (car binding)))
                             (eq 'emacsvox-forms-current-record-summarizer (car binding))))
                (set (make-local-variable (car binding)) (cdr binding))))
            (setq emacsvox-forms--filtered-data data
                  forms--markers (make-vector (length forms--markers) nil)
                  forms--dyntexts (make-vector (length forms--dyntexts) nil)
                  forms-read-only t forms-read-file-filter nil forms-insert-after nil
                  forms--current-record 1)
            (cl-letf (((symbol-function 'forms--help) #'ignore))
              (forms-mode)))
          (switch-to-buffer view)
          (setq success t))
      (unless success (kill-buffer view)))))

(defun emacsvox-forms-rerun-filter ()
  "Exclude matching records in a new read-only view of this form.
The original form, its data buffer and any unsaved edits stay intact."
  (interactive)
  (let ((pattern (read-from-minibuffer "Specify filter pattern: ")))
    (unless (string-empty-p pattern)
      (let ((data (emacsvox-forms--copy-records forms--file-buffer))
            (record forms--current-record))
        (unwind-protect
            (progn
              ;; Include an edit still in the form without committing it
              ;; or running the control's update hook.
              (when (> forms--total-records 0)
                (with-current-buffer data (forward-line (1- record)))
                (let ((forms--file-buffer data)
                      (forms--the-record-list forms--the-record-list)
                      (forms-modified-record-filter nil) (inhibit-read-only t))
                  (if (and (buffer-modified-p) (not forms-read-only))
                      (save-excursion (forms--update))
                    (emacsvox-forms--carry-fields t))))
              (emacsvox-forms--exclude data pattern)
              (emacsvox-forms--view data)
              (setq data nil)
              (message "%d records after filtering" forms--total-records))
          (when (buffer-live-p data) (kill-buffer data)))))))

;;;  emacsvox forms find file
;;;###autoload
(defun emacsvox-forms-find-file (filename)
  "Visit a forms file"
  (interactive
   (list
    (read-file-name "Forms file: "
                    (expand-file-name "forms/"
                                      emacsvox-etc-directory))))
  ;; Forms evaluates the control file after making the settings local.
  (forms-find-file filename))

;;;  bind smart filters
(cl-declaim (special forms-mode-map forms-mode-ro-map
                     forms-mode-edit-map))
(add-hook
 'forms-mode-hooks
 #'(lambda nil 
     (mapc
      #'(lambda (map)
          (define-key map "\C-m" 'emacsvox-forms-rerun-filter)
          (define-key map "."
                      'emacsvox-forms-summarize-current-position)
          (define-key map "," 'emacsvox-forms-summarize-current-record))
      (list forms-mode-ro-map 
            forms-mode-map))
     (emacsvox-forms--first-field)))

(provide  'emacsvox-forms)

;;; emacsvox-forms.el ends here

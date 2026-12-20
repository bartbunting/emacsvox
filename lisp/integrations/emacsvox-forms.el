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

;;; Forward variable declarations:

(defvar forms--current-record)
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

(defun emacsvox-forms-summarize-current-record ()
  "Summarize current record"
  (interactive)
  
  (funcall emacsvox-forms-current-record-summarizer))

(defun emacsvox-forms-summarize-current-position ()
  "Summarize current position in list of records"
  (interactive)
  (tts-speak
   (format "Record %s of %s from %s"
           forms--current-record forms--total-records forms-file)))

(defvar emacsvox-forms-rw-voice 'paul
  "Personality for read-write fields. ")

(defvar emacsvox-forms-ro-voice 'voice-annotate
  "Personality for read-only fields. ")

(defun emacsvox-forms-speak-field ()
  "Speak current form field name and value.
Assumes that point is at the front of a field value."
  (interactive)
  (let ((name nil)
        (value nil)
        (n-start nil))
    (save-excursion
      (backward-char 1)
      (setq n-start (point)))
    (setq name (buffer-substring n-start (point)))
    (setq value
          (buffer-substring
           (point)
           (or
            (next-single-property-change (point) 'read-only)
            (point))))
    (put-text-property 0 (length name)
                       'personality
                       emacsvox-forms-ro-voice name)
    (put-text-property 0 (length value)
                       'personality emacsvox-forms-rw-voice value)
    (tts-speak (concat name " " value))))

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

(cl-loop
 for target in '(forms-next-record forms-prev-record)
 for function = (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(progn
     (defun ,function (&rest _)
       "Cue and summarize after interactive Forms record movement."
       (when (ems-interactive-p ',target)
         (emacsvox-icon 'select-object)
         (goto-char
          (next-single-property-change
           (point) 'read-only (current-buffer) (point-max)))
         (emacsvox-forms-summarize-current-record)))
     (advice-add
      ',target :after #',function '((name . emacsvox))))))

(cl-loop
 for target in '(forms-first-record forms-last-record forms-jump-record)
 for function = (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(progn
     (defun ,function (&rest _)
       "Cue and summarize after interactive Forms record selection."
       (when (ems-interactive-p ',target)
         (emacsvox-icon 'select-object)
         (emacsvox-forms-summarize-current-record)))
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

(cl-loop
 for target in '(forms-next-field forms-prev-field)
 for function = (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(progn
     (defun ,function (&rest _)
       "Cue and speak after interactive Forms field movement."
       (when (ems-interactive-p ',target)
         (emacsvox-icon 'large-movement)
         (emacsvox-forms-speak-field)))
     (advice-add
      ',target :after #',function '((name . emacsvox))))))

(defun emacsvox-forms--confirm (icon)
  "Present ICON for a completed Forms operation."
  (emacsvox-aural-submit-actions
   :module 'forms :occasion 'state-change :facts '(:events (operation-completed))
   :compatibility-actions (list (emacsvox-aural-compatibility-icon icon))))

(defun emacsvox--advice-forms-delete-record-around (original &rest args)
  "Confirm a record removed by ORIGINAL with ARGS."
  (if (not (ems-interactive-p 'forms-delete-record))
      (apply original args)
    (let ((before forms--total-records))
      (prog1 (apply original args)
        (when (< forms--total-records before)
          (emacsvox-forms--confirm 'delete-object))))))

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

(defvar emacsvox--batch-save-observer)

(defun emacsvox--advice-forms-save-buffer-around (original &rest args)
  "Confirm a write to the data file by ORIGINAL with ARGS."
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

(defun emacsvox-forms-flush-unwanted-records ()
  "Prompt for pattern and flush matching lines"
  (interactive)
  (let ((pattern (read-from-minibuffer
                  "Specify filter pattern")))
    (when (> (length pattern) 0)
      (flush-lines
       pattern))))

(defun emacsvox-forms-rerun-filter ()
  "Rerun filter --allows us to nuke more matching records"
  (interactive)
  (with-current-buffer forms--file-buffer
    (let ((inhibit-read-only t)
          (file-modified (buffer-modified-p)))
      (emacsvox-forms-flush-unwanted-records)
      (if (not file-modified) (set-buffer-modified-p
                               nil))))
  (let (ro)
    (setq forms--total-records
          (with-current-buffer forms--file-buffer
            (prog1
                (progn
                  (bury-buffer (current-buffer))
                  (setq ro buffer-read-only)
                  (count-lines (point-min) (point-max))))))
    (if ro
        (setq forms-read-only t)))
  (message "%s records after filtering"
           forms--total-records))

;;;  emacsvox forms find file
;;;###autoload
(defun emacsvox-forms-find-file (filename)
  "Visit a forms file"
  (interactive
   (list
    (read-file-name "Forms file: "
                    (expand-file-name "forms/"
                                      emacsvox-etc-directory))))
  (load-file filename)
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
     ;; move to first field
     (forms-next-field 1)))

(provide  'emacsvox-forms)

;;; emacsvox-forms.el ends here

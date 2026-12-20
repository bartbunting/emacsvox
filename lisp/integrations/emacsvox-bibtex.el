;;; emacsvox-bibtex.el --- Speech enable bibtex -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1995 by T. V. Raman
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: emacsvox, audio interface to emacs, bibtex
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
;; Speech extensions for bibtex mode.
;;; Code:

;;; Dependencies and declarations:

(require 'emacsvox-preamble)
(require 'emacsvox-advice-editing)

(require 'bibtex)

(defmacro emacsvox-bibtex--define-after-advice (target &rest body)
  "Define direct after advice for interactive BibTeX TARGET using BODY."
  (declare (indent 1))
  (let ((function
         (intern (format "emacsvox--advice-%s-after" target))))
    `(progn
       (defun ,function (&rest _)
         ,(format "Provide spoken feedback after `%s'." target)
         (when (ems-interactive-p ',target)
           ,@body))
       (advice-add
        ',target :after #',function '((name . emacsvox))))))

;;;  Advice navigation commands

(dolist
    (target
     '(bibtex-next-field
       bibtex-beginning-of-entry
       bibtex-end-of-entry))
  (eval
   `(emacsvox-bibtex--define-after-advice ,target
      (emacsvox-icon 'large-movement)
      (emacsvox-speak-line))))

(emacsvox-bibtex--define-after-advice bibtex-find-text
  (emacsvox-icon 'button)
  (emacsvox-speak-line))

;;;  Field and entry history

(defun emacsvox-bibtex--marked-text (text start end)
  "Keep deliberate speech marks when TEXT copies START through END.
BibTeX removes all properties.  Leave ordinary folds, buttons and
fontification to the document that receives the copy."
  (when (equal text (buffer-substring-no-properties start end))
    (let ((mask (emacsvox-aural-source-substring start end))
          (source (buffer-substring start end)))
      (when (or (text-property-not-all 0 (length mask)
                                       'emacsvox-aural--masked-password nil mask)
                (text-property-not-all 0 (length source) 'personality nil source))
        (with-temp-buffer
          (insert text)
          (emacsvox--restore-inserted-masks (point-min) mask)
          (emacsvox--restore-inserted-voices (point-min) (point-max) source)
          (setq text (buffer-string))))))
  text)

(defun emacsvox-bibtex--copy-field (original &rest args)
  "Use ORIGINAL's own field bounds, including on repeated field transfers."
  (let ((source (current-buffer))
        (get-name (symbol-function 'bibtex-name-in-field))
        (get-text (symbol-function 'bibtex-text-in-field-bounds)))
    (cl-letf (((symbol-function 'bibtex-name-in-field)
               (lambda (bounds &optional strip)
                 (let ((name (funcall get-name bounds strip)))
                   (if (or strip (not (eq source (current-buffer)))) name
                     (emacsvox-bibtex--marked-text
                      name (bibtex-start-of-name-in-field bounds)
                      (bibtex-end-of-name-in-field bounds))))))
              ((symbol-function 'bibtex-text-in-field-bounds)
               (lambda (bounds &optional expand)
                 (let ((text (funcall get-text bounds expand)))
                   (if (or expand (not (eq source (current-buffer)))) text
                     (emacsvox-bibtex--marked-text
                      text (bibtex-start-of-text-in-field bounds)
                      (bibtex-end-of-text-in-field bounds)))))))
      (apply original args))))

(advice-add 'bibtex-kill-field :around #'emacsvox-bibtex--copy-field)
(advice-add 'bibtex-pop :around #'emacsvox-bibtex--copy-field)

(defun emacsvox-bibtex--copy-entry (original &optional copy-only)
  "Keep speech marks in the entry ORIGINAL puts on the BibTeX ring."
  (let* ((ring bibtex-entry-kill-ring)
         ;; BibTeX pushes the entry before deleting it.  A copy leaves
         ;; the source in place, so we can check it after the command.
         (remember
          (lambda (start end)
            (when (and bibtex-entry-kill-ring (not (eq ring bibtex-entry-kill-ring))
                       (<= end (point-max)))
              (setcar bibtex-entry-kill-ring
                      (emacsvox-bibtex--marked-text
                       (car bibtex-entry-kill-ring) start end)))))
         (before-change-functions
          (if copy-only before-change-functions
            (cons remember before-change-functions))))
    (prog1 (funcall original copy-only)
      (when copy-only
        (save-excursion
          (save-match-data
            (let ((start (bibtex-beginning-of-entry)))
              (funcall remember start (+ start (length (car bibtex-entry-kill-ring)))))))))))

(advice-add 'bibtex-kill-entry :around #'emacsvox-bibtex--copy-entry)

(defun emacsvox-bibtex--summary-value (value start end)
  "Keep speech marks on the pieces of VALUE copied from START to END.
BibTeX can concatenate quoted strings, braced strings and constants.
Only supply properties if the result matches BibTeX's text."
  (let ((raw (emacsvox-bibtex--marked-text
              (buffer-substring-no-properties start end) start end)))
    (cond
     ((equal raw value) raw)
     ((not (object-intervals raw)) value)
     (t
      (save-excursion
        (save-match-data
          (goto-char start)
          (let (parts)
            (catch 'unmatched
              (while (< (point) end)
                (if-let* ((span (bibtex-parse-field-string)))
                    (progn
                      (push (substring raw (- (1+ (car span)) start)
                                       (- (1- (cdr span)) start))
                            parts)
                      (goto-char (cdr span)))
                  (unless (looking-at bibtex-field-const)
                    (throw 'unmatched value))
                  (let ((word (substring raw (- (point) start) (- (match-end 0) start))))
                    (goto-char (match-end 0))
                    (push (or (and bibtex-expand-strings
                                   (cdr (assoc-string word (bibtex-strings) t)))
                              word)
                          parts)))
                (re-search-forward "\\=[ \t\n]*#[ \t\n]*" end t))
              (let ((joined (apply #'concat (nreverse parts))))
                (if (equal joined value) joined value))))))))))

(defun emacsvox-bibtex--summary-around (original &rest args)
  "Retain speech marks through ORIGINAL's summary and address formatting."
  (let ((source (current-buffer))
        (read-text (symbol-function 'bibtex-text-in-field-bounds))
        (read-year (symbol-function 'bibtex-autokey-get-year))
        (read-field (symbol-function 'bibtex-autokey-get-field)))
    (cl-letf (((symbol-function 'bibtex-text-in-field-bounds)
               (lambda (bounds &optional expand)
                 (let ((text (funcall read-text bounds expand)))
                   (if (not (and expand (eq source (current-buffer)))) text
                     (emacsvox-bibtex--summary-value
                      text (bibtex-start-of-text-in-field bounds)
                      (bibtex-end-of-text-in-field bounds))))))
              ;; ISO date conversion builds a fresh number string.  Keep
              ;; the digits only when the date field contains that year.
              ((symbol-function 'bibtex-autokey-get-year)
               (lambda ()
                 (let (date)
                   (cl-letf (((symbol-function 'bibtex-autokey-get-field)
                              (lambda (&rest arguments)
                                (setq date (apply read-field arguments)))))
                     (let* ((year (funcall read-year))
                            (start (and date (string-search year date))))
                       (if start (substring date start (+ start (length year)))
                         year)))))))
      (apply original args))))

(advice-add 'bibtex-copy-summary-as-kill :around #'emacsvox-bibtex--summary-around)

;;;  Advice record editing commands

(emacsvox-bibtex--define-after-advice bibtex-remove-OPT-or-ALT
  (emacsvox-icon 'button)
  (emacsvox-speak-line))

(dolist (target '(bibtex-empty-field bibtex-kill-field))
  (eval
   `(emacsvox-bibtex--define-after-advice ,target
      (emacsvox-icon 'delete-object)
      (emacsvox-speak-line))))

(emacsvox-bibtex--define-after-advice bibtex-clean-entry
  (emacsvox-icon 'task-done)
  (message "Cleaned up entry"))

;;;  Advice record creation

(dolist
    (target
     '(bibtex-Unpublished
       bibtex-String
       bibtex-TechReport
       bibtex-Preamble
       bibtex-Proceedings
       bibtex-PhdThesis
       bibtex-Misc
       bibtex-MastersThesis
       bibtex-Manual
       bibtex-InProceedings
       bibtex-InCollection
       bibtex-InBook
       bibtex-Book
       bibtex-Article))
  (eval
   `(emacsvox-bibtex--define-after-advice ,target
      (emacsvox-icon 'open-object)
      (emacsvox-speak-line))))

(provide  'emacsvox-bibtex)

;;; emacsvox-bibtex.el ends here

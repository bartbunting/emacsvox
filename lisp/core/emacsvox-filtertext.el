;;; emacsvox-filtertext.el --- filter text  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman<tv.raman.tv@gmail.com>
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, Audio Desktop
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
;; It is often useful  to view the results of filtering
;; large amounts of text.;;; Typically you do this with
;; various combinations of grep and friends.
;; When doing so it requires explicit effort to not destroy
;; the original text being filtered.
;; This module provides a textfilter utility that:
;; A) Copies over the selected text to a special filtertext
;; buffer
;; B) Implements a filtertext mode for that buffer that
;; allows easy application of filters
;; C: Provides commands for reverting to the original
;; unfiltered text
;; D: Provides commands for saving results from
;; intermediate filters.
;;; Code:

;;; Dependencies and declarations:

(require 'emacsvox-preamble)

(declare-function emacsvox-advice-completion--typed-text "emacsvox-advice-completion")
(declare-function emacsvox--text-for-insertion "emacsvox-advice-editing")
(declare-function emacsvox-speak--present-physical-line "emacsvox-speak")

;;; Forward variable declarations:

(defvar case-fold-search)
(defvar emacsvox-filtertext-info)

;;;   structures 

(cl-defstruct (emacsvox-filtertext
               (:constructor
                emacsvox-filtertext-constructor))
  text                                  ;original text
  filters                               ;chain of filters applied 
  )

;;;  filtertext  mode 

(defvar emacsvox-filtertext-info  nil
  "Holds filtertext info structure.")
(make-variable-buffer-local 'emacsvox-filtertext-info)

(defvar-local emacsvox-filtertext--source nil
  "Buffer that supplied the original selection for this result.")

(defvar-local emacsvox-filtertext--original-tick nil
  "Character modification tick of the unfiltered result.")

(defun emacsvox-filtertext--result-buffer ()
  "Reuse only an untouched FilterText result for the current source."
  (let* ((source (current-buffer))
         (name (concat "filter-" (buffer-name)))
         (buffer (get-buffer name)))
    (if (and buffer
             (with-current-buffer buffer
               (and (eq major-mode 'emacsvox-filtertext-mode)
                    (eq emacsvox-filtertext--source source)
                    (not buffer-file-name)
                    (not (buffer-modified-p))
                    (not (buffer-narrowed-p))
                    (equal emacsvox-filtertext--original-tick
                           (buffer-chars-modified-tick)))))
        buffer
      (generate-new-buffer name))))

(define-derived-mode emacsvox-filtertext-mode text-mode 
  "FilterText mode"
  "Major mode for FilterText interaction. \n\n
\\{emacsvox-filtertext-mode-map}")

(define-key emacsvox-filtertext-mode-map "=" 'keep-lines)
(define-key emacsvox-filtertext-mode-map "^" 'flush-lines)
(define-key emacsvox-filtertext-mode-map "r"
            'emacsvox-filtertext-revert)

;;;  Interactive commands 
;;;###autoload
(defun emacsvox-filtertext(start end)
  "Copy over text in region to special filtertext buffer to  filter text. "
  (interactive "r")
  ;; The result is plain text with its own visibility.  Keep only the
  ;; explicit speech marks that belong to the selected words.
  (let ((this (emacsvox--text-for-insertion
               (emacsvox-advice-completion--typed-text
                (buffer-substring-no-properties start end)
                (min start end) (max start end))))
        (source (current-buffer))
        (buffer (emacsvox-filtertext--result-buffer)))
    (save-current-buffer
      (set-buffer buffer)
      (setq case-fold-search t)
      (erase-buffer)
      (make-local-variable 'emacsvox-filtertext-info)
      (insert this)
      (set-buffer-modified-p nil)
      (emacsvox-filtertext-mode)
      (setq emacsvox-filtertext--source source
            emacsvox-filtertext--original-tick (buffer-chars-modified-tick)
            emacsvox-filtertext-info
            (emacsvox-filtertext-constructor :text this))
      (goto-char (point-min)))
    (switch-to-buffer buffer)
    (emacsvox-speak-mode-line)))

(defun emacsvox-filtertext-revert ()
  "Revert to original text."
  (interactive)
  
  (unless (eq  major-mode 'emacsvox-filtertext-mode)
    (error "Not in filter text mode."))
  (when emacsvox-filtertext-info
    (erase-buffer)
    (insert (emacsvox-filtertext-text emacsvox-filtertext-info))
    (goto-char (point-min))
    (unless buffer-file-name
      (set-buffer-modified-p nil)
      (setq emacsvox-filtertext--original-tick (buffer-chars-modified-tick)))
    (let ((emacsvox-speak-messages nil))
      (message "Reverted filtered text."))
    (emacsvox-speak--present-physical-line
     nil (list (emacsvox-aural-compatibility-icon 'unmodified-object)))))

(provide 'emacsvox-filtertext)

;;; emacsvox-filtertext.el ends here

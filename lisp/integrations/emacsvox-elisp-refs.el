;;; emacsvox-elisp-refs.el --- ELISP-REFS  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2007, 2011, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop elisp-refs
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
;; Speech-enable package elisp-refs.
;; ELISP-REFS == 

;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-input-protection)

;;;  Advice interactive commands:

(defconst emacsvox-elisp-refs--advice-targets
  '(elisp-refs-prev-match elisp-refs-next-match
    elisp-refs-visit-match elisp-refs-visit-match-other-window)
  "Current Elisp Refs commands that receive speech feedback.")

(declare-function emacsvox-speak--present-physical-line "emacsvox-speak")

(defun emacsvox-elisp-refs--at-source-p (start offset)
  "Check for a visit OFFSET lines from the original line at START."
  (let ((pos (point)))
    (and (<= (point-min) start (point-max))
         (save-excursion
           (save-restriction
             (widen)
             (goto-char start)
             (and (bolp) (zerop (forward-line offset))
                  (<= (point) pos (pos-eol))))))))

(defun emacsvox-elisp-refs--navigate (command original &rest arguments)
  "Read the row or source line selected by COMMAND using ORIGINAL and ARGUMENTS."
  (if (not (ems-interactive-p command))
      (apply original arguments)
    (let* ((start (and (memq command '(elisp-refs-visit-match elisp-refs-visit-match-other-window))
                       (get-text-property (point) 'elisp-refs-start-pos)))
           ;; One result can span several lines, with the same source
           ;; position on each.  Indentation can differ in the source.
           (offset (when start
                     (count-lines (previous-single-property-change
                                   (1+ (point)) 'elisp-refs-start-pos nil (point-min))
                                  (pos-bol)))))
      (prog1 (apply original arguments)
        (when (or (null start) (emacsvox-elisp-refs--at-source-p start offset))
          (emacsvox-aural-call-with-submission
           #'emacsvox-speak--present-physical-line
           :arguments (list nil (list (emacsvox-aural-compatibility-icon 'select-object)))
           :module 'elisp-refs :occasion 'navigation :facts '(:events (focus-entered))))))))

(defvar elisp-refs--path)
(declare-function emacsvox-aural-source-substring "emacsvox-aural-source")
(declare-function emacsvox-aural--mask-passwords "emacsvox-aural-source")

(defun emacsvox-elisp-refs--source-passage (source from to)
  "Return SOURCE's marked text if FROM to TO matches the current buffer."
  (let ((copy (current-buffer)))
    (with-current-buffer source
      (save-excursion
        (save-restriction
          (widen)
          (let ((case-fold-search nil))
            (when (and (<= to (point-max))
                       (zerop (compare-buffer-substrings copy from to nil from to)))
              (emacsvox-aural-source-substring from to))))))))

(defun emacsvox-elisp-refs--mark-result (buffer start end)
  "Keep speech marks on the lines containing START to END in BUFFER.
Elisp Refs reads files into disposable buffers.  Match the passage
to an open source before the package expands tabs and unindents it."
  (with-current-buffer buffer
    (when-let* ((path (and (featurep 'emacsvox-advice-editing)
                           (not buffer-file-name)
                           (bound-and-true-p elisp-refs--path)))
                (source (get-file-buffer path))
                (from (save-excursion (goto-char start) (pos-bol)))
                (to (save-excursion (goto-char end) (pos-eol)))
                (text (emacsvox-elisp-refs--source-passage source from to)))
      (emacsvox--restore-inserted-masks from (emacsvox-aural--mask-passwords text))
      (emacsvox--restore-inserted-voices from to text))))

(defun emacsvox-elisp-refs--install-advice ()
  "Install native advice after the optional Elisp Refs package loads."
  (dolist (target emacsvox-elisp-refs--advice-targets)
    (when (and (fboundp target) (not (advice-member-p 'emacsvox target)))
      (advice-add target :around (apply-partially #'emacsvox-elisp-refs--navigate target)
                  '((name . emacsvox))))))

(with-eval-after-load 'elisp-refs
  (emacsvox-elisp-refs--install-advice)
  (when (and (fboundp 'elisp-refs--containing-lines)
             (not (advice-member-p #'emacsvox-elisp-refs--mark-result
                                   'elisp-refs--containing-lines)))
    (advice-add 'elisp-refs--containing-lines :before
                #'emacsvox-elisp-refs--mark-result '((name . emacsvox)))))

(provide 'emacsvox-elisp-refs)

;;; emacsvox-elisp-refs.el ends here

;;; emacsvox-orgalist.el --- Speech-enable ORGALIST -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2007, 2019, T. V. Raman
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop orgalist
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
;; Speech-enable orgalist --- create org-like lists everywhere.

;;; Code:

;;   Required modules:

(require 'cl-lib)
(require 'subr-x)
(require 'emacsvox-preamble)

;;;  Interactive Commands:

(defvar orgalist--item-re)
(defvar org-list-full-item-re)
(declare-function emacsvox-org--checkbox-state "emacsvox-org-checkboxes")
(declare-function emacsvox-org--present-checkbox "emacsvox-org-checkboxes")
(declare-function emacsvox-org--feedback-facts "emacsvox-org-presentation")

(defconst emacsvox-orgalist--advice-targets
  '(orgalist-cycle-bullet orgalist-insert-item orgalist-insert-radio-list
    orgalist-move-item-down orgalist-move-item-up orgalist-next-item
    orgalist-previous-item)
  "Orgalist commands that read the resulting line.")

(defconst emacsvox-orgalist--indent-commands
  '(orgalist--cycle-indentation orgalist-indent-item orgalist-indent-item-tree
    orgalist-outdent-item orgalist-outdent-item-tree)
  "Commands that change the indentation of an Orgalist item.")

(defun emacsvox--advice-orgalist-check-item-around (original &rest args)
  "Report the actual checkbox change made by ORIGINAL with ARGS."
  (if (not (ems-interactive-p 'orgalist-check-item))
      (apply original args)
    ;; Both item expressions put the box and description in groups 3 and 4.
    ;; Use Orgalist's syntax only while reading, leaving its edit alone.
    (let ((before (let ((org-list-full-item-re orgalist--item-re))
                    (emacsvox-org--checkbox-state))))
      (prog1 (apply original args)
        (let ((org-list-full-item-re orgalist--item-re))
          (emacsvox-org--present-checkbox
           before (emacsvox-org--checkbox-state) nil 'orgalist))))))

(defun emacsvox-orgalist--indentation-text ()
  "Read the new column and the item body, omitting the bullet."
  (save-excursion
    (save-match-data
      (beginning-of-line)
      (let ((body (if (looking-at orgalist--item-re)
                      (or (match-beginning 4) (match-end 0))
                    (point))))
        (string-trim-right
         (concat (format "Indent %d " (current-indentation))
                 (emacsvox-aural-source-substring body (line-end-position))
                 (ems--display-props-get)))))))

(defun emacsvox--advice-orgalist-indent-around (original &rest args)
  "Give the changed indentation and item text after ORIGINAL with ARGS."
  (if (not (cl-some #'ems-interactive-p emacsvox-orgalist--indent-commands))
      (apply original args)
    (let ((before (current-indentation)))
      (prog1 (apply original args)
        (unless (= before (current-indentation))
          (emacsvox-aural-submit
           (emacsvox-orgalist--indentation-text)
           :module 'orgalist :occasion 'state-change
           :facts (emacsvox-org--feedback-facts
                   'org-item 'state-changed 'list-style-changed)
           :compatibility-actions
           (list (emacsvox-aural-compatibility-icon 'select-object))))))))

(dolist (target emacsvox-orgalist--advice-targets)
  (let ((advice-function
         (intern (format "emacsvox--advice-%s-after" target))))
    (eval
     `(defun ,advice-function (&rest _)
        ,(format "Provide speech feedback after `%s'." target)
        (when (ems-interactive-p ',target)
          (emacsvox-speak-line)
          (emacsvox-icon 'select-object))))))

(defun emacsvox-orgalist--install-advice ()
  "Install native advice after Orgalist loads."
  (require 'emacsvox-org-presentation)
  (require 'emacsvox-org-checkboxes)
  (advice-add 'orgalist-check-item :around #'emacsvox--advice-orgalist-check-item-around
              '((name . emacsvox)))
  (dolist (target emacsvox-orgalist--indent-commands)
    (when (fboundp target)
      (advice-add target :around #'emacsvox--advice-orgalist-indent-around
                  '((name . emacsvox)))))
  (dolist (target emacsvox-orgalist--advice-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target :after function '((name . emacsvox)))))))

(with-eval-after-load 'orgalist
  (emacsvox-orgalist--install-advice))

(provide 'emacsvox-orgalist)

;;; emacsvox-orgalist.el ends here

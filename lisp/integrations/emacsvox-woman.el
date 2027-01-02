;;; emacsvox-woman.el --- Speech-enable WOMAN  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop woman, Man Pages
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
;; WOMAN ==  Man pages implemented in Emacs Lisp

;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'dired)
(require 'woman nil 'no-error)

;;;  Map faces to voices

(voice-setup-add-map
 '((woman-unknown voice-monotone-extra)
   (woman-addition voice-bolden-medium)
   (woman-bold voice-bolden)
   (woman-italic voice-animate)))

;;;  Advice interactive functions

(defvar emacsvox-man--opening)
(declare-function emacsvox-speak--destination "emacsvox-speak-status")

(defun emacsvox-woman--select (original &rest args)
  "Read the WoMan buffer selected by ORIGINAL with ARGS.
Several entries in the history may no longer exist."
  (if (not (seq-some #'ems-interactive-p '(WoMan-next-manpage WoMan-previous-manpage)))
      (apply original args)
    (let ((before (window-buffer)))
      (prog1 (apply original args)
        (unless (eq before (window-buffer))
          (emacsvox-speak--destination 'select-object))))))

(dolist (target '(WoMan-next-manpage WoMan-previous-manpage))
  (advice-add target :around #'emacsvox-woman--select '((name . emacsvox))))

(defun emacsvox-woman--visit (original &rest args)
  "Read an opened manual after ORIGINAL formats the file in ARGS."
  (if (not (seq-some #'ems-interactive-p
                     '(woman woman-find-file woman-dired-find-file woman-follow
                       woman-follow-word woman-reformat-last-file)))
      (apply original args)
    (let ((emacsvox-man--opening t) (before (window-buffer)) (start (window-point)))
      (prog1 (apply original args)
        (when (and (derived-mode-p 'woman-mode)
                   (or (not (eq before (window-buffer))) (/= start (window-point))))
          (emacsvox-speak--destination 'help))))))

(advice-add 'woman-find-file :around #'emacsvox-woman--visit '((name . emacsvox)))

(provide 'emacsvox-woman)

;;; emacsvox-woman.el ends here

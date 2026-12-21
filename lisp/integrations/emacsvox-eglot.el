;;; emacsvox-eglot.el --- Speech-enable EGLOT  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2007, 2019, T. V. Raman
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop eglot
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
;; EGLOT ==  LSP Support for emacs

;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'eglot)
(require 'eldoc)
(require 'emacsvox-xref)
(defvar eldoc--doc-buffer)
(defvar eglot--managed-mode)

;;;  Map Faces:

(voice-setup-add-map 
 '((eglot-mode-line voice-lighten)))

;;;  Interactive Commands:

(defun emacsvox-eglot--documentation (result)
  "Read the documentation displayed in RESULT and return it unchanged."
  (when (and (ems-interactive-p 'eldoc-doc-buffer)
             (bound-and-true-p eglot--managed-mode)
             (window-live-p result)
             (eq (window-buffer result) eldoc--doc-buffer))
    (emacsvox-icon 'help)
    (with-current-buffer eldoc--doc-buffer
      (emacsvox-speak-buffer)))
  result)

(advice-add 'eldoc-doc-buffer :filter-return #'emacsvox-eglot--documentation)

(defun emacsvox-eglot--references (original &rest arguments)
  "Follow the result when an Eglot command calls ORIGINAL with ARGUMENTS.
Eglot calls Xref only when it found references.  Leave an empty
response to Eglot's own explanation."
  (if (memq ems--interactive-fn-name
            '(eglot-find-declaration eglot-find-implementation eglot-find-typeDefinition))
      (apply #'emacsvox-xref--visit ems--interactive-fn-name original arguments)
    (apply original arguments)))

(advice-add 'xref-find-references :around #'emacsvox-eglot--references)

(provide 'emacsvox-eglot)

;;; emacsvox-eglot.el ends here

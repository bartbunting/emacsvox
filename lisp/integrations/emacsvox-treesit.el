;;; emacsvox-treesit.el --- Speech-enable TREESIT  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop treesit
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
;;; TREESIT ==  Syntax Trees
;; Speech-enable treesit navigation commands.
;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'treesit "treesit" 'no-error)

;;;  Map Faces:

(voice-setup-add-map 
 '(
   (treesit-explorer-anonymous-node voice-smoothen)
   (treesit-explorer-field-name voice-brighten)))

;;;  Advice Interactive Commands:

(declare-function emacsvox-speak--present-physical-line "emacsvox-speak")

(defun emacsvox-treesit--navigate (command original &rest arguments)
  "Read the destination if COMMAND moves point in ORIGINAL with ARGUMENTS."
  (let ((start (and (ems-interactive-p command) (point))))
    (prog1 (apply original arguments)
      (when (and start (/= start (point)))
        (let ((emacsvox-aural-submission-module 'treesit)
              (emacsvox-aural-submission-occasion 'navigation))
          (emacsvox-speak--present-physical-line
           nil (list (emacsvox-aural-compatibility-icon 'large-movement))))))))

(dolist (command '(treesit-end-of-defun treesit-beginning-of-defun treesit-forward-sexp))
  (advice-add command :around (apply-partially #'emacsvox-treesit--navigate command)
              '((name . emacsvox))))

;;; Interactive Helpers:

(defun emacsvox-treesit-inspect ()
  "If inspect-mode is on, speak current node."
  (interactive)
  (when (or treesit-inspect-mode (y-or-n-p "Turn on treesitter inspector?"))
    (unless treesit-inspect-mode (treesit-inspect-mode 1))
    ;; The normal post-command update has not run yet.
    (treesit-inspect-node-at-point)
    (message "%s" (format-mode-line treesit--inspect-name))))

(provide 'emacsvox-treesit)
;;;  end of file

                                        ; 
                                        ; 
                                        ;

;;; emacsvox-treesit.el ends here

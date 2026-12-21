;;; emacsvox-flymake.el --- Speech-enable FLYMAKE  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2007, 2019, T. V. Raman
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop flymake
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
;; Speech-enable flymake

;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-advice-messages)
(require 'flymake)

;;;  Map Faces:

(voice-setup-add-map 
 '(
   (flymake-error voice-monotone)
   (flymake-note voice-smoothen)
   (flymake-warning voice-animate)))

;;;  Interactive Commands:

(defun emacsvox-flymake--navigate (command original &rest arguments)
  "Read the diagnostic displayed by COMMAND running ORIGINAL with ARGUMENTS."
  (if (ems-interactive-p command)
      (emacsvox--navigate-diagnostic
       'flymake original arguments
       (unless (eq command 'flymake-goto-diagnostic) 'flymake-diagnostic))
    (apply original arguments)))

(dolist (command '(flymake-goto-diagnostic flymake-goto-next-error flymake-goto-prev-error))
  (advice-add command :around (apply-partially #'emacsvox-flymake--navigate command)
              '((name . emacsvox))))

;; `flymake-proc-compile' calls `compile' interactively.  Its return
;; only means that compilation started.  The compilation hooks report
;; the launch and the eventual outcome.

(provide 'emacsvox-flymake)

;;; emacsvox-flymake.el ends here

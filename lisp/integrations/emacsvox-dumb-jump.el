;;; emacsvox-dumb-jump.el --- DUMB-JUMP  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2007, 2011, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop dumb-jump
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
;; DUMB-JUMP ==  Jump to imputed cross-references  in source code.
;; This module speech-enables dumb-jump

;;; Code:

;;   Required modules:

(require 'emacsvox-preamble)

;;;  Interactive Commands:

(defconst emacsvox-dumb-jump--commands
  '(dumb-jump-back
    dumb-jump-go
    dumb-jump-go-current-window
    dumb-jump-go-other-window
    dumb-jump-go-prefer-external
    dumb-jump-go-prefer-external-other-window
    dumb-jump-go-prompt)
  "Current Dumb Jump commands that receive speech feedback.")

(defun emacsvox-dumb-jump--destination ()
  "Read the destination of an interactive jump or return."
  (let ((command ems--interactive-fn-name))
    (when (and (memq command emacsvox-dumb-jump--commands)
               (ems-interactive-p command))
      (let ((emacsvox-show-point t))
        (emacsvox-speak-line))
      (emacsvox-icon 'large-movement))))

;; The same commands can also preview a result or refuse a visit.
(with-eval-after-load 'dumb-jump
  (add-hook 'dumb-jump-after-jump-hook #'emacsvox-dumb-jump--destination))

(provide 'emacsvox-dumb-jump)

;;; emacsvox-dumb-jump.el ends here

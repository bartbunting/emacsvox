;;; emacsvox-project.el --- Speech-enable PROJECT  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2007, 2019, T. V. Raman
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop project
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
;; Speech-enable project.el 

;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)

(declare-function emacsvox-speak--destination "emacsvox-speak-status")
(declare-function emacsvox--present-displayed-window "emacsvox-advice-windows")
(declare-function emacsvox-buff-menu--open "emacsvox-buff-menu")
(declare-function emacsvox-ibuffer--present-row "emacsvox-ibuffer")
(defvar emacsvox-aural-submission-module)
(defvar project-buffers-viewer)

;;;  Interactive Commands:

(cl-loop
 for target in
 '(project-vc-dir project-switch-to-buffer project-find-file project-dired)
 for function = (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(progn
     (defun ,function (&rest _)
       "Cue and speak after an interactive Project command."
       (when (ems-interactive-p ',target)
         (let ((emacsvox-aural-submission-module 'project))
           (emacsvox-speak--destination 'open-object 'all))))
     (advice-add
      ',target :after #',function '((name . emacsvox))))))

(defun emacsvox-project--list-buffers (result)
  "Read the project list using the viewer's RESULT and preserve focus."
  (when (ems-interactive-p 'project-list-buffers)
    (pcase project-buffers-viewer
      ('project-list-buffers-buffer-menu
       ;; Buffer Menu displays a window without selecting it.
       (if (and (window-live-p result) (fboundp 'emacsvox-buff-menu--open))
           (with-selected-window result (emacsvox-buff-menu--open))
         (emacsvox--present-displayed-window result 'project)))
      ('project-list-buffers-ibuffer
       (with-current-buffer (window-buffer)
         (when (and (derived-mode-p 'ibuffer-mode) (fboundp 'emacsvox-ibuffer--present-row))
           (emacsvox-ibuffer--present-row 'open-object))))))
  result)

(advice-add 'project-list-buffers :filter-return #'emacsvox-project--list-buffers
            '((name . emacsvox)))

(provide 'emacsvox-project)

;;; emacsvox-project.el ends here

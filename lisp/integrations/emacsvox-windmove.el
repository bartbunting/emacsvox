;;; emacsvox-windmove.el --- windmove  -*- lexical-binding: t; -*- 

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, windmove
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

;; Package  windmove (bundled with Emacs 21)
;; provides commands for navigating to windows based on
;; relative position.
;; 

;;  required modules

;;; Code:
(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)

;;;  advice window navigation

(defconst emacsvox-windmove--directions
  '(windmove-left windmove-right windmove-up windmove-down))

(defconst emacsvox-windmove--deletions
  '(windmove-delete-left windmove-delete-right windmove-delete-up windmove-delete-down))

(defconst emacsvox-windmove--swaps
  '(windmove-swap-states-left windmove-swap-states-right
    windmove-swap-states-up windmove-swap-states-down))

(defun emacsvox-windmove--around (target original &rest args)
  "Read the actual destination of TARGET after calling ORIGINAL with ARGS."
  (if (not (ems-interactive-p target)) (apply original args)
    (let ((origin (selected-window)) (buffer (window-buffer))
          (before (when (memq target emacsvox-windmove--deletions)
                    (window-list nil 'nomini))))
      (prog1 (apply original args)
        (cond
         ((cl-some (lambda (window) (not (window-live-p window))) before)
          (emacsvox-speak--window-destination 'close-object))
         ((or (not (eq origin (selected-window))) (not (eq buffer (window-buffer))))
          (if (memq target emacsvox-windmove--swaps)
              (emacsvox-speak--window-destination 'task-done nil "Swapped windows")
            (emacsvox-speak--window-destination 'select-object))))))))

(dolist (target (append emacsvox-windmove--directions emacsvox-windmove--deletions
                        emacsvox-windmove--swaps))
  (advice-add target :around (apply-partially #'emacsvox-windmove--around target)
              '((name . emacsvox))))

(provide 'emacsvox-windmove)

;;; emacsvox-windmove.el ends here

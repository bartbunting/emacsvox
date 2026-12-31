;;; emacsvox-ace-window.el --- Speech-enable ACE-WINDOW  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop ace-window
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
;; ACE-WINDOW == ace-window
;; Speech-enable ace-window for fast window switching.
;; Provides auditory feedback when selecting, swapping, deleting,
;; and maximizing windows.

;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'ace-window nil 'noerror)

;;;  Map Faces:

(voice-setup-add-map
 '(
   (aw-leading-char-face voice-animate)
   (aw-background-face voice-monotone-extra)
   (aw-mode-line-face voice-bolden)))

;;;  Advice Interactive Commands:

(defconst emacsvox-ace-window--advice-targets
  '(ace-window ace-select-window aw-flip-window ace-swap-window
    ace-delete-window ace-delete-other-windows)
  "Ace Window commands whose destination or result needs feedback.")

(defvar aw-action)
(defvar emacsvox-ace-window--acting nil
  "Non-nil while Ace Window can dispatch another interactive command.")

(defun emacsvox-ace-window--around (target original &rest args)
  "Read the actual result of TARGET after calling ORIGINAL with ARGS.
A prefix or dispatch key can change the action, and a window can
refuse deletion.  A selection can also cross frames."
  (if (or emacsvox-ace-window--acting (not (ems-interactive-p target)))
      (apply original args)
    (let ((emacsvox-ace-window--acting t)
          (before (window-list-1 nil 'nomini t))
          (origin (selected-window)) (buffer (window-buffer)))
      (prog1 (apply original args)
        (let ((removed (cl-count-if-not #'window-live-p before)))
          (cond
           ((> removed 0)
            (emacsvox-speak--window-destination
             'close-object nil
             (cond ((and (eq aw-action 'delete-other-windows) (one-window-p 'nomini))
                    "One window")
                   ((= removed 1) "Deleted window")
                   (t (format "Deleted %d windows" removed)))))
           ((and (eq aw-action 'aw-swap-window)
                 (not (eq buffer (window-buffer origin))))
            (emacsvox-speak--window-destination 'task-done nil "Swapped windows"))
           ((or (not (eq origin (selected-window))) (not (eq buffer (window-buffer))))
            (emacsvox-speak--window-destination 'select-object))))))))

(defun emacsvox-ace-window--install-advice ()
  "Install advice after the optional Ace Window package loads."
  (dolist (target emacsvox-ace-window--advice-targets)
    (when (fboundp target)
      (advice-add target :around (apply-partially #'emacsvox-ace-window--around target)
                  '((name . emacsvox))))))

(with-eval-after-load 'ace-window
  (emacsvox-ace-window--install-advice))

(provide 'emacsvox-ace-window)

;;; emacsvox-ace-window.el ends here

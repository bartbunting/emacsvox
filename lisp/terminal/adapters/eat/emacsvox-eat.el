;;; emacsvox-eat.el --- Speech-enable EAT  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, Audio Desktop, eat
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

;; Load this adapter to attach Emacsvox to Eat and its Eshell sessions.
;; Display, render and input translate package state and commands into
;; the shared terminal interface.  Installation checks the local patch
;; record once when Eat loads.  See `emacsvox-terminal' for the common
;; coordinator and review commands.

;;; Code:

(require 'emacsvox-eat-hooks)
(require 'emacsvox-eat-display)
(require 'emacsvox-eat-input)
(require 'emacsvox-eat-installation)

(defun emacsvox-eat--attach-existing ()
  "Attach quietly to a buffer that was already open when speech loaded."
  (when (and (not (emacsvox-terminal--attached-p))
             (emacsvox-eat--owns-buffer-p))
    (if (derived-mode-p 'eshell-mode)
        (emacsvox-eat--eshell-process-started)
      (emacsvox-eat-mode-setup)
      (when (emacsvox-eat--live-p)
        (emacsvox-eat--process-started (get-buffer-process (current-buffer)) 'quiet)))))

(with-eval-after-load 'eat
  (emacsvox-eat--install-advice)
  (emacsvox-eat--check-installation)
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer (emacsvox-eat--attach-existing))))

(add-hook 'eat-mode-hook #'emacsvox-eat-mode-setup)
(add-hook 'eat-update-hook #'emacsvox-eat-update-hook)
(add-hook 'eat-exec-hook #'emacsvox-eat--process-started)
(add-hook 'eat-exit-hook #'emacsvox-eat--process-exited)
(add-hook 'eat-eshell-update-hook #'emacsvox-eat-update-hook)
(add-hook 'eat-eshell-exec-hook #'emacsvox-eat--eshell-process-started)
(add-hook 'eat-eshell-exit-hook #'emacsvox-eat--eshell-process-exited)
(add-hook 'eshell-after-prompt-hook #'emacsvox-eat--eshell-prompt-ready)

(provide 'emacsvox-eat)

;;; emacsvox-eat.el ends here

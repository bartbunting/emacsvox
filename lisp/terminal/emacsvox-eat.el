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
;; Public entry point for Emacsvox speech access to EAT terminals.
;;
;; Require `emacsvox-eat' for the adapter and its hooks.  The private
;; libraries share the emacsvox-eat- prefix.  Installation checks a
;; local patch record once when EAT loads.
;;
;; Core coordinates observation and process changes.  Session identifies
;; the adapter, process, frame and speech endpoint.  Display reads EAT.
;; Capture redacts the grid.  Screen, layout and focus compare views.  Mux asks
;; the tmux and GNU Screen readers which control owns the active area.
;;
;; Input delivers keys, including physical Escape.  Editing, completion
;; and deletion verify their effects.  Interaction tracks multiplexer
;; input and profile changes.  Action owns the pending operation.
;; Activity dispatches the readers in `emacsvox-eat--readers'.
;; Lifecycle checks selection changes, resizes and returns to a caller.
;;
;; Render collects marked prompts and ordinary output.  Shell compares
;; visible replies.  Both use the prompt, question and output helpers.
;; Repl identifies interactive Python and psql fields from visible input.
;; The pager, finder, mixer, process, Midnight Commander, dialogue and patch
;; readers supply results and review content.  Vim and Nano each load
;; their display detector before the command interpreter.  They share
;; text comparisons, input deadlines and editor feedback.
;;
;; Clock owns the timers.  Scheduler collects redraws.  Decision selects
;; a response and presentation applies speech preferences.  Feedback
;; retains the result for live and frozen review.

;;; Code:

(require 'emacsvox-eat-core)
(require 'emacsvox-eat-display)
(require 'emacsvox-eat-input)
(require 'emacsvox-eat-review)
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

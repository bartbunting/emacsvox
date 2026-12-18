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
;; The implementation is split by responsibility:
;; - `emacsvox-eat-screen' owns screen snapshots and differences.
;; - `emacsvox-eat-layout' identifies active terminal regions and nested displays.
;; - `emacsvox-eat-tmux' follows tmux controls above the active pane.
;; - `emacsvox-eat-gnu-screen' follows GNU Screen controls in the active region.
;; - `emacsvox-eat-focus' owns focus inference and navigation feedback.
;; - `emacsvox-eat-render' collects EAT output and marked prompts.
;; - `emacsvox-eat-prompt' identifies visible prompts and returning callers.
;; - `emacsvox-eat-shell' follows visible shell replies within an active view.
;; - `emacsvox-eat-question' identifies answer fields and their explanations.
;; - `emacsvox-eat-output' applies shared speech limits and progress filtering.
;; - `emacsvox-eat-action' associates delivered input with one deadline.
;; - `emacsvox-eat-activity' coordinates actions across application redraws.
;; - `emacsvox-eat-pager' identifies documents, prompts and page changes.
;; - `emacsvox-eat-finder' identifies the query and current fzf choice.
;; - `emacsvox-eat-mixer' reads visible alsamixer controls.
;; - `emacsvox-eat-dialogue' reads focused whiptail and dialog controls.
;; - `emacsvox-eat-patch' links Git staging questions to changed lines.
;; - `emacsvox-eat-presentation' owns status, metadata, bells, and output cues.
;; - `emacsvox-eat-core' owns observation, lifecycle, and presentation timing.
;; - `emacsvox-eat-input' owns input, deletion, navigation, and completion.
;; - `emacsvox-eat-review' owns frozen screen review and inspection.
;;
;; Keep requiring `emacsvox-eat'; the internal features are load-order details.

;;; Code:

(require 'emacsvox-eat-core)
(require 'emacsvox-eat-input)
(require 'emacsvox-eat-review)

(advice-add 'emacsvox-speak--line-condition :around #'emacsvox-eat--line-condition)
(advice-add 'emacsvox-aural--password-at-p :after-until #'emacsvox-eat--concealed-character-p)
(advice-add 'emacsvox-aural-source-substring :around #'emacsvox-eat--protect-source)

(with-eval-after-load 'eat
  (emacsvox-eat--install-advice))

(add-hook 'eat-update-hook #'emacsvox-eat-update-hook)
(add-hook 'eat-exec-hook #'emacsvox-eat--process-started)
(add-hook 'eat-exit-hook #'emacsvox-eat--process-exited)
(add-hook 'eat-eshell-update-hook #'emacsvox-eat-update-hook)
(add-hook 'eat-eshell-exec-hook #'emacsvox-eat--eshell-process-started)
(add-hook 'eat-eshell-exit-hook #'emacsvox-eat--eshell-process-exited)
(add-hook 'eshell-after-prompt-hook #'emacsvox-eat--eshell-prompt-ready)

(provide 'emacsvox-eat)

;;; emacsvox-eat.el ends here

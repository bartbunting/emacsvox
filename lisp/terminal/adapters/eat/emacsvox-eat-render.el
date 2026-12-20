;;; emacsvox-eat-render.el --- Observe EAT writes before redisplay  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop eat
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

;; Keep EAT markers live across a write.  Report the old and new bounds
;; to the terminal collector and preserve EAT's own parsed prompt handler.

;;; Code:

(require 'emacsvox-terminal-render)

(defvar eat-terminal)

(declare-function eat-term-beginning "eat" (terminal))
(declare-function eat-term-display-beginning "eat" (terminal))
(declare-function eat-term-end "eat" (terminal))
(declare-function eat-term-display-cursor "eat" (terminal))
(declare-function eat-term-in-alternative-display-p "eat" (terminal))
(declare-function eat-term-size "eat" (terminal))
(declare-function eat-term-parameter "eat" (terminal parameter))

(defun emacsvox-eat--remember-menu-submit ()
  "Record a possible question at EAT's current display origin."
  (emacsvox-terminal--remember-menu (lambda () (eat-term-display-beginning eat-terminal))))

(defun emacsvox-eat--prompt-ui-command (terminal command)
  "Preserve TERMINAL's UI callback and observe its parsed prompt COMMAND."
  (let ((original (eat-term-parameter terminal 'emacsvox-eat-original-ui-command)))
    (prog1 (funcall original terminal command)
      (when (and (eq terminal eat-terminal)
                 (local-variable-p 'emacsvox-terminal--generation))
        (condition-case nil
            (unless (or emacsvox-terminal--secure-input-active-p
                        (eat-term-in-alternative-display-p terminal))
              (emacsvox-terminal--observe-shell-mark command))
          (error
           (emacsvox-terminal--clear-prompt-state)
           (emacsvox-aural-diagnostic-log-event
            'eat-prompt-observation :decision 'discarded :reason 'observation-error
            :generation emacsvox-terminal--generation)))))))

(defun emacsvox-eat--process-rendered-output (original terminal output)
  "Call ORIGINAL on TERMINAL and OUTPUT, collecting before redisplay trims.
Use only rendered text and fresh public terminal bounds.  A copied tail
marker must survive unchanged except for verified paste padding.
Screen replacements cannot establish a new output boundary."
  (if (or (not (eq terminal eat-terminal))
          (not (local-variable-p 'emacsvox-terminal--generation))
          emacsvox-terminal--secure-input-active-p)
      (funcall original terminal output)
    (save-restriction
      (widen)
      (when (derived-mode-p 'eat-mode)
        (emacsvox-terminal--remember-exit-position))
      (let ((generation emacsvox-terminal--generation)
            (before (emacsvox-terminal--begin-append
                     (eat-term-display-beginning terminal)
                     (eat-term-display-cursor terminal) (+ 0 (eat-term-end terminal))
                     (eat-term-size terminal) (eat-term-in-alternative-display-p terminal))))
        (unwind-protect
            (prog1 (funcall original terminal output)
              (condition-case nil
                  (when (= generation emacsvox-terminal--generation)
                    (emacsvox-terminal--observe-append
                     before (eat-term-beginning terminal) (eat-term-display-beginning terminal)
                     (eat-term-display-cursor terminal) (eat-term-end terminal)
                     (eat-term-size terminal) (eat-term-in-alternative-display-p terminal)))
                (error
                 (emacsvox-terminal--append-failed)
                 (emacsvox-aural-diagnostic-log-event
                  'eat-output-observation :decision 'discarded
                  :reason 'observation-error :generation generation
                  :terminal-id emacsvox-terminal--id))))
          (set-marker (plist-get before :anchor) nil)
          (emacsvox-terminal--finish-prompt-chunk emacsvox-terminal--output-frontier))))))

(provide 'emacsvox-eat-render)
;;; emacsvox-eat-render.el ends here

;;; emacsvox-eterm-feedback.el --- Term command feedback  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, Eterm, Terminal emulation, Spoken Output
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

;; Term also runs its interactive commands internally.  Match the command
;; that started a history or prompt movement so the result speaks once.
;; The entry point installs these functions alongside the process hooks.

;;; Code:

(require 'emacsvox-preamble)
(require 'emacsvox-terminal-line-feedback)

(defun emacsvox-eterm--history-messages (original &rest arguments)
  "Filter the counter from ORIGINAL only when the command reads the result.
Term routes both directions and regular expression searches through
the same function.  Leave other callers' messages alone."
  (if (memq ems--interactive-fn-name
            '(term-previous-input term-next-input term-previous-matching-input term-next-matching-input))
      (apply #'emacsvox-terminal--history-navigation-around original arguments)
    (apply original arguments)))

(defun emacsvox-eterm--history (target)
  "Read the editable command recalled by TARGET."
  (when (and (ems-interactive-p target) (emacsvox-terminal--foreground-p))
    (emacsvox-terminal--present-history)))

(defun emacsvox--advice-term-next-input-after (&rest _)
  "Read the next command."
  (emacsvox-eterm--history 'term-next-input))

(defun emacsvox--advice-term-next-matching-input-after (&rest _)
  "Read the next matching command."
  (emacsvox-eterm--history 'term-next-matching-input))

(defun emacsvox--advice-term-previous-input-after (&rest _)
  "Read the previous command."
  (emacsvox-eterm--history 'term-previous-input))

(defun emacsvox--advice-term-previous-matching-input-after (&rest _)
  "Read the previous matching command."
  (emacsvox-eterm--history 'term-previous-matching-input))

(defun emacsvox-eterm--prompt (target)
  "Read the command following the prompt reached by TARGET."
  (when (ems-interactive-p target)
    (emacsvox-icon 'item)
    (if (eolp) (emacsvox-speak-line) (emacsvox-speak-line 1))))

(defun emacsvox--advice-term-previous-prompt-after (&rest _)
  "Read the previous prompt or its command."
  (emacsvox-eterm--prompt 'term-previous-prompt))

(defun emacsvox--advice-term-next-prompt-after (&rest _)
  "Read the next prompt or its command."
  (emacsvox-eterm--prompt 'term-next-prompt))

(defun emacsvox--advice-term-dynamic-list-input-ring-after (&rest _)
  "Identify where Term displayed the input history."
  (message "Switch to the other window to browse the input history "))

(defun emacsvox--advice-term-dynamic-complete-around (original &rest arguments)
  "Speak the text inserted by ORIGINAL with ARGUMENTS."
  (let ((start (point)))
    (prog1 (apply original arguments)
      (unless (= start (point))
        (emacsvox-speak-region start (point))))))

(defun emacsvox--advice-term-dynamic-list-filename-completions-after (&rest _)
  "Identify where Term displayed filename completions."
  (when (ems-interactive-p 'term-dynamic-list-filename-completions)
    (message
     "Switch to the completions window to browse the possible\ncompletions for filename at point")))

(defun emacsvox--advice-term-kill-input-before (&rest _)
  "Read the input about to be deleted."
  (when (ems-interactive-p 'term-kill-input)
    (let ((start (process-mark (get-buffer-process (current-buffer)))))
      (when (> (point) (marker-position start))
        (emacsvox-icon 'delete-object)
        (emacsvox-speak-region start (point))))))

(defun emacsvox--advice-term-kill-output-after (&rest _)
  "Confirm removal of the previous command's output."
  (when (ems-interactive-p 'term-kill-output)
    (emacsvox-icon 'delete-object)
    (message "Nuked output of last command ")))

(defun emacsvox--advice-term-quit-subjob-after (&rest _)
  "Confirm a quit signal."
  (when (ems-interactive-p 'term-quit-subjob)
    (message "Sent quit signal to subjob ")))

(defun emacsvox--advice-term-stop-subjob-after (&rest _)
  "Confirm a stop signal."
  (when (ems-interactive-p 'term-stop-subjob)
    (message "Stopped the subjob")))

(defun emacsvox--advice-term-interrupt-subjob-after (&rest _)
  "Confirm an interrupt signal."
  (when (ems-interactive-p 'term-interrupt-subjob)
    (message "Interrupted  the subjob")))

(defun emacsvox-eterm--install-feedback ()
  "Enable command feedback for the built-in terminal."
  (advice-add 'term-previous-matching-input :around #'emacsvox-eterm--history-messages)
  (dolist (entry
           '((term-next-input :after emacsvox--advice-term-next-input-after)
             (term-next-matching-input :after emacsvox--advice-term-next-matching-input-after)
             (term-previous-input :after emacsvox--advice-term-previous-input-after)
             (term-previous-matching-input :after emacsvox--advice-term-previous-matching-input-after)
             (term-previous-prompt :after emacsvox--advice-term-previous-prompt-after)
             (term-next-prompt :after emacsvox--advice-term-next-prompt-after)
             (term-dynamic-list-input-ring :after emacsvox--advice-term-dynamic-list-input-ring-after)
             (term-dynamic-complete :around emacsvox--advice-term-dynamic-complete-around)
             (term-dynamic-list-filename-completions :after
              emacsvox--advice-term-dynamic-list-filename-completions-after)
             (term-kill-input :before emacsvox--advice-term-kill-input-before)
             (term-kill-output :after emacsvox--advice-term-kill-output-after)
             (term-quit-subjob :after emacsvox--advice-term-quit-subjob-after)
             (term-stop-subjob :after emacsvox--advice-term-stop-subjob-after)
             (term-interrupt-subjob :after emacsvox--advice-term-interrupt-subjob-after)))
    (pcase-let ((`(,target ,where ,function) entry))
      (advice-add target where function '((name . emacsvox))))))

(provide 'emacsvox-eterm-feedback)
;;; emacsvox-eterm-feedback.el ends here

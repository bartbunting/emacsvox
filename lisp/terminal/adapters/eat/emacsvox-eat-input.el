;;; emacsvox-eat-input.el --- Observe EAT keys, modes and line editing  -*- lexical-binding: t; -*-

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

;; Track the commands EAT sends and speak confirmed changes to its draft.
;; Keep history, paste, password and application bindings local to EAT.

;;; Code:

(require 'emacsvox-eat-hooks)
(defvar eat-terminal)
(defvar emacsvox-character-echo)
(defvar emacsvox-word-echo)
(declare-function eat-term-display-beginning "eat" (terminal))
(declare-function eat-term-display-cursor "eat" (terminal))
(declare-function eat-term-end "eat" (terminal))
(declare-function eat-term-in-alternative-display-p "eat" (terminal))
(declare-function eat-term-live-p "eat" (object))

;;;  Interactive Commands:

(defconst emacsvox-eat--history-navigation-targets
  '(eat-line-find-input
    eat-line-next-input
    eat-line-next-matching-input
    eat-line-next-matching-input-from-input
    eat-line-previous-input
    eat-line-previous-matching-input
    eat-line-previous-matching-input-from-input)
  "Public EAT line-history commands that replace the editable input.")

(defconst emacsvox-eat--history-isearch-targets
  '(eat-line-history-isearch-backward
    eat-line-history-isearch-backward-regexp)
  "Public EAT commands that start an input-history Isearch.")

(defconst emacsvox-eat--prompt-navigation-targets
  '(eat-next-shell-prompt eat-previous-shell-prompt)
  "Public EAT commands that move point between shell prompts.")

(defun emacsvox-eat--line-input-content ()
  "Return bounded editable EAT line input, or nil when none is available."
  (when-let* ((eat-terminal)
              (terminal-end (ignore-errors (eat-term-end eat-terminal)))
              (start
               (if (markerp terminal-end)
                   (marker-position terminal-end)
                 terminal-end))
              ((integerp start))
              ((<= (point-min) start (point-max))))
    (let ((text
           (string-trim-right
            (buffer-substring-no-properties start (point-max)))))
      (unless (string-empty-p text)
        (emacsvox-terminal--bounded-output
         (emacsvox-terminal--split-screen-rows text))))))

(defun emacsvox-eat--present-history-input ()
  "Present the editable input selected by explicit EAT history navigation."
  (emacsvox-terminal--present-history (emacsvox-eat--line-input-content)))

(defun emacsvox-eat--history-navigation-around (original &rest arguments)
  "Call history command ORIGINAL with ARGUMENTS without redundant messages.
Keep EAT's counter and input-restored messages visible, but leave speech to
the recalled input's navigation presentation.  Other messages remain audible."
  (let ((ems--message-filter
         (concat "\\`\\(?:History item: [0-9]+\\|Input restored\\)\\'"
                 (when ems--message-filter
                   (concat "\\|" ems--message-filter)))))
    (apply original arguments)))

(cl-loop
 for target in emacsvox-eat--history-navigation-targets
 for advice-function =
 (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(defun ,advice-function (&rest _)
     ,(format "Present input after interactive `%s'." target)
     (when (and (ems-interactive-p ',target)
                (emacsvox-terminal--selected-buffer-p))
       (emacsvox-eat--present-history-input)))))

(defun emacsvox-eat--history-isearch-ended ()
  "Present EAT history input when an explicitly started Isearch ends."
  (remove-hook 'isearch-mode-end-hook
               #'emacsvox-eat--history-isearch-ended t)
  (when (and eat-terminal (emacsvox-terminal--selected-buffer-p))
    (emacsvox-eat--present-history-input)))

(cl-loop
 for target in emacsvox-eat--history-isearch-targets
 for advice-function =
 (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(defun ,advice-function (&rest _)
     ,(format "Arrange feedback after interactive `%s'." target)
     (when (and (ems-interactive-p ',target)
                (emacsvox-terminal--selected-buffer-p))
       (add-hook 'isearch-mode-end-hook
                 #'emacsvox-eat--history-isearch-ended nil t)))))

(cl-loop
 for target in emacsvox-eat--prompt-navigation-targets
 for advice-function =
 (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(defun ,advice-function (&rest _)
     ,(format "Present the prompt reached by interactive `%s'." target)
     (when (and (ems-interactive-p ',target)
                (emacsvox-terminal--selected-buffer-p))
       (emacsvox-terminal--present-prompt-navigation)))))

(defconst emacsvox-eat--yank-targets
  '(eat-yank eat-yank-from-kill-ring eat-xterm-paste
    eat-mouse-yank-primary eat-mouse-yank-secondary)
  "EAT commands that paste saved or selected terminal input.")

(defconst emacsvox-eat--yank-labels
  '((eat-yank . "Pasted terminal input")
    (eat-yank-from-kill-ring . "Pasted selected kill-ring input")
    (eat-xterm-paste . "Pasted clipboard input")
    (xterm-paste . "Pasted into terminal draft")
    (eat-mouse-yank-primary . "Pasted primary selection")
    (eat-mouse-yank-secondary . "Pasted secondary selection"))
  "Human fallback feedback for EAT terminal paste commands.")

(defun emacsvox-eat--before-terminal-paste (terminal text)
  "Invalidate input feedback in the buffer receiving a paste to TERMINAL.
Mouse paste commands select their destination just before sending."
  (when (eq terminal eat-terminal)
    (emacsvox-terminal--check-origin)
    (emacsvox-terminal--prepare-paste text)))

(defun emacsvox-eat--present-terminal-paste (target &optional text)
  "Report a paste by TARGET, reading TEXT for an explicit keyboard yank."
  (emacsvox-terminal--present-paste
   (alist-get target emacsvox-eat--yank-labels) (and (eq target 'eat-yank) text)))

(defun emacsvox--advice-eat-draft-paste-around (original event)
  "Confirm EVENT only when ORIGINAL inserts text into a live EAT draft.
Emacs handles the paste and the kill ring.  Never inspect the clipboard."
  (if (and (bound-and-true-p eat--line-mode) (bound-and-true-p eat-terminal)
           (eat-term-live-p eat-terminal) (>= (point) (eat-term-end eat-terminal))
           (ems-interactive-p 'xterm-paste))
      (let ((buffer (current-buffer)) (size (buffer-size)))
        (prog1 (funcall original event)
          (when (and (eq buffer (current-buffer)) (> (buffer-size) size))
            (emacsvox-eat--present-terminal-paste 'xterm-paste))))
    (funcall original event)))

(defun emacsvox--advice-eat-term-send-string-as-yank-after (terminal text)
  "Read TEXT actually sent to TERMINAL for an interactive keyboard yank.
A yank transformation may have removed private text from the kill-ring
entry.  Consume the interactive marker here so the outer command stays quiet."
  (when (and (eq terminal eat-terminal) (ems-interactive-p 'eat-yank))
    (emacsvox-eat--present-terminal-paste 'eat-yank text)))

(cl-loop
 for target in emacsvox-eat--yank-targets
 for advice-function =
 (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(defun ,advice-function (&rest _)
     ,(format "Present paste feedback after `%s'." target)
     (when (ems-interactive-p ',target)
       (emacsvox-eat--present-terminal-paste ',target)))))

(defun emacsvox-eat--present-secure-input-result (completed-p)
  "Present a content-free EAT secure-input result for COMPLETED-P."
  (emacsvox-terminal--submit
   (if completed-p
       "Secure terminal input sent"
     "Secure terminal input cancelled")
   (emacsvox-terminal--facts
    'command-interaction
    (if completed-p 'operation-completed 'state-changed))
   'state-change
   (if completed-p 'task-done 'close-object)))

(defun emacsvox--advice-eat-send-password-around (original &rest arguments)
  "Protect EAT observation state while calling password command ORIGINAL.
ARGUMENTS are passed through without inspection so password content never
reaches this advice."
  (let ((terminal-buffer (current-buffer))
        (interactive-p (ems-interactive-p 'eat-send-password))
        completed-p)
    (with-current-buffer terminal-buffer
      (emacsvox-terminal--clear-sensitive-screen-state t))
    (unwind-protect
        (prog1 (apply original arguments)
          (setq completed-p t))
      (when (buffer-live-p terminal-buffer)
        (with-current-buffer terminal-buffer
          (emacsvox-terminal--clear-sensitive-screen-state)
          ;; Exclude any delayed echo, including soft wraps of the input row.
          (when completed-p (emacsvox-terminal--forget-input-echo 'protected))
          (when (and interactive-p (emacsvox-terminal--selected-buffer-p))
            ;; Feedback must not prevent a password send or mask its error.
            (condition-case nil
                (emacsvox-eat--present-secure-input-result completed-p)
              (error nil))))))))

(defun emacsvox--advice-eat-reload-after (&rest _)
  "Speak after reloading Eat."
  (emacsvox-eat--install-advice)
  (when (ems-interactive-p 'eat-reload)
    (emacsvox-terminal--submit
     "Reloaded EAT"
     (emacsvox-terminal--facts 'command-interaction 'operation-completed)
     'state-change 'task-done)))

(defun emacsvox--advice-eat-reset-after (&rest _)
  "Speak after resetting Eat."
  (when (ems-interactive-p 'eat-reset)
    (emacsvox-terminal--submit
     "Reset EAT"
     (emacsvox-terminal--facts 'command-interaction 'operation-completed)
     'state-change 'task-done)))

(defconst emacsvox-eat--mode-targets
  '(eat-blink-mode eat-char-mode eat-emacs-mode
    eat-eshell-char-mode eat-eshell-emacs-mode eat-eshell-mode
    eat-eshell-semi-char-mode eat-eshell-visual-command-mode
    eat-line-mode eat-mode eat-semi-char-mode
    eat-trace-mode eat-trace-replay-mode)
  "Eat mode-switching commands that receive speech feedback.")

(defconst emacsvox-eat--mode-labels
  '((eat-blink-mode . "Terminal blinking")
    (eat-char-mode . "Character input mode")
    (eat-emacs-mode . "Emacs input mode")
    (eat-eshell-char-mode . "Eshell character input mode")
    (eat-eshell-emacs-mode . "Eshell Emacs input mode")
    (eat-eshell-mode . "EAT Eshell integration")
    (eat-eshell-semi-char-mode . "Eshell semi-character input mode")
    (eat-eshell-visual-command-mode . "EAT Eshell visual commands")
    (eat-line-mode . "Line input mode")
    (eat-mode . "EAT terminal mode")
    (eat-semi-char-mode . "Semi-character input mode")
    (eat-trace-mode . "EAT tracing")
    (eat-trace-replay-mode . "EAT trace replay mode"))
  "Human descriptions of interactive EAT mode commands.")

(defun emacsvox-eat--mode-feedback (target)
  "Return concise human feedback for EAT mode command TARGET."
  (let ((label (or (alist-get target emacsvox-eat--mode-labels)
                   (symbol-name target))))
    (pcase target
      ('eat-blink-mode
       (format "%s %s" label
               (if (bound-and-true-p eat-blink-mode)
                   "enabled" "disabled")))
      ('eat-eshell-mode
       (format "%s %s" label
               (if (bound-and-true-p eat-eshell-mode)
                   "enabled" "disabled")))
      ('eat-eshell-visual-command-mode
       (format "%s %s" label
               (if (bound-and-true-p eat-eshell-visual-command-mode)
                   "enabled" "disabled")))
      ('eat-trace-mode
       (format "%s %s" label
               (if (bound-and-true-p eat-trace-mode)
                   "enabled" "disabled")))
      (_ label))))

(defun emacsvox-eat--present-mode-feedback (target)
  "Present the human mode state produced by EAT command TARGET."
  (emacsvox-terminal--submit
   (emacsvox-eat--mode-feedback target)
   (emacsvox-terminal--facts 'command-interaction 'state-changed)
   'state-change 'button))

(cl-loop
 for target in emacsvox-eat--mode-targets
 for advice-function =
 (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(defun ,advice-function (&rest _)
     ,(format "Speak after `%s'." target)
     (when (ems-interactive-p ',target)
       (emacsvox-eat--present-mode-feedback ',target)))))

(defun emacsvox--advice-eat-after (&rest _)
  "Speak after opening Eat."
  (when (ems-interactive-p 'eat)
    (emacsvox-icon 'open-object) (emacsvox-speak-mode-line)))

(defconst emacsvox-eat--advice-targets
  (append emacsvox-eat--history-navigation-targets
          emacsvox-eat--history-isearch-targets
          emacsvox-eat--prompt-navigation-targets
          emacsvox-eat--yank-targets
          '(eat-term-send-string-as-yank eat-reload eat-reset)
          emacsvox-eat--mode-targets
          '(eat))
  "Current Eat targets that receive native after advice.")

(defun emacsvox-eat--empty-alternate-line-p ()
  "Whether an interactive Return is at a live shell prompt with no draft.
Moving to the input area can send a newline.  Require a matching earlier
prompt or a recognisable shell prompt and corroborating tmux status."
  ;; A speech policy must never authorise sending a blank answer.
  (and (eq emacsvox-terminal--alternate-screen-output t)
       (eq emacsvox-eat-application-profile 'terminal)
       (bound-and-true-p eat--line-mode)
       (plist-get emacsvox-terminal--screen-snapshot :alternate-screen)
       (not (plist-get emacsvox-terminal--screen-snapshot :reader-field))
       (not emacsvox-terminal--secure-input-active-p)
       (not (eq emacsvox-terminal--output-skip-row-p 'protected))
       (not emacsvox-terminal--alternate-multiline-input-p)
       (not (or (buffer-narrowed-p) (region-active-p)))
       (= (point-max) (eat-term-end eat-terminal))
       (< (point) (point-max))
       (= (point) (eat-term-display-cursor eat-terminal))
       (get-pos-property (point) 'read-only)
       (emacsvox-terminal--foreground-p)
       (when-let* ((screen (emacsvox-terminal--capture-screen))
                   (prompt (emacsvox-terminal--alternate-prompt screen nil t))
                   (rows (plist-get screen :rows))
                   (row (plist-get screen :cursor-row))
                   (status (car (last rows))))
         ;; Exclude pending input that itself ends in a prompt sign.
         (and (string-match-p (rx string-start (* (not (any "$#%>❯")))
                                  (any "$#%>❯") (* blank) string-end)
                              prompt)
              (or (seq-some (lambda (line) (string-prefix-p prompt line))
                            (seq-take rows row))
                  ;; A Bash question still shows bash in the status bar.
                  ;; Without history require a clear first screen or a
                  ;; user@host:directory prompt below a login banner.
                  (and (not (string-suffix-p ">" (string-trim-right prompt)))
                       (or (zerop row)
                           (emacsvox-terminal--alternate-login-prompt-p prompt))
                       (seq-every-p #'string-blank-p (butlast (nthcdr (1+ row) rows)))
                       (string-match-p
                        (rx (+ digit) ":"
                            (or "sh" "bash" "dash" "zsh" "ksh" "fish" "tmux") "*")
                        status)))))
       (ems-interactive-p 'eat-line-send-input)))

(defun emacsvox--advice-eat-line-send-input-before (&optional no-newline)
  "Prepare line input, interrupting speech only when sending a newline.
NO-NEWLINE and edits before the terminal end leave speech running."
  (emacsvox-terminal--check-origin)
  ;; The terminal's read-only display can extend below the shell prompt.
  ;; Let EAT send the empty line through its normal editable input path.
  (when (and (not no-newline) eat-terminal (emacsvox-eat--empty-alternate-line-p))
    (goto-char (point-max)))
  (emacsvox-terminal--output-input-boundary)
  (emacsvox-terminal--check-line-draft)
  (when (and (not no-newline) eat-terminal
             (<= (eat-term-end eat-terminal) (point)))
    (emacsvox-terminal--interrupt-for-submit)
    (emacsvox-terminal--remember-alternate-submit)))

(defun emacsvox--advice-eat-line-send-input-around (original &optional no-newline)
  "Call ORIGINAL with NO-NEWLINE and discard provisional feedback on failure."
  (let (emacsvox-terminal--prepared-input completed)
    (unwind-protect
        (progn
          (let ((emacsvox-terminal--preparing-input t))
            (emacsvox--advice-eat-line-send-input-before no-newline))
          (prog1 (funcall original no-newline)
            (setq completed t)
            (unless (emacsvox-terminal--check-origin) (emacsvox-terminal--commit-input))))
      (unless completed (emacsvox-terminal--cancel-terminal-action)))))

(defconst emacsvox-eat--before-advice
  '((eat-reset . emacsvox--advice-eat-reset-before)
    (eat-reload . emacsvox--advice-eat-reload-before)
    (eat-term-send-string-as-yank . emacsvox-eat--before-terminal-paste))
  "EAT targets and native before-advice used for state invalidation.")

(defconst emacsvox-eat--around-advice
  (append
   '((eat-send-password . emacsvox--advice-eat-send-password-around)
     (eat-line-send-input . emacsvox--advice-eat-line-send-input-around)
     (eat-term-process-output . emacsvox-eat--process-rendered-output)
     (eat-self-input . emacsvox--advice-eat-self-input-around))
   (mapcar
    (lambda (target)
      (cons target #'emacsvox-eat--history-navigation-around))
    emacsvox-eat--history-navigation-targets))
  "EAT targets and native around-advice used for bounded input state.")

(declare-function eat-self-input "eat" (n &optional event))

(defun emacsvox-eat--editor-escape ()
  "Send one Escape through EAT's normal input path."
  (interactive)
  (eat-self-input 1 27))

(defun emacsvox-eat--install-editor-keys ()
  "Route physical Escape and Control word arrows for profiles that use them.
Keep existing explicit bindings and leave the ASCII Meta prefix available."
  (dolist (symbol '(eat-semi-char-mode-map eat-char-mode-map
                    eat-eshell-semi-char-mode-map eat-eshell-char-mode-map))
    (when-let* ((map (and (boundp symbol) (symbol-value symbol))))
      (dolist (binding '(([escape] . emacsvox-eat--editor-escape)
                         ([C-left] . eat-self-input) ([C-right] . eat-self-input)))
        (let ((event (aref (car binding) 0)))
          (unless (lookup-key map (car binding))
            (define-key map (car binding)
                        (list 'menu-item "" (cdr binding) :filter
                              (lambda (command)
                                (when (memq event (plist-get (emacsvox-terminal--profile-reader) :input-keys))
                                  command))))))))))

(defun emacsvox-eat--install-advice ()
  "Install native advice after the optional Eat package loads."
  (emacsvox-eat--install-editor-keys)
  ;; Earlier EAT versions ignore this event in line mode.
  (when (and (boundp 'eat-line-mode-map)
             (eq (lookup-key eat-line-mode-map [xterm-paste]) 'xterm-paste)
             (not (advice-member-p #'emacsvox--advice-eat-draft-paste-around 'xterm-paste)))
    (advice-add 'xterm-paste :around #'emacsvox--advice-eat-draft-paste-around
                '((name . emacsvox-state))))
  ;; Preparation now runs inside the guard for a failed line submission.
  (when (fboundp 'eat-line-send-input)
    (advice-remove 'eat-line-send-input #'emacsvox--advice-eat-line-send-input-before))
  ;; Reloads must remove the superseded fixed-label raw-input adapter before
  ;; installing observed deletion feedback.
  (when (fboundp 'eat-self-input)
    (advice-remove
     'eat-self-input 'emacsvox--advice-eat-self-input-after))
  ;; Older installations prepared each paste before EAT selected a window.
  (dolist (target emacsvox-eat--yank-targets)
    (when (fboundp target)
      (advice-remove target #'emacsvox-eat--before-terminal-paste)))
  (dolist (target emacsvox-eat--advice-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target :after function '((name . emacsvox))))))
  (dolist (entry emacsvox-eat--before-advice)
    (let ((target (car entry))
          (function (cdr entry)))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target :before function '((name . emacsvox-state))))))
  (dolist (entry emacsvox-eat--around-advice)
    (let ((target (car entry))
          (function (cdr entry)))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target :around function '((name . emacsvox-state))))))
  ;; The delivery guard now covers both preparation and sending.
  (when (fboundp 'eat-self-input)
    (advice-remove 'eat-self-input #'emacsvox--advice-eat-self-input-before)))

(defun emacsvox--advice-eat-self-input-before (count &optional event)
  "Record the context for COUNT copies of EVENT before EAT sends them."
  (emacsvox-terminal--prepare-input count (or event last-command-event)))

(defun emacsvox--advice-eat-self-input-around
    (original count &optional event)
  "Call ORIGINAL, observing rendered deletion for COUNT copies of EVENT.
Return is deliberately silent.  Wait for a visible removal before naming
text.  Only unambiguous deletion keys can give a cue on their own."
  (let ((key (or event last-command-event)))
    (emacsvox-terminal--deliver-input
     count key (lambda () (funcall original count key)))))

(provide 'emacsvox-eat-input)
;;; emacsvox-eat-input.el ends here

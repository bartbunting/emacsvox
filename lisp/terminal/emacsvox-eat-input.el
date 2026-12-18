;;; emacsvox-eat-input.el --- EAT interactive input feedback  -*- lexical-binding: t; -*-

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
;; Input, navigation, deletion, paste, mode, and completion feedback for EAT.
;; Load `emacsvox-eat' rather than requiring this module directly.

;;; Code:

(require 'emacsvox-eat-core)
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
        (emacsvox-eat--bounded-output
         (emacsvox-eat--split-screen-rows text))))))

(defun emacsvox-eat--present-history-input ()
  "Present the editable input selected by explicit EAT history navigation."
  (emacsvox-eat--submit
   (or (emacsvox-eat--line-input-content)
       "Empty terminal history input")
   (emacsvox-eat--facts
    'command-input 'focus-entered 'history-navigation
    '(:command-input-origin history))
   'navigation 'select-object 'replaceable
   (emacsvox-eat--terminal-delivery-key 'history-navigation)))

(defun emacsvox-eat--present-prompt-navigation ()
  "Present the line reached by explicit EAT shell-prompt navigation."
  (let* ((line
          (car (emacsvox-eat--display-content
                (line-beginning-position) (line-end-position) nil)))
         (content (emacsvox-eat--bounded-output (list line))))
    (emacsvox-eat--submit
     (if (and content (not (string-empty-p (string-trim content))))
         content
       "Blank terminal prompt line")
     (emacsvox-eat--facts
      'command-prompt 'focus-entered 'prompt-navigation)
     'navigation 'item 'replaceable
     (emacsvox-eat--terminal-delivery-key 'prompt-navigation))))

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
                (emacsvox-eat--selected-buffer-p))
       (emacsvox-eat--present-history-input)))))

(defun emacsvox-eat--history-isearch-ended ()
  "Present EAT history input when an explicitly started Isearch ends."
  (remove-hook 'isearch-mode-end-hook
               #'emacsvox-eat--history-isearch-ended t)
  (when (and eat-terminal (emacsvox-eat--selected-buffer-p))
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
                (emacsvox-eat--selected-buffer-p))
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
                (emacsvox-eat--selected-buffer-p))
       (emacsvox-eat--present-prompt-navigation)))))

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
    (when (eq emacsvox-eat-application-profile 'vim) (emacsvox-eat--vim-forget-input))
    (emacsvox-eat--output-input-boundary nil t)
    (emacsvox-eat--observe-paste terminal text)
    (emacsvox-eat--resolve-deletion-as-cue)
    (emacsvox-eat--cancel-completion)
    (emacsvox-eat--remember-input-row-offset)
    (emacsvox-eat--reset-editing)))

(defun emacsvox-eat--present-terminal-paste (target &optional text)
  "Present a paste by TARGET, reading bounded TEXT for keyboard yank."
  (emacsvox-eat--submit
   (or (and (eq target 'eat-yank) (stringp text)
            (emacsvox-eat--bounded-output
             (split-string (substring-no-properties text) "\n" nil)))
       (alist-get target emacsvox-eat--yank-labels)
       "Pasted terminal input")
   (emacsvox-eat--facts
    'command-input 'object-changed nil '(:command-input-origin copied))
   'edit 'yank-object))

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
  (emacsvox-eat--submit
   (if completed-p
       "Secure terminal input sent"
     "Secure terminal input cancelled")
   (emacsvox-eat--facts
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
      (emacsvox-eat--clear-sensitive-screen-state t))
    (unwind-protect
        (prog1 (apply original arguments)
          (setq completed-p t))
      (when (buffer-live-p terminal-buffer)
        (with-current-buffer terminal-buffer
          (emacsvox-eat--clear-sensitive-screen-state)
          ;; Exclude any delayed echo, including soft wraps of the input row.
          (when completed-p (emacsvox-eat--forget-input-echo 'protected))
          (when (and interactive-p (emacsvox-eat--selected-buffer-p))
            ;; Feedback must not prevent a password send or mask its error.
            (condition-case nil
                (emacsvox-eat--present-secure-input-result completed-p)
              (error nil))))))))

(defun emacsvox--advice-eat-reload-after (&rest _)
  "Speak after reloading Eat."
  (emacsvox-eat--install-advice)
  (when (ems-interactive-p 'eat-reload)
    (emacsvox-eat--submit
     "Reloaded EAT"
     (emacsvox-eat--facts 'command-interaction 'operation-completed)
     'state-change 'task-done)))

(defun emacsvox--advice-eat-reset-after (&rest _)
  "Speak after resetting Eat."
  (when (ems-interactive-p 'eat-reset)
    (emacsvox-eat--submit
     "Reset EAT"
     (emacsvox-eat--facts 'command-interaction 'operation-completed)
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
  (emacsvox-eat--submit
   (emacsvox-eat--mode-feedback target)
   (emacsvox-eat--facts 'command-interaction 'state-changed)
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

(defun emacsvox-eat--interrupt-for-submit ()
  "Stop main speech before submitting foreground terminal input."
  (when (and eat-terminal (not emacsvox-eat--interpretation-paused) (emacsvox-eat--foreground-p))
    ;; Output chunks remain ordered.  The input boundary, rather than every
    ;; arriving chunk, makes the preceding response obsolete.
    (tts-stop)))

(defun emacsvox-eat--empty-alternate-line-p ()
  "Whether an interactive Return is at a live shell prompt with no draft.
Moving to the input area can send a newline.  Require a matching earlier
prompt or a recognisable shell prompt and corroborating tmux status."
  ;; A speech policy must never authorise sending a blank answer.
  (and (eq emacsvox-eat--alternate-screen-output t)
       (eq emacsvox-eat-application-profile 'terminal)
       (bound-and-true-p eat--line-mode)
       (plist-get emacsvox-eat--screen-snapshot :alternate-screen)
       (not emacsvox-eat--secure-input-active-p)
       (not (eq emacsvox-eat--output-skip-row-p 'protected))
       (not emacsvox-eat--alternate-multiline-input-p)
       (not (or (buffer-narrowed-p) (region-active-p)))
       (= (point-max) (eat-term-end eat-terminal))
       (< (point) (point-max))
       (= (point) (eat-term-display-cursor eat-terminal))
       (get-pos-property (point) 'read-only)
       (emacsvox-eat--foreground-p)
       (when-let* ((screen (emacsvox-eat--capture-screen))
                   (prompt (emacsvox-eat--alternate-prompt screen nil t))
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
                           (emacsvox-eat--alternate-login-prompt-p prompt))
                       (seq-every-p #'string-blank-p (butlast (nthcdr (1+ row) rows)))
                       (string-match-p
                        (rx (+ digit) ":"
                            (or "sh" "bash" "dash" "zsh" "ksh" "fish" "tmux") "*")
                        status)))))
       (ems-interactive-p 'eat-line-send-input)))

(defun emacsvox--advice-eat-line-send-input-before (&optional no-newline)
  "Prepare line input, interrupting speech only when sending a newline.
NO-NEWLINE and edits before the terminal end leave speech running."
  ;; The terminal's read-only display can extend below the shell prompt.
  ;; Let EAT send the empty line through its normal editable input path.
  (when (and (not no-newline) eat-terminal (emacsvox-eat--empty-alternate-line-p))
    (goto-char (point-max)))
  (emacsvox-eat--output-input-boundary)
  (emacsvox-eat--check-line-draft)
  (when (and (not no-newline) eat-terminal
             (<= (eat-term-end eat-terminal) (point)))
    (emacsvox-eat--interrupt-for-submit)
    (emacsvox-eat--remember-alternate-submit)))

(defun emacsvox--advice-eat-line-send-input-around (original &optional no-newline)
  "Call ORIGINAL with NO-NEWLINE and discard provisional feedback on failure."
  (let (emacsvox-eat--prepared-input completed)
    (unwind-protect
        (progn
          (let ((emacsvox-eat--preparing-input t))
            (emacsvox--advice-eat-line-send-input-before no-newline))
          (prog1 (funcall original no-newline)
            (setq completed t)
            (emacsvox-eat--commit-input)))
      (unless completed (emacsvox-eat--cancel-terminal-action)))))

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

(defun emacsvox-eat--install-advice ()
  "Install native advice after the optional Eat package loads."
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

(defun emacsvox-eat--remember-menu-submit ()
  "Remember the rendered confirmation expected from the current terminal menu."
  (when-let* ((eat-terminal)
              ((not emacsvox-eat--secure-input-active-p))
              (snapshot emacsvox-eat--screen-snapshot)
              ((not (plist-get snapshot :alternate-screen)))
              ((emacsvox-eat--automatic-eligible-p))
              (menu (emacsvox-eat--question-menu
                     (plist-get snapshot :rows) (plist-get snapshot :cursor-row)
                     (car (plist-get snapshot :size))))
              ((plist-get menu :expo)))
    (emacsvox-eat--expect-menu-echo menu)))

(defun emacsvox--advice-eat-self-input-before (count &optional event)
  "Record the context for COUNT copies of EVENT before EAT sends them."
  (let* ((event (or event last-command-event))
         (tab-p (emacsvox-eat--tab-event-p event))
         (direction (emacsvox-eat--navigation-direction event))
         (unit (emacsvox-eat--input-navigation-unit event count))
         (action (emacsvox-eat--raw-input-action event))
         (alternate-screen-p
          (plist-get emacsvox-eat--screen-snapshot :alternate-screen))
         plan)
    ;; A second key can supersede a settled view before its first announcement.
    (when-let* ((alternate-screen-p) ((emacsvox-eat--tracked-action))
                ((not (plist-get emacsvox-eat--screen-snapshot :activity)))
                ((emacsvox-eat--automatic-eligible-p))
                (activity (plist-get (emacsvox-eat--tracked-result emacsvox-eat--screen-snapshot) :activity)))
      (emacsvox-eat--refine-view :activity activity))
    (unless (emacsvox-eat--capturing-activity emacsvox-eat--screen-snapshot)
      (emacsvox-eat--cancel-activity-action))
    (setq emacsvox-eat--mux-request nil)
    (emacsvox-eat--output-input-boundary
     (eq action 'submit)
     (and (not action) (not direction) (not tab-p) (characterp event) (>= event 32)))
    (unless (memq action emacsvox-eat--deletion-actions)
      (emacsvox-eat--resolve-deletion-as-cue))
    (cond
     (emacsvox-eat--interpretation-paused)
     ;; A delayed paste can look like a completion list or a history row.
     ;; Send the key without interpreting a screen still showing input.
     ((or (eq emacsvox-eat--output-skip-row-p 'protected)
          (plist-get emacsvox-eat--paste-echo :start))
      (when (and (eq action 'submit) (> (or count 1) 0))
        (emacsvox-eat--interrupt-for-submit)))
     ((plist-get emacsvox-eat--screen-snapshot :mux-control)
      (when (eq action 'submit) (emacsvox-eat--interrupt-for-submit)))
     ((eq emacsvox-eat-application-profile 'vim)
      (when (and (not emacsvox-eat--secure-input-active-p) (not emacsvox-eat--vim-suspended)
                 (emacsvox-eat--foreground-p) (emacsvox-eat--following-live-p))
        (when (eq action 'submit) (emacsvox-eat--interrupt-for-submit))
        (emacsvox-eat--vim-record-key event count emacsvox-eat--screen-snapshot)))
     ((emacsvox-eat--capturing-activity emacsvox-eat--screen-snapshot)
      (emacsvox-eat--cancel-completion)
      (emacsvox-eat--cancel-deletion)
      (when (eq action 'submit) (emacsvox-eat--interrupt-for-submit))
      (let ((activity (plist-get emacsvox-eat--screen-snapshot :activity)))
        (unless (and (not emacsvox-eat--secure-input-active-p) (emacsvox-eat--foreground-p)
                     (emacsvox-eat--following-live-p)
                     (eq (emacsvox-eat--activity-key activity event action direction count) 'edit)
                     (or (plist-get activity :direct) (emacsvox-eat--alternate-editing-p))
                     (not action) (characterp event) (>= event 32)
                     (emacsvox-eat--record-input event))
          (emacsvox-eat--take-input-echo))))
     ((and eat-terminal tab-p
           (or (not alternate-screen-p)
               (and (emacsvox-eat--alternate-editing-p)
                    (emacsvox-eat--raw-input-feedback-eligible-p)
                    (emacsvox-eat--alternate-shell-input emacsvox-eat--screen-snapshot))))
      (emacsvox-eat--take-input-echo)
      (emacsvox-eat--remember-input-row-offset)
      (emacsvox-eat--capture-completion
       (eat-term-display-cursor eat-terminal)))
     ((and alternate-screen-p
           ;; A pending field echo still owns its submission.
           (not (and emacsvox-eat--recent-input
                     (<= (float-time) (caddr emacsvox-eat--recent-input))))
           (setq plan (emacsvox-eat--navigation-plan
                       emacsvox-eat--screen-snapshot event action direction count))
           (emacsvox-eat--automatic-eligible-p))
      (emacsvox-eat--cancel-completion)
      (emacsvox-eat--reset-editing)
      (when (eq action 'submit) (emacsvox-eat--interrupt-for-submit))
      (emacsvox-eat--when-delivered #'emacsvox-eat--start-reader-plan plan))
     (direction
      (emacsvox-eat--cancel-completion)
      (when (and tab-p alternate-screen-p
                 (not (emacsvox-eat--alternate-editing-p))
                 (emacsvox-eat--alternate-shell-input emacsvox-eat--screen-snapshot))
        (emacsvox-eat--diagnose-output
         'retained (if (eq emacsvox-eat--alternate-screen-editing 'automatic)
                       'editing-window-unconfirmed 'alternate-editing-off)))
      (when (and (memq direction '(up down))
                 (not alternate-screen-p))
        (emacsvox-eat--remember-input-row-offset))
      (emacsvox-eat--record-navigation-intent direction unit))
     (action
      (emacsvox-eat--cancel-completion)
      (when (eq action 'submit)
        (when (> (or count 1) 0)
          (emacsvox-eat--interrupt-for-submit)
          (when (= (or count 1) 1) (emacsvox-eat--remember-alternate-submit))
          (emacsvox-eat--remember-menu-submit))
        (emacsvox-eat--forget-input-row))
      (emacsvox-eat--reset-editing))
     (t
      (emacsvox-eat--cancel-completion)
      (emacsvox-eat--record-input event)))))

(autoload 'emacsvox-eat--vim-after-send "emacsvox-eat-vim")

(defun emacsvox-eat--mux-input-ready-p (count)
  "Whether a single delivered multiplexer input of COUNT copies can be followed."
  (and (equal count 1)
       (or emacsvox-eat--alternate-screen-output emacsvox-eat--alternate-screen-editing)
       (not (or emacsvox-eat--interpretation-paused emacsvox-eat--secure-input-active-p
                emacsvox-eat--paste-echo (eq emacsvox-eat--output-skip-row-p 'protected)))
       (emacsvox-eat--foreground-p) (emacsvox-eat--following-live-p)))

(defun emacsvox-eat--mux-deadline (wait)
  "Allow one final redraw after the optional Screen timer expires at WAIT."
  (max (+ (float-time) emacsvox-eat--navigation-timeout) (+ (or wait 0) 0.2)))

(defun emacsvox-eat--mux-control-key (control event action count)
  "Remember EVENT sent to CONTROL for a verified edit or navigation.
ACTION identifies a deletion or submission of COUNT keys.  Never
record a confirmation answer as field input."
  (when (emacsvox-eat--mux-input-ready-p count)
    (let* ((tool (plist-get control :tool))
           (intent (if (eq tool 'screen)
                       (emacsvox-eat--gnu-screen-control-action control event)
                     (emacsvox-eat--tmux-control-action control event)))
           (wait (plist-get intent :wait-until))
           (label (plist-get intent :label))
           (next (plist-get intent :next))
           (field (and emacsvox-eat--alternate-screen-editing (plist-get control :field)))
           (operation
            (when field
              (cond
               ((memq event '(left ?\C-b home ?\C-a)) 'left)
               ((memq event '(right ?\C-f end ?\C-e)) 'right)
               ((memq action emacsvox-eat--deletion-actions) 'edit)
               ((and (not action) (characterp event) (>= event 32)
                     (emacsvox-eat--record-input event)) 'edit)))))
      (unless (and (eq operation 'edit) (not action)) (emacsvox-eat--take-input-echo))
      ;; A delivered key can change what the next key means without
      ;; changing a cell.  Preserve the original control for comparison.
      (unless (eq next control)
        (emacsvox-eat--refine-view :mux-control next))
      (setq emacsvox-eat--mux-request
            (list :tool tool :key event :control control :label label :operation operation
                  :parents (plist-get control :parents)
                  :edit action :count count :serial emacsvox-eat--update-serial :partial nil :wait-until wait
                  :deadline (emacsvox-eat--mux-deadline wait)))
      (when label (emacsvox-eat--mux-await-result (emacsvox-eat--mux-path control))))))

(defun emacsvox-eat--mux-input-control ()
  "Return the visible control that consumes ordinary input, if any."
  (let ((control (plist-get emacsvox-eat--screen-snapshot :mux-control)))
    (unless (memq (plist-get control :kind) '(notice blank)) control)))

(defun emacsvox-eat--notice-motion (event count)
  "Defer a single delivered movement EVENT while a notice holds the cursor.
Ignore repeated input of COUNT copies, text entry and prefix keys."
  (when-let* ((prior (plist-get emacsvox-eat--screen-snapshot :mux-control))
              ((eq (plist-get prior :kind) 'notice)) ((plist-get prior :return-point))
              ((emacsvox-eat--mux-input-ready-p count))
              ((or (memq event '(up down left right C-left C-right))
                   (if (eq emacsvox-eat-application-profile 'vim)
                       (memq event '(?h ?j ?k ?l ?w ?b ?e))
                     (memq event '(?\C-p ?\C-n))))))
    (setq emacsvox-eat--mux-request
          (list :motion event :profile emacsvox-eat-application-profile
                :tool (plist-get prior :tool) :parents (plist-get prior :parents)
                :deadline (+ (float-time) emacsvox-eat--navigation-timeout)))))

(defun emacsvox-eat--resume-notice-motion (prior before new outer)
  "Read motion when NEW and OUTER restore PRIOR's window from BEFORE."
  (when-let* ((request (emacsvox-eat--mux-current-request))
              (event (plist-get request :motion))
              ((eq (plist-get request :profile) emacsvox-eat-application-profile))
              ((emacsvox-eat--mux-input-ready-p 1))
              (old (emacsvox-eat--gnu-screen-resume prior before new outer))
              ((or (not (eq emacsvox-eat-application-profile 'vim))
                   (and (emacsvox-eat--vim-visible-p old) (emacsvox-eat--vim-visible-p new)))))
    (setq emacsvox-eat--mux-request nil)
    (if (eq emacsvox-eat-application-profile 'vim)
        (progn
          (setq emacsvox-eat--vim-suspended nil)
          (emacsvox-eat--vim-record-key event 1 old))
      (emacsvox-eat--record-navigation-intent
       (emacsvox-eat--navigation-direction event) (emacsvox-eat--input-navigation-unit event 1) old))
    old))

(defconst emacsvox-eat--mux-prefix-keys '((?\C-a . screen) (?\C-b . tmux))
  "Default prefix events and the programs that consume them.")

(defun emacsvox-eat--mux-claim-prefix (tool available start)
  "Track a prefix for the first TOOL in AVAILABLE at or below START."
  (when-let* (((< start (length available)))
              (level (cl-position tool available :key #'caar :start start)))
    (setq emacsvox-eat--mux-prefix
          (cons emacsvox-eat--generation (seq-take available (1+ level))))))

(defun emacsvox-eat--mux-prefix-command (binding event path parents)
  "Remember BINDING for EVENT on PATH below PARENTS until the display settles."
  (let* ((screen emacsvox-eat--screen-snapshot)
         (origin (nthcdr (length parents) path))
         (tool (caaar origin))
         (command (cadr binding))
         (wait (and (eq tool 'screen) (emacsvox-eat--gnu-screen-wait-until screen command event (float-time)))))
    ;; Starting a shell can outlast a normal redraw.  The first reply
    ;; replaces this wait with the ordinary settling interval.
    (when (eq command 'create)
      (setq wait (max (or wait 0) (+ (float-time) emacsvox-eat--quiescence-maximum-delay))))
    (setq emacsvox-eat--mux-request
          (list :tool tool :key event :command command :label (nth 2 binding)
                :parents parents :origin origin :serial emacsvox-eat--update-serial :wait-until wait
                :notice (and (plist-get screen :tmux-notice) t)
                :mark (when (eq command 'mark)
                        (emacsvox-eat--tmux-mark
                         (emacsvox-eat--mux-inside (or emacsvox-eat--outer-screen screen) parents)))
                :deadline (emacsvox-eat--mux-deadline wait)))
    (emacsvox-eat--mux-await-result path)))

(defun emacsvox-eat--mux-pane-key (event count)
  "Follow EVENT with COUNT copies through the visible window path.
An outer prefix can interrupt an inner control.  When the outer
program forwards its prefix, follow the key below that program.
Only observe the delivered input, never send a second key."
  (let ((prefix emacsvox-eat--mux-prefix)
        (owner (alist-get event emacsvox-eat--mux-prefix-keys))
        (screen emacsvox-eat--screen-snapshot))
    (setq emacsvox-eat--mux-prefix nil)
    (when-let* (((or prefix owner))
                ((emacsvox-eat--mux-input-ready-p count))
                (path (or (emacsvox-eat--mux-path (plist-get screen :mux-control))
                          (emacsvox-eat--window-locations screen emacsvox-eat--outer-screen))))
      (let* ((control (emacsvox-eat--mux-input-control))
             (available (if control (plist-get control :parents) path)))
        (if (not prefix)
            (emacsvox-eat--mux-claim-prefix owner available 0)
          (when-let* (((emacsvox-eat--mux-prefix-current-p prefix emacsvox-eat--generation available))
                      (tool (caaar (last prefix)))
                      (binding (if (eq tool 'screen) (emacsvox-eat--gnu-screen-binding event)
                                 (emacsvox-eat--tmux-binding event))))
            (let ((forward (and (eq (cadr binding) 'send-prefix)
                                (car (rassq tool emacsvox-eat--mux-prefix-keys)))))
              (cond
               ((and forward (emacsvox-eat--mux-claim-prefix tool available (length (cdr prefix)))))
               ((and forward control)
                (emacsvox-eat--mux-control-key control forward (emacsvox-eat--raw-input-action forward) count))
               (t (emacsvox-eat--mux-prefix-command binding event path (butlast (cdr prefix)))))))
          t)))))

(defun emacsvox--advice-eat-self-input-around
    (original count &optional event)
  "Call ORIGINAL, observing rendered deletion for COUNT copies of EVENT.
Return is deliberately silent.  Wait for a visible removal before naming
text.  Only unambiguous deletion keys can give a cue on their own."
  (let* ((event (or event last-command-event))
         (action (emacsvox-eat--raw-input-action event))
         emacsvox-eat--prepared-input serial completed result)
    (unwind-protect
        (progn
          (let ((emacsvox-eat--preparing-input t))
            (emacsvox--advice-eat-self-input-before count event))
          (setq serial (emacsvox-eat--begin-deletion action count emacsvox-eat--mux-prefix)
                result (funcall original count event)
                completed t))
      (if completed
          (progn
            (emacsvox-eat--commit-input)
            (emacsvox-eat--commit-deletion serial)
            (unless (emacsvox-eat--mux-pane-key event count)
              (if-let* ((control (emacsvox-eat--mux-input-control)))
                  (emacsvox-eat--mux-control-key control event action count)
                (emacsvox-eat--notice-motion event count)))
            (when (eq emacsvox-eat-application-profile 'vim) (emacsvox-eat--vim-after-send)))
        (emacsvox-eat--cancel-terminal-action)))
    result))

(defun emacsvox-eat--speak-field-motion (before after direction)
  "Read the character reached from BEFORE to AFTER in DIRECTION."
  (when-let* ((field (plist-get after :field))
              ((equal field (plist-get before :field)))
              ((equal (plist-get before :heading) (plist-get after :heading)))
              (from (plist-get before :point)) (to (plist-get after :point))
              ((if (eq direction 'left) (< to from) (> to from))))
    (emacsvox-eat--cancel-activity-action)
    (emacsvox-eat--diagnose-output 'presentation-selected 'input-movement)
    (if (< to (length field))
        (emacsvox-speak-this-char (aref field to))
      (emacsvox-eat--submit
       "End of field" (emacsvox-eat--facts 'command-input 'focus-entered 'command-navigation
                                             '(:command-input-origin current))
       'navigation nil 'replaceable (emacsvox-eat--terminal-delivery-key 'main-navigation)))))

(defun emacsvox-eat--speak-field-change (old new)
  "Confirm an input echo between the active fields of OLD and NEW.
The surrounding list and preview may have changed independently."
  (let ((control (plist-get new :mux-control)))
    (when-let* ((action (if control (emacsvox-eat--mux-current-request) emacsvox-eat--activity-action))
                (operation (plist-get action :operation))
                ((memq operation '(left right edit)))
                ((< (float-time) (plist-get action :deadline)))
                (before (cond (control (plist-get action :control))
                              (emacsvox-eat--recent-input (plist-get action :before))
                              (t (plist-get old :activity))))
                (after (or control (plist-get new :activity)))
                ((if control
                     (and emacsvox-eat--alternate-screen-editing
                          (eq (plist-get before :kind) (plist-get after :kind)))
                   (or (plist-get after :direct) (emacsvox-eat--alternate-editing-p))))
                ((emacsvox-eat--foreground-p)) ((emacsvox-eat--following-live-p))
                (a (plist-get before :field)) (b (plist-get after :field))
                (left (plist-get before :point)) (right (plist-get after :point)))
      (cond
       ((memq operation '(left right))
        (emacsvox-eat--speak-field-motion before after operation))
       ((not (equal a b))
        (emacsvox-eat--verify-field-edit action after a b left right))))))

(defun emacsvox-eat--record-field-echo (action partial)
  "Retain a PARTIAL echo only for the application or control owning ACTION."
  (if (eq action emacsvox-eat--mux-request)
      (setf (plist-get action :partial) partial)
    (emacsvox-eat--record-action-evidence action (list :partial partial))))

(defun emacsvox-eat--verify-field-edit (action after a b left right)
  "Check ACTION against field AFTER, from A at LEFT to B at RIGHT."
  (let* ((input emacsvox-eat--recent-input)
         (edit (plist-get action :edit))
         (size (- (length a) (length b)))
         (added (- right left))
         (partial (and input (not edit) (< 0 added (nth 4 input)) (= added (- size))
                       (equal a (concat (substring b 0 left) (substring b right))))))
    ;; A split echo keeps the original fingerprint and deadline.
    (unless partial (emacsvox-eat--take-input-echo))
    (emacsvox-eat--record-field-echo action partial)
    (cond
     (partial nil)
     ((and input (not edit) (> added 0) (= added (- size))
           (= (car input) emacsvox-eat--generation)
           (<= added emacsvox-eat--maximum-echo-keys) (= added (nth 4 input))
           (equal a (concat (substring b 0 left) (substring b right)))
           (eq (aref b (1- right)) (cadr input))
           (equal (nth 3 input)
                  (seq-reduce #'emacsvox-eat--extend-input-digest (substring b left (1- right)) nil)))
      (let ((feedback (emacsvox-eat--typing-feedback (substring b 0 right) left)))
        (when (or (plist-get action :control) (emacsvox-eat--reader-property after :field-feedback))
          (emacsvox-eat--cancel-activity-action)
          (when (or feedback emacsvox-character-echo)
            (emacsvox-eat--diagnose-output 'presentation-selected 'typing)))
        (if feedback
            (emacsvox-eat--submit
             feedback (emacsvox-eat--facts 'command-input 'object-changed nil '(:command-input-origin current))
             'edit nil 'replaceable (emacsvox-eat--terminal-delivery-key 'word))
          (when emacsvox-character-echo (emacsvox-speak-this-char (cadr input))))))
     ((and (> size 0) (memq edit emacsvox-eat--deletion-actions)
           (if (memq edit '(backspace backward-kill)) (= left (+ right size)) (= left right))
           (equal b (concat (substring a 0 right) (substring a (+ right size)))))
      (when (or (plist-get action :control) (emacsvox-eat--reader-property after :field-feedback))
        (emacsvox-eat--cancel-activity-action)
        (emacsvox-eat--diagnose-output 'presentation-selected 'deletion))
      (emacsvox-eat--present-removed-text
       (substring a right (+ right size)) (list :action edit :count (plist-get action :count)))))))

(provide 'emacsvox-eat-input)

;;; emacsvox-eat-input.el ends here

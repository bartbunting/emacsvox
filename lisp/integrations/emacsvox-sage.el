;;; emacsvox-sage.el --- Speech-enable SAGE  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2007, 2011, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop sage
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
;; Speech-enable @code{sage-shell-mode}.
;; This is a major mode for interacting with @code{sage},
;;  @url{http://www.sagemath.org/}
;; An Open-source  Mathematical Software System.

;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-input-protection)
(require 'emacsvox-advice-editing)

;;;  Forward Decls:
(declare-function sage-shell:delete-output "sage-shell-mode" nil)
(declare-function sage-shell:-send-input-one-line "sage-shell-mode" (line))
(declare-function  sage-shell-help:describe-symbol "emacsvox-sage" t)
(declare-function sage-shell-edit:process-alist "sage-shell-mode" nil)
(defvar sage-shell:process-buffer)
(declare-function sage-shell:last-output-beg-end "sage-shell-mode" nil)
(declare-function emacsvox-speak--present-physical-line "emacsvox-speak")

;;;  Helpers:

(defun emacsvox-sage-get-output ()
  "Return most recent Sage output"
  (interactive)
  (with-current-buffer
      (process-buffer (car (cl-first  (sage-shell-edit:process-alist))))
    (string-trim  (apply #'buffer-substring (sage-shell:last-output-beg-end)))))

(defun emacsvox-sage-speak-output ()
  "Speak last output from Sage."
  (interactive)
  (cl-assert
   (memq  major-mode '(sage-shell-mode sage-shell:sage-mode))
   t "Not in a Sage buffer")
  (cl-flet
      ((say-it ()
         (tts-speak
          (apply #'buffer-substring (sage-shell:last-output-beg-end)))))
    (cond
     ((eq major-mode 'sage-shell-mode) (say-it))
     ((eq major-mode 'sage-shell:sage-mode)
      (cl-assert   (sage-shell-edit:process-alist) t "No running Sage.")
      ;; Take the first one for now:
      (with-current-buffer
          (process-buffer (car (cl-first  (sage-shell-edit:process-alist))))
        (say-it))))))

(defun emacsvox-sage-get-output-as-latex ()
  "Return most recent Sage output as LaTeX markup."
  (interactive)
  (cl-assert (eq major-mode 'sage-shell:sage-mode) t "Not in a sage buffer")
  (cl-assert   (sage-shell-edit:process-alist) t "No running Sage.")
  (let ((orig (emacsvox-sage-get-output))
        (result nil))
    (with-current-buffer
        (process-buffer (car (cl-first  (sage-shell-edit:process-alist))))
      (sage-shell:-send-input-one-line (format "latex(%s)" orig))
      (sit-for .1)
      (setq result (emacsvox-sage-get-output))
      (sage-shell:delete-output)
      result)))

;;;  Advice Help:

(defvar emacsvox-sage--advice nil
  "Current Sage shell targets and their native advice functions.")
(setq emacsvox-sage--advice nil)

(defun emacsvox--advice-sage-shell-help:describe-symbol-after (&rest _)
  "speak."
  (with-current-buffer (window-buffer (selected-window))
    (emacsvox-icon 'help) (emacsvox-speak-buffer)))

(push '(sage-shell-help:describe-symbol :after
        emacsvox--advice-sage-shell-help:describe-symbol-after)
      emacsvox-sage--advice)

(defun emacsvox-sage--register-after-group (targets feedback)
  "Define and register after advice for TARGETS using FEEDBACK."
  (dolist (target targets)
    (let ((advice-function
           (intern (format "emacsvox--advice-%s-after" target))))
      (eval
       `(defun ,advice-function (&rest _)
          ,(format "Provide speech feedback after `%s'." target)
          (when (ems-interactive-p ',target)
            (,feedback))))
      (push (list target :after advice-function) emacsvox-sage--advice))))

(defun emacsvox-sage--help-feedback ()
  "Speak a Sage help buffer."
  (emacsvox-icon 'help)
  (emacsvox-speak-buffer))

(emacsvox-sage--register-after-group
 '(sage-shell-help:forward-history sage-shell-help:backward-history
   sage-shell:help)
 #'emacsvox-sage--help-feedback)

;;;  Advice sage-edit:

(defun emacsvox-sage--task-feedback ()
  "Announce completion of a Sage task."
  (emacsvox-icon 'task-done))

(emacsvox-sage--register-after-group
 '(
   sage-shell-blocks:send-current
   sage-shell-edit:load-current-file
   sage-shell-edit:load-current-file-and-go
   sage-shell-edit:load-file
   sage-shell-edit:load-file-and-go
   sage-shell-edit:send--buffer
   sage-shell-edit:send--buffer-and-go
   sage-shell-edit:send-buffer
   sage-shell-edit:send-buffer-and-go
   sage-shell-edit:send-defun
   sage-shell-edit:send-defun-and-go
   sage-shell-edit:send-line-and-go
   sage-shell-edit:send-region
   sage-shell-edit:send-region-and-go)
 #'emacsvox-sage--task-feedback)

(dolist (target '(sage-shell-edit:send-line sage-shell-edit:send-line*))
  (let ((advice-function
         (intern (format "emacsvox--advice-%s-after" target))))
    (eval
     `(defun ,advice-function (&rest _)
        ,(format "Speak output after `%s'." target)
        (when (ems-interactive-p ',target)
          (emacsvox-icon 'task-done))
        (sit-for 0.1)
        (emacsvox-sage-speak-output)))
    (push (list target :after advice-function) emacsvox-sage--advice)))

;;;  sage-mode navigation:

(dolist (target '(sage-shell-blocks:forward sage-shell-blocks:backward
                  sage-shell:output-forward sage-shell:output-backward))
  (push (list target :around
              (apply-partially #'emacsvox--code-movement-around
                               'sage target 'large-movement 'before))
        emacsvox-sage--advice))

(defun emacsvox-sage--visit-shell (original &rest arguments)
  "Read the Sage prompt or output selected by ORIGINAL with ARGUMENTS."
  (let ((source (window-buffer)))
    (prog1 (apply original arguments)
      (when (and (ems-interactive-p 'sage-shell-edit:pop-to-process-buffer)
                 (not (eq source (window-buffer))))
        (with-selected-window (selected-window)
          (when (derived-mode-p 'sage-shell-mode)
            (emacsvox--present-code-line 'sage 'open-object 'before)))))))

(push '(sage-shell-edit:pop-to-process-buffer :around emacsvox-sage--visit-shell)
      emacsvox-sage--advice)

;;;  sage comint interaction:

(defun emacsvox--advice-sage-shell:list-outputs-after (&rest _)
  "Read the selected entry when Sage displays previous results."
  (when (ems-interactive-p 'sage-shell:list-outputs)
    (with-selected-window (selected-window)
      (when (and (derived-mode-p 'sage-shell:list-outputs-mode)
                 (> (buffer-size) 0))
        (emacsvox--present-code-line 'sage 'open-object 'before)))))

(push '(sage-shell:list-outputs :after
        emacsvox--advice-sage-shell:list-outputs-after)
      emacsvox-sage--advice)

(defvar emacsvox-sage--checking-eof nil
  "Non-nil while the interactive input command can delegate to EOF.")

(defun emacsvox-sage--input-deleted (removed)
  "Present the command input REMOVED by Sage."
  (let ((facts '(:role command-input :command-interaction-kind repl
                 :events (object-changed) :edit-operation deletion))
        (text (emacsvox--deletion-text removed)))
    (if text
        (emacsvox-aural-submit text :module 'sage :facts facts :occasion 'edit)
      (emacsvox-aural-submit-actions :module 'sage :facts facts :occasion 'edit))))

(defun emacsvox--advice-sage-shell:delchar-or-maybe-eof-around
    (original &rest arguments)
  "Follow the input edit made by ORIGINAL, including a backward deletion."
  (let ((emacsvox-sage--checking-eof
         (eq ems--interactive-fn-name 'sage-shell:delchar-or-maybe-eof)))
    (emacsvox--deletion-around
     'sage-shell:delchar-or-maybe-eof original arguments nil
     #'emacsvox-sage--input-deleted)))

(push '(sage-shell:delchar-or-maybe-eof :around
        emacsvox--advice-sage-shell:delchar-or-maybe-eof-around)
      emacsvox-sage--advice)

(defun emacsvox--advice-sage-shell:send-eof-after (&rest _)
  "Confirm an EOF after Sage has successfully sent it."
  (when (or emacsvox-sage--checking-eof
            (ems-interactive-p 'sage-shell:send-eof))
    (let ((text "Sent EOF to process"))
      (let ((emacsvox-speak-messages nil)) (message "%s" text))
      (when (and emacsvox-speak-messages (not inhibit-message))
        (emacsvox-aural-submit
         text :module 'sage :occasion 'state-change
         :facts '(:role command-interaction :command-interaction-kind repl
                  :events (command-process-signalled) :command-operation send-eof)
         :compatibility-actions (list (emacsvox-aural-compatibility-icon 'key)))))))

(push '(sage-shell:send-eof :after emacsvox--advice-sage-shell:send-eof-after)
      emacsvox-sage--advice)

(defun emacsvox-sage--delete-output (original &rest arguments)
  "Read the remaining line if ORIGINAL removed output with ARGUMENTS."
  (let ((size (buffer-size)))
    (prog1 (apply original arguments)
      (when (and (ems-interactive-p 'sage-shell:delete-output)
                 (< (buffer-size) size))
        (emacsvox-aural-call-with-submission
         #'emacsvox-speak--present-physical-line
         :arguments (list nil (list (emacsvox-aural-compatibility-icon 'delete-object)))
         :module 'sage :occasion 'edit
         :facts '(:role command-interaction :command-interaction-kind repl
                  :events (object-changed) :command-operation delete-output
                  :edit-operation deletion))))))

(push '(sage-shell:delete-output :around emacsvox-sage--delete-output)
      emacsvox-sage--advice)

(defun emacsvox-sage--run-feedback ()
  "Speak after starting a Sage process."
  (emacsvox-icon 'task-done)
  (emacsvox-speak-mode-line))

(emacsvox-sage--register-after-group
 '(sage-shell:run-new-sage sage-shell:run-sage)
 #'emacsvox-sage--run-feedback)

(defun emacsvox--advice-sage-shell:copy-previous-output-to-kill-ring-around
    (original &rest arguments)
  "Read the output ORIGINAL actually saved, regardless of a prefix argument."
  (if (not (ems-interactive-p 'sage-shell:copy-previous-output-to-kill-ring))
      (apply original arguments)
    ;; Sage copies plain text, sometimes from a separate process buffer.
    (let* ((source
            (when (buffer-live-p sage-shell:process-buffer)
              (with-current-buffer sage-shell:process-buffer
                (pcase-let ((`(,from ,to) (sage-shell:last-output-beg-end)))
                  (emacsvox--plain-copy-source (min from to) (max from to))))))
           (outcome (emacsvox--observe-copy original arguments source 'declined)))
      (when (cdr outcome) (emacsvox--present-copy 'sage (cdr outcome)))
      (car outcome))))

(push '(sage-shell:copy-previous-output-to-kill-ring :around
        emacsvox--advice-sage-shell:copy-previous-output-to-kill-ring-around)
      emacsvox-sage--advice)

(defun emacsvox--advice-sage-shell:send-input-after (&rest _)
  "speak."
  (when (ems-interactive-p 'sage-shell:send-input)
    (sit-for 0.01) (accept-process-output)
    (emacsvox-sage-speak-output) (emacsvox-icon 'close-object)))

(push '(sage-shell:send-input :after
        emacsvox--advice-sage-shell:send-input-after)
      emacsvox-sage--advice)

;;;  sage sagetext:

(defun emacsvox-sage--sagetex-feedback ()
  "Speak after completing a SageTeX task."
  (emacsvox-icon 'task-done)
  (emacsvox-speak-mode-line))

(emacsvox-sage--register-after-group
 '(sage-shell-sagetex:compile-current-file
   sage-shell-sagetex:compile-file
   sage-shell-sagetex:error-mode
   sage-shell-sagetex:load-current-file
   sage-shell-sagetex:load-file
   sage-shell-sagetex:run-latex-and-load-current-file
   sage-shell-sagetex:run-latex-and-load-file
   sage-shell-sagetex:send-environment)
 #'emacsvox-sage--sagetex-feedback)

(defun emacsvox-sage--install-advice ()
  "Install advice for Sage shell features loaded so far."
  (dolist (entry emacsvox-sage--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target where function '((name . emacsvox)))))))

(dolist (feature '(sage-shell-mode sage-shell-blocks))
  (eval `(with-eval-after-load ',feature
           (emacsvox-sage--install-advice))))

;;;  Additional Interactive Commands:

(defun emacsvox-sage-describe-symbol (s)
  "Describe Sage symbol at point."
  (interactive
   (list
    (read-from-minibuffer
     "Sage Symbol: "
     (format "%s" (symbol-at-point)))))
  (cl-assert (eq  major-mode  'sage-shell:sage-mode) t "Not in a Sage buffer")
  (cl-assert   (sage-shell-edit:process-alist) t "No running Sage.")
  ;; Take the first one for now:
  (with-current-buffer
      (process-buffer (car (cl-first  (sage-shell-edit:process-alist))))
    (sage-shell-help:describe-symbol s)))

;;;  Keybindings:
(cl-declaim (special sage-shell:sage-mode-map))
(when (and (bound-and-true-p sage-shell:sage-mode-map))
  (cl-loop
   for b in
   '(
     ("C-c h" emacsvox-sage-describe-symbol)
     ("C-C SPC" emacsvox-sage-speak-output)
     ("C-C m" emacsvox-maths-enter-guess))
   do
   (emacsvox-keymap-update sage-shell:sage-mode-map b)))

(provide 'emacsvox-sage)

;;; emacsvox-sage.el ends here

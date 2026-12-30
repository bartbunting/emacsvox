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
(defvar sage-shell:output-finished-p)
(defvar sage-shell:output-filter-finished-hook)
(defvar comint-last-input-end)
(defvar emacsvox-speak--passage-icon)
(declare-function sage-shell:last-output-beg-end "sage-shell-mode" nil)
(declare-function emacsvox-speak--present-physical-line "emacsvox-speak")
(declare-function emacsvox-speak--destination "emacsvox-speak-status")

;;;  Helpers:

(defun emacsvox-sage-get-output ()
  "Return most recent Sage output"
  (interactive)
  (with-current-buffer
      (process-buffer (car (cl-first  (sage-shell-edit:process-alist))))
    (string-trim  (apply #'buffer-substring (sage-shell:last-output-beg-end)))))

(defun emacsvox-sage--output (&optional icon)
  "Read the last completed shell result with ICON, excluding the prompt."
  (let ((emacsvox-speak--passage-icon icon)
        (emacsvox-aural-module 'sage))
    (if-let* ((proc (get-buffer-process (current-buffer)))
              ((and (markerp comint-last-input-end)
                    (marker-position comint-last-input-end)
                    (<= (point-min) comint-last-input-end (process-mark proc) (point-max))))
              (bounds (sage-shell:last-output-beg-end))
              (start (car bounds)) (end (cadr bounds))
              ((and (<= (point-min) start) (< start end) (<= end (point-max)))))
        (emacsvox-speak-region start end)
      (when icon (emacsvox-icon icon)))))

(defun emacsvox-sage-speak-output ()
  "Speak last output from Sage."
  (interactive)
  (cl-assert
   (memq  major-mode '(sage-shell-mode sage-shell:sage-mode))
   t "Not in a Sage buffer")
  (let ((shell (if (eq major-mode 'sage-shell-mode)
                   (current-buffer)
                 (when-let* ((proc (caar (sage-shell-edit:process-alist))))
                   (process-buffer proc)))))
    (cl-assert (and shell (get-buffer-process shell)) t "No running Sage.")
    (with-current-buffer shell
      (when sage-shell:output-finished-p (emacsvox-sage--output)))))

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

(defvar sage-shell-help:help-contents-list)
(defvar sage-shell-help:help-contents-list-index)
(defvar emacsvox-sage--topic nil)
(defvar emacsvox-sage--page nil)
(declare-function emacsvox--protect-symbol-copies "emacsvox-advice-completion")
(declare-function emacsvox--protect-source-copy "emacsvox-advice-completion")
(declare-function emacsvox-speak--buffer "emacsvox-speak")

(defun emacsvox-sage--topic (name)
  "Keep speech marks on NAME from the selected source or shell input."
  (with-selected-window (selected-window)
    (save-match-data
      (save-excursion
        (let ((case-fold-search nil) (end (pos-eol)) (start (pos-bol))
              (pattern (concat "\\_<" (regexp-quote name) "\\_>")))
          (goto-char (min end (+ (point) (length name))))
          (if (and (not (string-empty-p name))
                   (or (re-search-backward pattern start t)
                       (re-search-forward pattern end t)))
              (emacsvox--protect-choice-text name (match-beginning 0) (match-end 0))
            name))))))

(defun emacsvox-sage--help-page (&rest _)
  "Protect the new page before Sage copies it into Help history."
  (when emacsvox-sage--topic
    (setq emacsvox-sage--page (current-buffer))
    (emacsvox--protect-symbol-copies emacsvox-sage--topic (point-min) (point-max))
    ;; Sage reuses the last history entry when only properties changed.
    (when-let* ((last (car sage-shell-help:help-contents-list))
                ((emacsvox--protect-source-copy last (point-min) (point-max))))
      (setcar sage-shell-help:help-contents-list (buffer-substring (point-min) (point-max))))))

(push '(sage-shell-help:help-buffer-init :after emacsvox-sage--help-page)
      emacsvox-sage--advice)

(defun emacsvox-sage--read-page (page)
  "Read PAGE only when Sage selected it."
  (when (eq page (window-buffer))
    (with-current-buffer page
      (let ((emacsvox-aural-module 'sage))
        (emacsvox-speak--buffer nil 'help)))))

(defun emacsvox-sage--describe (original name &rest args)
  "Read Help from ORIGINAL for NAME with ARGS once, without rereading input."
  (if (not (or (ems-interactive-p 'sage-shell:help)
               (ems-interactive-p 'emacsvox-sage-describe-symbol)
               (ems-interactive-p 'sage-shell:send-input)))
      (apply original name args)
    (let* ((emacsvox-sage--topic (emacsvox-sage--topic name))
           (emacsvox-sage--page nil)
           (emacsvox--newline-echo-count 0)
           ;; Sage formats the error before calling message.  Keep marks
           ;; on that copy without changing the expression sent to Sage.
           (missing (format "Object %s not found." emacsvox-sage--topic))
           (show (symbol-function 'message)))
      (prog1
          (cl-letf (((symbol-function 'message)
                     (lambda (format-string &rest values)
                       (if (and (null values) (equal missing format-string))
                           (funcall show "%s" missing)
                         (apply show format-string values)))))
            (apply original name args))
        (emacsvox-sage--read-page emacsvox-sage--page)))))

(push '(sage-shell-help:describe-symbol :around emacsvox-sage--describe)
      emacsvox-sage--advice)

(defun emacsvox-sage--history (original &rest args)
  "Read the history destination reached by ORIGINAL with ARGS."
  (let ((before sage-shell-help:help-contents-list-index)
        (emacsvox--newline-echo-count 0))
    (prog1 (apply original args)
      (when (and (or (ems-interactive-p 'sage-shell-help:forward-history)
                     (ems-interactive-p 'sage-shell-help:backward-history)
                     (ems-interactive-p 'push-button))
                 (/= before sage-shell-help:help-contents-list-index)
                 (<= 0 sage-shell-help:help-contents-list-index)
                 (< sage-shell-help:help-contents-list-index
                    (length sage-shell-help:help-contents-list)))
        (emacsvox-sage--read-page (current-buffer))))))

(push '(sage-shell-help:forward-history :around emacsvox-sage--history)
      emacsvox-sage--advice)

;;;  Advice sage-edit:

(defconst emacsvox-sage--edit-commands
  '(sage-shell-blocks:send-current
    sage-shell-edit:load-current-file sage-shell-edit:load-current-file-and-go
    sage-shell-edit:load-file sage-shell-edit:load-file-and-go
    sage-shell-edit:send--buffer sage-shell-edit:send--buffer-and-go
    sage-shell-edit:send-buffer sage-shell-edit:send-buffer-and-go
    sage-shell-edit:send-defun sage-shell-edit:send-defun-and-go
    sage-shell-edit:send-line sage-shell-edit:send-line* sage-shell-edit:send-line-and-go
    sage-shell-edit:send-region sage-shell-edit:send-region-and-go
    sage-shell-sagetex:load-current-file sage-shell-sagetex:load-file
    sage-shell-sagetex:send-environment)
  "Sage commands that report completion through the shell.")

(defvar-local emacsvox-sage--pending nil
  "Process and callback for the latest shell submission.")

(defun emacsvox-sage--finish (process source command)
  "Report COMMAND's result from PROCESS while SOURCE or its shell is selected."
  (when (and process (process-live-p process)
             (eq process (get-buffer-process (current-buffer)))
             sage-shell:output-finished-p
             (memq (window-buffer) (list source (current-buffer))))
    (pcase command
      ('sage-shell:send-input (emacsvox-sage--output 'close-object))
      ((or 'sage-shell-edit:send-line 'sage-shell-edit:send-line*)
       (emacsvox-sage--output 'task-done))
      ;; Leave the shell's completion message in the queue.
      (_ (emacsvox-icon 'task-done)))))

(defun emacsvox-sage--send (original &rest arguments)
  "Follow the completion callback of an interactive send through ORIGINAL.
Keep Sage's choice of process and any existing callback in ARGUMENTS."
  (let ((command ems--interactive-fn-name))
    (if (not (and (memq command emacsvox-sage--edit-commands)
                  (ems-interactive-p command)))
        (apply original arguments)
      (let ((source (window-buffer)) (callback (plist-get arguments :callback)) done)
        (setq done (lambda ()
                     (prog1 (when callback (funcall callback))
                       (when (eq (cdr emacsvox-sage--pending) done)
                         (emacsvox-sage--finish (car emacsvox-sage--pending)
                                                source command)))))
        (apply original (plist-put (copy-sequence arguments) :callback done))))))

(push '(sage-shell-edit:exec-command-base :around emacsvox-sage--send)
      emacsvox-sage--advice)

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

(defvar sage-shell:input-ring-index)
(defvar comint-input-ring-index)

(defun emacsvox-sage--next-input (original &rest arguments)
  "Let Comint announce the history move delegated by ORIGINAL with ARGUMENTS.
Sage can also continue from the history entry used for a previous send."
  (when (ems-interactive-p 'sage-shell:next-input)
    (setq ems--interactive-fn-name
          (cond (comint-input-ring-index 'comint-next-input)
                (sage-shell:input-ring-index 'comint-previous-input))))
  (apply original arguments))

(push '(sage-shell:next-input :around emacsvox-sage--next-input)
      emacsvox-sage--advice)

(defvar emacsvox--message-presenter)

(defun emacsvox-sage--indent-input (original &rest arguments)
  "Keep indentation guesses and newlines from ORIGINAL's scratch buffer quiet."
  (let ((emacsvox--newline-echo-count 0)
        (emacsvox--message-presenter #'always))
    (apply original arguments)))

(push '(sage-shell:send-line-to-indenting-buffer-and-indent :around
        emacsvox-sage--indent-input)
      emacsvox-sage--advice)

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

(defun emacsvox-sage--run (original &rest arguments)
  "Distinguish a new shell from a visit through ORIGINAL with ARGUMENTS."
  (if (not (or (ems-interactive-p 'sage-shell:run-new-sage)
               (ems-interactive-p 'sage-shell:run-sage)))
      (apply original arguments)
    (let* ((source (window-buffer)) (before (process-list))
           (shell (apply original arguments))
           (process (and (eq shell (window-buffer)) (get-buffer-process shell))))
      (when (and process (process-live-p process))
        (cond ((not (memq process before)) (emacsvox-speak--destination 'progress))
              ((not (eq shell source)) (emacsvox-speak--destination 'open-object))))
      shell)))

(dolist (command '(sage-shell:run-new-sage sage-shell:run-sage))
  (push (list command :around #'emacsvox-sage--run) emacsvox-sage--advice))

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

(defvar emacsvox-sage--sending nil
  "Callback of an editor command when Sage dispatches it, possibly later.")

(defun emacsvox-sage--dispatch (original &rest arguments)
  "Identify the request sent by ORIGINAL with ARGUMENTS in the chosen shell."
  (let ((emacsvox-sage--sending (nth 4 arguments)))
    (apply original arguments)))

(push '(sage-shell-edit:exec-cmd-internal :around emacsvox-sage--dispatch)
      emacsvox-sage--advice)

(defun emacsvox-sage--input-finished (pending)
  "Read the answer once, unless a later submission replaced PENDING."
  (when (eq pending emacsvox-sage--pending)
    (setq emacsvox-sage--pending nil)
    (when (eq (cdr pending) 'sage-shell:send-input)
      (emacsvox-sage--finish (car pending) (current-buffer) 'sage-shell:send-input))))

(defun emacsvox-sage--input-sent (&rest _)
  "Wait for the next prompt only after Sage has sent the input."
  (let ((request (or emacsvox-sage--sending
                     (and (ems-interactive-p 'sage-shell:send-input)
                          (eq (window-buffer) (current-buffer))
                          'sage-shell:send-input))))
    (setq emacsvox-sage--pending
          (and request (cons (get-buffer-process (current-buffer)) request))))
  (when-let* ((pending emacsvox-sage--pending))
    (if sage-shell:output-finished-p (emacsvox-sage--input-finished pending)
      (push (lambda () (emacsvox-sage--input-finished pending))
            sage-shell:output-filter-finished-hook))))

(push '(sage-shell:comint-send-input :after emacsvox-sage--input-sent)
      emacsvox-sage--advice)

(defun emacsvox-sage--check-draft (process _string)
  "Leave a draft alone when PROCESS writes at the start of the draft.
Sage's terminal handling can include the draft in the next output line."
  (when-let* ((buffer (process-buffer process)))
    (with-current-buffer buffer
      (when (and emacsvox-sage--pending
                 (save-excursion
                   (goto-char (process-mark process))
                   (skip-chars-forward " \t")
                   (not (eobp))))
        (setq emacsvox-sage--pending nil)))))

(push '(sage-shell:output-filter :before emacsvox-sage--check-draft)
      emacsvox-sage--advice)

(defun emacsvox-sage--send-lines (original lines &optional callback)
  "Follow a pasted block through ORIGINAL until Sage has processed all LINES."
  (if (not (ems-interactive-p 'sage-shell:send-input))
      (funcall original lines callback)
    (let ((process (get-buffer-process (current-buffer))) (source (current-buffer)))
      (funcall original lines
               (lambda ()
                 (prog1 (when callback (funcall callback))
                   (when (eq (car emacsvox-sage--pending) process)
                     (emacsvox-sage--finish process source 'sage-shell:send-input))))))))

(push '(sage-shell:-send--lines-internal :around emacsvox-sage--send-lines)
      emacsvox-sage--advice)

;;; SageTeX

(declare-function emacsvox--report-process-start "emacsvox-advice-messages")
(defvar emacsvox-sage--builds (make-hash-table :test #'eq :weakness 'key)
  "Source buffers of interactive builds waiting for Sage or a process.")

(defun emacsvox-sage--build (original file)
  "Track the first LaTeX pass requested through ORIGINAL for FILE.
Sage may defer constructing the command until a busy shell is ready."
  (let ((command ems--interactive-fn-name))
    (when (and (memq command '(sage-shell-sagetex:compile-file
                               sage-shell-sagetex:compile-current-file
                               sage-shell-sagetex:run-latex-and-load-file
                               sage-shell-sagetex:run-latex-and-load-current-file))
               (stringp file) (ems-interactive-p command))
      ;; Give concurrent requests for the same file distinct identities.
      (setq file (copy-sequence file))
      (puthash file (window-buffer) emacsvox-sage--builds))
    (funcall original file)))

(dolist (command '(sage-shell-sagetex:compile-file sage-shell-sagetex:run-latex-and-load-file))
  (push (list command :around #'emacsvox-sage--build) emacsvox-sage--advice))

(defun emacsvox-sage--build-command (original file)
  "Follow FILE into the command returned by ORIGINAL."
  (let ((command (funcall original file)))
    (when-let* ((source (gethash file emacsvox-sage--builds)))
      (remhash file emacsvox-sage--builds)
      (puthash command source emacsvox-sage--builds))
    command))

(push '(sage-shell-sagetex:pre-command :around emacsvox-sage--build-command)
      emacsvox-sage--advice)

(defun emacsvox-sage--launch (original start shell args)
  "Follow START through ORIGINAL for Sage's SHELL and ARGS only.
Creating a deferred object does not mean the process has started."
  (let* ((command (cadr args))
         (source (gethash command emacsvox-sage--builds)))
    (if (not source)
        (funcall original start shell args)
      (remhash command emacsvox-sage--builds)
      (funcall original
               (lambda (&rest parameters)
                 (let ((process (apply start parameters)))
                   (when (and (processp process) (process-live-p process)
                              (eq source (window-buffer)))
                     (with-current-buffer source
                       (emacsvox--report-process-start
                        "Launched compilation" 'compile
                        '(:role code-operation :code-operation-kind compile))))
                   process))
               shell args))))

(push '(deferred:process-buffer-gen :around emacsvox-sage--launch)
      emacsvox-sage--advice)

(defun emacsvox-sage--error-view (original &rest arguments)
  "Read the SageTeX error view if ORIGINAL with ARGUMENTS opens it."
  (let ((before (window-buffer)))
    (prog1 (apply original arguments)
      (when (or (ems-interactive-p 'sage-shell-sagetex:error-mode)
                (not (eq before (window-buffer))))
        (with-current-buffer (window-buffer)
          (when (derived-mode-p 'sage-shell-sagetex:error-mode)
            (emacsvox-speak--destination 'open-object)))))))

(dolist (command '(sage-shell-sagetex:insert-error sage-shell-sagetex:error-mode))
  (push (list command :around #'emacsvox-sage--error-view) emacsvox-sage--advice))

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

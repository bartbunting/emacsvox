;;; emacsvox-debugger.el --- Speech-enable DEBUG -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2007, 2011, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop debugger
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
;; DEBUGGER ==  Emacs Interactive Debugger.
;; Speech-enable the debugger by speech-enabling interactive commands.

;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)

;;;  Interactive Commands:

(defvar backtrace-print-function)

(defun emacsvox-debugger--private-arguments (arguments printed)
  "Locate protected spans in PRINTED for a simple list of ARGUMENTS.
Check each public argument against its printed text.  A protected
string or its properties may have been shortened independently."
  (when (and (memq backtrace-print-function '(cl-prin1 prin1))
             (consp arguments) (proper-list-p arguments)
             (string-prefix-p "(" printed) (string-suffix-p ")" printed))
    (with-temp-buffer
      (set-syntax-table emacs-lisp-mode-syntax-table)
      (insert (substring-no-properties printed))
      (goto-char 2)
      (condition-case nil
          (catch 'unknown
            (let (spans)
              (dolist (arg arguments)
                (skip-chars-forward " ")
                (let* ((start (point))
                       (end (scan-sexps start 1)))
                  (unless (and end (< end (point-max))) (throw 'unknown nil))
                  (cond
                   ((and (stringp arg) (emacsvox-aural--private-printed-value-p arg))
                    (push (cons (1- start) (1- end)) spans))
                   ((and (or (numberp arg) (symbolp arg)
                             (and (stringp arg) (<= (length arg) (- end start))
                                  (not (text-properties-at 0 arg))
                                  (not (next-property-change 0 arg))))
                         (equal (prin1-to-string arg) (buffer-substring start end))))
                   (t (throw 'unknown nil)))
                  (goto-char end)))
              (and (= (point) (1- (point-max))) spans)))
        (scan-error nil)))))

(defun emacsvox-debugger--protect-backtrace-value (original value &rest args)
  "Preserve speech masks on VALUE as printed by ORIGINAL with ARGS.
A custom printer or a shortened form can hide the argument boundaries.
In that case, protect the printed value as a whole."
  (let ((text (apply original value args)))
    (when (and (derived-mode-p 'backtrace-mode)
               (emacsvox-aural--private-printed-value-p value))
      (dolist (span (or (emacsvox-debugger--private-arguments value text)
                        (list (cons 0 (length text)))))
        (put-text-property (car span) (cdr span)
                           'emacsvox-aural--password-source
                           (emacsvox-aural--printed-mask value) text)))
    text))

(advice-add 'backtrace--print-to-string :around
            #'emacsvox-debugger--protect-backtrace-value '((name . emacsvox)))

(defun emacsvox-debugger--protect-expansion (original expand begin end &rest args)
  "Retain the speech mask when EXPAND replaces the ellipsis from BEGIN to END.
Call ORIGINAL with ARGS once and use the actual end of the new text."
  (let* ((mask (get-text-property begin 'emacsvox-aural--password-source))
         (new-end (apply original expand begin end args)))
    (when mask
      (with-silent-modifications
        (put-text-property begin new-end 'emacsvox-aural--password-source mask)))
    new-end))

(advice-add 'backtrace--expand-ellipsis :around
            #'emacsvox-debugger--protect-expansion '((name . emacsvox)))

(defvar emacsvox--message-presenter)
(defvar emacsvox-last-message)
(defvar ems--message-filter)

(defun emacsvox-debugger--exit-feedback (continuing message)
  "Cue the completed debugger command and read its MESSAGE when CONTINUING."
  (let* ((text (when (and continuing (stringp message)
                          emacsvox-speak-messages (not inhibit-message)
                          (not (and ems--message-filter
                                    (string-match-p ems--message-filter message))))
                 message))
         (cue (if continuing 'task-done 'close-object))
         (options (list :module 'debugger :occasion 'state-change
                        :facts '(:events (operation-completed))
                        :lane (if text 'notification 'main)
                        :interruption-policy (if tts-stop-immediately 'lane 'none)
                        :compatibility-actions (list (emacsvox-aural-compatibility-icon cue)))))
    (cond (text
           (apply #'emacsvox-aural-submit text options)
           (setq emacsvox-last-message text))
          (emacsvox-use-icons (apply #'emacsvox-aural-submit-actions options)))))

(defun emacsvox--advice-debugger-exit-around (original &rest args)
  "Report a successful debugger exit by ORIGINAL with ARGS.
Both q and c normally leave a recursive edit without returning.
Keep the native message in Messages and wait for the outcome."
  (let ((command ems--interactive-fn-name))
    (if (not (and (memq command '(debugger-continue debugger-quit))
                  (ems-interactive-p command)))
        (apply original args)
      (let ((continuing (eq command 'debugger-continue))
            (outer (bound-and-true-p emacsvox--message-presenter))
            message failed)
        (unwind-protect
            (handler-bind (((error quit) (lambda (_) (setq failed t))))
              (let ((emacsvox--message-presenter
                     (lambda (arguments text)
                       (if (and continuing (equal arguments '("Continuing.")))
                           (setq message text)
                         (and outer (funcall outer arguments text))))))
                (apply original args)))
          ;; An error in speech must not replace the debugger exit.
          (unless failed
            (condition-case err
                (emacsvox-debugger--exit-feedback continuing message)
              (error
               (emacsvox-aural-diagnostic-log-event
                'message-feedback-error :operation 'debugger-exit :condition (car err))))))))))

(dolist (command '(debugger-continue debugger-quit))
  (advice-add command :around #'emacsvox--advice-debugger-exit-around
              '((name . emacsvox))))

(defun emacsvox-debugger--present-frame ()
  "Present the current stack frame and movement cue together."
  (let ((emacsvox-aural-submission-module 'debugger)
        (emacsvox-aural-submission-occasion 'navigation)
        (emacsvox-aural-submission-facts '(:events (focus-entered))))
    (emacsvox-speak--present-physical-line
     nil (list (emacsvox-aural-compatibility-icon 'large-movement)))))

(cl-loop
 for target in
 '(backtrace-forward-frame backtrace-backward-frame)
 for function = (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(progn
     (defun ,function (&rest _)
       "Cue and speak after an interactive backtrace navigation command."
       (when (ems-interactive-p ',target)
         (emacsvox-debugger--present-frame)))
     (advice-add
      ',target :after #',function '((name . emacsvox))))))

(defvar debugger-print-function)
(defvar cl-print-string-length)
(declare-function emacsvox--eval-result-text "emacsvox-speak-messages")
(declare-function emacsvox--eval-public-abbreviation "emacsvox-speak-messages")

(defun emacsvox-debugger--output-start ()
  "Record the end of Messages, or the echo area if logging is off."
  (if message-log-max
      (with-current-buffer (messages-buffer)
        (save-restriction (widen) (copy-marker (point-max))))
    (or (current-message) "")))

(defun emacsvox-debugger--printed-text (start)
  "Return only the output added since START by the debugger's printer."
  (cond
   ((and (markerp start) (marker-buffer start))
    (with-current-buffer (marker-buffer start)
      (save-restriction
        (widen)
        (buffer-substring-no-properties start (point-max)))))
   ((stringp start)
    (when-let* ((echo (current-message)) ((string-prefix-p start echo)))
      (substring-no-properties echo (length start))))))

(defun emacsvox-debugger--result-text (value printer start)
  "Describe VALUE as printed by PRINTER after START.
Respect the debugger's own limits and protect the printed copy on replay."
  (let* ((printed (emacsvox-debugger--printed-text start))
         (private (and (emacsvox-aural--private-printed-value-p value)
                       (not (and printed (emacsvox--eval-public-abbreviation
                                          value nil printed)))))
         (current-prefix-arg nil)
         (eval-expression-print-length print-length)
         (eval-expression-print-level print-level))
    (when (and private printed (markerp start))
      (with-current-buffer (marker-buffer start)
        (save-restriction
          (widen)
          (with-silent-modifications
            ;; Later messages inherit properties from the end of this buffer.
            (add-text-properties
             start (point-max)
             (list 'emacsvox-aural--password-source (emacsvox-aural--printed-mask value)
                   'rear-nonsticky '(emacsvox-aural--password-source)))))))
    (cond
     ((and (stringp value) (eq printer 'cl-prin1)
           (not (bound-and-true-p cl-print-readably))
           (boundp 'cl-print-string-length) (natnump cl-print-string-length)
           (> (length value) cl-print-string-length))
      (emacsvox--eval-result-text (concat (substring value 0 cl-print-string-length) "...")))
     ((and (memq printer '(prin1 cl-prin1))
           (or (numberp value) (stringp value) (not printed) (string-empty-p printed)))
      (emacsvox--eval-result-text value))
     (private (propertize printed 'emacsvox-aural--password-source
                          (emacsvox-aural--printed-mask value)))
     (t printed))))

(defun emacsvox--advice-debugger-eval-expression-around (original &rest arguments)
  "Read the value printed by ORIGINAL for ARGUMENTS and preserve its return.
The printer may return only a closing delimiter or nil.  An evaluation
error reports its own message without calling the printer."
  (if (not (ems-interactive-p 'debugger-eval-expression))
      (apply original arguments)
    (let* ((printer debugger-print-function)
           evaluated result start
           (debugger-print-function
            (lambda (value stream)
              (when (eq stream t)
                (setq evaluated t result value
                      start (emacsvox-debugger--output-start)))
              ;; A custom printer can call the debugger again for each part.
              (let ((debugger-print-function printer))
                (funcall printer value stream)))))
      (prog1 (apply original arguments)
        (when evaluated
          (let ((text (emacsvox-debugger--result-text result printer start)))
            (when (and text (not (string-empty-p text)))
              (tts-with-punctuations 'all
                (emacsvox-aural-submit
                 text :module 'debugger :occasion 'inspection
                 :interruption-policy (if tts-stop-immediately 'lane 'none))))))))))

(advice-add
 'debugger-eval-expression :around
 #'emacsvox--advice-debugger-eval-expression-around
 '((name . emacsvox)))

(defun emacsvox--advice-debugger-list-functions-after (&rest _)
  "Speak help after interactively listing debugged functions."
  (when (ems-interactive-p 'debugger-list-functions)
    (emacsvox-speak-help)))

(advice-add
 'debugger-list-functions :after
 #'emacsvox--advice-debugger-list-functions-after
 '((name . emacsvox)))

(provide 'emacsvox-debugger)

;;; emacsvox-debugger.el ends here

;;; emacsvox-sql.el --- Speech enable sql-mode  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, database interaction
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

;; This module speech enables sql-mode--
;; available from
;;  the Emacs package archive.
;; sql-mode.el implemented by the above package
;; sets up an Emacs to SQL interface where you can
;; interactively evaluate SQL expressions.
;;; Code:

;;; Dependencies and declarations:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-advice-editing)
(require 'emacsvox-advice-search)
(require 'sql)
(defvar emacsvox-speak-messages)
(declare-function emacsvox-speak--destination "emacsvox-speak-status")
(declare-function emacsvox-speak--echo-result "emacsvox-speak-status")
(declare-function sqlplus-back-command "sqlplus" (&optional count))

;;;  advice

(dolist (target '(sql-beginning-of-statement sql-end-of-statement))
  (advice-add target :around
              (apply-partially #'emacsvox--code-movement-around
                               'sql target 'large-movement 'before)
              '((name . emacsvox))))

(defun emacsvox-sql--display (original &rest args)
  "Identify the SQL interpreter displayed by ORIGINAL with ARGS."
  (let ((command ems--interactive-fn-name))
    (if (not (and (or (memq command '(sql-show-sqli-buffer sql-product-interactive sql-connect))
                      (and (symbolp command) (car args) (symbolp (car args))
                           (equal (symbol-name command) (format "sql-%s" (car args)))))
                  (ems-interactive-p command)))
        (apply original args)
      (let* ((selected (selected-window))
             (before (window-buffer))
             (visible (mapcar #'window-buffer (window-list)))
             (result (apply original args))
             (window (cond ((window-live-p result) result)
                           ((buffer-live-p result) (get-buffer-window result t)))))
        (when (and window (sql-buffer-live-p (window-buffer window)))
          (cond
           ((eq window (selected-window))
            (unless (and (eq selected window) (eq before (window-buffer)))
              (emacsvox-speak--destination 'open-object)))
           ((not (memq (window-buffer window) visible))
            (emacsvox-speak--echo-result
             'sql "Displayed SQL buffer in other window." nil 'navigation 'open-object))))
        result))))

(dolist (target '(sql-show-sqli-buffer sql-product-interactive))
  (advice-add target :around #'emacsvox-sql--display '((name . emacsvox))))

(defun emacsvox--advice-sqlplus-execute-command-after (&rest _)
  "speak and place point at the start of the output."
  (when (ems-interactive-p 'sqlplus-execute-command)
    (emacsvox-icon 'scroll) (sqlplus-back-command 2) (forward-line 1)
    (emacsvox-speak-line)))

(defun emacsvox--advice-sqlplus-back-command-after (&rest _)
  "Move prompt appropriately,  and speak the line."
  (when (ems-interactive-p 'sqlplus-back-command)
    (emacsvox-icon 'large-movement) (forward-line 1)
    (emacsvox-speak-line)))

(defun emacsvox--advice-sqlplus-forward-command-after (&rest _)
  "Move prompt appropriately,  and speak the line."
  (when (ems-interactive-p 'sqlplus-forward-command)
    (emacsvox-icon 'large-movement) (forward-line 1)
    (emacsvox-speak-line)))

(defun emacsvox--advice-sqlplus-next-command-after (&rest _)
  "Speak the line."
  (when (ems-interactive-p 'sqlplus-next-command)
    (emacsvox-icon 'select-object) (emacsvox-speak-line)))

(defun emacsvox--advice-sqlplus-previous-command-after (&rest _)
  "Speak the line."
  (when (ems-interactive-p 'sqlplus-previous-command)
    (emacsvox-icon 'select-object) (emacsvox-speak-line)))

(defconst emacsvox-sql--sqlplus-targets
  '(sqlplus-execute-command
    sqlplus-back-command
    sqlplus-forward-command
    sqlplus-next-command
    sqlplus-previous-command)
  "Commands supplied by the optional sqlplus package.")

(defun emacsvox-sql--install-sqlplus-advice ()
  "Attach speech feedback to available sqlplus commands."
  (dolist (target emacsvox-sql--sqlplus-targets)
    (when (fboundp target)
      (advice-add
       target :after
       (intern (format "emacsvox--advice-%s-after" target))))))

(with-eval-after-load 'sqlplus
  (emacsvox-sql--install-sqlplus-advice))

(defvar emacsvox-sql--region nil
  "Bounds of the source text while SQL sends a region.")

(defun emacsvox--advice-sql-send-region-around (original start end)
  "Remember START and END for the debug message from ORIGINAL."
  (let ((emacsvox-sql--region (cons (min start end) (max start end))))
    (funcall original start end)))

(advice-add 'sql-send-region :around #'emacsvox--advice-sql-send-region-around)

(defun emacsvox-sql--debug-value (buffer text input)
  "Restore marks from BUFFER or prompt INPUT on SQL's printed copy of TEXT.
SQL trims trailing whitespace and prints the result with %S.  Apply
marks to the display copy only, so the query stays plain."
  (let* ((start (car emacsvox-sql--region))
         (end (and start (+ start (length text))))
         (copy (if (and end (buffer-live-p buffer)
                        (<= end (cdr emacsvox-sql--region)))
                   (with-current-buffer buffer
                     (emacsvox--protect-choice-text text start end))
                 (if (and input (string-prefix-p text input))
                     (substring input 0 (length text))
                   text)))
         (printed (format "%S" text)))
    (if (equal printed (concat "\"" text "\""))
        (concat "\"" copy "\"")
      ;; Quoting can change offsets.  Protect the whole printed query.
      (when (emacsvox-aural--private-printed-value-p copy)
        (put-text-property 0 (length printed) 'emacsvox-aural--password-source
                           (emacsvox-aural--printed-mask copy) printed))
      (when (cl-some (lambda (run)
                       (emacsvox-aural-voice-inaudible-p
                        (plist-get (nth 2 run) 'personality)))
                     (object-intervals copy))
        (put-text-property 0 (length printed) 'personality 'inaudible printed))
      printed)))

(defun emacsvox-sql--read-send (spec)
  "Read SQL using the original interactive SPEC and keep the prompt's marks."
  (emacsvox-replace--read-template
   (lambda ()
     (let ((args (advice-eval-interactive-spec spec)))
       (emacsvox-replace--mark-template (car args))
       args))))

(defun emacsvox-sql--send (original text)
  "Run ORIGINAL with TEXT and cue a successful interactive submission once."
  (interactive #'emacsvox-sql--read-send)
  (let* ((source (current-buffer))
         (shell (and sql-buffer (get-buffer sql-buffer)))
         (command ems--interactive-fn-name)
         (input (and (eq command 'sql-send-string) text))
         (confirm (and (memq command '(sql-send-buffer sql-send-region
                                        sql-send-paragraph sql-send-string))
                       (ems-interactive-p command)))
         (show (symbol-function 'message)))
    (prog1
        (cl-letf
            (((symbol-function 'message)
              (lambda (control &rest values)
                (cond
                 ((not (eq shell (current-buffer))) (apply show control values))
                 ((equal control ">>SQL> %S")
                  (funcall show ">>SQL> %s"
                           (emacsvox-sql--debug-value source (car values) input)))
                 ((and (not values) (equal control "Process mark set"))
                  (let ((emacsvox-speak-messages nil)) (apply show control values)))
                 ((and (equal control "Sent string to buffer %s") (stringp (car values)))
                  ;; Send Line reads the destination after SQL selects it.
                  (let ((emacsvox-speak-messages
                         (and emacsvox-speak-messages
                              (not (and (eq command 'sql-send-line-and-next)
                                        (eq sql-display-sqli-buffer-function t)
                                        (not (sql-buffer-hidden-p shell)))))))
                    (funcall show control (emacsvox--protect-buffer-name (car values)))))
                 (t (apply show control values))))))
          (funcall original (if input (substring-no-properties text) text)))
      (when confirm
        (emacsvox-aural-submit-actions
         :module 'sql :occasion 'state-change
         :facts '(:role command-input :command-interaction-kind repl
                  :events (command-submitted) :command-operation submit
                  :command-input-origin current)
         :compatibility-actions
         (list (emacsvox-aural-compatibility-icon 'select-object)
               (emacsvox-aural-compatibility-icon 'mark-object 'after)))))))

(advice-add 'sql-send-string :around #'emacsvox-sql--send)

(defun emacsvox-sql--send-and-next (original)
  "Read the actual destination after ORIGINAL sends a line."
  (let ((buffer (current-buffer)) (start (point)))
    (prog1 (funcall original)
      (when (ems-interactive-p 'sql-send-line-and-next)
        (cond
         ((not (eq buffer (current-buffer)))
          (emacsvox-speak--destination 'open-object))
         ((/= start (point)) (emacsvox--present-code-line 'sql 'select-object)))))))

(advice-add 'sql-send-line-and-next :around #'emacsvox-sql--send-and-next)

(provide 'emacsvox-sql)

;;; emacsvox-sql.el ends here

;;; emacsvox-compile.el --- Speech enable compile -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox compile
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

;; This module makes compiling code from inside Emacs speech friendly.
;;; Code:

;;  Required modules: 
(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-aural-provider-workflows)
(require 'emacsvox-aural-submission)

(declare-function compilation-buffer-p "compile")
(declare-function emacsvox-rg--empty-search-p "emacsvox-rg")
(declare-function emacsvox-speak--present-physical-line "emacsvox-speak")
(declare-function emacsvox-speak--present-source-line "emacsvox-speak")
(defvar compilation-exit-message-function)
(defvar emacsvox--message-presenter)
(defvar emacsvox-last-message)
(defvar ems--message-filter)

(defmacro emacsvox-compile--define-interactive-after-advice
    (targets docstring &rest body)
  "Define native interactive after advice for compile TARGETS.
DOCSTRING and BODY define the feedback function for each command."
  (declare (indent 2) (debug (sexp stringp body)))
  `(progn
     ,@(mapcar
        (lambda (target)
          (let ((function
                 (intern (format "emacsvox--advice-%s-after" target))))
            `(progn
               (defun ,function (&rest _)
                 ,docstring
                 (when (ems-interactive-p ',target)
                   ,@body))
               (advice-add
                ',target :after #',function '((name . emacsvox))))))
        targets)))

;;;  Personalities  
(voice-setup-add-map
 '(
   (compilation-line-number voice-smoothen)
   (compilation-column-number voice-smoothen)
   (compilation-info voice-lighten)
   (compilation-error voice-animate-extra)
   (compilation-warning voice-animate)
   (compilation-mode-line-exit voice-animate)
   (compilation-mode-line-fail voice-brighten)
   (compilation-mode-line-run voice-annotate)))

;;;   functions

(defun emacsvox-compilation-speak-error ()
  "Speech feedback about the compilation error. "
  (interactive)
  (let ((tts-stop-immediately nil)
        (emacsvox-aural-submission-module 'compile)
        (emacsvox-aural-submission-occasion 'inspection)
        (emacsvox-show-point t))
    (emacsvox-speak--present-physical-line)))

;;;   advice  interactive commands

(defun emacsvox-compile--next-error-kind (command)
  "Return the kind of error navigation requested by COMMAND."
  (cond ((memq command '(next-error-no-select previous-error-no-select
                         next-error-this-buffer-no-select
                         previous-error-this-buffer-no-select
                         compilation-display-error))
         'preview)
        ((memq command '(next-error previous-error first-error
                         goto-next-locus next-match))
         'jump)))

(defun emacsvox-compile--take-next-error ()
  "Consume an interactive Next Error command and return its kind."
  (let* ((command ems--interactive-fn-name)
         (kind (emacsvox-compile--next-error-kind command)))
    (and kind (ems-interactive-p command) kind)))

(defun emacsvox-compile--present-next-error ()
  "Read the destination before a preview restores the original window."
  (when-let* ((kind (emacsvox-compile--take-next-error)))
    ;; `next-error' restores the calling buffer even when it selects a
    ;; window displaying a different buffer.
    (with-current-buffer (window-buffer)
      (emacsvox-speak--present-source-line
       (if (and (fboundp 'compilation-buffer-p)
                (buffer-live-p next-error-last-buffer)
                (compilation-buffer-p next-error-last-buffer))
           'compile
         (or emacsvox-aural-module 'core))
       (eq kind 'preview)))))

(defun emacsvox--advice-next-error-around (original &rest arguments)
  "Present the destination unless the backend already handled the command."
  (let* ((requested (emacsvox-compile--next-error-kind ems--interactive-fn-name))
         (outer (bound-and-true-p emacsvox--message-presenter))
         (emacsvox--message-presenter
          (lambda (args result)
            ;; A backend can report a miss and return normally.  Emacs
            ;; still prints a locus message that would interrupt it.
            (or (and requested (null ems--interactive-fn-name)
                     (equal (car args) "%s locus from %s"))
                (and outer (funcall outer args result))))))
    (prog1 (apply original arguments)
      (emacsvox-compile--present-next-error))))

(advice-add 'next-error :around #'emacsvox--advice-next-error-around
            '((name . emacsvox)))

(emacsvox-compile--define-interactive-after-advice
    (compilation-next-file compilation-previous-file compilation-next-error-function
     compile-goto-error compile-mouse-goto-error)
    "Speak the line containing the compilation error."
  (emacsvox-speak--present-source-line 'compile))

(emacsvox-compile--define-interactive-after-advice
    (compilation-next-error compilation-previous-error)
    "Speak the selected compilation error."
  (emacsvox-speak--present-source-line 'compile t))

;;; Compilation status

(defun emacsvox-compile--spoken-status (text)
  "Return the speakable part of TEXT when message feedback is enabled."
  (when (and emacsvox-speak-messages (not inhibit-message))
    (let ((copy (string-trim (emacsvox-aural--feedback-copy text t))))
      (unless (or (string-empty-p copy)
                  (and (bound-and-true-p ems--message-filter)
                       (string-match-p ems--message-filter copy)))
        copy))))

(defun emacsvox-compile--report (text event &optional search)
  "Present TEXT and its EVENT for a compilation or the SEARCH module."
  ;; A delivery error in a process hook must not interrupt process setup
  ;; or prevent the remaining finish hooks from running.
  (condition-case err
      (let* ((spoken (emacsvox-compile--spoken-status text))
             (icon (pcase event
                     ('operation-started 'progress)
                     ('operation-completed 'task-done)
                     ('activity-ended 'close-object)
                     (_ 'warn-user)))
             (facts (append (unless search '(:role code-operation :code-operation-kind compile))
                            (list :events (list event))))
             (args (list :module (or search 'compile) :facts facts
                         :compatibility-actions
                         (list (emacsvox-aural-compatibility-icon icon)))))
        (if (eq event 'operation-started)
            (if spoken
                (progn
                  (setq emacsvox-last-message (emacsvox-aural--replay-copy spoken))
                  (apply #'emacsvox-aural-submit spoken :occasion 'state-change :lane 'main args))
              (apply #'emacsvox-aural-submit-actions :occasion 'state-change :lane 'main args))
          (apply #'emacsvox-aural-submit-notification spoken :dont-log t args)))
    (error
     (emacsvox-aural-diagnostic-log-event
      'compilation-feedback-error :outcome event :condition (car err)))))

(defun emacsvox-compile--started (process)
  "Confirm an interactive launch once the process has started."
  (let ((command ems--interactive-fn-name))
    ;; Project calls Compile interactively.  Projectile and Rust call it
    ;; as a function, so the initiating command still owns the feedback.
    (when (and (memq command
                     '(compile recompile rst-compile
                       projectile-configure-project projectile-compile-project
                       projectile-test-project projectile-run-project
                       projectile-install-project projectile-package-project
                       projectile-configure-subproject projectile-compile-subproject
                       projectile-test-subproject projectile-run-subproject
                       projectile-install-subproject projectile-package-subproject
                       projectile-run-test-at-point
                       rust-compile rust-compile-release rust-test rust-check
                       rust-run rust-run-release rust-run-clippy))
               (processp process) (process-live-p process)
               (ems-interactive-p command))
      (emacsvox-compile--report
       (let ((emacsvox-speak-messages nil)) (message "Launched compilation"))
       'operation-started))))

(add-hook 'compilation-start-hook #'emacsvox-compile--started)

(defun emacsvox-compile--exit-around (original status code message)
  "Present the result formatted by ORIGINAL once, using STATUS and CODE."
  (let* ((buffer (current-buffer))
         (prefix (format "%s " mode-name))
         (search (cond ((derived-mode-p 'rg-mode) 'rg)
                       ((derived-mode-p 'grep-mode) 'grep)))
         ;; Ripgrep emits a JSON summary even with no matches.  This
         ;; changes the buffer and defeats rg's usual empty-output test.
         (empty-rg (and (eq search 'rg) (eq status 'exit) (= code 1)
                        (fboundp 'emacsvox-rg--empty-search-p)
                        (emacsvox-rg--empty-search-p)))
         (event (cond
                 ((eq status 'signal) 'activity-ended)
                 ((and (eq status 'exit)
                       (or (zerop code) empty-rg
                           (and (eq search 'grep) (= code 1) (not (buffer-modified-p))
                                (eq compilation-exit-message-function 'grep-exit-message))))
                  'operation-completed)
                 (t 'operation-failed)))
         ;; The exit formatter may supply a match count or a more specific
         ;; result.  Leave subsequent messages from finish hooks alone.
         (emacsvox--message-presenter
          (lambda (args text)
            (when (and (eq buffer (current-buffer)) (equal (car args) "%s")
                       (stringp text) (string-prefix-p prefix text))
              (setq emacsvox--message-presenter nil)
              (emacsvox-compile--report
               (if empty-rg (concat prefix "finished with no matches found") text)
               event search)
              t))))
    (funcall original status code message)))

(advice-add 'compilation-handle-exit :around #'emacsvox-compile--exit-around
            '((name . emacsvox)))

(provide 'emacsvox-compile)

;;; emacsvox-compile.el ends here

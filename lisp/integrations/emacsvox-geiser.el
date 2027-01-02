;;; emacsvox-geiser.el --- Speech-enable GEISER  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2007, 2011, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop geiser (Scheme IDE)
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
;; geiser.el --- GNU Emacs and Scheme talk to each other
;; This module speech-enables all interactive aspects of geiser,
;; including the geiser->scheme REPL.
;; This is used by racket-mode for racket interaction,
;; And also for interacting with Guile.

;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-advice-editing)

(declare-function emacsvox--protect-source-copy "emacsvox-advice-completion")
(declare-function comint-bol "comint")

;;;  Map Faces:

(voice-setup-add-map
 '(
   (geiser-font-lock-autodoc-current-arg  voice-bolden)
   (geiser-font-lock-autodoc-identifier voice-animate)
   (geiser-font-lock-doc-button voice-bolden-extra)
   (geiser-font-lock-doc-link voice-bolden)
   (geiser-font-lock-doc-title voice-smoothen)
   (geiser-font-lock-error-link voice-annotate)
   (geiser-font-lock-image-button voice-bolden-medium)
   (geiser-font-lock-repl-input voice-lighten)
   (geiser-font-lock-repl-prompt voice-lighten)
   (geiser-font-lock-xref-header voice-smoothen)
   (geiser-font-lock-xref-link voice-bolden)))

;;;  Interactive Commands:

(defvar emacsvox-geiser--advice nil
  "Current Geiser targets and their native advice functions.")
(setq emacsvox-geiser--advice nil)

(defun emacsvox-geiser--register-after-group (targets feedback)
  "Define and register after advice for TARGETS using FEEDBACK."
  (dolist (target targets)
    (let ((advice-function
           (intern (format "emacsvox--advice-%s-after" target))))
      (eval
       `(defun ,advice-function (&rest _)
          ,(format "Provide speech feedback after `%s'." target)
          (when (ems-interactive-p ',target)
            (,feedback))))
      (push (list target :after advice-function)
            emacsvox-geiser--advice))))

(defun emacsvox-geiser--mode-line-feedback ()
  "Speak the mode line after changing Geiser context."
  (emacsvox-speak-mode-line)
  (emacsvox-icon 'open-object))

(emacsvox-geiser--register-after-group
 '(geiser run-geiser geiser-repl--switch-to-repl
   geiser-mode-switch-to-repl geiser-doc-switch-to-repl
   geiser-mode-switch-to-repl-and-enter geiser-show-logs)
 #'emacsvox-geiser--mode-line-feedback)

(defun emacsvox-geiser--task-feedback ()
  "Speak the current line after completing a Geiser task."
  (emacsvox-speak-line)
  (emacsvox-icon 'task-done))

(emacsvox-geiser--register-after-group
 '(geiser-compile-current-buffer geiser-compile-definition
   geiser-compile-definition-and-go geiser-compile-file geiser-eval-buffer
   geiser-eval-buffer-and-go geiser-eval-definition
   geiser-eval-definition-and-go geiser-eval-last-sexp geiser-eval-region
   geiser-eval-region-and-go geiser-expand-definition
   geiser-expand-last-sexp geiser-expand-region geiser-load-current-buffer
   geiser-load-file geiser-log-clear geiser-repl-clear-buffer
   geiser-squarify geiser-pop-symbol-stack geiser-insert-lambda)
 #'emacsvox-geiser--task-feedback)

(defun emacsvox-geiser--open-feedback ()
  "Speak the line after opening a Geiser definition or document."
  (emacsvox-speak-line)
  (emacsvox-icon 'open-object))

(emacsvox-geiser--register-after-group
 '(geiser-doc-edit-symbol-at-point geiser-edit-symbol-at-point
   geiser-doc-symbol-at-point geiser-doc-refresh
   geiser-doc-previous-section geiser-doc-previous
   geiser-doc-next-section geiser-doc-next geiser-doc-module
   geiser-doc-look-up-manual geiser-edit--open-next geiser-edit-module
   geiser-edit-module-at-point geiser-edit-symbol)
 #'emacsvox-geiser--open-feedback)

(dolist (group '((select-object geiser-repl--bol geiser-repl--newline-and-indent)
                 (large-movement geiser-repl-previous-prompt geiser-repl-next-prompt
                                 geiser-repl--previous-error)))
  (dolist (target (cdr group))
    (push (list target :around
                (apply-partially #'emacsvox--code-movement-around
                                 'geiser target (car group) 'before))
          emacsvox-geiser--advice)))

(declare-function geiser-repl--last-prompt-end "geiser-repl")

(defun emacsvox-geiser--tab (original &rest arguments)
  "Report error movement before the prompt and completion or indentation after it."
  (cond
   ((not (eq ems--interactive-fn-name 'geiser-repl-tab-dwim))
    (apply original arguments))
   ((< (point) (geiser-repl--last-prompt-end))
    (apply #'emacsvox--code-movement-around
           'geiser 'geiser-repl-tab-dwim 'large-movement 'before original arguments))
   (t
    ;; The command delegates to completion-at-point before trying indentation.
    (let ((ems--interactive-fn-name 'completion-at-point)
          (indent (current-indentation)) (source (current-buffer)))
      (prog1 (apply original arguments)
        (when (and (eq source (current-buffer)) (/= indent (current-indentation)))
          (emacsvox-aural-submit
           (format "Column %d" (current-column)) :module 'geiser :occasion 'state-change
           :compatibility-actions (list (emacsvox-aural-compatibility-icon 'fill-object)))))))))

(push '(geiser-repl-tab-dwim :around emacsvox-geiser--tab) emacsvox-geiser--advice)

(defun emacsvox-geiser--movement-feedback ()
  "Speak after a large Geiser movement."
  (emacsvox-icon 'large-movement)
  (emacsvox-speak-line))

(emacsvox-geiser--register-after-group
 '(geiser-xref-callees geiser-xref-callers geiser-xref-generic-methods)
 #'emacsvox-geiser--movement-feedback)

(defvar comint-last-input-start)
(defvar comint-last-input-end)

(defun emacsvox-geiser--input-end ()
  "Return the accessible end of the last command in this interpreter."
  (when (and (markerp comint-last-input-end)
             (eq (marker-buffer comint-last-input-end) (current-buffer))
             (<= (point-min) comint-last-input-end (point-max)))
    (marker-position comint-last-input-end)))

(defun emacsvox-geiser--import (original &rest arguments)
  "Confirm an interactive import only when the interpreter accepts input.
Geiser switches to the REPL before calling ORIGINAL.  Both positions
must come from that buffer, even if the command started in source."
  (if (not (ems-interactive-p 'geiser-repl-import-module))
      (apply original arguments)
    (let ((before (emacsvox-geiser--input-end)))
      (prog1 (apply original arguments)
        (when-let* ((end (emacsvox-geiser--input-end))
                    ((not (equal end before)))
                    ((<= (point-min) comint-last-input-start end)))
          (emacsvox-aural-submit
           (emacsvox-aural-source-substring comint-last-input-start end)
           :module 'geiser :occasion 'state-change
           :compatibility-actions (list (emacsvox-aural-compatibility-icon 'task-done))))))))

(push '(geiser-repl--send :around emacsvox-geiser--import)
      emacsvox-geiser--advice)

(defun emacsvox-geiser--exit (original &rest arguments)
  "Cue an exit only after sending the command or signalling the process."
  (let* ((process (get-buffer-process (current-buffer)))
         (before (emacsvox-geiser--input-end))
         (result (apply original arguments)))
    (when (and (ems-interactive-p 'geiser-repl-exit) process
               (or (eq result process) (not (process-live-p process))
                   (not (equal before (emacsvox-geiser--input-end)))))
      (emacsvox-icon 'close-object))
    result))

(push '(geiser-repl-exit :around emacsvox-geiser--exit) emacsvox-geiser--advice)

(defun emacsvox-geiser--grab-input (original &rest arguments)
  "Restore speech marks on a matching copy of a previous Comint field."
  (let ((start (point-max))
        (text (save-excursion
                (let ((field (comint-bol)))
                  (emacsvox-aural-source-substring
                   (field-beginning field) (field-end field))))))
    (prog1 (apply original arguments)
      (emacsvox--protect-source-copy text start (point-max)))))

(push '(geiser-repl--grab-input :around emacsvox-geiser--grab-input)
      emacsvox-geiser--advice)

(defun emacsvox-geiser--return (target original &rest arguments)
  "Distinguish a submission by TARGET from recall, indentation and navigation."
  (if (not (ems-interactive-p target))
      (apply original arguments)
    (let ((buffer (current-buffer)) (position (point))
          (before (emacsvox-geiser--input-end)))
      (prog1 (apply original arguments)
        (cond
         ((not (eq buffer (current-buffer)))
          (emacsvox--present-code-line 'geiser 'large-movement))
         ((not (equal before (emacsvox-geiser--input-end)))
          (emacsvox-icon 'close-object))
         ((/= position (point))
          (emacsvox--present-code-line 'geiser 'select-object)))))))

(dolist (target '(geiser-repl-maybe-send geiser-repl--maybe-send))
  (push (list target :around (apply-partially #'emacsvox-geiser--return target))
        emacsvox-geiser--advice))

(defun emacsvox--advice-geiser-repl--doc-module-after (&rest _)
  "speak."
  (when (ems-interactive-p 'geiser-repl--doc-module)
    (with-current-buffer (window-buffer (selected-window))
      (emacsvox-icon 'open-object) (emacsvox-speak-buffer))))

(push '(geiser-repl--doc-module :after
        emacsvox--advice-geiser-repl--doc-module-after)
      emacsvox-geiser--advice)

(defun emacsvox-geiser--install-advice ()
  "Install advice for the Geiser features loaded so far."
  (dolist (entry emacsvox-geiser--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target where function '((name . emacsvox)))))))

(dolist (feature '(geiser geiser-compile geiser-doc geiser-edit geiser-mode
                   geiser-repl geiser-xref))
  (eval `(with-eval-after-load ',feature
           (emacsvox-geiser--install-advice))))

(provide 'emacsvox-geiser)

;;; emacsvox-geiser.el ends here

;;; emacsvox-ess.el --- Speech-enable ESS -*- lexical-binding: t; -*- 

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop Statistics, R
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
;; ESS == Emacs Speaks Statistics
;; This module makes ESS speak.
;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-advice-editing)

(declare-function emacsvox--marked-lines-after "emacsvox-advice")
(declare-function emacsvox--restriction-around "emacsvox-advice")
(declare-function emacsvox-post-self-insert-hook "emacsvox-speak-characters")
(declare-function emacsvox-advice-completion--in-region "emacsvox-advice-completion")
(declare-function emacsvox-speak--echo-result "emacsvox-speak-status")
(declare-function emacsvox-speak--destination "emacsvox-speak-status")
(declare-function emacsvox-speak--remember-name "emacsvox-speak-status")
(declare-function emacsvox--protect-symbol-copies "emacsvox-advice-completion")
(defvar emacsvox--quiet-progress-text)
(defvar emacsvox--message-presenter)
(defvar emacsvox-last-message)
(defvar ess-language)

;;;  Editing

(defvar emacsvox-ess--advice nil
  "Current ESS targets and their native advice functions.")
(setq emacsvox-ess--advice nil)

(defun emacsvox-ess--indent-line (original &rest args)
  "Read the line only when ORIGINAL with ARGS changes its indentation.
Leave an unchanged line to completion when Tab tries both operations."
  (let ((indent (current-indentation)) (start (point)))
    (prog1 (apply original args)
      (when (and (or (/= indent (current-indentation))
                     (and (eq ems--interactive-fn-name 'ess-indent-command)
                          (/= start (point))))
                 (or (ems-interactive-p 'ess-indent-command)
                     (ems-interactive-p 'ess-indent-or-complete)))
        (emacsvox-speak-line)))))

(push '(ess-indent-command :around emacsvox-ess--indent-line) emacsvox-ess--advice)

(defun emacsvox--advice-ess-smart-underscore-around
    (original &rest args)
  "Echo the operator or literal key inserted by ORIGINAL with ARGS.
ESS can remove surrounding spaces or replace an operator with one key.
Other languages delegate to the usual self insertion hook."
  (if (not (and (or (ems-interactive-p 'ess-insert-assign)
                    (ems-interactive-p 'ess-smart-underscore))
                (equal ess-language "S")))
      (apply original args)
    (let* ((source (current-buffer)) start finish
           (observe (lambda (beg end _old)
                      (when (eq source (current-buffer))
                        (setq start beg finish end)))))
      (prog1 (let ((after-change-functions (cons observe after-change-functions)))
               (apply original args))
        (when (and start (eq source (current-buffer)) (= finish (point))
                   (< start finish))
          (cond
           ((= finish (1+ start))
            (let ((last-command-event (char-before))) (emacsvox-post-self-insert-hook)))
           (emacsvox-character-echo
            (tts-speak (emacsvox-aural-source-substring start finish)))))))))

(dolist (target '(ess-insert-assign ess-smart-underscore))
  (push (list target :around #'emacsvox--advice-ess-smart-underscore-around)
        emacsvox-ess--advice))

;;;  Structure commands 

(defun emacsvox-ess--register-after-group (targets feedback)
  "Define and register after advice for TARGETS using FEEDBACK."
  (dolist (target targets)
    (let ((advice-function
           (intern (format "emacsvox--advice-%s-after" target))))
      (eval
       `(defun ,advice-function (&rest _)
          ,(format "Provide speech feedback after `%s'." target)
          (when (ems-interactive-p ',target)
            (,feedback))))
      (push (list target :after advice-function) emacsvox-ess--advice))))

(dolist (target '(ess-goto-beginning-of-function-or-para
                  ess-goto-end-of-function-or-para
                  ess-beginning-of-function ess-end-of-function))
  (push (list target :around
              (apply-partially #'emacsvox--code-movement-around
                               'ess target 'large-movement 'before))
        emacsvox-ess--advice))

(defun emacsvox--advice-ess-mark-function-after (&rest _)
  "Count the lines ESS selected in a function or paragraph."
  (emacsvox--marked-lines-after 'ess-mark-function-or-para "block")
  (emacsvox--marked-lines-after 'ess-mark-function "block"))

(dolist (target '(ess-mark-function-or-para ess-mark-function))
  (push (list target :after #'emacsvox--advice-ess-mark-function-after)
        emacsvox-ess--advice))

(defun emacsvox-ess--narrow (original &rest args)
  "Describe the bounds left by ORIGINAL with ARGS."
  (emacsvox--restriction-around 'ess-narrow-to-defun-or-para original args))

(push '(ess-narrow-to-defun-or-para :around emacsvox-ess--narrow)
      emacsvox-ess--advice)

(defun emacsvox-ess--indent (target original &rest args)
  "Follow TARGET through line, block or completion work in ORIGINAL with ARGS."
  (cond
   ((not (eq ems--interactive-fn-name target)) (apply original args))
   ((and (eq target 'ess-indent-or-complete) (not (use-region-p)))
    (emacsvox-advice-completion--in-region target original args))
   (t
    (let* ((tick (buffer-chars-modified-tick))
           (emacsvox--quiet-progress-text "Indenting region...")
           (outer emacsvox--message-presenter)
           (emacsvox--message-presenter
            (lambda (arguments result)
              (or (and outer (funcall outer arguments result))
                  (equal result "Indenting region...done")))))
      (prog1 (apply original args)
        (when (and (ems-interactive-p target) (/= tick (buffer-chars-modified-tick)))
          (emacsvox-speak--echo-result
           'ess (if (eq target 'ess-indent-exp) "Indented current expression"
                  "Indented region")
           '(:role code-construct :events (object-changed)
             :syntax-role indentation :code-edit-kind indent-region)
           'edit 'fill-object)))))))

(dolist (target '(ess-indent-exp ess-indent-or-complete))
  (push (list target :around (apply-partially #'emacsvox-ess--indent target))
        emacsvox-ess--advice))

;;;  Evaluators

(defun emacsvox-ess--evaluation-feedback ()
  "Confirm evaluation of ESS code."
  (emacsvox-icon 'select-object))

(emacsvox-ess--register-after-group
 '(ess-eval-function ess-eval-buffer ess-eval-line ess-eval-paragraph ess-eval-region
   ess-eval-buffer-from-beg-to-here ess-eval-buffer-from-here-to-end
   ess-eval-function-or-paragraph ess-eval-region-or-function-or-paragraph)
 #'emacsvox-ess--evaluation-feedback)

(defconst emacsvox-ess--switches
  '(ess-switch-to-ESS ess-switch-to-end-of-ESS ess-switch-to-inferior-or-script-buffer)
  "Commands that change buffers without evaluating code.")

(defun emacsvox-ess--follow (target original &rest args)
  "Follow TARGET to the source line or interpreter reached by ORIGINAL with ARGS."
  (if (not (ems-interactive-p target))
      (apply original args)
    (let ((source (current-buffer)) (window (selected-window))
          (start (point)) (previous (bound-and-true-p emacsvox-last-message)))
      (prog1 (apply original args)
        (cond
         ((or (not (eq source (current-buffer))) (not (eq window (selected-window))))
          (emacsvox-speak--destination 'select-object))
         ((/= start (point))
          ;; Keep the evaluation result ahead of the new line on a shared speaker.
          (let* ((reported (not (eq previous (bound-and-true-p emacsvox-last-message))))
                 (emacsvox-aural-submission-delivery-policy (when reported 'ordered))
                 (emacsvox-aural-submission-interruption-policy (when reported 'none)))
            (emacsvox--present-code-line 'ess 'select-object 'before)))
         ((not (memq target emacsvox-ess--switches))
          (emacsvox-ess--evaluation-feedback)))))))

(dolist (target (append emacsvox-ess--switches
                        '(ess-eval-function-and-go ess-eval-buffer-and-go
                          ess-eval-line-and-go ess-eval-paragraph-and-go
                          ess-eval-region-and-go ess-eval-paragraph-and-step
                          ess-eval-line-and-step ess-eval-function-or-paragraph-and-step
                          ess-eval-line-visibly-and-step ess-eval-line-invisibly-and-step
                          ess-eval-region-or-function-or-paragraph-and-step
                          ess-eval-region-or-line-and-step
                          ess-eval-region-or-line-visibly-and-step)))
  (push (list target :around (apply-partially #'emacsvox-ess--follow target))
        emacsvox-ess--advice))

;;;  Switchers

(defun emacsvox-ess--topic (object)
  "Keep marks on OBJECT from the symbol at point or its enclosing call."
  (let ((range (bounds-of-thing-at-point 'symbol)))
    (unless (and range (equal object (buffer-substring-no-properties
                                      (car range) (cdr range))))
      (setq range (ignore-errors
                    (save-excursion
                      (backward-up-list)
                      (bounds-of-thing-at-point 'symbol)))))
    (if range (emacsvox--protect-choice-text object (car range) (cdr range))
      object)))

(defun emacsvox-ess--protect-help (topic buffer)
  "Protect copies of TOPIC in BUFFER before ESS can quote a failed lookup."
  (with-current-buffer buffer
    (emacsvox--protect-symbol-copies topic (point-min) (point-max))
    (let ((suffix (concat "(" topic ")*")))
      (when (and (emacsvox-aural--marked-string-p topic)
                 (string-suffix-p suffix (buffer-name)))
        (emacsvox-speak--remember-name
         (concat (string-remove-suffix suffix (buffer-name)) suffix))))))

(defun emacsvox-ess--help (original object &rest args)
  "Follow the Help window returned by ORIGINAL for OBJECT with ARGS.
ESS returns nil after discarding an error page."
  (if (not (or (ems-interactive-p 'ess-display-help-on-object)
               (ems-interactive-p 'ess-help)))
      (apply original object args)
    (let ((topic (emacsvox-ess--topic object))
          (check (symbol-function 'ess--help-kill-bogus-buffer-maybe)))
      (cl-letf (((symbol-function 'ess--help-kill-bogus-buffer-maybe)
                 (lambda (buffer)
                   (emacsvox-ess--protect-help topic buffer)
                   (funcall check buffer))))
        (let ((result (apply original object args)))
          (when-let* ((window (cond ((window-live-p result) result)
                                    ((buffer-live-p result) (get-buffer-window result t)))))
            (if (eq window (selected-window))
                (emacsvox-speak--destination 'help)
              (emacsvox-speak--echo-result
               'ess "Displayed help in other window." nil 'navigation 'help)))
          result)))))

(push '(ess-display-help-on-object :around emacsvox-ess--help)
      emacsvox-ess--advice)

(defconst emacsvox-ess--removed-targets
  '(ess-electric-brace ess-eval-chunk ess-eval-chunk-and-go
    ess-switch-to-ess)
  "Obsolete ESS commands removed or renamed in current releases.")

(defun emacsvox-ess--install-advice ()
  "Install native advice for currently loaded ESS features."
  (dolist (entry emacsvox-ess--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target where function '((name . emacsvox)))))))

(dolist (feature '(ess-site ess-mode ess-inf ess-help))
  (eval
   `(with-eval-after-load ',feature
      (emacsvox-ess--install-advice))))

;;;  set up programming mode:

(add-hook 'ess-mode-hook 'emacsvox-setup-programming-mode)

(provide 'emacsvox-ess)

;;; emacsvox-ess.el ends here

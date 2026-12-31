;;; emacsvox-rpm-spec.el --- Speech enable rpm spec -*- lexical-binding: t; -*-

;; Copyright (c) 1995 -- 2024, T. V. Raman
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, rpm-spec streaming media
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
;; speech-enable rpm-spec-mode --part of Emacs 21 on RH 7.3
;;; Code:

;;; Dependencies and declarations:

(require 'emacsvox-preamble)
(require 'emacsvox-advice-editing)
(require 'emacsvox-advice-messages)
(require 'emacsvox-advice-search)

(defvar compilation-start-hook)
(declare-function emacsvox-speak--echo-result "emacsvox-speak-status")

;;;  Advice insertion commands:

(defvar emacsvox-rpm-spec-insertion-commands
  '(rpm-insert-file 
    rpm-insert-config 
    rpm-insert-doc 
    rpm-insert-ghost 
    rpm-insert-dir 
    rpm-insert-docdir 
    rpm-insert 
    rpm-insert-n
    rpm-insert-group
    rpm-insert-tag
    rpm-insert-packager)
  "List of rpm-spec insertion commands to speech-enable.")

(defvar emacsvox-rpm-spec--advice nil
  "Current rpm-spec targets and their native advice functions.")
(setq emacsvox-rpm-spec--advice nil)

(defun emacsvox-rpm-spec--register-after-group (targets feedback)
  "Define and register after advice for TARGETS using FEEDBACK."
  (dolist (target targets)
    (let ((advice-function
           (intern (format "emacsvox--advice-%s-after" target))))
      (eval
       `(defun ,advice-function (&rest _)
          ,(format "Provide speech feedback after `%s'." target)
          (when (ems-interactive-p ',target)
            (,feedback ',target))))
      (push (list target :after advice-function)
            emacsvox-rpm-spec--advice))))

(defun emacsvox-rpm-spec--tag-value (original &rest args)
  "Keep speech marks on the tag or option read by ORIGINAL with ARGS."
  (let ((emacsvox-replace--value-depth (1+ (minibuffer-depth))))
    (apply original args)))

(push '(rpm-change :around emacsvox-rpm-spec--tag-value) emacsvox-rpm-spec--advice)

(defun emacsvox-rpm-spec--option (target option original &rest args)
  "Confirm a change to OPTION by TARGET through ORIGINAL with ARGS."
  (let* ((report (and (ems-interactive-p target) (boundp option)))
         (before (and report (symbol-value option))))
    (prog1 (apply #'emacsvox-rpm-spec--tag-value original args)
      (when (and report (not (equal before (symbol-value option))))
        (emacsvox-icon 'modified-object)))))

(pcase-dolist (`(,target . ,option)
               '((rpm-change-buildroot-option . rpm-spec-buildroot)
                 (rpm-change-target-option . rpm-spec-target)
                 (rpm-change-timecheck-option . rpm-spec-timecheck)))
  (push (list target :around (apply-partially #'emacsvox-rpm-spec--option target option))
        emacsvox-rpm-spec--advice))

(defun emacsvox-rpm-spec--completed-value (original &rest args)
  "Keep the speech marks on the value completed by ORIGINAL with ARGS."
  ;; Change Group uses the original match again after completion.
  (save-match-data
    (emacsvox-replace--read-template
     (lambda () (emacsvox-replace--mark-template (apply original args))))))

(push '(rpm-completing-read :around emacsvox-rpm-spec--completed-value)
      emacsvox-rpm-spec--advice)

(defvar emacsvox-rpm-spec--editing-entry nil
  "Non-nil while an outer command will report the resulting entry.")

(defun emacsvox-rpm-spec--insert (target original &rest args)
  "Report an entry inserted or replaced by TARGET through ORIGINAL with ARGS."
  (if (or emacsvox-rpm-spec--editing-entry (not (ems-interactive-p target)))
      (apply original args)
    (let* ((emacsvox-rpm-spec--editing-entry t)
           (tag (eq target 'rpm-insert-tag))
           (tick (buffer-chars-modified-tick))
           ;; Accepting the old value also deletes and reinserts the tag.
           (before (and (or (and tag current-prefix-arg)
                            (memq target '(rpm-change-tag rpm-change-packager
                                           rpm-change-group)))
                        (buffer-hash))))
      (prog1 (if tag (apply #'emacsvox-rpm-spec--tag-value original args)
               (apply original args))
        (when (and (/= tick (buffer-chars-modified-tick))
                   (or (not before) (not (equal before (buffer-hash)))))
          (emacsvox-speak--echo-result
           'rpm-spec
           (if before "Changed tag entry"
             (format "Inserted %s entry" (car (last (split-string (symbol-name target) "-")))))
           '(:role code-construct :events (object-changed)) 'edit 'modified-object))))))

(dolist (target (append emacsvox-rpm-spec-insertion-commands
                        '(rpm-change-tag rpm-change-packager rpm-change-group)))
  (push (list target :around (apply-partially #'emacsvox-rpm-spec--insert target))
        emacsvox-rpm-spec--advice))

;;;  Advice navigation 
(defvar emacsvox-rpm-spec-navigation-commands
  '(rpm-backward-section rpm-beginning-of-section 
                         rpm-forward-section 
                         rpm-end-of-section 
                         rpm-goto-section)
  "Navigation commands in rpm-spec to speech-enable.")

(dolist (target emacsvox-rpm-spec-navigation-commands)
  (push (list target :around
              (apply-partially #'emacsvox--code-movement-around
                               'rpm-spec target 'large-movement 'before))
        emacsvox-rpm-spec--advice))

;;;  Advice build commands 

(defvar emacsvox-rpm-spec-build-commands
  '(rpm-build-prepare rpm-list-check rpm-build-compile
    rpm-build-install rpm-build-binary rpm-build-source rpm-build-all)
  "Build commands from rpm-spec that are speech-enabled.")

(defun emacsvox-rpm-spec--build (target original &rest args)
  "Confirm TARGET when ORIGINAL with ARGS starts an RPM process.
Several commands return normally after refusing a short circuit build."
  (if (not (eq target ems--interactive-fn-name))
      (apply original args)
    (let* ((started
            (lambda (process)
              (when (and (derived-mode-p 'rpmbuild-mode)
                         (processp process) (process-live-p process)
                         (ems-interactive-p target))
                (emacsvox--report-process-start
                 (format "Launched build %s"
                         (car (last (split-string (symbol-name target) "-"))))
                 'compile '(:role code-operation :code-operation-kind compile)))))
           (compilation-start-hook (cons started compilation-start-hook)))
      (apply original args))))

(dolist (target emacsvox-rpm-spec-build-commands)
  (push (list target :around (apply-partially #'emacsvox-rpm-spec--build target))
        emacsvox-rpm-spec--advice))

;;;  advice toggles 
(defvar emacsvox-rpm-spec-toggle-commands
  '(rpm-toggle-short-circuit 
    rpm-toggle-rmsource 
    rpm-toggle-clean 
    rpm-toggle-nobuild
    rpm-toggle-quiet
    rpm-toggle-nodeps
    rpm-toggle-sign-gpg 
    rpm-toggle-add-attr)
  "Toggle commands from rpm-spec that are speech-enabled.")

(defun emacsvox-rpm-spec--toggle-feedback (target)
  "Play the state of the RPM option toggled by TARGET."
  (let ((switch
         (intern
          (replace-regexp-in-string
           "toggle" "spec" (symbol-name target)))))
    (emacsvox-icon
     (if (and (boundp switch) (symbol-value switch)) 'on 'off))))

(emacsvox-rpm-spec--register-after-group
 emacsvox-rpm-spec-toggle-commands
 #'emacsvox-rpm-spec--toggle-feedback)

(defun emacsvox-rpm-spec--install-advice ()
  "Install native advice after rpm-spec-mode loads."
  (dolist (entry emacsvox-rpm-spec--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target where function '((name . emacsvox)))))))

(with-eval-after-load 'rpm-spec-mode
  (emacsvox-rpm-spec--install-advice))

;;;  voice locking 

(voice-setup-add-map
 '(
   (rpm-spec-macro-face voice-bolden)
   (rpm-spec-tag-face voice-smoothen)
   (rpm-spec-package-face voice-animate)
   (rpm-spec-dir-face voice-lighten)
   (rpm-spec-doc-face voice-smoothen-extra)
   (rpm-spec-ghost-face voice-smoothen-medium)
   ))

(provide 'emacsvox-rpm-spec)

;;; emacsvox-rpm-spec.el ends here

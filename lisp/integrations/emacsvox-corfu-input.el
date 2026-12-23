;;; emacsvox-corfu-input.el --- Corfu for temporary editable input  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Bart Bunting
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Bart Bunting <bart@ursys.com.au>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, Audio Desktop, completion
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

;; A buffer can become editable after global Corfu has skipped it.
;; Activate the configured interface for an explicit lookup, keep popup
;; keys local and release only the settings installed for that input.

;;; Code:

(require 'emacsvox-completion-field)

(defvar corfu-auto)
(defvar corfu-map)
(defvar corfu-mode-major-mode)
(defvar corfu-mode-set-explicitly)
(defvar corfu-mode--set-explicitly)
(declare-function global-corfu-mode-enable-in-buffer "corfu" ())
(declare-function corfu-mode "corfu" (&optional arg))
(declare-function corfu-insert "corfu" ())

(defvar-local emacsvox-corfu-input--provider nil
  "Corfu provider enabled for a temporary editable draft in this buffer.")

(defun emacsvox-corfu-input--prepare ()
  "Recheck global Corfu on explicit completion in a newly editable draft.
Global mode may have skipped the buffer while it was read-only.
Respect local completion providers, mode exclusions and explicit opt-outs."
  (when (and (bound-and-true-p global-corfu-mode)
             (not (bound-and-true-p corfu-mode))
             (not (local-variable-p 'completion-in-region-function))
             (fboundp 'global-corfu-mode-enable-in-buffer))
    ;; Emacs 30 remembers a previous attempt in the same major mode.
    ;; Keep the temporary activation separate from an explicit mode change.
    (let ((corfu-mode-major-mode nil)
          (corfu-mode-set-explicitly (bound-and-true-p corfu-mode-set-explicitly))
          (corfu-auto nil))
      (global-corfu-mode-enable-in-buffer))
    (when (bound-and-true-p corfu-mode)
      (setq emacsvox-corfu-input--provider completion-in-region-function))))

(defun emacsvox-corfu-input--complete (original complete)
  "Call ORIGINAL on COMPLETE with Corfu's keys confined to the draft popup.
A local binding for physical Return can otherwise submit the line even
though Corfu owns Control-M.  Keep the global Corfu map unchanged."
  (emacsvox-corfu-input--prepare)
  (if (not (bound-and-true-p corfu-mode))
      (funcall original complete)
    (let ((map (make-sparse-keymap)))
      (set-keymap-parent map corfu-map)
      (unless (lookup-key corfu-map [return])
        (define-key map [return] (or (lookup-key corfu-map "\r") #'corfu-insert)))
      (unless (lookup-key corfu-map [tab])
        (define-key map [tab] (lookup-key corfu-map "\t")))
      (let ((corfu-map map))
        (funcall original complete)))))

(defun emacsvox-corfu-input--capf (original function &rest args)
  "Let ORIGINAL check FUNCTION while preserving its identity for later calls."
  ;; Corfu silently skips a field that no longer contains point.
  (if (not (eq emacsvox-completion-field--source (current-buffer)))
      (apply original function args)
    (let* ((checked (lambda () (emacsvox-completion-field--candidates function)))
           (result (apply original checked args)))
      (if (eq checked (car-safe result)) (cons function (cdr result)) result))))

(defun emacsvox-corfu-input--menu (map)
  "Identify a Corfu MAP even when the draft supplies its own keys."
  (when (and (keymapp map) (or (eq map corfu-map) (eq (keymap-parent map) corfu-map)))
    'corfu))

(defun emacsvox-corfu-input--release ()
  "Release only the provider enabled for this draft."
  (when-let* ((provider emacsvox-corfu-input--provider))
    (setq emacsvox-corfu-input--provider nil)
    (when (and (bound-and-true-p corfu-mode) (eq provider completion-in-region-function)
               (not (bound-and-true-p corfu-mode-set-explicitly))
               (not (bound-and-true-p corfu-mode--set-explicitly)))
      ;; Emacs 30 and 31 use different names for the explicit choice flag.
      (let ((corfu-mode-set-explicitly nil) (corfu-mode--set-explicitly nil))
        (corfu-mode -1)))))

(with-eval-after-load 'corfu
  (add-function :around emacsvox-completion-field--interface-function
                #'emacsvox-corfu-input--complete)
  (add-hook 'emacsvox-completion-field--menu-functions #'emacsvox-corfu-input--menu)
  (add-hook 'emacsvox-completion-field--release-hook #'emacsvox-corfu-input--release)
  (when (and (fboundp 'corfu--capf-wrapper)
             (not (advice-member-p #'emacsvox-corfu-input--capf 'corfu--capf-wrapper)))
    (advice-add 'corfu--capf-wrapper :around #'emacsvox-corfu-input--capf '((name . emacsvox)))))

(provide 'emacsvox-corfu-input)
;;; emacsvox-corfu-input.el ends here

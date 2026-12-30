;;; emacsvox-rust-mode.el --- Speech-enable RUST -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2007, 2019, T. V. Raman
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop rust-mode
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
;; Speech-enable rust-mode

;;; Code:

;;   Required modules:

(require 'emacsvox-preamble)
(require 'emacsvox-advice-editing)
(require 'emacsvox-input-protection)

(declare-function emacsvox--protect-source-copy "emacsvox-advice-completion")

(defvar rust-mode-map)
(defvar rust-rustfmt-buffername)

;;;  Map Faces:

(voice-setup-add-map
 '(
   (rust-builtin-formatting-macro-face voice-lighten)
   (rust-question-mark-face voice-smoothen)
   (rust-string-interpolation-face voice-lighten-medium)
   (rust-unsafe-face voice-animate)))

;;;  Interactive Commands: (rust-mode

;; Cargo commands start asynchronous jobs.  Compilation reports their result.
(defun emacsvox--advice-rust-promote-module-into-dir-after (&rest _)
  "Confirm an interactive module move."
  (when (ems-interactive-p 'rust-promote-module-into-dir)
    (emacsvox-icon 'task-done)))

(defun emacsvox--advice-rust-dbg-wrap-or-unwrap-after (&rest _)
  "speak."
  (when (ems-interactive-p 'rust-dbg-wrap-or-unwrap)
    (emacsvox-icon 'task-done) (emacsvox-speak-line)))

(defun emacsvox-rust-mode--protect-heading (text column)
  "Protect a quoted token copied from COLUMN of TEXT into the preceding error."
  (save-excursion
    (forward-line -1)
    (let ((end (line-end-position)) (offset (1- column)))
      (when (and (<= 0 offset) (looking-at "error:"))
        (while (re-search-forward (rx "`" (group (+ (not (any "`")))) "`") end t)
          (let ((from (match-beginning 1)) (to (match-end 1)))
            (when (<= (+ offset (- to from)) (length text))
              (emacsvox--protect-source-copy
               (substring text offset (+ offset (- to from))) from to))))))))

(defun emacsvox-rust-mode--source-line (source line)
  "Get LINE from SOURCE using the same restriction as rustfmt."
  (with-current-buffer source
    (save-excursion
      (goto-char (point-min))
      (when (and (> line 0) (zerop (forward-line (1- line))))
        (emacsvox-aural-source-substring (point) (line-end-position))))))

(defun emacsvox-rust-mode--protect-diagnostics (name)
  "Keep source marks from NAME on matching rustfmt excerpts before display."
  (when-let* ((source (get-buffer name)) (errors (get-buffer rust-rustfmt-buffername)))
    (with-current-buffer errors
      (save-excursion
        (save-match-data
          (goto-char (point-min))
          (let ((pattern (rx line-start (* blank)
                             (or (seq "--> " (group (literal name)) ":"
                                      (group (+ digit)) ":" (group (+ digit)))
                                 (seq (group (+ digit)) " | " (group (* nonl))))))
                (title (emacsvox--protect-buffer-name name))
                (case-fold-search nil)
                location line column)
            (while (re-search-forward pattern nil t)
              (if (match-beginning 1)
                  (progn
                    (setq location (point)
                          line (string-to-number (match-string 2))
                          column (string-to-number (match-string 3)))
                    (emacsvox--protect-source-copy title (match-beginning 1) (match-end 1)))
                (let* ((n (string-to-number (match-string 4)))
                       (beg (match-beginning 5)) (end (match-end 5))
                       (text (emacsvox-rust-mode--source-line source n)))
                  (when (and text (emacsvox--protect-source-copy text beg end)
                             line (= line n))
                    (save-excursion
                      (goto-char location)
                      (emacsvox-rust-mode--protect-heading text column))))))))))))

(defun emacsvox--advice-rust-format-buffer-after (&rest _)
  "Cue an interactive format result, leaving automatic saves alone."
  (when (ems-interactive-p 'rust-format-buffer)
    (emacsvox-icon (if (get-buffer rust-rustfmt-buffername) 'open-object 'task-done))))

(defun emacsvox--advice-rust-enable-format-on-save-after (&rest _)
  "speak."
  (when (ems-interactive-p 'rust-enable-format-on-save)
    (emacsvox-icon 'on) (message "Enabled format on save")))

(defun emacsvox--advice-rust-disable-format-on-save-after (&rest _)
  "speak."
  (when (ems-interactive-p 'rust-disable-format-on-save)
    (emacsvox-icon 'off) (message "Disabled format on save")))

(defconst emacsvox-rust-mode--navigation-targets
  '(rust-beginning-of-defun rust-end-of-defun rust-goto-format-problem
    rustic-beginning-of-defun rustic-end-of-defun rustic-beginning-of-function)
  "Rust and Rustic definition and diagnostic navigation commands.")

(defun emacsvox-rust-mode--navigate (target original &rest arguments)
  "Read actual movements by TARGET with its usual point highlighting."
  (let ((emacsvox-show-point
         (or emacsvox-show-point
             (not (memq target '(rust-beginning-of-defun rust-end-of-defun))))))
    (apply #'emacsvox--code-movement-around 'rust-mode target 'large-movement
           (if (eq target 'rust-goto-format-problem) 'after 'before)
           original arguments)))

(defun emacsvox-rust-mode-setup ()
  "Setup additional keys etc."
  
  (when (and (bound-and-true-p rust-mode-map)
             (keymapp rust-mode-map))
    (define-key rust-mode-map (kbd "C-c C-c")'rust-compile)
    (define-key rust-mode-map (kbd "C-c C-r")'rust-run)
    (define-key rust-mode-map (kbd "C-c C-t")'rust-test)))

(defconst emacsvox-rust-mode--advice-targets
  '(rust-promote-module-into-dir rust-dbg-wrap-or-unwrap rust-format-buffer
    rust-enable-format-on-save rust-disable-format-on-save)
  "Rust commands receiving feedback after a synchronous action.")

(defun emacsvox-rust-mode--install-advice ()
  "Install advice for currently loaded Rust packages."
  (dolist (target emacsvox-rust-mode--navigation-targets)
    (when (and (fboundp target) (not (advice-member-p 'emacsvox target)))
      (advice-add target :around (apply-partially #'emacsvox-rust-mode--navigate target)
                  '((name . emacsvox)))))
  (dolist (target emacsvox-rust-mode--advice-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target :after function '((name . emacsvox))))))
  (when (and (fboundp 'rust--format-fix-rustfmt-buffer)
             (not (advice-member-p #'emacsvox-rust-mode--protect-diagnostics
                                   'rust--format-fix-rustfmt-buffer)))
    (advice-add 'rust--format-fix-rustfmt-buffer :after
                #'emacsvox-rust-mode--protect-diagnostics))
  (when (featurep 'rust-mode)
    (emacsvox-rust-mode-setup)))

(dolist (feature '(rust-mode rust-rustfmt rustic))
  (eval-after-load feature #'emacsvox-rust-mode--install-advice))

(provide 'emacsvox-rust-mode)

;;; emacsvox-rust-mode.el ends here

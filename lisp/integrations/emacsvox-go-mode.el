;;; emacsvox-go-mode.el --- Speech-enable GO-MODE  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop go-mode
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
;; GO-MODE ==  Go Language support in emacs

;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-advice-editing)

;;;  Advice interactive commands:

(defvar emacsvox-go-mode--advice nil
  "Current Go mode targets and their native advice functions.")
(setq emacsvox-go-mode--advice nil)

(defun emacsvox-go-mode--register-after-group (targets feedback)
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
            emacsvox-go-mode--advice))))

(defun emacsvox-go-mode--selection-feedback ()
  "Speak the selected Go source line."
  (emacsvox--present-code-line 'go-mode 'select-object))

(dolist (target '(go-goto-imports godef-jump godef-jump-other-window))
  (push (list target :around
              (apply-partially #'emacsvox--code-movement-around
                               'go-mode target 'select-object 'before))
        emacsvox-go-mode--advice))

(defun emacsvox-go-mode--import (original prefix package)
  "Read the import changed by ORIGINAL, which normally restores point."
  (if (not (ems-interactive-p 'go-import-add))
      (funcall original prefix package)
    (let* ((source (current-buffer)) start end
           (changed (lambda (beg stop _old)
                      (when (eq source (current-buffer))
                        (setq start (min beg (or start beg))
                              end (max stop (or end stop)))))))
      (prog1 (let ((after-change-functions (cons changed after-change-functions)))
               (funcall original prefix package))
        ;; The command can add a whole block or remove a comment prefix.
        (when start
          (save-excursion
            (goto-char (min end (point-max)))
            (let ((limit (line-end-position)) (case-fold-search nil))
              (goto-char start)
              (beginning-of-line)
              (when (search-forward (concat "\"" package "\"") limit t)
                (emacsvox-go-mode--selection-feedback)))))))))

(push '(go-import-add :around emacsvox-go-mode--import) emacsvox-go-mode--advice)

(emacsvox-go-mode--register-after-group
 '(go-mode-indent-line go-mode-insert-and-indent)
 #'emacsvox-go-mode--selection-feedback)

(defvar gofmt-command)
(declare-function godoc--buffer-name "go-mode")

(defun emacsvox-go-mode--format (original &rest arguments)
  "Confirm interactive formatting only after the formatter succeeds."
  (if (not (ems-interactive-p 'gofmt))
      (apply original arguments)
    ;; Both error display and success can return nil.  Keep the status of
    ;; the formatter itself, independently of the chosen error display.
    (let ((run (symbol-function 'process-file)) (source (current-buffer)) status)
      (prog1
          (cl-letf (((symbol-function 'process-file)
                     (lambda (program &rest args)
                       (let ((result (apply run program args)))
                         (when (and (eq source (current-buffer))
                                    (equal program gofmt-command))
                           (setq status result))
                         result))))
            (apply original arguments))
        (when (eql status 0) (emacsvox-icon 'task-done))))))

(defun emacsvox-go-mode--documented (process _event)
  "Confirm a successful Godoc lookup after PROCESS displays its buffer."
  (when (and (eq (process-status process) 'exit)
             (zerop (process-exit-status process))
             (buffer-live-p (process-buffer process)))
    (emacsvox-icon 'task-done)))

(defun emacsvox-go-mode--documentation (query)
  "Follow the process created by an interactive Godoc QUERY."
  (when-let* (((ems-interactive-p 'godoc))
              ((not (string-empty-p query)))
              ((fboundp 'godoc--buffer-name))
              (buffer (get-buffer (godoc--buffer-name query)))
              (process (get-buffer-process buffer)))
    (add-function :after (process-sentinel process) #'emacsvox-go-mode--documented)))

(push '(gofmt :around emacsvox-go-mode--format) emacsvox-go-mode--advice)
(push '(godoc :after emacsvox-go-mode--documentation) emacsvox-go-mode--advice)

(defun emacsvox-go-mode--install-advice ()
  "Install native advice after Go mode loads."
  (dolist (entry emacsvox-go-mode--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target where function '((name . emacsvox)))))))

(with-eval-after-load 'go-mode
  (emacsvox-go-mode--install-advice))

(provide 'emacsvox-go-mode)

;;; emacsvox-go-mode.el ends here

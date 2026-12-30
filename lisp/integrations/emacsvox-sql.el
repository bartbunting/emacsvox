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
(require 'sql)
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

(defmacro emacsvox-sql--define-send-advice (targets)
  "Define once-only native around advice for SQL send TARGETS."
  (declare (indent 1) (debug (sexp)))
  `(progn
     ,@(mapcar
        (lambda (target)
          (let ((function
                 (intern (format "emacsvox--advice-%s-around" target))))
            `(progn
               (defun ,function (orig-fun &rest args)
                 "Run one SQL send operation and cue interactive dispatch."
                 (if (ems-interactive-p ',target)
                     (progn
                       (emacsvox-icon 'select-object)
                       (let ((result (apply orig-fun args)))
                         (emacsvox-icon 'mark-object)
                         result))
                   (apply orig-fun args)))
               (advice-add ',target :around #',function))))
        targets)))

(emacsvox-sql--define-send-advice
    (sql-send-region sql-send-buffer))

(provide 'emacsvox-sql)

;;; emacsvox-sql.el ends here

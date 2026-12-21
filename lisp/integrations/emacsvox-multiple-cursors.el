;;; emacsvox-multiple-cursors.el --- Speech-enable MULTIPLE-CURSORS  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop multiple-cursors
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
;; MULTIPLE-CURSORS == multiple-cursors
;; Speech-enable multiple-cursors for editing with multiple cursors.
;; Provides auditory feedback when adding, removing, and skipping cursors.

;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-aural-provider-workflows)
(require 'emacsvox-aural-submission)
(require 'multiple-cursors nil 'noerror)

(declare-function mc/num-cursors "multiple-cursors-core" ())

(defvar emacsvox-multiple-cursors--advice nil
  "Current multiple-cursors targets and native advice functions.")
(setq emacsvox-multiple-cursors--advice nil)

(defconst emacsvox-multiple-cursors--steps
  '(mc/mark-next-like-this mc/mark-previous-like-this
    mc/mark-next-like-this-word mc/mark-previous-like-this-word
    mc/mark-next-like-this-symbol mc/mark-previous-like-this-symbol
    mc/mark-next-word-like-this mc/mark-previous-word-like-this
    mc/mark-next-symbol-like-this mc/mark-previous-symbol-like-this)
  "Commands that skip a selection with a zero prefix.")

(defun emacsvox-multiple-cursors--count (n)
  "Describe the N cursors including the real one."
  (if (= n 1) "1 cursor" (format "%d cursors" n)))

(defun emacsvox-multiple-cursors--around (target original args)
  "Report the result of interactive TARGET after calling ORIGINAL with ARGS."
  (if (not (ems-interactive-p target))
      (apply original args)
    (let* ((before (mc/num-cursors))
           (result
            (condition-case err
                (apply original args)
              ;; A skip removes the furthest cursor before searching.
              ;; Retain the original error if the count did not change.
              (user-error
               (let ((left (mc/num-cursors)))
                 (signal (car err)
                         (if (and (/= before left) (stringp (cadr err)))
                             (cons (concat (cadr err) " "
                                           (emacsvox-multiple-cursors--count left)
                                           " remaining")
                                   (cddr err))
                           (cdr err)))))))
           (count (mc/num-cursors))
           (icon
            (cond
             ((> count before) 'mark-object)
             ((< count before) 'deselect-object)
             ((or (memq target '(mc/skip-to-next-like-this mc/skip-to-previous-like-this))
                  (and (memq target emacsvox-multiple-cursors--steps)
                       (eq 0 (car args))))
              'select-object))))
      ;; An empty search returns the package's cancellation message.
      (unless (and (eq target 'mc/mark-all-in-region) (equal result "Mark aborted"))
        (emacsvox-aural-submit
         (emacsvox-multiple-cursors--count count)
         :module 'multiple-cursors :occasion (if icon 'state-change 'inspection)
         :facts (and icon '(:events (operation-completed)))
         :compatibility-actions
         (and icon (list (emacsvox-aural-compatibility-icon icon 'after)))))
      result)))

(dolist (target
         (append emacsvox-multiple-cursors--steps
                 '(mc/mark-all-like-this mc/mark-all-in-region mc/edit-lines
                   mc/mark-all-words-like-this mc/mark-all-symbols-like-this
                   mc/mark-all-like-this-in-defun mc/mark-all-like-this-dwim
                   mc/mark-all-words-like-this-in-defun
                   mc/mark-all-symbols-like-this-in-defun
                   mc/unmark-next-like-this mc/unmark-previous-like-this
                   mc/skip-to-next-like-this mc/skip-to-previous-like-this)))
  (let ((advice-function
         (intern (format "emacsvox--advice-%s-around" target))))
    (eval
     `(defun ,advice-function (original &rest args)
        ,(format "Report the cursor count after `%s'." target)
        (emacsvox-multiple-cursors--around ',target original args)))
    (push (list target :around advice-function)
          emacsvox-multiple-cursors--advice)))

(defun emacsvox-multiple-cursors--install-advice ()
  "Install native advice after multiple-cursors loads."
  (dolist (entry emacsvox-multiple-cursors--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target where function '((name . emacsvox)))))))

(with-eval-after-load 'multiple-cursors
  (emacsvox-multiple-cursors--install-advice))

(provide 'emacsvox-multiple-cursors)

;;; emacsvox-multiple-cursors.el ends here

;;; emacsvox-hide-lines.el --- HIDE-LINES  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2007, 2019, T. V. Raman
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop hide-lines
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
;; HIDE-LINES ==  hide/show lines from melpa

;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-aural-submission)

;;;  Interactive Commands:

(defconst emacsvox-hide-lines--advice-targets
  '(hide-lines hide-lines-show-all
    hide-lines-matching hide-lines-not-matching)
  "Current hide-lines commands that receive native advice.")

(defvar hide-lines-invisible-areas)
(defvar emacsvox-hide-lines--active-buffer nil)
(declare-function emacsvox-speak--folded-ranges "emacsvox-speak")
(declare-function emacsvox-speak--present-physical-line "emacsvox-speak")

(defun emacsvox-hide-lines--present (ranges)
  "Read the line displayed at point with folded RANGES."
  (let ((actions (list (emacsvox-aural-compatibility-icon 'button))))
    (save-excursion
      ;; Hide Lines leaves point inside the fold.  The cursor appears
      ;; on the next visible line, which can be the end of the buffer.
      (when-let* ((fold (seq-find
                         (lambda (range)
                           (and (<= (car range) (point)) (< (point) (cdr range))))
                         ranges)))
        (goto-char (cdr fold)))
      (if (or tts-quiet
              (and (eobp) (or (bolp) (invisible-p (1- (point))))))
          (emacsvox-aural-submit-actions
           :module 'hide-lines :occasion 'state-change
           :compatibility-actions actions)
        (emacsvox-aural-call-with-submission
         #'emacsvox-speak--present-physical-line
         :module 'hide-lines :occasion 'state-change
         :delivery-policy 'replaceable :interruption-policy 'lane
         :arguments (list nil actions))))))

(defun emacsvox-hide-lines--change (target original args)
  "Report one change by TARGET when ORIGINAL runs with ARGS.
The prefix dispatcher calls the other commands interactively."
  (if (or (eq (current-buffer) emacsvox-hide-lines--active-buffer)
          (not (ems-interactive-p target)))
      (apply original args)
    (let ((emacsvox-hide-lines--active-buffer (current-buffer))
          (before (emacsvox-speak--folded-ranges hide-lines-invisible-areas)))
      (prog1 (apply original args)
        (let ((after (emacsvox-speak--folded-ranges hide-lines-invisible-areas)))
          (unless (equal before after)
            (emacsvox-hide-lines--present after)))))))

(dolist (target emacsvox-hide-lines--advice-targets)
  (let ((advice-function
         (intern (format "emacsvox--advice-%s-around" target))))
    (eval
     `(defun ,advice-function (original &rest args)
        ,(format "Report a visibility change by `%s'." target)
        (emacsvox-hide-lines--change ',target original args)))))

(defun emacsvox-hide-lines--install-advice ()
  "Install native advice after hide-lines loads."
  (dolist (target emacsvox-hide-lines--advice-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-around" target))))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target :around function '((name . emacsvox)))))))

(with-eval-after-load 'hide-lines
  (emacsvox-hide-lines--install-advice))

(provide 'emacsvox-hide-lines)

;;; emacsvox-hide-lines.el ends here

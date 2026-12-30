;;; emacsvox-racket.el --- Speech-enable RACKET  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2007, 2011, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop racket IDE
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
;; racket-mode implements an IDE for racket, a dialect of scheme.

;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-advice-editing)

;;;  Map Faces:

(voice-setup-add-map 
 '(
   (racket-check-syntax-def-face voice-bolden)
   (racket-check-syntax-use-face  voice-annotate)
   (racket-here-string-face voice-lighten)
   (racket-keyword-argument-face voice-animate-extra)
   (racket-paren-face voice-smoothen)
   (racket-selfeval-face voice-bolden-and-animate)))

;;;  Interactive Commands:

(defvar emacsvox-racket--advice nil
  "Current Racket mode targets and their native advice functions.")
(setq emacsvox-racket--advice nil)

(defun emacsvox-racket--register-after-group (targets feedback)
  "Define and register after advice for TARGETS using FEEDBACK."
  (dolist (target targets)
    (let ((advice-function
           (intern (format "emacsvox--advice-%s-after" target))))
      (eval
       `(defun ,advice-function (&rest _)
          ,(format "Provide speech feedback after `%s'." target)
          (when (ems-interactive-p ',target)
            (,feedback))))
      (push (list target :after advice-function) emacsvox-racket--advice))))

(defun emacsvox-racket--selection-feedback ()
  "Speak a selection in Racket's open-require-path UI."
  (emacsvox-icon 'select-object)
  (emacsvox-speak-line))

(emacsvox-racket--register-after-group
 '(racket--orp/enter racket--orp/next racket--orp/prev racket--orp/quit)
 #'emacsvox-racket--selection-feedback)

(defun emacsvox-racket--profile-feedback ()
  "Speak an updated Racket profile view."
  (emacsvox-icon 'open-object)
  (emacsvox-speak-line))

(emacsvox-racket--register-after-group
 '(racket-profile-refresh racket-profile-show-zero racket-profile-visit)
 #'emacsvox-racket--profile-feedback)

(dolist (target '(racket-visit-module racket-visit-definition
                  racket-xp-next-definition racket-xp-previous-definition
                  racket-xp-next-use racket-xp-previous-use racket-backward-up-list
                  racket-xp-tail-up racket-xp-tail-down
                  racket-xp-tail-next-sibling racket-xp-tail-previous-sibling))
  (push (list target :around
              (apply-partially #'emacsvox--code-movement-around
                               'racket target 'large-movement 'after))
        emacsvox-racket--advice))

(defun emacsvox-racket--indent (original &rest args)
  "Read the result when ORIGINAL changes indentation or moves point with ARGS."
  (if (not (ems-interactive-p 'racket-indent-line))
      (apply original args)
    (let ((indent (current-indentation)) (start (point)))
      (prog1 (apply original args)
        (when (or (/= indent (current-indentation)) (/= start (point)))
          (emacsvox-speak-line))))))

(push '(racket-indent-line :around emacsvox-racket--indent) emacsvox-racket--advice)

;; The bracket commands already call self-insert with the chosen delimiter.
(declare-function emacsvox-post-self-insert-hook "emacsvox-speak-characters")

(defun emacsvox-racket--lambda (&rest _)
  "Use typing echo for the lambda inserted directly by Racket."
  (when (and (ems-interactive-p 'racket-insert-lambda) (char-before))
    (let ((last-command-event (char-before)))
      (emacsvox-post-self-insert-hook))))

(push '(racket-insert-lambda :after emacsvox-racket--lambda) emacsvox-racket--advice)

(defun emacsvox--advice-racket-describe-after (&rest _)
  "speak."
  (when (ems-interactive-p 'racket-describe)
    (emacsvox-icon 'help)
    (with-current-buffer "*Racket Describe*" (emacsvox-speak-buffer))))

(push '(racket-describe :after emacsvox--advice-racket-describe-after)
      emacsvox-racket--advice)

(defun emacsvox-racket--install-advice ()
  "Install advice for Racket mode features loaded so far."
  (dolist (entry emacsvox-racket--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target where function '((name . emacsvox)))))))

(dolist (feature '(racket-mode racket-collection racket-profile
                   racket-xp))
  (eval `(with-eval-after-load ',feature
           (emacsvox-racket--install-advice))))

(provide 'emacsvox-racket)

;;; emacsvox-racket.el ends here

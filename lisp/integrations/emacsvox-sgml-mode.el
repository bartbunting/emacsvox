;;; emacsvox-sgml-mode.el --- Speech enable SGML -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1995 by T. V. Raman
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: emacsvox, audio interface to emacs sgml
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
;; emacsvox extensions to sgml mode
;;; Code:

;;;  requires
(require 'emacsvox-preamble)
(require 'sgml-mode)
(require 'emacsvox-aural-submission)
(require 'emacsvox-advice-editing)
(require 'emacsvox-aural-provider-workflows)

;;;  advice interactive commands 

(defmacro emacsvox-sgml--define-navigation-advice (targets)
  "Define native navigation feedback for SGML TARGETS."
  (declare (indent 1) (debug (sexp)))
  `(progn
     ,@(mapcar
        (lambda (target)
          (let ((function
                 (intern (format "emacsvox--advice-%s-after" target))))
            `(progn
               (defun ,function (&rest _)
                 "Speak the SGML navigation destination."
                 (when (ems-interactive-p ',target)
                   (emacsvox-icon 'large-movement)
                   (emacsvox-speak-line)))
               (advice-add ',target :after #',function))))
        targets)))

(emacsvox-sgml--define-navigation-advice
    (sgml-skip-tag-forward sgml-skip-tag-backward))

(defun emacsvox-sgml--close-tag (original)
  "Keep speech marks on the matching name inserted by ORIGINAL.
Both the explicit command and automatic slash can close an element.
Leave comments, empty tags and commands with no insertion alone."
  (let ((tick (buffer-chars-modified-tick)))
    (prog1 (funcall original)
      (when (and (/= tick (buffer-chars-modified-tick)) (eq (char-before) ?>))
        (save-match-data
          (save-excursion
            (when-let* ((end (1- (point)))
                        (close (search-backward "</" (pos-bol) t))
                        (tag (car (last (sgml-get-context))))
                        (name (sgml-tag-name tag))
                        (from (1+ (sgml-tag-start tag)))
                        (to (+ from (length name)))
                        ((and (<= to close)
                              (equal name (buffer-substring-no-properties from to))
                              (equal name (buffer-substring-no-properties (+ close 2) end)))))
              (emacsvox--restore-inserted-masks
               (+ close 2) (emacsvox-aural-source-substring from to))
              (emacsvox--restore-inserted-voices
               (+ close 2) end (buffer-substring from to)))))))))

(advice-add 'sgml-close-tag :around #'emacsvox-sgml--close-tag)

(defun emacsvox--advice-sgml-slash-around (original &rest args)
  "Echo a slash only if ORIGINAL inserted text for ARGS.
With automatic closing, SGML can remove the opening angle bracket
and leave point on the preceding word when there is no tag to close."
  (if (not (ems-interactive-p 'sgml-slash))
      (apply original args)
    (let ((start (point-marker)))
      (unwind-protect
          (prog1 (apply original args)
            (when (< start (point))
              (emacsvox-speak-this-char (preceding-char))))
        (set-marker start nil)))))

(advice-add 'sgml-slash :around #'emacsvox--advice-sgml-slash-around)

(defun emacsvox--advice-sgml-delete-tag-after (count)
  "Confirm an interactive deletion when COUNT included a tag."
  (when (and (ems-interactive-p 'sgml-delete-tag) (> count 0))
    (emacsvox-aural-submit-actions
     :module 'sgml-mode :occasion 'edit
     :facts '(:role code-construct :code-edit-kind sgml-delete-tag :events (object-changed))
     :compatibility-actions (list (emacsvox-aural-compatibility-icon 'delete-object)))))

(advice-add 'sgml-delete-tag :after
            #'emacsvox--advice-sgml-delete-tag-after)

(defun emacsvox--advice-sgml-name-char-around (original &rest args)
  "Let the character reader prompt once and report what ORIGINAL inserts for ARGS."
  (if (not (ems-interactive-p 'sgml-name-char))
      (apply original args)
    (let ((start (point)))
      (prog1 (apply original args)
        (when (< start (point))
          (emacsvox-aural-submit
           (emacsvox-aural-source-substring start (point))
           :module 'sgml-mode :occasion 'edit :facts '(:events (object-changed))))))))

(advice-add 'sgml-name-char :around
            #'emacsvox--advice-sgml-name-char-around)

(defun emacsvox--advice-sgml-tags-invisible-after (&rest _)
  "speak"
  (when (ems-interactive-p 'sgml-tags-invisible)
    (emacsvox-icon 'button) (tts-speak "Toggled display of tags")))

(advice-add 'sgml-tags-invisible :after
            #'emacsvox--advice-sgml-tags-invisible-after)

(provide  'emacsvox-sgml-mode)

;;; emacsvox-sgml-mode.el ends here

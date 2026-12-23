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
(require 'emacsvox-input-protection)
(require 'sgml-mode)
(require 'emacsvox-aural-submission)
(require 'emacsvox-advice-editing)
(require 'emacsvox-aural-provider-workflows)

;;;  advice interactive commands 

(declare-function emacsvox-speak--present-physical-line "emacsvox-speak")

(defun emacsvox-sgml--skip-tag (original count)
  "Read a tag reached by ORIGINAL, or name the boundary after a failed step."
  (let ((forward (ems-interactive-p 'sgml-skip-tag-forward))
        (start (point)))
    (if (not (or forward (ems-interactive-p 'sgml-skip-tag-backward)))
        (funcall original count)
      (prog1 (funcall original count)
        ;; Forward motion can skip the final stretch of ordinary text.
        (when (> count 0)
          (if (if forward
                  (and (> (point) start) (eq (char-before) ?>))
                (and (< (point) start) (eq (char-after) ?<)))
              (emacsvox-speak--present-physical-line
               nil (list (emacsvox-aural-compatibility-icon 'large-movement)))
            (emacsvox-aural-submit
             (if forward "No next tag" "No previous tag")
             :module 'sgml-mode :occasion 'navigation
             :facts '(:events (operation-failed)))))))))

(advice-add 'sgml-skip-tag-forward :around #'emacsvox-sgml--skip-tag)
(advice-add 'sgml-skip-tag-backward :around #'emacsvox-sgml--skip-tag)

(defun emacsvox-sgml--present-close (start)
  "Read the text inserted from START to point with the closing cue."
  (emacsvox-aural-submit
   (emacsvox-aural-source-substring start (point))
   :module 'sgml-mode :occasion 'edit :facts '(:events (object-changed))
   :compatibility-actions (list (emacsvox-aural-compatibility-icon 'close-object 'after))))

(defun emacsvox-sgml--restore-close (start)
  "Retain explicit speech marks on an end tag inserted from START."
  (save-match-data
    (save-excursion
      (when-let* ((end (1- (point)))
                  (close (search-backward "</" (max start (pos-bol)) t))
                  (tag (car (last (sgml-get-context))))
                  (name (sgml-tag-name tag))
                  (from (1+ (sgml-tag-start tag)))
                  (to (+ from (length name)))
                  ((and (<= to close)
                        (equal name (buffer-substring-no-properties from to))
                        (equal name (buffer-substring-no-properties (+ close 2) end)))))
        (emacsvox--restore-inserted-masks
         (+ close 2) (emacsvox-aural--source-masks from to))
        (emacsvox--restore-inserted-voices
         (+ close 2) end (buffer-substring from to))))))

(defun emacsvox-sgml--close-tag (original)
  "Preserve the matching name and read the result of a direct call to ORIGINAL.
Automatic closing is announced by the outer slash command."
  (let ((direct (ems-interactive-p 'sgml-close-tag))
        (start (point-marker)))
    (unwind-protect
        (prog1 (funcall original)
          (cond
           ((< start (point))
            (when (eq (char-before) ?>)
              (emacsvox-sgml--restore-close start))
            (when direct (emacsvox-sgml--present-close (marker-position start))))
           (direct
            (emacsvox-aural-submit "Nothing to close" :module 'sgml-mode
                                    :occasion 'state-change :facts '(:events (operation-failed))))))
      (set-marker start nil))))

(advice-add 'sgml-close-tag :around #'emacsvox-sgml--close-tag)

(defun emacsvox--advice-sgml-slash-around (original &rest args)
  "Read a closing tag or a slash if ORIGINAL inserted text for ARGS.
With automatic closing, SGML can remove the opening angle bracket
and leave point on the preceding word when there is no tag to close."
  (if (not (ems-interactive-p 'sgml-slash))
      (apply original args)
    (let ((start (point-marker)))
      (unwind-protect
          (prog1 (apply original args)
            (when (< start (point))
              (if (eq (char-before) ?>)
                  (emacsvox-sgml--present-close (marker-position start))
                (emacsvox-speak-this-char (preceding-char)))))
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

(defun emacsvox--advice-sgml-tags-invisible-around (original &rest args)
  "Read the state set by ORIGINAL with ARGS and cue only a change."
  (if (not (ems-interactive-p 'sgml-tags-invisible))
      (apply original args)
    (let ((before sgml-tags-invisible))
      (prog1 (let ((emacsvox-speak-messages nil)) (apply original args))
        (emacsvox-aural-submit
         (if sgml-tags-invisible "Tags hidden" "Tags shown")
         :module 'sgml-mode :occasion 'state-change
         :compatibility-actions
         (unless (eq before sgml-tags-invisible)
           (list (emacsvox-aural-compatibility-icon
                  (if sgml-tags-invisible 'close-object 'open-object)))))))))

(advice-add 'sgml-tags-invisible :around
            #'emacsvox--advice-sgml-tags-invisible-around)

(provide  'emacsvox-sgml-mode)

;;; emacsvox-sgml-mode.el ends here

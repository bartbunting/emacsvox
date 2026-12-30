;;; emacsvox-yaml.el --- Speech-enable YAML  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2007, 2011, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop yaml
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
;; YAML == Yet Another Markup Language
;; This module speech-enables yaml-mode.

;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-advice-editing)

;;;  Interactive Commands:

'(
  yaml-electric-backspace
  yaml-electric-bar-and-angle

  yaml-narrow-to-block-literal
  )

(declare-function emacsvox--restriction-around "emacsvox-advice")

(defun emacsvox--advice-yaml-narrow-around (original &rest args)
  "Report the accessible lines after ORIGINAL narrows a block with ARGS."
  (emacsvox--restriction-around 'yaml-narrow-to-block-literal original args))

(defun emacsvox--advice-yaml-indent-line-around (original &rest args)
  "Read a line changed or entered by ORIGINAL with ARGS."
  (let ((indent (current-indentation)) (start (point)))
    (prog1 (apply original args)
      (when (and (ems-interactive-p 'yaml-indent-line)
                 (or (/= indent (current-indentation)) (/= start (point))))
        (emacsvox-speak-line)))))

(defun emacsvox--advice-yaml-mode-after (&rest _)
  "speak."
  (unless emacsvox-audio-indentation
    (emacsvox-toggle-audio-indentation)))

(defun emacsvox--advice-yaml-fill-paragraph-around (original &rest arguments)
  "Cue a paragraph changed by ORIGINAL with ARGUMENTS."
  (emacsvox--format-around 'yaml-fill-paragraph original arguments 'fill-object))

(defun emacsvox--advice-yaml-electric-backspace-around (orig-fun &rest args)
  "Report the edit made by ORIG-FUN with ARGS in YAML."
  (cond
   ((not (eq ems--interactive-fn-name 'yaml-electric-backspace))
    (apply orig-fun args))
   ((or (bolp) (/= (current-indentation) (current-column)))
    (emacsvox--code-deletion-around 'yaml 'yaml-electric-backspace orig-fun args))
   (t
    ;; YAML removes all indentation before setting the new amount.
    (let ((before (current-indentation)))
      (emacsvox--deletion-around
       'yaml-electric-backspace orig-fun args nil
       (lambda (removed)
         (let ((after (current-indentation)))
           (unless (= before after)
             (emacsvox-aural-submit
              (emacsvox--deletion-text removed (format "Indent %d" after))
              :module 'yaml :occasion 'edit
              :facts (append '(:role code-construct :events (object-changed)
                               :syntax-role indentation)
                             (if (< after before)
                                 '(:code-edit-kind dedent-line :edit-operation deletion)
                               '(:code-edit-kind indent-line))))))))))))

(defun emacsvox--advice-yaml-electric-bar-and-angle-around (original &rest args)
  "Let typing echo handle the key.  Cue a block line opened by ORIGINAL with ARGS."
  (if (not (ems-interactive-p 'yaml-electric-bar-and-angle))
      (apply original args)
    (let ((line (pos-bol))
          ;; An automatic block newline is not a second typed key.
          (emacsvox--newline-echo-count 0))
      (prog1 (apply original args)
        (unless (= line (pos-bol))
          (let ((emacsvox-aural-submission-delivery-policy 'ordered)
                (emacsvox-aural-submission-interruption-policy 'none))
            (emacsvox-speak-line)))))))

(defconst emacsvox-yaml--advice
  '((yaml-indent-line :around emacsvox--advice-yaml-indent-line-around)
    (yaml-narrow-to-block-literal :around emacsvox--advice-yaml-narrow-around)
    (yaml-mode :after emacsvox--advice-yaml-mode-after)
    (yaml-fill-paragraph :around
     emacsvox--advice-yaml-fill-paragraph-around)
    (yaml-electric-backspace :around
     emacsvox--advice-yaml-electric-backspace-around)
    (yaml-electric-bar-and-angle :around
     emacsvox--advice-yaml-electric-bar-and-angle-around))
  "Current YAML Mode targets and their native advice functions.")

(defun emacsvox-yaml--install-advice ()
  "Install advice after the optional YAML Mode package loads."
  (dolist (entry emacsvox-yaml--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target where function '((name . emacsvox)))))))

(with-eval-after-load 'yaml-mode
  (emacsvox-yaml--install-advice))

(provide 'emacsvox-yaml)

;;; emacsvox-yaml.el ends here

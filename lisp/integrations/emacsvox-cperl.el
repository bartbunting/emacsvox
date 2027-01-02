;;; emacsvox-cperl.el --- Speech enable CPerl -*- lexical-binding: t; -*- 

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: emacsvox, audio interface to emacs CPerl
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

;; Provide additional advice to CPerl mode 

;;; Code:

;;; Dependencies and declarations:

(require 'emacsvox-preamble)
(require 'emacsvox-advice-editing)

;;;  voice locking:

;; first pull in emacsvox-perl for voice lock definitions 
(require 'emacsvox-perl)

;;;   Advice electric insertion to talk:

(defun emacsvox--advice-cperl-electric-backspace-around
    (original &rest arguments)
  "Report the range CPerl removes, including electric whitespace."
  ;; With untabifying off CPerl calls delete-backward-char interactively.
  (let ((emacsvox--backward-deletion-buffer (current-buffer)))
    (emacsvox--code-deletion-around
     'cperl 'cperl-electric-backspace original arguments)))

(advice-add
 'cperl-electric-backspace :around
 #'emacsvox--advice-cperl-electric-backspace-around
 '((name . emacsvox--advice-cperl-electric-backspace-around)))

(defun emacsvox--advice-cperl-linefeed-around
    (original &rest arguments)
  "Speak the previous line if line echo is on. \n  See command \\[emacsvox-toggle-line-echo].\nOtherwise cue user to the line just created. "
  (when (ems-interactive-p 'cperl-linefeed)
    (if emacsvox-line-echo
        (emacsvox-speak-line)
      (tts-speak
       (propertize (format "indent %s" (current-column))
                   'personality 'voice-annotate))))
  (apply original arguments))

(advice-add
 'cperl-linefeed :around
 #'emacsvox--advice-cperl-linefeed-around
 '((name . emacsvox--advice-cperl-linefeed-around)))

(defmacro emacsvox-cperl--define-advice (target where &rest body)
  "Define direct WHERE advice for interactive CPerl TARGET."
  (declare (indent 2))
  (let ((function
         (intern (format "emacsvox--advice-%s-%s"
                         target
                         (substring (symbol-name where) 1)))))
    `(progn
       (defun ,function (&rest _)
         ,(format "Provide spoken feedback %s `%s'." where target)
         (when (ems-interactive-p ',target)
           ,@body))
       (advice-add
        ',target ,where #',function
        '((name . ,function))))))

(emacsvox-cperl--define-advice cperl-indent-exp :after
  (emacsvox-icon 'fill-object)
  (message "Indented current s expression "))

;;;  Advice info to talk:

(emacsvox-cperl--define-advice cperl-info-on-current-command :after
  (emacsvox-icon 'help)
  (message "Displayed info in other window"))

(emacsvox-cperl--define-advice cperl-info-on-command :after
  (emacsvox-icon 'help)
  (message "Displayed help in other window."))

;;;  structured editing

(emacsvox-cperl--define-advice cperl-invert-if-unless :after
  (emacsvox-speak-line)
  (emacsvox-icon 'select-object))

(defun emacsvox--advice-cperl-comment-region-around (original &rest arguments)
  "Report the selected lines changed by CPerl's comment command."
  (emacsvox--region-edit-around
   'cperl-comment-region
   (if (< (prefix-numeric-value (nth 2 arguments)) 0) "Uncommented" "Commented")
   original arguments))

(defun emacsvox--advice-cperl-uncomment-region-around (original &rest arguments)
  "Report the selected lines changed by CPerl's uncomment command."
  (emacsvox--region-edit-around
   'cperl-uncomment-region
   (if (< (prefix-numeric-value (nth 2 arguments)) 0) "Commented" "Uncommented")
   original arguments))

(advice-add 'cperl-comment-region :around #'emacsvox--advice-cperl-comment-region-around)
(advice-add 'cperl-uncomment-region :around #'emacsvox--advice-cperl-uncomment-region-around)

(emacsvox-cperl--define-advice cperl-indent-command :after
  (emacsvox-speak-line)
  (emacsvox-icon 'large-movement))

(defun emacsvox--advice-cperl-indent-region-around (original &rest arguments)
  "Report the selection indented by CPerl."
  (emacsvox--region-edit-around 'cperl-indent-region "Indented" original arguments 'fill-object))

(advice-add 'cperl-indent-region :around #'emacsvox--advice-cperl-indent-region-around)

(emacsvox-cperl--define-advice cperl-fill-paragraph :after
  (emacsvox-icon 'fill-object)
  (message "Filled current paragraph"))

;;;   misc

(emacsvox-cperl--define-advice cperl-switch-to-doc-buffer :after
  (emacsvox-speak-mode-line)
  (emacsvox-icon 'open-object))

(emacsvox-cperl--define-advice cperl-find-bad-style :after
  (emacsvox-speak-mode-line)
  (emacsvox-icon 'task-done))

;;;  set up hooks 

(add-hook 'cperl-mode-hook
          #'(lambda ()
              (tts-apply-punctuation-mode-policy)
              (or tts-split-caps
                  (tts-toggle-split-caps))
              (or emacsvox-audio-indentation
                  (emacsvox-toggle-audio-indentation))))

(provide  'emacsvox-cperl)

;;; emacsvox-cperl.el ends here

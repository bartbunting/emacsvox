;;; emacsvox-enriched.el --- Audio FormatRichtext -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1995 by T. V. Raman
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: emacsvox, audio interface to emacs rich text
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
;; emacsvox extensions to voiceify rich  text.
;;; Code:

;;  required modules
(require 'emacsvox-preamble)
(require 'enriched)

;;;  voiceify-faces 
(defvar emacsvox-enriched-font-faces-to-voiceify
  (list 'bold 'italic   'bold-italic 'underlined)
  "List of font faces we voiceify")

(defun emacsvox-enriched--fill-property (start end property value)
  "Fill gaps in PROPERTY between START and END with VALUE."
  (while (< start end)
    (let ((next (next-single-property-change start property nil end)))
      (unless (get-text-property start property)
        (put-text-property start next property value))
      (setq start next))))

(defun emacsvox-enriched--alignment (start end)
  "Keep the existing alignment cues within START and END."
  (with-silent-modifications
    (let ((lower start))
      (save-excursion
        (while (< start end)
          (let ((alignment (get-text-property start 'justification))
                (next (next-single-property-change start 'justification nil end)))
            (when alignment
              (goto-char start)
              (emacsvox-enriched--fill-property
               (max lower (line-beginning-position)) next
               'auditory-icon alignment))
            (setq start next)))))))

(defun emacsvox-enriched-voiceify-faces (start end)
  "Map base fonts to voices.
Useful in voiceifying rich text."
  (interactive "r")
  (setq-local voice-lock-mode t)
  (emacsvox-enriched--alignment start end)
  (with-silent-modifications
    (while (< start end)
      (let* ((next (next-single-property-change start 'face nil end))
             (faces (get-text-property start 'face))
             (face (if (listp faces)
                       (cl-find-if (lambda (f) (memq f faces))
                                   emacsvox-enriched-font-faces-to-voiceify)
                     faces))
             (voice (and face (voice-setup-get-voice-for-face face))))
        (when voice
          (emacsvox-enriched--fill-property start next 'personality voice))
        (setq start next))))
  (message "voicified faces"))

(defun emacsvox--advice-enriched-decode-around (decode from to)
  "Add cues to the text DECODE produces from FROM to TO."
  (let ((end (funcall decode from to)))
    ;; Voice Lock follows face edits.  A stored personality would win
    ;; over later formatting and could replace a deliberate mute.
    (setq-local voice-lock-mode t)
    (emacsvox-enriched--alignment from end)
    end))

(advice-add 'enriched-decode :around
            #'emacsvox--advice-enriched-decode-around)

(defun emacsvox--advice-enriched-mode-after (&rest _)
  "Use live face mappings and alignment cues when enabling Enriched mode."
  (when enriched-mode
    (setq-local voice-lock-mode t)
    (emacsvox-enriched--alignment (point-min) (point-max))))

(advice-add 'enriched-mode :after
            #'emacsvox--advice-enriched-mode-after)

(add-hook 'enriched-mode-hook
          (lambda ()
            (when (and enriched-mode (not emacsvox-audio-indentation))
              (emacsvox-toggle-audio-indentation))))

(provide  'emacsvox-enriched)

;;; emacsvox-enriched.el ends here

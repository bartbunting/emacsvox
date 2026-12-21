;;; emacsvox-marginalia.el --- Speech-enable Marginalia  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Robert Melton
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, Audio Desktop, Marginalia, completion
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
;; MARGINALIA == Rich annotations for completion candidates.
;; Marginalia adds informative annotations in the minibuffer margin,
;; e.g., docstrings next to M-x commands, file sizes next to filenames.
;; Works with completion UIs like Vertico and Consult.
;; This module maps marginalia faces to voice personalities.

;;; Code:

;;   Required modules:

(require 'emacsvox-preamble)
(require 'marginalia nil 'noerror)

;;;  Map Faces:

(voice-setup-add-map
 '(
   (marginalia-key voice-bolden)
   (marginalia-type voice-animate)
   (marginalia-char voice-lighten)
   (marginalia-lighter voice-smoothen)
   (marginalia-list voice-monotone)
   (marginalia-number voice-lighten)
   (marginalia-string voice-smoothen)
   (marginalia-symbol voice-animate)
   (marginalia-value voice-smoothen)
   (marginalia-null voice-monotone)
   (marginalia-true voice-brighten)
   (marginalia-false voice-monotone)
   (marginalia-date voice-lighten)
   (marginalia-size voice-lighten)
   (marginalia-file-name voice-bolden)
   (marginalia-file-priv-dir voice-bolden)
   (marginalia-file-priv-exec voice-animate)
   (marginalia-file-priv-link voice-lighten)
   (marginalia-file-priv-read voice-smoothen)
   (marginalia-file-priv-write voice-brighten)
   (marginalia-file-priv-other voice-monotone)
   (marginalia-documentation voice-annotate)
   (marginalia-file-modes voice-monotone)
   (marginalia-file-owner voice-smoothen)
   (marginalia-modified voice-bolden)
   (marginalia-installed voice-brighten)))

(defvar marginalia-field-width)

(defun emacsvox-marginalia--quoted (value end)
  "Quote VALUE up to END with Marginalia's escapes for control characters."
  (let ((print-escape-newlines t) (print-escape-control-characters t))
    (replace-regexp-in-string
     "[\x00-\x1f\x7f-\x9f\u061c\u200e\u200f\u202a-\u202e\u2066-\u2069]"
     (lambda (str) (format "\\x%x" (aref str 0)))
     (prin1-to-string (substring-no-properties value 0 end)) t t)))

(defun emacsvox-marginalia--string-value (value label)
  "Keep explicit speech marks on the part of VALUE printed in LABEL.
Marginalia clips the string before quoting it.  Count printed
characters so escapes and repeated words keep their own marks."
  (let* ((end (min (length value) marginalia-field-width))
         (source (emacsvox-aural--mark-visible-secrets (substring value 0 end)))
         (mask 'emacsvox-aural--password-source)
         (private (text-property-not-all 0 end mask nil source)))
    (cond
     ((not (or private (text-property-not-all 0 end 'personality nil source))) label)
     ((not (equal label (emacsvox-marginalia--quoted value end)))
      (if private (propertize label 'emacsvox-aural--password-source t) label))
     (t
      (let ((copy (copy-sequence label)) (from 1))
        (pcase-dolist (`(,_ ,to ,props) (object-intervals source))
          (let ((at (1- (length (emacsvox-marginalia--quoted value to)))))
            (when-let* ((kind (plist-get props mask)))
              (put-text-property from at 'emacsvox-aural--password-source kind copy))
            (when-let* ((voice (plist-get props 'personality)))
              (put-text-property from at 'personality voice copy))
            (setq from at)))
        copy)))))

(defun emacsvox-marginalia--nested-values (value label)
  "Restore speech marks on strings printed inside VALUE in LABEL.
The printer puts text before its properties, which can be cut off.
Follow the printed order so equally named items stay distinct.
Bound list traversal by Marginalia's print limits, including cycles."
  (let ((pos 0) (limit marginalia-field-width) path)
    (cl-labels
        ((visit
          (part depth)
          (cond
           ((>= pos (length label)) nil)
           ((and (stringp part) (or (text-properties-at 0 part) (next-property-change 0 part)))
            (let* ((size (length part))
                   (quoted (emacsvox-marginalia--quoted part size))
                   (at (string-search (concat "#(" quoted) label pos)))
              (when at
                (let* ((start (+ at 2))
                       (end (+ start (length quoted)))
                       (text (substring label start end))
                       ;; Only top-level strings are clipped before printing.
                       (marginalia-field-width size)
                       (copy (emacsvox-marginalia--string-value part text)))
                  (unless (eq text copy)
                    (setq label (concat (substring label 0 start) copy (substring label end))))
                  (setq pos (or (string-search "#(\"" label end) (length label)))))))
           ((and (consp part) (< depth 3))
            (let ((left limit))
              (while (and (> left 0) (consp part))
                (visit (car part) (1+ depth))
                (setq left (1- left) part (cdr part)))
              (unless (listp part) (visit part (1+ depth)))))
           ((and (vectorp part) (not (memq part path)))
            (push part path)
            (dotimes (i (min limit (length part))) (visit (aref part i) (1+ depth)))
            (pop path)))))
      (visit value 0))
    label))

(defun emacsvox-marginalia--variable-value (original symbol)
  "Keep SYMBOL's marks on ORIGINAL's displayed value for speech and redaction."
  (let ((label (funcall original symbol)))
    (if (or (not (stringp label)) (string-empty-p label)
            (eq (get-text-property 0 'face label) 'marginalia-null)
            (not (boundp symbol)))
        label
      (let ((value (symbol-value symbol)))
        (cond
         ((and (get symbol 'emacsvox-sensitive) value (not (equal value "")))
          (propertize label 'emacsvox-aural--password-source t))
         ((and (stringp value) (eq (get-text-property 0 'face label) 'marginalia-string)
               (or (text-properties-at 0 value) (next-property-change 0 value)))
          (emacsvox-marginalia--string-value value label))
         ((and (or (consp value) (vectorp value)) (string-search "#(\"" label))
          (emacsvox-marginalia--nested-values value label))
         (t label))))))

;;;  Advice Interactive Commands:

(defvar marginalia-mode)
(defvar marginalia-annotators)
(defvar emacsvox--message-presenter)

(defun emacsvox--advice-marginalia-mode-around (original &rest arguments)
  "Report the mode state once after ORIGINAL applies ARGUMENTS."
  (if (not (ems-interactive-p 'marginalia-mode))
      (apply original arguments)
    (let* ((before marginalia-mode)
           (outer (bound-and-true-p emacsvox--message-presenter))
           (emacsvox--message-presenter
            (lambda (args text)
              (or (and (stringp text)
                       (member text '("Marginalia mode enabled" "Marginalia mode disabled")))
                  (and outer (funcall outer args text))))))
      (prog1 (apply original arguments)
        (let ((changed (not (eq before marginalia-mode))))
          (emacsvox-aural-submit-notification
           (when (and emacsvox-speak-messages (not inhibit-message))
             (if marginalia-mode "Marginalia mode enabled" "Marginalia mode disabled"))
           :module 'marginalia :occasion (if changed 'state-change 'inspection)
           :facts (and changed '(:events (state-changed)))
           :compatibility-actions
           (when changed
             (list (emacsvox-aural-compatibility-icon (if marginalia-mode 'on 'off))))))))))

(defun emacsvox--advice-marginalia-cycle-around (original &rest arguments)
  "Read the annotator ORIGINAL selects with ARGUMENTS.
Marginalia can skip an unavailable annotator and return to the same one."
  (if (not (ems-interactive-p 'marginalia-cycle))
      (apply original arguments)
    (let* ((before (mapcar #'cadr marginalia-annotators))
           ;; Marginalia displays the result through both the echo area
           ;; and the active minibuffer.  Present its return value once.
           (result (let ((emacsvox-speak-messages nil)) (apply original arguments)))
           (changed (not (equal before (mapcar #'cadr marginalia-annotators)))))
      (when (stringp result)
        (emacsvox-aural-submit
         result :module 'marginalia :occasion (if changed 'state-change 'inspection)
         :facts (and changed '(:events (state-changed)))
         :compatibility-actions
         (and changed (list (emacsvox-aural-compatibility-icon 'select-object)))))
      result)))

(defconst emacsvox-marginalia--advice
  '((marginalia--variable-value :around emacsvox-marginalia--variable-value)
    (marginalia-mode :around emacsvox--advice-marginalia-mode-around)
    (marginalia-cycle :around emacsvox--advice-marginalia-cycle-around))
  "Current Marginalia targets and their native advice functions.")

(defun emacsvox-marginalia--install-advice ()
  "Install native advice for loaded Marginalia commands."
  (dolist (entry emacsvox-marginalia--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target where function
                    '((name . emacsvox-marginalia)))))))

(with-eval-after-load 'marginalia
  (emacsvox-marginalia--install-advice))

(emacsvox-marginalia--install-advice)

(provide 'emacsvox-marginalia)

;;; emacsvox-marginalia.el ends here

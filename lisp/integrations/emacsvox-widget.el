;;; emacsvox-widget.el --- Speech enable widgets -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1995 by T. V. Raman
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: emacsvox, audio interface to emacs customized widgets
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

;; This module implements the necessary extensions to provide talking
;; widgets.

;;  required modules 

;;; Code:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-advice-editing)
(require 'voice-setup)
(require 'wid-edit)

;;;   Customize global behavior

(voice-setup-add-map
 '(
   (widget-field voice-smoothen)
   (widget-single-line-field voice-smoothen)
   (widget-button voice-bolden)
   (widget-button-pressed voice-bolden-extra)
   (widget-documentation voice-monotone-extra)
   (widget-inactive voice-smoothen)
   ))

(cl-declaim (special widget-menu-minibuffer-flag))
(setq  widget-menu-minibuffer-flag t)

;;;   helpers 

(defun emacsvox-widget--styled (text voice)
  "Apply VOICE to ordinary words in a copy of TEXT."
  (let ((copy (copy-sequence text))
        (pos 0))
    (while (< pos (length copy))
      (let ((next (next-property-change pos copy (length copy)))
            (faces (get-text-property pos emacsvox-aural-source-faces-property copy)))
        (unless (or (get-text-property pos 'personality copy)
                    (emacsvox-aural--string-style copy pos faces))
          (put-text-property pos next 'personality voice copy))
        (setq pos next)))
    copy))

(defun emacsvox-widget-label (w)
  "Construct a label for a widget.
Returns a string with appropriate personality."
  (emacsvox-widget--styled
   (format " %s " (or (widget-get w :tag) (widget-type w)))
   (voice-setup-get-voice-for-face 'widget-button)))

(defvar emacsvox-widget--move-help nil
  "Widget and Help text obtained by Emacs during a single interactive step.")

(defun emacsvox-widget--help-text (widget &optional explicit)
  "Return Help for WIDGET.  Resolve anonymous functions on EXPLICIT review."
  (when widget
    (let ((help (widget-get widget :help-echo)))
      (cond
       ((and (not explicit) (eq (car-safe emacsvox-widget--move-help) widget))
        (cdr emacsvox-widget--move-help))
       ((stringp help) help)
       ((and (or explicit (symbolp help)) (functionp help))
        (if (emacsvox-widget--masked-p widget)
            (emacsvox-widget--field-value widget)
          (let ((text (widget-apply widget :help-echo)))
            (when (stringp text) text))))))))

(defun emacsvox-widget-help-echo (w)
  "Return help-echo with appropriate personality."
  (when-let* ((help (emacsvox-widget--help-text w)))
    (emacsvox-widget--styled help 'voice-animate)))

;;;   define summarizer

(declare-function emacsvox-speak--echo-result "emacsvox-speak-status"
                  (module text facts occasion &optional icon))

(declare-function emacsvox--announce-new-message "emacsvox-advice-messages" (text))

(defun emacsvox-widget--echo (text)
  "Read TEXT live and keep marked words out of the generated notice."
  (let ((notice (emacsvox-aural--replay-copy text)))
    (if (equal notice text)
        (emacsvox-speak--echo-result 'widget notice nil 'inspection)
      (let ((emacsvox-speak-messages nil)) (message "%s" notice))
      (when (and emacsvox-speak-messages (not inhibit-message))
        (emacsvox-aural-call-with-submission
         #'emacsvox--announce-new-message :arguments (list text)
         :module 'widget :occasion 'inspection :lane 'notification)))))

(declare-function emacsvox--announce-message "emacsvox-advice-messages" (text &optional echo-area))

(defun emacsvox-widget--inspect (text requested)
  "Speak TEXT for each REQUESTED inspection.  Log only the redacted notice."
  (if (not requested)
      (emacsvox-widget--echo text)
    (let ((emacsvox-speak-messages nil))
      (message "%s" (emacsvox-aural--replay-copy text)))
    (emacsvox-aural-call-with-submission
     #'emacsvox--announce-message
     :arguments (list (string-trim (emacsvox-aural--feedback-copy text t)) emacsvox-speak-messages)
     :module 'widget :occasion 'inspection :lane 'notification)))

(defun emacsvox-widget-help ()
  "Speak help for widget under point."
  (interactive)
  (let* ((w (widget-at (point)))
         (text
          (if (not w) " Not on a widget. "
            (or (emacsvox-widget--help-text w t)
                (when-let* ((parent (widget-get w :parent))
                            (help (emacsvox-widget--help-text parent t)))
                  (format " %s to %s " (or (widget-get w :tag) (widget-type w)) help))
                (format " %s " (widget-type w))))))
    (emacsvox-widget--inspect text (called-interactively-p 'interactive))))

(defun emacsvox-widget-summarize-parent ()
  "Summarize parent of widget at point."
  (interactive)
  (let* ((w (widget-at (point)))
         (p (when w (widget-get w :parent))))
    (cond
     (p (emacsvox-widget-summarize p))
     (t (emacsvox-widget--inspect
         "Widget at point has no parent" (called-interactively-p 'interactive))))))

(defun emacsvox-widget--protected-field-p (widget)
  "Check WIDGET before its value reader removes protection and overlays."
  (when-let* ((buffer (widget-field-buffer widget)))
    (with-current-buffer buffer
      (save-restriction
        (widen)
        (let ((pos (widget-field-start widget))
              (end (widget-field-end widget)))
          (while (and (< pos end)
                      (not (or (get-char-property pos 'secret)
                               (emacsvox-aural--password-at-p pos))))
            (setq pos (next-char-property-change pos end)))
          (< pos end))))))

(defun emacsvox-widget--masked-p (widget)
  "Return non-nil if WIDGET or one of its children masks its value."
  (or (widget-get widget :secret)
      (emacsvox-widget--protected-field-p widget)
      (cl-some #'emacsvox-widget--masked-p (widget-get widget :children))))

(defun emacsvox-widget--field-text (widget)
  "Return the displayed value of WIDGET without its padding.
The widget value reader removes text properties and can reconstruct
a password from its mask.  Keep visible values, voices and redaction
marks for live speech.  Only a masked copy goes to the message log."
  (with-current-buffer (widget-field-buffer widget)
    (save-restriction
      (widen)
      (let ((text (emacsvox-aural-source-substring
                   (widget-field-start widget) (widget-field-text-end widget))))
        (emacsvox-aural--replace-property-runs
         (emacsvox-aural--replace-property-runs
          text 'emacsvox-aural--masked-password (lambda (_ _length) "hidden value") t)
         emacsvox-aural-source-invisible-property (lambda (_ _length) ""))))))

(defun emacsvox-widget--field-value (widget)
  "Return a value of WIDGET suitable for speech and the echo area."
  (cond
   ((null widget) "")
   ((widget-get widget :secret) "hidden value")
   ((widget-field-buffer widget) (emacsvox-widget--field-text widget))
   ((emacsvox-widget--masked-p widget) "hidden value")
   (t (widget-value widget))))

(defun emacsvox-widget--summary (widget)
  "Describe WIDGET without expanding a masked field or its parent value."
  (let ((help (widget-get widget :emacsvox-help)))
    (cond
     ((emacsvox-widget--masked-p widget)
      (concat (emacsvox-widget-label widget) (emacsvox-widget--field-value widget)))
     ((and help (fboundp help)) (funcall help widget)))))

(defun emacsvox-widget--present (widget &optional icon prefix)
  "Present WIDGET with ICON, optional PREFIX and summary in one request."
  (let* ((move (memq icon '(item large-movement)))
         (field (and widget (widget-field-buffer widget)))
         (type (and widget (widget-type widget)))
         (from (and widget (widget-get widget :from)))
         (icons (when icon (list icon)))
         (summary (when widget
                    (ems-with-messages-silenced
                      (cl-letf (((symbol-function 'emacsvox-icon)
                                 (lambda (cue) (push cue icons))))
                        (emacsvox-widget--summary widget)))))
         (text (if prefix (concat prefix summary) summary))
         (facts
          (append
           (cond
            (field
             (append '(:role field)
                     (when (and (not (widget-get widget :secret))
                                (= (widget-field-start widget)
                                   (widget-field-text-end widget)))
                       '(:states (empty)))))
            ((or (eq icon 'button) (and widget (widget-get widget :button-overlay)))
             '(:role button)))
           (when (eq type 'visibility)
             (if (widget-value widget) '(:visibility expanded)
               '(:visibility folded :states (folded))))
           (cond
            (move '(:events (focus-entered)))
            ((eq icon 'button) '(:events (operation-completed))))))
         (args (list :module 'widget :facts facts
                     :occasion (if move 'navigation 'inspection)
                     :interruption-policy (if tts-stop-immediately 'lane 'none)
                     :compatibility-actions
                     (mapcar #'emacsvox-aural-compatibility-icon (nreverse icons)))))
    (cond
     ((and text (not (string-blank-p text)))
      (apply #'emacsvox-aural-submit
             (if (and (markerp from) (marker-position from))
                 (propertize text emacsvox-aural-object-property
                             (list 'widget type (marker-position from)))
               text)
             args))
     (icons (apply #'emacsvox-aural-submit-actions args)))))

(defun emacsvox-widget-summarize (widget)
  "Summarize specified widget."
  (emacsvox-widget--present widget))

;;;  advice activators 

;;;   widget specific summarizers  --as per Per's suggestion

;;;   default

(defun emacsvox-widget-default-summarize (widget)
  "Fall back summarizer for all widgets"
  (let* ((inhibit-read-only t)
         (label (emacsvox-widget-label widget))
         (help-echo (emacsvox-widget-help-echo widget))
         (v  (widget-value widget))
         (value
          (cond
           ((null v) nil)
           (t (prin1-to-string v 'no-escape)))))
    (when  value
      (put-text-property 0 (length value)
                         'personality 'voice-bolden value))
    (concat label
            help-echo
            value)))

(widget-put (get 'default 'widget-type)
            :emacsvox-help 'emacsvox-widget-default-summarize)

;;;  editable field

(defun emacsvox-widget-help-editable-field (widget)
  "Summarize an editable field"
  (let* ((v (emacsvox-widget--field-value widget))
         (value (when v
                  (format " %s " v)))
         (help-echo (emacsvox-widget-help-echo widget))
         (label (emacsvox-widget-label widget)))
    (concat label
            help-echo
            value)))

(widget-put (get 'editable-field 'widget-type)
            :emacsvox-help 'emacsvox-widget-help-editable-field)

;;;  item 

(defun emacsvox-widget-help-item (widget)
  "Summarize an   item"
  (let* ((value  (widget-value widget))
         (label (emacsvox-widget-label widget))
         (help-echo (emacsvox-widget-help-echo widget)))
    (concat label
            help-echo
            (when value (format " %s " value)))))

(widget-put (get 'item 'widget-type)
            :emacsvox-help 'emacsvox-widget-help-item)

;;;  visibility 

(defun emacsvox-widget-help-visibility (widget)
  "Summarize visibility widget"
  (let* ((value (widget-value widget))
         (help-echo (emacsvox-widget-help-echo widget))
         (label (emacsvox-widget-label widget)))
    (if value
        (emacsvox-icon 'open-object)
      (emacsvox-icon 'close-object))
    (concat
     label
     (or  help-echo
          (if value " hide  " " show  ")))))

(widget-put (get 'visibility 'widget-type)
            :emacsvox-help 'emacsvox-widget-help-visibility)

;;;   push button 

(defun emacsvox-widget--button-replacement (display count beg end)
  "Read COUNT characters of DISPLAY with the marks on BEG through END."
  (let ((copy (substring display 0 count)))
    (while (< beg end)
      (when (or (get-char-property beg 'secret) (emacsvox-aural--password-at-p beg))
        (put-text-property 0 count 'secret t copy))
      (when (emacsvox-aural-voice-inaudible-p (get-char-property beg 'personality))
        (put-text-property 0 count 'personality 'inaudible copy))
      (setq beg (next-char-property-change beg end)))
    copy))

(defun emacsvox-widget--button-text (widget &optional limit)
  "Return the visible label of WIDGET and its full length, or nil off a button.
Copy at most LIMIT characters so long labels can use the caller's speech budget."
  (when-let* ((button (widget-get widget :button-overlay))
              ((overlayp button))
              (buffer (overlay-buffer button)))
    (with-current-buffer buffer
      (let ((beg (max (point-min) (overlay-start button)))
            (end (min (point-max) (overlay-end button)))
            (label (or (widget-get widget :tag) (widget-get widget :value)))
            (remaining (or limit most-positive-fixnum))
            (total 0) chunks)
        ;; Exclude the standard brackets, retaining any in the label itself.
        (when (and (stringp label) (= (- end beg) (+ 2 (length label)))
                   (eq (char-after beg) ?\[) (eq (char-before end) ?\]))
          (cl-incf beg)
          (cl-decf end))
        (while (< beg end)
          (let* ((display (get-char-property beg 'display))
                 (next (next-single-char-property-change
                        beg 'display nil (next-single-char-property-change beg 'invisible nil end))))
            (unless (invisible-p beg)
              (let* ((size (if (stringp display) (length display) (- next beg)))
                     (count (min remaining size)))
                (cl-incf total size)
                (when (> count 0)
                  (push (if (stringp display)
                            (emacsvox-widget--button-replacement display count beg next)
                          (emacsvox-aural-source-substring beg (+ beg count)))
                        chunks)
                  (cl-decf remaining count))))
            (setq beg next)))
        (let ((text (apply #'concat (nreverse chunks))))
          ;; A button can hold the original label and an unrelated private query.
          ;; The caller already supplies the cue for moving to this widget.
          (remove-list-of-text-properties
           0 (length text)
           '(button category action help-echo display auditory-icon emacsvox-aural--button-start)
           text)
          (cons text total))))))

(defun emacsvox-widget--link-text (widget &optional include-tag)
  "Use the label on WIDGET and preserve a distinct link target.
When INCLUDE-TAG is set, read a separate tag before the target."
  (let* ((tag (widget-get widget :tag))
         (value (widget-get widget :value))
         (label (car (emacsvox-widget--button-text widget))))
    (cond
     ((or (not tag) (equal tag value)) (or label value tag ""))
     (include-tag (format "%s %s" (or label tag) (or value "")))
     (t (or value "")))))

(defun emacsvox-widget-help-push-button (widget)
  "Summarize a push button."
  (let* ((visible (car (emacsvox-widget--button-text widget)))
         (label (if visible
                    (emacsvox-widget--styled
                     (concat " " visible " ") (voice-setup-get-voice-for-face 'widget-button))
                  (emacsvox-widget-label widget)))
         (help-echo (emacsvox-widget-help-echo widget))
         (context-widget (widget-get widget :widget))
         (context
          (when context-widget
            (emacsvox-widget--summary context-widget))))
    (concat label
            help-echo
            context)))

(widget-put (get 'push-button 'widget-type)
            :emacsvox-help 'emacsvox-widget-help-push-button)

;;;   link 

(defun emacsvox-widget-help-link (widget)
  "Summarize a link"
  (format "link to %s" (emacsvox-widget--link-text widget)))

(widget-put (get 'link 'widget-type)
            :emacsvox-help 'emacsvox-widget-help-link)

;;;   info-link 

(defun emacsvox-widget-help-info-link (widget)
  "Summarize an info  link"
  (format "Online help %s" (emacsvox-widget--link-text widget)))

(widget-put (get 'info-link 'widget-type)
            :emacsvox-help 'emacsvox-widget-help-info-link)

;;;   url-link 

(defun emacsvox-widget-help-url-link (widget)
  "Summarize a WWW    link"
  (format "URL %s" (emacsvox-widget--link-text widget t)))

(widget-put (get 'url-link 'widget-type)
            :emacsvox-help 'emacsvox-widget-help-url-link)

;;;   variable-link 

(defun emacsvox-widget-help-variable-link (widget)
  "Summarize a     link to a variable."
  (format "Variable %s" (emacsvox-widget--link-text widget)))

(widget-put (get 'variable-link 'widget-type)
            :emacsvox-help 'emacsvox-widget-help-variable-link)

;;;   function-link 

(defun emacsvox-widget-help-function-link (widget)
  "Summarize a     link to a function."
  (format "Display documentation for %s" (emacsvox-widget--link-text widget)))

(widget-put (get 'function-link 'widget-type)
            :emacsvox-help 'emacsvox-widget-help-function-link)

;;;   file-link 

(defun emacsvox-widget-help-file-link (widget)
  "Summarize a     link to a file."
  (format "File link %s" (emacsvox-widget--link-text widget t)))

(widget-put (get 'file-link 'widget-type)
            :emacsvox-help 'emacsvox-widget-help-file-link)

;;;   emacs-library-link 

(defun emacsvox-widget-help-emacs-library-link (widget)
  "Summarize a     link to an Emacs Library.."
  (format "Emacs library link %s" (emacsvox-widget--link-text widget t)))

(widget-put (get 'emacs-library-link 'widget-type)
            :emacsvox-help 'emacsvox-widget-help-emacs-library-link)

;;;   emacs-commentary-link 

(defun emacsvox-widget-help-emacs-commentary-link (widget)
  "Summarize a     link to a emacs commentary section.."
  (format "Commentary link %s" (emacsvox-widget--link-text widget t)))

(widget-put (get 'emacs-commentary-link 'widget-type)
            :emacsvox-help 'emacsvox-widget-help-emacs-commentary-link)

;;;   menu choice 

(defun emacsvox-widget-help-menu-choice  (widget)
  "Summarize a pull down list"
  (let* ((label (emacsvox-widget-label widget))
         (value (format " %s " (widget-get widget :value)))
         (child (car (widget-get widget :children))))
    (concat label
            " is "
            (if child
                (emacsvox-widget--summary child)
              value))))

(widget-put (get 'menu-choice 'widget-type)
            :emacsvox-help 'emacsvox-widget-help-menu-choice)

;;;   toggle   

(defun emacsvox-widget-help-toggle (widget)
  "Summarize a toggle."
  (let* (
         (help-echo
          (emacsvox-widget-help-echo widget))
         (label (emacsvox-widget-label widget))
         (value (widget-value widget)))
    (concat label
            help-echo
            (if value " is on "
              " is off "))))

(widget-put (get 'toggle 'widget-type)
            :emacsvox-help 'emacsvox-widget-help-toggle)

;;;   checklist

(defun emacsvox-widget-help-checklist  (widget)
  "Summarize a check list"
  (let* ((inhibit-read-only t)
         (label (emacsvox-widget-label widget))
         (value (widget-value widget))
         (selections (cond
                      (value (prin1-to-string value))
                      (t " no items  "))))
    (put-text-property 0  (length selections)
                       'personality 'voice-bolden selections)
    (concat label
            " has "
            selections 
            " checked ")))

(widget-put (get 'checklist 'widget-type)
            :emacsvox-help 'emacsvox-widget-help-checklist)

;;;  choice-item

(defun emacsvox-widget-help-choice-item (widget)
  "Summarize a choice item"
  (let ((value  (widget-value widget))
        (label (emacsvox-widget-label widget))
        (help-echo (emacsvox-widget-help-echo widget)))
    (concat  label
             help-echo
             (when value (format " %s " value))
             " is "
             (emacsvox-widget--summary (widget-get widget :parent)))))

(widget-put (get 'choice-item 'widget-type)
            :emacsvox-help 'emacsvox-widget-help-choice-item)

;;;  checkbox

(defun emacsvox-widget-help-checkbox (widget)
  "Summarize a checkbox"
  (let* ((value (widget-value widget))
                                        ;sibling has the label
         (sibling (widget-get-sibling widget))
         (label (if sibling
                    (emacsvox-widget-label sibling)
                  (emacsvox-widget-label widget))))
    (concat 
     label 
     (if value "checked" "unchecked"))))

(widget-put (get 'checkbox 'widget-type)
            :emacsvox-help 'emacsvox-widget-help-checkbox)

;;;  radio-button

(defun emacsvox-widget-help-radio-button (widget)
  "Summarize a radio button"
  (let* ((value (widget-value widget))
         (sibling (widget-get-sibling widget))
         (label (if sibling
                    (emacsvox-widget-label sibling)
                  (emacsvox-widget-label widget))))
    (concat label
            " is "
            (if value
                " pressed "
              " not pressed "))))

(widget-put (get 'radio-button 'widget-type)
            :emacsvox-help 'emacsvox-widget-help-radio-button)

;;;  radio-button-choice

(defun emacsvox-widget-help-radio-button-choice  (widget)
  "Summarize a radio group "
  (let* ((inhibit-read-only t)
         (value (widget-value widget))
         (label (emacsvox-widget-label widget))
         (choice (widget-get widget :choice))
         (selected
          (cond
           (choice (widget-get choice :tag))
           (t (if value 
                  (prin1-to-string value)
                " no item ")))))
    (put-text-property 0  (length selected)
                       'personality 'voice-bolden selected)
    (concat label
            " is "
            selected)))

(widget-put (get 'radio-button-choice 'widget-type)
            :emacsvox-help 'emacsvox-widget-help-radio-button-choice)

;;;  editable-list

(defun emacsvox-widget-help-editable-list (widget)
  "Summarize a editable list"
  (let ((inhibit-read-only t)
        (value (prin1-to-string (widget-value widget)))
        (label (emacsvox-widget-label widget))
        (help-echo (emacsvox-widget-help-echo widget)))
    (when value
      (put-text-property 0 (length value)
                         'personality 'voice-bolden value))
    (concat label
            help-echo
            (or value ""))))

(widget-put (get 'editable-list 'widget-type)
            :emacsvox-help 'emacsvox-widget-help-editable-list)

;;;   Widget motion

;; avoid redundant message speech output

(defun emacsvox--advice-widget-echo-help-around
    (original &rest arguments)
  "Call ORIGINAL once with help-echo messages silenced."
  (ems-with-messages-silenced
    ;; Emacs logs the Help before returning it, even with `inhibit-message'.
    ;; Keep the original answer for live speech and log only a safe copy.
    (let* ((widget (widget-at (car arguments)))
           (help (and widget (widget-get widget :help-echo)))
           (protected (and help (not (stringp help))
                           (emacsvox-widget--masked-p widget)))
           (text (let ((message-log-max nil)) (apply original arguments))))
      ;; Computed Help can include an unmarked copy of a masked value.
      (when (and message-log-max help (not protected) (stringp text))
        (message "%s" (emacsvox-aural--replay-copy text)))
      (when (and emacsvox-widget--move-help widget)
        (setq emacsvox-widget--move-help
              (cons widget (and (not protected) (stringp text) text))))
      text)))

(advice-add
 'widget-echo-help :around #'emacsvox--advice-widget-echo-help-around
 '((name . emacsvox)))

(defvar emacsvox-aural-submission-module)
(declare-function emacsvox-speak--present-physical-line "emacsvox-speak")

(defun emacsvox-widget--line-boundary (start preferred)
  "Read the line at START or end, preferring field PREFERRED at a shared edge."
  (let* ((emacsvox-aural-submission-module 'widget)
         ;; Adjacent fields can share a position.  `widget-field-find' signals
         ;; an error there, and `widget-at' can already refer to the next field.
         (contains-point (lambda (w)
                           (and (eq (current-buffer) (widget-field-buffer w))
                                (<= (widget-field-start w) (point) (widget-field-end w)))))
         (field (if (and (widgetp preferred) (funcall contains-point preferred))
                    preferred
                  (cl-find-if contains-point widget-field-list))))
    (save-excursion
      (save-restriction
        (when field
          (let ((beg (widget-field-start field))
                (end (widget-field-text-end field)))
            (when (and (<= (line-beginning-position) beg)
                       (= (point) (if start beg end)) (<= end (line-end-position)))
              (let ((emacsvox-speak-messages nil))
                (message "Moved to %s of text field %s" (if start "start" "end")
                         (emacsvox-aural--replay-copy (emacsvox-widget--field-value field)))))
            (narrow-to-region (max (point-min) beg)
                              (max (point-min) (min (point-max) end)))))
        (emacsvox-speak--present-physical-line
         nil (cond
              (start (list (emacsvox-aural-compatibility-icon 'select-object)))
              ;; The line reader already cues Right on an after-string.
              ((not (and (get-char-property (point) 'after-string)
                         (not (get-char-property (point) 'before-string))))
               (list (emacsvox-aural-compatibility-icon 'right 'after))))
         (list 'widget 'line (line-beginning-position)))))))

(defun emacsvox--advice-widget-beginning-of-line-after (&rest _)
  "Read the line reached by a direct widget start command."
  (when (ems-interactive-p 'widget-beginning-of-line)
    (emacsvox-widget--line-boundary t (widget-field-at (point)))))

(advice-add
 'widget-beginning-of-line :after
 #'emacsvox--advice-widget-beginning-of-line-after
 '((name . emacsvox)))

(defun emacsvox--advice-widget-end-of-line-around (original &rest arguments)
  "Read the field line reached by ORIGINAL with ARGUMENTS."
  (if (not (ems-interactive-p 'widget-end-of-line))
      (apply original arguments)
    (let ((field (widget-field-at (point))))
      (prog1 (apply original arguments)
        (emacsvox-widget--line-boundary nil field)))))

(advice-add
 'widget-end-of-line :around
 #'emacsvox--advice-widget-end-of-line-around
 '((name . emacsvox)))

(defvar emacsvox--message-presenter)

(defun emacsvox-widget--move (command original arguments)
  "Present the final widget of COMMAND after ORIGINAL handles ARGUMENTS.
Emacs resolves Help while moving.  Keep that answer for this step
only, including a nil answer, since the next call may differ."
  (if (not (ems-interactive-p command))
      (apply original arguments)
    (let* ((emacsvox-widget--move-help 'pending)
           (outer emacsvox--message-presenter)
           (only nil)
           (emacsvox--message-presenter
            (lambda (args result)
              (if (equal (car args) "Only one tabable widget")
                  (setq only t)
                (and outer (funcall outer args result))))))
      (prog1 (apply original arguments)
        (when-let* ((widget (widget-at (point))))
          (if only
              (emacsvox-widget--present widget nil "Only one field or button. ")
            (emacsvox-widget--present widget 'item)))))))

(defun emacsvox--advice-widget-forward-around (original &rest arguments)
  "Read the field or button reached by ORIGINAL with ARGUMENTS."
  (emacsvox-widget--move 'widget-forward original arguments))

;; A mode such as Notmuch Hello can describe its own fields.  Let that
;; reader claim an interactive step first, in either load order.
(advice-add
 'widget-forward :around #'emacsvox--advice-widget-forward-around
 '((name . emacsvox) (depth . 10)))

(defun emacsvox--advice-widget-backward-around (original &rest arguments)
  "Read the field or button reached by ORIGINAL with ARGUMENTS."
  (emacsvox-widget--move 'widget-backward original arguments))

(advice-add
 'widget-backward :around #'emacsvox--advice-widget-backward-around
 '((name . emacsvox) (depth . 10)))

(defun emacsvox--advice-widget-kill-line-around (original &rest arguments)
  "Report the part deleted from the field by ORIGINAL with ARGUMENTS.
When the next line starts inside the field, Widget delegates to the
interactive line kill, which already reports its own deletion."
  (let ((field (widget-field-find (point)))
        (emacsvox-aural-submission-module
         (or emacsvox-aural-submission-module 'widget)))
    (if (and field (< (widget-field-end field) (line-beginning-position 2)))
        (emacsvox--deletion-around 'widget-kill-line original arguments)
      (apply original arguments))))

(advice-add
 'widget-kill-line :around #'emacsvox--advice-widget-kill-line-around
 '((name . emacsvox)))

;;;   activating widgets:

(defun emacsvox--advice-widget-button-press-around
    (original pos &rest arguments)
  "Present same-buffer widget activation around ORIGINAL at POS.
Destination-specific feedback owns activation that changes buffers."
  (let ((inhibit-read-only t)
        (widget (widget-at pos)))
    (cond
     ((not widget)
      (apply original pos arguments))
     ((and (eq major-mode 'eww-mode)
           (bound-and-true-p emacsvox-we-url-executor)
           (functionp emacsvox-we-url-executor))
      (emacsvox-icon 'button)
      (call-interactively 'emacsvox-we-url-expand-and-execute)
      nil)
     (t
      (let ((old-buffer (current-buffer))
            (old-position (point))
            (result (apply original pos arguments)))
        (cond
         ((not (eq old-buffer (current-buffer))))
         ((= old-position (point))
          (emacsvox-widget--present
           (and (<= (point-min) pos (point-max)) (widget-at pos)) 'button))
         ((widget-at (point))
          (emacsvox-widget--present (widget-at (point)) 'large-movement))
         (t
          (let ((emacsvox-aural-submission-module 'widget))
            (emacsvox-speak--present-physical-line
             nil (list (emacsvox-aural-compatibility-icon 'large-movement))
             (list 'widget 'line (line-beginning-position))))))
        result)))))

(advice-add
 'widget-button-press :around
 #'emacsvox--advice-widget-button-press-around
 '((name . emacsvox)))

;;;   Interactively summarize a widget and its parents.

(defun emacsvox-widget-summarize-widget-under-point (&optional level)
  "Summarize a widget if any under point.
Optional interactive prefix specifies how many levels to go up from current
widget before summarizing."
  (interactive "P")
  (let ((widget (widget-at (point)))
        (steps (if level (prefix-numeric-value level) 0)))
    (while (and widget (> steps 0))
      (setq widget (widget-get widget :parent))
      (cl-decf steps))
    (if widget (emacsvox-widget-summarize widget)
      (message "No widget under point"))))

(defun emacsvox-widget-browse-widget-interactively ()
  "Allows you to browse a widget"
  (interactive)
  (let ((level 0)
        (continue t))
    (emacsvox-widget-summarize-widget-under-point)
    (while continue
      (pcase (read-char)
        (?q (setq continue nil)
            (message "exiting widget browser"))
        (?u (emacsvox-widget-summarize-widget-under-point (cl-incf level)))
        (?d (if (zerop level)
                (message "Leaf widget")
              (emacsvox-widget-summarize-widget-under-point (cl-decf level))))
        (key
         (unless (eq key ?.) (read-key-sequence "Press any key to continue"))
         (emacsvox-widget-summarize-widget-under-point level))))))

;;;  work around widget problems

(defun emacsvox--advice-widget-convert-text-around
    (original type from to &rest arguments)
  "Preserve each explicit voice in the text converted by ORIGINAL."
  (let ((inhibit-read-only t)
        (pos from)
        voices)
    (while (< pos to)
      (let ((next (next-single-property-change pos 'personality nil to))
            (voice (get-text-property pos 'personality)))
        (when voice (push (list pos next voice) voices))
        (setq pos next)))
    (prog1 (apply original type from to arguments)
      (dolist (span voices)
        (pcase-let ((`(,start ,end ,voice) span))
          (when (text-property-not-all start end 'personality voice)
            (with-silent-modifications
              (put-text-property start end 'personality voice))))))))

(advice-add
 'widget-convert-text :around
 #'emacsvox--advice-widget-convert-text-around
 '((name . emacsvox)))

;;;  Field keymaps

(defun emacsvox--advice-widget-setup-after (&rest _)
  "Keep the speech prefix and field commands available in widgets."
  ;; Customize installs a copy for every editable field.  It can make
  ;; the copy before widget setup installs the speech bindings.
  (cl-loop for map in (list widget-field-keymap widget-text-keymap
                            (bound-and-true-p custom-field-keymap)) do
           (when (keymapp map)
             (define-key map emacsvox-prefix 'emacsvox-keymap)
             (emacsvox-keymap--bind-recovery map 'widget-end-of-line t)
             (define-key map "\350" 'emacsvox-widget-help)
             (define-key map "\360" 'emacsvox-widget-summarize-parent)
             (define-key map "\215"
                         'emacsvox-widget-update-from-minibuffer))))

(advice-add
 'widget-setup :after #'emacsvox--advice-widget-setup-after
 '((name . emacsvox)))

;;;  augment widgets 

(defun emacsvox-widget-update-from-minibuffer (pos)
  "Sets widget at `pos' by invoking its prompter."
  (interactive "d")
  (let* ((w (or (widget-at pos) (user-error "No widget at point")))
         (tag (widget-get w :tag))
         (value
          (cond
           ((widget-get w :secret)
            (widget-apply w :value-to-external
                          (read-passwd (format "%s: " (or tag "Value"))
                                       nil (widget-apply w :value-get))))
           ((emacsvox-widget--masked-p w)
            (if (widget-field-buffer w)
                (user-error "Edit protected text in the field")
              (user-error "Edit the masked fields individually")))
           (t (widget-apply w :prompt-value tag (widget-value w) nil)))))
    (widget-value-set w value)
    (widget-setup)
    (widget-apply w :notify w)
    (emacsvox-widget-summarize w)))

(cl-declaim (special widget-keymap
                     widget-field-keymap
                     widget-text-keymap))

;;;  voice widgets 

(define-widget 'voice  'menu-choice
  "Widget for selecting a voice.")

(define-widget 'personality 'item
  "Individual voice in a voice selector.")

;; The DECtalk table supplies the generic voice names for this widget.
(defvar dectalk-voice-table)

(defun emacsvox-widget-create-voice-selector ()
  "Create a suitable voice selector widget."
  (require 'dectalk-voices)
  (let ((w (widget-create 'voice :tag "voices")))
    (widget-put w :args
                (cl-loop for key being the hash-keys of dectalk-voice-table
                         collect (list 'personality :value key)))
    w))

(provide  'emacsvox-widget)

;;; emacsvox-widget.el ends here

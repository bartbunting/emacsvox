;;; emacsvox-custom.el --- Speech enable custom  -*- lexical-binding: t; -*- 

;; Copyright (c) 1995 -- 2024, T. V. Raman
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, Speak, Spoken Output, custom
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
;; Advise custom to speak.
;; most of the work is actually done by emacsvox-widget.el
;; which speech-enables the widget libraries.
;;; Code:

;;; Dependencies and declarations:

(require 'emacsvox-preamble)
(require 'cus-edit)

;;;  advice

(defmacro emacsvox-custom--define-advice (target where &rest body)
  "Define direct WHERE advice for interactive Customize TARGET."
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

(defvar emacsvox--batch-save-observer)

(defun emacsvox-custom--states ()
  "Return the displayed states without inspecting any option values."
  (mapcar (lambda (widget) (widget-get widget :custom-state)) custom-options))

(defun emacsvox-custom--settings-file-p ()
  "Return non-nil when the current buffer visits the customization file."
  (let ((file (custom-file t)))
    (and file buffer-file-name (file-equal-p buffer-file-name file))))

(defun emacsvox-custom--change (target original arguments icon text)
  "Confirm an edit or write made by TARGET with ICON and TEXT.
Call ORIGINAL with ARGUMENTS once.  Customize can return nil whether
you decline the question or save the settings."
  (if (not (ems-interactive-p target))
      (apply original arguments)
    (let* ((before (emacsvox-custom--states))
           (save (eq target 'Custom-save))
           written
           (emacsvox--batch-save-observer
            (if (not save) emacsvox--batch-save-observer
              (lambda ()
                (when (emacsvox-custom--settings-file-p) (setq written t))))))
      (prog1 (apply original arguments)
        (let ((changed (not (equal before (emacsvox-custom--states)))))
          (when (if save written changed)
            (emacsvox-aural-submit
             (if changed text "Saved customizations.")
             :module 'custom :occasion 'state-change
             :facts '(:events (operation-completed))
             :compatibility-actions (list (emacsvox-aural-compatibility-icon icon)))))))))

(defun emacsvox--advice-Custom-reset-current-around (original &rest arguments)
  "Confirm resetting edited text to current values."
  (emacsvox-custom--change 'Custom-reset-current original arguments
                           'item "Reset current"))

(defun emacsvox--advice-Custom-reset-saved-around (original &rest arguments)
  "Confirm restoring saved values."
  (emacsvox-custom--change 'Custom-reset-saved original arguments
                           'unmodified-object "Reset to saved"))

(defun emacsvox--advice-Custom-reset-standard-around (original &rest arguments)
  "Confirm erasing customizations."
  (emacsvox-custom--change 'Custom-reset-standard original arguments
                           'delete-object "Erase customization"))

(defun emacsvox--advice-Custom-set-around (original &rest arguments)
  "Confirm settings applied to the current session."
  (emacsvox-custom--change 'Custom-set original arguments
                           'button "Set for current session"))

(defun emacsvox--advice-Custom-save-around (original &rest arguments)
  "Confirm settings written to the customization file."
  (emacsvox-custom--change 'Custom-save original arguments
                           'save-object "Set and saved"))

(dolist (target '(Custom-reset-current Custom-reset-saved Custom-reset-standard
                  Custom-set Custom-save))
  (let ((function (intern (format "emacsvox--advice-%s-around" target))))
    (advice-add target :around function `((name . ,function)))))

(emacsvox-custom--define-advice Custom-buffer-done :after
  (emacsvox-icon 'close-object)
  (emacsvox-speak-line))

(emacsvox-custom--define-advice custom-save-all :after
  (emacsvox-icon 'save-object)
  (message "Saved customizations."))

(declare-function emacsvox-speak--echo-result "emacsvox-speak-status"
                  (module text facts occasion &optional icon))
(defvar emacsvox-last-message)

(defun emacsvox--advice-customize-save-customized-around
    (original &rest arguments)
  "Quiet intermediate messages and confirm each interactive save by ORIGINAL."
  (let* ((requested (ems-interactive-p 'customize-save-customized))
         written
         (emacsvox--batch-save-observer
          (if (not requested) emacsvox--batch-save-observer
            (lambda ()
              (when (emacsvox-custom--settings-file-p) (setq written t))))))
    (prog1 (let ((tts-quiet t)) (apply original arguments))
      (when written
        (let ((text "Saved customizations."))
          (cl-flet ((report ()
                      (emacsvox-speak--echo-result
                       'custom text '(:events (operation-completed))
                       'state-change 'save-object)))
            (if (equal (bound-and-true-p emacsvox-last-message) text)
                (let ((emacsvox-last-message nil)) (report))
              (report))))))))

(advice-add
 'customize-save-customized :around
 #'emacsvox--advice-customize-save-customized-around
 '((name . emacsvox--advice-customize-save-customized-around)))

(defun emacsvox-custom--advice-customize-after (&rest _)
  "Open and speak the first group after interactive `customize'."
  (when (ems-interactive-p 'customize)
    (emacsvox-custom--goto-section 'group 'open-object)))

;; Replace the generic core feedback carrying this same stable name.
(advice-add
 'customize :after
 #'emacsvox-custom--advice-customize-after
 '((name . emacsvox)))

(emacsvox-custom--define-advice customize-group :after
  (emacsvox-custom--goto-section 'group 'open-object))

(emacsvox-custom--define-advice customize-browse :after
  (emacsvox-icon 'open-object)
  (emacsvox-speak-mode-line))

(defvar emacsvox-aural-submission-module)
(declare-function emacsvox-speak--present-physical-line "emacsvox-speak")

(defun emacsvox-custom--protect-field (field &rest _)
  "Mark the editable FIELD of a sensitive option for redaction in records.
Customize puts its value first in the list of children.  The other
children include the comment, which is independent of the value."
  (when (and (derived-mode-p 'Custom-mode) (not (widget-get field :secret)))
    (let ((child field) (parent (widget-get field :parent)))
      (while (and parent (not (eq (widget-type parent) 'custom-variable)))
        (setq child parent parent (widget-get parent :parent)))
      (when (and parent (eq child (car (widget-get parent :children)))
                 (get (widget-get parent :value) 'emacsvox-sensitive))
        ;; This overlay follows edits.  Widget's own :secret option
        ;; would replace the displayed characters as well.
        (overlay-put (widget-get field :field-overlay) 'secret t)))))

(advice-add 'widget-specify-field :after #'emacsvox-custom--protect-field)

(defun emacsvox-custom--open-option (symbol)
  "Read the option Customize displayed for SYMBOL, including aliases."
  (when-let* ((widget (cl-find (indirect-variable symbol) custom-options
                               :key (lambda (w) (widget-get w :value))))
              (start (widget-get widget :from))
              ((eq (marker-buffer start) (current-buffer)))
              ((<= (point-min) start (point-max))))
    (goto-char start)
    (beginning-of-line)
    (let ((emacsvox-aural-submission-module 'custom))
      (emacsvox-speak--present-physical-line
       nil (list (emacsvox-aural-compatibility-icon 'open-object))
       (list 'custom 'option (marker-position start))))))

(defmacro emacsvox-custom--define-option-advice (target)
  "Define direct after advice for option-opening TARGET."
  (let ((function
         (intern (format "emacsvox--advice-%s-after" target))))
    `(progn
       (defun ,function (symbol &rest _)
         ,(format "Report the option opened by `%s'." target)
         (when (ems-interactive-p ',target)
           (emacsvox-custom--open-option symbol)))
       (advice-add
        ',target :after #',function
        '((name . ,function))))))

(emacsvox-custom--define-option-advice customize-option)
(emacsvox-custom--define-option-advice customize-variable)

(emacsvox-custom--define-advice customize-apropos :after
  (emacsvox-icon 'open-object)
  (forward-line 0)
  (emacsvox-speak-line))

(defun emacsvox-custom--group-heading ()
  "Find the displayed group heading after any parent links."
  (when-let* ((widget (cl-find 'custom-group custom-options :key #'widget-type))
              (sample (widget-get widget :sample-overlay))
              ((eq (overlay-buffer sample) (current-buffer)))
              (start (overlay-start sample))
              ((<= (point-min) start (point-max))))
    start))

(emacsvox-custom--define-advice Custom-goto-parent :after
  ;; Customize restores the calling buffer while the window shows the parent.
  (unless (eq (current-buffer) (window-buffer))
    (with-current-buffer (window-buffer)
      (when (derived-mode-p 'Custom-mode)
        (save-excursion
          (when-let* ((start (emacsvox-custom--group-heading))) (goto-char start))
          (let ((emacsvox-aural-submission-module 'custom))
            (emacsvox-speak--present-physical-line
             nil (list (emacsvox-aural-compatibility-icon 'large-movement))
             (list 'custom 'group (line-beginning-position)))))))))

(emacsvox-custom--define-advice Custom-newline :after
  (emacsvox-icon 'button))

;;;  custom hook

(add-hook 'Custom-mode-hook
          
          #'(lambda nil
              (emacsvox-pronounce-refresh-pronunciations)))

;;;  define voices
(voice-setup-add-map
 '(
   (custom-variable-obsolete voice-monotone-extra)
   (custom-group-subtitle  voice-smoothen)
   (custom-themed voice-brighten)
   (custom-visibility voice-annotate)
   (custom-button voice-bolden)
   (custom-button-pressed voice-bolden-extra)
   (custom-button-pressed-unraised voice-bolden-extra)
   (custom-button-mouse voice-bolden-medium)
   (custom-button-unraised voice-smoothen)
   (custom-changed voice-smoothen)
   (custom-comment voice-monotone-medium)
   (custom-comment-tag voice-monotone-extra)
   (custom-documentation voice-brighten-medium)
   (custom-face-tag voice-lighten)
   (custom-group-tag voice-bolden)
   (custom-group-tag-1 voice-lighten-medium)
   (custom-invalid voice-animate-extra)
   (custom-link voice-bolden)
   (custom-modified voice-lighten-medium)
   (custom-rogue voice-bolden-and-animate)
   (custom-modified voice-lighten-medium)
   (custom-saved voice-smoothen-extra)
   (custom-set voice-smoothen-medium)
   (custom-state voice-smoothen)
   (custom-variable-button voice-animate)
   (custom-variable-tag voice-bolden-medium)))

;;;   custom navigation

(defvar emacsvox-custom-group-regexp
  "^/-"
  "Pattern identifying start of custom group.")

(defvar emacsvox-custom-toolbar-regexp
  "^Operate on everything in this buffer:"
  "Pattern that identifies toolbar section.")

(defun emacsvox-custom--first-widget (widgets)
  "Return the first accessible start in WIDGETS in display order."
  (let (first)
    (dolist (widget widgets first)
      (let ((start (widget-get widget :from)))
        (when (and (markerp start) (eq (marker-buffer start) (current-buffer))
                   (<= (point-min) start (point-max))
                   (or (null first) (< start first)))
          (setq first (marker-position start)))))))

(defun emacsvox-custom--goto-section (section icon)
  "Read SECTION with ICON, using Customize's widgets in either layout."
  (when (derived-mode-p 'Custom-mode)
    (let* ((toolbar (eq section 'toolbar))
           (start (or (if toolbar
                          (emacsvox-custom--first-widget custom-command-buttons)
                        (or (emacsvox-custom--group-heading)
                            (emacsvox-custom--first-widget custom-options)))
                      (save-excursion
                        (goto-char (point-min))
                        (re-search-forward
                         (if toolbar emacsvox-custom-toolbar-regexp
                           emacsvox-custom-group-regexp) nil t))))
           (emacsvox-aural-submission-module 'custom))
      (when start
        (goto-char start)
        (beginning-of-line)
        (emacsvox-speak--present-physical-line
         nil (list (emacsvox-aural-compatibility-icon icon))
         (list 'custom section (point)))))))

(defun emacsvox-custom-goto-group ()
  "Jump to custom group when in a customization buffer."
  (interactive)
  (emacsvox-custom--goto-section 'group 'large-movement))

(defun emacsvox-custom-goto-toolbar ()
  "Jump to custom toolbar when in a customization buffer."
  (interactive)
  (emacsvox-custom--goto-section 'toolbar 'large-movement))

;;;   bind emacsvox commands 

(cl-declaim (special custom-mode-map))
(define-key custom-mode-map "E" 'Custom-reset-standard)
(define-key custom-mode-map "r" 'Custom-reset-current)
(define-key custom-mode-map "R" 'Custom-reset-saved)
(define-key custom-mode-map "s" 'Custom-set)
(define-key  custom-mode-map "S" 'Custom-save)

(define-key custom-mode-map "," 'backward-paragraph)
(define-key custom-mode-map "." 'forward-paragraph)
(define-key custom-mode-map  "\M-t" 'emacsvox-custom-goto-toolbar)
(define-key custom-mode-map  "\M-g"
            'emacsvox-custom-goto-group)

;;;  augment custom widgets

(provide 'emacsvox-custom)

;;; emacsvox-custom.el ends here

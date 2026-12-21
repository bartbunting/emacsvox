;;; emacsvox-dictionary.el --- dictionaries  -*- lexical-binding: t; -*- 

;; Copyright (C) 1995 -- 2024, T. V. Raman<tv.raman.tv@gmail.com>
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, Audio Desktop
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
;; Speech-enables emacs client for accessing dictionary
;; server at dict.org:2628
;;; Code:

;;; Dependencies and declarations:

(require 'emacsvox-preamble)
(require 'dictionary)
(require 'emacsvox-aural-submission)

(declare-function emacsvox-speak--destination "emacsvox-speak-status")
(declare-function emacsvox-speak--present-physical-line "emacsvox-speak")

;;;  Advice interactive commands to speak.

(defun emacsvox--advice-dictionary-after (&rest _)
  "Read the Dictionary window after it opens."
  (when (and (ems-interactive-p 'dictionary) (derived-mode-p 'dictionary-mode))
    (let ((emacsvox-aural-submission-module 'dictionary))
      (emacsvox-speak--destination 'open-object 'all))))

(advice-add 'dictionary :after #'emacsvox--advice-dictionary-after)

(defun emacsvox--advice-dictionary-close-around (original &rest args)
  "Read the destination after ORIGINAL restores the window layout using ARGS."
  ;; Dictionary calls itself from its kill hook before restoring the windows.
  (if (not (and (ems-interactive-p 'dictionary-close)
                (derived-mode-p 'dictionary-mode)))
      (apply original args)
    (let ((source (current-buffer)))
      (prog1 (apply original args)
        (when (and (not (buffer-live-p source)) (not (eq source (window-buffer))))
          (let ((emacsvox-aural-submission-module 'dictionary))
            (emacsvox-speak--destination 'close-object 'all)))))))

(advice-add 'dictionary-close :around
            #'emacsvox--advice-dictionary-close-around)

(defun emacsvox-dictionary--chooser (object)
  "Read the heading of the chooser for OBJECT before a choice is made."
  (when (derived-mode-p 'dictionary-mode)
    (let ((emacsvox-aural-submission-module 'dictionary)
          (emacsvox-aural-submission-facts '(:role heading :events (focus-entered))))
      (save-excursion
        (when (and (markerp dictionary-marker)
                   (eq (marker-buffer dictionary-marker) (current-buffer)))
          (goto-char dictionary-marker))
        (emacsvox-speak--present-physical-line
         nil (list (emacsvox-aural-compatibility-icon 'select-object)) object)))))

(defun emacsvox--advice-dictionary-select-dictionary-after (&rest _)
  "Identify the dictionary chooser."
  (when (ems-interactive-p 'dictionary-select-dictionary)
    (emacsvox-dictionary--chooser 'dictionary-databases)))

(advice-add 'dictionary-select-dictionary :after
            #'emacsvox--advice-dictionary-select-dictionary-after)

(defun emacsvox--advice-dictionary-select-strategy-after (&rest _)
  "Identify the matching strategy chooser."
  (when (ems-interactive-p 'dictionary-select-strategy)
    (emacsvox-dictionary--chooser 'dictionary-strategies)))

(advice-add 'dictionary-select-strategy :after
            #'emacsvox--advice-dictionary-select-strategy-after)

(defun emacsvox-dictionary--choose (original choice &rest args)
  "Name CHOICE after ORIGINAL accepts it.  ARGS can request Details."
  (if (or (car args) (not (ems-interactive-p 'push-button)))
      (apply original choice args)
    (let* ((button (button-at (point)))
           (dictionary (consp choice))
           (label (cond
                   ((and button (equal choice (button-get button 'data)))
                    (emacsvox-aural--feedback-copy
                     (emacsvox-aural-source-substring
                      (button-start button) (button-end button))))
                   (dictionary (cdr choice))
                   (t choice)))
           (name (if (string-match "\\`[*!]: +" label)
                     (substring label (match-end 0)) label))
           (text (concat (if dictionary "Selected dictionary " "Selected strategy ") name)))
      (remove-text-properties 0 (length text) '(auditory-icon nil) text)
      ;; Restoring history replaces the chooser before the confirmation.
      (prog1 (let ((emacsvox-speak-messages nil)) (apply original choice args))
        (emacsvox-aural-submit
         (propertize text emacsvox-aural-object-property
                     (if dictionary 'dictionary-databases 'dictionary-strategies))
         :module 'dictionary :occasion 'state-change
         :facts '(:role button :events (operation-completed))
         :compatibility-actions (list (emacsvox-aural-compatibility-icon 'button)))))))

(advice-add 'dictionary-set-dictionary :around #'emacsvox-dictionary--choose)
(advice-add 'dictionary-set-strategy :around #'emacsvox-dictionary--choose)

(defun emacsvox--advice-dictionary-search-after (&rest _)
  "speak."
  (when (ems-interactive-p 'dictionary-search)
    (emacsvox-icon 'search-hit) (emacsvox-speak-line)))

(advice-add 'dictionary-search :after
            #'emacsvox--advice-dictionary-search-after)

(defun emacsvox--advice-dictionary-lookup-definition-after (&rest _)
  "speak."
  (when (ems-interactive-p 'dictionary-lookup-definition)
    (emacsvox-icon 'search-hit) (emacsvox-speak-line)))

(advice-add 'dictionary-lookup-definition :after
            #'emacsvox--advice-dictionary-lookup-definition-after)

(defun emacsvox--advice-dictionary-match-words-after (&rest _)
  "speak."
  (when (ems-interactive-p 'dictionary-match-words)
    (emacsvox-icon 'search-hit) (emacsvox-speak-line)))

(advice-add 'dictionary-match-words :after
            #'emacsvox--advice-dictionary-match-words-after)

(defun emacsvox--advice-dictionary-previous-after (&rest _)
  "speak."
  (when (ems-interactive-p 'dictionary-previous)
    (emacsvox-icon 'large-movement) (emacsvox-speak-line)))

(advice-add 'dictionary-previous :after
            #'emacsvox--advice-dictionary-previous-after)

(provide 'emacsvox-dictionary)

;;; emacsvox-dictionary.el ends here

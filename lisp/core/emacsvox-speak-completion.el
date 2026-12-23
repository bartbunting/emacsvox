;;; emacsvox-speak-completion.el --- Completion reading and navigation -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Spoken Output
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

;; Completion reading and navigation.
;; The core speech facade retains activation in its established order.

;;; Code:

(require 'cl-lib)
(require 'minibuffer)
(require 'emacsvox-completion-field)
(require 'tts-speak)
(require 'emacsvox-aural-source)

(declare-function emacsvox-speak-line "emacsvox-speak" (&optional arg))
(declare-function emacsvox-icon "emacsvox-sounds" (icon))

;;;  Completion helper:

(defvar-local emacsvox-speak-completion--order nil
  "Original candidate strings and their positions in this completion list.")

(defun emacsvox-speak-completion--remember-order (choices &rest _)
  "Remember the order of CHOICES displayed by `display-completion-list'.
Vertical columns reorder the buffer, and groups can display identical
labels for different choices.  Emacs keeps each original string in
`completion--string', including on rows inserted later while scrolling."
  (when (buffer-live-p standard-output)
    (with-current-buffer standard-output
      (let ((order (make-hash-table :test #'eq :weakness 'key))
            (index 0) previous)
        (dolist (item choices)
          ;; The renderer collapses consecutive duplicates.
          (unless (equal item previous)
            (let ((key (if (consp item) (car item) item)))
              (puthash key (if (gethash key order) 'ambiguous index) order))
            (setq previous item)
            (cl-incf index)))
        (setq emacsvox-speak-completion--order order)))))

(defun emacsvox-speak-completion--index (position)
  "Return the unambiguous zero-based index of the choice at POSITION."
  (when-let* ((order emacsvox-speak-completion--order)
              (key (or (get-text-property position 'completion--string)
                       (and (> position (point-min))
                            (get-text-property (1- position) 'completion--string))))
              (index (gethash key order)))
    (when (integerp index) index)))

(defun emacsvox-speak-completion--candidate (position)
  "Return the displayed candidate at or just before POSITION without moving."
  (when-let* ((inside (cond
                       ((get-text-property position 'completion--string) position)
                       ((and (> position (point-min))
                             (get-text-property (1- position) 'completion--string))
                        (1- position)))))
    (emacsvox-aural-source-substring
     (or (previous-single-property-change (1+ inside) 'completion--string)
         (point-min))
     (or (next-single-property-change inside 'completion--string) (point-max)))))

(defun emacsvox-speak-completion--window ()
  "Find an existing completion window without requesting a new list.
Once point is in the list, its reference buffer can be a different
window's buffer.  Asking for minibuffer help there can report no match."
  (if (derived-mode-p 'completion-list-mode)
      (get-buffer-window (current-buffer) 'visible)
    (when-let* ((window (get-buffer-window "*Completions*" 'visible)))
      (let ((reference (buffer-local-value 'completion-reference-buffer
                                           (window-buffer window))))
        (when (or (null reference) (eq reference (current-buffer)))
          window)))))

(defun emacsvox-speak-completions-if-available ()
  "Review the selected completion or preview the first without selecting it.
Report when typing in the minibuffer has cleared the selection.
Read the current line when no completion window is visible."
  (interactive)
  (if-let* ((source (current-buffer))
            (window (emacsvox-speak-completion--window)))
      (with-current-buffer (window-buffer window)
        (let* ((position (window-point window))
               (selected (emacsvox-speak-completion--candidate position))
               (first (unless selected
                        (text-property-not-all
                         (point-min) (point-max) 'completion--string nil)))
               (tts-chunk-separator-syntax tts-chunk-separator-syntax))
          (tts-chunk-on-white-space-and-punctuations)
          (tts-with-punctuations 'all
            (cond
             ;; A direct choice in the list accepts a match just before
             ;; point.  Return from the minibuffer treats it as deselected.
             ((and selected (minibufferp source t)
                   (not (get-text-property position 'completion--string)))
              (emacsvox-aural-submit
               "No selection" :module 'completion :occasion 'navigation
               :facts '(:role candidate :completion-index -1)))
             (selected
              (emacsvox-aural-submit
               selected :module 'completion :occasion 'navigation
               :facts (append '(:role candidate :states (selected))
                              (when-let* ((index (emacsvox-speak-completion--index position)))
                                (list :completion-index index)))))
             (first
              (emacsvox-aural-submit
               (concat "First match, " (emacsvox-speak-completion--candidate first))
               :module 'completion :occasion 'state-change
               :facts '(:role candidate :completion-index 0)))
             (t (emacsvox-aural-submit
                 "No matches" :module 'completion :occasion 'state-change))))))
    (emacsvox-speak-line)))

(defun emacsvox-get-current-completion ()
  "Return the completion under point in the *Completions* buffer."
  (when-let* ((window (emacsvox-speak-completion--window)))
    (with-current-buffer (window-buffer window)
      (emacsvox-speak-completion--candidate (window-point window)))))

(defun emacsvox-speak-completion--present-candidate (icon)
  "Present the focused completion and ICON as one navigation action."
  (when-let* ((candidate (emacsvox-get-current-completion))
              ((not (string-empty-p candidate))))
    (emacsvox-aural-submit
     candidate :module 'completion :occasion 'navigation
     :facts (append '(:role candidate :states (selected) :events (focus-entered))
                    (when-let* ((window (emacsvox-speak-completion--window))
                                (index (with-current-buffer (window-buffer window)
                                         (emacsvox-speak-completion--index (window-point window)))))
                      (list :completion-index index)))
     :compatibility-actions (list (emacsvox-aural-compatibility-icon icon)))))

;;;   completion helpers

;; switching to completions window from minibuffer:

(defun emacsvox-get-minibuffer-contents ()
  "Return contents of the minibuffer."
  (save-current-buffer
    (set-buffer (window-buffer (minibuffer-window)))
    (minibuffer-contents)))

(defun emacsvox-switch-to-reference-buffer ()
  "Switch back to buffer that generated completions."
  (interactive)

  (if completion-reference-buffer
      (switch-to-buffer completion-reference-buffer)
    (error "Reference buffer not found."))
  (when (called-interactively-p 'interactive)
    (emacsvox-speak-line)
    (emacsvox-icon 'select-object)))

(defun emacsvox-speak-completion--prefix ()
  "Return the literal input for the field that produced this list."
  (when-let* (((buffer-live-p completion-reference-buffer))
              (start (car completion-base-position)))
    (let ((end (cadr completion-base-position)))
      (with-current-buffer completion-reference-buffer
        (when (<= (point-min) start (point) (or end (point-max)) (point-max))
          (buffer-substring-no-properties start (point)))))))

(defun emacsvox-speak-completion--group-position (key)
  "Find the next candidate matching KEY, wrapping within the list."
  (let ((prefix (concat (emacsvox-speak-completion--prefix) key))
        (literal (regexp-quote key)) (case-fold-search t)
        (pos (point-min)) first next first-part next-part)
    (while (and (not next)
                (setq pos (text-property-not-all pos (point-max) 'completion--string nil)))
      (let* ((end (next-single-property-change pos 'completion--string nil (point-max)))
             (start (or (text-property-not-all pos end 'mouse-face nil) pos))
             (label (buffer-substring-no-properties
                     start (next-single-property-change start 'mouse-face nil end))))
        (cond
         ((string-prefix-p prefix label t)
          (unless first (setq first start))
          (when (> start (point)) (setq next start)))
         ((string-match-p literal label)
          (unless first-part (setq first-part start))
          (when (and (> start (point)) (not next-part)) (setq next-part start))))
        (setq pos end)))
    (or next first next-part first-part)))

(defun emacsvox-completions-move-to-completion-group ()
  "Find a choice beginning with the current input and the key you typed.
If no choice starts that way, look for the key within a choice.
Stay on the current choice when the search fails."
  (interactive)
  (if-let* ((position (emacsvox-speak-completion--group-position
                       (char-to-string last-input-event))))
      (progn (goto-char position)
             (emacsvox-speak-completion--present-candidate 'search-hit))
    (emacsvox-aural-submit
     "No match" :module 'completion :occasion 'navigation
     :facts '(:events (operation-failed))
     :compatibility-actions (list (emacsvox-aural-compatibility-icon 'search-miss)))))

(declare-function emacsvox--buffer-name-prompt-p "emacsvox-advice-input")
(declare-function emacsvox--completion-field-mask "emacsvox-advice-input")

(defun emacsvox-speak-completion--protected-field-p ()
  "Check the field independently of masks on individual choices."
  (emacsvox-aural--masked-input-p
   (and (minibufferp)
        (or minibuffer-completion-table
            (and (fboundp 'emacsvox--buffer-name-prompt-p)
                 (emacsvox--buffer-name-prompt-p))))))

(declare-function pcomplete-begin "pcomplete" (&optional index offset))
(defvar pcomplete-last)
(defvar ems--interactive-fn-name)

(defun emacsvox-speak-completion--field ()
  "Return the bounds of the input producing the current list."
  (cond
   ((minibufferp) (list (minibuffer-prompt-end) (point-max)))
   ;; PComplete displays its list while the parsed argument is in scope.
   ((and (bound-and-true-p pcomplete-last)
         (memq (bound-and-true-p ems--interactive-fn-name) '(pcomplete pcomplete-list)))
    (list (pcomplete-begin 'last) (point)))
   ((bound-and-true-p completion-in-region-mode)
    (emacsvox-completion-field--bounds))))

(defun emacsvox-speak-completion--private-source-p (&optional live)
  "Check for concealed input or, without LIVE, a mark to redact in records."
  (let ((field (emacsvox-speak-completion--field)))
    (cond
     (live (emacsvox-aural--concealed-input-p (car field) (cadr field)))
     ((minibufferp)
      (or (emacsvox-speak-completion--protected-field-p)
          (and (fboundp 'emacsvox--completion-field-mask)
               (emacsvox--completion-field-mask (point-max)))))
     (t (emacsvox-aural--masked-completion-p (car field) (cadr field) t)))))

(defun emacsvox-completion-setup-hook ()
  "Set things up for emacsvox."
  ;; The list can outlive its source and gain more rows during scrolling.
  ;; Keep the mask on the list without changing the values Emacs can insert.
  (when (bufferp standard-output)
    (let ((private (and (emacsvox-speak-completion--private-source-p t) t)))
      (with-current-buffer standard-output
        (setq-local emacsvox-aural--private-completions private))))
  (emacsvox-icon 'help))

(provide 'emacsvox-speak-completion)

;;; emacsvox-speak-completion.el ends here

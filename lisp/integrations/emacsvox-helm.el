;;; emacsvox-helm.el --- Speech-enable HELM  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2007, 2011, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop helm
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
;; HELM == Smart narrowing/selection in emacs This module
;; speech-enables Helm interaction.  See tvr/helm-prepare.el in the
;; GitHub repository for my helm setup.  that file provides convenient
;; emacsvox-centric keybindings for Helm interaction.

;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-google)
(require 'emacsvox-preamble)
(declare-function helm-buffer-get "ext:helm-lib" ())

;;;  Setup Helm Hooks:

(defun emacsvox--advice-helm-mode-after (&rest _)
  "Cue state of helm mode."
  (when (ems-interactive-p 'helm-mode)
    (emacsvox-icon (if helm-mode 'on 'off))
    (message "Turned %s helm-mode" (if helm-mode "on" "off"))))

(declare-function emacsvox-minibuffer-setup-hook "emacsvox-advice-input" nil)

(defun emacsvox-helm-before-initialize-hook ()
  "Remove emacsvox minibuffer setup hook."
  (emacsvox-icon 'complete)
  (remove-hook 'minibuffer-setup-hook #'emacsvox-minibuffer-setup-hook))

                                        ;(add-hook
                                        ;'helm-minibuffer-set-up-hook
(defun emacsvox-helm-cleanup-hook ()
  "Restore Emacsvox's minibuffer setup hook."
  (add-hook 'minibuffer-setup-hook #'emacsvox-minibuffer-setup-hook))

(defvar helm-selection-overlay)

(defun emacsvox-helm--position (start)
  "Return the zero-based index at START and total number of choices.
Helm numbers candidates separately in each source.  Each number
covers a whole label, including its continuation lines."
  (let ((pos (point-min)) (count 0) index)
    (while (< pos (point-max))
      (when (get-text-property pos 'helm-cand-num)
        (when (= pos start) (setq index count))
        (cl-incf count))
      (setq pos (next-single-property-change pos 'helm-cand-num nil (point-max))))
    (and index (cons index count))))

(defun emacsvox-helm--present-choice (&optional opening)
  "Read the selected label in Helm, following the prompt on OPENING."
  (when-let* ((overlay (and (overlayp helm-selection-overlay) helm-selection-overlay))
              ((eq (current-buffer) (overlay-buffer overlay)))
              (start (overlay-start overlay))
              (end (1- (overlay-end overlay)))
              ((< start end)))
    (let* ((label (emacsvox-aural--feedback-copy (emacsvox-aural-source-substring start end) t))
           (position (emacsvox-helm--position start))
           (index (car position))
           (content
            (if index
                (propertize
                 (concat label " "
                         (propertize (format "%d of %d" (1+ index) (cdr position))
                                     'personality 'voice-bolden))
                 emacsvox-aural-object-property (list 'helm-candidate index))
              label)))
      (emacsvox-aural-submit
       content :module 'helm :occasion 'navigation
       :facts (append '(:role candidate :states (selected) :events (focus-entered))
                      (when index (list :completion-index index)))
       :delivery-policy (when (or opening (not tts-stop-immediately)) 'ordered)
       :interruption-policy (if (or opening (not tts-stop-immediately)) 'none 'lane)))))

(defun emacsvox-helm--open ()
  "Read the initial choice after Helm applies preselection and the prompt runs."
  (remove-hook 'post-command-hook #'emacsvox-helm--open t)
  (with-current-buffer (helm-buffer-get)
    (emacsvox-helm--present-choice t)))

(defun emacsvox-helm--setup ()
  "Wait for the first display of this Helm minibuffer."
  (add-hook 'post-command-hook #'emacsvox-helm--open 90 t))

(defvar emacsvox-helm--moving nil
  "Non-nil during a Helm move, set to the results buffer on a selection.")

(defun emacsvox-helm--final-choice (original &rest args)
  "Read the choice once ORIGINAL finishes moving with ARGS.
A refresh can visit the first result and a heading before restoring
the selection.  A counted move visits each intermediate row."
  (if (or emacsvox-helm--moving (not (car args)) (equal (car args) 1))
      (apply original args)
    (let ((emacsvox-helm--moving t))
      (prog1 (apply original args)
        (when (buffer-live-p emacsvox-helm--moving)
          (with-current-buffer emacsvox-helm--moving
            (emacsvox-helm--present-choice)))))))

(defun emacsvox-helm-cue-update ()
  "Speak the current Helm choice and its position."
  ;; Helm moves to a temporary first choice before entering the minibuffer.
  (when-let* ((window (active-minibuffer-window))
              ((with-current-buffer (window-buffer window) (bound-and-true-p helm--minor-mode))))
    (if emacsvox-helm--moving
        (setq emacsvox-helm--moving (current-buffer))
      (emacsvox-helm--present-choice))))

(add-hook 'helm-minibuffer-set-up-hook #'emacsvox-helm--setup)
(add-hook 'helm-move-selection-after-hook #'emacsvox-helm-cue-update 'at-end)
(add-hook 'helm-after-action-hook #'emacsvox-speak-mode-line 'at-end)

;;;  Advice helm-google-suggest to filter results:

(declare-function eww-display-dom-by-id-list  "emacsvox-eww.el" (id-list))

(defun emacsvox--advice-helm-google-suggest-before (&rest _)
  "setup emacsvox post-processing-hook"
  (add-hook 'emacsvox-eww-post-hook
            #'(lambda nil
                (let
                    ((emacsvox-google-toolbelt
                      (emacsvox-google-toolbelt)))
                  (eww-display-dom-by-id-list '("center_col" "rhs"))))))

;;;  Advice helm-recenter-top-bottom-other-window:

(defun emacsvox--advice-helm-recenter-top-bottom-other-window-after (&rest _)
  "Speak current selection."
  (when (ems-interactive-p 'helm-recenter-top-bottom-other-window)
    (with-current-buffer (helm-buffer-get)
      (emacsvox-icon 'scroll) (emacsvox-speak-line))))

;;;  Advice helm-yank-selection

(declare-function emacsvox-advice-completion--typed-text "emacsvox-advice-completion")
(declare-function emacsvox--text-for-insertion "emacsvox-advice-editing")
(declare-function emacsvox--protect-buffer-name "emacsvox-advice-input")

(defun emacsvox-helm--buffer-label (args)
  "Keep title protection on the name in ARGS before Helm decorates or clips it."
  (if (fboundp 'emacsvox--protect-buffer-name)
      (cons (emacsvox--protect-buffer-name (car args)) (cdr args))
    args))

(defvar emacsvox-helm--copying nil)

(defun emacsvox-helm--copy-around (original &rest args)
  "Protect the selection ORIGINAL copies with ARGS during an interactive command."
  (let ((emacsvox-helm--copying
         (memq ems--interactive-fn-name '(helm-yank-selection helm-kill-selection-and-quit))))
    (prog1 (apply original args)
      (when (ems-interactive-p 'helm-yank-selection)
        (emacsvox-icon 'yank-object)
        (emacsvox-speak-line)))))

(defun emacsvox-helm--selection-for-copy (value)
  "Keep speech marks when Helm formats VALUE as text for the kill ring."
  (if (not emacsvox-helm--copying) value
    ;; Only the first selection is formatted for copying.  Helm can ask
    ;; for the buffer object again when it closes the prompt.
    (setq emacsvox-helm--copying nil)
    (emacsvox-helm--value-for-copy value helm-selection-overlay)))

(defun emacsvox-helm--copy-label (value start end)
  "Keep speech marks between START and END when the label matches VALUE."
  (if (and (= (- end start) (length value))
           (equal value (buffer-substring-no-properties start end)))
      (emacsvox--text-for-insertion
       (emacsvox-advice-completion--typed-text value start end))
    value))

(defun emacsvox-helm--value-for-copy (value overlay)
  "Keep speech marks from OVERLAY on matching text.  Leave distinct values intact."
  (cond
   ((and (buffer-live-p value) (fboundp 'emacsvox--protect-buffer-name))
    (let* ((name (buffer-name value))
           (copy (emacsvox--protect-buffer-name name)))
      (if (eq name copy) value copy)))
   ((and (stringp value) (overlayp overlay))
    (if-let* ((buffer (overlay-buffer overlay)))
        (with-current-buffer buffer
          ;; The selection includes the terminating newline.
          (emacsvox-helm--copy-label value (overlay-start overlay) (1- (overlay-end overlay))))
      ;; A filtered-out mark retains its label after the overlay evaporates.
      (if-let* ((label (overlay-get overlay 'string)) ((stringp label)))
          (with-temp-buffer
            (let ((inhibit-modification-hooks t)) (insert label))
            (emacsvox-helm--copy-label value (point-min) (1- (point-max))))
        value)))
   (t value)))

(defvar helm-visible-mark-overlays)

(defun emacsvox-helm--values-for-insertion (values)
  "Keep speech marks as Helm formats VALUES for insertion or copying.
Helm passes the same objects it stored on the mark overlays.  Match
by identity so equal labels can carry different voices and masks."
  (if (not (ems-interactive-p 'helm-insert-or-copy)) values
    (with-current-buffer (helm-buffer-get)
      (mapcar (lambda (value)
                (let ((mark (cl-find value helm-visible-mark-overlays
                                     :test #'eq :key (lambda (o) (overlay-get o 'real)))))
                  (emacsvox-helm--value-for-copy value (or mark helm-selection-overlay))))
              values))))

(defvar helm-help-default-prompt)

(defun emacsvox-helm--help-loop (original &rest args)
  "Keep the first key hint while ORIGINAL reads Help commands with ARGS.
Helm uses the same prompt for each key.  Repeating it immediately
interrupts the line just reached.  Keep other questions audible."
  (let ((reader (symbol-function 'emacsvox--read-key-prompt))
        (buffer (current-buffer)) seen)
    (cl-letf (((symbol-function 'emacsvox--read-key-prompt)
               (lambda (prompt)
                 (if (and (eq buffer (current-buffer))
                          (equal prompt helm-help-default-prompt))
                     (unless seen
                       (setq seen t)
                       (funcall reader prompt))
                   (funcall reader prompt)))))
      (apply original args))))

(defconst emacsvox-helm--advice
  '((helm-mode :after emacsvox--advice-helm-mode-after)
    (helm-update :around emacsvox-helm--final-choice)
    (helm-next-line :around emacsvox-helm--final-choice)
    (helm-previous-line :around emacsvox-helm--final-choice)
    (helm-google-suggest :before
     emacsvox--advice-helm-google-suggest-before)
    (helm-recenter-top-bottom-other-window :after
     emacsvox--advice-helm-recenter-top-bottom-other-window-after)
    (helm-help-event-loop :around emacsvox-helm--help-loop)
    (helm-marked-candidates :filter-return emacsvox-helm--values-for-insertion)
    (helm-get-selection :filter-return emacsvox-helm--selection-for-copy)
    (helm-buffer--show-details :filter-args emacsvox-helm--buffer-label)
    (helm-yank-selection :around emacsvox-helm--copy-around)
    (helm-kill-selection-and-quit :around emacsvox-helm--copy-around))
  "Current Helm targets and their native advice functions.")

(defun emacsvox-helm--install-advice ()
  "Install advice for the Helm functions that are currently loaded."
  (dolist (entry emacsvox-helm--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target where function '((name . emacsvox)))))))

(dolist (feature '(helm-core helm-mode helm-net helm-buffers))
  (eval-after-load feature #'emacsvox-helm--install-advice))

;;;  Support helm-help

(add-hook 'helm-help-mode-before-hook (lambda () (emacsvox-icon 'open-object)))
(add-hook 'helm-help-mode-after-hook (lambda () (emacsvox-icon 'close-object)))

(provide 'emacsvox-helm)

;;; emacsvox-helm.el ends here

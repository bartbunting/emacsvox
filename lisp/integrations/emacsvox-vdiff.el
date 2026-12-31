;;; emacsvox-vdiff.el --- Speech-enable VDIFF  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2007, 2011, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop vdiff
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
;; VDIFF ==  vimdiff
;; Installable from melpa, vdiff enables synchronized movement
;; through diff buffers without resorting to an extra control-panel
;; as is the case with ediff.
;;  In addition to speech-enabling interactive commands and setting
;;  up face->voice mappings, this module provides commands that speak
;;  the current hunk. These are bound in @code{vdiff-mode-prefix-map}.
;; @itemize  @bullet
;; @item  @code{emacsvox-vdiff-speak-this-hunk} bound to @kbd{SPC}.
;; @item @code{emacsvox-vdiff-speak-other-hunk} bound to @kbd{C-SPC}.
;; @item @code{emacsvox-vdiff-speak-other-line} bound to @kbd{l}.
;; @end itemize
;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-advice-completion)
(require 'vdiff "vdiff" 'no-error)

(declare-function emacsvox-speak--destination "emacsvox-speak-status" (icon &optional all))
(declare-function vdiff--hunk-at-point-p "ext:vdiff" ())
(declare-function vdiff--other-overlays "ext:vdiff" (ovr))
(declare-function vdiff--unselected-buffers "ext:vdiff" ())
(declare-function vdiff--maybe-beginning-of-line "ext:vdiff" (beg min))
(declare-function vdiff--maybe-end-of-line "ext:vdiff" (end max))

(defvar vdiff-mode-map)
(defvar vdiff-mode-prefix-map)
(declare-function vdiff--overlay-at-pos "ext:vdiff" (&optional pos noerror))
(declare-function vdiff-switch-buffer "ext:vdiff" (line))

;;;  Map Faces:

(voice-setup-add-map
 '(
   (vdiff-addition-face voice-brighten)
   (vdiff-change-face voice-overlay-1)
   (vdiff-closed-fold-face voice-smoothen)
   (vdiff-open-fold-face voice-lighten)
   (vdiff-refine-added voice-overlay-0)
   (vdiff-refine-changed voice-lighten)
   (vdiff-subtraction-face voice-smoothen)
   (vdiff-subtraction-fringe-face voice-smoothen-extra)
   (vdiff-target-face voice-monotone-extra)))

;;;  Emacsvox VDiff Commands:

(defun emacsvox-vdiff-get-overlay-at-point ()
  "Return vdiff overlay  at point."
  (let ((ovr (vdiff--overlay-at-pos)))
    (and (overlayp ovr)
         (overlay-get ovr 'vdiff-type)
         (not (eq (overlay-get ovr 'vdiff-type) 'fold))
         ovr)))

(defun emacsvox-vdiff--hunk-text (ovr)
  "Return the change represented by OVR."
  ;; A subtraction borrows the first character of the next unchanged
  ;; line as its anchor.  That character is not part of the difference.
  (if (eq (overlay-get ovr 'vdiff-type) 'subtraction)
      "Deletion"
    (emacsvox-overlay-get-text ovr)))

(defun emacsvox-vdiff-speak-this-hunk ()
  "Speak VDiff hunk under point."
  (interactive)
  (when-let* ((ovr (emacsvox-vdiff-get-overlay-at-point)))
    (emacsvox-aural-submit (emacsvox-vdiff--hunk-text ovr)
                           :module 'vdiff :occasion 'inspection
                           :interruption-policy (if tts-stop-immediately 'lane 'none))))

(defun emacsvox-vdiff-speak-other-hunk ()
  "Speak corresponding hunk from other buffer."
  (interactive)
  (save-window-excursion
    (save-excursion
      (vdiff-switch-buffer (line-number-at-pos))
      (emacsvox-vdiff-speak-this-hunk))))

(defun emacsvox-vdiff-speak-other-line ()
  "Speak corresponding line from other buffer."
  (interactive)
  (save-window-excursion
    (save-excursion
      (vdiff-switch-buffer (line-number-at-pos))
      (emacsvox-speak-line))))

;;;  Interactive Commands:

(defvar emacsvox-vdiff--advice nil
  "Current VDiff targets and their native advice functions.")
(setq emacsvox-vdiff--advice nil)

(defun emacsvox-vdiff--register-after-group (targets feedback)
  "Define and register after advice for TARGETS using FEEDBACK."
  (dolist (target targets)
    (let ((advice-function
           (intern (format "emacsvox--advice-%s-after" target))))
      (eval
       `(defun ,advice-function (&rest _)
          ,(format "Provide speech feedback after `%s'." target)
          (when (ems-interactive-p ',target)
            (,feedback))))
      (push (list target :after advice-function) emacsvox-vdiff--advice))))

(defvar emacsvox-vdiff--stepping nil
  "Non-nil when a transfer also asks VDiff to select the next hunk.")

(defun emacsvox-vdiff--feedback (icon &optional completed)
  "Read the selected hunk or line with ICON and any COMPLETED transfer."
  (let* ((moving (eq icon 'large-movement))
         (actions (list (emacsvox-aural-compatibility-icon icon (when moving 'after)))))
    (when completed (push (emacsvox-aural-compatibility-icon 'task-done) actions))
    (if-let* (moving (ovr (vdiff--hunk-at-point-p)))
        (emacsvox-aural-submit
         (emacsvox-vdiff--hunk-text ovr) :module 'vdiff :occasion 'navigation
         :facts '(:events (focus-entered)) :compatibility-actions actions)
      (emacsvox-aural-call-with-submission
       #'emacsvox-speak--present-physical-line :arguments (list nil actions)
       :module 'vdiff :occasion (if moving 'navigation 'state-change)
       :interruption-policy (when tts-stop-immediately 'lane)
       :facts (when moving '(:events (focus-entered)))))))

(defun emacsvox-vdiff--move (target original &rest args)
  "Read the destination when TARGET moves.  Pass ARGS to ORIGINAL."
  (let ((start (point)))
    (prog1 (apply original args)
      (when (and (ems-interactive-p target) (/= (point) start))
        (if emacsvox-vdiff--stepping
            (setq emacsvox-vdiff--stepping 'moved)
          (emacsvox-vdiff--feedback 'large-movement))))))

(dolist (target '(vdiff-next-fold vdiff-next-hunk vdiff-previous-fold vdiff-previous-hunk))
  (push (list target :around (apply-partially #'emacsvox-vdiff--move target))
        emacsvox-vdiff--advice))

(defun emacsvox-vdiff--transfer (target original &rest args)
  "Confirm an actual edit by TARGET.  Pass ARGS to ORIGINAL.
VDiff removes the selected overlays before returning.  Only a step
to a new destination should read another hunk."
  (if (or emacsvox-vdiff--stepping (not (ems-interactive-p target)))
      (apply original args)
    (let ((emacsvox-vdiff--stepping
           (memq target '(vdiff-send-changes-and-step vdiff-receive-changes-and-step)))
          (before (mapcar (lambda (buf) (cons buf (buffer-chars-modified-tick buf)))
                          (cons (current-buffer) (vdiff--unselected-buffers)))))
      (prog1 (apply original args)
        (let ((changed (cl-loop for (buf . tick) in before
                                thereis (and (buffer-live-p buf)
                                             (/= tick (buffer-chars-modified-tick buf))))))
          (cond ((eq emacsvox-vdiff--stepping 'moved)
                 (emacsvox-vdiff--feedback 'large-movement changed))
                (changed (emacsvox-icon 'task-done))))))))

(dolist (target '(vdiff-receive-changes vdiff-receive-changes-and-step
                  vdiff-send-changes vdiff-send-changes-and-step))
  (push (list target :around (apply-partially #'emacsvox-vdiff--transfer target))
        emacsvox-vdiff--advice))

(defun emacsvox-vdiff--transmit (original ovr &rest args)
  "Keep speech marks on text VDiff copies from OVR with ORIGINAL and ARGS."
  (if (not (and (overlayp ovr) (overlay-buffer ovr)))
      (apply original ovr args)
    (let* ((beg (vdiff--maybe-beginning-of-line (nth 1 args) (overlay-start ovr)))
           (end (vdiff--maybe-end-of-line (nth 2 args) (overlay-end ovr)))
           (source (and (< beg end)
                        (emacsvox--protect-choice-text
                         (buffer-substring-no-properties beg end) beg end)))
           (restore (lambda (start stop old)
                      (when (zerop old) (emacsvox--protect-source-copy source start stop))))
           buffers)
      ;; A three-way transfer can prompt for targets.  Observe the actual
      ;; insertion without asking again or changing the other comparison.
      (unwind-protect
          (progn
            (when (and source (or (emacsvox-aural--marked-string-p source)
                                  (text-property-not-all 0 (length source) 'personality nil source)))
              (dolist (target (or (car args) (vdiff--other-overlays ovr)))
                (when-let* ((buffer (overlay-buffer target)))
                  (with-current-buffer buffer
                    (push buffer buffers)
                    (add-hook 'after-change-functions restore nil t)))))
            (apply original ovr args))
        (dolist (buffer buffers)
          (when (buffer-live-p buffer)
            (with-current-buffer buffer
              (remove-hook 'after-change-functions restore t))))))))

(dolist (target '(vdiff--transmit-addition vdiff--transmit-change))
  (push (list target :around #'emacsvox-vdiff--transmit) emacsvox-vdiff--advice))

(defun emacsvox--advice-vdiff-switch-buffer-after (&rest _)
  "speak."
  (when (ems-interactive-p 'vdiff-switch-buffer)
    (emacsvox-speak--destination 'select-object)))

(push '(vdiff-switch-buffer :after
        emacsvox--advice-vdiff-switch-buffer-after)
      emacsvox-vdiff--advice)

(defun emacsvox--advice-vdiff-refine-all-hunks-after (&rest _)
  "speak."
  (when (ems-interactive-p 'vdiff-refine-all-hunks)
    (emacsvox-icon 'task-done)))

(push '(vdiff-refine-all-hunks :after
        emacsvox--advice-vdiff-refine-all-hunks-after)
      emacsvox-vdiff--advice)

(defun emacsvox-vdiff--open-feedback ()
  "Speak a newly opened VDiff session."
  (emacsvox-speak--destination 'task-done))

(emacsvox-vdiff--register-after-group
 '(vdiff-buffers vdiff-buffers3 vdiff-current-file
   vdiff-files vdiff-files3)
 #'emacsvox-vdiff--open-feedback)

;;;  Open and close folds:

(defvar vdiff-mode)
(defvar vdiff-3way-mode)
(defvar emacsvox-speak--reading-transform-function)

(defun emacsvox-vdiff--protect-fold (ovr)
  "Keep marks on the visible part of the first line displayed by OVR."
  (when-let* ((buffer (overlay-buffer ovr))
              (text (overlay-get ovr 'display)) ((stringp text)))
    (with-current-buffer buffer
      (save-match-data
        (save-excursion
          (goto-char (overlay-start ovr))
          (skip-chars-forward " \t\r" (pos-eol))
          ;; The default label trims, clips or pads the first line.
          ;; A custom label can include an exact copy anywhere.
          (when-let* ((source (buffer-substring-no-properties (point) (pos-eol)))
                      (label (string-remove-suffix "\n" text))
                      (from (if (string-match (rx bos "+--" (+ digit) " lines: ") label)
                                (match-end 0)
                              (string-search source label)))
                      (size (min (length source) (- (length label) from)))
                      (end (+ from size))
                      (part (substring text from end))
                      ((string-prefix-p part source)))
            (when (string-match-p (rx bos (* "-") eos) (substring label end))
              (overlay-put ovr 'emacsvox-vdiff--label-end end))
            (let ((copy (emacsvox--protect-choice-text part (point) (+ (point) size))))
              (unless (eq copy part)
                (overlay-put ovr 'display
                             (concat (substring text 0 from) copy (substring text end)))))))))))

(push '(vdiff--set-closed-fold-props :after emacsvox-vdiff--protect-fold)
      emacsvox-vdiff--advice)

(defun emacsvox-vdiff--read-fold (reader text start end unit)
  "Read a closed fold's label, or pass TEXT, START, END and UNIT to READER."
  (if-let* (((eq unit 'line))
            (ovr (vdiff--overlay-at-pos start t))
            ((eq (overlay-get ovr 'vdiff-type) 'fold))
            (label (overlay-get ovr 'display)) ((stringp label)))
      (substring (string-remove-suffix "\n" label) 0 (overlay-get ovr 'emacsvox-vdiff--label-end))
    (if reader (funcall reader text start end unit) text)))

(defun emacsvox-vdiff--fold-reader ()
  "Use VDiff labels only during a comparison, preserving the mode's reader."
  (if (or vdiff-mode vdiff-3way-mode)
      (progn
        (make-local-variable 'emacsvox-speak--reading-transform-function)
        (add-function :around (var emacsvox-speak--reading-transform-function)
                      #'emacsvox-vdiff--read-fold))
    (when (local-variable-p 'emacsvox-speak--reading-transform-function)
      (remove-function (var emacsvox-speak--reading-transform-function)
                       #'emacsvox-vdiff--read-fold))))

(defun emacsvox-vdiff--fold (target original &rest args)
  "Confirm TARGET only when ORIGINAL changes a fold in the range in ARGS."
  (if (not (ems-interactive-p target)) (apply original args)
    (let ((before
           (cl-loop for ovr in (overlays-in (or (car args) (point-min))
                                           (or (cadr args) (point-max)))
                    when (eq (overlay-get ovr 'vdiff-type) 'fold)
                    collect (cons ovr (overlay-get ovr 'vdiff-fold-open)))))
      (prog1 (apply original args)
        (let (opened closed)
          (pcase-dolist (`(,ovr . ,open) before)
            (when (and (eq (overlay-buffer ovr) (current-buffer))
                       (not (eq open (overlay-get ovr 'vdiff-fold-open))))
              (if open (setq closed t) (setq opened t))))
          (when (or opened closed)
            (emacsvox-vdiff--feedback
             (cond ((and opened closed) 'modified-object)
                   (opened 'open-object)
                   (t 'close-object)))))))))

(dolist (target '(vdiff-open-fold vdiff-open-all-folds vdiff-close-fold
                  vdiff-close-all-folds vdiff-close-other-folds
                  vdiff-toggle-fold vdiff-toggle-all-folds))
  (push (list target :around (apply-partially #'emacsvox-vdiff--fold target))
        emacsvox-vdiff--advice))

(defun emacsvox-vdiff--install-advice ()
  "Install native advice after VDiff loads."
  (dolist (entry emacsvox-vdiff--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target where function '((name . emacsvox)))))))

(with-eval-after-load 'vdiff
  (add-hook 'vdiff-mode-hook #'emacsvox-vdiff--fold-reader)
  (add-hook 'vdiff-3way-mode-hook #'emacsvox-vdiff--fold-reader)
  (emacsvox-vdiff--install-advice))

;;;  Setup:

(eval-after-load
    "vdiff"
  `(progn
     
     (define-key vdiff-mode-prefix-map "h" 'vdiff-hydra/body)
     (define-key vdiff-mode-map (kbd "C-c") vdiff-mode-prefix-map)
     (define-key vdiff-mode-prefix-map   " " 'emacsvox-vdiff-speak-this-hunk)
     (define-key vdiff-mode-prefix-map
                 (kbd "C-SPC") 'emacsvox-vdiff-speak-other-hunk)
     (define-key vdiff-mode-prefix-map
                 (kbd "l") 'emacsvox-vdiff-speak-other-line)))

(provide 'emacsvox-vdiff)

;;; emacsvox-vdiff.el ends here

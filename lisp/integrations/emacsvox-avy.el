;;; emacsvox-avy.el --- Speech-enable AVY  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Robert Melton
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop avy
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
;; AVY == Jump to visible text using a char-based decision tree.
;; This module speech-enables avy navigation commands.

;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-aural-submission)
(require 'emacsvox-input-protection)
(require 'avy nil 'noerror)

;;;  Map Faces:

(voice-setup-add-map
 '(
   (avy-lead-face voice-bolden)
   (avy-lead-face-0 voice-brighten)
   (avy-lead-face-1 voice-animate)
   (avy-lead-face-2 voice-lighten)
   (avy-background-face voice-monotone)))

;;;  Goto Commands:

(defconst emacsvox-avy--goto-targets
  '(avy-goto-char avy-goto-char-2 avy-goto-char-timer avy-goto-char-in-line
    avy-goto-char-2-above avy-goto-char-2-below
    avy-goto-word-0 avy-goto-word-0-above avy-goto-word-0-below
    avy-goto-word-1 avy-goto-word-1-above avy-goto-word-1-below
    avy-goto-whitespace-end avy-goto-whitespace-end-above avy-goto-whitespace-end-below
    avy-goto-line avy-goto-line-above avy-goto-line-below avy-goto-end-of-line
    avy-goto-subword-0 avy-goto-subword-1 avy-goto-word-or-subword-1
    avy-goto-symbol-1 avy-goto-symbol-1-above avy-goto-symbol-1-below
    avy-isearch avy-org-goto-heading-timer avy-resume avy-next avy-prev avy-pop-mark)
  "Avy commands that can change point or select another window.")

(defvar avy-pre-action)
(defvar avy-action)
(defvar avy-action-oneshot)
(defvar avy-line-insert-style)
(declare-function emacsvox--present-code-line "emacsvox-advice-editing")

(defun emacsvox-avy--jump (target original &rest args)
  "Speak a destination reached by TARGET after ORIGINAL runs with ARGS.
A dispatch key can turn a jump into a copy or edit with its own result."
  (let* ((interactivep (ems-interactive-p target))
         (window (selected-window)) (buffer (current-buffer)) (start (point))
         (prepare avy-pre-action) action
         (avy-pre-action
          (lambda (choice)
            (prog1 (funcall prepare choice)
              (setq action (or avy-action avy-action-oneshot))))))
    (unwind-protect
        (prog1 (apply original args)
          (when (and interactivep (memq action '(nil identity avy-action-goto avy-action-mark))
                     (or (not (eq window (selected-window)))
                         (not (eq buffer (current-buffer))) (/= start (point))))
            (emacsvox--present-code-line 'avy 'large-movement)))
      ;; Avy replaces the function itself each time it records a jump.
      (unless (advice-member-p 'emacsvox 'avy-resume)
        (advice-add 'avy-resume :around (apply-partially #'emacsvox-avy--jump 'avy-resume)
                    '((name . emacsvox)))))))

;;;  Copy, Move, Kill Commands:

(defconst emacsvox-avy--action-targets
 '(avy-copy-line avy-copy-region
   avy-move-line avy-move-region
   avy-kill-whole-line avy-kill-region)
  "Current Avy copy, move, and kill commands.")

(defun emacsvox-avy--copy-source (beg line count)
  "Capture the range from BEG through COUNT lines starting at LINE.
Avy takes a plain substring, even when the selection spans windows."
  (when (and (<= (point-min) beg (point-max)) (<= (point-min) line (point-max)))
    (let* ((end (save-excursion (goto-char line) (line-end-position count)))
           (from (min beg end)) (to (max beg end)))
      (cons (buffer-substring from to) (emacsvox-aural--source-masks from to)))))

(defun emacsvox-avy--restore-copy (copy position)
  "Restore COPY's explicit speech marks on a matching insertion at POSITION."
  (let* ((text (car copy)) (end (+ position (length text))))
    (when (and (<= (point-min) position end (point-max))
               (equal text (buffer-substring-no-properties position end)))
      (emacsvox--restore-inserted-masks position (cdr copy))
      (emacsvox--restore-inserted-voices position end text))))

(defun emacsvox-avy--edit (target command lines original &rest args)
  "Observe an Avy edit, including a repeat of COMMAND with LINES.
Call ORIGINAL with ARGS and confirm TARGET only after text changes."
  (let* ((requested (ems-interactive-p target))
         (count (or lines (car args) 1))
         (destination (current-buffer)) (tick (buffer-chars-modified-tick))
         (position (if (eq avy-line-insert-style 'below)
                       (1+ (pos-eol)) (pos-bol)))
         (prepare avy-pre-action)
         source source-tick first copy
         (avy-pre-action
          (lambda (choice)
            (prog1 (funcall prepare choice)
              ;; The pre-action selects the source window.  The copy
              ;; command returns to the original window before inserting.
              (when (integerp (car-safe choice))
                (setq source (current-buffer) source-tick (buffer-chars-modified-tick))
                (let ((line (car choice)))
                  (pcase command
                    ('avy-copy-line (setq copy (emacsvox-avy--copy-source line line count)))
                    ('avy-copy-region
                     (if first (setq copy (emacsvox-avy--copy-source first line 1))
                       (setq first line))))))))))
    (unwind-protect
        (prog1 (apply original args)
          (let ((inserted (and (buffer-live-p destination)
                               (/= tick (buffer-chars-modified-tick destination)))))
            (when (and inserted copy)
              (with-current-buffer destination (emacsvox-avy--restore-copy copy position)))
            (when (and requested
                       (or inserted (and (buffer-live-p source)
                                         (/= source-tick (buffer-chars-modified-tick source)))))
              (emacsvox-aural-submit
               (format "%s done" command) :module 'avy :occasion 'state-change
               :facts '(:events (operation-completed))
               :interruption-policy (if tts-stop-immediately 'lane 'none)
               :compatibility-actions (list (emacsvox-aural-compatibility-icon 'task-done))))))
      (unless (advice-member-p 'emacsvox 'avy-resume)
        (advice-add 'avy-resume :around
                    (apply-partially #'emacsvox-avy--edit 'avy-resume command count)
                    '((name . emacsvox)))))))

(declare-function emacsvox--observe-copy "emacsvox-advice-editing"
                  (original arguments &optional source declined))

(defun emacsvox-avy--echo (saved source)
  "Keep folds and mutes from SOURCE when announcing matching SAVED text."
  (if (not (equal source saved)) saved
    (let ((echo (copy-sequence saved)))
      (pcase-dolist (`(,from ,to ,props) (object-intervals source))
        (when-let* ((voice (plist-get props 'personality))
                    ((emacsvox-aural-voice-inaudible-p voice)))
          (put-text-property from to 'personality voice echo))
        (when (plist-get props emacsvox-aural-source-invisible-property)
          (put-text-property from to emacsvox-aural-source-invisible-property t echo)))
      echo)))

(defun emacsvox-avy--dispatch (cut original start)
  "Report the copy accepted by ORIGINAL at START during an Avy action.
For a CUT, Avy reads the latest kill, which can be an unrelated
clipboard entry.  For a copy it reports even a rejected source."
  (let* ((notify (symbol-function 'message))
         (advance (symbol-function 'avy-forward-item))
         (format-string (if cut "Killed: %s" "Copied: %s"))
         (buffer (current-buffer)) (size (buffer-size))
         source confirmation
         (outcome
          (cl-letf (((symbol-function 'avy-forward-item)
                     (lambda ()
                       (prog1 (funcall advance)
                         (setq source (emacsvox-aural-source-substring start (point))))))
                    ((symbol-function 'message)
                     (lambda (control &rest args)
                       (if (and source (equal control format-string))
                           (setq confirmation (apply #'format-message control args))
                         (apply notify control args)))))
            (emacsvox--observe-copy original (list start) (not cut) 'declined)))
         (saved (cdr outcome)))
    (when (and confirmation (stringp saved)
               (or (not cut) (and (buffer-live-p buffer) (< (buffer-size buffer) size))))
      (message format-string (emacsvox-avy--echo saved source)))
    (car outcome)))

(defconst emacsvox-avy--advice-targets
  (append emacsvox-avy--goto-targets emacsvox-avy--action-targets)
  "Current Avy targets that receive native advice.")

(defun emacsvox-avy--install-advice ()
  "Install advice after the optional Avy package loads."
  (dolist (target '(avy-action-copy avy-action-kill-move avy-action-kill-stay))
    (when (and (fboundp target) (fboundp 'avy-forward-item))
      (advice-add target :around
                  (apply-partially #'emacsvox-avy--dispatch (not (eq target 'avy-action-copy)))
                  '((name . emacsvox)))))
  (dolist (target emacsvox-avy--goto-targets)
    (when (fboundp target)
      (advice-add target :around (apply-partially #'emacsvox-avy--jump target)
                  '((name . emacsvox)))))
  (dolist (target emacsvox-avy--action-targets)
    (when (fboundp target)
      (advice-add target :around (apply-partially #'emacsvox-avy--edit target target nil)
                  '((name . emacsvox))))))

(with-eval-after-load 'avy
  (emacsvox-avy--install-advice))

(provide 'emacsvox-avy)

;;; emacsvox-avy.el ends here

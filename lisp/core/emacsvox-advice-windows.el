;;; emacsvox-advice-windows.el --- Core buffer and window feedback -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1995, 1996, 1997 by T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, Speech, Advice, Spoken output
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

;; Core buffer and window feedback.
;; Load through `emacsvox-advice'.  The facade owns activation.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'emacsvox-preamble)
(require 'emacsvox-aural-submission)
(declare-function emacsvox-speak--echo-result "emacsvox-speak-status"
                  (module text facts occasion &optional icon))
(declare-function emacsvox-aural--buffer-entry-facts "emacsvox-aural-provider-workflows"
                  (buffer))
(declare-function emacsvox--present-code-line "emacsvox-advice-editing" (module icon &optional phase))

(defun emacsvox--speak-scrolled-window ()
  "Read the selected window at its actual size and scroll position."
  (let ((text (emacsvox-get-window-contents))
        (module (or emacsvox-aural-submission-module emacsvox-aural-module 'core))
        (actions (list (emacsvox-aural-compatibility-icon 'scroll))))
    (if (string-empty-p text)
        (emacsvox-aural-submit-actions
         :module module :occasion 'navigation :compatibility-actions actions)
      (emacsvox-aural-submit
       text :module module :occasion 'navigation :compatibility-actions actions))))

(declare-function emacsvox--speak-navigation-character "emacsvox-advice" (adjustable))

(defun emacsvox--horizontal-scroll (module original arguments)
  "Read the character reached in MODULE or report a change of view.
ORIGINAL with ARGUMENTS can shift the window while leaving point in
place.  Scrolling the text left moves the view to the right."
  (let ((window (selected-window)) (left (window-hscroll)) (pos (point)))
    (prog1 (apply original arguments)
      (when (eq window (selected-window))
        (cond
         ((/= pos (point))
          (let ((emacsvox-aural-submission-module module))
            (emacsvox--speak-navigation-character t)))
         ((/= left (window-hscroll))
          (emacsvox-aural-submit
           (if (< left (window-hscroll)) "View moved right" "View moved left")
           :module module :occasion 'navigation :facts '(:events (focus-entered))
           :compatibility-actions (list (emacsvox-aural-compatibility-icon 'scroll))
           :delivery-policy 'replaceable :replacement-key 'speaker
           :interruption-policy 'lane)))))))

(defun emacsvox--advice-scroll-horizontal-around (original &rest arguments)
  "Report the movement of an interactive horizontal scroll."
  (let ((command ems--interactive-fn-name))
    (if (and (memq command '(scroll-left scroll-right)) (ems-interactive-p command))
        (emacsvox--horizontal-scroll (or emacsvox-aural-module 'core) original arguments)
      (apply original arguments))))

(defun emacsvox--advice-scroll-other-window-around (original &rest arguments)
  "Read the window scrolled by ORIGINAL with ARGUMENTS.
The window selector can display a buffer or return a different window
on a second call.  Remember Emacs's choice during the command."
  (let ((command ems--interactive-fn-name))
    (if (not (and (memq command '(scroll-other-window scroll-other-window-up
                                  scroll-other-window-down))
                  (ems-interactive-p command)))
        (apply original arguments)
      (let* ((selector (symbol-function 'other-window-for-scrolling))
             target start offset
             (result
              (cl-letf (((symbol-function 'other-window-for-scrolling)
                         (lambda ()
                           (let ((window (funcall selector)))
                             (when (and (not target) (window-live-p window))
                               (setq target window start (window-start window)
                                     offset (window-vscroll window t)))
                             window))))
                (apply original arguments))))
        (when (and (window-live-p target)
                   (or (/= start (window-start target))
                       (/= offset (window-vscroll target t))))
          (with-selected-window target (emacsvox--speak-scrolled-window)))
        result))))

(defun emacsvox--advice-find-file-after (&rest _)
  "Play an auditory icon if possible."
  (when (ems-interactive-p 'find-file)
    (emacsvox-speak--destination 'open-object)))

(defvar emacsvox--batch-save-observer nil
  "Function to call for each completed save in an interactive batch.")

(defun emacsvox--present-save ()
  "Confirm a completed save without repeating Emacs's file messages."
  (emacsvox-aural-submit-actions
   :module 'core :occasion 'state-change :facts '(:events (operation-completed))
   :compatibility-actions (list (emacsvox-aural-compatibility-icon 'save-object))))

(defun emacsvox--advice-save-buffer-around (original &rest arguments)
  "Confirm a write by ORIGINAL, including a save from an indirect buffer."
  (let ((report (if (ems-interactive-p 'save-buffer)
                    #'emacsvox--present-save
                  emacsvox--batch-save-observer)))
    (if (not report) (apply original arguments)
      ;; The return value also covers an unchanged buffer.  A hook can
      ;; edit the buffer again immediately after a successful write.
      (let* ((base (or (buffer-base-buffer) (current-buffer)))
             (saved nil)
             (observe (lambda () (setq saved t))))
        (unwind-protect
            (progn
              (with-current-buffer base (add-hook 'after-save-hook observe nil t))
              (prog1 (apply original arguments)
                (when saved (funcall report))))
          (when (buffer-live-p base)
            (with-current-buffer base (remove-hook 'after-save-hook observe t))))))))

(defun emacsvox--advice-save-some-buffers-around (original &rest arguments)
  "Confirm once if ORIGINAL saved at least one buffer."
  (if (not (ems-interactive-p 'save-some-buffers)) (apply original arguments)
    (let* ((saved nil)
           (emacsvox--batch-save-observer (lambda () (setq saved t))))
      (prog1 (apply original arguments)
        (when saved (emacsvox--present-save))))))

(defun emacsvox--advice-kill-buffer-around (original &rest arguments)
  "Announce the destination after ORIGINAL finishes killing a buffer.
Consume the interactive marker before cleanup can kill related buffers."
  (let* ((interactive (or (ems-interactive-p 'kill-buffer)
                          (ems-interactive-p 'kill-current-buffer)))
         (result (apply original arguments)))
    (when (and interactive result)
      (emacsvox-speak--destination 'close-object 'all))
    result))

(defun emacsvox--advice-pop-to-buffer-after (&rest _)
  "Announce an interactive buffer pop."
  (when (ems-interactive-p 'pop-to-buffer)
    (emacsvox-speak--destination 'tick-tick)))

(defun emacsvox--advice-scratch-buffer-after (&rest _)
  "Announce switching to the scratch buffer."
  (when (ems-interactive-p 'scratch-buffer)
    (emacsvox-speak--destination 'tick-tick)))

(defvar emacsvox-last-message)

(defun emacsvox--quit-window (original arguments &optional present)
  "Call ORIGINAL with ARGUMENTS and report a dismissed window or buffer.
Use PRESENT for a mode-specific result.  A dedicated window can
refuse deletion and keep displaying its buffer."
  (let* ((window (or (cadr arguments) (selected-window)))
         (buffer (window-buffer window)))
    (prog1 (apply original arguments)
      (unless (and (window-live-p window) (eq buffer (window-buffer window)))
        (if present (funcall present)
          (emacsvox-speak--destination 'close-object))))))

(defun emacsvox--advice-quit-window-around (original &rest arguments)
  "Report an interactive quit by ORIGINAL with ARGUMENTS."
  (if (ems-interactive-p 'quit-window)
      (emacsvox--quit-window
       original arguments (lambda () (emacsvox-speak--destination 'close-object 'all)))
    (apply original arguments)))

(defconst emacsvox--buffer-selection-commands
  '(switch-to-prev-buffer switch-to-next-buffer switch-to-buffer bury-buffer
    next-buffer previous-buffer switch-to-buffer-other-frame switch-to-buffer-other-window))

(defun emacsvox--advice-select-buffer-around (original &rest arguments)
  "Review the result of ORIGINAL with ARGUMENTS and cue real selections."
  (let ((command ems--interactive-fn-name))
    (if (not (and (memq command emacsvox--buffer-selection-commands)
                  (ems-interactive-p command)))
        (apply original arguments)
      (let ((window (selected-window)) (buffer (window-buffer)))
        (prog1 (apply original arguments)
          (let ((icon (when (or (not (eq window (selected-window)))
                                (not (eq buffer (window-buffer))))
                        'select-object)))
            (if (eq command 'switch-to-buffer-other-window)
                (emacsvox-speak--window-destination icon)
              (emacsvox-speak--destination icon))))))))

(defconst emacsvox--window-selection-commands
  '(other-window other-window-backward other-frame
    next-window-any-frame previous-window-any-frame
    next-multiframe-window previous-multiframe-window))

(defun emacsvox--advice-other-window-around (original &rest arguments)
  "Announce the window selected by ORIGINAL with ARGUMENTS.
Keep a boundary message audible.  With message speech off, review
the unchanged window without playing a selection cue."
  (let ((target ems--interactive-fn-name))
    (if (not (and (memq target emacsvox--window-selection-commands)
                  (ems-interactive-p target)))
        (apply original arguments)
      (let ((start (selected-window)) reported)
        ;; Consecutive attempts can give the same message.
        (prog1 (let ((emacsvox-last-message nil))
                 (prog1 (apply original arguments)
                   (setq reported emacsvox-last-message)))
          (when reported (setq emacsvox-last-message reported))
          (cond ((not (eq start (selected-window)))
                 (emacsvox-speak--window-destination 'select-object))
                ((not reported)
                 (emacsvox-speak--window-destination nil))))))))

(defun emacsvox--present-displayed-window (window module)
  "Report the actual WINDOW displayed by MODULE, including a suppressed display."
  (let* ((buffer (and (window-live-p window) (window-buffer window)))
         (text (if buffer
                   (format "Displayed %s" (emacsvox-aural--spoken-buffer-name buffer))
                 "No window opened"))
         (facts (if buffer
                    (append (emacsvox-aural--buffer-entry-facts buffer)
                            '(:events (operation-completed)))
                  '(:events (operation-failed)))))
    (cl-flet ((report ()
                (emacsvox-speak--echo-result
                 module text facts 'state-change (and buffer 'open-object))))
      ;; Each explicit display deserves its result, even for the same
      ;; window.  Keep the normal message filters and cache new results.
      (if (equal (string-trim text) (bound-and-true-p emacsvox-last-message))
          (let ((emacsvox-last-message nil)) (report))
        (report)))))

(defun emacsvox--advice-display-buffer-around (original &rest arguments)
  "Report the window returned by interactive calls to ORIGINAL with ARGUMENTS."
  (let* ((interactivep (ems-interactive-p 'display-buffer))
         (window (apply original arguments)))
    (when interactivep (emacsvox--present-displayed-window window 'core))
    window))

(defun emacsvox--advice-make-frame-command-around (original &rest arguments)
  "Read the frame returned by ORIGINAL with ARGUMENTS, preserving focus."
  (let* ((interactivep (ems-interactive-p 'make-frame-command))
         (frame (apply original arguments)))
    (when (and interactivep (frame-live-p frame))
      (with-selected-frame frame (emacsvox-speak--window-destination 'open-object)))
    frame))

(defvar emacsvox--moving-to-window-line nil
  "Non-nil while a window line command handles its own destination.")

(defun emacsvox--advice-move-to-window-line-around (original &rest arguments)
  "Read the line reached by ORIGINAL with ARGUMENTS once.
The middle step of M-r calls the line command interactively.  The
other steps call it from Lisp."
  (if (or emacsvox--moving-to-window-line
          (not (or (ems-interactive-p 'move-to-window-line-top-bottom)
                   (ems-interactive-p 'move-to-window-line))))
      (apply original arguments)
    (let ((emacsvox--moving-to-window-line t) (start (point)))
      (prog1 (apply original arguments)
        (unless (= start (point))
          (emacsvox--present-code-line 'core 'large-movement 'before))))))

(defun emacsvox--advice-rename-buffer-after (&rest _)
  "Speak the mode line after interactively renaming a buffer."
  (when (ems-interactive-p 'rename-buffer)
    (emacsvox-speak-mode-line)))

(defun emacsvox--advice-rename-uniquely-after (&rest _)
  "Speak the mode line after interactively making a buffer name unique."
  (when (ems-interactive-p 'rename-uniquely)
    (emacsvox-speak-mode-line)))

(defun emacsvox--advice-delete-other-windows-around (original &rest arguments)
  "Announce the windows ORIGINAL actually deletes with ARGUMENTS.
Protected windows can remain, and a window parameter can veto the command."
  (if (not (ems-interactive-p 'delete-other-windows))
      (apply original arguments)
    (let* ((before (window-list nil 'nomini))
           (result (apply original arguments))
           (deleted (cl-count-if-not #'window-live-p before)))
      ;; Emacs can already explain why no other window was deleted.
      (when (> deleted 0)
        (if (one-window-p 'nomini)
            (message "Deleted all other windows")
          (message "Deleted %d window%s" deleted (if (= deleted 1) "" "s"))))
      (if (> deleted 0)
          (emacsvox-speak--window-destination 'window-resize)
        (emacsvox-speak--destination nil))
      result)))

(defconst emacsvox--window-split-commands
  '(split-window-below split-window-right split-window-vertically
    split-window-horizontally split-root-window-below split-root-window-right))

(defun emacsvox--advice-split-window-around (original &rest arguments)
  "Announce a split only when ORIGINAL with ARGUMENTS adds a window.
A split-window parameter can return an existing window instead."
  (let ((command ems--interactive-fn-name))
    (if (not (and (memq command emacsvox--window-split-commands)
                  (ems-interactive-p command)))
        (apply original arguments)
      (let ((before (window-list nil 'nomini)))
        (prog1 (apply original arguments)
          (when (cl-set-difference (window-list nil 'nomini) before)
            (emacsvox-speak--window-destination 'window-resize t)))))))

(defun emacsvox--advice-swap-windows-around (original &rest arguments)
  "Read the selected view after ORIGINAL swaps windows with ARGUMENTS."
  (let ((window (and (ems-interactive-p 'window-swap-states) (selected-window)))
        (buffer (window-buffer)))
    (prog1 (apply original arguments)
      (when (and window (or (not (eq window (selected-window)))
                            (not (eq buffer (window-buffer)))))
        (emacsvox-speak--window-destination 'task-done nil "Swapped windows")))))

(defun emacsvox--advice-delete-frame-around (original &rest arguments)
  "Check which frames ORIGINAL removed or iconified with ARGUMENTS."
  (let ((command ems--interactive-fn-name))
    (if (not (and (memq command '(delete-frame delete-other-frames))
                  (ems-interactive-p command)))
        (apply original arguments)
      (let ((before (mapcar (lambda (frame) (cons frame (frame-visible-p frame)))
                            (frame-list))))
        (prog1 (apply original arguments)
          (when (cl-some (lambda (entry)
                           (or (not (frame-live-p (car entry)))
                               (and (eq t (cdr entry))
                                    (not (eq t (frame-visible-p (car entry)))))))
                         before)
            (emacsvox-speak--window-destination
             (if (eq command 'delete-frame) 'close-object 'window-resize))))))))

(defun emacsvox--advice-delete-windows-on-around (original &rest arguments)
  "Report a view dismissed by ORIGINAL with ARGUMENTS.
The only window on a frame can switch buffers instead of closing."
  (let ((command ems--interactive-fn-name))
    (if (not (and (memq command '(delete-windows-on quit-windows-on delete-completion-window))
                  (ems-interactive-p command)))
        (apply original arguments)
      (let* ((completion (eq command 'delete-completion-window))
             (buffer (if completion (window-buffer)
                       (get-buffer (or (car arguments) (current-buffer)))))
             (before (if completion (list (selected-window))
                       (and buffer (get-buffer-window-list buffer 'nomini t)))))
        (prog1 (apply original arguments)
          (when (cl-some (lambda (window)
                           (or (not (window-live-p window))
                               (not (eq buffer (window-buffer window)))))
                         before)
            (emacsvox-speak--window-destination
             (if (eq command 'quit-windows-on) 'close-object 'window-resize))))))))

(defun emacsvox--advice-delete-window-around (original &rest arguments)
  "Play the close cue only if ORIGINAL with ARGUMENTS removed the window."
  (let* ((window (and (ems-interactive-p 'delete-window)
                      (or (car arguments) (selected-window))))
         (result (apply original arguments)))
    (when window
      (if (window-live-p window) (emacsvox-speak--destination nil)
        (emacsvox-speak--window-destination 'close-object)))
    result))

(defun emacsvox-speak-announce-server-buffer ()
  "Announce opening of an emacsclient buffer."
  (emacsvox-speak-mode-line)
  (emacsvox-icon 'open-object))

(defun emacsvox--advice-revert-buffer-quick-around (original &rest arguments)
  "Announce a successful refresh by ORIGINAL, leaving a refusal quiet."
  (if (not (ems-interactive-p 'revert-buffer-quick)) (apply original arguments)
    (let* ((tick (buffer-chars-modified-tick))
           (result (apply original arguments)))
      ;; A mode-specific reverter can replace the contents and return nil.
      (when (or result (/= tick (buffer-chars-modified-tick)))
        (emacsvox-speak--destination 'open-object))
      result)))

(provide 'emacsvox-advice-windows)
;;; emacsvox-advice-windows.el ends here

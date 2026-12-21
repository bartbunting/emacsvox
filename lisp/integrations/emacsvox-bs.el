;;; emacsvox-bs.el --- speech-enable bs -*- lexical-binding: t; -*-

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

;; speech-enable bs.el -- an alternative to Emacs' default  list-buffers

;;; Code:

;;; Dependencies and declarations:

(require 'emacsvox-preamble)
(require 'emacsvox-aural-provider-workflows)
(require 'emacsvox-aural-submission)
(require 'bs)

;;;  Helpers:

(defun emacsvox-bs--buffer-facts (modified read-only)
  "Return semantic facts for a buffer with MODIFIED and READ-ONLY state."
  (let ((states
         (delq
          nil
          (list
           (and modified 'modified)
           (and read-only 'read-only)))))
    (append
     '(:role buffer-entry)
     (when states (list :states states)))))

(defun emacsvox-bs--submit
    (content facts occasion &optional icon)
  "Submit BS CONTENT under FACTS and OCCASION with optional legacy ICON."
  (let ((actions
         (when icon
           (list (emacsvox-aural-compatibility-icon icon)))))
    (if (and (stringp content) (> (length content) 0))
        (emacsvox-aural-submit
         content
         :facts facts
         :module 'bs
         :occasion occasion
         :compatibility-actions actions)
      (emacsvox-aural-submit-actions
       :facts facts
       :module 'bs
       :occasion occasion
       :compatibility-actions actions))))

(declare-function emacsvox--protect-buffer-name "emacsvox-advice-input")
(declare-function emacsvox-speak--format-status "emacsvox-speak-status")

(defun emacsvox-bs--protect-name (name)
  "Keep the displayed NAME and its mouse properties with any title masks."
  (if (fboundp 'emacsvox--protect-buffer-name)
      (emacsvox--protect-buffer-name name)
    name))

(advice-add 'bs--get-name :filter-return #'emacsvox-bs--protect-name)

(defun emacsvox-bs--mode-label ()
  "Format the mode label in the target buffer."
  (if (and noninteractive (stringp mode-name))
      mode-name
    (emacsvox-speak--format-status mode-name)))

(defun emacsvox-bs--buffer-summary ()
  "Return a concise voice-preserving summary of the selected buffer."
  (let ((mode (downcase (emacsvox-aural--feedback-copy (emacsvox-bs--mode-label))))
        (start 0))
    (while (< start (length mode))
      (let ((end (next-property-change start mode (length mode))))
        (unless (or (get-text-property start 'personality mode)
                    (emacsvox-aural--string-style
                     mode start (emacsvox-aural--string-face-snapshot mode start)))
          (put-text-property start end 'personality 'voice-animate mode))
        (setq start end)))
    (concat
     (propertize (emacsvox-aural--feedback-buffer-name) 'personality 'voice-lighten-medium)
     ", " mode)))

(defun emacsvox-bs--submit-current-buffer (icon)
  "Submit the selected buffer summary with leading compatibility ICON."
  (emacsvox-bs--submit
   (emacsvox-bs--buffer-summary)
   (emacsvox-bs--buffer-facts
    (buffer-modified-p) buffer-read-only)
   'state-change icon))

(defun emacsvox-bs--submit-action (icon)
  "Submit an action-only BS presentation with compatibility ICON."
  (emacsvox-bs--submit
   nil '(:role buffer-entry) 'state-change icon))

(defun emacsvox-bs-speak-buffer-line (&optional icon)
  "Speak information about the BS buffer row at point.
Optional ICON precedes the row in the same native transaction."
  (interactive)
  (unless (eq major-mode 'bs-mode)
    (error "This command can only be used in buffer menus"))
  (emacsvox-bs--present-row icon))

(defun emacsvox-bs--present-row (&optional icon label)
  "Read a BS row after optional LABEL, with ICON in the same presentation."
  (let ((buffer (and bs-current-list (save-excursion (bs--current-buffer)))))
    (cond
     ((null bs-current-list)
      (emacsvox-bs--submit "No buffers" nil 'navigation
                           (and (eq icon 'delete-object) icon)))
     ((buffer-live-p buffer)
      (let ((summary
             (with-current-buffer buffer
               (let ((file (or buffer-file-name (bound-and-true-p list-buffers-directory))))
                 (concat
                  (emacsvox-aural--feedback-buffer-name) " " (emacsvox-bs--mode-label)
                  (when file (format " visiting %s" file))
                  (propertize " with size " 'personality 'voice-smoothen)
                  (number-to-string (buffer-size)))))))
        (emacsvox-bs--submit
         (if label (concat label ". " summary) summary)
         (emacsvox-aural--buffer-entry-facts buffer) 'navigation icon)))
     (t
      (emacsvox-bs--submit
       (buffer-substring
        (line-beginning-position) (line-end-position))
       '(:role buffer-entry) 'inspection 'warn-user)))))

;;;  speech enable interactive commands 

(defun emacsvox--advice-bs-mode-after (&rest _)
  "Enable legacy voices and native aural context in BS mode."
  (setq voice-lock-mode t)
  (setq-local emacsvox-aural-module 'bs))

(advice-add 'bs-mode :after #'emacsvox--advice-bs-mode-after)

(defun emacsvox--advice-bs-kill-after (&rest _)
  "Present the buffer selected after leaving BS."
  (when (ems-interactive-p 'bs-kill)
    (emacsvox-bs--submit-current-buffer 'close-object)))

(advice-add 'bs-kill :after #'emacsvox--advice-bs-kill-after)

(defun emacsvox--advice-bs-abort-after (&rest _)
  "Present the buffer restored after aborting BS."
  (when (ems-interactive-p 'bs-abort)
    (emacsvox-bs--submit-current-buffer 'close-object)))

(advice-add 'bs-abort :after #'emacsvox--advice-bs-abort-after)

(defun emacsvox--advice-bs-set-configuration-and-refresh-after (&rest _)
  "Confirm an interactive BS configuration refresh."
  (when (ems-interactive-p 'bs-set-configuration-and-refresh)
    (emacsvox-bs--submit-action 'select-object)))

(advice-add 'bs-set-configuration-and-refresh :after
            #'emacsvox--advice-bs-set-configuration-and-refresh-after)

(defun emacsvox--advice-bs-refresh-after (&rest _)
  "Confirm an interactive BS refresh."
  (when (ems-interactive-p 'bs-refresh)
    (emacsvox-bs--submit-action 'select-object)))

(advice-add 'bs-refresh :after #'emacsvox--advice-bs-refresh-after)

(defun emacsvox--advice-bs-view-after (&rest _)
  "Present the buffer opened from BS."
  (when (ems-interactive-p 'bs-view)
    (emacsvox-bs--submit-current-buffer 'open-object)))

(advice-add 'bs-view :after #'emacsvox--advice-bs-view-after)

(defun emacsvox--advice-bs-select-after (&rest _)
  "Present the buffer selected from BS."
  (when (ems-interactive-p 'bs-select)
    (emacsvox-bs--submit-current-buffer 'open-object)))

(advice-add 'bs-select :after #'emacsvox--advice-bs-select-after)

(defun emacsvox--advice-bs-select-other-window-after (&rest _)
  "Present the buffer selected in another window."
  (when (ems-interactive-p 'bs-select-other-window)
    (emacsvox-bs--submit-current-buffer 'open-object)))

(advice-add 'bs-select-other-window :after
            #'emacsvox--advice-bs-select-other-window-after)

(declare-function emacsvox--present-displayed-window "emacsvox-advice-windows")

(defun emacsvox--advice-bs-tmp-select-other-window-filter-return (window)
  "Describe the preview in WINDOW while leaving focus in BS."
  (when (ems-interactive-p 'bs-tmp-select-other-window)
    (if (window-live-p window)
        (with-current-buffer (window-buffer window)
          (emacsvox-bs--submit-current-buffer 'open-object))
      (emacsvox--present-displayed-window window 'bs)))
  window)

(advice-add 'bs-tmp-select-other-window :filter-return
            #'emacsvox--advice-bs-tmp-select-other-window-filter-return)

(defun emacsvox--advice-bs-select-other-frame-after (&rest _)
  "Present the buffer selected in another frame."
  (when (ems-interactive-p 'bs-select-other-frame)
    (emacsvox-bs--submit-current-buffer 'open-object)))

(advice-add 'bs-select-other-frame :after
            #'emacsvox--advice-bs-select-other-frame-after)

(defun emacsvox--advice-bs-select-in-one-window-after (&rest _)
  "Present the buffer selected in one window."
  (when (ems-interactive-p 'bs-select-in-one-window)
    (emacsvox-bs--submit-current-buffer 'open-object)))

(advice-add 'bs-select-in-one-window :after
            #'emacsvox--advice-bs-select-in-one-window-after)

(defun emacsvox--advice-bs-bury-buffer-after (&rest _)
  "Confirm burying the selected buffer."
  (when (ems-interactive-p 'bs-bury-buffer)
    (emacsvox-bs--submit-action 'close-object)))

(advice-add 'bs-bury-buffer :after #'emacsvox--advice-bs-bury-buffer-after)

(defvar emacsvox--batch-save-observer)

(defun emacsvox--advice-bs-save-around (original &rest args)
  "Confirm a completed write by ORIGINAL to the buffer on this row."
  (if (not (ems-interactive-p 'bs-save)) (apply original args)
    (let* ((target (bs--current-buffer))
           saved
           (emacsvox--batch-save-observer
            (lambda () (when (eq (current-buffer) target) (setq saved t)))))
      (prog1 (apply original args)
        (when saved
          (emacsvox-bs--submit
           nil '(:role buffer-entry :events (operation-completed))
           'state-change 'save-object))))))

(advice-add 'bs-save :around #'emacsvox--advice-bs-save-around)

(defun emacsvox--advice-bs-toggle-current-to-show-after (&rest _)
  "Confirm changing the selected buffer's visibility."
  (when (ems-interactive-p 'bs-toggle-current-to-show)
    (emacsvox-bs-speak-buffer-line 'button)))

(advice-add 'bs-toggle-current-to-show :after
            #'emacsvox--advice-bs-toggle-current-to-show-after)

(defun emacsvox--advice-bs-set-current-buffer-to-show-never-after (&rest _)
  "Confirm changing the selected buffer's visibility."
  (when (ems-interactive-p 'bs-set-current-buffer-to-show-never)
    (emacsvox-bs-speak-buffer-line 'button)))

(advice-add 'bs-set-current-buffer-to-show-never :after
            #'emacsvox--advice-bs-set-current-buffer-to-show-never-after)

(defun emacsvox-bs--mark (original &rest args)
  "Describe changes to the set of marked buffers made by ORIGINAL with ARGS."
  (let ((mark (ems-interactive-p 'bs-mark-current)))
    (if (not (or mark (ems-interactive-p 'bs-unmark-current)
                 (ems-interactive-p 'bs-unmark-previous)
                 (ems-interactive-p 'bs-unmark-all)))
        (apply original args)
      ;; Unmarking can remove elements destructively.  A count can also
      ;; wrap around and visit a buffer more than once.
      (let ((before (copy-sequence bs--marked-buffers))
            (start (pos-bol)))
        (prog1 (apply original args)
          (let* ((changes (if mark
                              (cl-set-difference bs--marked-buffers before)
                            (cl-set-difference before bs--marked-buffers)))
                 (moved (/= start (pos-bol)))
                 (target (and moved bs-current-list (save-excursion (bs--current-buffer))))
                 (label (emacsvox-aural--buffer-mark-label
                         (if mark 'mark 'unmark) changes target))
                 (icon (and changes (if mark 'mark-object 'deselect-object))))
            (cond
             (moved (emacsvox-bs--present-row icon label))
             (label (emacsvox-bs--submit label nil 'state-change icon))
             ((not bs-current-list) (emacsvox-bs--present-row)))))))))

(dolist (command '(bs-mark-current bs-unmark-current bs-unmark-previous bs-unmark-all))
  (advice-add command :around #'emacsvox-bs--mark))

(defun emacsvox--advice-bs-delete-after (&rest _)
  "Present the row selected after deleting a buffer."
  (when (ems-interactive-p 'bs-delete)
    (emacsvox-bs-speak-buffer-line 'delete-object)))

(advice-add 'bs-delete :after #'emacsvox--advice-bs-delete-after)

(defun emacsvox--advice-bs-delete-backward-after (&rest _)
  "Present the row selected after deleting backward."
  (when (ems-interactive-p 'bs-delete-backward)
    (emacsvox-bs-speak-buffer-line 'delete-object)))

(advice-add 'bs-delete-backward :after #'emacsvox--advice-bs-delete-backward-after)

(defun emacsvox-bs--move (count)
  "Read the row reached, or a boundary when COUNT has nowhere to go."
  (if (and (/= count 0) bs-current-list (null (cdr bs-current-list)))
      (emacsvox-bs--submit (if (> count 0) "Last buffer" "First buffer")
                          nil 'navigation)
    (emacsvox-bs-speak-buffer-line 'select-object)))

(defun emacsvox--advice-bs-up-after (&optional count)
  "Read the destination after moving up by COUNT rows."
  (when (ems-interactive-p 'bs-up)
    (emacsvox-bs--move (- (or count 1)))))

(advice-add 'bs-up :after #'emacsvox--advice-bs-up-after)

(defun emacsvox--advice-bs-down-after (&optional count)
  "Read the destination after moving down by COUNT rows."
  (when (ems-interactive-p 'bs-down)
    (emacsvox-bs--move (or count 1))))

(advice-add 'bs-down :after #'emacsvox--advice-bs-down-after)

(defvar emacsvox--message-presenter)

(defun emacsvox-bs--cycle (original &rest args)
  "Keep the list of other buffers on screen and read ORIGINAL's destination."
  (if (not (or (ems-interactive-p 'bs-cycle-next)
               (ems-interactive-p 'bs-cycle-previous)))
      (apply original args)
    (let* ((outer (bound-and-true-p emacsvox--message-presenter))
           (emacsvox--message-presenter
            (lambda (args text)
              (or (member (car args) '("Next buffers: %s" "Previous buffers: %s"))
                  (and outer (funcall outer args text))))))
      (prog1 (apply original args)
        (emacsvox-bs--submit-current-buffer 'select-object)))))

(advice-add 'bs-cycle-next :around #'emacsvox-bs--cycle)
(advice-add 'bs-cycle-previous :around #'emacsvox-bs--cycle)

(provide 'emacsvox-bs)

;;; emacsvox-bs.el ends here

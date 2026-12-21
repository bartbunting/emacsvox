;;; emacsvox-bookmark.el --- Speech enable bookmark -*- lexical-binding: t -*-

;; Copyright (c) 1995 -- 2024, T. V. Raman
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, Speak, Spoken Output, bookmark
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
;; Speech enable bookmarks
;;; Code:

;;; Dependencies and declarations:

(require 'emacsvox-preamble)
(require 'emacsvox-aural-source)
(require 'emacsvox-aural-submission)
(require 'bookmark)

(defmacro emacsvox-bookmark--define-after-advice (target &rest body)
  "Define direct after advice for interactive Bookmark TARGET using BODY."
  (declare (indent 1))
  (let ((function
         (intern (format "emacsvox--advice-%s-after" target))))
    `(progn
       (defun ,function (&rest _)
         ,(format "Provide spoken feedback after `%s'." target)
         (when (ems-interactive-p ',target)
           ,@body))
       (advice-add
        ',target :after #',function '((name . emacsvox))))))

;;;   bookmarks

(declare-function emacsvox--protect-buffer-name "emacsvox-advice-input")

(defun emacsvox-bookmark--notice (text &optional cue events)
  "Present TEXT once for an explicit command, with optional CUE and EVENTS."
  (emacsvox-aural-submit
   text :module 'bookmark :occasion (if events 'state-change 'inspection)
   :facts (when events (list :events events))
   :compatibility-actions (when cue (list (emacsvox-aural-compatibility-icon cue)))
   :delivery-policy 'replaceable :replacement-key 'speaker
   :interruption-policy 'lane))

(defun emacsvox-bookmark--set (original &rest args)
  "Confirm the bookmark name set by ORIGINAL with ARGS.
Emacs strips properties on storage.  Keep a copy of the name as
entered only for this confirmation, including marks from Control w."
  (if (not (or (ems-interactive-p 'bookmark-set)
               (ems-interactive-p 'bookmark-set-no-overwrite)))
      (apply original args)
    (let* ((source (current-buffer))
           (depth (1+ (minibuffer-depth)))
           entered
           (minibuffer-exit-hook
            (cons (lambda ()
                    ;; Completion packages can replace the prompt's keymap.
                    (when (and bookmark-current-buffer (= depth (minibuffer-depth))
                               (not entered))
                      (let ((input (minibuffer-contents)))
                        (setq entered
                              (cond ((not (string-empty-p input)) input)
                                    ((consp minibuffer-default) (car minibuffer-default))
                                    (t minibuffer-default))))))
                  minibuffer-exit-hook)))
      (prog1 (apply original args)
        (when-let* (((buffer-live-p source))
                    (name (buffer-local-value 'bookmark-current-bookmark source))
                    ((stringp name)))
          (when (equal name entered) (setq name entered))
          (when (equal name (buffer-name source))
            (setq name (emacsvox--protect-buffer-name name)))
          (emacsvox-bookmark--notice
           (concat "Set bookmark " name) 'mark-object '(object-changed)))))))

(advice-add 'bookmark-set-internal :around #'emacsvox-bookmark--set)

(declare-function emacsvox--protect-insertion "emacsvox-advice-editing")
(declare-function emacsvox--restore-inserted-voices "emacsvox-advice-editing")
(declare-function emacsvox-speak--present-physical-line "emacsvox-speak")

(defun emacsvox--advice-bookmark-yank-word-around (original &rest args)
  "Keep speech marks on the word ORIGINAL inserts in the bookmark name."
  (if (not (ems-interactive-p 'bookmark-yank-word)) (apply original args)
    (let ((from bookmark-yank-point) (start (point)))
      (prog1 (apply original args)
        (when (< start (point))
          ;; Emacs inserts plain text. Restore only speech properties
          ;; from this word, leaving the prompt's own visibility intact.
          (let* ((word (with-current-buffer bookmark-current-buffer
                         (buffer-substring from bookmark-yank-point)))
                 (mask (emacsvox-aural-source-substring
                        from bookmark-yank-point bookmark-current-buffer))
                 (emacsvox-aural-submission-module 'bookmark)
                 (emacsvox-aural-submission-occasion 'state-change)
                 (emacsvox-aural-submission-facts '(:events (object-changed))))
            (emacsvox--protect-insertion word mask start (point))
            (emacsvox--restore-inserted-voices start (point) word)
            (emacsvox-speak--present-physical-line
             nil (list (emacsvox-aural-compatibility-icon 'yank-object)))))))))

(advice-add 'bookmark-yank-word :around #'emacsvox--advice-bookmark-yank-word-around)

(declare-function emacsvox--present-displayed-window "emacsvox-advice-windows")

(defun emacsvox-bookmark--destination (icon &optional preview)
  "Read the landed line with ICON.  A PREVIEW leaves focus in the list."
  (let ((emacsvox-aural-submission-module 'bookmark)
        (emacsvox-aural-submission-occasion (if preview 'inspection 'navigation))
        (emacsvox-aural-submission-facts
         (if preview '(:events (operation-completed)) '(:events (focus-entered)))))
    (emacsvox-speak--present-physical-line
     nil (list (emacsvox-aural-compatibility-icon icon))
     (list 'bookmark 'position (point)))))

(dolist (target '(bookmark-jump bookmark-jump-other-window bookmark-jump-other-frame))
  (eval
   `(emacsvox-bookmark--define-after-advice ,target
      (emacsvox-bookmark--destination 'large-movement))))

(defun emacsvox--advice-bookmark-bmenu-list-after (&rest _)
  "Read the selected row after any interactive list command."
  (when (or (ems-interactive-p 'bookmark-bmenu-list)
            (ems-interactive-p 'list-bookmarks)
            (ems-interactive-p 'edit-bookmarks))
    (if tabulated-list-entries
        (emacsvox-bookmark--destination 'open-object)
      (emacsvox-bookmark--notice "No bookmarks" 'open-object))))

(advice-add 'bookmark-bmenu-list :after #'emacsvox--advice-bookmark-bmenu-list-after
            '((name . emacsvox)))

(dolist (target '(bookmark-bmenu-this-window bookmark-bmenu-select
                   bookmark-bmenu-other-window bookmark-bmenu-other-frame
                   bookmark-bmenu-1-window bookmark-bmenu-2-window))
  (eval
   `(emacsvox-bookmark--define-after-advice ,target
      (emacsvox-bookmark--destination 'open-object))))

(defun emacsvox-bookmark--preview (original bookmark display)
  "Follow DISPLAY's window after ORIGINAL places it at BOOKMARK."
  (if (not (ems-interactive-p 'bookmark-bmenu-switch-other-window))
      (funcall original bookmark display)
    ;; Emacs 30 leaves the file current here and Emacs 31 leaves the
    ;; list current. Both versions set window point after displaying it.
    (let (window)
      (prog1 (funcall original bookmark
                      (lambda (buffer) (setq window (funcall display buffer))))
        (if (window-live-p window)
            (with-selected-window window
              (emacsvox-bookmark--destination 'open-object t))
          (emacsvox--present-displayed-window window 'bookmark))))))

(advice-add 'bookmark--jump-via :around #'emacsvox-bookmark--preview)

(emacsvox-bookmark--define-after-advice bookmark-bmenu-edit-annotation
  (emacsvox-icon 'open-object)
  (emacsvox-speak-mode-line))

(dolist
    (target
     '(bookmark-bmenu-delete
       bookmark-bmenu-delete-backwards))
  (eval
   `(emacsvox-bookmark--define-after-advice ,target
      (emacsvox-icon 'delete-object)
      (emacsvox-speak-line))))

(dolist
    (target
     '(bookmark-bmenu-unmark
       bookmark-bmenu-backup-unmark))
  (eval
   `(emacsvox-bookmark--define-after-advice ,target
      (emacsvox-icon 'deselect-object)
      (emacsvox-speak-line))))

(emacsvox-bookmark--define-after-advice bookmark-edit-annotation-confirm
  (emacsvox-icon 'task-done)
  (emacsvox-speak-line))

(defvar emacsvox-aural-module)
(defvar emacsvox-speak--passage-icon)
(declare-function emacsvox-speak-current-window "emacsvox-speak-windows")

(emacsvox-bookmark--define-after-advice bookmark-bmenu-show-annotation
  ;; With no note, Emacs leaves any earlier annotation on display.
  (let ((note (bookmark-get-annotation (bookmark-bmenu-bookmark))))
    (if (or (null note) (string-empty-p note))
        (emacsvox-bookmark--notice "No annotation")
      (when-let* ((window (get-buffer-window "*Bookmark Annotation*" t)))
        (with-selected-window window
          (let ((emacsvox-aural-module 'bookmark)
                (emacsvox-speak--passage-icon 'open-object))
            (emacsvox-speak-current-window)))))))

(emacsvox-bookmark--define-after-advice bookmark-bmenu-show-all-annotations
  (emacsvox-icon 'open-object)
  (message "Displayed all annotations in other window"))

(emacsvox-bookmark--define-after-advice bookmark-bmenu-mark
  (emacsvox-icon 'mark-object)
  (emacsvox-speak-line))

(provide 'emacsvox-bookmark)

;;; emacsvox-bookmark.el ends here

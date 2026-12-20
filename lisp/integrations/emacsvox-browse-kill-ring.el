;;; emacsvox-browse-kill-ring.el --- kill-ring -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, browse-kill-ring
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
;; Browse the kill ring using 
;; browse-kill-ring.el - interactively insert items from kill-ring 
;;; Code:

;;  required modules

;;; Code:
(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-advice-editing)

(defvar browse-kill-ring-depropertize)
(defvar browse-kill-ring-display-styles)

(defun emacsvox--advice-browse-kill-ring-setup-around (original &rest arguments)
  "Let ORIGINAL filter entries before removing their properties for display.
Each display function uses its copy for review, editing and insertion.
Two equal entries may have different masks.  Leave the kill ring alone."
  (if (not (bound-and-true-p browse-kill-ring-depropertize))
      (apply original arguments)
    (let ((browse-kill-ring-depropertize nil)
          (browse-kill-ring-display-styles
           (mapcar
            (lambda (style)
              (cons (car style)
                    (lambda (items)
                      (funcall (cdr style)
                               (mapcar #'emacsvox--plain-yank-choice items)))))
            browse-kill-ring-display-styles)))
      (apply original arguments))))

;;;  speech-enable interactive commands

(defun emacsvox--advice-browse-kill-ring-undo-other-window-after (&rest _)
  "speak."
  (when (ems-interactive-p 'browse-kill-ring-undo-other-window)
    (emacsvox-icon 'unmodified-object)))

(defvar browse-kill-ring-original-buffer)
(defvar emacsvox--yank-rows)
(defvar emacsvox-aural-submission-module)
(declare-function emacsvox--present-yank "emacsvox-advice" (rows &optional module))

(defun emacsvox--advice-browse-kill-ring-insert-around (original &rest args)
  "Report only what ORIGINAL inserted with ARGS in the destination."
  (if (not (or (ems-interactive-p 'browse-kill-ring-insert-and-quit)
               (ems-interactive-p 'browse-kill-ring-insert)))
      (apply original args)
    (let ((emacsvox--yank-rows (list browse-kill-ring-original-buffer))
          (browser (current-buffer)))
      (prog1 (apply original args)
        (let ((emacsvox-aural-submission-module 'browse-kill-ring))
          (when-let* ((destination (car emacsvox--yank-rows))
                      ((buffer-live-p destination))
                      (rows (nreverse (cdr emacsvox--yank-rows))))
            ;; This command leaves mark alone.  Burying the list can
            ;; also leave point at the beginning of the paste.
            (with-current-buffer destination
              (save-mark-and-excursion
                (set-marker (mark-marker) (nth 1 (car rows)))
                (goto-char (nth 2 (car (last rows))))
                (emacsvox--present-yank rows 'browse-kill-ring))))
          (unless (eq browser (current-buffer))
            (emacsvox-icon 'close-object)))))))

(defun emacsvox--advice-browse-kill-ring-delete-after (&rest _)
  "speak."
  (when (ems-interactive-p 'browse-kill-ring-delete)
    (emacsvox-icon 'delete-object)))

(defvar emacsvox-aural-submission-occasion)
(defvar emacsvox-aural-submission-facts)
(declare-function browse-kill-ring-target-overlay-at "browse-kill-ring")
(declare-function emacsvox-speak--present-physical-line "emacsvox-speak")
(declare-function emacsvox-aural-compatibility-icon "emacsvox-aural-submission")

(defconst emacsvox-browse-kill-ring--moves
  '(browse-kill-ring-forward browse-kill-ring-previous
    browse-kill-ring-search-forward browse-kill-ring-search-backward))

(defvar ems--large-text-size)
(defvar browse-kill-ring-display-style)
(declare-function emacsvox--selection-private-p "emacsvox-advice")

(defun emacsvox-browse-kill-ring--entry (overlay)
  "Read the displayed entry inside OVERLAY without the separator."
  (let* ((start (overlay-start overlay))
         (end (overlay-end overlay))
         (size (length (overlay-get overlay 'browse-kill-ring-target)))
         (id (list 'browse-kill-ring 'position start))
         (actions (list (emacsvox-aural-compatibility-icon 'select-object)))
         (emacsvox-aural-submission-module 'browse-kill-ring)
         (emacsvox-aural-submission-occasion 'navigation)
         (emacsvox-aural-submission-facts '(:events (focus-entered)))
         (text
          (if (>= size ems--large-text-size)
              (if (emacsvox--selection-private-p start end) "Hidden text"
                (format "%d characters" size))
            (let ((content (emacsvox-aural-source-substring start end)))
              (if (not (eq browse-kill-ring-display-style 'one-line)) content
                ;; Preserve literal escapes and the browser's display limit.
                (replace-regexp-in-string
                 "\\\\n" (lambda (match)
                           (if (get-text-property 0 'browse-kill-ring-extra match)
                               "\n" match))
                 content t t))))))
    (if (string-blank-p text)
        (emacsvox-speak--present-physical-line nil actions id)
      (emacsvox-aural-submit
       (propertize text emacsvox-aural-object-property id)
       :module 'browse-kill-ring :occasion 'navigation
       :facts emacsvox-aural-submission-facts :compatibility-actions actions))))

(defun emacsvox--advice-browse-kill-ring-move-around (original &rest args)
  "Report the entry reached by ORIGINAL with ARGS, preserving search failures."
  (if-let* ((command (cl-find-if #'ems-interactive-p emacsvox-browse-kill-ring--moves)))
      (let ((from (browse-kill-ring-target-overlay-at (point) t)))
        (prog1 (apply original args)
          (let ((to (browse-kill-ring-target-overlay-at (point) t)))
            ;; Equal text can occupy distinct entries.  A failed search
            ;; restores point and reports its own result.
            (cond
             ((and to (not (eq from to))) (emacsvox-browse-kill-ring--entry to))
             ((memq command '(browse-kill-ring-forward browse-kill-ring-previous))
              (let ((step (* (if (eq command 'browse-kill-ring-previous) -1 1)
                             (prefix-numeric-value (car args)))))
                (unless (zerop step)
                  (emacsvox-aural-submit
                   (cond ((= (point-min) (point-max)) "No entries")
                         ((< step 0) "First entry")
                         (t "Last entry"))
                   :module 'browse-kill-ring :occasion 'navigation
                   :facts '(:events (operation-failed))))))))))
    (apply original args)))

(defun emacsvox--advice-browse-kill-ring-quit-after (&rest _)
  "speak."
  (when (ems-interactive-p 'browse-kill-ring-quit)
    (emacsvox-icon 'close-object) (emacsvox-speak-mode-line)))

(defun emacsvox--advice-browse-kill-ring-edit-after (&rest _)
  "speak."
  (when (ems-interactive-p 'browse-kill-ring-edit)
    (emacsvox-icon 'open-object)))

(defun emacsvox--advice-browse-kill-ring-edit-finish-after (&rest _)
  "speak."
  (when (ems-interactive-p 'browse-kill-ring-edit-finish)
    (emacsvox-icon 'close-object)))

(defun emacsvox--advice-browse-kill-ring-occur-after (&rest _)
  "speak."
  (when (ems-interactive-p 'browse-kill-ring-occur)
    (emacsvox-icon 'open-object)))

(defun emacsvox--advice-browse-kill-ring-update-after (&rest _)
  "speak."
  (when (ems-interactive-p 'browse-kill-ring-update)
    (emacsvox-icon 'task-done)))

(defun emacsvox--advice-browse-kill-ring-after (&rest _)
  "speak."
  (when (ems-interactive-p 'browse-kill-ring)
    (emacsvox-icon 'open-object) (emacsvox-speak-mode-line)))

(defconst emacsvox-browse-kill-ring--advice
  '((browse-kill-ring-setup emacsvox--advice-browse-kill-ring-setup-around :around)
    (browse-kill-ring-undo-other-window
     emacsvox--advice-browse-kill-ring-undo-other-window-after)
    (browse-kill-ring-insert
     emacsvox--advice-browse-kill-ring-insert-around :around)
    (browse-kill-ring-insert-and-quit
     emacsvox--advice-browse-kill-ring-insert-around :around)
    (browse-kill-ring-delete
     emacsvox--advice-browse-kill-ring-delete-after)
    (browse-kill-ring-forward
     emacsvox--advice-browse-kill-ring-move-around :around)
    (browse-kill-ring-previous
     emacsvox--advice-browse-kill-ring-move-around :around)
    (browse-kill-ring-quit
     emacsvox--advice-browse-kill-ring-quit-after)
    (browse-kill-ring-edit
     emacsvox--advice-browse-kill-ring-edit-after)
    (browse-kill-ring-edit-finish
     emacsvox--advice-browse-kill-ring-edit-finish-after)
    (browse-kill-ring-occur
     emacsvox--advice-browse-kill-ring-occur-after)
    (browse-kill-ring-update
     emacsvox--advice-browse-kill-ring-update-after)
    (browse-kill-ring emacsvox--advice-browse-kill-ring-after)
    (browse-kill-ring-search-forward
     emacsvox--advice-browse-kill-ring-move-around :around)
    (browse-kill-ring-search-backward
     emacsvox--advice-browse-kill-ring-move-around :around))
  "Browse Kill Ring targets and their native advice functions.")

(defun emacsvox-browse-kill-ring--install-advice ()
  "Install Browse Kill Ring advice after the optional package loads."
  (dolist (entry emacsvox-browse-kill-ring--advice)
    (pcase-let ((`(,target ,function . ,where) entry))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target (or (car where) :after) function '((name . emacsvox)))))))

(with-eval-after-load 'browse-kill-ring
  (emacsvox-browse-kill-ring--install-advice))

;;;  add keybinding on emacsvox desktop
(cl-eval-when (load)
  (define-key emacsvox-keymap "\C-k" 'browse-kill-ring))

(provide 'emacsvox-browse-kill-ring)

;;; emacsvox-browse-kill-ring.el ends here

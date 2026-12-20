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

(defvar browse-kill-ring-depropertize)
(defvar browse-kill-ring-display-styles)
(declare-function emacsvox--text-for-insertion "emacsvox-advice-editing")
(declare-function emacsvox--filter-kill "emacsvox-advice-editing")

(defun emacsvox-browse-kill-ring--plain-item (text)
  "Strip formatting from TEXT while retaining explicit speech masks."
  (emacsvox--filter-kill 0 (length text) (lambda () (substring-no-properties text))
                         (emacsvox--text-for-insertion text)))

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
                               (mapcar #'emacsvox-browse-kill-ring--plain-item items)))))
            browse-kill-ring-display-styles)))
      (apply original arguments))))

;;;  speech-enable interactive commands

(defun emacsvox--advice-browse-kill-ring-undo-other-window-after (&rest _)
  "speak."
  (when (ems-interactive-p 'browse-kill-ring-undo-other-window)
    (emacsvox-icon 'unmodified-object)))

(defun emacsvox--advice-browse-kill-ring-insert-after (&rest _)
  "speak."
  (when (ems-interactive-p 'browse-kill-ring-insert)
    (emacsvox-icon 'yank-object)))

(defun emacsvox--advice-browse-kill-ring-insert-and-quit-after (&rest _)
  "speak."
  (when (ems-interactive-p 'browse-kill-ring-insert-and-quit)
    (emacsvox-icon 'yank-object) (emacsvox-speak-line)
    (emacsvox-icon 'close-object)))

(defun emacsvox--advice-browse-kill-ring-delete-after (&rest _)
  "speak."
  (when (ems-interactive-p 'browse-kill-ring-delete)
    (emacsvox-icon 'delete-object)))

(defun emacsvox--advice-browse-kill-ring-forward-after (&rest _)
  "speak."
  (when (ems-interactive-p 'browse-kill-ring-forward)
    (emacsvox-speak-line) (emacsvox-icon 'select-object)))

(defun emacsvox--advice-browse-kill-ring-previous-after (&rest _)
  "speak."
  (when (ems-interactive-p 'browse-kill-ring-previous)
    (emacsvox-speak-line) (emacsvox-icon 'select-object)))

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

(defun emacsvox--advice-browse-kill-ring-search-forward-after (&rest _)
  "speak."
  (when (ems-interactive-p 'browse-kill-ring-search-forward)
    (emacsvox-speak-line) (emacsvox-icon 'select-object)))

(defun emacsvox--advice-browse-kill-ring-search-backward-after (&rest _)
  "speak."
  (when (ems-interactive-p 'browse-kill-ring-search-backward)
    (emacsvox-speak-line) (emacsvox-icon 'select-object)))

(defconst emacsvox-browse-kill-ring--advice
  '((browse-kill-ring-setup emacsvox--advice-browse-kill-ring-setup-around :around)
    (browse-kill-ring-undo-other-window
     emacsvox--advice-browse-kill-ring-undo-other-window-after)
    (browse-kill-ring-insert
     emacsvox--advice-browse-kill-ring-insert-after)
    (browse-kill-ring-insert-and-quit
     emacsvox--advice-browse-kill-ring-insert-and-quit-after)
    (browse-kill-ring-delete
     emacsvox--advice-browse-kill-ring-delete-after)
    (browse-kill-ring-forward
     emacsvox--advice-browse-kill-ring-forward-after)
    (browse-kill-ring-previous
     emacsvox--advice-browse-kill-ring-previous-after)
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
     emacsvox--advice-browse-kill-ring-search-forward-after)
    (browse-kill-ring-search-backward
     emacsvox--advice-browse-kill-ring-search-backward-after))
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

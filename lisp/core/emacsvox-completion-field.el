;;; emacsvox-completion-field.el --- Follow a moving completion field  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Bart Bunting
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Bart Bunting <bart@ursys.com.au>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, Audio Desktop, completion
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

;; Emacs shares one completion session across buffers.  The end marker
;; identifies a particular session even when a new one opens at the same
;; position.  Keep the representation of that session here so readers
;; and editors need no knowledge of the active completion interface.

;;; Code:

(require 'minibuffer)

(defun emacsvox-completion-field--bounds ()
  "Return the start and end of the current completion as a list."
  (when completion-in-region--data
    (list (car completion-in-region--data) (cadr completion-in-region--data))))

(defun emacsvox-completion-field--table ()
  "Return the table for the current completion."
  (nth 2 completion-in-region--data))

(defvar-local emacsvox-completion-field--tracked nil
  "End marker, original start and offset in a moving input region.")

(defun emacsvox-completion-field--forget ()
  "Stop following the previous field when Emacs changes sessions."
  (setq emacsvox-completion-field--tracked nil)
  (remove-hook 'completion-in-region-mode-hook #'emacsvox-completion-field--forget t))

(defun emacsvox-completion-field--track (start offset)
  "Follow the field opened at START, at OFFSET from the beginning of input."
  (when-let* ((completion-in-region-mode)
              (end (cadr completion-in-region--data))
              ((and (markerp end) (eq (marker-buffer end) (current-buffer))
                    (= start (car completion-in-region--data)))))
    (setq emacsvox-completion-field--tracked (list end start offset))
    (add-hook 'completion-in-region-mode-hook #'emacsvox-completion-field--forget nil t)))

(defun emacsvox-completion-field--active-p ()
  "Whether the tracked field still belongs to the current session and buffer."
  (when-let* ((end (car emacsvox-completion-field--tracked)))
    (and completion-in-region-mode
         (eq end (cadr completion-in-region--data))
         (eq (marker-buffer end) (current-buffer)))))

(defun emacsvox-completion-field--close ()
  "End only the tracked completion, even if another has taken its place."
  (when emacsvox-completion-field--tracked
    (if (emacsvox-completion-field--active-p)
        (completion-in-region-mode -1)
      (emacsvox-completion-field--forget))))

(defun emacsvox-completion-field--follow (bounds)
  "Realign the active field within input BOUNDS, a pair of positions.
If the input disappears or no longer contains the field, end completion."
  (when (emacsvox-completion-field--active-p)
    (pcase-let ((`(,end ,start ,offset) emacsvox-completion-field--tracked))
      (if-let* ((bounds) (position (+ (car bounds) offset))
                ((<= (car bounds) position end (cdr bounds))))
          ;; Emacs rechecks the original marker.  A completion interface
          ;; may also keep a numeric start for inserting the chosen text.
          (progn
            (when (markerp start) (set-marker start position))
            (if (markerp (car completion-in-region--data))
                (set-marker (car completion-in-region--data) position)
              (setcar completion-in-region--data position)))
        (emacsvox-completion-field--close)))))

(provide 'emacsvox-completion-field)
;;; emacsvox-completion-field.el ends here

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

(defvar emacsvox-completion-field--interface-function #'funcall
  "Call a completion command with any temporary interface bindings.")

(defvar emacsvox-completion-field--menu-functions nil
  "Functions identifying the interface that owns a completion keymap.")

(defun emacsvox-completion-field--active-menu ()
  "Identify the tracked menu, including Emacs's own completion list."
  (when (emacsvox-completion-field--active-p)
    (or (run-hook-with-args-until-success
         'emacsvox-completion-field--menu-functions
         (cdr (assq 'completion-in-region-mode minor-mode-overriding-map-alist)))
        'completion)))

(defvar emacsvox-completion-field--release-hook nil
  "Functions to release temporary completion settings when editing ends.")

(defvar emacsvox-completion-field--source nil
  "Buffer whose moving input is being completed.")

(defun emacsvox-completion-field--position-p (position)
  "Whether POSITION is an integer or a marker in this buffer."
  (or (integerp position)
      (and (markerp position) (eq (marker-buffer position) (current-buffer)))))

(defun emacsvox-completion-field--within-p (from to start end)
  "Check that FROM and TO describe a field within START and END."
  (and (emacsvox-completion-field--position-p from)
       (emacsvox-completion-field--position-p to)
       (<= start from to end)))

(declare-function pcomplete-begin "pcomplete" (&optional index offset))
(defvar pcomplete-last)
(defvar ems--interactive-fn-name)

(defun emacsvox-completion-field--source-bounds ()
  "Return the start and end of the input producing this completion list.
PComplete displays its list while the parsed argument is in scope.
A completion in another buffer can leave its markers in the global session."
  (let ((bounds
         (cond
          ((minibufferp) (list (minibuffer-prompt-end) (point-max)))
          ((and (bound-and-true-p pcomplete-last)
                (memq (bound-and-true-p ems--interactive-fn-name) '(pcomplete pcomplete-list)))
           (list (pcomplete-begin 'last) (point)))
          (completion-in-region-mode (emacsvox-completion-field--bounds)))))
    (when (and bounds (emacsvox-completion-field--within-p
                       (car bounds) (cadr bounds) (point-min) (point-max)))
      bounds)))

(defun emacsvox-completion-field--stale-p (problem start end)
  "Check whether PROBLEM refers to field positions within the old START and END."
  ;; Emacs 30 can pass the start marker to a buffer operation.  Emacs 31
  ;; catches the same stale field in `completion-in-region' first.
  (pcase problem
    ((or `(args-out-of-range ,(pred (eq (current-buffer))) ,from ,to)
         `(cl-assertion-failed (<= ,_ (point) ,_) ,from ,_ ,to))
     (emacsvox-completion-field--within-p from to start end))))

(defun emacsvox-completion-field--candidates (function)
  "Report stale positions returned by FUNCTION before a menu skips a source.
The caller can then decide whether the same input is safe to retry."
  (let* ((start (point-min)) (end (point-max))
         (data (funcall function)))
    (pcase data
      (`(,from ,to ,_ . ,_)
       (when (and (eq emacsvox-completion-field--source (current-buffer))
                  (/= start (point-min))
                  (emacsvox-completion-field--within-p from to start end)
                  (not (<= (point-min) from (point) to (point-max))))
         (signal 'args-out-of-range (list (current-buffer) from to)))))
    data))

(defun emacsvox-completion-field--in-region (provider wrap-predicate beg end table &optional pred)
  "Pass BEG, END, TABLE and PRED to PROVIDER and follow its field.
WRAP-PREDICATE scopes subsequent checks to the same editable input."
  (let ((completion-in-region-function provider))
    (if (not (eq emacsvox-completion-field--source (current-buffer)))
        (funcall provider beg end table pred)
      (let ((offset (- beg (point-min)))
            (completion-in-region-mode-predicate
             (when completion-in-region-mode-predicate
               (funcall wrap-predicate completion-in-region-mode-predicate))))
        (prog1 (funcall provider beg end table pred)
          (emacsvox-completion-field--track beg offset))))))

(defun emacsvox-completion-field--complete (command wrap-predicate)
  "Run COMMAND in moving input using the configured completion interface.
COMMAND narrows to the editable text.  WRAP-PREDICATE adapts Emacs's
field predicate so it can find the input again on subsequent commands."
  (let ((emacsvox-completion-field--source (current-buffer)))
    (funcall
     emacsvox-completion-field--interface-function
     (lambda ()
       (let ((completion-in-region-function
              (apply-partially #'emacsvox-completion-field--in-region
                               completion-in-region-function wrap-predicate)))
         (funcall command))))))

(defun emacsvox-completion-field--release ()
  "End a tracked field and restore any temporary interface settings."
  (emacsvox-completion-field--close)
  (run-hooks 'emacsvox-completion-field--release-hook))

(provide 'emacsvox-completion-field)
;;; emacsvox-completion-field.el ends here

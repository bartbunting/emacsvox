;;; emacsvox-terminal-draft-completion.el --- Complete editable terminal input  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Bart Bunting
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Bart Bunting <bart@ursys.com.au>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, Audio Desktop, terminals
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

;; Line editors offer the unsent text to Emacs completion.  Keep the draft
;; boundaries for later field checks, even after the editor has widened.
;; Tab sent to a running application uses the screen reader separately.

;;; Code:

(require 'emacsvox-terminal-session)

(declare-function emacsvox-terminal--protected-row-p "emacsvox-terminal-frontier" ())
(defvar ems--interactive-fn-name)

(defvar emacsvox-terminal--draft-completion-function #'funcall
  "Run a draft completion thunk with any temporary interface bindings.")

(defvar emacsvox-terminal--draft-finish-hook nil
  "Functions that release a completion interface when line editing ends.")

(defvar-local emacsvox-terminal--draft-field nil
  "End marker, live origin, draft start, word start and offset for one popup.")

(defvar emacsvox-terminal--draft-restriction nil
  "Buffer and live bounds while a completion provider examines the draft.")

(defun emacsvox-terminal--draft-position (reader)
  "Read a numeric position from READER before a redraw replaces its marker."
  (let ((position (funcall reader)))
    (if (markerp position) (marker-position position) position)))

(defun emacsvox-terminal--restore-draft-restriction ()
  "Exclude new terminal output before returning to a completion provider.
Output inserted at the start of a narrowed region becomes part of it.
An adapter that replaces the draft can also lose the narrowing entirely."
  (when (eq (car emacsvox-terminal--draft-restriction) (current-buffer))
    (pcase-let* ((`(,_ ,origin ,limit) emacsvox-terminal--draft-restriction)
                 (start (emacsvox-terminal--draft-position origin))
                 (end (emacsvox-terminal--draft-position limit)))
      (if (and start end (<= start end))
          (narrow-to-region start end)
        ;; Line mode ended during the redraw.
        (narrow-to-region (point) (point))))))

(defun emacsvox-terminal--forget-draft-field ()
  "Release the field as soon as its completion session ends."
  (setq emacsvox-terminal--draft-field nil)
  (remove-hook 'completion-in-region-mode-hook #'emacsvox-terminal--forget-draft-field t))

(defun emacsvox-terminal--draft-field-active-p ()
  "Check the specific completion session owned by this draft."
  (and emacsvox-terminal--draft-field completion-in-region-mode
       (eq (car emacsvox-terminal--draft-field) (cadr completion-in-region--data))))

(defun emacsvox-terminal--realign-draft-field ()
  "Move the active field with the draft after a terminal redraw.
Emacs retains the start marker to check the field, while some interfaces
keep a separate integer for selecting a candidate.  New output can be
inserted exactly at the first character of the word."
  (when emacsvox-terminal--draft-field
    (pcase-let ((`(,end ,origin ,start ,beg ,offset) emacsvox-terminal--draft-field))
      (if-let* (((emacsvox-terminal--draft-field-active-p))
                (base (funcall origin))
                (field (+ base offset))
                ((and (eq (marker-buffer end) (current-buffer))
                      (<= (point-min) base field end (point-max)))))
          (progn
            (set-marker start base)
            (when (markerp beg) (set-marker beg field))
            (when (integerp (car completion-in-region--data))
              (setcar completion-in-region--data field)))
        (emacsvox-terminal--forget-draft-field)))))

(defun emacsvox-terminal--track-draft-field (origin start beg)
  "Remember the field at BEG relative to START while ORIGIN follows the input."
  (when-let* ((origin) (completion-in-region-mode)
              (end (cadr completion-in-region--data))
              ((and (markerp end) (eq (marker-buffer end) (current-buffer))
                    (= beg (car completion-in-region--data)))))
    (setq emacsvox-terminal--draft-field (list end origin start beg (- beg start)))
    (add-hook 'completion-in-region-mode-hook #'emacsvox-terminal--forget-draft-field nil t)))

(defun emacsvox-terminal--draft-predicate (predicate start)
  "Check PREDICATE within the draft from START on subsequent commands."
  (let ((end (copy-marker (point-max) t))
        (restriction emacsvox-terminal--draft-restriction))
    (lambda ()
      (and (eq (marker-buffer start) (current-buffer))
           (<= (point-min) start (point) end (point-max))
           (let ((emacsvox-terminal--draft-restriction restriction))
             (save-restriction
               (narrow-to-region start end)
               (funcall predicate)))))))

(defun emacsvox-terminal--run-draft-command (command origin)
  "Keep COMMAND's narrowed input and ORIGIN for subsequent field checks."
  (let* ((provider completion-in-region-function)
         (completion-in-region-function
          (lambda (beg end table &optional pred)
            (let* ((start (copy-marker (point-min)))
                   (completion-in-region-function provider)
                   (completion-in-region-mode-predicate
                    (when completion-in-region-mode-predicate
                      (emacsvox-terminal--draft-predicate completion-in-region-mode-predicate start))))
              (prog1 (funcall provider beg end table pred)
                (emacsvox-terminal--track-draft-field origin start beg))))))
    (funcall command)))

(defun emacsvox-terminal--draft-bound-p (position)
  "Whether POSITION is an integer or a marker in this buffer."
  (or (integerp position)
      (and (markerp position) (eq (marker-buffer position) (current-buffer)))))

(defun emacsvox-terminal--stale-completion-p (problem start end)
  "Check whether PROBLEM refers to field positions within the old START and END."
  ;; Emacs 30 can pass the start marker to a buffer operation.  Emacs 31
  ;; catches the same stale field in `completion-in-region' first.
  (pcase problem
    ((or `(args-out-of-range ,(pred (eq (current-buffer))) ,from ,to)
         `(cl-assertion-failed (<= ,_ (point) ,_) ,from ,_ ,to))
     (and (emacsvox-terminal--draft-bound-p from)
          (emacsvox-terminal--draft-bound-p to)
          (<= start from to end)))))

(defun emacsvox-terminal--unchanged-draft-start (generation offset input)
  "Locate INPUT from GENERATION if point still has the same OFFSET.
INPUT is a digest of the editable text.  Output can change the rest of
the buffer without changing this text or the position within it."
  (pcase-let ((`(,buffer ,origin ,limit) emacsvox-terminal--draft-restriction))
    (when-let* (((eq buffer (current-buffer)))
                ((= generation emacsvox-terminal--generation))
                ((emacsvox-terminal--live-foreground-p))
                ((not (emacsvox-terminal--observation-hold)))
                ((not (emacsvox-terminal--protected-row-p)))
                (start (emacsvox-terminal--draft-position origin))
                (end (emacsvox-terminal--draft-position limit))
                ((= (+ start offset) (point)))
                ((<= (point-min) start (point) end (point-max)))
                ((equal input (secure-hash 'sha256 (current-buffer) start end))))
      start)))

(defun emacsvox-terminal--query-draft (command origin limit &optional retried)
  "Retry COMMAND once if output moved the same draft during a lookup.
Some shell completion functions save numeric positions before waiting
for another process.  Only retry a bounds failure in the unchanged field
between ORIGIN and LIMIT, before the completion interface takes over.
When RETRIED is non-nil, ask for another Tab if output moves it again.
Treat a direct edit or a lost draft as handled to prevent an extra
fallback edit when a completion provider returns nil."
  (let* ((start (and origin (emacsvox-terminal--draft-position origin)))
         (end (emacsvox-terminal--draft-position limit))
         (generation emacsvox-terminal--generation)
         (offset (and start end (<= (point-min) start (point) end (point-max))
                      (- (point) start)))
         (input (and offset (secure-hash 'sha256 (current-buffer) start end))))
    (condition-case problem
        (or (emacsvox-terminal--run-draft-command command origin)
            (and input
                 (or completion-in-region-mode
                     (not (emacsvox-terminal--unchanged-draft-start generation offset input)))))
      ((args-out-of-range cl-assertion-failed)
       (unless (and input (not completion-in-region-mode)
                    (emacsvox-terminal--stale-completion-p problem start end)
                    (when-let* ((new (emacsvox-terminal--unchanged-draft-start
                                      generation offset input)))
                      (/= start new)))
         (signal (car problem) (cdr problem)))
       (when retried
         (user-error "Output moved the draft again. Press Tab to retry"))
       (emacsvox-terminal--restore-draft-restriction)
       (emacsvox-terminal--query-draft command origin limit t)))))

(defun emacsvox-terminal--complete-draft (command &optional origin limit)
  "Run an interactive completion COMMAND restricted to the editable input.
COMMAND narrows to the draft and calls `completion-at-point'.  Its provider
may recheck the field after COMMAND has restored the full terminal.
ORIGIN and LIMIT return the live bounds when output moves the draft.
When LIMIT is nil the draft extends to the end of the buffer."
  (let* ((ems--interactive-fn-name 'completion-at-point)
         (limit (or limit #'point-max))
         (emacsvox-terminal--draft-restriction
          (and origin (list (current-buffer) origin limit))))
    (save-restriction
      (funcall emacsvox-terminal--draft-completion-function
               (lambda () (emacsvox-terminal--query-draft command origin limit))))))

(defun emacsvox-terminal--finish-draft ()
  "Release any completion interface enabled temporarily for this draft."
  (run-hooks 'emacsvox-terminal--draft-finish-hook)
  (when (emacsvox-terminal--draft-field-active-p) (completion-in-region-mode -1))
  (emacsvox-terminal--forget-draft-field))

(defun emacsvox-terminal--complete-input (start &optional limit)
  "Offer input from START to the position returned by LIMIT or buffer end."
  (save-restriction
    (narrow-to-region start (if limit (funcall limit) (point-max)))
    (emacsvox-terminal--complete-draft
     #'completion-at-point (lambda () (emacsvox-terminal--call :draft-start)) limit)))

(provide 'emacsvox-terminal-draft-completion)
;;; emacsvox-terminal-draft-completion.el ends here

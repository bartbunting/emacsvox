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
  "End marker, word start and offset for one active completion field.")

(defvar emacsvox-terminal--draft-restriction nil
  "Buffer and generation while a provider examines the editable draft.")

(defun emacsvox-terminal--current-draft-p (restriction)
  "Whether RESTRICTION can still examine input in this terminal session."
  (and (eq (car restriction) (current-buffer))
       (eql (cdr restriction) emacsvox-terminal--generation)
       (not (emacsvox-terminal--protected-row-p))
       (not (eq (emacsvox-terminal--observation-hold) 'protected-input))))

(defun emacsvox-terminal--restore-draft-restriction ()
  "Exclude new terminal output before returning to a completion provider.
Output inserted at the start of a narrowed region becomes part of it.
An adapter that replaces the draft can also lose the narrowing entirely."
  (when (eq (car emacsvox-terminal--draft-restriction) (current-buffer))
    (if-let* (((emacsvox-terminal--current-draft-p emacsvox-terminal--draft-restriction))
              (draft (save-restriction (widen) (emacsvox-terminal--draft-bounds))))
        (narrow-to-region (car draft) (cdr draft))
      ;; The original line editor or terminal session ended.
      (narrow-to-region (point) (point)))))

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
    (pcase-let ((`(,end ,beg ,offset) emacsvox-terminal--draft-field))
      (if-let* (((emacsvox-terminal--draft-field-active-p))
                (draft (emacsvox-terminal--draft-bounds))
                (field (+ (car draft) offset))
                ((and (eq (marker-buffer end) (current-buffer))
                      (<= (car draft) field end (cdr draft)))))
          (progn
            (when (markerp beg) (set-marker beg field))
            (when (integerp (car completion-in-region--data))
              (setcar completion-in-region--data field)))
        (emacsvox-terminal--forget-draft-field)))))

(defun emacsvox-terminal--track-draft-field (beg offset)
  "Remember the active field at BEG by its OFFSET inside the draft."
  (when-let* ((completion-in-region-mode)
              (end (cadr completion-in-region--data))
              ((and (markerp end) (eq (marker-buffer end) (current-buffer))
                    (= beg (car completion-in-region--data)))))
    (setq emacsvox-terminal--draft-field (list end beg offset))
    (add-hook 'completion-in-region-mode-hook #'emacsvox-terminal--forget-draft-field nil t)))

(defun emacsvox-terminal--draft-predicate (predicate)
  "Check PREDICATE inside the live draft on subsequent commands."
  (let ((restriction emacsvox-terminal--draft-restriction))
    (lambda ()
      (when-let* (((emacsvox-terminal--current-draft-p restriction))
                  (draft (emacsvox-terminal--draft-at-point)))
        (let ((emacsvox-terminal--draft-restriction restriction))
          (save-restriction
            (narrow-to-region (car draft) (cdr draft))
            (funcall predicate)))))))

(defun emacsvox-terminal--run-draft-command (command)
  "Keep COMMAND's narrowed input for subsequent field checks."
  (let* ((provider completion-in-region-function)
         (completion-in-region-function
          (lambda (beg end table &optional pred)
            (let* ((offset (- beg (point-min)))
                   (completion-in-region-function provider)
                   (completion-in-region-mode-predicate
                    (when completion-in-region-mode-predicate
                      (emacsvox-terminal--draft-predicate completion-in-region-mode-predicate))))
              (prog1 (funcall provider beg end table pred)
                (emacsvox-terminal--track-draft-field beg offset))))))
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

(defun emacsvox-terminal--unchanged-draft-start (offset input)
  "Locate INPUT in this session if point still has the same OFFSET.
INPUT is a digest of the editable text.  Output can change the rest of
the buffer without changing this text or the position within it."
  (when-let* (((emacsvox-terminal--current-draft-p emacsvox-terminal--draft-restriction))
              ((emacsvox-terminal--live-foreground-p))
              ((not (emacsvox-terminal--call :redraw-pending)))
              (bounds (emacsvox-terminal--draft-at-point))
              ((= (+ (car bounds) offset) (point)))
              ((equal input (secure-hash 'sha256 (current-buffer) (car bounds) (cdr bounds)))))
    (car bounds)))

(defun emacsvox-terminal--query-draft (command &optional retried)
  "Retry COMMAND once if output moved the same draft during a lookup.
Some shell completion functions save numeric positions before waiting
for another process.  Only retry a bounds failure in the unchanged field
before the completion interface takes over.
When RETRIED is non-nil, ask for another Tab if output moves it again.
Treat a direct edit or a lost draft as handled to prevent an extra
fallback edit when a completion provider returns nil."
  (let* ((draft (emacsvox-terminal--draft-at-point))
         (start (car draft)) (end (cdr draft))
         (offset (and start (- (point) start)))
         (input (and offset (secure-hash 'sha256 (current-buffer) start end))))
    (condition-case problem
        (or (emacsvox-terminal--run-draft-command command)
            (and input
                 (or completion-in-region-mode
                     (not (emacsvox-terminal--unchanged-draft-start offset input)))))
      ((args-out-of-range cl-assertion-failed)
       (unless (and input (not completion-in-region-mode)
                    (emacsvox-terminal--stale-completion-p problem start end)
                    (when-let* ((new (emacsvox-terminal--unchanged-draft-start offset input)))
                      (/= start new)))
         (signal (car problem) (cdr problem)))
       (when retried
         (user-error "Output moved the draft again. Press Tab to retry"))
       (emacsvox-terminal--restore-draft-restriction)
       (emacsvox-terminal--query-draft command t)))))

(defun emacsvox-terminal--complete-draft (command)
  "Run an interactive completion COMMAND restricted to the editable input.
COMMAND narrows to the draft and calls `completion-at-point'.  Its provider
may recheck the field after COMMAND has restored the full terminal."
  (let ((ems--interactive-fn-name 'completion-at-point)
        (emacsvox-terminal--draft-restriction
         (cons (current-buffer) emacsvox-terminal--generation)))
    (save-restriction
      (funcall emacsvox-terminal--draft-completion-function
               (lambda () (emacsvox-terminal--query-draft command))))))

(defun emacsvox-terminal--finish-draft ()
  "Release any completion interface enabled temporarily for this draft."
  (when (emacsvox-terminal--draft-field-active-p) (completion-in-region-mode -1))
  (emacsvox-terminal--forget-draft-field)
  (run-hooks 'emacsvox-terminal--draft-finish-hook))

(defun emacsvox-terminal--complete-input ()
  "Offer only the editable line at point to Emacs completion."
  (when-let* ((draft (emacsvox-terminal--draft-at-point)))
    (save-restriction
      (narrow-to-region (car draft) (cdr draft))
      (emacsvox-terminal--complete-draft #'completion-at-point))))

(provide 'emacsvox-terminal-draft-completion)
;;; emacsvox-terminal-draft-completion.el ends here

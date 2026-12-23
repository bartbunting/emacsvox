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

(require 'emacsvox-completion-field)
(require 'emacsvox-terminal-session)

(declare-function emacsvox-terminal--protected-row-p "emacsvox-terminal-frontier" ())
(declare-function emacsvox-terminal--remember-line-tab "emacsvox-terminal-feedback" (result))
(defvar ems--interactive-fn-name)

(defvar emacsvox-terminal--draft-restriction nil
  "Buffer and generation while a provider examines the editable draft.")

(defvar emacsvox-terminal--draft-outcome nil
  "Local Tab outcome while the current lookup or its retry runs.")

(defun emacsvox-terminal--draft-protected-p ()
  "Whether the terminal is handling protected input or could still echo it."
  (or (emacsvox-terminal--protected-row-p)
      (eq (emacsvox-terminal--observation-hold) 'protected-input)))

(defun emacsvox-terminal--current-draft-p (restriction)
  "Whether RESTRICTION can still examine input in this terminal session."
  (and (eq (car restriction) (current-buffer))
       (eql (cdr restriction) emacsvox-terminal--generation)
       (not (emacsvox-terminal--draft-protected-p))))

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

(defun emacsvox-terminal--realign-draft-field ()
  "Follow the active field after a redraw while the draft is still editable."
  (when (emacsvox-completion-field--active-p)
    (emacsvox-completion-field--follow
     (unless (emacsvox-terminal--draft-protected-p)
       (emacsvox-terminal--draft-bounds)))))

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

(defun emacsvox-terminal--lookup-bounds ()
  "Return the current draft if it still belongs to this focused lookup."
  (when-let* (((emacsvox-terminal--current-draft-p emacsvox-terminal--draft-restriction))
              ((emacsvox-terminal--live-foreground-p))
              ((not (emacsvox-terminal--call :redraw-pending))))
    (emacsvox-terminal--draft-at-point)))

(defun emacsvox-terminal--draft-digest (bounds)
  "Return a digest of the editable text within BOUNDS."
  (secure-hash 'sha256 (current-buffer) (car bounds) (cdr bounds)))

(defun emacsvox-terminal--recheck-draft (offset input)
  "Locate the same INPUT digest and point OFFSET after a lookup.
Return the new start, `edited' or `moved' for a changed field or point,
or nil when the field is no longer available."
  (when-let* ((bounds (emacsvox-terminal--lookup-bounds)))
    (cond ((not (equal input (emacsvox-terminal--draft-digest bounds))) 'edited)
          ((/= (+ (car bounds) offset) (point)) 'moved)
          (t (car bounds)))))

(defun emacsvox-terminal--draft-result (result offset input)
  "Classify RESULT against the original point OFFSET and INPUT digest.
Return the provider's value unless another edit would be unsafe."
  (let* ((menu (and input (emacsvox-completion-field--active-menu)))
         (after (and input (not menu) (emacsvox-terminal--recheck-draft offset input))))
    (setq emacsvox-terminal--draft-outcome
          (cond (menu)
                ((not after) nil)
                ((eq after 'edited) 'completed)
                ((or result (eq after 'moved)) 'unchanged)
                (t 'no-match)))
    (or result (and input (or completion-in-region-mode (not (integerp after)))))))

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
         (input (and offset (not (emacsvox-terminal--draft-protected-p))
                     (emacsvox-terminal--draft-digest draft))))
    (condition-case problem
        (emacsvox-terminal--draft-result
         (emacsvox-completion-field--complete command #'emacsvox-terminal--draft-predicate)
         offset input)
      ((args-out-of-range cl-assertion-failed)
       (unless (and input (not completion-in-region-mode)
                    (emacsvox-completion-field--stale-p problem start end)
                    (let ((new (emacsvox-terminal--recheck-draft offset input)))
                      (and (integerp new) (/= start new))))
         (signal (car problem) (cdr problem)))
       (when retried
         (setq emacsvox-terminal--draft-outcome 'retry)
         (user-error "Output moved the draft again. Press Tab to retry"))
       (emacsvox-terminal--restore-draft-restriction)
       (emacsvox-terminal--query-draft command t)))))

(defun emacsvox-terminal--complete-draft (command)
  "Run an interactive completion COMMAND restricted to the editable input.
COMMAND narrows to the draft and calls `completion-at-point'.  Its provider
may recheck the field after COMMAND has restored the full terminal."
  (let ((ems--interactive-fn-name 'completion-at-point)
        (emacsvox-terminal--draft-outcome 'failed)
        (emacsvox-terminal--draft-restriction
         (cons (current-buffer) emacsvox-terminal--generation)))
    (unwind-protect
        (save-restriction (emacsvox-terminal--query-draft command))
      (when (and emacsvox-terminal--draft-outcome (emacsvox-terminal--lookup-bounds))
        (emacsvox-terminal--remember-line-tab emacsvox-terminal--draft-outcome)))))

(defun emacsvox-terminal--finish-draft ()
  "Release any completion interface enabled temporarily for this draft."
  (emacsvox-completion-field--release)
  (when (emacsvox-terminal--attached-p)
    (emacsvox-terminal--remember-line-tab nil)))

(defun emacsvox-terminal--complete-input ()
  "Offer only the editable line at point to Emacs completion."
  (when-let* ((draft (emacsvox-terminal--draft-at-point)))
    (save-restriction
      (narrow-to-region (car draft) (cdr draft))
      (emacsvox-terminal--complete-draft #'completion-at-point))))

(provide 'emacsvox-terminal-draft-completion)
;;; emacsvox-terminal-draft-completion.el ends here

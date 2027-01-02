;;; emacsvox-magit-rebase.el --- Magit rebase feedback -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Bart Bunting
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Bart Bunting <bart@ursys.com.au>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop magit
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

;; Magit rebase feedback.
;; Load through `emacsvox-magit'.  The facade owns activation.

;;; Code:

(require 'cl-lib)

;; Cross-module declarations.
(declare-function emacsvox-magit--line-content "emacsvox-magit" (&optional visibility))
(declare-function emacsvox-magit--section-value "emacsvox-magit" (section property))
(declare-function emacsvox-magit--submit-text "emacsvox-magit" (content facts occasion &optional icon icon-phase))
(declare-function emacsvox-magit-view-facts "emacsvox-magit" (kind event))
;; End cross-module declarations.
(require 'subr-x)
(require 'emacsvox-preamble)
(require 'emacsvox-aural-submission)
(require 'emacsvox-input-protection)
(require 'emacsvox-advice-search)
(require 'eieio)

(defconst emacsvox-magit--rebase-action-targets
  '((git-rebase-pick pick select-object)
    (git-rebase-drop drop delete-object)
    (git-rebase-reword reword select-object)
    (git-rebase-edit edit select-object)
    (git-rebase-squash squash select-object)
    (git-rebase-squish fixup-edit-current select-object)
    (git-rebase-fixup fixup select-object)
    (git-rebase-alter fixup-use-current select-object)
    (git-rebase-kill-line toggle-comment delete-object)
    (git-rebase-insert insert open-object)
    (git-rebase-exec exec select-object)
    (git-rebase-label label select-object)
    (git-rebase-reset reset select-object)
    (git-rebase-update-ref update-ref select-object)
    (git-rebase-merge merge select-object)
    (git-rebase-merge-toggle-editmsg toggle-merge-message select-object)
    (git-rebase-noop noop select-object)
    (git-rebase-break break select-object)
    (git-rebase-move-line-up move-up large-movement)
    (git-rebase-move-line-down move-down large-movement)
    (git-rebase-undo undo large-movement))
  "Interactive rebase editing commands, operations, and compatibility cues.")

(defconst emacsvox-magit--rebase-view-targets
  '((git-rebase-show-commit nil)
    (git-rebase-show-or-scroll-up scroll-up)
    (git-rebase-show-or-scroll-down scroll-down))
  "Interactive rebase display commands and their optional scroll functions.")

(defun emacsvox-magit--rebase-action-symbol ()
  "Return the normalized rebase action at point, if one is recognized."
  (when (fboundp 'git-rebase-current-line)
    (let* ((entry (ignore-errors (git-rebase-current-line)))
           (action (emacsvox-magit--section-value entry 'action))
           (options
            (emacsvox-magit--section-value entry 'action-options)))
      (when (and (stringp action) (> (length action) 0))
        (cond
         ((member action '("f -c" "fixup -c")) 'fixup-edit-message)
         ((member action '("f -C" "fixup -C")) 'fixup-use-message)
         ((and
           (equal action "merge")
           (string-prefix-p "-c " (or options "")))
          'merge-edit-message)
         ((and
           (equal action "merge")
           (string-prefix-p "-C " (or options "")))
          'merge-use-message)
         (t
          (intern
           (replace-regexp-in-string
            "[[:space:]]+" "-"
            (downcase action)))))))))

(defun emacsvox-magit-rebase-facts (operation event)
  "Return semantic facts for rebase OPERATION and EVENT at point."
  (let ((action (emacsvox-magit--rebase-action-symbol)))
    (append
     '(:role vcs-rebase-entry)
     (when operation (list :vcs-operation operation))
     (when action (list :vcs-rebase-action action))
     (when event (list :events (list event))))))

(defun emacsvox-magit--rebase-operation-label (operation)
  "Return a concise spoken label for rebase OPERATION."
  (let ((label
         (replace-regexp-in-string "-" " " (symbol-name operation))))
    (concat (upcase (substring label 0 1)) (substring label 1))))

(defun emacsvox-magit--present-rebase-line
    (operation event occasion icon &optional announcement)
  "Present the current rebase line under OPERATION, EVENT, and OCCASION.
Present compatibility ICON before the line.  ANNOUNCEMENT may be a string
to prepend, or non-nil to prepend the default operation label."
  (let ((content (emacsvox-magit--line-content)))
    (when announcement
      (setq
       content
       (concat
        (propertize
         (format
          "%s. "
          (if (stringp announcement)
              announcement
            (emacsvox-magit--rebase-operation-label operation)))
         'personality 'voice-annotate)
        content)))
    (emacsvox-magit--submit-text
     content
     (emacsvox-magit-rebase-facts operation event)
     occasion icon)))

(defun emacsvox-magit--rebase-fields (entry)
  "Keep speech marks on the fields Magit copies when rewriting ENTRY."
  ;; Magit parses each row separately, including every row in a region.
  ;; Check both the slot and the match before using its source positions.
  (save-match-data
    (when (emacsvox-magit--section-value entry 'action-type)
      (pcase-dolist (`(,slot . ,group) '((action-options . 2) (target . 3) (trailer . 5)))
        (when-let* ((text (emacsvox-magit--section-value entry slot))
                    ((stringp text)) (start (match-beginning group)) (end (match-end group))
                    ((<= (pos-bol) start end (pos-eol))))
          (setf (slot-value entry slot)
                (save-match-data (emacsvox--protect-choice-text text start end)))))))
  entry)

(defun emacsvox-magit--rebase-value (read-value initial)
  "Read an action value from INITIAL through READ-VALUE.
Keep the marks on edited input even when the reader strips properties."
  (emacsvox-replace--read-template
   (lambda ()
     (let ((value (funcall read-value initial)))
       (when (and (null emacsvox-replace--template) (equal value initial))
         (setq emacsvox-replace--template initial))
       (emacsvox-replace--mark-template value)))))

(defun emacsvox-magit--call-rebase-action
    (original target operation icon arguments)
  "Call ORIGINAL with ARGUMENTS and present interactive rebase TARGET.
OPERATION and ICON describe the requested edit."
  (if (not (eq ems--interactive-fn-name target))
      (apply original arguments)
    (let* ((source (current-buffer))
           ;; Setting the current action again can delete and reinsert
           ;; identical text, even when it also advances to the next line.
           (before (buffer-hash))
           (parse (symbol-function 'git-rebase-current-line))
           (edit (symbol-function 'git-rebase-set-noncommit-action))
           (result
            (cl-letf (((symbol-function 'git-rebase-current-line)
                       (lambda (&rest args)
                         (let ((entry (apply parse args)))
                           (if (eq source (current-buffer))
                               (emacsvox-magit--rebase-fields entry)
                             entry))))
                      ((symbol-function 'git-rebase-set-noncommit-action)
                       (lambda (action reader arg)
                         (funcall edit action
                                  (if (eq source (current-buffer))
                                      (apply-partially #'emacsvox-magit--rebase-value reader)
                                    reader)
                                  arg))))
              (apply original arguments))))
      (when (ems-interactive-p target)
        (if (equal before (buffer-hash))
            (emacsvox-magit--present-rebase-line
             operation 'operation-failed 'state-change 'warn-user
             (format "No %s change"
                     (downcase (emacsvox-magit--rebase-operation-label operation))))
          (emacsvox-magit--present-rebase-line
           operation 'operation-completed 'state-change icon t)))
      result)))

(defun emacsvox--advice-git-rebase-backward-line-around (original &rest arguments)
  "Read the entry reached by moving backward in the rebase editor."
  (let ((start (point)))
    (prog1 (apply original arguments)
      (when (and (ems-interactive-p 'git-rebase-backward-line) (/= start (point)))
        (emacsvox-magit--present-rebase-line
         'move-backward 'focus-entered 'navigation 'select-object)))))

(defun emacsvox--advice-git-rebase-forward-line-around (original &rest arguments)
  "Read the entry reached by moving forward in the rebase editor."
  (if (not (and (eq ems--interactive-fn-name 'forward-line)
                (derived-mode-p 'git-rebase-mode)))
      (apply original arguments)
    (let ((start (point)))
      (prog1 (apply original arguments)
        (when (and (ems-interactive-p 'forward-line) (/= start (point)))
          (emacsvox-magit--present-rebase-line
           'move-forward 'focus-entered 'navigation 'select-object))))))

(defun emacsvox-magit--rebase-finish-feedback ()
  "Present successful submission of an interactive rebase plan."
  (when (ems-interactive-p 'with-editor-finish)
    (emacsvox-magit--submit-text
     "Submitted interactive rebase"
     (append
      (emacsvox-magit-view-facts 'rebase 'operation-completed)
      '(:vcs-operation finish))
     'state-change 'task-done)))

(defun emacsvox-magit--rebase-cancel-feedback ()
  "Present cancellation of an interactive rebase plan."
  (when (ems-interactive-p 'with-editor-cancel)
    (emacsvox-magit--submit-text
     "Canceled interactive rebase"
     (append
      (emacsvox-magit-view-facts 'rebase 'operation-completed)
      '(:vcs-operation cancel))
     'state-change 'close-object)))

(provide 'emacsvox-magit-rebase)
;;; emacsvox-magit-rebase.el ends here

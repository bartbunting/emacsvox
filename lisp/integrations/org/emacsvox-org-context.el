;;; emacsvox-org-context.el --- Context-sensitive Org command feedback  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Bart Bunting
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Bart Bunting <bart@ursys.com.au>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, org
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

;; Choose between outline, checkbox and table feedback after Org acts.
;; When one command delegates to another, let the command that knows the
;; result speak it once.

;;; Code:

(require 'emacsvox-preamble)
(require 'emacsvox-org-presentation)
(require 'emacsvox-org-outline)
(require 'emacsvox-org-tables)
(require 'emacsvox-org-checkboxes)
(require 'org)
(require 'org-element)

(defvar emacsvox-speak-messages)
(defvar emacsvox--message-presenter)

;;; Tab and visibility

(defvar emacsvox-org--cycling nil
  "Non-nil while an outer command owns the visibility result.")

(defconst emacsvox-org--cycle-notices
  '(("OVERVIEW" . "Overview") ("CONTENTS...done" . "Contents")
    ("SHOW ALL" . "Show all") ("EMPTY ENTRY" . "Empty entry")
    ("CHILDREN" . "Children") ("FOLDED" . "Folded") ("SUBTREE" . "Subtree")
    ("SUBTREE (NO CHILDREN)" . "Subtree, no children")
    ("Startup visibility, plus VISIBILITY properties" . "Startup visibility")
    ("Startup visibility, plus VISIBILITY properties." . "Startup visibility")
    ("Entire buffer visible, including drawers" . "Entire buffer visible, including drawers")))

(defun emacsvox-org--cycle (target original arguments)
  "Call ORIGINAL with ARGUMENTS for TARGET, then read the cell or fold state."
  (if emacsvox-org--cycling
      (apply original arguments)
    (let* ((report (eq ems--interactive-fn-name target))
           (before (and report (emacsvox-org--heading-visibility)))
           (wrapper (and report (not before) (derived-mode-p 'org-mode)
                         (memq target '(org-cycle org-fold-hide-block-toggle
                                        org-fold-hide-drawer-toggle))))
           (folded (and wrapper (org-fold-folded-p (line-end-position) '(block drawer))))
           (outer (bound-and-true-p emacsvox--message-presenter))
           (emacsvox-org--cycling t)
           (notice (when (and report (memq target '(org-cycle-global org-global-cycle))
                              (integerp (car arguments)))
                     (format "Content view to level %d" (car arguments))))
           (emacsvox--message-presenter
            (lambda (args text)
              ;; Own only Org's cycle messages, including the progress
              ;; message immediately before the contents view.
              (or (and report
                       (cond
                        ((and (null message-log-max) (null (cdr args)))
                         (or (equal (car args) "CONTENTS...")
                             (when-let* ((entry (assoc (car args) emacsvox-org--cycle-notices)))
                               (setq notice (cdr entry)))))
                        ((equal (car args) "Content view to level: %d")
                         (setq notice (format "Content view to level %d" (cadr args))))))
                  (and outer (funcall outer args text))))))
      (prog1
          (let ((emacsvox-org-table-after-movement-function #'ignore))
            (apply original arguments))
        (cond
         ((and (not notice) (memq target '(org-cycle org-shifttab))
               (org-at-table-p 'any))
          (emacsvox-org--present-table-after-movement))
         ((ems-interactive-p target)
          ;; Closing a block from its end can move point to the opener.
          (let ((now (and wrapper (not notice)
                          (org-fold-folded-p (line-end-position) '(block drawer)))))
            (cond
             ((and (not notice) (xor folded now))
              (emacsvox-org--present-visibility
               before (if now 'close-object 'open-object) (if now "Folded" "Opened")))
             ((not (memq target '(org-fold-hide-block-toggle org-fold-hide-drawer-toggle)))
              (emacsvox-org--present-visibility before nil notice))))))))))

(defun emacsvox-org--show-outline (target original arguments)
  "Read the change in visibility after TARGET calls ORIGINAL with ARGUMENTS."
  (cond
   ((not (eq ems--interactive-fn-name target)) (apply original arguments))
   ((eq target 'org-fold-reveal)
    (let ((before (emacsvox-org--heading-visibility))
          (hidden (org-fold-folded-p (line-beginning-position) 'outline)))
      (prog1 (apply original arguments)
        (if (or before
                (and hidden (not (org-fold-folded-p (line-beginning-position) 'outline))))
            (emacsvox-org--present-visibility before 'button)
          (emacsvox-org--submit-line 'inspection nil nil nil)))))
   ((org-at-table-p 'any)
    (let ((emacsvox-speak-messages nil))
      (prog1 (apply original arguments)
        (emacsvox-org--present-table-change 'visibility-changed 'button))))
   ((org-before-first-heading-p)
    (emacsvox-org--outline-view target original arguments))
   (t (emacsvox-org--fold-area target original arguments "Children" 'button))))

;;; Document and item changes

(defun emacsvox-org--present-document-state (action icon)
  "Present the current Org line after ACTION, with compatibility ICON."
  (if (org-at-table-p 'any)
      (emacsvox-org--present-table-change action icon)
    (emacsvox-org-speak-line-semantically
     'state-change 'state-changed action icon)))

(defun emacsvox-org--option-toggled (target)
  "Read the change made by TARGET unless the agenda will report it."
  (when (and (ems-interactive-p target)
             (not (eq emacsvox-org--agenda-source-command target)))
    (emacsvox-org--submit-text
     (emacsvox-org--line-content)
     (emacsvox-org--feedback-facts
      'org-content 'state-changed 'option-toggled)
     'state-change 'button)))

(defun emacsvox-org--change-document
    (target original arguments action icon)
  "Call ORIGINAL with ARGUMENTS for the interactive command TARGET.
Report ACTION and ICON unless a delegated command already spoke."
  (if (or (eq emacsvox-org--agenda-source-command target)
          (not (eq ems--interactive-fn-name target)))
      (apply original arguments)
    (let ((emacsvox-speak-messages nil)
          (emacsvox-org--context-feedback-pending t))
      (prog1 (apply original arguments)
        ;; Shift arrows delegate to TODO, bullet and item commands.
        (when emacsvox-org--context-feedback-pending
          (emacsvox-org--present-document-state action icon))))))

(defun emacsvox--advice-org-ctrl-c-ctrl-c-around
    (original &rest arguments)
  "Own interactive Org context-action feedback, including field-editor exit."
  (if (not (eq ems--interactive-fn-name 'org-ctrl-c-ctrl-c))
      (apply original arguments)
    (let* ((finish (bound-and-true-p org-finish-function))
           (item (and (not finish) (derived-mode-p 'org-mode) (org-at-item-p)))
           (before (and item (emacsvox-org--checkbox-state)))
           (radio (and item (or (bound-and-true-p org-list-checkbox-radio-mode)
                                (org-at-radio-list-p))))
           (siblings
            (when (and item (not radio) (car arguments))
              (let ((context (org-element-context)))
                (when (org-element-type-p context 'plain-list)
                  (let* ((struct (org-element-property :structure context))
                         (items (org-list-get-all-items
                                 (org-element-contents-begin context) struct
                                 (org-list-prevs-alist struct))))
                    (when (cdr items) (emacsvox-org--checkbox-snapshot items)))))))
           (emacsvox-org--checkbox-notice nil)
           (emacsvox--message-presenter
            (if item (emacsvox-org--checkbox-presenter emacsvox--message-presenter)
              emacsvox--message-presenter))
           (emacsvox-speak-messages nil))
      (prog1 (apply original arguments)
        (let ((state (and before (emacsvox-org--checkbox-state))))
          (cond
           ((eq finish 'org-table-finish-edit-field)
            (emacsvox-org--present-table-change 'table-editor-closed 'close-object))
           (siblings (emacsvox-org--present-checkbox-group siblings))
           ((and state
                 (or (not (eq before state))
                     (and emacsvox-org--checkbox-notice (not (eq state 'absent)))
                     (and (eq state 'partial) (equal (car arguments) '(16))
                          (org-element-type-p (org-element-context) '(item paragraph)))))
            (emacsvox-org--present-checkbox before state radio))
           ;; A hook can claim the command to report a more specific action.
           ((eq ems--interactive-fn-name 'org-ctrl-c-ctrl-c)
            (emacsvox-org--present-document-state 'context-action 'button))))))))

(provide 'emacsvox-org-context)

;;; emacsvox-org-context.el ends here

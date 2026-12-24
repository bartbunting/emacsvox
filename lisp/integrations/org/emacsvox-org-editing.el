;;; emacsvox-org-editing.el --- Editing and line movement in Org  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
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

;; Describe edits at their original position and read line and item
;; boundaries.  Use the standard Emacsvox deletion reader and leave
;; table movement delegated by Return to the table commands.

;;; Code:

(require 'subr-x)
(require 'emacsvox-preamble)
(require 'emacsvox-advice-editing)
(require 'emacsvox-aural-source)
(require 'emacsvox-org-presentation)
(require 'emacsvox-org-outline)
(require 'org)
(require 'org-table "org-table" 'no-error)

;;; Deletion and completion

(defun emacsvox-org--deletion-facts (n)
  "Identify the start of a signed deletion of N characters before Org edits."
  (save-excursion
    (save-match-data
      (when (< n 0) (goto-char (+ (point) n)))
      (append
       (cond
        ((and (derived-mode-p 'org-mode) (org-at-heading-p))
         (emacsvox-org-heading-facts 'object-changed 'heading-edited))
        ((org-at-table-p)
         (append
          (emacsvox-org--feedback-facts 'org-table 'object-changed nil)
          (when (and (not (org-at-table-hline-p))
                     (not (memq (char-after) '(?| ?\n nil)))
                     (> (org-table-current-column) 0))
            (list :org-table-row (org-table-current-line)
                  :org-table-column (org-table-current-column)))))
        (t (emacsvox-org--feedback-facts
            (if (and (derived-mode-p 'org-mode) (org-at-item-p)) 'org-item 'org-content)
            'object-changed nil)))
       '(:edit-operation deletion)))))

(defun emacsvox--advice-org-delete-char-around (original n)
  "Present the characters removed by ORIGINAL with count N.
Ignore the later whitespace edits Org makes when aligning tags."
  (if (or (not (eq ems--interactive-fn-name 'org-delete-char)) (zerop n))
      (funcall original n)
    (let ((facts (emacsvox-org--deletion-facts n)))
      (emacsvox--deletion-around
       'org-delete-char original (list n) nil
       (lambda (removed)
         (if-let* ((text (emacsvox--deletion-text removed)))
             (emacsvox-org--submit-text text facts 'edit)
           (emacsvox-org--submit-actions facts 'edit)))
       t))))

(defun emacsvox-org--visible-completion-content ()
  "Return the next visible completion candidate, or nil.
When a Completions window is visible, move to its next candidate just as the
legacy Org completion feedback did."
  (when-let* ((buffer (get-buffer "*Completions*"))
              (window (get-buffer-window buffer)))
    (with-selected-window window
      (next-completion 1)
      (emacsvox-aural-source-substring
       (line-beginning-position) (line-end-position)))))

(defun emacsvox--advice-org-complete-around (original &rest arguments)
  "Call legacy Org completion once, then natively present its result."
  (let ((prior (save-excursion (skip-syntax-backward "^ >") (point)))
        (tts-stop-immediately t))
    (let ((result (apply original arguments)))
      (if (> (point) prior)
          (let ((minibuffer-content
                 (emacsvox-get-minibuffer-contents)))
            (emacsvox-org--submit-text
             (if (> (length minibuffer-content) 0)
                 minibuffer-content
               (emacsvox-org--line-content))
             (emacsvox-org--feedback-facts
              'org-content 'object-changed nil)
             'edit))
        (if-let* ((candidate
                   (emacsvox-org--visible-completion-content)))
            (emacsvox-org--submit-text
             candidate
             '(:role candidate :events (focus-entered))
             'navigation
             'help)
          (emacsvox-org--submit-text
           (emacsvox-org--line-content)
           (emacsvox-org--feedback-facts
            'org-content 'focus-entered nil)
           'navigation)))
      result)))

;;; Lines, paragraphs and list items

(defun emacsvox--advice-org-return-after (&rest _)
  "Speak the destination after interactive Org return."
  (when (ems-interactive-p 'org-return)
    (cond
     ((org-at-table-p 'any)
      ;; `org-return' delegates table movement to `org-table-next-row',
      ;; whose adapter owns the resulting cell announcement.
      nil)
     (t
      (emacsvox-org--submit-text
       (emacsvox-org--line-content)
       (emacsvox-org--feedback-facts
        'org-content 'object-changed 'line-inserted)
       'edit 'select-object)))))

(defun emacsvox--advice-end-of-line-after (&rest _)
  "Call org specific actions in org mode."
  (when
      (and (ems-interactive-p 'end-of-line) (eq major-mode 'org-mode)
           (fboundp 'org-end-of-line))
    (org-end-of-line)))

(defun emacsvox--advice-org-beginning-of-line-after (&rest _)
  "Speak after interactive movement to the beginning of an Org line."
  (when (ems-interactive-p 'org-beginning-of-line)
    (emacsvox-org--submit-text
     (emacsvox-org--line-content)
     (emacsvox-org--feedback-facts
      'org-content 'focus-entered 'line-start)
     'navigation 'left)))

(defun emacsvox--advice-org-end-of-line-after (&rest _)
  "Speak after interactive movement to the end of an Org line."
  (when (ems-interactive-p 'org-end-of-line)
    (emacsvox-org--submit-text
     (emacsvox-org--line-content)
     (emacsvox-org--feedback-facts
      'org-content 'focus-entered 'line-end)
     'navigation 'right)))

(defun emacsvox--advice-org-fill-paragraph-after (&rest _)
  "Report an interactively filled Org paragraph."
  (when (ems-interactive-p 'org-fill-paragraph)
    (emacsvox-org--submit-message-feedback
     (emacsvox-org--feedback-facts
      'org-paragraph 'object-changed 'paragraph-filled)
     'edit 'fill-object "Filled current paragraph")))

(defun emacsvox-org--item-boundary (target)
  "Read the item boundary reached by interactive TARGET."
  (when (ems-interactive-p target)
    (emacsvox-org--submit-text
     (emacsvox-org--line-content)
     (emacsvox-org--feedback-facts
      'org-item 'focus-entered 'item-boundary)
     'navigation 'select-object)))

(defun tvr-org-itemize ()
  "Start a numbered  list."
  (interactive)
  (forward-line 0)
  (insert "  -  ")
  (emacsvox-org--submit-text
   (emacsvox-org--line-content)
   (emacsvox-org--feedback-facts
    'org-item 'object-changed 'list-item-created)
   'edit 'item))

(defun tvr-org-enumerate ()
  "Start a numbered  list."
  (interactive)
  (forward-line 0)
  (insert "  1.  ")
  (emacsvox-org--submit-text
   (emacsvox-org--line-content)
   (emacsvox-org--feedback-facts
    'org-item 'object-changed 'list-item-created)
   'edit 'item))

(defun tvr-org-alphabetize ()
  "Start an alphabetized   list."
  (interactive)
  (forward-line 0)
  (insert "  A.  ")
  (emacsvox-org--submit-text
   (emacsvox-org--line-content)
   (emacsvox-org--feedback-facts
    'org-item 'object-changed 'list-item-created)
   'edit 'item))

;;; Indirect input buffers

(defun emacsvox-org-popup-input ()
  "Pops up an org input area."
  (interactive)
  (emacsvox-org-popup-input-buffer 'org-mode))

;; Taken from a message on the org mailing list.

(defun emacsvox-org-popup-input-buffer (mode)
  "Provide an input buffer in a specified mode."
  (interactive
   (list
    (intern
     (completing-read
      "Mode: "
      (mapcar
       #'(lambda (e)
           (list (symbol-name e)))
       (apropos-internal "-mode$" 'commandp))
      nil t))))
  (let ((buffer-name (generate-new-buffer-name "*input*")))
    (pop-to-buffer (make-indirect-buffer (current-buffer) buffer-name))
    (narrow-to-region (point) (point))
    (funcall mode)
    (let ((map (copy-keymap (current-local-map))))
      (define-key map (kbd "C-c C-c")
                  #'(lambda ()
                      (interactive)
                      (kill-buffer nil)
                      (delete-window)))
      (use-local-map map))
    (shrink-window-if-larger-than-buffer)))

(provide 'emacsvox-org-editing)

;;; emacsvox-org-editing.el ends here

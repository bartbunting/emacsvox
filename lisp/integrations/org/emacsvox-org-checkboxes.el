;;; emacsvox-org-checkboxes.el --- Checkbox feedback for Org and Orgalist  -*- lexical-binding: t; -*-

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

;; Compare each checkbox with its state before the edit.  Orgalist uses
;; its own item syntax and the same single-item reader.  Org can also
;; report changes to a group of items or to a radio list.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'emacsvox-preamble)
(require 'emacsvox-aural-source)
(require 'emacsvox-aural-submission)
(require 'emacsvox-org-presentation)
(require 'org)

(defvar emacsvox-speak-messages)

(defun emacsvox-org--checkbox-state ()
  "Return the current item's checkbox state, or nil outside an item."
  (save-match-data
    (save-excursion
      (beginning-of-line)
      (when (looking-at org-list-full-item-re)
        (pcase (match-string-no-properties 3)
          ((or "[X]" "[x]") 'checked)
          ("[ ]" 'unchecked)
          ("[-]" 'partial)
          (_ 'absent))))))

(defun emacsvox-org--checkbox-text (state)
  "Name STATE and read the item without repeating its checkbox or counter."
  (save-excursion
    (save-match-data
      (beginning-of-line)
      (looking-at org-list-full-item-re)
      (let* ((box (match-beginning 3))
             (body (or (match-beginning 4) (match-end 0)))
             (number (when (string-match-p "\\`[[:alnum:]]" (match-string 1))
                       (emacsvox-aural-source-substring (match-beginning 1) (match-end 1))))
             (label (if box (capitalize (symbol-name state)) "Checkbox removed")))
        (when box
          (let ((source (emacsvox-aural-source-substring (1+ box) (+ box 2))))
            (set-text-properties 0 (length label) (text-properties-at 0 source) label)
            (unless (get-text-property 0 'face label)
              (put-text-property 0 (length label) 'face 'org-checkbox label))))
        (string-trim-right
         (concat label " " number
                 (emacsvox-aural-source-substring body (line-end-position))
                 (ems--display-props-get)))))))

(defun emacsvox-org--present-checkbox (before state radio &optional module)
  "Describe a checkbox or RADIO choice that went from BEFORE to STATE.
MODULE identifies the list integration, defaulting to Org."
  (let* ((changed (not (eq before state)))
         (action (if radio 'radio-button-toggled 'checkbox-toggled)))
    (emacsvox-aural-submit
     (if (and (eq state 'absent) (not changed)) "No checkbox"
       (emacsvox-org--checkbox-text state))
     :module (or module 'org)
     :facts (append (emacsvox-org--feedback-facts
                     'org-item (and changed 'state-changed) (and changed action))
                    (list :org-checkbox-state state))
     :occasion (if changed 'state-change 'inspection)
     :compatibility-actions
     (when changed (list (emacsvox-aural-compatibility-icon 'button))))))

;;; Changes to multiple items

(defun emacsvox-org--checkbox-selection ()
  "Return the items targeted by a region or heading checkbox command."
  (save-match-data
    (save-excursion
      (let* ((region (org-region-active-p))
             (end (if region (region-end) (save-excursion (outline-next-heading) (point))))
             items)
        (if region (goto-char (region-beginning)) (org-end-of-meta-data t))
        ;; Like `org-toggle-checkbox', start with the first complete bullet,
        ;; then include siblings starting exactly at the region's end.
        (while (and (< (point) end)
                    (org-list-search-forward (org-item-beginning-re) end t))
          (let ((first (line-beginning-position))
                (struct (org-list-struct)))
            (dolist (row struct)
              (when (<= first (car row) end) (push (car row) items)))
            (goto-char (org-list-get-bottom-point struct))))
        (nreverse items)))))

(defun emacsvox-org--checkbox-snapshot (items)
  "Remember the state at each of ITEMS as edits shift later lines."
  (save-excursion
    (mapcar (lambda (position)
              (goto-char position)
              (cons (point-marker) (emacsvox-org--checkbox-state)))
            items)))

(defun emacsvox-org--present-checkbox-group (snapshot)
  "Report the resulting checkbox states compared with SNAPSHOT."
  (let ((unchanged 0) states)
    (save-excursion
      (pcase-dolist (`(,marker . ,before) snapshot)
        (goto-char marker)
        (set-marker marker nil)
        (let ((after (emacsvox-org--checkbox-state)))
          (cond
           ((not (eq before after))
            (push (if (eq after 'absent) "removed" (symbol-name after)) states))
           ((not (eq after 'absent)) (cl-incf unchanged))))))
    (emacsvox-org--submit-text
     (if (or states (> unchanged 0))
         (emacsvox-org--state-totals (nreverse states) unchanged)
       "No checkbox")
     (emacsvox-org--feedback-facts
      'org-content (and states 'state-changed) (and states 'checkbox-toggled))
     (if states 'state-change 'inspection) (and states 'button))))

;;; Org list commands

(defun emacsvox-org--reset-checkboxes (target original arguments)
  "Count changes when TARGET resets boxes via ORIGINAL and ARGUMENTS."
  (if (or (not (ems-interactive-p target)) (org-before-first-heading-p))
      (apply original arguments)
    ;; A reset includes child headings, unlike a toggle on a heading.
    (let ((before
           (save-match-data
             (save-excursion
               (save-restriction
                 (org-narrow-to-subtree)
                 (goto-char (point-min))
                 (let (items)
                   (while (not (eobp))
                     (when (org-at-item-checkbox-p) (push (point) items))
                     (forward-line))
                   (emacsvox-org--checkbox-snapshot (nreverse items))))))))
      (prog1 (apply original arguments)
        (emacsvox-org--present-checkbox-group before)))))

(defun emacsvox--advice-org-toggle-checkbox-around (original &rest arguments)
  "Describe the resulting item after an interactive checkbox command."
  (if (not (ems-interactive-p 'org-toggle-checkbox))
      (apply original arguments)
    (let* ((radio (org-at-radio-list-p))
           (group (and (not radio) (or (org-region-active-p) (org-at-heading-p))))
           (before (if group
                       (emacsvox-org--checkbox-snapshot (emacsvox-org--checkbox-selection))
                     (emacsvox-org--checkbox-state))))
      (prog1 (apply original arguments)
        (if group
            (emacsvox-org--present-checkbox-group before)
          (emacsvox-org--present-checkbox before (emacsvox-org--checkbox-state) radio))))))

(defun emacsvox--advice-org-toggle-radio-button-around (original &rest arguments)
  "Report the resulting radio choice when called interactively."
  (if (not (ems-interactive-p 'org-toggle-radio-button))
      (apply original arguments)
    (let ((before (emacsvox-org--checkbox-state)) (emacsvox-speak-messages nil))
      (prog1 (apply original arguments)
        (emacsvox-org--present-checkbox before (emacsvox-org--checkbox-state) t)))))

(provide 'emacsvox-org-checkboxes)

;;; emacsvox-org-checkboxes.el ends here

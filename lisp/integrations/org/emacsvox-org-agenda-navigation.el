;;; emacsvox-org-agenda-navigation.el --- Org agenda motion and entry previews  -*- lexical-binding: t; -*-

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

;; Follow Org's destination after a line or item command.  For a source
;; preview, compare consecutive pages in the window Org selected and
;; read the newly exposed text while focus stays in the agenda.

;;; Code:

(require 'cl-lib)
(require 'emacsvox-preamble)
(require 'emacsvox-aural-submission)
(require 'emacsvox-org-presentation)
(require 'org)

(defvar emacsvox-speak-messages)
(defvar emacsvox--message-presenter)

(declare-function emacsvox--repeat-navigation-boundary-p "emacsvox-advice-messages" (edge))

(defun emacsvox-org--agenda-navigate (command original arguments)
  "Run COMMAND and distinguish the destination from a failed item step."
  (if (not (ems-interactive-p command))
      (apply original arguments)
    (let ((start (line-beginning-position))
          (item (memq command '(org-agenda-next-item org-agenda-previous-item)))
          (display (symbol-function 'org-display-outline-path))
          outline)
      (prog1
          (cl-letf (((symbol-function 'org-display-outline-path)
                     (lambda (&rest options)
                       (when (and emacsvox-speak-messages (not (nth 3 options)))
                         (setq outline (car options)))
                       (let ((emacsvox-speak-messages nil))
                         (apply display options)))))
            (if item (apply original arguments)
              ;; Org calls ordinary line movement interactively.  Only the
              ;; agenda command should speak the line and play the cue.
              (cl-letf (((symbol-function 'emacsvox-speak-line) #'ignore)
                        ((symbol-function 'emacsvox-speak-visual-line) #'ignore))
                (apply original arguments))))
        (let ((moved (/= start (line-beginning-position))))
          (cond
           ((= (line-beginning-position) (point-max))
            ;; The next n will signal an error at this same boundary.
            (unless (and (eq command 'org-agenda-next-line)
                         (fboundp 'emacsvox--repeat-navigation-boundary-p)
                         (emacsvox--repeat-navigation-boundary-p 'end-of-buffer))
              (emacsvox-org--submit-text emacsvox-org--agenda-end '(:role org-content) 'navigation)))
           ((and item (not moved) (> (car arguments) 0))
            (emacsvox-org--submit-text
             (if (eq command 'org-agenda-next-item)
                 emacsvox-org--agenda-end emacsvox-org--agenda-beginning)
             '(:role org-content) 'navigation))
           (t (emacsvox-org--agenda-row moved 'select-object outline))))))))

(defun emacsvox-org--agenda-block (command original arguments)
  "Read the heading reached by COMMAND or its boundary notice.
Keep the position and return value from ORIGINAL with ARGUMENTS."
  (if (not (ems-interactive-p command))
      (apply original arguments)
    (let* ((start (line-beginning-position)) boundary
           (outer emacsvox--message-presenter)
           (emacsvox--message-presenter
            (lambda (args result)
              (if (member (car args) '("Already at the %s block" "No %s block"))
                  (setq boundary (apply #'format args))
                (and outer (funcall outer args result))))))
      (prog1 (apply original arguments)
        (if boundary
            (emacsvox-org--submit-text boundary '(:role org-content) 'navigation)
          (emacsvox-org--agenda-row (/= start (line-beginning-position)) 'select-object))))))

(defvar org-agenda-show-window)

(defun emacsvox-org--agenda-page (window &optional entry)
  "Return the displayed range in WINDOW.
With ENTRY, restrict the range to the current entry.
Keep the buffer and its revision for comparing consecutive pages."
  (when (window-live-p window)
    (with-current-buffer (window-buffer window)
      (save-excursion
        ;; When Org reuses the selected window, its point follows the
        ;; temporary movement used to find complete words on this page.
        (let ((entry-point (and entry (window-point window)))
              (start (max (window-start window) (point-min)))
              (end (window-end window t)))
          ;; Complete a word split across pages before subtracting their overlap.
          (goto-char start)
          (when (looking-at-p "\\B\\w") (skip-syntax-backward "w") (setq start (point)))
          (goto-char end)
          (when (looking-at-p "\\B\\w") (skip-syntax-forward "w") (setq end (point)))
          (when entry-point
            (goto-char entry-point)
            (if (and (derived-mode-p 'org-mode) (not (org-before-first-heading-p)))
                (setq start (max start (org-entry-beginning-position))
                      end (min end (org-entry-end-position)))
              (setq start (max start (line-beginning-position))
                    end (min end (line-end-position)))))
          (list (current-buffer) (buffer-chars-modified-tick) start end))))))

(defun emacsvox-org--agenda-read-page (window before command)
  "Read the entry opened by COMMAND or the part of WINDOW exposed since BEFORE."
  (pcase-let* ((`(,buffer ,revision ,start ,end)
                (emacsvox-org--agenda-page window (not before)))
               (backward (eq command 'org-agenda-show-scroll-down))
               (edge (if backward 'beginning-of-buffer 'end-of-buffer)))
    (when (and (eq buffer (car before)) (eq revision (cadr before)))
      (if backward
          (setq end (min end (nth 2 before)))
        (setq start (max start (nth 3 before)))))
    (cond
     ((< start end)
      (with-current-buffer buffer
        (save-excursion
          (goto-char start)
          (emacsvox-aural-call-with-submission
           #'emacsvox-aural--submit-passage
           :module 'org :occasion 'navigation
           :facts (emacsvox-org--feedback-facts 'org-content 'focus-entered 'agenda-navigation)
           :arguments
           (list (emacsvox-aural-source-substring start end)
                 (cond (before 'scroll)
                       ((eq command 'org-agenda-show) 'open-object)
                       (t 'select-object)))))))
     (before
      (unless (and (fboundp 'emacsvox--repeat-navigation-boundary-p)
                   (emacsvox--repeat-navigation-boundary-p (list window edge)))
        (emacsvox-org--submit-text
         (if backward "Beginning of buffer" "End of buffer")
         '(:role org-content) 'navigation))))))

(defun emacsvox-org--agenda-preview (command original arguments)
  "Track the source window while COMMAND keeps focus in the agenda."
  (if (not (ems-interactive-p command))
      (apply original arguments)
    (let* ((before
            (when (or (eq command 'org-agenda-show-scroll-down)
                      (and (eq command 'org-agenda-show-and-scroll-up)
                           (eq this-command last-command)))
              (emacsvox-org--agenda-page org-agenda-show-window)))
           (window (and before org-agenda-show-window))
           (visit (symbol-function 'org-agenda-goto)))
      ;; Capture the window Org chose before focus returns to the agenda.
      ;; Menu and mouse visits do not set `org-agenda-show-window'.
      (prog1
          (cl-letf (((symbol-function 'org-agenda-goto)
                     (lambda (&rest options)
                       (prog1 (apply visit options) (setq window (selected-window))))))
            (apply original arguments))
        (if (window-live-p window)
            (emacsvox-org--agenda-read-page window before command)
          (emacsvox-org--submit-text "No entry window" '(:role org-content) 'navigation))))))

;;; Entry and buffer changes

(defun emacsvox-org--agenda-moved (target)
  "Read the entry reached by the interactive agenda command TARGET."
  (when (ems-interactive-p target)
    (emacsvox-org--submit-text
     (emacsvox-org--line-content)
     (emacsvox-org--feedback-facts
      'org-agenda-entry 'focus-entered 'agenda-navigation)
     'navigation 'select-object)))

(defun emacsvox-org--agenda-opened (target)
  "Read the line shown by interactive agenda command TARGET."
  (when (ems-interactive-p target)
    (emacsvox-org--submit-text
     (emacsvox-org--line-content)
     (emacsvox-org--feedback-facts
      'org-agenda-entry 'focus-entered 'agenda-opened)
     'navigation 'open-object)))

(defun emacsvox-org--agenda-closed (target original arguments)
  "Read the result of TARGET after running ORIGINAL with ARGUMENTS.
A sticky agenda may stay current behind the selected window.  Quitting
column view leaves the agenda on screen, as can a refused close."
  (if (not (ems-interactive-p target))
      (apply original arguments)
    (let* ((agenda (current-buffer))
           (columns (bound-and-true-p org-agenda-columns-active))
           (outer emacsvox--message-presenter)
           reminder
           (emacsvox--message-presenter
            (if (not columns) outer
              (lambda (args result)
                ;; Org gives the same reminder even if no column was edited.
                (if (and (eq (current-buffer) agenda) (stringp (car args))
                         (string-prefix-p "Modification not yet reflected in Agenda" (car args)))
                    (progn
                      (when (and emacsvox-speak-messages (not inhibit-message))
                        (setq reminder ", use r to refresh"))
                      t)
                  (and outer (funcall outer args result)))))))
      (prog1 (apply original arguments)
        (with-current-buffer (window-buffer)
          (cond
           ((not (eq agenda (current-buffer)))
            (emacsvox-org--submit-text
             (emacsvox-org--buffer-summary)
             (emacsvox-org--feedback-facts 'org-agenda-entry 'state-changed 'agenda-closed)
             'state-change 'close-object))
           ((and columns (not (bound-and-true-p org-agenda-columns-active)))
            (emacsvox-org--submit-text
             (concat (emacsvox-org--line-content) reminder)
             (emacsvox-org--feedback-facts 'org-agenda-entry 'state-changed 'column-view-changed)
             'state-change 'off))))))))

(defun emacsvox--advice-org-cycle-agenda-files-around
    (original &rest arguments)
  "Cycle Org agenda files and present the selected buffer once."
  (if (not (eq ems--interactive-fn-name 'org-cycle-agenda-files))
      (apply original arguments)
    (let ((emacsvox-speak-messages nil))
      (prog1
          (apply original arguments)
        (emacsvox-org--submit-text
         (emacsvox-org--buffer-summary)
         (emacsvox-org--feedback-facts
          'org-content 'focus-entered 'agenda-file-navigation)
         'navigation 'large-movement)))))

(provide 'emacsvox-org-agenda-navigation)
;;; emacsvox-org-agenda-navigation.el ends here

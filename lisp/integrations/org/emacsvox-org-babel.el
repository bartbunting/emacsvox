;;; emacsvox-org-babel.el --- Babel results and source editing in Org  -*- lexical-binding: t; -*-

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

;; Follow Org into source editors and sessions.  Read the result of
;; a single block or the summary of a buffer or subtree execution.
;; Leave execution and the choice of language backend to Org.

;;; Code:

(require 'subr-x)
(require 'emacsvox-preamble)
(require 'emacsvox-aural-source)
(require 'emacsvox-org-presentation)
(require 'org)

(defvar emacsvox-speak-messages)

;;; Source editing

(defun emacsvox-org--source-opened (target)
  "Describe the buffer opened by interactive TARGET."
  ;; The table editor has already read the selected formula.
  (when (and (ems-interactive-p target)
             (not (and (eq target 'org-edit-special)
                       (bound-and-true-p org-table--fedit-source))))
    (emacsvox-org--submit-text
     (emacsvox-org--buffer-summary)
     (emacsvox-org--feedback-facts
      'org-edit-buffer 'state-changed 'edit-opened)
     'state-change 'open-object)))

(defun emacsvox-org--source-closed (target)
  "Read the original line after interactive TARGET closes the edit buffer."
  (when (ems-interactive-p target)
    (emacsvox-org--submit-text
     (emacsvox-org--line-content)
     (emacsvox-org--feedback-facts
      'org-edit-buffer 'state-changed 'edit-closed)
     'state-change 'close-object)))

(defun emacsvox-org--babel-session (target original arguments)
  "Read the buffer that TARGET opens through ORIGINAL with ARGUMENTS."
  (if (not (eq ems--interactive-fn-name target))
      (apply original arguments)
    (let ((emacsvox-speak-messages nil))
      (prog1
          (apply original arguments)
        (emacsvox-org--submit-text
         (emacsvox-org--buffer-summary)
         (emacsvox-org--feedback-facts
          'org-source-block 'focus-entered 'source-session-opened)
         'navigation 'open-object)))))

;;; Execution and results

(defun emacsvox-org--babel-result-summary ()
  "Return a concise summary of the current Babel result, or nil."
  (save-excursion
    (when-let* ((position (org-babel-where-is-src-block-result)))
      (goto-char position)
      (forward-line)
      (while
          (and
           (not (eobp))
           (or
            (looking-at-p "[[:space:]]*$")
            (looking-at-p
             "[[:space:]]*#\\+\\(?:begin_\\|end_\\)\\(?:example\\|results\\)")))
        (forward-line))
      (unless (eobp)
        (let ((summary
               (string-trim
                (emacsvox-aural-source-substring
                 (line-beginning-position) (line-end-position)))))
          (if (string-match "\\`:[[:space:]]*\\(.*\\)\\'" summary)
              (match-string 1 summary)
            summary))))))

(defun emacsvox-org--present-babel-result
    (prior-message &optional aggregate)
  "Present a Babel execution result produced after PRIOR-MESSAGE.

When AGGREGATE is non-nil, prefer Org's summary message for a multi-block
execution."
  (emacsvox-org--submit-text
   (or
    (and aggregate (emacsvox-org--new-current-message prior-message))
    (emacsvox-org--babel-result-summary)
    (emacsvox-org--new-current-message prior-message)
    (if aggregate "Source blocks executed" "Source block executed"))
   (emacsvox-org--feedback-facts
    'org-babel-result 'object-changed 'source-block-executed)
   'notification 'task-done))

(defun emacsvox-org--babel-execute (target original arguments aggregate)
  "Read the result of TARGET after calling ORIGINAL with ARGUMENTS.
For AGGREGATE execution prefer the summary of all blocks."
  (if (not (eq ems--interactive-fn-name target))
      (apply original arguments)
    (let ((prior-message (current-message))
          (emacsvox-speak-messages nil))
      (prog1 (apply original arguments)
        (emacsvox-org--present-babel-result prior-message aggregate)))))

(defun emacsvox-org--babel-tangle (target original arguments)
  "Report the output of TARGET after calling ORIGINAL with ARGUMENTS."
  (if (not (eq ems--interactive-fn-name target))
      (apply original arguments)
    (let ((prior-message (current-message))
          (emacsvox-speak-messages nil))
      (prog1 (apply original arguments)
        (emacsvox-org--present-message-result
         'org-source-block 'object-changed 'source-tangled prior-message
         "Source blocks tangled" 'notification 'save-object)))))

;;; Source block commands

(defun emacsvox-org--babel-navigate
    (target original arguments role action icon)
  "Follow TARGET through ORIGINAL with ARGUMENTS.
Read the destination with its ROLE, ACTION and ICON."
  (if (not (eq ems--interactive-fn-name target))
      (apply original arguments)
    (let ((emacsvox-speak-messages nil))
      (prog1
          (apply original arguments)
        (emacsvox-org--submit-text
         (if (eobp)
             (emacsvox-org--buffer-summary)
           (emacsvox-org--line-content))
         (emacsvox-org--feedback-facts
          role 'focus-entered action)
         'navigation icon)))))

(defun emacsvox-org--babel-edit (target original arguments action icon)
  "Report ACTION and ICON after TARGET calls ORIGINAL with ARGUMENTS."
  (if (not (eq ems--interactive-fn-name target))
      (apply original arguments)
    (let ((emacsvox-speak-messages nil))
      (prog1
          (apply original arguments)
        (emacsvox-org--submit-text
         (if (eobp) "Source block changed" (emacsvox-org--line-content))
         (emacsvox-org--feedback-facts
          'org-source-block 'state-changed action)
         'state-change icon)))))

(defun emacsvox-org--babel-inspect (target original arguments fallback)
  "Read TARGET's result or FALLBACK after calling ORIGINAL with ARGUMENTS."
  (if (not (eq ems--interactive-fn-name target))
      (apply original arguments)
    (let ((prior-message (current-message))
          (emacsvox-speak-messages nil))
      (prog1 (apply original arguments)
        (emacsvox-org--present-message-result
         'org-source-block 'focus-entered 'source-inspected prior-message
         fallback 'inspection)))))

(provide 'emacsvox-org-babel)

;;; emacsvox-org-babel.el ends here

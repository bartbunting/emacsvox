;;; emacsvox-org-presentation.el --- Speech for Org documents and agendas  -*- lexical-binding: t; -*-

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

;; Prepare the line at point for document and agenda commands.  Keep
;; speech properties, cues and task counts consistent when a command
;; moves between an agenda and its source document.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'emacsvox-preamble)
(require 'emacsvox-aural-submission)
(require 'emacsvox-org-agenda-reading)
(require 'org)

(defvar emacsvox-speak-messages)

(defvar emacsvox-org--context-feedback-pending nil
  "Non-nil while an interactive Org context command still needs feedback.")

(defvar emacsvox-org--agenda-source-command nil
  "Source command whose result will be announced by the agenda.")

(defvar emacsvox-org--agenda-todo-result nil
  "Function collecting final task states in an interactive agenda command.")

(defun emacsvox-org--feedback-facts (role event action)
  "Return Org facts for ROLE, EVENT, and user-visible ACTION."
  (append
   (list :role role)
   (when event (list :events (list event)))
   (when action (list :org-action action))))

(defun emacsvox-org--submit-message-feedback
    (facts occasion icon text)
  "Display TEXT and submit it with FACTS, OCCASION, and leading ICON.

Message speech is inhibited because the native submission owns the audible
presentation."
  (let ((emacsvox-speak-messages nil))
    (message "%s" text))
  (emacsvox-aural-submit
   text
   :facts facts
   :module 'org
   :occasion occasion
   :compatibility-actions
   (and icon (list (emacsvox-aural-compatibility-icon icon)))))

(defun emacsvox-org--submit-actions (facts occasion &rest icons)
  "Submit FACTS and compatibility ICONS as one action-only transaction."
  (emacsvox-aural-submit-actions
   :facts facts
   :module 'org
   :occasion occasion
   :compatibility-actions
   (mapcar #'emacsvox-aural-compatibility-icon icons)))

(defun emacsvox-org--submit-text
    (content facts occasion &optional icon icon-phase)
  "Submit CONTENT under FACTS and OCCASION with optional compatibility ICON.
ICON-PHASE defaults to `before'."
  (if (and (stringp content) (> (length content) 0))
      (emacsvox-aural-submit
       content
       :facts facts
       :module 'org
       :occasion occasion
       :compatibility-actions
       (when icon
         (list
          (emacsvox-aural-compatibility-icon icon icon-phase))))
    (when icon
      (emacsvox-org--submit-actions facts occasion icon))))

(defun emacsvox-org--reading-text (text start end unit)
  "Prepare Org TEXT from START to END for reading UNIT.
Whole lines omit heading markers except at all punctuation.  Word and
partial-line reads count only the selected stars, retaining editing detail.
Word navigation includes the heading prefix when reaching its first word.
Only source heading markers are changed; body punctuation stays intact."
  (save-excursion
    (save-match-data
      ;; Forward movement can stop at the marker, whereas backward movement
      ;; stops at the first lexical word.  Read the same heading prefix from
      ;; either destination without changing the actual navigation position.
      (goto-char start)
      (when (and (eq unit 'word-navigation)
                 (derived-mode-p 'org-mode)
                 (org-at-heading-p)
                 (= start (save-excursion
                            (beginning-of-line)
                            (forward-word 1)
                            (backward-word 1)
                            (point))))
        (setq start (line-beginning-position)
              text (emacsvox-aural-source-substring start end)))
      (let ((result (copy-sequence text))
            (all-punctuation
             (eq 'all (omnivox-punctuation-profiles--fallback
                       tts-punctuation-mode)))
            replacements)
        (goto-char start)
        (beginning-of-line)
        (while (< (point) end)
          (when (and (derived-mode-p 'org-mode) (org-at-heading-p))
            (let* ((marker-start (max start (point)))
                   (marker-end (min end (+ (point) (org-outline-level))))
                   (count (- marker-end marker-start)))
              (when (> count 0)
                (let* ((from (- marker-start start))
                       (to (- marker-end start))
                       (full (eq unit 'line))
                       (counted (or (not full) all-punctuation))
                       (replacement
                        (if counted
                            ;; Keep the character for server-side pronunciation
                            ;; at all punctuation.  Explicit editing at lower
                            ;; levels uses the same name as character reading.
                            ;; Custom names need not have English plural forms.
                            (format "%d %s" count
                                    (if all-punctuation "*"
                                      (tts-char-to-speech ?*)))
                          "")))
                  (unless counted
                    ;; Include the separator so the first remaining character
                    ;; carries the heading's before actions and voice.
                    (while (and (< to (length text))
                                (memq (aref text to) '(?\s ?\t)))
                      (cl-incf to))
                    (when (= to (length text))
                      (setq replacement "Empty heading")))
                  (when (> (length replacement) 0)
                    ;; Use the last marker's properties: org-hide-leading-stars
                    ;; may give the preceding stars a different face.
                    (set-text-properties
                     0 (length replacement)
                     (text-properties-at (1- (- marker-end start)) text)
                     replacement))
                  (push (list from to replacement) replacements)))))
          (forward-line 1))
        ;; Apply from the end to keep all offsets in original source coordinates.
        (dolist (change replacements)
          (pcase-let ((`(,from ,to ,replacement) change))
            (let ((point-facts nil))
              (cl-loop for offset from from below to
                       for facts = (get-text-property
                                    offset emacsvox-aural-facts-property result)
                       when (memq 'point-located (plist-get facts :events))
                       do (setq point-facts facts))
              (setq result
                    (concat (substring result 0 from) replacement
                            (substring result to)))
              (when (and point-facts (< from (length result)))
                (add-text-properties
                 from (1+ from)
                 (list emacsvox-aural-facts-property
                       (emacsvox-aural-merge-facts
                        (get-text-property from emacsvox-aural-facts-property result)
                        point-facts))
                 result)))))
        (unless (eq unit 'line)
          ;; A title word is not a newly visited heading.  Retain its face and
          ;; point feedback, but do not replay whole-heading labels or state.
          (let ((offset 0))
            (while (< offset (length result))
              (let* ((next (next-single-property-change
                            offset emacsvox-aural-facts-property result
                            (length result)))
                     (facts (copy-tree
                             (get-text-property
                              offset emacsvox-aural-facts-property result))))
                (when (eq (plist-get facts :role) 'heading)
                  (setq facts (plist-put facts :role 'org-content))
                  (dolist (key '(:level :visibility :states :org-action))
                    (cl-remf facts key))
                  (put-text-property
                   offset next emacsvox-aural-facts-property facts result))
                (setq offset next)))))
        result))))

(defun emacsvox-org--line-content ()
  "Return the current Org line with speech-relevant properties intact."
  (let* ((agenda (derived-mode-p 'org-agenda-mode))
         (mark (and agenda (emacsvox-org--agenda-mark (point))))
         (extra (ems--display-props-get)))
    (concat
     (funcall
      (if agenda #'emacsvox-org--agenda-reading-text #'emacsvox-org--reading-text)
      (emacsvox-aural-source-substring
       (line-beginning-position) (line-end-position))
      (line-beginning-position) (line-end-position) 'line)
     ;; Org draws a mark with a before-string and a single display space.
     (if mark (string-remove-prefix " " (string-remove-prefix mark extra)) extra))))

(defun emacsvox-org--buffer-summary ()
  "Return a concise voice-preserving summary of the selected buffer."
  (concat
   (emacsvox-aural--spoken-buffer-name nil 'voice-lighten-medium)
   ", "
   (propertize
    (downcase
     (or
      (and (stringp mode-name) mode-name)
      (and (listp mode-name) (cl-find-if #'stringp mode-name))
      (replace-regexp-in-string
       "-mode\\'" "" (symbol-name major-mode))))
    'personality 'voice-animate)))

(defun emacsvox-org--new-current-message (prior-message)
  "Return a non-empty current message different from PRIOR-MESSAGE."
  (let ((current (current-message)))
    (and
     (stringp current)
     (not (string-empty-p current))
     (not (equal current prior-message))
     current)))

(defun emacsvox-org--present-message-result
    (role event action prior-message fallback occasion &optional icon)
  "Present a message-oriented Org result.

ROLE, EVENT, and ACTION are semantic facts.  Prefer a new message produced
after PRIOR-MESSAGE and otherwise speak FALLBACK under OCCASION, with optional
compatibility ICON."
  (emacsvox-org--submit-text
   (or (emacsvox-org--new-current-message prior-message) fallback)
   (emacsvox-org--feedback-facts role event action)
   occasion icon))

(defun emacsvox-org--change-with-message
    (target original arguments role action icon fallback)
  "Read the result of interactive TARGET after calling ORIGINAL with ARGUMENTS.
Use ROLE, ACTION and ICON for the change and FALLBACK if Org stays silent."
  (if (not (eq ems--interactive-fn-name target))
      (apply original arguments)
    (let ((prior-message (current-message))
          (emacsvox-speak-messages nil))
      (prog1
          (apply original arguments)
        (emacsvox-org--present-message-result
         role 'state-changed action prior-message fallback
         'state-change icon)))))

(defconst emacsvox-org--agenda-beginning "Beginning of agenda")
(defconst emacsvox-org--agenda-end "End of agenda")

(defun emacsvox-org--agenda-row (moved &optional cue outline)
  "Read the current row with its identity.  A real move can add CUE and OUTLINE."
  (let* ((line (emacsvox-org--line-content))
         (path (and moved outline (emacsvox-org--agenda-path outline)))
         (text (if (and path (not (string-empty-p path))) (concat line ", " path) line)))
    (emacsvox-org--submit-text
     (propertize text emacsvox-aural-object-property
                 (list 'org-agenda-entry (line-beginning-position)))
     (emacsvox-org--feedback-facts
      'org-agenda-entry (and moved 'focus-entered) (and moved 'agenda-navigation))
     (if moved 'navigation 'inspection) (and moved cue))))

(defun emacsvox-org--present-agenda-task (result action &optional detail)
  "Read RESULT and the task title, followed by optional DETAIL.
ACTION names the change, or is nil for an inspection."
  (let* ((start (line-beginning-position))
         (facts (append (emacsvox-org--feedback-facts
                         'org-agenda-entry (and action 'state-changed) action)
                        (when (emacsvox-org--agenda-mark start) '(:states (marked)))))
         (title (emacsvox-org--agenda-task-title))
         (text (concat result
                       (when (and title (not (string-empty-p title))) (concat " " title))
                       (when detail
                         (propertize (concat ", " detail)
                                     emacsvox-aural-facts-property '(:role org-content))))))
    (emacsvox-org--submit-text
     (propertize text emacsvox-aural-object-property (list 'org-agenda-entry start))
     facts (if action 'state-change 'inspection) (and action 'button))))

(defun emacsvox-org--present-agenda-result
    (action icon prior-message prefer-message &optional fallback)
  "Present one agenda ACTION with ICON after an interactive command.

PRIOR-MESSAGE is the message visible before the command.  When PREFER-MESSAGE
is non-nil, a new message produced by Org is preferred over the current line.
FALLBACK is used when neither provides useful content."
  (let* ((new-message
          (and
           prefer-message
           (emacsvox-org--new-current-message prior-message)))
         (line
          (and
           (not prefer-message)
           (not (eobp))
           (emacsvox-org--line-content)))
         (content (or new-message line fallback "Agenda changed")))
    (emacsvox-org--submit-text
     content
     (emacsvox-org--feedback-facts
      'org-agenda-entry 'state-changed action)
     'state-change icon)))

(defun emacsvox-org--state-totals (states unchanged)
  "Count changed STATES in document order and add the UNCHANGED total."
  (let (counts)
    (dolist (state states)
      (cl-incf (alist-get state counts 0 nil #'equal)))
    (when (> unchanged 0) (push (cons "unchanged" unchanged) counts))
    (if counts
        (mapconcat (lambda (pair) (format "%d %s" (cdr pair) (car pair)))
                   (nreverse counts) ", ")
      "0 changed")))

(defun emacsvox-org--present-todo-totals (states unchanged)
  "Report STATES in task order and the number of UNCHANGED tasks."
  (emacsvox-org--submit-text
   (emacsvox-org--state-totals (nreverse states) unchanged)
   (emacsvox-org--feedback-facts
    'org-content (and states 'state-changed) (and states 'todo-changed))
   (if states 'state-change 'inspection) (and states 'button)))

(defun emacsvox-org--todo-label ()
  "Return the current keyword without the individual heading's presentation."
  (let ((label (save-match-data (org-get-todo-state))))
    (if (not label) "state unset"
      (remove-list-of-text-properties
       0 (length label) (list 'face 'font-lock-face emacsvox-aural-facts-property
                              emacsvox-aural-module-property) label)
      label)))

(provide 'emacsvox-org-presentation)
;;; emacsvox-org-presentation.el ends here

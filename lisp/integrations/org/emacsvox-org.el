;;; emacsvox-org.el --- Speech-enable org  -*- lexical-binding: t; -*-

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
;; Speech-enable org ---
;;  Org allows you to keep organized notes and todo lists.
;; Homepage: http://www.astro.uva.nl/~dominik/Tools/org/
;; or http://orgmode.org/
;;
;;; Code:

;;  required modules

(require 'cl-lib)
(require 'subr-x)
(require 'emacsvox-preamble)
(require 'emacsvox-input-protection)
(require 'emacsvox-advice-editing)
(require 'emacsvox-table-reader)
(require 'emacsvox-text-tree)
(require 'emacsvox-aural-submission)
(require 'emacsvox-aural-transport)
(require 'emacsvox-aural-provider-org)
(require 'emacsvox-amark)
(require 'org)
(require 'org-element)
(require 'org-table "org-table" 'no-error)
(defvar org-ans2 nil)
(defvar org-multi-keymap)
(defvar emacsvox-speak-messages)
(defvar emacsvox--message-presenter)
(defvar emacsvox--navigation-boundary-messages)
(defvar emacsvox-eww-post-hook)

;;; Character and word navigation:

(defun emacsvox-org--hidden-link-markup-p (pos)
  "Return non-nil when POS is hidden by descriptive link display."
  (and (eq (get-char-property pos 'invisible) 'org-link)
       (invisible-p pos)
       (not (get-char-property pos 'display))))

(defun emacsvox-org--cue-link-entry (from)
  "Play the button cue when motion from FROM enters a visible Org link."
  ;; Org assigns the same link property to its target and its label.
  (let ((link (get-text-property (point) 'htmlize-link)))
    (when (and link (not (invisible-p (point)))
               (not (eq link (get-text-property from 'htmlize-link))))
      (let ((emacsvox-aural-submission-facts '(:role org-link :events (focus-entered))))
        (emacsvox-aural-present-legacy-icon
         'button (emacsvox-aural-capture-context 'org 'navigation))))))

(defun emacsvox-org--skip-link-markup (backward)
  "Move out of hidden Org link markup in the direction given by BACKWARD."
  (when (emacsvox-org--hidden-link-markup-p (point))
    (if backward
        (let ((begin (previous-single-char-property-change
                      (1+ (point)) 'invisible nil (point-min))))
          (when (= begin (point-min))
            ;; The label is the first visible character in the buffer.
            (goto-char (next-single-char-property-change (point) 'invisible))
            (signal 'beginning-of-buffer nil))
          (goto-char (1- begin)))
      (goto-char (next-single-char-property-change (point) 'invisible)))))

(dolist (command '(left-char right-char backward-char forward-char))
  (let ((target command))
    (advice-add
     target :around
     (lambda (move &optional count)
       (if (and (eq ems--interactive-fn-name target)
                (derived-mode-p 'org-mode)
                org-link-descriptive
                (= 1 (abs (or count 1))))
           (progn
             ;; Line navigation can leave point on the opening bracket.
             (emacsvox-org--skip-link-markup nil)
             (let ((start (point)))
               (prog1 (funcall move count)
                 (emacsvox-org--skip-link-markup (< (point) start)))))
         (funcall move count)))
     ;; Resolve the destination before the standard character feedback runs.
     '((name . emacsvox-org-link-motion) (depth . 10)))))

(defun emacsvox-org--next-word-markup ()
  "Return hidden link markup between point and the end of the next word."
  (let* ((end (save-excursion (forward-word 1) (point)))
         (pos (text-property-any (point) end 'invisible 'org-link)))
    (and pos (emacsvox-org--hidden-link-markup-p pos) pos)))

(defun emacsvox-org--word-move (move count)
  "Call MOVE for COUNT word steps, skipping hidden link targets."
  (let ((step (if (< count 0) -1 1))
        (remaining (abs count))
        (ems--interactive-fn-name nil)
        (result t))
    (while (and result (> remaining 0))
      (let ((start (point)))
        (setq result (funcall move step))
        (cond
         ((> (point) start)
          ;; Forward word feedback reads the next word from this destination.
          ;; Its source can start with punctuation or a newline before a link.
          (let (markup)
            (while (setq markup (emacsvox-org--next-word-markup))
              (goto-char (next-single-char-property-change markup 'invisible)))
            (skip-syntax-forward " ")))
         ((< (point) start)
          (while (and result (emacsvox-org--hidden-link-markup-p (point)))
            (goto-char (previous-single-char-property-change
                        (1+ (point)) 'invisible nil (point-min)))
            (setq result (backward-word 1)))
          (emacsvox-org--skip-link-markup nil)))
        (when (= (point) start) (setq result nil))
        (cl-decf remaining)))
    result))

(dolist (command '(left-word right-word backward-word forward-word))
  (let ((target command))
    (advice-add
     target :around
     (lambda (move &optional count)
       (if (and (eq ems--interactive-fn-name target)
                (derived-mode-p 'org-mode) org-link-descriptive
                (/= (or count 1) 0))
           (emacsvox-org--word-move move (or count 1))
         (funcall move count)))
     '((name . emacsvox-org-link-word-motion) (depth . 10)))))

;; The character reader interrupts even when it speaks an isolated letter.
;; Send the sound on the main stream after the reader has issued its interrupt.
(dolist (command '(left-char right-char backward-char forward-char
                   left-word right-word backward-word forward-word))
  (let ((target command))
    (advice-add
     target :around
     (lambda (move &optional count)
       (if (and (eq ems--interactive-fn-name target)
                (derived-mode-p 'org-mode) org-link-descriptive)
           (let ((from (point)))
             (prog1 (funcall move count)
               (emacsvox-org--cue-link-entry from)))
         (funcall move count)))
     '((name . emacsvox-org-link-entry) (depth . -10)))))

;;;  Semantic aural presentation:

(defvar-local emacsvox-org-aural-annotation-enabled nil
  "Non-nil when semantic heading annotation is installed in this buffer.")

(defun emacsvox-org-heading-folded-p ()
  "Return non-nil when the whole subtree at this heading is folded."
  (when (and (org-at-heading-p)
             (org-fold-folded-p (line-end-position) 'outline))
    ;; In contents view, Org hides the body but leaves child headings visible.
    (save-excursion
      (save-match-data
        (let* ((heading-end (line-end-position))
               (subtree-end (org-end-of-subtree t)))
          (>= (org-fold-next-visibility-change heading-end subtree-end t)
              subtree-end))))))

(defun emacsvox-org-heading-facts (&optional event action)
  "Return semantic facts for the Org heading at point.

Optional EVENT records the registered event that caused its presentation.
Optional ACTION identifies the user-visible Org operation."
  (when (org-at-heading-p)
    (let* ((folded (emacsvox-org-heading-folded-p))
           (facts
            (list
             :role 'heading
             :level (org-reduced-level (org-outline-level))
             :visibility (if folded 'folded 'expanded))))
      (when folded
        (setq facts (plist-put facts :states '(folded))))
      (when event
        (setq facts (plist-put facts :events (list event))))
      (when action
        (setq facts (plist-put facts :org-action action)))
      facts)))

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
   (propertize (buffer-name) 'personality 'voice-lighten-medium)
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

(defun emacsvox-org-refresh-aural-heading ()
  "Refresh semantic text properties on the Org heading at point."
  (when-let* ((facts (emacsvox-org-heading-facts)))
    (let ((start (line-beginning-position))
          (end (line-end-position)))
      (with-silent-modifications
        (remove-text-properties
         start end
         (list
          emacsvox-aural-facts-property nil
          emacsvox-aural-module-property nil))
        (add-text-properties
         start end
         (list
          emacsvox-aural-facts-property facts
          emacsvox-aural-module-property 'org))))
    facts))

(defun emacsvox-org--aural-heading-matcher (limit)
  "Annotate the next Org heading before LIMIT for font locking."
  (when (re-search-forward org-heading-regexp limit t)
    (save-excursion
      (goto-char (match-beginning 0))
      (emacsvox-org-refresh-aural-heading))
    t))

(defconst emacsvox-org--aural-font-lock-keywords
  '((emacsvox-org--aural-heading-matcher))
  "Font-lock matcher that attaches semantic facts to Org headings.")

(defun emacsvox-org--text-tree-bounds ()
  "Return the body of a complete example block, including fenced examples."
  (let ((element (org-element-at-point)))
    (when (eq (org-element-type element) 'example-block)
      (save-excursion
        (goto-char (org-element-property :post-affiliated element))
        (forward-line 1)
        (let ((start (point))
              (limit (org-element-property :end element))
              (case-fold-search t))
          (when (re-search-forward "^[ \t]*#\\+end_example[ \t]*$" limit t)
            (let ((end (line-beginning-position)))
              (goto-char start)
              ;; Some examples quote a complete Markdown fence for copying.
              (if (re-search-forward "^[ ]*\\(?:`\\{3,\\}\\|~\\{3,\\}\\)" end t)
                  (emacsvox-text-tree--fence-body
                   start (save-excursion (goto-char end) (line-beginning-position 0)))
                (cons start end)))))))))

(defun emacsvox-org-enable-aural-annotations ()
  "Enable semantic heading facts and Org module context in this buffer."
  (setq-local emacsvox-aural-module 'org)
  (setq-local emacsvox-text-tree--document-bounds #'emacsvox-org--text-tree-bounds)
  (setq-local emacsvox-speak--reading-transform-function
              #'emacsvox-org--reading-text)
  (unless emacsvox-org-aural-annotation-enabled
    (setq-local emacsvox-org-aural-annotation-enabled t)
    (add-to-list
     (make-local-variable 'font-lock-extra-managed-props)
     emacsvox-aural-facts-property)
    (add-to-list
     (make-local-variable 'font-lock-extra-managed-props)
     emacsvox-aural-module-property)
    (font-lock-add-keywords
     nil emacsvox-org--aural-font-lock-keywords 'append)
    (font-lock-flush)))

(defun emacsvox-org-speak-line-semantically
    (occasion event &optional action fallback-icon)
  "Speak the current line with Org facts for OCCASION and EVENT.

Return the heading facts when point is on a heading, or nil after using the
ordinary compatibility path for any other Org line.  ACTION describes the
operation, and FALLBACK-ICON plays alongside a non-heading line."
  (let ((facts (emacsvox-org-heading-facts event action)))
    (when facts
      (emacsvox-org-refresh-aural-heading))
    (emacsvox-org--submit-text
     (emacsvox-org--line-content)
     (or
      facts
      (emacsvox-org--feedback-facts
       'org-content event action))
     occasion
     (unless facts fallback-icon))
    facts))

(add-hook 'org-mode-hook #'emacsvox-org-enable-aural-annotations)

;;;  voice locking:

(defconst emacsvox-org--face-voice-map
  '((org-agenda-calendar-daterange voice-animate)
    (org-agenda-calendar-event voice-animate-extra)
    (org-agenda-calendar-sexp voice-animate)
    (org-agenda-clocking voice-animate-extra)
    (org-agenda-column-dateline voice-monotone-extra)
    (org-agenda-current-time voice-bolden)
    (org-agenda-date voice-bolden)
    (org-agenda-date-today voice-bolden-and-animate)
    (org-agenda-date-weekend voice-brighten)
    (org-agenda-date-weekend-today voice-brighten-extra)
    (org-agenda-diary voice-animate)
    (org-agenda-dimmed-todo-face voice-smoothen-medium)
    (org-agenda-done voice-monotone-extra)
    (org-agenda-filter-category voice-lighten-extra)
    (org-agenda-filter-effort voice-lighten-extra)
    (org-agenda-filter-regexp voice-lighten)
    (org-agenda-filter-tags voice-lighten)
    (org-agenda-restriction-lock voice-monotone-extra)
    (org-agenda-structure voice-bolden)
    (org-agenda-structure-filter voice-bolden-and-animate)
    (org-agenda-structure-secondary voice-brighten)
    (org-archived voice-monotone-extra)
    (org-beamer-tag voice-bolden)
    (org-block voice-monotone-extra)
    (org-block-begin-line voice-smoothen-medium)
    (org-block-end-line voice-smoothen-medium)
    (org-checkbox voice-animate)
    (org-checkbox-statistics-done voice-monotone-extra)
    (org-checkbox-statistics-todo voice-bolden-and-animate)
    (org-cite voice-bolden)
    (org-cite-key voice-bolden)
    (org-clock-overlay voice-animate)
    (org-code voice-monotone-extra)
    (org-column voice-lighten)
    (org-column-title voice-lighten-extra)
    (org-date voice-animate)
    (org-date-selected voice-bolden)
    (org-default voice-smoothen)
    (org-dispatcher-highlight voice-bolden-extra)
    (org-document-info voice-monotone)
    (org-document-info-keyword voice-bolden-extra)
    (org-document-title voice-bolden)
    (org-done voice-monotone-extra)
    (org-drawer voice-smoothen-medium)
    (org-ellipsis voice-smoothen-extra)
    (org-footnote voice-smoothen)
    (org-formula voice-animate-extra)
    (org-habit-alert-face voice-monotone-extra)
    (org-habit-alert-future-face voice-monotone-extra)
    (org-habit-clear-face voice-monotone-extra)
    (org-habit-clear-future-face voice-monotone-extra)
    (org-habit-overdue-face voice-monotone-extra)
    (org-habit-overdue-future-face voice-monotone-extra)
    (org-habit-ready-face voice-monotone-extra)
    (org-habit-ready-future-face voice-monotone-extra)
    (org-headline-done voice-monotone-medium)
    (org-headline-todo voice-bolden-and-animate)
    (org-hide voice-smoothen-extra)
    (org-imminent-deadline voice-bolden-and-animate)
    (org-indent voice-smoothen)
    (org-inline-src-block voice-monotone-extra)
    (org-inlinetask voice-smoothen-extra)
    (org-latex-and-related voice-smoothen)
    (org-level-1 heading-1)
    (org-level-2 heading-2)
    (org-level-3 heading-3)
    (org-level-4 heading-4)
    (org-level-5 heading-5)
    (org-level-6 heading-6)
    (org-level-7 heading-7)
    (org-level-8 heading-8)
    (org-link link)
    (org-list-dt voice-bolden)
    (org-macro voice-smoothen)
    (org-meta-line voice-smoothen-medium)
    (org-mode-line-clock voice-animate)
    (org-mode-line-clock-overrun voice-bolden-and-animate)
    (org-priority voice-bolden-extra)
    (org-property-value voice-animate)
    (org-quote voice-smoothen)
    (org-scheduled voice-animate)
    (org-scheduled-previously voice-lighten-medium)
    (org-scheduled-today voice-bolden-extra)
    (org-sexp-date voice-monotone-extra)
    (org-special-keyword voice-lighten-extra)
    (org-table voice-bolden)
    (org-table-header voice-bolden)
    (org-table-row voice-bolden)
    (org-tag voice-smoothen)
    (org-tag-group voice-smoothen)
    (org-target voice-bolden)
    (org-time-grid voice-bolden)
    (org-todo voice-bolden-and-animate)
    (org-upcoming-deadline voice-animate)
    (org-upcoming-distant-deadline voice-lighten)
    (org-verbatim voice-monotone-extra)
    (org-verse voice-smoothen)
    (org-warning voice-bolden-and-animate))
  "Voice personalities for current Org interface faces.")

(voice-setup-add-map emacsvox-org--face-voice-map)

;;;  Structure Navigation:

(defvar emacsvox-org--context-feedback-pending nil
  "Non-nil while an interactive Org context command still needs feedback.")

(defun emacsvox-org-speak-item  ()
  "Speak the current Org item through one semantic presentation."
  (interactive)
  (unless (eq major-mode 'org-mode) (error "Not in an org buffer"))
  (unless (org-at-item-p) (error "Not at an item"))
  (save-excursion
    (let ((start (org-beginning-of-item))
          (end (org-end-of-item)))
      (emacsvox-org--submit-text
       (emacsvox-aural-source-substring start end)
       (emacsvox-org--feedback-facts
        'org-item 'focus-entered 'item-navigation)
       'navigation 'item))))

(cl-loop
 for target in
 '(org-next-item org-previous-item)
 for function = (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(progn
     (defun ,function (&rest _)
       "Cue and speak after interactive Org item movement."
       (when (ems-interactive-p ',target)
         (setq emacsvox-org--context-feedback-pending nil)
         (emacsvox-org-speak-item)))
     (advice-add
      ',target :after #',function '((name . emacsvox))))))

(cl-loop
 for target in
 '(
   org-mark-ring-goto org-mark-ring-push
   org-next-visible-heading org-previous-visible-heading
   org-forward-heading-same-level org-backward-heading-same-level
   org-backward-element org-forward-element
   org-next-block org-previous-block
   org-up-element org-down-element org-up-heading
   org-next-link org-previous-link
   org-goto  org-goto-ret
   org-goto-left org-goto-right
   org-goto-quit
   org-mark-element org-mark-subtree
   )
 for function = (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(progn
     (defun ,function (&rest _)
       "Speak after an interactive Org structure movement."
       (when (ems-interactive-p ',target)
         (emacsvox-org-speak-line-semantically
          'navigation 'focus-entered
          'structure-navigation 'large-movement)))
     (advice-add
      ',target :after #',function '((name . emacsvox))))))

(cl-loop
 for target in
 '(org-metaleft org-metaright org-metaup org-metadown org-meta-return
   org-shiftmetaleft org-shiftmetaright org-shiftmetaup org-shiftmetadown)
 for function = (intern (format "emacsvox--advice-%s-around" target))
 do
 (eval
  `(progn
     (defun ,function (original &rest arguments)
       "Read the destination unless a delegated edit already reported it."
       (if (not (ems-interactive-p ',target))
           (apply original arguments)
         (let ((emacsvox-org--context-feedback-pending t))
           (prog1 (apply original arguments)
             (when emacsvox-org--context-feedback-pending
               (emacsvox-org-speak-line-semantically
                'navigation 'focus-entered
                'structure-navigation 'large-movement))))))
     (advice-add
      ',target :around #',function '((name . emacsvox))))))

(cl-loop
 for target in
 '(
   org-backward-paragraph org-forward-paragraph
   org-agenda-forward-block org-agenda-backward-block)
 for function = (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(progn
     (defun ,function (&rest _)
       "Cue and speak after interactive Org paragraph movement."
       (when (ems-interactive-p ',target)
         (save-excursion
           (forward-paragraph 1)
           (let ((end (point)))
             (backward-paragraph 1)
             (emacsvox-org--submit-text
              (emacsvox-aural-source-substring (point) end)
              (emacsvox-org--feedback-facts
               'org-paragraph 'focus-entered 'paragraph-navigation)
              'navigation 'paragraph)))))
     (advice-add
      ',target :after #',function '((name . emacsvox))))))

(defun emacsvox--advice-org-cycle-list-bullet-after (&rest _)
  "Cue and speak after interactively cycling an Org list bullet."
  (when (ems-interactive-p 'org-cycle-list-bullet)
    (setq emacsvox-org--context-feedback-pending nil)
    (emacsvox-org--submit-text
     (emacsvox-org--line-content)
     (emacsvox-org--feedback-facts
      'org-item 'state-changed 'list-style-changed)
     'state-change 'item)))

(advice-add
 'org-cycle-list-bullet :after
 #'emacsvox--advice-org-cycle-list-bullet-after
 '((name . emacsvox)))

(defcustom emacsvox-org-table-after-movement-function
  #'emacsvox-org-table-speak-current-element
  "The function to call after moving in a table"
  :type
  '(choice
    (const :tag "speak cell contents only"
           emacsvox-org-table-speak-current-element)
    (const :tag "speak column header" emacsvox-org-table-speak-column-header)
    (const :tag "speak row header" emacsvox-org-table-speak-row-header)
    (const :tag "speak cell contents and column header"
           emacsvox-org-table-speak-column-header-and-element)
    (const :tag "speak cell contents and row header"
           emacsvox-org-table-speak-row-header-and-element)
    (const :tag "speak column contents and both headers"
           emacsvox-org-table-speak-both-headers-and-element))
  :group 'emacsvox-org)

(defvar emacsvox-org--table-presentation-occasion 'inspection
  "Occasion captured by an Org table presentation command.")

(defun emacsvox-org--table-facts
    (presentation &optional action event cell)
  "Return semantic facts for Org table PRESENTATION at CELL or at point.

ACTION defaults to navigation or inspection according to the captured
occasion.  EVENT defaults to `focus-entered'."
  (append
   (emacsvox-org--feedback-facts
    'org-table (or event 'focus-entered)
    (or
     action
     (if (eq emacsvox-org--table-presentation-occasion 'navigation)
         'table-navigation
       'table-inspection)))
   (when (or cell (and (org-at-table-p 'any) (not (org-at-table-hline-p))))
     (list
      :org-table-row (if cell (1+ (plist-get cell :row-index)) (org-table-current-line))
      :org-table-column (if cell (1+ (plist-get cell :column-index)) (org-table-current-column))
      :org-table-presentation presentation))))

(defun emacsvox-org--submit-table-text (text presentation)
  "Display and submit Org table TEXT described by PRESENTATION."
  (emacsvox-org--submit-message-feedback
   (emacsvox-org--table-facts presentation)
   emacsvox-org--table-presentation-occasion nil
   (cond ((org-at-table-hline-p) "Table separator")
         (text)
         (t (emacsvox-table-reader--empty-cell-text "space")))))

(defun emacsvox-org--present-table-after-movement ()
  "Present the configured Org table information after navigation."
  (let ((emacsvox-org--table-presentation-occasion 'navigation))
    (funcall emacsvox-org-table-after-movement-function)))

;; Org's sentence keys call either a core sentence command or a table
;; field command interactively.  Let the selected command own its feedback.
(dolist (field-command '(org-table-beginning-of-field org-table-end-of-field))
  (let ((target field-command))
    (advice-add
     target :around
     (lambda (move &rest args)
       (if (ems-interactive-p target)
           (prog1
               ;; Intermediate field moves also use the table reader.
               (let ((emacsvox-org-table-after-movement-function #'ignore))
                 (apply move args))
             (save-excursion (emacsvox-org--present-table-after-movement)))
         (apply move args)))
     '((name . emacsvox)))))

(defun emacsvox-org--table-field-text ()
  "Return the spoken field value without moving point."
  (let ((field (save-excursion (string-trim (org-table-get-field)))))
    (if (string-empty-p field)
        (emacsvox-table-reader--empty-cell-text "space")
      field)))

(defun emacsvox-org--table-cell-content ()
  "Return the spoken field or separator, or nil outside a table."
  (when (org-at-table-p 'any)
    (if (org-at-table-hline-p) "Table separator" (emacsvox-org--table-field-text))))

(defun emacsvox-org--present-table-change (action icon)
  "Present the current table cell after ACTION, with compatibility ICON."
  (setq emacsvox-org--context-feedback-pending nil)
  (emacsvox-org--submit-text
   (or (emacsvox-org--table-cell-content)
       (and (not (eobp)) (emacsvox-org--line-content))
       "Table changed")
   (emacsvox-org--table-facts 'cell action 'state-changed)
   'state-change icon))

(defun emacsvox-org--present-table-message
    (action prior-message fallback)
  "Present an Org table inspection ACTION.

Prefer a message different from PRIOR-MESSAGE and otherwise use FALLBACK."
  (let ((current (emacsvox-org--new-current-message prior-message)))
    (emacsvox-org--submit-text
     (or current fallback)
     (emacsvox-org--table-facts 'cell action 'focus-entered)
     'inspection)))

(defun emacsvox-org--heading-visibility ()
  "Return this heading's position and fold state for a visibility command."
  (when (and (derived-mode-p 'org-mode) (org-at-heading-p))
    (cons (line-beginning-position) (emacsvox-org-heading-folded-p))))

(defun emacsvox-org--present-visibility (before &optional icon)
  "Compare the current heading with BEFORE and read the result.
Keep the existing fallback ICON for commands away from headings."
  (let ((after (emacsvox-org--heading-visibility)))
    (cond
     ((not after)
      (emacsvox-org-speak-line-semantically
       'state-change 'state-changed (and icon 'visibility-changed) icon))
     ((or (not (equal (car before) (car after))) (eq (cdr before) (cdr after)))
      (emacsvox-org-speak-line-semantically 'inspection nil))
     (t
      (emacsvox-org-speak-line-semantically
       'state-change 'state-changed 'visibility-changed)))))

(cl-loop
 for target in '(org-cycle org-shifttab)
 for function = (intern (format "emacsvox--advice-%s-around" target))
 do
 (eval
  `(progn
     (defun ,function (original &rest arguments)
       "Present the final table cell or the result of visibility cycling."
       (let ((before (and (eq ems--interactive-fn-name ',target)
                          (emacsvox-org--heading-visibility))))
         (prog1
             ;; Org delegates Tab and Shift Tab to advised field commands.
             (let ((emacsvox-org-table-after-movement-function #'ignore))
               (apply original arguments))
           (cond
            ((org-at-table-p 'any)
             (emacsvox-org--present-table-after-movement))
            ((ems-interactive-p ',target)
             ;; Let Org's own visibility message finish before the line.
             (let ((tts-stop-immediately nil))
               (emacsvox-org--present-visibility before)))))))
     (advice-add
      ',target :around #',function '((name . emacsvox))))))

(defun emacsvox--advice-org-overview-after (&rest _)
  "Announce an interactively requested Org overview."
  (when (ems-interactive-p 'org-overview)
    (emacsvox-org--submit-message-feedback
     (emacsvox-org--feedback-facts
      'org-content 'state-changed 'overview-shown)
     'state-change nil "Showing top-level overview.")))

(advice-add
 'org-overview :after #'emacsvox--advice-org-overview-after
 '((name . emacsvox)))

(defun emacsvox--advice-org-content-after (&rest _)
  "Announce interactively requested Org contents."
  (when (ems-interactive-p 'org-content)
    (emacsvox-org--submit-message-feedback
     (emacsvox-org--feedback-facts
      'org-content 'state-changed 'contents-shown)
     'state-change nil "Showing table of contents.")))

(advice-add
 'org-content :after #'emacsvox--advice-org-content-after
 '((name . emacsvox)))

(defun emacsvox--advice-org-tree-to-indirect-buffer-after (&rest _)
  "Announce a subtree cloned interactively into an indirect buffer."
  (when (ems-interactive-p 'org-tree-to-indirect-buffer)
    (emacsvox-org--submit-message-feedback
     (emacsvox-org--feedback-facts
      'org-content 'focus-entered 'indirect-buffer-opened)
     'navigation nil
     (format
      "Cloned %s"
      (with-current-buffer org-last-indirect-buffer
        (save-excursion
          (goto-char (point-min))
          (buffer-substring
           (line-beginning-position) (line-end-position))))))))

(advice-add
 'org-tree-to-indirect-buffer :after
 #'emacsvox--advice-org-tree-to-indirect-buffer-after
 '((name . emacsvox)))

(cl-loop
 for target in
 '(org-fold-reveal org-fold-show-children org-fold-show-subtree
   org-cycle-force-archived org-ctrl-c-tab)
 for function = (intern (format "emacsvox--advice-%s-around" target))
 do
 (eval
  `(progn
     (defun ,function (original &rest arguments)
       "Call an interactive Org visibility command and present its new state."
       (if (not (eq ems--interactive-fn-name ',target))
           (apply original arguments)
         (let ((emacsvox-speak-messages nil)
               (before (emacsvox-org--heading-visibility)))
           (prog1 (apply original arguments)
             (if (and (eq ',target 'org-ctrl-c-tab) (org-at-table-p 'any))
                 (emacsvox-org--present-table-change 'visibility-changed 'button)
               (emacsvox-org--present-visibility before 'button))))))
     (advice-add
      ',target :around #',function '((name . emacsvox))))))

(cl-loop
 for target in
 '(org-occur org-sparse-tree org-match-sparse-tree)
 for function = (intern (format "emacsvox--advice-%s-around" target))
 do
 (eval
  `(progn
     (defun ,function (original &rest arguments)
       "Call an interactive Org outline search and present its destination."
       (if (not (eq ems--interactive-fn-name ',target))
           (apply original arguments)
         (let ((emacsvox-speak-messages nil))
           (prog1
               (apply original arguments)
             (emacsvox-org-speak-line-semantically
              'navigation 'focus-entered 'sparse-tree-opened
              'large-movement)))))
     (advice-add
      ',target :around #',function '((name . emacsvox))))))

;;;  Header insertion and relocation

(cl-loop
 for target in
 '(
   org-delete-indentation
   org-insert-heading org-insert-todo-heading
   org-insert-structure-template
   org-promote-subtree org-demote-subtree
   org-do-promote org-do-demote
   org-move-subtree-up org-move-subtree-down
   org-convert-to-odd-levels org-convert-to-oddeven-levels
   )
 for function = (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(progn
     (defun ,function (&rest _)
       "Speak after an interactive Org heading edit."
       (when (ems-interactive-p ',target)
         (setq emacsvox-org--context-feedback-pending nil)
         (emacsvox-org-speak-line-semantically
          'edit 'object-changed 'heading-edited 'open-object)))
     (advice-add
      ',target :after #',function '((name . emacsvox))))))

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

(advice-add
 'org-delete-char :around #'emacsvox--advice-org-delete-char-around
 '((name . emacsvox)))

;;;  cut and paste:

(cl-loop
 for target in
 '(
   org-cut-subtree org-copy-subtree
   org-paste-subtree
   org-narrow-to-subtree)
 for function = (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(progn
     (defun ,function (&rest _)
       "Speak after an interactive Org subtree operation."
       (when (ems-interactive-p ',target)
         (emacsvox-org--submit-text
          (emacsvox-org--line-content)
          (emacsvox-org--feedback-facts
           'org-content 'object-changed 'subtree-changed)
          'edit 'yank-object)))
     (advice-add
      ',target :after #',function '((name . emacsvox))))))

;;;  completion:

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

;; Current Org uses `completion-at-point', which Emacsvox advises centrally.
;; Avoid creating an advised placeholder when the legacy command is absent.
(when (fboundp 'org-complete)
  (advice-add
   'org-complete :around #'emacsvox--advice-org-complete-around
   '((name . emacsvox))))

(defvar emacsvox-org--agenda-source-command nil
  "Source command whose result will be announced by the agenda.")

;;;  toggles:

(cl-loop
 for target in
 '(
   org-toggle-archive-tag org-toggle-comment)
 for function = (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(progn
     (defun ,function (&rest _)
       "Cue and speak after an interactive Org toggle."
       (when (and (ems-interactive-p ',target)
                  (not (eq emacsvox-org--agenda-source-command ',target)))
         (emacsvox-org--submit-text
          (emacsvox-org--line-content)
          (emacsvox-org--feedback-facts
           'org-content 'state-changed 'option-toggled)
          'state-change 'button)))
     (advice-add
      ',target :after #',function '((name . emacsvox))))))

;;;  ToDo:

;;;  timestamps and calendar:

(cl-loop
 for target in
 '(org-timestamp-down-day org-timestamp-up-day)
 for function = (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(progn
     (defun ,function (&rest _)
       "Cue and speak after an interactive Org day adjustment."
       (when (ems-interactive-p ',target)
         (emacsvox-org--submit-text
          (emacsvox-org--line-content)
          (emacsvox-org--feedback-facts
           'org-content 'object-changed 'timestamp-changed)
          'edit 'select-object)))
     (advice-add
      ',target :after #',function '((name . emacsvox))))))

(cl-loop
 for target in
 '(org-timestamp-down org-timestamp-up)
 for function = (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(progn
     (defun ,function (&rest _)
       "Cue and speak after an interactive Org timestamp adjustment."
       (when (ems-interactive-p ',target)
         (emacsvox-aural-submit
          org-last-changed-timestamp
          :facts
          (emacsvox-org--feedback-facts
           'org-content 'object-changed 'timestamp-changed)
          :module 'org
          :occasion 'edit
          :compatibility-actions
          (list
           (emacsvox-aural-compatibility-icon 'select-object)))))
     (advice-add
      ',target :after #',function '((name . emacsvox))))))

(defun emacsvox--advice-org-eval-in-calendar-after (&rest _)
  "Submit the result of evaluating an Org calendar expression."
  (emacsvox-org--submit-text
   (format "%s" org-ans2)
   (emacsvox-org--feedback-facts
    'org-content 'focus-entered 'calendar-evaluated)
   'inspection))

(advice-add
 'org-eval-in-calendar :after
 #'emacsvox--advice-org-eval-in-calendar-after
 '((name . emacsvox)))

;;;  Clocks and timers:

(cl-loop
 for (target action icon fallback) in
 '((org-clock-in clock-started on "Clock started")
   (org-clock-in-last clock-started on "Clock started")
   (org-clock-out clock-stopped off "Clock stopped")
   (org-clock-cancel clock-cancelled close-object "Clock cancelled")
   (org-clock-display clock-display-opened open-object
                      "Clock display changed")
   (org-resolve-clocks clock-resolved button "Clock conflict resolved")
   (org-clock-modify-effort-estimate effort-changed button
                                     "Clock effort estimate changed"))
 for function = (intern (format "emacsvox--advice-%s-around" target))
 do
 (eval
  `(progn
     (defun ,function (original &rest arguments)
       "Call an interactive Org clock command quietly and present its result."
       (if (not (eq ems--interactive-fn-name ',target))
           (apply original arguments)
         (let ((prior-message (current-message))
               (emacsvox-speak-messages nil))
           (prog1
               (apply original arguments)
             (emacsvox-org--present-message-result
              'org-clock 'state-changed ',action prior-message ,fallback
              'state-change ',icon)))))
     (advice-add
      ',target :around #',function '((name . emacsvox))))))

(defun emacsvox--advice-org-clock-goto-around
    (original &rest arguments)
  "Navigate to the active Org clock with one native presentation."
  (if (not (eq ems--interactive-fn-name 'org-clock-goto))
      (apply original arguments)
    (let ((emacsvox-speak-messages nil))
      (prog1
          (apply original arguments)
        (emacsvox-org--submit-text
         (if (eobp)
             (emacsvox-org--buffer-summary)
           (emacsvox-org--line-content))
         (emacsvox-org--feedback-facts
          'org-clock 'focus-entered 'clock-navigation)
         'navigation 'large-movement)))))

(advice-add
 'org-clock-goto :around #'emacsvox--advice-org-clock-goto-around
 '((name . emacsvox)))

(cl-loop
 for (target action icon fallback) in
 '((org-timer-start timer-started on "Timer started")
   (org-timer-pause-or-continue timer-paused button
                                "Timer pause state changed")
   (org-timer-stop timer-stopped off "Timer stopped")
   (org-timer-set-timer timer-set on "Countdown timer set")
   (org-timer timer-set button "Timer value inserted")
   (org-timer-item timer-item-created item "Timer item inserted"))
 for function = (intern (format "emacsvox--advice-%s-around" target))
 do
 (eval
  `(progn
     (defun ,function (original &rest arguments)
       "Call an interactive Org timer command quietly and present its result."
       (if (not (eq ems--interactive-fn-name ',target))
           (apply original arguments)
         (let ((prior-message (current-message))
               (emacsvox-speak-messages nil))
           (prog1
               (apply original arguments)
             (emacsvox-org--present-message-result
              'org-timer 'state-changed ',action prior-message ,fallback
              'state-change ',icon)))))
     (advice-add
      ',target :around #',function '((name . emacsvox))))))

;;;  Agenda:

(defvar emacsvox-org--agenda-region-buffer nil
  "Agenda in which Org is stepping through a selection.")

(defun emacsvox--advice-org-agenda-do-in-region-around (original &rest arguments)
  "Limit the final row workaround to Org's own selection loop."
  (let ((emacsvox-org--agenda-region-buffer (current-buffer)))
    (apply original arguments)))

(defun emacsvox-org--guard-agenda-step (original count)
  "End a selection if Org cannot advance to another item.
Org through 9.8.13 can process the last task forever when the
selection includes its newline.  The loop saves and restores point."
  (if (not (and (eq (current-buffer) emacsvox-org--agenda-region-buffer)
                (eql count 1)
                (not (eq ems--interactive-fn-name 'org-agenda-next-item))))
      (funcall original count)
    (let ((start (line-beginning-position)))
      (prog1 (funcall original count)
        (when (and (eq (current-buffer) emacsvox-org--agenda-region-buffer)
                   (= start (line-beginning-position)) (not (eobp)))
          (goto-char (point-max))
          (emacsvox-aural-diagnostic-log-event
           'org-agenda-region-stopped :reason 'no-progress :org-version org-version))))))

(advice-add 'org-agenda-do-in-region :around
            #'emacsvox--advice-org-agenda-do-in-region-around '((name . emacsvox)))
(advice-add 'org-agenda-next-item :around
            #'emacsvox-org--guard-agenda-step '((name . emacsvox-org-region)))

(defun emacsvox-org--agenda-mark (position)
  "Return the bulk mark displayed at POSITION, if any."
  (when position
    (pcase-let ((`(,text . ,overlay) (get-char-property-and-overlay position 'before-string)))
      (when (and overlay (eq (overlay-get overlay 'type) 'org-marked-entry-overlay))
        text))))

(defun emacsvox-org--agenda-marked-line (text start mark)
  "Name the MARK on agenda TEXT at START, keeping the mark's voice."
  (let* ((face (and (> (length mark) 0) (get-text-property 0 'face mark)))
         (line (concat (propertize "Marked " 'face face) text))
         (offset 0))
    (while (< offset (length line))
      (let ((end (next-single-property-change
                  offset emacsvox-aural-facts-property line (length line))))
        (put-text-property
         offset end emacsvox-aural-facts-property
         (emacsvox-aural-merge-facts
          (get-text-property offset emacsvox-aural-facts-property line)
          '(:role org-agenda-entry :states (marked)))
         line)
        (setq offset end)))
    (put-text-property 0 (length line) emacsvox-aural-object-property
                       (list 'org-agenda-entry start) line)
    line))

(defun emacsvox-org--agenda-reading-text (text start _end unit)
  "Read marks and grid times in TEXT at START only for a whole line UNIT."
  (if (not (eq unit 'line)) text
    ;; Keep heading levels and folds on the source outline when Org
    ;; copies a fontified heading into the agenda.
    (let ((pos 0) (line text))
      (while (< pos (length text))
        (let ((end (next-single-property-change pos emacsvox-aural-facts-property text
                                                 (length text))))
          (when (eq (plist-get (get-text-property pos emacsvox-aural-facts-property text)
                               :role) 'heading)
            (when (eq line text) (setq line (copy-sequence text)))
            (put-text-property pos end emacsvox-aural-facts-property '(:role org-agenda-entry) line))
          (setq pos end)))
      (setq text line))
    (setq text (emacsvox-org--agenda-time-text text))
    (if-let* ((mark (emacsvox-org--agenda-mark start)))
        (emacsvox-org--agenda-marked-line text start mark)
      text)))

(defun emacsvox-org--agenda-event-time (text)
  "Omit grid filler from the generated time before the heading in TEXT."
  (if-let* ((raw (get-text-property 0 'time text))
            ((stringp raw))
            (time (string-trim raw))
            ((string-match "[-.─-╿]\\{2,\\}\\'" time))
            (offset (match-beginning 0))
            (start (string-search time text))
            (end (+ start (length time)))
            (heading (text-property-any 0 (length text) 'org-heading t text))
            ((<= end heading)))
      (concat (substring text 0 (+ start offset)) (substring text end))
    text))

(defun emacsvox-org--agenda-time-text (text)
  "Read generated times in TEXT, keeping event text as written."
  (save-match-data
    (let ((position 0) grid now event)
      (while (< position (length text))
        (let ((face (get-text-property position 'face text)))
          (when (or (eq face 'org-time-grid)
                    (and (listp face) (memq 'org-time-grid face)))
            (setq grid t))
          (when (or (eq face 'org-agenda-current-time)
                    (and (listp face) (memq 'org-agenda-current-time face)))
            (setq now t))
          (when (or (get-text-property position 'org-marker text)
                    (get-text-property position 'org-hd-marker text))
            (setq event t)))
        (setq position (1+ position)))
      (if (and (or grid now) (not event)
               (string-match
                (rx string-start (* blank)
                    (group digit (? digit)) ":" (group digit digit)
                    (? (group (or "am" "pm")))
                    (or blank (in "-.─-╿") string-end))
                text)
               (< (string-to-number (match-string 1 text)) 24)
               (< (string-to-number (match-string 2 text)) 60))
          (let* ((hour (string-to-number (match-string 1 text)))
                 (minute (string-to-number (match-string 2 text)))
                 (properties (text-properties-at (match-beginning 1) text))
                 (spoken (format "%s%d%s %s"
                                 (if now "Now, " "")
                                 (let ((h (% hour 12))) (if (= h 0) 12 h))
                                 (if (= minute 0) "" (format ":%02d" minute))
                                 (or (match-string-no-properties 3 text)
                                     (if (< hour 12) "am" "pm")))))
            (add-text-properties 0 (length spoken) properties spoken)
            spoken)
        (if event (emacsvox-org--agenda-event-time text) text)))))

(defconst emacsvox-org--agenda-beginning "Beginning of agenda")
(defconst emacsvox-org--agenda-end "End of agenda")

(defun emacsvox-org--agenda-set-boundaries ()
  "Use the same labels for line motion errors and successful boundary steps."
  (setq-local emacsvox--navigation-boundary-messages
              (mapcar (lambda (command)
                        (list command emacsvox-org--agenda-beginning emacsvox-org--agenda-end))
                      '(org-agenda-next-line org-agenda-previous-line))))

(defun emacsvox-org--agenda-mode-setup ()
  "Use agenda-aware presentation for line reading and navigation."
  (emacsvox-org--agenda-set-boundaries)
  (setq-local emacsvox-aural-module 'org)
  (setq-local emacsvox-speak--reading-transform-function
              #'emacsvox-org--agenda-reading-text))

(add-hook 'org-agenda-mode-hook #'emacsvox-org--agenda-mode-setup)

;; An agenda can predate speech activation.  Preserve its reading setup.
(when (featurep 'org-agenda)
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (derived-mode-p 'org-agenda-mode)
        (emacsvox-org--agenda-set-boundaries)))))

;; AGENDA NAVIGATION

(defun emacsvox-org--agenda-path-title ()
  "Read the TITLE keywords Org used for the outline, with source properties."
  (let ((case-fold-search t) titles)
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward "^[ \t]*#\\+title:[ \t]*\\(.*\\)$" nil t)
        (push (string-trim (emacsvox-org--agenda-source-text (match-beginning 1) (match-end 1)))
              titles)))
    (when-let* ((title (string-trim (string-join (nreverse titles) " ")))
                ((not (string-empty-p title))))
      title)))

(defun emacsvox-org--agenda-path (mode)
  "Return the complete path for the row at point, respecting outline MODE.
Org's echo-area version drops source properties and truncates at the frame edge."
  (when-let* ((marker (org-get-at-bol 'org-marker))
              ((marker-buffer marker)))
    (org-with-point-at marker
      (let* ((file (buffer-file-name (buffer-base-buffer)))
             (name (and file (or (and (eq mode 'title) (emacsvox-org--agenda-path-title))
                                 (file-name-nondirectory file))))
             (case-fold-search nil)
             parents)
        (while (org-up-heading-safe)
          (when (and (looking-at org-complex-heading-regexp) (match-beginning 4))
            (let ((heading (emacsvox-org--agenda-source-text (match-beginning 4) (match-end 4))))
              ;; Follow Org's outline display for links and statistics cookies.
              (push (string-trim
                     (org-link-display-format
                      (replace-regexp-in-string
                       "\\[[0-9]+%\\]\\|\\[[0-9]+/[0-9]+\\]" "" heading)))
                    parents))))
        (emacsvox-aural--feedback-copy
         (org-format-outline-path parents most-positive-fixnum name ", ") t)))))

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

(declare-function emacsvox--repeat-navigation-boundary-p "emacsvox-advice-messages" (edge))

(defun emacsvox-org--agenda-navigate (command original arguments)
  "Run COMMAND and distinguish the destination from a failed item step."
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
         (t (emacsvox-org--agenda-row moved 'select-object outline)))))))

(cl-loop
 for target in '(org-agenda-next-line org-agenda-previous-line
                 org-agenda-next-item org-agenda-previous-item)
 for function = (intern (format "emacsvox--advice-%s-around" target))
 do
 (eval
  `(progn
     (defun ,function (original &rest arguments)
       "Move through the agenda and announce the destination once."
       (if (ems-interactive-p ',target)
           (emacsvox-org--agenda-navigate ',target original arguments)
         (apply original arguments)))
     (advice-add ',target :around #',function '((name . emacsvox))))))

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
        (emacsvox-org--submit-text "No entry window" '(:role org-content) 'navigation)))))

(cl-loop
 for target in '(org-agenda-show-and-scroll-up org-agenda-show-scroll-down
                 org-agenda-show org-agenda-show-mouse)
 for function = (intern (format "emacsvox--advice-%s-around" target))
 do
 (eval
  `(progn
     (defun ,function (original &rest arguments)
       "Read the visible part of the source entry after interactive display."
       (if (ems-interactive-p ',target)
           (emacsvox-org--agenda-preview ',target original arguments)
         (apply original arguments)))
     (advice-add ',target :around #',function '((name . emacsvox))))))

(cl-loop
 for target in
 '(
   org-agenda-next-date-line org-agenda-previous-date-line
   org-agenda-end-of-line org-agenda-recenter
   org-agenda-goto-mouse
   org-agenda-goto-today
   )
 for function = (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(progn
     (defun ,function (&rest _)
       "Cue and speak after interactive Org agenda navigation."
       (when (ems-interactive-p ',target)
         (emacsvox-org--submit-text
          (emacsvox-org--line-content)
          (emacsvox-org--feedback-facts
           'org-agenda-entry 'focus-entered 'agenda-navigation)
          'navigation 'select-object)))
     (advice-add
      ',target :after #',function '((name . emacsvox))))))

(cl-loop
 for target in
 '(org-agenda-quit org-agenda-exit org-agenda-Quit)
 for function = (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(progn
     (defun ,function (&rest _)
       "Cue and speak after interactively closing an Org agenda."
       (when (ems-interactive-p ',target)
         (emacsvox-org--submit-text
          (emacsvox-org--buffer-summary)
          (emacsvox-org--feedback-facts
           'org-agenda-entry 'state-changed 'agenda-closed)
          'state-change 'close-object)))
     (advice-add
      ',target :after #',function '((name . emacsvox))))))

(cl-loop
 for target in
 '(org-agenda-goto org-agenda-switch-to
   org-agenda-open-link org-agenda-clock-goto
   org-agenda-tree-to-indirect-buffer org-agenda-goto-calendar
   org-agenda-holidays org-agenda-phases-of-moon
   org-agenda-sunrise-sunset)
 for function = (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(progn
     (defun ,function (&rest _)
       "Cue and speak after interactively opening an Org agenda item."
       (when (ems-interactive-p ',target)
         (emacsvox-org--submit-text
          (emacsvox-org--line-content)
          (emacsvox-org--feedback-facts
           'org-agenda-entry 'focus-entered 'agenda-opened)
          'navigation 'open-object)))
     (advice-add
      ',target :after #',function '((name . emacsvox))))))

(defun emacsvox--advice-org-agenda-after (&rest _)
  "Cue and speak after interactively opening the Org agenda."
  (when (ems-interactive-p 'org-agenda)
    (emacsvox-org--submit-text
     (emacsvox-org--line-content)
     (emacsvox-org--feedback-facts
      'org-agenda-entry 'focus-entered 'agenda-opened)
     'navigation 'open-object)))

(advice-add
 'org-agenda :after #'emacsvox--advice-org-agenda-after
 '((name . emacsvox)))

(defvar org-agenda-bulk-marked-entries)
(defvar emacsvox-org--marking-agenda nil
  "Non-nil while one command owns feedback for all its marks.")

(defun emacsvox-org--agenda-source-text (start end)
  "Copy START through END for a field explicitly reported in the agenda.
The source can be folded.  Keep independent hiding and password masks."
  (let ((text (emacsvox-aural-source-substring start end))
        (pos start))
    ;; A heading's level and visibility belong to the source file.
    (remove-list-of-text-properties
     0 (length text) (list emacsvox-aural-facts-property emacsvox-aural-module-property) text)
    (while (< pos end)
      (let ((next (next-char-property-change pos end)))
        (when (and (invisible-p pos) (emacsvox--org-copy-fold-p pos))
          (remove-list-of-text-properties
           (- pos start) (- next start)
           (list 'invisible emacsvox-aural-source-invisible-property) text))
        (setq pos next)))
    text))

(defun emacsvox-org--agenda-source-title ()
  "Return the title of the task at point without its state or tags."
  (when-let* ((entry (org-get-at-bol 'org-hd-marker))
              ((marker-buffer entry)))
    (org-with-point-at entry
      (beginning-of-line)
      (let ((case-fold-search nil))
        (when (and (looking-at org-complex-heading-regexp) (match-beginning 4))
          (emacsvox-org--agenda-source-text (match-beginning 4) (match-end 4)))))))

(defun emacsvox-org--agenda-task-title ()
  "Use the agenda row's voice beneath explicit voices in the task title."
  (when-let* ((title (emacsvox-org--agenda-source-title)))
    (let* ((case-fold-search nil)
           (start (save-excursion
                    (goto-char (or (text-property-any (line-beginning-position)
                                                       (line-end-position) 'org-heading t)
                                   (line-beginning-position)))
                    (when (search-forward title (line-end-position) t)
                      (match-beginning 0))))
           (pos 0))
      (while (< pos (length title))
        (let* ((source (emacsvox-aural--string-face-snapshot title pos))
               (emphasis (cl-remove-if (lambda (record)
                                         (memq (plist-get record :face) org-level-faces))
                                       source))
               (row (when start (emacsvox-aural-capture-source-faces (+ start pos))))
               (next (next-property-change pos title (length title))))
          (when start
            (setq next (- (next-char-property-change (+ start pos) (+ start next)) start)))
          ;; Keep each source word's emphasis, hiding and personality.
          ;; Only the heading's base face changes in the agenda.
          (remove-list-of-text-properties pos next '(face font-lock-face) title)
          (put-text-property
           pos next emacsvox-aural-source-faces-property
           (emacsvox-aural--normalize-source-face-records (append emphasis row)) title)
          (setq pos next)))
      title)))

(defun emacsvox-org--agenda-after-mark ()
  "Read the row where marking left point after the change is spoken."
  (let ((emacsvox-aural-submission-delivery-policy 'ordered)
        (emacsvox-aural-submission-interruption-policy 'none))
    (if (eobp)
        (emacsvox-org--submit-text emacsvox-org--agenda-end '(:role org-content) 'navigation)
      (emacsvox-org--agenda-row t))))

(defun emacsvox-org--change-agenda-marks (command original arguments)
  "Report marks changed by COMMAND when calling ORIGINAL with ARGUMENTS."
  (let* ((emacsvox-org--marking-agenda t)
         (emacsvox-speak-messages nil)
         (start (line-beginning-position))
         (single (pcase command
                   ('org-agenda-bulk-mark
                    (and (= (or (car arguments) 1) 1) (not (use-region-p))))
                   ('org-agenda-bulk-unmark (not (car arguments)))
                   ('org-agenda-bulk-toggle
                    (or (emacsvox-org--agenda-mark start) (not (use-region-p))))))
         (title (and single (emacsvox-org--agenda-task-title)))
         (before (length org-agenda-bulk-marked-entries))
         (invert (eq command 'org-agenda-bulk-toggle-all))
         (old (and invert (copy-sequence org-agenda-bulk-marked-entries))))
    (prog1
        (condition-case err
            (apply original arguments)
          (user-error
           (let ((added (- (length org-agenda-bulk-marked-entries) before)))
             (if (and (> added 0) (equal (cadr err) "Nothing to mark at point"))
                 (user-error "%d marked. %s" added (cadr err))
               (signal (car err) (cdr err))))))
      (let* ((total (length org-agenda-bulk-marked-entries))
             (icon (cond ((and invert old (> total 0)
                               (not (equal old org-agenda-bulk-marked-entries))) 'button)
                         ((> total before) 'mark-object)
                         ((< total before) 'deselect-object)))
             (marked (and single (emacsvox-org--agenda-mark start)))
             (result (cond
                      ((and single icon)
                       (string-trim-right (concat (if marked "Marked " "Unmarked ") title)))
                      (icon (format "%d marked" total))
                      (marked "Already marked")
                      ((memq command '(org-agenda-bulk-unmark org-agenda-bulk-unmark-all))
                       (if single "No entry to unmark here" "No entry to unmark"))
                      (t "No new marks")))
             (emacsvox-aural-submission-interruption-policy 'lane))
        (emacsvox-org--submit-text
         (if single
             (propertize result emacsvox-aural-object-property (list 'org-agenda-entry start))
           result)
         (append (emacsvox-org--feedback-facts
                  (if single 'org-agenda-entry 'org-content)
                  (and icon 'state-changed) (and icon 'agenda-mark-changed))
                 (when marked '(:states (marked))))
         (if icon 'state-change 'inspection) icon)
        (unless (= start (line-beginning-position))
          (emacsvox-org--agenda-after-mark))))))

(cl-loop
 for target in '(org-agenda-bulk-mark org-agenda-bulk-mark-all
                 org-agenda-bulk-mark-regexp org-agenda-bulk-unmark
                 org-agenda-bulk-unmark-all org-agenda-bulk-toggle
                 org-agenda-bulk-toggle-all)
 for function = (intern (format "emacsvox--advice-%s-around" target))
 do
 (eval
  `(progn
     (defun ,function (original &rest arguments)
       "Present the result of the whole interactive marking command once."
       (if (or emacsvox-org--marking-agenda (not (ems-interactive-p ',target)))
           (apply original arguments)
         (emacsvox-org--change-agenda-marks ',target original arguments)))
     (advice-add ',target :around #',function '((name . emacsvox))))))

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

(defvar emacsvox-org--agenda-todo-result nil
  "Function collecting final task states in an interactive agenda command.")

(defun emacsvox-org--agenda-todo (original arguments region)
  "Call ORIGINAL with ARGUMENTS, collecting each task processed in REGION."
  (let* ((messages emacsvox-speak-messages)
         (emacsvox-speak-messages nil)
         (unchanged 0) states state repeat
         (emacsvox-org--agenda-todo-result
          (lambda (changed date)
            (if changed (push (emacsvox-org--todo-label) states) (cl-incf unchanged))
            (unless region
              (setq state (if-let* ((keyword (org-get-todo-state)))
                              (propertize (emacsvox-org--todo-label) 'face (org-get-todo-face keyword))
                            "State unset")
                    repeat date)))))
    ;; Org checks interactivity before looping over a selection.  Its
    ;; recursive calls must retain their noninteractive arguments.
    (prog1 (apply #'funcall-interactively original arguments)
      (if region
          (emacsvox-org--present-todo-totals states unchanged)
        (when state
          (emacsvox-org--present-agenda-task
           state (and states 'todo-changed) (and messages repeat)))))))

(defvar org-agenda-loop-over-headlines-in-active-region)

(cl-loop
 for target in '(org-agenda-todo org-agenda-todo-nextset org-agenda-todo-previousset)
 for function = (intern (format "emacsvox--advice-%s-around" target))
 do
 (eval
  `(progn
     (defun ,function (original &rest arguments)
       "Read the result after Org has updated the agenda."
       (if (not (ems-interactive-p ',target))
           (apply original arguments)
         (emacsvox-org--agenda-todo
          original arguments
          (and (eq ',target 'org-agenda-todo)
               org-agenda-loop-over-headlines-in-active-region (org-region-active-p)))))
     (advice-add ',target :around #',function '((name . emacsvox))))))

(defvar emacsvox-org--agenda-edit-entry nil
  "Command and function observing the entries Org processes in a selection.")

(defun emacsvox-org--agenda-resignal (err progress)
  "Keep ERR and include PROGRESS when a selection was partly changed."
  (let ((data (cdr err)))
    (signal (car err)
            (cond ((not progress) data)
                  ((and (null data) (memq 'quit (get (car err) 'error-conditions)))
                   (list progress))
                  ((and (memq (car err) '(error user-error)) (stringp (car data)))
                   (cons (concat (car data) ", " progress) (cdr data)))
                  (t data)))))

(defun emacsvox-org--agenda-edit
    (command original arguments read-value action summarize report)
  "Observe COMMAND as it applies ORIGINAL to ARGUMENTS.
READ-VALUE gets the source marker before and after each edit.  For a
selection, SUMMARIZE takes the change count for ACTION.  For one entry,
REPORT receives the change count and the old and new values."
  (let ((emacsvox-speak-messages nil)
        (group (and org-agenda-loop-over-headlines-in-active-region (org-region-active-p)))
        (changed 0) (unchanged 0) before after)
    (cl-labels
        ((edit (fn args)
           (let ((marker (or (org-get-at-bol 'org-hd-marker) (org-get-at-bol 'org-marker)))
                 (emacsvox-org--agenda-edit-entry nil))
             (setq before (funcall read-value marker))
             (prog1 (apply fn args)
               (setq after (funcall read-value marker))
               (if (equal before after) (cl-incf unchanged) (cl-incf changed))))))
      (if group
          (let ((emacsvox-org--agenda-edit-entry (cons command #'edit)))
            (prog1
                (condition-case err
                    (apply #'funcall-interactively original arguments)
                  ((quit error)
                   (emacsvox-org--agenda-resignal
                    err (and (> changed 0) (funcall summarize changed)))))
              (emacsvox-org--agenda-edit-total
               (funcall summarize changed) changed unchanged action)))
        (prog1 (edit original arguments)
          (funcall report changed before after))))))

(defun emacsvox-org--agenda-edit-total (text changed unchanged action)
  "Report TEXT for CHANGED entries and count the UNCHANGED entries separately."
  (emacsvox-org--submit-text
   (concat text (when (> unchanged 0) (format ", %d unchanged" unchanged)))
   (emacsvox-org--feedback-facts
    'org-content (and (> changed 0) 'state-changed) (and (> changed 0) action))
   (if (> changed 0) 'state-change 'inspection)
   (and (> changed 0) (if (eq action 'agenda-entry-deleted) 'delete-object 'button))))

(defun emacsvox-org--agenda-delete (command original arguments)
  "Count entries deleted by COMMAND, keeping Org's confirmation for each one."
  (let ((prior (current-message)))
    (emacsvox-org--agenda-edit
     command original arguments
     (lambda (marker)
       (when (and marker (marker-buffer marker))
         (buffer-chars-modified-tick (marker-buffer marker))))
     'agenda-entry-deleted
     (lambda (changed) (format "%d deleted" changed))
     (lambda (_changed _before _after)
       (emacsvox-org--present-agenda-result
        'agenda-entry-deleted 'delete-object prior t "Agenda entry deleted")))))

(defun emacsvox-org--agenda-source-tags (marker)
  "Read local tags at MARKER with their source voices and masks."
  (when (and marker (marker-buffer marker))
    (org-with-point-at marker
      (beginning-of-line)
      (let ((case-fold-search nil))
        (when (and (looking-at org-complex-heading-regexp) (match-beginning 5))
          (split-string (emacsvox-org--agenda-source-text (match-beginning 5) (match-end 5))
                        ":" t))))))

(defun emacsvox-org--agenda-tag-result (before after)
  "Describe which tags changed from BEFORE to AFTER."
  (let ((added (seq-difference after before #'equal))
        (removed (seq-difference before after #'equal)))
    (cond ((and added removed)
           (concat "Added " (string-join added ", ") ", removed " (string-join removed ", ")))
          (added (concat "Added " (string-join added ", ")))
          (removed (concat "Removed " (string-join removed ", ")))
          ((equal before after) "Tags unchanged")
          (t (concat "Tags " (string-join after ", "))))))

(defvar emacsvox-org--agenda-tag-observer nil
  "Function collecting the individual tag edits made by Org in an agenda region.")

(defun emacsvox--advice-org-toggle-tag-around (original tag &rest arguments)
  "Observe TAG and the local result of ORIGINAL only during a group edit."
  (if (not emacsvox-org--agenda-tag-observer)
      (apply original tag arguments)
    (let ((observe emacsvox-org--agenda-tag-observer)
          (emacsvox-org--agenda-tag-observer nil)
          (before (org-get-tags nil t)))
      (prog1 (apply original tag arguments)
        (funcall observe tag (eq (car arguments) 'off) (not (equal before (org-get-tags nil t))))))))

(advice-add 'org-toggle-tag :around #'emacsvox--advice-org-toggle-tag-around '((name . emacsvox)))

(defun emacsvox-org--agenda-tag-region (original arguments)
  "Report changes from ORIGINAL, which has its own region and prompt handling."
  (let* ((changed 0) (unchanged 0) tag remove
         (outer (bound-and-true-p emacsvox--message-presenter))
         (emacsvox--message-presenter
          (lambda (args result)
            (cond ((equal (car args) "[s]et or [r]emove? ")
                   (emacsvox-org--submit-text
                    "s to set, r to remove" '(:role confirmation-request) 'notification)
                   t)
                  (outer (funcall outer args result)))))
         (emacsvox-org--agenda-tag-observer
          (lambda (name off edited)
            (setq tag name remove off)
            (if edited (cl-incf changed) (cl-incf unchanged)))))
    (cl-labels ((total ()
                  (if tag
                      (format "%s %s %s %d task%s"
                              (if remove "Removed" "Added") tag (if remove "from" "to")
                              changed (if (= changed 1) "" "s"))
                    "0 tags changed")))
      (prog1
          (condition-case err
              (apply #'funcall-interactively original arguments)
            ((quit error)
             (emacsvox-org--agenda-resignal err (and (> changed 0) (total)))))
        (emacsvox-org--agenda-edit-total (total) changed unchanged 'tags-changed)))))

(defun emacsvox--advice-org-agenda-set-tags-around (original &rest arguments)
  "Present the tag changes and honour Org's selection independently of other edits."
  (if (not (ems-interactive-p 'org-agenda-set-tags))
      (apply original arguments)
    (let ((emacsvox-speak-messages nil)
          (emacsvox-org--agenda-source-command 'org-set-tags-command))
      (if (org-region-active-p)
          (emacsvox-org--agenda-tag-region original arguments)
        (let* ((marker (org-get-at-bol 'org-hd-marker))
               (before (emacsvox-org--agenda-source-tags marker)))
          (prog1 (apply original arguments)
            (let ((after (emacsvox-org--agenda-source-tags marker)))
              (emacsvox-org--present-agenda-task
               (emacsvox-org--agenda-tag-result before after)
               (unless (equal before after) 'tags-changed)))))))))

(advice-add 'org-agenda-set-tags :around
            #'emacsvox--advice-org-agenda-set-tags-around '((name . emacsvox)))

(defun emacsvox-org--agenda-archive-tag (command original arguments)
  "Follow Org's selection for COMMAND and report the archive tag change."
  (let ((emacsvox-org--agenda-source-command 'org-toggle-archive-tag))
    (emacsvox-org--agenda-edit
     command original arguments
     (lambda (marker) (and marker (member org-archive-tag (org-get-tags marker t)) t))
     'option-toggled
     (lambda (changed)
       (format "%d archive tag%s changed" changed (if (= changed 1) "" "s")))
     (lambda (changed _before after)
       (emacsvox-org--present-agenda-task
        (cond ((zerop changed) "Archive tag unchanged")
              (after "Archive tag added")
              (t "Archive tag removed"))
        (and (> changed 0) 'option-toggled))))))

(defun emacsvox-org--agenda-effort (marker)
  "Read the local effort at MARKER, including its source voice and masks."
  (when (and marker (marker-buffer marker))
    (org-with-point-at marker
      (when-let* ((block (org-get-property-block)))
        (goto-char (car block))
        (let ((case-fold-search t))
          (when (re-search-forward (org-re-property org-effort-property nil t) (cdr block) t)
            (emacsvox-org--agenda-source-text (match-beginning 3) (match-end 3))))))))

(defun emacsvox-org--agenda-property (command original arguments)
  "Confirm the requested effort or property name once for COMMAND."
  (let* ((effort (eq command 'org-agenda-set-effort))
         (action (if effort 'effort-changed 'property-changed))
         (emacsvox-org--agenda-source-command (if effort 'org-set-effort 'org-set-property)))
    (emacsvox-org--agenda-edit
     command original arguments
     (if effort #'emacsvox-org--agenda-effort
       (lambda (marker) (and marker (org-entry-properties marker 'standard))))
     action
     (lambda (changed)
       (format "%d %s set" changed
               (if effort (if (= changed 1) "effort" "efforts")
                 (if (= changed 1) "property" "properties"))))
     (lambda (changed _before after)
       (emacsvox-org--present-agenda-task
        (if effort (concat "Effort " after)
          (concat "Property " org-last-set-property (if (> changed 0) " set" " unchanged")))
        (and (> changed 0) action))))))

(defun emacsvox-org--agenda-planning-date (marker deadline)
  "Read the scheduled date or DEADLINE in the task at MARKER."
  (when (and marker (marker-buffer marker))
    (org-with-point-at marker
      (org-back-to-heading t)
      (forward-line 1)
      (when (and (org-at-planning-p)
                 (re-search-forward
                  (if deadline org-deadline-time-regexp org-scheduled-time-regexp)
                  (line-end-position) t))
        (emacsvox-org--agenda-source-text (match-beginning 1) (match-end 1))))))

(defun emacsvox-org--agenda-plan (command original arguments)
  "Read the date changed by COMMAND or the number changed in a selection."
  (let ((deadline (eq command 'org-agenda-deadline))
        (remove (equal (car arguments) '(4))))
    (emacsvox-org--agenda-edit
     command original arguments
     (lambda (marker) (emacsvox-org--agenda-planning-date marker deadline))
     'planning-changed
     (lambda (changed)
       (if (or deadline remove)
           (format "%d %s%s %s" changed (if deadline "deadline" "schedule")
                   (if (= changed 1) "" "s") (if remove "removed" "set"))
         (format "%d scheduled" changed)))
     (lambda (changed before after)
       (emacsvox-org--present-agenda-task
        (cond (after (concat (if deadline "Deadline " "Scheduled ") after))
              (before (if deadline "Deadline removed" "Schedule removed"))
              (t (if deadline "No deadline" "Not scheduled")))
        (and (> changed 0) 'planning-changed))))))

(cl-loop
 for (target handler) in
 '((org-agenda-schedule emacsvox-org--agenda-plan)
   (org-agenda-deadline emacsvox-org--agenda-plan)
   (org-agenda-kill emacsvox-org--agenda-delete)
   (org-agenda-toggle-archive-tag emacsvox-org--agenda-archive-tag)
   (org-agenda-set-effort emacsvox-org--agenda-property)
   (org-agenda-set-property emacsvox-org--agenda-property))
 for function = (intern (format "emacsvox--advice-%s-around" target))
 do
 (eval
  `(progn
     (defun ,function (original &rest arguments)
       "Announce an agenda edit once, after Org finishes the selection."
       (cond
        ((eq (car emacsvox-org--agenda-edit-entry) ',target)
         (funcall (cdr emacsvox-org--agenda-edit-entry) original arguments))
        ((ems-interactive-p ',target)
         (,handler ',target original arguments))
        (t (apply original arguments))))
     (advice-add ',target :around #',function '((name . emacsvox))))))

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

(cl-loop
 for (target action icon) in
 '((org-agenda-do-date-earlier planning-changed button)
   (org-agenda-do-date-later planning-changed button)
   (org-agenda-drag-line-forward agenda-entry-reordered button)
   (org-agenda-drag-line-backward agenda-entry-reordered button)
   (org-agenda-clock-in agenda-clock-changed button)
   (org-agenda-clock-out agenda-clock-changed button)
   (org-agenda-clock-cancel agenda-clock-changed button)
   (org-agenda-bulk-action agenda-bulk-action button)
   (org-agenda-ctrl-c-ctrl-c agenda-context-action button)
   (org-agenda-add-note note-changed button)
   (org-agenda-diary-entry note-changed button)
   (org-agenda-columns column-view-changed open-object)
   (org-agenda-undo agenda-undo button))
 for function = (intern (format "emacsvox--advice-%s-around" target))
 do
 (eval
  `(progn
     (defun ,function (original &rest arguments)
       "Call an interactive agenda command quietly and present its entry."
       (if (not (eq ems--interactive-fn-name ',target))
           (apply original arguments)
         (let ((prior-message (current-message))
               (emacsvox-speak-messages nil))
           (prog1
               (apply original arguments)
             (emacsvox-org--present-agenda-result
              ',action ',icon prior-message nil)))))
     (advice-add
      ',target :around #',function '((name . emacsvox))))))

(cl-loop
 for (target action icon fallback) in
 '((org-agenda-archive agenda-entry-archived save-object
                       "Agenda entry archived")
   (org-agenda-archive-default-with-confirmation
    agenda-entry-archived save-object "Agenda entry archived")
   (org-agenda-archive-default agenda-entry-archived save-object
                               "Agenda entry archived")
   (org-agenda-archive-to-archive-sibling
    agenda-entry-archived save-object "Agenda entry archived")
   (org-agenda-filter agenda-filter-changed button
                      "Agenda filter changed")
   (org-agenda-filter-by-category agenda-filter-changed button
                                  "Agenda category filter changed")
   (org-agenda-filter-by-effort agenda-filter-changed button
                                "Agenda effort filter changed")
   (org-agenda-filter-by-regexp agenda-filter-changed button
                                "Agenda regular expression filter changed")
   (org-agenda-filter-by-tag agenda-filter-changed button
                             "Agenda tag filter changed")
   (org-agenda-filter-by-top-headline agenda-filter-changed button
                                      "Agenda headline filter changed")
   (org-agenda-filter-remove-all agenda-filter-changed button
                                 "Agenda filters removed")
   (org-agenda-limit-interactively agenda-filter-changed button
                                   "Agenda limit changed")
   (org-agenda-manipulate-query-add agenda-filter-changed button
                                    "Agenda query changed")
   (org-agenda-manipulate-query-add-re agenda-filter-changed button
                                       "Agenda query changed")
   (org-agenda-manipulate-query-subtract agenda-filter-changed button
                                         "Agenda query changed")
   (org-agenda-manipulate-query-subtract-re agenda-filter-changed button
                                            "Agenda query changed")
   (org-agenda-earlier agenda-view-changed large-movement
                       "Earlier agenda view")
   (org-agenda-later agenda-view-changed large-movement
                     "Later agenda view")
   (org-agenda-goto-date agenda-view-changed large-movement
                         "Agenda date changed")
   (org-agenda-date-prompt agenda-view-changed large-movement
                           "Agenda date changed")
   (org-agenda-day-view agenda-view-changed large-movement
                        "Agenda day view")
   (org-agenda-week-view agenda-view-changed large-movement
                         "Agenda week view")
   (org-agenda-year-view agenda-view-changed large-movement
                         "Agenda year view")
   (org-agenda-view-mode-dispatch agenda-view-changed large-movement
                                  "Agenda view changed")
   (org-agenda-toggle-deadlines agenda-display-changed button
                                "Agenda deadline display changed")
   (org-agenda-toggle-diary agenda-display-changed button
                            "Agenda diary display changed")
   (org-agenda-toggle-time-grid agenda-display-changed button
                                "Agenda time grid display changed")
   (org-agenda-dim-blocked-tasks agenda-display-changed button
                                 "Agenda blocked task display changed")
   (org-agenda-entry-text-mode agenda-display-changed button
                               "Agenda entry text display changed")
   (org-agenda-follow-mode agenda-display-changed button
                           "Agenda follow mode changed")
   (org-agenda-log-mode agenda-display-changed button
                        "Agenda log mode changed")
   (org-agenda-clockreport-mode agenda-display-changed button
                                "Agenda clock report changed")
   (org-agenda-append-agenda agenda-view-changed large-movement
                             "Agenda view appended")
   (org-agenda-redo agenda-refreshed select-object
                    "Agenda refreshed")
   (org-agenda-redo-all agenda-refreshed select-object
                        "All agenda views refreshed")
   (org-agenda-set-restriction-lock-from-agenda
    agenda-restriction-changed button "Agenda restriction set")
   (org-agenda-remove-restriction-lock
    agenda-restriction-changed button "Agenda restriction removed")
   (org-agenda-convert-date agenda-inspected button
                            "Agenda date converted")
   (org-agenda-show-tags agenda-inspected button
                         "Agenda tags displayed")
   (org-agenda-show-the-flagging-note agenda-inspected button
                                      "Agenda flagging note displayed")
   (org-agenda-write agenda-saved save-object "Agenda written")
   (org-save-all-org-buffers agenda-saved save-object
                             "Org buffers saved")
   (org-mobile-pull sync-completed task-done "Org Mobile pull complete")
   (org-mobile-push sync-completed task-done "Org Mobile push complete"))
 for function = (intern (format "emacsvox--advice-%s-around" target))
 do
 (eval
  `(progn
     (defun ,function (original &rest arguments)
       "Call an interactive agenda command quietly and present its result."
       (if (not (eq ems--interactive-fn-name ',target))
           (apply original arguments)
         (let ((prior-message (current-message))
               (emacsvox-speak-messages nil))
           (prog1
               (apply original arguments)
             (emacsvox-org--present-agenda-result
              ',action ',icon prior-message t ,fallback)))))
     (advice-add
      ',target :around #',function '((name . emacsvox))))))

;;;  tables:

;;;  table minor mode:

(defun emacsvox--advice-orgtbl-mode-after (&rest _)
  "Report the new state after interactively toggling Org table mode."
  (when (ems-interactive-p 'orgtbl-mode)
    (let* ((state (if orgtbl-mode 'on 'off))
           (text (format "Turned %s org table mode." state)))
      (emacsvox-org--submit-message-feedback
       (emacsvox-org--feedback-facts
        'org-table 'state-changed 'table-mode-toggled)
       'state-change state text))))

(advice-add
 'orgtbl-mode :after #'emacsvox--advice-orgtbl-mode-after
 '((name . emacsvox)))

;;;  deleting chars:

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

(advice-add
 'org-return :after #'emacsvox--advice-org-return-after
 '((name . emacsvox)))

;;;  Keymap update:

(defun emacsvox-org-update-keys ()
  "Update keys in org mode."
  
  (cl-loop
   for k in
   '(
     ("C-e" emacsvox-keymap)
     ("C-j" org-insert-heading)
     ("M-<down>" org-metadown)
     ("M-<left>"  org-metaleft)
     ("M-<right>" org-metaright)
     ("M-<up>" org-metaup)
     ("M-RET" org-meta-return)
     ("M-S-<down>" org-shiftmetadown)
     ("M-S-<left>" org-shiftmetaleft)
     ("M-S-<right>" org-shiftmetaright)
     ("M-S-<up>" org-shiftmetaup)
     ("M-S-RET" org-insert-todo-heading)
     ("S-RET" org-table-previous-row)
     ("S-<return>" org-table-previous-row)
     ("S-<down>" org-shiftdown)
     ("S-<left>" org-shiftleft)
     ("S-<right>" org-shiftright)
     ("S-<up>" org-shiftup)
     ("S-TAB" org-shifttab))
   do
   (emacsvox-keymap-update  org-mode-map k)))

;;;  mode hook:

(defun emacsvox-org-mode-setup ()
  "Placed on org-mode-hook to do Emacsvox setup."
  
  (emacsvox-org-update-keys)
  (cl-loop
   for b in  
   '(("M-n" org-next-item)
     ("M-p" org-previous-item)
     ("C-o a" tvr-org-alphabetize)
     ("C-o e" tvr-org-enumerate)
     ("C-o i" tvr-org-itemize))
   do
   (emacsvox-keymap-update org-mode-map b))
  (define-prefix-command 'org-multi-keymap)
  (define-key org-mode-map (kbd "C-'") 'org-multi-keymap)
  (define-key org-multi-keymap "n" #'org-next-link)
  (define-key org-multi-keymap "'" #'org-open-at-point)
  (define-key org-multi-keymap ";" #'emacsvox-org-amarks-play)
  (define-key org-multi-keymap "p" #'org-previous-link)
  (define-key org-mode-map (kbd "C-,") 'emacsvox-alt-keymap)
  (define-key org-mode-map (kbd "C-c m") 'org-md-export-as-markdown)
  (define-key global-map (kbd "C-c i") 'org-insert-link)
  (define-key global-map (kbd "C-c l") 'org-store-link)
  (define-key global-map (kbd "C-c b") 'org-switchb)
  (define-key global-map  (kbd "C-c c") 'org-capture)
  (when (fboundp 'org-end-of-line)
    (define-key org-mode-map emacsvox-prefix  'emacsvox-keymap)
    (emacsvox-setup-programming-mode)
    (when tts-caps (tts-toggle-caps))
    (emacsvox-speak-load-directory-settings)))

(add-hook 'org-mode-hook #'emacsvox-org-mode-setup)

;; advice end-of-line here to call org specific action

(defun emacsvox--advice-end-of-line-after (&rest _)
  "Call org specific actions in org mode."
  (when
      (and (ems-interactive-p 'end-of-line) (eq major-mode 'org-mode)
           (fboundp 'org-end-of-line))
    (org-end-of-line)))

(advice-add
 'end-of-line :after #'emacsvox--advice-end-of-line-after
 '((name . emacsvox)))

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

(advice-add
 'org-toggle-checkbox :around
 #'emacsvox--advice-org-toggle-checkbox-around
 '((name . emacsvox)))

(defun emacsvox--advice-org-toggle-radio-button-around (original &rest arguments)
  "Report the resulting radio choice when called interactively."
  (if (not (ems-interactive-p 'org-toggle-radio-button))
      (apply original arguments)
    (let ((before (emacsvox-org--checkbox-state)) (emacsvox-speak-messages nil))
      (prog1 (apply original arguments)
        (emacsvox-org--present-checkbox before (emacsvox-org--checkbox-state) t)))))

(advice-add
 'org-toggle-radio-button :around
 #'emacsvox--advice-org-toggle-radio-button-around
 '((name . emacsvox)))

;;;  fix misc commands:

(cl-loop
 for target in
 '(
   org-beginning-of-item org-beginning-of-item-list
   org-end-of-item org-end-of-item-list)
 for function = (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(progn
     (defun ,function (&rest _)
       "Speak after interactive Org item navigation."
       (when (ems-interactive-p ',target)
         (emacsvox-org--submit-text
          (emacsvox-org--line-content)
          (emacsvox-org--feedback-facts
           'org-item 'focus-entered 'item-boundary)
          'navigation 'select-object)))
     (advice-add
      ',target :after #',function '((name . emacsvox))))))

(defun emacsvox--advice-org-beginning-of-line-after (&rest _)
  "Speak after interactive movement to the beginning of an Org line."
  (when (ems-interactive-p 'org-beginning-of-line)
    (emacsvox-org--submit-text
     (emacsvox-org--line-content)
     (emacsvox-org--feedback-facts
      'org-content 'focus-entered 'line-start)
     'navigation 'left)))

(advice-add
 'org-beginning-of-line :after
 #'emacsvox--advice-org-beginning-of-line-after
 '((name . emacsvox)))

(defun emacsvox--advice-org-end-of-line-after (&rest _)
  "Speak after interactive movement to the end of an Org line."
  (when (ems-interactive-p 'org-end-of-line)
    (emacsvox-org--submit-text
     (emacsvox-org--line-content)
     (emacsvox-org--feedback-facts
      'org-content 'focus-entered 'line-end)
     'navigation 'right)))

(advice-add
 'org-end-of-line :after #'emacsvox--advice-org-end-of-line-after
 '((name . emacsvox)))

;;;  global input wizard

(defun emacsvox-org-popup-input ()
  "Pops up an org input area."
  (interactive)
  (emacsvox-org-popup-input-buffer 'org-mode))

;;;  org capture

(defvar emacsvox-org--capture-visit nil
  "During finalization, a marker for a successful visit to the stored note.")

(defun emacsvox--advice-org-capture-goto-last-stored-around (original &rest arguments)
  "Read the last note once, together with the save result when finalizing."
  (if (not (or emacsvox-org--capture-visit
               (ems-interactive-p 'org-capture-goto-last-stored)
               (and (equal current-prefix-arg '(16)) (ems-interactive-p 'org-capture))))
      (apply original arguments)
    (let* ((outer (bound-and-true-p emacsvox--message-presenter))
           (emacsvox--message-presenter
            (lambda (args result)
              (or (equal (car args) "This is the last note stored by a capture process")
                  (and outer (funcall outer args result))))))
      (prog1 (apply original arguments)
        (if emacsvox-org--capture-visit
            (set-marker emacsvox-org--capture-visit (point))
          (emacsvox-org--submit-text
           (emacsvox-org--line-content)
           (emacsvox-org--feedback-facts 'org-capture 'focus-entered 'capture-target)
           'navigation 'large-movement))))))

(advice-add
 'org-capture-goto-last-stored :around
 #'emacsvox--advice-org-capture-goto-last-stored-around
 '((name . emacsvox)))

(defun emacsvox--advice-org-capture-goto-target-after (&rest _)
  "Cue and speak after visiting an Org capture target."
  (emacsvox-org--submit-text
   (emacsvox-org--line-content)
   (emacsvox-org--feedback-facts
    'org-capture 'focus-entered 'capture-target)
   'navigation 'large-movement))

(advice-add
 'org-capture-goto-target :after
 #'emacsvox--advice-org-capture-goto-target-after
 '((name . emacsvox)))

(declare-function org-capture-get "org-capture" (property &optional local))

(defun emacsvox--advice-org-capture-finalize-around (original &rest arguments)
  "Report a stored note and any successful jump to it in one submission."
  (let* ((base (buffer-base-buffer))
         (no-save (org-capture-get :no-save 'local))
         (emacsvox-org--capture-visit (make-marker))
         (outer (bound-and-true-p emacsvox--message-presenter))
         (stored
          (let ((emacsvox--message-presenter
                 (lambda (args result)
                   (or (and (eq (current-buffer) base)
                            (equal (car args) "Saving file %s...")
                            (equal (cadr args) buffer-file-name))
                       (and outer (funcall outer args result))))))
            (apply original arguments))))
    (when (and stored (not org-note-abort))
      ;; Org saves a newly opened target before closing it even with :no-save.
      (let* ((pending (and no-save (buffer-live-p base) (buffer-modified-p base)))
             (visited (and (eq (current-buffer) (marker-buffer emacsvox-org--capture-visit))
                           (= (point) emacsvox-org--capture-visit)))
             (facts (list :role 'org-capture
                          :events (if visited '(object-changed focus-entered) '(object-changed))
                          :org-action (if pending 'note-changed 'capture-saved))))
        (emacsvox-org--submit-text
         (string-join (delq nil (list (and pending "Captured in buffer")
                                     (and visited (emacsvox-org--line-content)))) ", ")
         facts 'notification (if pending 'task-done 'save-object))))
    stored))

(advice-add
 'org-capture-finalize :around
 #'emacsvox--advice-org-capture-finalize-around
 '((name . emacsvox)))

(defun emacsvox--advice-org-capture-kill-after (&rest _)
  "Cue after cancelling an Org capture."
  (emacsvox-org--submit-actions
   (emacsvox-org--feedback-facts
    'org-capture 'state-changed 'capture-cancelled)
   'notification 'close-object))

(advice-add
 'org-capture-kill :after
 #'emacsvox--advice-org-capture-kill-after
 '((name . emacsvox)))

(defun emacsvox-org-table-speak-current-element ()
  "Speak the current Org table cell."
  (interactive)
  (emacsvox-org--submit-table-text (emacsvox-org--table-field-text) 'cell))

(defun emacsvox-org--table-header (row column face)
  "Return a nonempty title at ROW and COLUMN with FACE, or nil."
  (when-let* ((title (org-table-get row column))
              ((not (string-blank-p title))))
    (propertize (string-trim title) 'face face)))

(defun emacsvox-org-table-speak-column-header ()
  "Speak the current Org table column header."
  (interactive)
  (emacsvox-org--submit-table-text
   (emacsvox-org--table-header 1 nil 'bold)
   'column-header))

(defun emacsvox-org-table-speak-row-header ()
  "Speak the current Org table row header."
  (interactive)
  (emacsvox-org--submit-table-text
   (emacsvox-org--table-header nil 1 'italic)
   'row-header))

(defun emacsvox-org-table-speak-coordinates ()
  "Speak the current Org table coordinates."
  (interactive)
  (emacsvox-org--submit-table-text
   (format "row %d, column %d"
           (org-table-current-line)
           (org-table-current-column))
   'coordinates))

(defun emacsvox-org--table-with-headers (row column)
  "Read the current field with distinct ROW and COLUMN headers when requested."
  ;; Compare coordinates.  Two different cells can contain the same word.
  (let ((row-header (when (and row (> (org-table-current-column) 1))
                      (emacsvox-org--table-header nil 1 'italic)))
        (column-header (when (and column (> (org-table-current-line) 1))
                         (emacsvox-org--table-header 1 nil 'bold))))
    (emacsvox-org--submit-table-text
     (string-join (delq nil (list row-header column-header (emacsvox-org--table-field-text))) " ")
     (cond ((and row-header column-header) 'cell-with-both-headers)
           (row-header 'cell-with-row-header)
           (column-header 'cell-with-column-header)
           (t 'cell)))))

(defun emacsvox-org-table-speak-both-headers-and-element ()
  "Speak both headers and the current Org table cell."
  (interactive)
  (emacsvox-org--table-with-headers t t))

(defun emacsvox-org-table-speak-row-header-and-element ()
  "Speak the row header and current Org table cell."
  (interactive)
  (emacsvox-org--table-with-headers t nil))

(defun emacsvox-org-table-speak-column-header-and-element ()
  "Speak the column header and current Org table cell."
  (interactive)
  (emacsvox-org--table-with-headers nil t))

(cl-loop
 for target in
 '(org-table-next-field org-table-previous-field org-table-next-row)
 for function = (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(progn
     (defun ,function (&rest _)
       "Speak the current Org table cell after movement."
       (emacsvox-org--present-table-after-movement))
     (advice-add
      ',target :after #',function '((name . emacsvox))))))

;;;  Additional table function:

(unless (fboundp 'org-table-previous-row)
  (defun org-table-previous-row ()
    "Go to the previous data row in the same column of the current table.
Before doing so, re-align the table if necessary."
    (interactive)
    (org-table-maybe-eval-formula)
    (org-table-maybe-recalculate-line)
    (when (and org-table-automatic-realign org-table-may-need-update)
      (org-table-align))
    (let ((column (org-table-current-column)))
      ;; Check the destination before leaving the original field.  An
      ;; unaligned table can have a shorter row above the current one.
      (goto-char
       (save-excursion
         (org-table-goto-line (1- (org-table-current-line)))
         (org-table-goto-column column)
         (org-table-check-inside-data-field)
         (point))))))

(defun emacsvox--advice-org-table-previous-row-around (move &rest arguments)
  "Report the upper edge in place or read the field reached by MOVE."
  (org-table-check-inside-data-field)
  (if (= (org-table-current-line) 1)
      (emacsvox-org--submit-message-feedback
       (emacsvox-org--table-facts 'cell 'table-navigation 'operation-failed)
       'navigation nil "First row")
    (prog1 (apply move arguments)
      (emacsvox-org--present-table-after-movement))))

(advice-add 'org-table-previous-row :around
            #'emacsvox--advice-org-table-previous-row-around
            '((name . emacsvox)))

;;;  Capture

(defcustom emacsvox-org-hotlist  (expand-file-name
                                  "~/.org/hotlist.org")
  "Emacsvox org hotlist location."
  :type 'file
  :group 'emacsvox-org)

;;;###autoload
(defun emacsvox-org-capture-link (&optional open)
  "Capture hyperlink to current context.
To use this command, first do `customize-variable'
`org-capture-template' and assign letter `h' to a template that
creates the hyperlink on capture.  Optional interactive prefix
arg just opens the file"
  (interactive "P")
  (require 'org)
  (require 'ol-eww)
  (cond
   (open (funcall-interactively #'find-file  emacsvox-org-hotlist))
   (t
    (org-store-link nil)
    (org-capture nil "h"))))

(declare-function emacsvox-eww-current-title "emacsvox-eww" nil)

;;;  Speech-enable export prompt:

(defun emacsvox--advice-org-export--dispatch-action-before
    (_prompt _allowed-keys entries _options first-key _expertp)
  "Present the export choices selected by FIRST-KEY from ENTRIES."
  (let ((choices
         (if first-key
             (cl-caddr (assoc first-key entries))
           entries)))
    (emacsvox-org--submit-text
     (mapconcat
      (lambda (entry)
        (format "%c: %s" (cl-first entry) (cl-second entry)))
      choices "\n")
     (emacsvox-org--feedback-facts
      'org-export 'focus-entered 'export-menu-opened)
     'inspection)))

(advice-add
 'org-export--dispatch-action :before
 #'emacsvox--advice-org-export--dispatch-action-before
 '((name . emacsvox)))

;;;  Preview HTML With EWW:

(defun emacsvox-org--present-eww-preview ()
  "Present the current Org HTML preview and remove this one-shot callback."
  (remove-hook
   'emacsvox-eww-post-hook
   #'emacsvox-org--present-eww-preview)
  (emacsvox-org--submit-text
   (emacsvox-aural-source-substring (point-min) (point-max))
   (emacsvox-org--feedback-facts
    'org-export 'focus-entered 'preview-changed)
   'navigation))

(defun emacsvox-org-eww-file (file _link)
  "Preview exported HTML FILE in EWW with one native presentation."
  (add-hook
   'emacsvox-eww-post-hook
   #'emacsvox-org--present-eww-preview)
  (condition-case error-data
      (funcall-interactively #'eww-open-file file)
    (error
     (remove-hook
      'emacsvox-eww-post-hook
      #'emacsvox-org--present-eww-preview)
     (signal (car error-data) (cdr error-data)))))

;;;  Edit Special Advice:

(cl-loop
 for target in
 '(org-edit-src-exit org-edit-src-abort)
 for function = (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(progn
     (defun ,function (&rest _)
       "Cue and speak after interactively closing an Org edit buffer."
       (when (ems-interactive-p ',target)
         (emacsvox-org--submit-text
          (emacsvox-org--line-content)
          (emacsvox-org--feedback-facts
           'org-edit-buffer 'state-changed 'edit-closed)
          'state-change 'close-object)))
     (advice-add
      ',target :after #',function '((name . emacsvox))))))

(cl-loop
 for target in
 '(org-edit-src-code org-edit-special org-switchb)
 for function = (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(progn
     (defun ,function (&rest _)
       "Cue and speak after interactively opening an Org edit buffer."
       (when (ems-interactive-p ',target)
         (emacsvox-org--submit-text
          (emacsvox-org--buffer-summary)
          (emacsvox-org--feedback-facts
           'org-edit-buffer 'state-changed 'edit-opened)
          'state-change 'open-object)))
     (advice-add
      ',target :after #',function '((name . emacsvox))))))

;;;  Babel source blocks:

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

(cl-loop
 for (target aggregate) in
 '((org-babel-execute-src-block nil)
   (org-babel-execute-maybe nil)
   (org-babel-execute-buffer t)
   (org-babel-execute-subtree t))
 for function = (intern (format "emacsvox--advice-%s-around" target))
 do
 (eval
  `(progn
     (defun ,function (original &rest arguments)
       "Execute interactive Org Babel code quietly and present its result."
       (if (not (eq ems--interactive-fn-name ',target))
           (apply original arguments)
         (let ((prior-message (current-message))
               (emacsvox-speak-messages nil))
           (prog1
               (apply original arguments)
             (emacsvox-org--present-babel-result
              prior-message ,aggregate)))))
     (advice-add
      ',target :around #',function '((name . emacsvox))))))

(cl-loop
 for (target role action icon) in
 '((org-babel-next-src-block org-source-block
                             source-block-navigation select-object)
   (org-babel-previous-src-block org-source-block
                                 source-block-navigation select-object)
   (org-babel-goto-named-src-block org-source-block
                                   source-block-navigation large-movement)
   (org-babel-goto-src-block-head org-source-block
                                  source-block-navigation select-object)
   (org-babel-goto-named-result org-babel-result
                                source-result-navigation large-movement)
   (org-babel-open-src-block-result org-babel-result
                                    source-result-navigation open-object))
 for function = (intern (format "emacsvox--advice-%s-around" target))
 do
 (eval
  `(progn
     (defun ,function (original &rest arguments)
       "Navigate interactively among Org Babel sources or results."
       (if (not (eq ems--interactive-fn-name ',target))
           (apply original arguments)
         (let ((emacsvox-speak-messages nil))
           (prog1
               (apply original arguments)
             (emacsvox-org--submit-text
              (if (eobp)
                  (emacsvox-org--buffer-summary)
                (emacsvox-org--line-content))
              (emacsvox-org--feedback-facts
               ',role 'focus-entered ',action)
              'navigation ',icon)))))
     (advice-add
      ',target :around #',function '((name . emacsvox))))))

(cl-loop
 for target in
 '(org-babel-load-in-session org-babel-switch-to-session
   org-babel-switch-to-session-with-code
   org-babel-do-key-sequence-in-edit-buffer)
 for function = (intern (format "emacsvox--advice-%s-around" target))
 do
 (eval
  `(progn
     (defun ,function (original &rest arguments)
       "Open an interactive Org Babel edit or session buffer quietly."
       (if (not (eq ems--interactive-fn-name ',target))
           (apply original arguments)
         (let ((emacsvox-speak-messages nil))
           (prog1
               (apply original arguments)
             (emacsvox-org--submit-text
              (emacsvox-org--buffer-summary)
              (emacsvox-org--feedback-facts
               'org-source-block 'focus-entered 'source-session-opened)
              'navigation 'open-object)))))
     (advice-add
      ',target :around #',function '((name . emacsvox))))))

(cl-loop
 for target in
 '(org-babel-tangle org-babel-tangle-file)
 for function = (intern (format "emacsvox--advice-%s-around" target))
 do
 (eval
  `(progn
     (defun ,function (original &rest arguments)
       "Tangle interactive Org Babel code quietly and present its output."
       (if (not (eq ems--interactive-fn-name ',target))
           (apply original arguments)
         (let ((prior-message (current-message))
               (emacsvox-speak-messages nil))
           (prog1
               (apply original arguments)
             (emacsvox-org--submit-text
              (or
               (emacsvox-org--new-current-message prior-message)
               "Source blocks tangled")
              (emacsvox-org--feedback-facts
               'org-source-block 'object-changed 'source-tangled)
              'notification 'save-object)))))
     (advice-add
      ',target :around #',function '((name . emacsvox))))))

(cl-loop
 for (target action icon) in
 '((org-babel-remove-result-one-or-many
    source-results-removed delete-object)
   (org-babel-demarcate-block source-block-changed button)
   (org-babel-insert-header-arg source-block-changed button)
   (org-babel-mark-block source-block-marked mark-object))
 for function = (intern (format "emacsvox--advice-%s-around" target))
 do
 (eval
  `(progn
     (defun ,function (original &rest arguments)
       "Alter an interactive Org Babel block quietly and present its source."
       (if (not (eq ems--interactive-fn-name ',target))
           (apply original arguments)
         (let ((emacsvox-speak-messages nil))
           (prog1
               (apply original arguments)
             (emacsvox-org--submit-text
              (if (eobp) "Source block changed" (emacsvox-org--line-content))
              (emacsvox-org--feedback-facts
               'org-source-block 'state-changed ',action)
              'state-change ',icon)))))
     (advice-add
      ',target :around #',function '((name . emacsvox))))))

(cl-loop
 for (target fallback) in
 '((org-babel-view-src-block-info "Source block information")
   (org-babel-expand-src-block "Source block expanded")
   (org-babel-check-src-block "Source block checked")
   (org-babel-sha1-hash "Source block hash calculated"))
 for function = (intern (format "emacsvox--advice-%s-around" target))
 do
 (eval
  `(progn
     (defun ,function (original &rest arguments)
       "Inspect an interactive Org Babel block with native feedback."
       (if (not (eq ems--interactive-fn-name ',target))
           (apply original arguments)
         (let ((prior-message (current-message))
               (emacsvox-speak-messages nil))
           (prog1
               (apply original arguments)
             (emacsvox-org--submit-text
              (or
               (emacsvox-org--new-current-message prior-message)
               ,fallback)
              (emacsvox-org--feedback-facts
               'org-source-block 'focus-entered 'source-inspected)
              'inspection)))))
     (advice-add
      ',target :around #',function '((name . emacsvox))))))

;;;  Fillers:

(defun emacsvox--advice-org-fill-paragraph-after (&rest _)
  "Report an interactively filled Org paragraph."
  (when (ems-interactive-p 'org-fill-paragraph)
    (emacsvox-org--submit-message-feedback
     (emacsvox-org--feedback-facts
      'org-paragraph 'object-changed 'paragraph-filled)
     'edit 'fill-object "Filled current paragraph")))

(advice-add
 'org-fill-paragraph :after
 #'emacsvox--advice-org-fill-paragraph-after
 '((name . emacsvox)))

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

(defun emacsvox-org--present-todo (changed already repeat)
  "Read a single task's state, including Org's ALREADY or REPEAT notice.
Only use the change cue when CHANGED is non-nil."
  (save-excursion
    (org-back-to-heading t)
    (let ((state (or (org-get-todo-state) "State unset")))
      (cond
       ((not changed)
        (emacsvox-org--submit-text
         (or (and emacsvox-speak-messages already) state)
         (emacsvox-org-heading-facts) 'inspection))
       ((and repeat emacsvox-speak-messages)
        ;; Keep the heading voice on the keyword and the date's own faces
        ;; on the planning information, in one uninterrupted submission.
        (emacsvox-org--submit-message-feedback
         (emacsvox-org--feedback-facts 'org-content 'state-changed 'todo-changed)
         'state-change 'button
         (concat (propertize state emacsvox-aural-facts-property
                             (emacsvox-org-heading-facts 'state-changed 'todo-changed))
                 ", " repeat)))
       (t
        (emacsvox-org--submit-message-feedback
         (emacsvox-org-heading-facts 'state-changed 'todo-changed)
         'state-change 'button state))))))

(defun emacsvox--advice-org-todo-around (original &rest arguments)
  "Report the final task states once for the interactive TODO command."
  (if (not (ems-interactive-p 'org-todo))
      (apply original arguments)
    (let* ((group (and org-loop-over-headlines-in-active-region (org-region-active-p)))
           (source (current-buffer))
           (seen (make-hash-table :test #'eql))
           (unchanged 0) states already repeat
           ;; Org chooses the headings to process.  A repeating task can
           ;; reach DONE and return to TODO in two calls for the same heading.
           (org-trigger-hook
            (cons (lambda (change)
                    (when (and (eq (current-buffer) source)
                               (eq (plist-get change :type) 'todo-state-change))
                      (let ((pos (marker-position (plist-get change :position))))
                        (unless (gethash pos seen)
                          (puthash pos t seen)
                          (if (equal (plist-get change :from) (plist-get change :to))
                              (cl-incf unchanged)
                            (push (emacsvox-org--todo-label) states))))))
                  org-trigger-hook))
           (outer (bound-and-true-p emacsvox--message-presenter))
           (emacsvox--message-presenter
            (lambda (args result)
              (cond
               ((equal (car args) "TODO state was already %s")
                (setq already (apply #'format args)))
               ((equal (car args) "TODO state changed to %s") t)
               ((and (stringp (car args)) (eq (car args) org-log-post-message)
                     (string-prefix-p "Entry repeats: " (car args)))
                (setq repeat (string-trim-right (car args))))
               ;; Blocked headings in a selection never run the trigger hook.
               ((and group
                     (equal (car args) "TODO state change from %s to %s blocked (by %s)"))
                (cl-incf unchanged))
               (outer (funcall outer args result))))))
      ;; Org signals a blocked single task only for an interactive call.
      ;; Its own recursive calls over a region must remain noninteractive.
      (prog1 (apply #'funcall-interactively original arguments)
        (setq emacsvox-org--context-feedback-pending nil)
        (cond
         (emacsvox-org--agenda-todo-result
          (funcall emacsvox-org--agenda-todo-result states repeat))
         (group (emacsvox-org--present-todo-totals states unchanged))
         (t (emacsvox-org--present-todo states already repeat)))))))

(advice-add
 'org-todo :around #'emacsvox--advice-org-todo-around
 '((name . emacsvox)))

;;;  Metadata and context-sensitive state:

(defun emacsvox-org--present-document-state (action icon)
  "Present the current Org line after ACTION, with compatibility ICON."
  (if (org-at-table-p 'any)
      (emacsvox-org--present-table-change action icon)
    (emacsvox-org-speak-line-semantically
     'state-change 'state-changed action icon)))

(defun emacsvox-org--priority-score (original arguments)
  "Read the score Org shows when calling ORIGINAL with ARGUMENTS."
  (let* (score
         (outer (bound-and-true-p emacsvox--message-presenter))
         (emacsvox--message-presenter
          (lambda (args result)
            (if (equal (car args) "Priority is %d")
                (setq score (apply #'format args))
              (and outer (funcall outer args result))))))
    (prog1 (apply original arguments)
      (when score
        (emacsvox-org--submit-text
         score (if (derived-mode-p 'org-agenda-mode)
                   '(:role org-agenda-entry)
                 (or (emacsvox-org-heading-facts) '(:role org-content)))
         'inspection)))))

(defun emacsvox-org--task-priority ()
  "Return the task's explicit priority in its configured face."
  (let ((entry (if (derived-mode-p 'org-agenda-mode)
                   (org-get-at-bol 'org-hd-marker) (point-marker))))
    (when (and entry (marker-buffer entry))
      (org-with-point-at entry
        (unless (org-before-first-heading-p)
          (org-back-to-heading t)
          (when (looking-at org-priority-regexp)
            (let ((value (match-string-no-properties 2)))
              (propertize value 'face (org-get-priority-face (org-priority-to-value value))))))))))

(defun emacsvox-org--change-priority (original arguments)
  "Report the priority after calling ORIGINAL with ARGUMENTS."
  (let ((before (emacsvox-org--task-priority))
        (emacsvox-speak-messages nil))
    (prog1 (apply original arguments)
      (let* ((after (emacsvox-org--task-priority))
             (changed (not (equal before after))))
        (cond
         ((derived-mode-p 'org-agenda-mode)
          (emacsvox-org--present-agenda-task
           (concat "Priority " (or after "removed")) (and changed 'priority-changed)))
         (changed (emacsvox-org--present-document-state 'priority-changed 'button))
         (t (emacsvox-org-speak-line-semantically 'inspection nil)))))))

(cl-loop
 for target in '(org-priority org-agenda-priority org-agenda-priority-up
                 org-agenda-priority-down org-priority-show org-show-priority)
 for function = (intern (format "emacsvox--advice-%s-around" target))
 do
 (eval
  `(progn
     (defun ,function (original &rest arguments)
       "Distinguish showing a priority score from editing a priority."
       (cond
        ((not (ems-interactive-p ',target)) (apply original arguments))
        ((or (memq ',target '(org-priority-show org-show-priority))
             (equal (car arguments) '(4)))
         (emacsvox-org--priority-score original arguments))
        (t (emacsvox-org--change-priority original arguments))))
     (advice-add ',target :around #',function '((name . emacsvox))))))

(cl-loop
 for (target action icon) in
 '((org-set-tags-command tags-changed button)
   (org-schedule planning-changed button)
   (org-deadline planning-changed button)
   (org-set-effort effort-changed button)
   (org-inc-effort effort-changed button)
   (org-set-property property-changed button)
   (org-set-property-and-value property-changed button)
   (org-toggle-ordered-property property-changed button)
   (org-update-statistics-cookies statistics-updated button)
   (org-toggle-fixed-width display-changed button)
   (org-toggle-pretty-entities display-changed button)
   (org-toggle-timestamp-overlays display-changed button)
   (org-insert-heading-respect-content heading-edited open-object)
   (org-insert-todo-heading-respect-content heading-edited open-object)
   (org-ctrl-c-ret heading-edited open-object)
   (org-ctrl-c-star context-action button)
   (org-ctrl-c-minus context-action button)
   (org-list-make-subtree subtree-changed button)
   (org-clone-subtree-with-time-shift subtree-changed yank-object)
   (org-transpose-element subtree-changed button)
   (org-sort subtree-changed button)
   (org-date-from-calendar timestamp-changed select-object)
   (org-timestamp timestamp-changed select-object)
   (org-timestamp-inactive timestamp-changed select-object)
   (org-shiftleft context-action button)
   (org-shiftright context-action button)
   (org-shiftup context-action button)
   (org-shiftdown context-action button)
   (org-shiftcontrolleft context-action button)
   (org-shiftcontrolright context-action button)
   (org-shiftcontrolup context-action button)
   (org-shiftcontroldown context-action button)
   (org-toggle-tags-groups tags-changed button)
   (org-dblock-update context-action button)
   (org-dynamic-block-insert-dblock context-action open-object)
   (org-insert-drawer property-changed open-object)
   (org-emphasize context-action button)
   (org-comment-dwim option-toggled button)
   (org-kill-note-or-show-branches context-action button)
   (org-return-and-maybe-indent line-inserted select-object)
   (org-open-line line-inserted select-object)
   (org-add-note note-changed button)
   (org-paste-special special-edit yank-object)
   (org-increase-number-at-point special-edit button)
   (org-decrease-number-at-point special-edit button)
   (org-footnote-action special-edit button)
   (org-latex-preview preview-changed button)
   (org-narrow-to-block narrowed button)
   (org-narrow-to-element narrowed button))
 for function = (intern (format "emacsvox--advice-%s-around" target))
 do
 (eval
  `(progn
     (defun ,function (original &rest arguments)
       "Call an interactive Org state command quietly and present its result."
       (if (or (eq emacsvox-org--agenda-source-command ',target)
               (not (eq ems--interactive-fn-name ',target)))
           (apply original arguments)
         (let ((emacsvox-speak-messages nil)
               (emacsvox-org--context-feedback-pending t))
           (prog1 (apply original arguments)
             ;; Shift arrows delegate to TODO, bullet and item commands.
             (when emacsvox-org--context-feedback-pending
               (emacsvox-org--present-document-state ',action ',icon))))))
     (advice-add
      ',target :around #',function '((name . emacsvox))))))

(cl-loop
 for (target role action icon fallback) in
 '((org-agenda-file-to-front org-content agenda-file-changed button
                             "Agenda file moved to the front")
   (org-agenda-set-restriction-lock org-content
                                    agenda-restriction-changed button
                                    "Agenda restriction set")
   (org-columns org-content column-view-changed open-object
                "Org column view changed")
   (org-copy-visible org-content special-edit mark-object
                     "Visible Org text copied")
   (org-evaluate-time-range org-content time-range-evaluated button
                            "Org time range evaluated")
   (org-remove-file org-content agenda-file-changed delete-object
                    "File removed from the agenda")
   (org-babel-lob-ingest org-source-block source-block-changed save-object
                         "Babel library ingested"))
 for function = (intern (format "emacsvox--advice-%s-around" target))
 do
 (eval
  `(progn
     (defun ,function (original &rest arguments)
       "Call an interactive miscellaneous Org command with owned feedback."
       (if (not (eq ems--interactive-fn-name ',target))
           (apply original arguments)
         (let ((prior-message (current-message))
               (emacsvox-speak-messages nil))
           (prog1
               (apply original arguments)
             (emacsvox-org--present-message-result
              ',role 'state-changed ',action prior-message ,fallback
              'state-change ',icon)))))
     (advice-add
      ',target :around #',function '((name . emacsvox))))))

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

(advice-add
 'org-cycle-agenda-files :around
 #'emacsvox--advice-org-cycle-agenda-files-around
 '((name . emacsvox)))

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
           (emacsvox-speak-messages nil))
      (prog1 (apply original arguments)
        (let ((state (and before (emacsvox-org--checkbox-state))))
          (cond
           ((eq finish 'org-table-finish-edit-field)
            (emacsvox-org--present-table-change 'table-editor-closed 'close-object))
           (siblings (emacsvox-org--present-checkbox-group siblings))
           ((and state
                 (or (not (eq before state))
                     (and (eq state 'partial) (equal (car arguments) '(16))
                          (org-element-type-p (org-element-context) '(item paragraph)))))
            (emacsvox-org--present-checkbox before state radio))
           (t (emacsvox-org--present-document-state 'context-action 'button))))))))

(advice-add
 'org-ctrl-c-ctrl-c :around
 #'emacsvox--advice-org-ctrl-c-ctrl-c-around
 '((name . emacsvox)))

;;;  Links and refiling:

(defun emacsvox--advice-org-open-at-point-around
    (original &rest arguments)
  "Open an Org link with destination content and one transition cue.

When the link changes buffers, the destination integration owns its content
while Org owns the single `open-object' cue confirming the transition."
  (if (not (eq ems--interactive-fn-name 'org-open-at-point))
      (apply original arguments)
    (let ((source-buffer (current-buffer))
          (source-point (point))
          (prior-message (current-message))
          (emacsvox-speak-messages nil))
      (prog1
          (apply original arguments)
        (let ((facts
               (emacsvox-org--feedback-facts
                'org-link 'focus-entered 'link-opened)))
          (if (not (eq source-buffer (current-buffer)))
              (emacsvox-org--submit-actions
               facts 'navigation 'open-object)
            (let ((message
                   (emacsvox-org--new-current-message prior-message)))
              (cond
               ((/= source-point (point))
                (emacsvox-org--submit-text
                 (emacsvox-org--line-content)
                 facts 'navigation 'large-movement))
               (message
                (emacsvox-org--submit-text
                 message facts 'notification 'open-object))))))))))

(advice-add
 'org-open-at-point :around
 #'emacsvox--advice-org-open-at-point-around
 '((name . emacsvox)))

(cl-loop
 for target in
 '(org-insert-link org-insert-last-stored-link
   org-insert-all-links org-cite-insert)
 for function = (intern (format "emacsvox--advice-%s-around" target))
 do
 (eval
  `(progn
     (defun ,function (original &rest arguments)
       "Insert an interactive Org link quietly and present its containing line."
       (if (not (eq ems--interactive-fn-name ',target))
           (apply original arguments)
         (let ((emacsvox-speak-messages nil))
           (prog1
               ;; Org uses the interactive call to request a description.
               (apply #'funcall-interactively original arguments)
             (emacsvox-org--submit-text
              (emacsvox-org--line-content)
              (emacsvox-org--feedback-facts
               'org-link 'object-changed 'link-inserted)
              'edit 'mark-object)))))
     (advice-add
      ',target :around #',function '((name . emacsvox))))))

(defun emacsvox--advice-org-store-link-around
    (original &rest arguments)
  "Store an interactive Org link quietly and present its description."
  (if (not (eq ems--interactive-fn-name 'org-store-link))
      (apply original arguments)
    (let ((prior-message (current-message))
          (emacsvox-speak-messages nil))
      (prog1
          (apply original arguments)
        (emacsvox-org--present-message-result
         'org-link 'state-changed 'link-stored prior-message
         "Org link stored" 'state-change 'mark-object)))))

(advice-add
 'org-store-link :around #'emacsvox--advice-org-store-link-around
 '((name . emacsvox)))

(cl-loop
 for target in
 '(org-link-preview org-link-preview-refresh)
 for function = (intern (format "emacsvox--advice-%s-around" target))
 do
 (eval
  `(progn
     (defun ,function (original &rest arguments)
       "Preview an interactive Org link quietly and present its state."
       (if (not (eq ems--interactive-fn-name ',target))
           (apply original arguments)
         (let ((prior-message (current-message))
               (emacsvox-speak-messages nil))
           (prog1
               (apply original arguments)
             (emacsvox-org--present-message-result
              'org-link 'state-changed 'link-previewed prior-message
              "Org link preview changed" 'state-change 'button)))))
     (advice-add
      ',target :around #',function '((name . emacsvox))))))

(defvar org-after-refile-insert-hook)
(defvar org-refile-keep)

(defun emacsvox-org--refile-location (marker source)
  "Read the parent of the entry at MARKER, naming a new file outside SOURCE."
  (with-current-buffer (marker-buffer marker)
    (save-excursion
      (save-restriction
        (widen)
        (goto-char marker)
        (let ((parent (and (org-up-heading-safe) (emacsvox-org--line-content)))
              (file (emacsvox-aural--spoken-buffer-name)))
          (cond
           ((or (not parent) (string-blank-p parent)) file)
           ((eq source (current-buffer)) parent)
           (t (concat parent " in " file))))))))

(defun emacsvox-org--present-refile-visit ()
  "Read the displayed destination even when Org has restored the agenda."
  (let ((position (window-point)))
    (with-current-buffer (window-buffer)
      (save-excursion
        (goto-char position)
        (emacsvox-org--submit-text
         (emacsvox-org--line-content)
         (or (and (derived-mode-p 'org-mode)
                  (emacsvox-org-heading-facts 'focus-entered 'refile-target))
             (emacsvox-org--feedback-facts 'org-content 'focus-entered 'refile-target))
         'navigation 'large-movement)))))

(defun emacsvox--advice-org-refile-goto-last-stored-around (original &rest arguments)
  "Read the last refile destination when visited directly."
  (if (not (ems-interactive-p 'org-refile-goto-last-stored))
      (apply original arguments)
    (let ((emacsvox-speak-messages nil))
      (prog1 (apply original arguments)
        (emacsvox-org--present-refile-visit)))))

(advice-add 'org-refile-goto-last-stored :around
            #'emacsvox--advice-org-refile-goto-last-stored-around
            '((name . emacsvox)))

(declare-function org-agenda-error "org-agenda" ())

(defun emacsvox-org--refile (original arguments agenda)
  "Call ORIGINAL with ARGUMENTS and distinguish visits, copies and moves.
AGENDA is non-nil for a command issued from the agenda."
  (let* ((prefix (car arguments))
         (origin (window-buffer))
         (start (window-point))
         (source (if agenda
                     (when-let* ((entry (org-get-at-bol 'org-hd-marker)))
                       (marker-buffer entry))
                   (current-buffer)))
         inserted copy
         ;; A numeric prefix can visit or move depending on the running
         ;; clock.  An agenda refresh replaces the result in the echo area.
         (org-after-refile-insert-hook
          (cons (lambda () (setq inserted (point-marker) copy org-refile-keep))
                (bound-and-true-p org-after-refile-insert-hook)))
         (emacsvox-speak-messages nil))
    (prog1
        (if (and agenda (equal prefix '(4)))
            ;; Agenda removes entries and restores the file's former point
            ;; even for a visit.  Let Org visit from the unchanged agenda.
            (let ((mark-active nil))
              (unless (buffer-live-p source) (org-agenda-error))
              (org-refile prefix source (nth 1 arguments)))
          (apply original arguments))
      (cond
       ((member prefix '(0 (64)))
        (emacsvox-org--submit-text
         "Refile cache has been cleared"
         (emacsvox-org--feedback-facts 'org-content nil 'refile-cache-cleared)
         'notification))
       (inserted
        (emacsvox-org--submit-text
         (concat (if copy "Copied to " "Refiled to ")
                 (emacsvox-org--refile-location inserted source))
         (emacsvox-org--feedback-facts
          (if agenda 'org-agenda-entry 'org-content) 'object-changed
          (cond (copy 'refile-copied) (agenda 'agenda-entry-refiled) (t 'refile-completed)))
         'state-change 'yank-object))
       ((or (member prefix '((4) (16)))
            (and prefix (or (not (eq origin (window-buffer))) (/= start (window-point)))))
        (emacsvox-org--present-refile-visit))))))

(cl-loop
 for target in '(org-refile org-refile-copy org-refile-reverse org-agenda-refile)
 for function = (intern (format "emacsvox--advice-%s-around" target))
 do
 (eval
  `(progn
     (defun ,function (original &rest arguments)
       "Present the outcome of an interactive refile command."
       (if (ems-interactive-p ',target)
           (emacsvox-org--refile original arguments ,(eq target 'org-agenda-refile))
         (apply original arguments)))
     (advice-add ',target :around #',function '((name . emacsvox))))))

(cl-loop
 for target in
 '(org-archive-subtree org-archive-subtree-default
   org-archive-to-archive-sibling)
 for function = (intern (format "emacsvox--advice-%s-around" target))
 do
 (eval
  `(progn
     (defun ,function (original &rest arguments)
       "Archive an interactive Org subtree quietly and present completion."
       (if (not (eq ems--interactive-fn-name ',target))
           (apply original arguments)
         (let ((prior-message (current-message))
               (emacsvox-speak-messages nil))
           (prog1
               (apply original arguments)
             (emacsvox-org--present-message-result
              'org-content 'object-changed 'subtree-archived prior-message
              "Org subtree archived" 'state-change 'save-object)))))
     (advice-add
      ',target :around #',function '((name . emacsvox))))))

;;;  Table editing and inspection:

(cl-loop
 for (target action icon) in
 '((org-table-delete-column table-changed delete-object)
   (org-table-move-column table-changed button)
   (org-table-move-column-left table-changed button)
   (org-table-move-column-right table-changed button)
   (org-table-insert-column table-changed open-object)
   (org-table-kill-row table-changed delete-object)
   (org-table-insert-row table-changed open-object)
   (org-table-move-row table-changed button)
   (org-table-move-row-up table-changed button)
   (org-table-move-row-down table-changed button)
   (org-table-paste-rectangle table-changed yank-object)
   (org-table-wrap-region table-changed fill-object)
   (org-table-insert-hline table-changed open-object)
   (org-table-copy-down table-changed yank-object)
   (org-table-blank-field table-changed delete-object)
   (org-table-eval-formula table-formula-evaluated button)
   (org-table-recalculate table-recalculated button)
   (org-table-sort-lines table-sorted button)
   (org-table-rotate-recalc-marks table-changed button)
   (org-table-create-or-convert-from-region table-created open-object)
   (org-table-create-with-table.el table-created open-object))
 for function = (intern (format "emacsvox--advice-%s-around" target))
 do
 (eval
  `(progn
     (defun ,function (original &rest arguments)
       "Call an interactive Org table command quietly and present its cell."
       (if (not (eq ems--interactive-fn-name ',target))
           (apply original arguments)
         (let ((emacsvox-speak-messages nil))
           (prog1
               ;; Copy Down visits the old cell before replacing its contents.
               (let ((emacsvox-org-table-after-movement-function #'ignore))
                 (apply original arguments))
             (emacsvox-org--present-table-change ',action ',icon)))))
     (advice-add
      ',target :around #',function '((name . emacsvox))))))

(cl-loop
 for (target fallback) in
 '((org-table-sum "Table sum calculated")
   (org-table-field-info "Table field information")
   (org-table-toggle-coordinate-overlays
    "Table coordinate display changed")
   (org-table-toggle-formula-debugger
    "Table formula debugger changed")
   (orgtbl-ascii-plot "ASCII table plot created"))
 for function = (intern (format "emacsvox--advice-%s-around" target))
 do
 (eval
  `(progn
     (defun ,function (original &rest arguments)
       "Call an interactive Org table inspector quietly and present its result."
       (if (not (eq ems--interactive-fn-name ',target))
           (apply original arguments)
         (let ((prior-message (current-message))
               (emacsvox-speak-messages nil))
           (prog1
               (apply original arguments)
             (emacsvox-org--present-table-message
              'table-inspected prior-message ,fallback)))))
     (advice-add
      ',target :around #',function '((name . emacsvox))))))

(defun emacsvox-org--present-table-editor-line
    (action occasion &optional icon)
  "Present the current table editor line for ACTION and OCCASION.

Use optional compatibility ICON before the line."
  (emacsvox-org--submit-text
   (if (eobp) (emacsvox-org--buffer-summary) (emacsvox-org--line-content))
   (emacsvox-org--feedback-facts
    'org-edit-buffer
    (if (eq occasion 'state-change) 'state-changed 'focus-entered)
    action)
   occasion icon))

(defun emacsvox--advice-org-table-edit-formulas-around
    (original &rest arguments)
  "Open the interactive Org formula editor quietly and present its formula."
  (if (not (eq ems--interactive-fn-name 'org-table-edit-formulas))
      (apply original arguments)
    (let ((emacsvox-speak-messages nil))
      (prog1
          (apply original arguments)
        (emacsvox-org--present-table-editor-line
         'table-editor-opened 'navigation 'open-object)))))

(advice-add
 'org-table-edit-formulas :around
 #'emacsvox--advice-org-table-edit-formulas-around
 '((name . emacsvox)))

(defun emacsvox--advice-org-table-edit-field-around
    (original &rest arguments)
  "Open or alter the interactive Org field editor with owned feedback."
  (if (not (eq ems--interactive-fn-name 'org-table-edit-field))
      (apply original arguments)
    (let ((source (current-buffer))
          (emacsvox-speak-messages nil))
      (prog1
          (apply original arguments)
        (if (eq source (current-buffer))
            (emacsvox-org--present-table-change
             'display-changed 'button)
          (emacsvox-org--present-table-editor-line
           'table-editor-opened 'navigation 'open-object))))))

(advice-add
 'org-table-edit-field :around
 #'emacsvox--advice-org-table-edit-field-around
 '((name . emacsvox)))

(cl-loop
 for target in
 '(org-table-fedit-finish org-table-fedit-abort)
 for function = (intern (format "emacsvox--advice-%s-around" target))
 do
 (eval
  `(progn
     (defun ,function (original &rest arguments)
       "Close the interactive Org formula editor and present the source cell."
       (if (not (eq ems--interactive-fn-name ',target))
           (apply original arguments)
         (let ((emacsvox-speak-messages nil))
           (prog1
               (apply original arguments)
             (emacsvox-org--present-table-change
              'table-editor-closed 'close-object)))))
     (advice-add
      ',target :around #',function '((name . emacsvox))))))

(cl-loop
 for target in
 '(org-table-fedit-ref-up org-table-fedit-ref-down
   org-table-fedit-ref-left org-table-fedit-ref-right
   org-table-fedit-line-up org-table-fedit-line-down)
 for function = (intern (format "emacsvox--advice-%s-around" target))
 do
 (eval
  `(progn
     (defun ,function (original &rest arguments)
       "Alter an Org formula editor reference quietly and present its line."
       (if (not (eq ems--interactive-fn-name ',target))
           (apply original arguments)
         (let ((emacsvox-speak-messages nil))
           (prog1
               (apply original arguments)
             (emacsvox-org--present-table-editor-line
              'table-reference-changed 'state-change 'button)))))
     (advice-add
      ',target :around #',function '((name . emacsvox))))))

(cl-loop
 for (target fallback) in
 '((org-table-fedit-toggle-ref-type "Formula reference type changed")
   (org-table-fedit-toggle-coordinates "Table coordinate display changed")
   (org-table-show-reference "Table reference highlighted"))
 for function = (intern (format "emacsvox--advice-%s-around" target))
 do
 (eval
  `(progn
     (defun ,function (original &rest arguments)
       "Inspect or alter an Org formula editor setting with owned feedback."
       (if (not (eq ems--interactive-fn-name ',target))
           (apply original arguments)
         (let ((prior-message (current-message))
               (emacsvox-speak-messages nil))
           (prog1
               (apply original arguments)
             (let ((current
                    (emacsvox-org--new-current-message prior-message)))
               (emacsvox-org--submit-text
                (or current ,fallback)
                (emacsvox-org--feedback-facts
                 'org-edit-buffer 'focus-entered 'table-inspected)
                'inspection))))))
     (advice-add
      ',target :around #',function '((name . emacsvox))))))

;;; TVR: Conveniences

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

;;;  specialized input buffers:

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

;;; md export:

(defun emacsvox--advice-org-md-export-as-markdown-after (&rest _)
  "Cue and speak after an interactive Org Markdown export."
  (when (ems-interactive-p 'org-md-export-as-markdown)
    (emacsvox-org--submit-text
     (emacsvox-org--buffer-summary)
     (emacsvox-org--feedback-facts
      'org-export 'object-changed 'export-completed)
     'notification 'task-done)))

(advice-add
 'org-md-export-as-markdown :after
 #'emacsvox--advice-org-md-export-as-markdown-after
 '((name . emacsvox)))

;;; Amark:

(org-link-set-parameters
 "amark"
 :follow #'org-amark-follow-link
 :store #'org-amark-store-link
 :display 'org-link)

(defun org-amark-store-link ()
  "Store a link to a AMark.
Is enabled in the AMark Browser and M-Player Interaction buffers."
  (when-let*
      ((m (memq major-mode '(emacsvox-m-player-mode emacsvox-amark-mode)))
       (amark
        (if  (button-at (point))
            (button-get (button-at (point)) 'mark)
          (call-interactively #'emacsvox-amark-find)))
       (link
        (concat
         "amark:" (emacsvox-amark-path amark)
         "#" (emacsvox-amark-position amark))))
    (org-link-store-props
     :type "amark" :link link
     :description (emacsvox-amark-name amark) )
    link))

(defun org-amark-follow-link (name)
  "Follow an AMark link."
  (when-let*
      ((match (string-match "\\(.*\\)#\\(.*\\)" name))
       (filename (match-string 1 name))
       (position  (match-string 2 name)))
    (emacsvox-amark-play
     (make-emacsvox-amark :path filename  :position position))))

;;; Play Amarks:

(defun emacsvox-org-amarks-play ()
  "Loop through and play list of Amarks from org buffer.
Hit C-g to break out of the loop.
Press `y' to play to next amark."
  (interactive)
  (org-element-map
   (org-element-parse-buffer)
   'link
   (lambda (link)
     (when (string= (org-element-property :type link) "amark")
       (org-amark-follow-link
        (org-element-property :path link))))))

;;; EWW Marks:

(org-link-set-parameters
 "ebook"
 ;; Org passes the link prefix as a second argument.  Only the
 ;; explicit EWW mark command should interpret a prefix as deletion.
 :follow (lambda (name &optional _arg) (emacsvox-eww-open-mark name))
 :store #'org-ebook-store-link
 :display 'org-link)

(defun org-ebook-store-link ()
  "Store a link to an EWW mark from an EBook. "
  (when-let*
      ((m (eq major-mode 'emacsvox-eww-marks-mode))
       (b (button-at (point)))
       (desc  (buffer-substring (button-start b) (button-end b)))
       (link
        (concat
         "ebook:" (button-label b))))
    (org-link-store-props
     :type "ebook" :link link :description desc )
    link))

;;; e-media:

(defsubst org--ems-yt-p (url)
  "Predicate to check for YT urls."
  (string-match
   (format
    "^%s"
    (regexp-opt
     '("https://www.youtube.com/"
       "https://youtube.com/"
       "https://youtu.be/"
       "https://yewtu.be/"
       "http://www.youtube.com/"
       "http://youtube.com/"
       "http://youtu.be/"
       "http://yewtu.be/")))
   url))

(org-link-set-parameters
 "e-media"        ; stored from m-player or mtp
 :follow #'emacsvox-org-e-media-follow-url)

(declare-function
 emacsvox-eww-play-media-at-point "emacsvox-eww" (&optional playlist-p))
(declare-function emacsvox-eww-open-mark "emacsvox-eww" (name &optional delete))
(declare-function empv-play "empv" (source))

(defun emacsvox-org-e-media-follow-url (url)
  "Handle e-media URL, either mtv or mplayer based on URL."
  (cond
   ((org--ems-yt-p url) (empv-play url))
   (t (emacsvox-eww-play-media-at-point url))))
;;; org publish

(defun emacsvox-org--publish-finished (_source output)
  "Report that Org produced published file OUTPUT."
  (emacsvox-org--submit-message-feedback
   (emacsvox-org--feedback-facts
    'org-export 'object-changed 'publish-completed)
   'notification 'save-object
   (format "Published %s" (abbreviate-file-name output))))

(add-hook
 'org-publish-after-publishing-hook
 #'emacsvox-org--publish-finished)

(defun emacsvox--advice-org-export-to-file-after (_backend file &rest _)
  "Cue and report the Org export output FILE."
  (emacsvox-org--submit-message-feedback
   (emacsvox-org--feedback-facts
    'org-export 'object-changed 'export-completed)
   'notification 'save-object
   (format "Wrote %s" (abbreviate-file-name file))))

(advice-add
 'org-export-to-file :after #'emacsvox--advice-org-export-to-file-after
 '((name . emacsvox)))


;;; Explicit table reading, separate from native editing feedback:

(defun emacsvox-org--table-link-text (link text start end)
  "Keep the source spans when reading or copying an unlabeled table LINK.
START and END bound the link in TEXT, excluding trailing space."
  (let* ((raw (org-element-property :raw-link link))
         (target (pcase (org-element-property :format link)
                   ('bracket (org-link-unescape (substring text (+ start 2) (- end 2))))
                   ('angle (substring text (1+ start) (1- end)))
                   (_ (substring text start end)))))
    (if (equal raw target) target
      ;; Expansion of a link abbreviation can change all the offsets.
      (emacsvox--filter-kill start end (lambda () raw) text))))

(defun emacsvox-org--table-objects-text (text objects offset)
  "Read Org OBJECTS from cell TEXT, starting at zero-based OFFSET.
Org parses a separate string without the original voices or visibility.
Use the parsed positions to take each spoken part from the same source."
  (mapconcat
   (lambda (object)
     (if (stringp object)
         (substring text offset (cl-incf offset (length object)))
       (let* ((start (1- (org-element-begin object)))
              (blank (or (org-element-property :post-blank object) 0))
              (contents (org-element-contents object)))
         (setq offset (1- (org-element-end object)))
         (concat
          (cond
           (contents
            (emacsvox-org--table-objects-text
             text contents (1- (org-element-contents-begin object))))
           ((memq (org-element-type object) '(code verbatim))
            (substring text (1+ start) (- offset blank 1)))
           ((eq (org-element-type object) 'link)
            (emacsvox-org--table-link-text object text start (- offset blank))))
          (make-string blank ?\s)))))
   objects ""))

(defun emacsvox-org--table-plain-text (text)
  "Return logical Org cell TEXT, using link labels and literal code values.
Formulas are not evaluated.  Unrecognized syntax remains literal."
  (if (not (string-match-p "[][*/_=~+]" text)) text
    (emacsvox-org--table-objects-text
     text (org-element-parse-secondary-string
           text '(bold italic underline strike-through code verbatim link))
     0)))

(defun emacsvox-org--table-snapshot ()
  "Return a fresh logical Org table cell, excluding source/example blocks."
  (when (and (org-at-table-p)
             (org-element-lineage (org-element-at-point) '(table) t))
    (emacsvox-table-reader--source-cell
     (cons (org-table-begin) (org-table-end)) nil
     #'emacsvox-org--table-plain-text
     (lambda (line) (string-match-p "\\`[ \t]*|[-+|]+[ \t]*\\'" line)))))

(defun emacsvox-org--table-submit (text occasion presentation icon)
  "Submit reader TEXT under Org OCCASION, PRESENTATION and ICON."
  (let* ((emacsvox-org--table-presentation-occasion occasion)
         (facts (emacsvox-org--table-facts
                 (if (memq presentation '(context dimensions)) 'coordinates 'cell)
                 (if (eq occasion 'navigation) 'table-navigation 'table-inspection)
                 (if (eq occasion 'state-change) 'state-changed 'focus-entered)
                 emacsvox-table-reader--presentation-cell)))
    ;; Existing cell/header options keep their registered meanings.  Whole
    ;; row/column speech carries coordinates without pretending to be a cell.
    (when (memq presentation '(row column))
      (setq facts (cl-loop for (key value) on facts by #'cddr
                           unless (eq key :org-table-presentation)
                           append (list key value))))
    (emacsvox-table-reader--submit-source text 'org facts occasion icon)))

(emacsvox-table-reader--register
 'org-mode #'emacsvox-org--table-snapshot #'emacsvox-org--table-submit)

(provide 'emacsvox-org)

;;; emacsvox-org.el ends here

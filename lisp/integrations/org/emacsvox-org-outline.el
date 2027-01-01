;;; emacsvox-org-outline.el --- Org headings and structural navigation  -*- lexical-binding: t; -*-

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

;; Identify heading levels and folded subtrees, annotate the buffer
;; and read the result of outline, list and paragraph commands.
;; The Org entry point installs the hooks and command advice.

;;; Code:

(require 'emacsvox-preamble)
(require 'emacsvox-aural-source)
(require 'emacsvox-text-tree)
(require 'emacsvox-org-presentation)
(require 'org)
(require 'org-element)

(defvar emacsvox-speak-messages)
(defvar emacsvox--message-presenter)
(defvar emacsvox-speak--reading-transform-function)
(declare-function emacsvox--restriction-description "emacsvox-advice")
(declare-function emacsvox-speak--present-source-line "emacsvox-speak")
(declare-function emacsvox-search--result-mask "emacsvox-advice-search")
(declare-function emacsvox-search--reading-filter "emacsvox-advice-search")
(declare-function emacsvox--marked-lines-after "emacsvox-advice")
(declare-function emacsvox--observe-copy "emacsvox-advice-editing")
(declare-function emacsvox--plain-copy-source "emacsvox-input-protection")
(declare-function emacsvox--speak-region-result "emacsvox-advice-editing")

;;; Heading annotations and line reading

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
  (emacsvox-org--submit-line occasion event action fallback-icon))

(defun emacsvox-org--submit-line (occasion event action fallback-icon &optional notice)
  "Read NOTICE and the current line for OCCASION, EVENT and ACTION.
Use FALLBACK-ICON away from headings or alongside an explicit NOTICE."
  (let ((facts (emacsvox-org-heading-facts event action)))
    (when facts
      (emacsvox-org-refresh-aural-heading))
    (emacsvox-org--submit-text
     (concat (when notice (concat notice ". ")) (emacsvox-org--line-content))
     (or
      facts
      (emacsvox-org--feedback-facts
       'org-content event action))
     occasion
     (when (or (not facts) notice) fallback-icon))
    facts))

;;; Movement and structural edits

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

(defun emacsvox-org--item-moved (target)
  "Read the item reached by interactive TARGET."
  (when (ems-interactive-p target)
    (setq emacsvox-org--context-feedback-pending nil)
    (emacsvox-org-speak-item)))

(defun emacsvox-org--move-heading (target original arguments)
  "Read the heading reached by TARGET through ORIGINAL with ARGUMENTS."
  (if (not (ems-interactive-p target))
      (apply original arguments)
    (let* ((count (or (car arguments) 1))
           (step (if (memq target '(org-previous-visible-heading
                                    org-backward-heading-same-level))
                     (- count) count))
           ;; A failed sibling move from the body returns to its own
           ;; heading.  A previous visible heading move can land there.
           (origin
            (save-excursion
              (save-match-data
                (when (and (memq target '(org-forward-heading-same-level
                                          org-backward-heading-same-level))
                           (not (org-before-first-heading-p)))
                  (org-back-to-heading (cadr arguments)))
                (line-beginning-position)))))
      (prog1 (apply original arguments)
        (cond
         ((zerop step) (emacsvox-speak-line))
         ((or (= origin (line-beginning-position))
              (not (save-match-data (org-at-heading-p t))))
          (emacsvox-aural-submit
           (if (> step 0) "No next heading" "No previous heading")
           :module 'org :occasion 'navigation :facts '(:events (operation-failed))))
         (t
          (emacsvox-org-speak-line-semantically
           'navigation 'focus-entered 'structure-navigation 'large-movement)))))))

(defun emacsvox-org--outline-moved (target)
  "Read the destination of interactive outline movement TARGET."
  (when (ems-interactive-p target)
    (if (and (eq target 'org-forward-element) (eobp))
        (emacsvox-org--submit-text "End of buffer" '(:role org-content) 'navigation)
      (emacsvox-org-speak-line-semantically
       'navigation 'focus-entered
       'structure-navigation 'large-movement))))

(defvar emacsvox-org--marking-subtree nil
  "Non-nil while Org marks an element for a subtree selection.")

(defun emacsvox-org--mark-element (target)
  "Report the current selection after an interactive TARGET."
  (unless emacsvox-org--marking-subtree
    (emacsvox--marked-lines-after target "element")))

(defun emacsvox-org--mark-subtree (target original arguments)
  "Report the selection once after TARGET runs ORIGINAL with ARGUMENTS."
  (if (not (eq ems--interactive-fn-name target))
      (apply original arguments)
    ;; Org compares the raw prefix with zero.  Its interactive call to
    ;; org-mark-element also needs to recognize repeated selections.
    (let ((emacsvox-org--marking-subtree t)
          (up (car arguments)))
      (prog1 (funcall-interactively original (and up (prefix-numeric-value up)))
        (emacsvox--marked-lines-after target "subtree")))))

(defun emacsvox-org--move-or-edit (target original arguments)
  "Call ORIGINAL with ARGUMENTS and read the result of TARGET.
Let a delegated edit report its own result."
  (if (not (ems-interactive-p target))
      (apply original arguments)
    (let ((emacsvox-org--context-feedback-pending t))
      (prog1 (apply original arguments)
        (when emacsvox-org--context-feedback-pending
          (emacsvox-org-speak-line-semantically
           'navigation 'focus-entered
           'structure-navigation 'large-movement))))))

(defun emacsvox-org--read-paragraph ()
  "Read the current paragraph or a structural line such as a table row."
  (if (org-at-heading-p)
      (emacsvox-org-speak-line-semantically
       'navigation 'focus-entered 'structure-navigation 'large-movement)
    (let ((element (org-element-at-point)))
      (emacsvox-org--submit-text
       (if-let* (((org-element-type-p element 'paragraph))
                 (start (org-element-contents-begin element))
                 (end (org-element-contents-end element))
                 ((<= start (point) end)))
           ;; Cached elements can span a restriction.
           (emacsvox-aural-source-substring (max start (point-min)) (min end (point-max)))
         (emacsvox-org--line-content))
       (emacsvox-org--feedback-facts
        'org-paragraph 'focus-entered 'paragraph-navigation)
       'navigation 'paragraph))))

(defun emacsvox-org--move-paragraph (target original arguments)
  "Read the Org element TARGET reaches through ORIGINAL with ARGUMENTS."
  (if (not (ems-interactive-p target))
      (apply original arguments)
    (let ((origin (point)) (step (or (car arguments) 1)))
      (prog1 (apply original arguments)
        (save-excursion
          (save-match-data
            ;; Org can stop on the separator before an element.
            (unless (zerop step) (skip-chars-forward " \t\n\r"))
            (cond
             ((zerop step) (emacsvox-speak-line))
             ((or (eobp) (and (= origin (point)) (bobp)))
              (emacsvox-org--submit-text
               (if (eobp) "End of buffer" "Beginning of buffer")
               '(:role org-content) 'navigation))
             (t (emacsvox-org--read-paragraph)))))))))

(defun emacsvox-org--paragraph-moved (target)
  "Read the paragraph reached by interactive TARGET."
  (when (ems-interactive-p target)
    (save-excursion
      (forward-paragraph 1)
      (let ((end (point)))
        (backward-paragraph 1)
        (emacsvox-org--submit-text
         (emacsvox-aural-source-substring (point) end)
         (emacsvox-org--feedback-facts
          'org-paragraph 'focus-entered 'paragraph-navigation)
         'navigation 'paragraph)))))

(defun emacsvox--advice-org-cycle-list-bullet-after (&rest _)
  "Cue and speak after interactively cycling an Org list bullet."
  (when (ems-interactive-p 'org-cycle-list-bullet)
    (setq emacsvox-org--context-feedback-pending nil)
    (emacsvox-org--submit-text
     (emacsvox-org--line-content)
     (emacsvox-org--feedback-facts
      'org-item 'state-changed 'list-style-changed)
     'state-change 'item)))

(defun emacsvox-org--heading-edited (target)
  "Read the heading changed by interactive TARGET."
  (when (ems-interactive-p target)
    (setq emacsvox-org--context-feedback-pending nil)
    (emacsvox-org-speak-line-semantically
     'edit 'object-changed 'heading-edited 'open-object)))

(defun emacsvox-org--copy-visible (target original arguments)
  "Report the visible text TARGET saved through ORIGINAL with ARGUMENTS."
  (let* ((report (ems-interactive-p target))
         (start (car arguments)) (end (cadr arguments)) (pos start)
         last pieces)
    ;; Org 9.7 and 9.8 keep skipping invisible text at the selection
    ;; limit when the region ends inside a fold.  End at the last
    ;; visible run and keep speech marks at their new copy offsets.
    (while (< pos end)
      (let ((next (org-fold-next-visibility-change pos end)))
        (unless (org-invisible-p pos)
          (setq last next)
          (push (emacsvox--plain-copy-source pos next) pieces))
        (setq pos next)))
    (let* ((source (apply #'concat (nreverse pieces)))
           (copy
            (if last
                (let ((emacsvox-speak-messages nil))
                  (emacsvox--observe-copy original (list start last) source))
              (setq deactivate-mark 'dont-save)
              nil))
           (saved (cdr copy)))
      (when report
        (if (stringp saved)
            (emacsvox--speak-region-result
             (if (equal source saved) "Visible Org text copied"
               (format "Copied %d character%s" (length saved) (if (= (length saved) 1) "" "s")))
             nil nil 'mark-object 'copy)
          (emacsvox--speak-region-result "Nothing copied" nil nil nil 'copy-declined)))
      (car copy))))

(defun emacsvox-org--copy-before-cut (original arguments declined)
  "Let the kill filter accept the subtree before ORIGINAL deletes it.
Pass ARGUMENTS through to Org.  Throw to DECLINED on refusal."
  ;; Undo cannot recover every overlay.  Ask Org for the copy without
  ;; deleting it, then delete the range only once the filter has run.
  (let* ((extract filter-buffer-substring-function)
         (transform kill-transform-function)
         (source (current-buffer))
         (tick (buffer-chars-modified-tick))
         pending
         (filter-buffer-substring-function
          (lambda (beg end &optional delete)
            (let ((filter-buffer-substring-function extract))
              (if (or (not delete) buffer-read-only (not (eq source (current-buffer))))
                  (funcall extract beg end delete)
                (setq pending (cons beg end))
                (or (funcall extract beg end nil) (throw declined nil))))))
         (kill-transform-function
          (lambda (text)
            (let ((range pending) (kill-transform-function transform))
              (setq pending nil)
              (let ((saved (funcall transform text)))
                (unless (stringp saved) (throw declined nil))
                (when range
                  (unless (and (eq source (current-buffer))
                               (= tick (buffer-chars-modified-tick)))
                    (throw declined nil))
                  (delete-region (car range) (cdr range)))
                saved)))))
    (emacsvox--observe-copy #'funcall-interactively (cons original arguments))))

(defun emacsvox-org--copy-subtree (target original arguments)
  "Report the kill accepted by TARGET through ORIGINAL with ARGUMENTS."
  (if (not (ems-interactive-p target))
      (apply original arguments)
    (let* ((cut (eq target 'org-cut-subtree))
           (size (buffer-size))
           (folded org-subtree-clip-folded)
           (markers org-markers-to-move)
           (declined (make-symbol "declined"))
           (transform kill-transform-function)
           (kill-transform-function
            (if (or cut (not transform)) transform
              (lambda (text)
                (let ((kill-transform-function transform))
                  (or (funcall transform text) (throw declined nil))))))
           ;; Older Org calls current-kill to identify the copied tree.
           ;; Only the optional import before kill-new may read the clipboard.
           (read-clipboard interprogram-paste-function)
           (interprogram-paste-function
            (and save-interprogram-paste-before-kill read-clipboard
                 (lambda ()
                   (when read-clipboard
                     (prog1 (funcall read-clipboard) (setq read-clipboard nil))))))
           copy)
      (unwind-protect
          (setq copy
                (catch declined
                  (let ((emacsvox-speak-messages nil))
                    (if (and cut transform)
                        (emacsvox-org--copy-before-cut original arguments declined)
                      (emacsvox--observe-copy #'funcall-interactively (cons original arguments))))))
        (when (and cut (= size (buffer-size)))
          (setq org-markers-to-move markers))
        (unless copy (setq org-subtree-clip-folded folded)))
      (cond
       ((and cut (null copy))
        (user-error "Subtree cut cancelled. Nothing copied"))
       ((null copy)
        (emacsvox--speak-region-result "Nothing copied" nil nil nil 'copy-declined))
       ((and cut (< (buffer-size) size))
        (let ((count (- size (buffer-size))))
          (emacsvox--speak-region-result
           (format "Cut %d character%s" count (if (= count 1) "" "s"))
           'edit 'deletion 'delete-object 'cut)))
       ((stringp (cdr copy))
        (emacsvox--speak-region-result
         (if cut "Read only text copied to kill ring"
           (let ((count (length (cdr copy))))
             (format "Copied %d character%s" count (if (= count 1) "" "s"))))
         nil nil 'mark-object 'copy)))
      (car copy))))

(defun emacsvox-org--paste-subtree (target original arguments)
  "Read the subtree pasted by TARGET through ORIGINAL with ARGUMENTS.
Org's special paste delegates here outside tables."
  (if (not (or (ems-interactive-p target)
               (and emacsvox-org--context-feedback-pending
                    (ems-interactive-p 'org-paste-special))))
      (apply original arguments)
    ;; Org promotes the inserted text until it hits level zero and
    ;; signals this error.  Keep the -1 sentinel for an unshifted paste.
    (when (and (integerp (car arguments))
               (<= (car arguments) 0) (/= (car arguments) -1))
      (user-error "Cannot promote to level 0"))
    (let ((emacsvox-speak-messages nil)
          (tick (buffer-chars-modified-tick)))
      (prog1 (apply original arguments)
        (setq emacsvox-org--context-feedback-pending nil)
        (unless (= tick (buffer-chars-modified-tick))
          (emacsvox-org--submit-text
           (concat (when (org-at-heading-p)
                     (format "Clipboard pasted as level %d subtree. " (org-outline-level)))
                   (emacsvox-org--line-content))
           (emacsvox-org--feedback-facts 'org-content 'object-changed 'subtree-changed)
           'edit 'yank-object))))))

;;; Visibility and outline search

(defun emacsvox-org--restrict (target original arguments)
  "Report the accessible text after TARGET calls ORIGINAL with ARGUMENTS."
  (if (not (ems-interactive-p target))
      (apply original arguments)
    (let ((start (point-min)) (end (point-max)) (emacsvox-speak-messages nil))
      (prog1 (apply original arguments)
        (let ((changed (or (/= start (point-min)) (/= end (point-max))))
              (narrowed (buffer-narrowed-p)))
          (emacsvox-org--submit-message-feedback
           (emacsvox-org--feedback-facts
            'org-content (and changed 'state-changed) (and narrowed 'narrowed))
           (if changed 'state-change 'inspection)
           (and changed (if narrowed 'mark-object 'open-object))
           (emacsvox--restriction-description target)))))))

(defun emacsvox-org--heading-visibility ()
  "Return this heading's position and fold state for a visibility command."
  (when (and (derived-mode-p 'org-mode) (org-at-heading-p))
    (cons (line-beginning-position) (emacsvox-org-heading-folded-p))))

(defun emacsvox-org--present-visibility (before &optional icon notice)
  "Compare the current heading with BEFORE and read the result.
Keep NOTICE with the line and use ICON away from headings."
  (let ((after (emacsvox-org--heading-visibility))
        (emacsvox-aural-submission-delivery-policy 'replaceable)
        (emacsvox-aural-submission-interruption-policy 'lane))
    (cond
     ((not after)
      (emacsvox-org--submit-line
       'state-change 'state-changed (and icon 'visibility-changed) icon notice))
     ((or (not (equal (car before) (car after))) (eq (cdr before) (cdr after)))
      (emacsvox-org--submit-line 'inspection nil nil nil notice))
     (t
      (emacsvox-org--submit-line
       'state-change 'state-changed 'visibility-changed nil
       (unless (and (equal notice "Folded")
                    (emacsvox-aural-feature-fragment-enabled-p
                     'org-heading-visibility-changes))
         notice))))))

(defun emacsvox-org--outline-view (target original arguments)
  "Describe the view TARGET chose via ORIGINAL and its actual ARGUMENTS."
  (prog1 (apply original arguments)
    (when (ems-interactive-p target)
      (let ((overview (memq target '(org-overview org-cycle-overview)))
            (level (car arguments))
            (emacsvox-aural-submission-delivery-policy 'replaceable)
            (emacsvox-aural-submission-interruption-policy 'lane))
        (emacsvox-org--submit-message-feedback
         (emacsvox-org--feedback-facts
          'org-content 'state-changed (if overview 'overview-shown 'contents-shown))
         'state-change nil
         (cond (overview "Showing top-level overview.")
               ((and (wholenump level) (> level 0))
                (format "Content view to level %d" level))
               (t "Showing table of contents.")))))))

(defun emacsvox-org--show-all (target original arguments)
  "Check for folds before TARGET expands them through ORIGINAL with ARGUMENTS."
  (if (not (ems-interactive-p target))
      (apply original arguments)
    (let* ((emacsvox-aural-submission-delivery-policy 'replaceable)
           (emacsvox-aural-submission-interruption-policy 'lane)
           (types '(outline block drawer))
           (changed (or (org-fold-folded-p (point-min) types)
                        (< (org-fold-next-folding-state-change types (point-min))
                           (point-max)))))
      (prog1 (apply original arguments)
        (emacsvox-org--submit-text
         "Showing all headings, blocks and drawers"
         (emacsvox-org--feedback-facts
          'org-content (and changed 'state-changed) (and changed 'visibility-changed))
         (if changed 'state-change 'inspection) (and changed 'open-object))))))

(defun emacsvox-org--hide-wrappers (target original arguments spec notice)
  "Report NOTICE if TARGET changes SPEC folds via ORIGINAL and ARGUMENTS."
  (if (not (ems-interactive-p target))
      (apply original arguments)
    (let* ((start (or (car arguments) (point-min)))
           (end (or (cadr arguments) (point-max)))
           (before (org-fold-core-get-regions :from start :to end :specs spec)))
      (prog1 (apply original arguments)
        (unless (equal before (org-fold-core-get-regions :from start :to end :specs spec))
          (emacsvox-org--submit-text
           notice (emacsvox-org--feedback-facts 'org-content 'state-changed 'visibility-changed)
           'state-change 'close-object))))))

(defun emacsvox-org--fold-area (target original arguments notice icon)
  "Add NOTICE and ICON when TARGET changes folds via ORIGINAL and ARGUMENTS."
  (if (not (ems-interactive-p target))
      (apply original arguments)
    (let* ((entry (memq target '(org-fold-hide-entry org-fold-show-entry)))
           (start (save-excursion (org-back-to-heading-or-point-min t) (point)))
           (end (save-excursion
                  (goto-char start)
                  (if (or entry (not (org-at-heading-p))) (outline-next-heading)
                    (org-end-of-subtree t t))
                  (point)))
           (before (save-excursion (goto-char start) (emacsvox-org--heading-visibility)))
           (folds (org-fold-core-get-regions :from start :to end :specs 'outline))
           (emacsvox-speak-messages nil))
      (prog1 (apply original arguments)
        (save-excursion
          (goto-char start)
          (let* ((changed (not (equal folds (org-fold-core-get-regions
                                            :from start :to end :specs 'outline))))
                 (after (and changed (not entry) (emacsvox-org--heading-visibility)))
                 (heading (and after (not (equal before after))))
                 (notice (if (and (eq target 'org-ctrl-c-tab) (cdr after))
                             "Folded"
                           notice))
                 (emacsvox-aural-submission-delivery-policy 'replaceable)
                 (emacsvox-aural-submission-interruption-policy 'lane))
            (emacsvox-org--submit-line
             (if changed 'state-change 'inspection) (and changed 'state-changed)
             (and heading 'visibility-changed) (and changed icon)
             (and changed
                  (not (and heading (member notice '("Opened" "Folded"))
                            (emacsvox-aural-feature-fragment-enabled-p
                             'org-heading-visibility-changes)))
                  notice))))))))

(defun emacsvox-org--check-indirect-level (&optional arg)
  "Check that Org can climb to the level requested by numeric ARG."
  (when (and (numberp arg)
             (memq ems--interactive-fn-name
                   '(org-tree-to-indirect-buffer org-agenda-tree-to-indirect-buffer)))
    ;; Org 9.7 and 9.8 retry a failed ascent indefinitely.  Use the
    ;; accessible parent chain, including when the first level is skipped.
    (save-excursion
      (save-match-data
        (org-back-to-heading t)
        (let ((limit (if (< arg 0) (+ (org-outline-level) arg) arg)))
          (while (> (org-outline-level) limit)
            (let ((from (point)))
              (unless (and (org-up-heading-safe) (< (point) from))
                (user-error "No accessible parent heading at that level")))))))))

(defun emacsvox-org--indirect-opened (target)
  "Read the heading cloned by TARGET, including a parent opened from Agenda."
  (when (and (ems-interactive-p target) (buffer-live-p org-last-indirect-buffer))
    (let ((title
           (with-current-buffer org-last-indirect-buffer
             (save-excursion
               (goto-char (point-min))
               (let ((start (point)) (end (line-end-position)))
                 ;; An indirect buffer need not share the source overlays.
                 (with-current-buffer (or (buffer-base-buffer) (current-buffer))
                   (save-restriction
                     (widen)
                     (emacsvox-aural-source-substring start end))))))))
      (if (eq target 'org-agenda-tree-to-indirect-buffer)
          (emacsvox-org--submit-text
           title (emacsvox-org--feedback-facts 'org-agenda-entry 'focus-entered 'agenda-opened)
           'navigation 'open-object)
        (emacsvox-org--submit-message-feedback
         (emacsvox-org--feedback-facts 'org-content 'focus-entered 'indirect-buffer-opened)
         'navigation nil (concat "Cloned " title))))))

(defvar emacsvox-org--sparse-matches nil
  "Buffer and count for the outermost interactive sparse tree search.")

(defvar emacsvox-org--sparse-mask nil
  "Speech protection for matches of the current Org pattern.")

(defun emacsvox-org--count-sparse-match (&optional key)
  "Count each accepted KEY match even when highlighting is disabled."
  ;; Org adds each highlight just before exposing its context.  Tie a
  ;; protected query to those highlights only, including stacked searches.
  (when (and emacsvox-org--sparse-mask (eq key 'occur-tree)
             org-highlight-sparse-tree-matches org-occur-highlights)
    (overlay-put (car org-occur-highlights) 'emacsvox-org--sparse-mask
                 emacsvox-org--sparse-mask))
  (when (and emacsvox-org--sparse-matches
             (eq (car emacsvox-org--sparse-matches) (current-buffer))
             (memq key '(tags-tree occur-tree)))
    (cl-incf (cdr emacsvox-org--sparse-matches))))

(defun emacsvox-org--search-outline (target original arguments)
  "Report the matches TARGET finds via ORIGINAL and ARGUMENTS."
  (let ((emacsvox-org--sparse-mask
         (and (eq target 'org-occur)
              (emacsvox-search--result-mask (car arguments)))))
    (if (or emacsvox-org--sparse-matches (not (ems-interactive-p target)))
        (apply original arguments)
      (emacsvox-org--present-search original arguments))))

(defun emacsvox-org--present-search (original arguments)
  "Report the total after running the outer search ORIGINAL with ARGUMENTS."
  ;; Org keeps point on the old line, which can now be hidden.  Each
  ;; accepted match exposes its context, including in tag searches
  ;; which return no count.  Leave the menu and minibuffer prompts alone.
  (let* ((emacsvox-org--sparse-matches (cons (current-buffer) 0))
         (outer emacsvox--message-presenter)
         (unit '("match" "matches"))
         (emacsvox--message-presenter
          (lambda (args text)
            (pcase (car args)
              ("%d match(es) for regexp %s" t)
              ("%d TODO entries found" (setq unit '("TODO entry" "TODO entries")))
              ("%d deadlines past-due or due within %d days"
               (setq unit '("deadline" "deadlines")))
              ((or "%d entries before %s" "%d entries after %s"
                   "%d entries between %s and %s")
               (setq unit '("entry" "entries")))
              (_ (and outer (funcall outer args text))))))
         (result (apply original arguments))
         (count (if (natnump result) result (cdr emacsvox-org--sparse-matches)))
         (found (> count 0))
         (emacsvox-aural-submission-delivery-policy 'replaceable)
         (emacsvox-aural-submission-interruption-policy 'lane))
    (emacsvox-org--submit-text
     (format "%d %s" count (if (= count 1) (car unit) (cadr unit)))
     (emacsvox-org--feedback-facts
      'org-content (and found 'focus-entered) 'sparse-tree-opened)
     (if found 'navigation 'inspection) (and found 'large-movement))
    result))

(defvar emacsvox-org--search-jump nil
  "Interactive search command, or `presented' after an Org result.")

(defconst emacsvox-org--search-previews
  '(next-error-no-select previous-error-no-select
    next-error-this-buffer-no-select previous-error-this-buffer-no-select)
  "Next Error commands which leave the starting window selected.")

(defun emacsvox-org--search-navigation (original &rest arguments)
  "Keep an Org search destination audible through ORIGINAL and ARGUMENTS."
  (let ((emacsvox-org--search-jump
         (when (or (memq ems--interactive-fn-name emacsvox-org--search-previews)
                   (memq ems--interactive-fn-name
                         '(next-error previous-error first-error goto-next-locus next-match)))
           ems--interactive-fn-name)))
    (if (not emacsvox-org--search-jump)
        (apply original arguments)
      ;; Next Error can run before Compile loads.  Suppress its buffer
      ;; name only when Org actually presented the destination.
      (let* ((outer emacsvox--message-presenter)
             (emacsvox--message-presenter
              (lambda (args text)
                (or (and (eq emacsvox-org--search-jump 'presented)
                         (equal (car args) "%s locus from %s"))
                    (and outer (funcall outer args text))))))
        (apply original arguments)))))

(defun emacsvox-org--match-start-p (pos)
  "Return non-nil at the start POS of an Org search result."
  (cl-some (lambda (overlay)
             (and (eq (overlay-get overlay 'org-type) 'org-occur)
                  (= pos (overlay-start overlay))))
           (overlays-at pos)))

(defun emacsvox-org--match-position (count reset)
  "Find the result COUNT steps away, starting at the beginning on RESET."
  ;; Adjacent matches share the same org-type property.  Walk overlay
  ;; boundaries so each distinct start counts, even at point-min.
  (let* ((pos (if reset (point-min) (point)))
         (limit (if (< count 0) (point-min) (point-max)))
         (step (if (< count 0) #'previous-overlay-change #'next-overlay-change))
         (left (abs count)))
    (when (and (zerop count) (not (eq (get-char-property pos 'org-type) 'org-occur)))
      (user-error "No more matches"))
    (when (and reset (> count 0) (emacsvox-org--match-start-p pos))
      (cl-decf left))
    (while (and (> left 0) (/= pos limit))
      (setq pos (funcall step pos))
      (when (emacsvox-org--match-start-p pos) (cl-decf left)))
    (unless (zerop left) (user-error "No more matches"))
    pos))

(defun emacsvox-org--visit-match (original &rest arguments)
  "Show an interactive match, else call ORIGINAL with ARGUMENTS."
  (if (not (and emacsvox-org--search-jump
                (ems-interactive-p emacsvox-org--search-jump)))
      (apply original arguments)
    (let ((pos (emacsvox-org--match-position (car arguments) (cadr arguments)))
          (preview (memq emacsvox-org--search-jump emacsvox-org--search-previews)))
      (unless (eq (window-buffer) (current-buffer))
        (pop-to-buffer (current-buffer)))
      (goto-char pos)
      (when (org-invisible-p) (org-fold-show-context 'occur-tree))
      (setq emacsvox-org--search-jump 'presented)
      ;; A prefix can keep highlights from several queries.  Apply their
      ;; masks after Org prepares the line, without marking the document.
      (let ((emacsvox-speak--reading-transform-function
             emacsvox-speak--reading-transform-function)
            masks)
        (dolist (overlay (overlays-in (line-beginning-position) (line-end-position)))
          (when-let* ((mask (overlay-get overlay 'emacsvox-org--sparse-mask)))
            (cl-pushnew mask masks :test #'eq)))
        (dolist (mask masks)
          (setq emacsvox-speak--reading-transform-function
                (emacsvox-search--reading-filter mask)))
        (emacsvox-speak--present-source-line 'org (and preview t)))
      pos)))

(provide 'emacsvox-org-outline)

;;; emacsvox-org-outline.el ends here

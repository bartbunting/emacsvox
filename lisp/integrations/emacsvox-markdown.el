;;; emacsvox-markdown.el --- Speech-enable Markdown -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, Audio Desktop, Markdown, documentation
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
;; Speech-enables markdown-mode with smart heading and structure navigation.
;; Instead of hearing "three pounds space", users hear "heading level 3".
;;
;; Provides `emacsvox-markdown-reading-mode', a minor mode that strips
;; markup syntax when reading content, so you hear "car" instead of
;; "star star car star star" for **car**.
;;
;; Reading mode handles: images, links, task lists, code fences, tables,
;; footnotes, horizontal rules, HTML comments, and escaped characters.
;;
;; Keybindings (active in markdown-mode):
;; - C-c C-s h: Speak current heading with level
;; - C-c C-s r: Toggle reading mode

;;; Code:

(eval-when-compile (require 'cl-lib) (require 'url-parse))
(require 'emacsvox-preamble)
(require 'emacsvox-input-protection)
(require 'emacsvox-advice-editing)
(require 'emacsvox-table-reader)
(require 'emacsvox-text-tree)
(require 'emacsvox-aural-submission)
(require 'emacsvox-aural-transport)
(require 'emacsvox-aural-provider-markdown)

;;;  Silence byte-compiler:

(defvar markdown-mode-map)
(defvar emacsvox--secret-overlays)
(declare-function emacsvox--refresh-overlay-secrets "emacsvox-advice" (start end &optional released))
(defvar markdown-command-needs-filename)
(defvar markdown-before-export-hook)
(defvar markdown-live-preview-currently-exporting)
(defvar markdown-live-preview-delete-export)
(declare-function markdown-export-file-name "markdown-mode")
(declare-function markdown-live-preview-get-filename "markdown-mode")
(declare-function xml-escape-string "xml" (string &optional noerror))
(declare-function emacsvox--generated-file-current-p "emacsvox-speak" (file))
(defvar markdown-cycle-global-status)
(defvar markdown-cycle-subtree-status)
(declare-function markdown-on-heading-p "markdown-mode")
(declare-function emacsvox-speak--line-object "emacsvox-speak")
(declare-function outline--cycle-state "outline")
(declare-function outline-next-heading "outline")
(declare-function outline-on-heading-p "outline")
(defvar markdown-regex-list)
(defvar markdown-regex-link-reference)
(defvar markdown-regex-reference-definition)
(defvar markdown-regex-gfm-code-block-open)
(defvar markdown-regex-tilde-fence-begin)
(declare-function thing-at-point-looking-at "thingatpt")
(declare-function markdown-code-block-at-point-p "markdown-mode")
(declare-function markdown-cur-list-item-bounds "markdown-mode")
(declare-function markdown-get-enclosing-fenced-block-construct "markdown-mode")
(declare-function markdown-heading-at-point "markdown-mode")
(declare-function markdown-outline-level "markdown-mode")
(declare-function markdown-link-at-pos "markdown-mode")
(declare-function markdown-link-p "markdown-mode")
(declare-function markdown-make-regex-link-generic "markdown-mode")
(declare-function markdown-reference-definition "markdown-mode")
(declare-function markdown--unhex-url-string "markdown-mode")
(declare-function markdown-wiki-link-p "markdown-mode")
(defvar markdown-wiki-link-alias-first)
(defvar markdown-enable-wiki-links)
(defvar markdown-regex-wiki-link)

;;;  Customization:

(defcustom emacsvox-markdown-auto-reading-mode nil
  "When non-nil, automatically enable reading mode in markdown buffers."
  :type 'boolean
  :group 'emacsvox)

;;;  Map faces to voices:

(defconst emacsvox-markdown--face-voice-map
  '((markdown-blockquote-face voice-lighten)
   (markdown-bold-face voice-bolden)
   (markdown-code-face voice-monotone)
   (markdown-comment-face voice-monotone-extra)
   (markdown-footnote-marker-face voice-smoothen)
   (markdown-footnote-text-face voice-smoothen)
   (markdown-gfm-checkbox-face voice-annotate)
   (markdown-header-delimiter-face voice-lighten)
   (markdown-header-face voice-bolden)
   (markdown-header-face-1 heading-1)
   (markdown-header-face-2 heading-2)
   (markdown-header-face-3 heading-3)
   (markdown-header-face-4 heading-4)
   (markdown-header-face-5 heading-5)
   (markdown-header-face-6 heading-6)
   (markdown-header-rule-face voice-bolden-medium)
   (markdown-highlight-face voice-animate)
   (markdown-highlighting-face voice-animate)
   (markdown-hr-face voice-bolden-medium)
   (markdown-html-attr-name-face voice-lighten)
   (markdown-html-attr-value-face voice-brighten)
   (markdown-html-entity-face voice-smoothen)
   (markdown-html-tag-delimiter-face voice-lighten)
   (markdown-html-tag-name-face voice-bolden)
   (markdown-inline-code-face voice-monotone-extra)
   (markdown-italic-face voice-animate)
   (markdown-language-info-face voice-smoothen)
   (markdown-language-keyword-face voice-smoothen)
   (markdown-line-break-face voice-monotone-extra)
   (markdown-link-face link)
   (markdown-link-title-face voice-lighten)
   (markdown-list-face voice-animate)
   (markdown-markup-face voice-lighten)
   (markdown-math-face voice-animate)
   (markdown-metadata-key-face voice-smoothen)
   (markdown-metadata-value-face voice-smoothen-medium)
   (markdown-missing-link-face voice-animate)
   (markdown-plain-url-face link)
   (markdown-pre-face voice-monotone-extra)
   (markdown-reference-face voice-lighten)
   (markdown-strike-through-face voice-smoothen)
   (markdown-table-face voice-monotone)
   (markdown-url-face voice-bolden-and-animate))
  "Voice personalities for faces defined by the current Markdown Mode.")

(voice-setup-add-map emacsvox-markdown--face-voice-map)

;;;  Heading helpers:

(defun emacsvox-markdown--heading-text (start end)
  "Copy a heading title with its source voices and protected spans."
  (save-match-data
    (string-trim (emacsvox-aural-source-substring start end))))

(defun emacsvox-markdown--setext-title-p (start)
  "Check whether the line at START can supply an underlined heading title."
  (save-match-data
    (save-excursion
      (goto-char start)
      (not (or (looking-at-p "[ \t]*$")
               (emacsvox-markdown--at-list-item-p)
               (emacsvox-markdown--code-at-point)
               (emacsvox-markdown--at-horizontal-rule-p))))))

(defun emacsvox-markdown--heading-data ()
  "Return heading level and text at point, or nil outside a heading."
  (save-excursion
    (beginning-of-line)
    (cond
     ((emacsvox-markdown--code-at-point) nil)
     ((looking-at "^\\(#+\\)[ \t]+\\(.*?\\)\\(?:[ \t]+#+\\)?[ \t]*$")
      (list
       :level (length (match-string 1))
       :text (emacsvox-markdown--heading-text (match-beginning 2) (match-end 2))))
     ((and
       (< (line-end-position) (point-max))
       (save-excursion
         (forward-line 1)
         (looking-at "^[ \t]*\\(=+\\|-+\\)[ \t]*$"))
       (emacsvox-markdown--setext-title-p (point)))
      (let ((text
             (emacsvox-markdown--heading-text
              (line-beginning-position) (line-end-position))))
        (save-excursion
          (forward-line 1)
          (list
           :level (if (eq (char-after (match-beginning 1)) ?=) 1 2)
           :text text))))
     ((and (fboundp 'markdown-heading-at-point)
           (fboundp 'markdown-outline-level))
      (when (and (markdown-heading-at-point)
                 (or (not (match-beginning 1))
                     (emacsvox-markdown--setext-title-p (match-beginning 1))))
        ;; The predicate sets header match data; its return value is boolean.
        ;; Group 1 is Setext text, including when point is on its underline.
        (let* ((group (if (match-beginning 1) 1 5))
               (heading (emacsvox-markdown--heading-text
                         (match-beginning group) (match-end group)))
               (underline (and (match-beginning 1)
                               (> (line-beginning-position) (match-beginning 1)))))
          (list :level (markdown-outline-level) :text heading :underline underline)))))))

(defun emacsvox-markdown--get-heading-info (&optional line)
  "Return spoken heading information at point.
For LINE reading, identify a Setext underline without repeating its title."
  (when-let* ((heading (emacsvox-markdown--heading-data)))
    (if (and line (plist-get heading :underline))
        "heading underline"
      (format "heading level %d: %s"
              (plist-get heading :level)
              (plist-get heading :text)))))

(defun emacsvox-markdown--merge-facts (facts additions)
  "Return a copy of FACTS with plist ADDITIONS applied."
  (let ((result (copy-tree facts)))
    (while additions
      (setq result (plist-put result (pop additions) (pop additions))))
    result))

(defun emacsvox-markdown--submit-text (text facts occasion &optional context icons)
  "Submit TEXT under FACTS and OCCASION with optional line CONTEXT and ICONS."
  (when (and (eq (plist-get facts :role) 'heading)
             (memq occasion '(navigation inspection)))
    (setq text (emacsvox-markdown--identify-heading text)))
  (when (and (memq (plist-get facts :role) '(markdown-task markdown-list-item))
             (eq occasion 'navigation))
    (setq text (emacsvox-speak--line-object
                text (list 'markdown-list-item (line-beginning-position)))))
  ;; Each inline sound starts another object.  Only the first object
  ;; enters the line or makes the move.  Keep the item's state throughout.
  (when-let* ((field (cond
                      ((and (eq (plist-get facts :role) 'markdown-task)
                            (eq (plist-get facts :markdown-navigation-kind) 'line))
                       :markdown-navigation-kind)
                      ((equal (plist-get facts :events) '(markdown-structure-navigated))
                       :events)))
              ((> (length text) 1))
              (end (text-property-not-all 1 (length text) 'auditory-icon nil text)))
    (let ((entry (list field (plist-get facts field)))
          (start 0))
      (setq facts (copy-sequence facts) text (copy-sequence text))
      (cl-remf facts field)
      (while (< start end)
        (let ((next (next-single-property-change start emacsvox-aural-facts-property text end)))
          (put-text-property
           start next emacsvox-aural-facts-property
           (emacsvox-aural-merge-facts
            (get-text-property start emacsvox-aural-facts-property text) entry)
           text)
          (setq start next)))))
  ;; A tree can announce entry, depth or exit before the label.
  ;; Only the label can carry Markdown fields.  Give each indicator
  ;; its own object so its actions and the label's rules all run.
  (when (and (> (length text) 0)
             (eq (plist-get (get-text-property 0 emacsvox-aural-facts-property text)
                            :role)
                 'tree-indicator))
    (setq text (copy-sequence text))
    (let ((pos 0))
      (while (< pos (length text))
        (let ((local (get-text-property pos emacsvox-aural-facts-property text))
              (end (next-single-property-change
                    pos emacsvox-aural-facts-property text (length text))))
          (if (eq (plist-get local :role) 'tree-indicator)
              (put-text-property pos end emacsvox-aural-object-property
                                 (list 'tree-indicator pos) text)
            (put-text-property pos end emacsvox-aural-facts-property
                               (emacsvox-aural-merge-facts facts local) text))
          (setq pos end))))
    (setq facts nil))
  (let ((emacsvox-aural-submission-facts facts))
    (emacsvox-aural-submit
     text :facts facts :module 'markdown :occasion occasion :context context
     :compatibility-actions (mapcar #'emacsvox-aural-compatibility-icon icons))))

(defun emacsvox-markdown--submit-actions (facts occasion)
  "Submit action-only Markdown FACTS under OCCASION."
  (let ((emacsvox-aural-submission-facts facts))
    (emacsvox-aural-submit-actions
     :facts facts :module 'markdown :occasion occasion)))

(defun emacsvox-markdown--submit-message (text facts occasion)
  "Display and natively present Markdown TEXT under FACTS and OCCASION."
  (let ((emacsvox-speak-messages nil))
    (message "%s" text))
  (emacsvox-markdown--submit-text text facts occasion))

(defun emacsvox-markdown--remove-captured-source-icon
    (content icon source-offset source-length)
  "Return CONTENT without ICON captured at SOURCE-OFFSET.
SOURCE-LENGTH is the unprefixed selected line length.  Other text properties
and auditory icons are preserved."
  (if (null icon)
      content
    (let* ((result (copy-sequence content))
           (prefix-length (max 0 (- (length result) source-length)))
           (expected
            (min
             (max 0 (+ prefix-length source-offset))
             (max 0 (1- (length result)))))
           (position
            (and
             (<= 0 source-offset)
             (< source-offset source-length)
             (> (length result) 0)
             (eq
              (get-text-property expected 'auditory-icon result)
              icon)
             expected)))
      (when position
        (let ((start
               (or
                (previous-single-property-change
                 (1+ position) 'auditory-icon result)
                0))
              (end
               (or
                (next-single-property-change
                 position 'auditory-icon result)
                (length result))))
          (remove-text-properties start end '(auditory-icon nil) result)))
      result)))

(defun emacsvox-markdown--present-current-line
    (facts occasion &optional arg)
  "Present the current line as one Markdown transaction.
FACTS and OCCASION describe the object.  ARG has the same selection meaning
as the optional argument to `emacsvox-speak-line'."
  (let* ((normalized-arg (and arg (prefix-numeric-value arg)))
         (source-start
          (if (and normalized-arg (> normalized-arg 0))
              (point)
            (line-beginning-position)))
         (source-end
          (if (and normalized-arg (<= normalized-arg 0))
              (point)
            (line-end-position)))
         (box (and (eq (plist-get facts :role) 'markdown-task)
                   (or (eq (plist-get facts :markdown-navigation-kind) 'line)
                       (memq 'markdown-structure-navigated (plist-get facts :events)))
                   (emacsvox-markdown--task-start)))
         (source-icon (get-char-property (point) 'auditory-icon))
         (source-offset (- (point) source-start))
         (source-length (- source-end source-start))
         (context (emacsvox-aural-capture-context 'markdown occasion))
         icons
         line-facts
         content)
    (let ((emacsvox-aural-submission-facts facts)
          (emacsvox-aural-submission-context context)
          (emacsvox-aural-submission-module 'markdown)
          (emacsvox-aural-submission-occasion occasion))
      (cl-letf
          (((symbol-function 'emacsvox-icon)
            (lambda (icon)
              (setq icons (append icons (list icon)))))
           ((symbol-function 'emacsvox-aural-submit-actions)
            (lambda (&rest arguments)
              (setq
               line-facts
               (emacsvox-markdown--merge-facts
                line-facts
                (plist-get arguments :facts))))))
        (emacsvox-speak-line-with-speaker
         (lambda (text) (setq content text))
         arg)))
    (unless (or content line-facts)
      (when-let* ((condition
                   (emacsvox-speak--line-condition
                    (emacsvox-aural-source-substring
                     source-start source-end))))
        (setq line-facts (list :line-condition condition))))
    (setq facts (emacsvox-markdown--merge-facts facts line-facts))
    ;; Markdown Mode also makes the box a button.  Its task cue replaces
    ;; that button alone, whether or not the cursor was on the box.
    (when (and box (eq (get-char-property box 'type) 'markdown-gfm-checkbox-button))
      (when (and (<= box (point)) (< (point) (+ box 3)) (eq source-icon 'button))
        (setq icons (remq 'button icons)))
      (when (and content (< source-start (+ box 3)) (< box source-end))
        (setq content (emacsvox-markdown--remove-captured-source-icon
                       content 'button (max 0 (- box source-start)) source-length))))
    ;; Navigation binds generic facts.  Keep the completed Markdown facts
    ;; authoritative when the submission inherits its dynamic context.
    (let ((emacsvox-aural-submission-facts facts))
      (if content
          (emacsvox-markdown--submit-text
           (emacsvox-markdown--remove-captured-source-icon
            content source-icon source-offset source-length)
           facts occasion context icons)
        (emacsvox-aural-submit-actions
         :facts facts
         :context context
         :module 'markdown
         :occasion occasion
         :compatibility-actions
         (mapcar #'emacsvox-aural-compatibility-icon icons))))))

(defun emacsvox-markdown-speak-heading ()
  "Speak the current heading with level information."
  (interactive)
  (let ((info (emacsvox-markdown--get-heading-info)))
    (if info
        (emacsvox-markdown--submit-text
         info (emacsvox-markdown-facts-at-point) 'inspection)
      (emacsvox-markdown--submit-message
       "Not at a heading"
       '(:role markdown-content :events (operation-failed))
       'inspection))))

;;;  Structure detection:

(defun emacsvox-markdown--at-list-item-p ()
  "Return the list kind at the beginning of the current line."
  (save-match-data
    (save-excursion
      (beginning-of-line)
      (when (looking-at markdown-regex-list)
        (if (eq (char-before (match-end 2)) ?.) 'ordered 'unordered)))))

(defun emacsvox-markdown--task-start ()
  "Return the opening bracket of the current line's task, if any."
  (save-match-data
    (save-excursion
      (beginning-of-line)
      (when (looking-at markdown-regex-list) (match-beginning 4)))))

(defun emacsvox-markdown--at-task-list-p ()
  "Return the state of the current line's task, if any."
  (when-let* ((start (emacsvox-markdown--task-start)))
    (if (eq (char-after (1+ start)) ?\s) 'unchecked 'checked)))

(defun emacsvox-markdown--at-horizontal-rule-p ()
  "Return non-nil if point is at a horizontal rule."
  (save-excursion
    (beginning-of-line)
    (looking-at-p "^[ \t]*\\(---+\\|\\*\\*\\*+\\|___+\\)[ \t]*$")))

(defvar-local emacsvox-markdown-reading-mode nil
  "Non-nil when markdown reading mode is active.")

(defun emacsvox-markdown--code-at-point ()
  "Return (PART . LANGUAGE) for a Markdown code line or nil outside code.
Use Markdown Mode’s bounds so a shorter fence in a sample stays literal.
The same parser finds YAML metadata, which has no code fence."
  (when (and (derived-mode-p 'markdown-mode)
             (fboundp 'markdown-get-enclosing-fenced-block-construct))
    (save-match-data
      (save-excursion
        (beginning-of-line)
        (syntax-propertize (line-end-position))
        (if (get-text-property (point) 'markdown-pre)
            '(body)
          (let* ((line (point))
                 (end (line-end-position))
                 (bounds (markdown-get-enclosing-fenced-block-construct))
                 (start (or (car bounds) line)))
            (goto-char start)
            (when (or (looking-at markdown-regex-gfm-code-block-open)
                      (looking-at markdown-regex-tilde-fence-begin))
              (cons (cond ((= line start) 'opening)
                          ((equal end (cadr bounds)) 'closing)
                          (t 'body))
                    (when (match-beginning 3)
                      (emacsvox-aural-source-substring
                       (match-beginning 3) (match-end 3)))))))))))

(defun emacsvox-markdown--code-facts (code event navigation-kind)
  "Describe CODE for EVENT and NAVIGATION-KIND without guessing a language."
  (let ((language (cdr code)))
    (append
     (list :role 'markdown-code-block :markdown-code-part (car code)
           :markdown-reading-mode-state (if emacsvox-markdown-reading-mode 'enabled 'disabled))
     (when event (list :events (list event)))
     ;; A masked or incomplete name cannot identify the declared language.
     (when (and language (equal language (emacsvox-aural--feedback-copy language)))
       (list :markdown-language (substring-no-properties language)))
     (when navigation-kind (list :markdown-navigation-kind navigation-kind)))))

(defun emacsvox-markdown--at-table-row-p ()
  "Return non-nil if point is at a table row."
  (save-excursion
    (beginning-of-line)
    (looking-at-p "^[ \t]*|.*|[ \t]*$")))

(defun emacsvox-markdown--at-table-separator-p ()
  "Return non-nil if point is at a table separator line."
  (save-excursion
    (beginning-of-line)
    (and (looking-at-p "^[ \t]*|[ \t]*[-:]+[ \t]*|")
         (emacsvox-markdown--table-separator-p
          (buffer-substring-no-properties (point) (line-end-position))))))

(defun emacsvox-markdown--at-footnote-def-p ()
  "Recognise an indented footnote and keep accepting text next to the colon."
  (save-excursion
    (beginning-of-line)
    (looking-at-p "^ \\{0,3\\}\\[\\^[^]\n]+\\]:")))

(defun emacsvox-markdown--at-reference-link-def-p ()
  "Return non-nil if this line has definition syntax, including a footnote."
  (save-excursion
    (beginning-of-line)
    (looking-at-p markdown-regex-reference-definition)))

(defun emacsvox-markdown--at-link-p ()
  "Return non-nil when the current line contains a Markdown link."
  (save-excursion
    (beginning-of-line)
    (re-search-forward
     "\\(?:!\\)?\\[[^]\n]+\\]\\(?:([^)\n]+)\\|\\[[^]\n]*\\]\\)"
     (line-end-position) t)))

(defun emacsvox-markdown--heading-start (heading)
  "Return the start of HEADING from its title or its Setext underline."
  (line-beginning-position (if (plist-get heading :underline) 0 1)))

(defun emacsvox-markdown--identify-heading (text &optional heading)
  "Identify the title and underline of HEADING as one object in TEXT."
  (emacsvox-speak--line-object
   text (list 'markdown-heading
              (emacsvox-markdown--heading-start
               (or heading (emacsvox-markdown--heading-data))))))

(defun emacsvox-markdown--heading-view (heading)
  "Return the current Outline view of HEADING.
Hiding body text can leave child headings visible."
  (save-excursion
    (save-match-data
      (goto-char (emacsvox-markdown--heading-start heading))
      (when (and (fboundp 'outline--cycle-state) (outline-on-heading-p))
        (outline--cycle-state)))))

(defun emacsvox-markdown--visibility (heading)
  "Return folded only when all the content under HEADING is folded."
  (if (and (fboundp 'outline-invisible-p)
           (outline-invisible-p
            (line-end-position (if (plist-get heading :underline) 0 1)))
           (eq (emacsvox-markdown--heading-view heading) 'hide-all))
      'folded
    'expanded))

(defun emacsvox-markdown-facts-at-point
    (&optional event navigation-kind)
  "Return registered Markdown facts at point.

EVENT describes the interaction.  NAVIGATION-KIND is `line' or `structural'
when the distinction is relevant to compatibility presentation."
  (if-let* ((code (emacsvox-markdown--code-at-point)))
      (emacsvox-markdown--code-facts code event navigation-kind)
    (emacsvox-markdown--prose-facts event navigation-kind)))

(defun emacsvox-markdown--prose-facts (event navigation-kind &optional item)
  "Describe the current Markdown prose for EVENT and NAVIGATION-KIND.
An ITEM move selects the list item even if its text contains a link."
  (let* ((heading (emacsvox-markdown--heading-data))
         (task (emacsvox-markdown--at-task-list-p))
         (footnote (emacsvox-markdown--at-footnote-def-p))
         (list-kind (emacsvox-markdown--at-list-item-p))
         (role
          (cond
           (heading 'heading)
           (task 'markdown-task)
           ((and item list-kind) 'markdown-list-item)
           (footnote 'markdown-footnote)
           ((emacsvox-markdown--at-horizontal-rule-p)
            'markdown-separator)
           ((emacsvox-markdown--at-table-separator-p)
            'markdown-separator)
           ((emacsvox-markdown--at-reference-link-def-p)
            'markdown-link)
           ((emacsvox-markdown--at-table-row-p) 'markdown-table-row)
           ((emacsvox-markdown--at-link-p) 'markdown-link)
           (list-kind 'markdown-list-item)
           (t 'markdown-content)))
         (visibility (and heading (emacsvox-markdown--visibility heading))))
    (append
     (list :role role)
     (when event (list :events (list event)))
     (when (eq visibility 'folded) '(:states (folded)))
     (when task (list :states (list task)))
     (when heading (list :level (plist-get heading :level)))
     (when visibility (list :visibility visibility))
     ;; A link or other structure can take precedence over its list container.
     ;; List attributes must describe the selected role, not just the syntax.
     (when (and list-kind (memq role '(markdown-list-item markdown-task)))
       (list :markdown-list-kind list-kind))
     (when task (list :markdown-task-state task))
     (when navigation-kind
       (list :markdown-navigation-kind navigation-kind)))))

;;;  Markup stripping for reading mode:

(defun emacsvox-markdown--code-span-end (text start width)
  "Find the end of the next run of exactly WIDTH backticks in TEXT from START."
  (catch 'end
    (while (string-match "`+" text start)
      (setq start (match-end 0))
      (when (= width (- start (match-beginning 0)))
        (throw 'end start)))))

(defun emacsvox-markdown--strip-markup (text)
  "Read markup in TEXT without interpreting code or escaped punctuation."
  (when text
    (if (not (string-match-p "[`\\\\]" text))
        (emacsvox-markdown--strip-prose text)
      ;; Emphasis or a link can surround code.  Leave one character in
      ;; its place until the enclosing markup has been read.  A private
      ;; property distinguishes it from a real replacement character.
      (let ((literal (make-symbol "literal")) (start 0) (pos 0) pieces)
        ;; A run of backticks or a backslash escaping ASCII punctuation.
        (while (string-match "`+\\|\\\\[!-/:-@[-`{-~]" text pos)
          (let* ((open (match-beginning 0)) (end (match-end 0))
                 (width (- end open))
                 (code (eq (aref text open) ?`))
                 (close (if code (emacsvox-markdown--code-span-end text end width)
                          end)))
            (setq pos (or close end))
            (when close
              (push (substring text start open) pieces)
              (push (propertize "\ufffc" literal
                                (if code (substring text end (- close width))
                                  (substring text (1+ open) end))) pieces)
              (setq start close))))
        (push (substring text start) pieces)
        (replace-regexp-in-string
         "\ufffc" (lambda (match) (or (get-text-property 0 literal match) match))
         (emacsvox-markdown--strip-prose (apply #'concat (nreverse pieces))) t t)))))

(defun emacsvox-markdown--strip-prose (text)
  "Remove Markdown structure and emphasis from prose in TEXT."
  (let ((result text))
    ;; Read the list marker before stripping emphasis or heading markup.
    (when (and (string-match markdown-regex-list text) (zerop (match-beginning 0)))
      (setq result
            (concat (when-let* ((box (match-beginning 4)))
                      (if (eq (aref text (1+ box)) ?\s) "unchecked: " "checked: "))
                    (substring text (match-end 0)))))
    (setq result (replace-regexp-in-string "^#+\\s-*" "" result))
    (setq result (replace-regexp-in-string "^[=-]+$" "" result))
    (setq result (replace-regexp-in-string "\\*\\*\\([^*]+\\)\\*\\*" "\\1" result))
    (setq result (replace-regexp-in-string "__\\([^_]+\\)__" "\\1" result))
    (setq result (replace-regexp-in-string "\\*\\([^*]+\\)\\*" "\\1" result))
    (setq result (replace-regexp-in-string "_\\([^_]+\\)_" "\\1" result))
    (setq result (replace-regexp-in-string "~~\\([^~]+\\)~~" "\\1" result))
    (setq result (replace-regexp-in-string "!\\[\\([^]]+\\)\\](\\([^)]+\\))" "image: \\1" result))
    (setq result (replace-regexp-in-string "\\[\\([^]]+\\)\\](\\([^)]+\\))" "\\1 link" result))
    (setq result (replace-regexp-in-string "\\[\\([^]]+\\)\\]\\[[^]]*\\]" "\\1 link" result))
    (setq result (replace-regexp-in-string "<\\([^>]+\\)>" "\\1" result))
    ;; Keep an inline marker separate from the preceding word.
    (setq result (replace-regexp-in-string "\\([^[:space:]]\\)\\(\\[\\^[^]]+\\]\\)" "\\1 \\2" result))
    (setq result (replace-regexp-in-string "\\[\\^\\([^]]+\\)\\]" "footnote \\1" result))
    (setq result (replace-regexp-in-string "^>+\\s-*" "" result))
    (setq result (replace-regexp-in-string "^    " "" result))
    (setq result (replace-regexp-in-string "^\\s-*|\\s-*" "" result))
    (setq result (replace-regexp-in-string "\\s-*|\\s-*$" "" result))
    (setq result (replace-regexp-in-string "\\s-*|\\s-*" " " result))
    result))

;;;  Reading mode:

(defun emacsvox-markdown-reading-mode (&optional arg)
  "Toggle reading mode that strips markup syntax from speech.
ARG enables the mode when positive, disables it otherwise, and toggles it
when it is the symbol `toggle'.
When enabled, voice personalities still indicate emphasis, headings, etc.,
but you won't hear the literal markup characters."
  (interactive (list (or current-prefix-arg 'toggle)))
  (setq emacsvox-markdown-reading-mode
        (cond
         ((eq arg 'toggle) (not emacsvox-markdown-reading-mode))
         ((null arg) t)
         ((> (prefix-numeric-value arg) 0) t)
         (t nil)))
  (emacsvox-markdown--submit-message
   (if emacsvox-markdown-reading-mode
       "Markdown reading mode enabled"
     "Markdown reading mode disabled")
   (list
    :role 'markdown-content
    :events '(state-changed)
    :markdown-reading-mode-state
    (if emacsvox-markdown-reading-mode 'enabled 'disabled))
   'state-change))

(defun emacsvox-markdown--definition-text (text footnote)
  "Read a label and its note or destination from the source copy TEXT.
FOOTNOTE distinguishes note text from a URL with an optional title."
  (when (string-match markdown-regex-reference-definition text)
    (let ((label (match-string 2 text)))
      (if footnote
          (let ((body (string-trim (substring text (match-end 4)))))
            (concat "Footnote " (substring label 1)
                    (unless (string-empty-p body)
                      (concat ". " (emacsvox-markdown--strip-markup body)))))
        (let ((url (match-string 5 text)))
          (when (and (string-prefix-p "<" url) (string-suffix-p ">" url))
            (setq url (substring url 1 -1)))
          (concat label (unless (string-empty-p url) (concat ". " url))))))))

(defun emacsvox-markdown--speak-line-clean (&optional navigation)
  "Present the current line without markup, using NAVIGATION facts for a jump."
  (let* ((text
          (emacsvox-aural-source-substring
           (line-beginning-position) (line-end-position)))
         (heading (emacsvox-markdown--get-heading-info t))
         (task (emacsvox-markdown--at-task-list-p))
         (table-separator (emacsvox-markdown--at-table-separator-p))
         (facts (or navigation (emacsvox-markdown-facts-at-point 'focus-entered 'line)))
         (role (plist-get facts :role))
         (definition
          (when (memq role '(markdown-footnote markdown-link))
            (emacsvox-markdown--definition-text text (eq role 'markdown-footnote))))
         (clean (unless definition (emacsvox-markdown--strip-markup text)))
         (content
          (cond
           (heading heading)
           ((emacsvox-markdown--at-horizontal-rule-p)
            "section separator")
           (table-separator nil)
           (definition definition)
           ((emacsvox-markdown--at-table-row-p) clean)
           (task clean)
           ((emacsvox-markdown--at-list-item-p)
            (concat "item " clean))
           (t (or clean ""))))
         (tree (emacsvox-text-tree--document-line
                text (line-beginning-position) (line-end-position) (or content ""))))
    (cond
     (tree (emacsvox-markdown--submit-text tree facts 'navigation))
     (table-separator
      (emacsvox-markdown--submit-actions
       (emacsvox-markdown--merge-facts
        facts '(:line-condition separator))
       'navigation))
     ((string-match-p "\\`[[:space:]]*\\'" content)
      (emacsvox-markdown--submit-actions
       (emacsvox-markdown--merge-facts
        facts '(:line-condition empty))
       'navigation))
     (t (emacsvox-markdown--submit-text content facts 'navigation)))))

(defun emacsvox-markdown--speak-table-row ()
  "Speak table row with column info."
  (save-excursion
    (beginning-of-line)
    (when (looking-at "^[ \t]*|\\(.*\\)|[ \t]*$")
      (let* ((cells (split-string (match-string 1) "|" t "[ \t]+"))
             (col 1)
             (parts nil))
        (dolist (cell cells)
          (push (format "column %d %s" col (string-trim cell)) parts)
          (cl-incf col))
        (mapconcat #'identity (nreverse parts) " ")))))

;;;  Advice for speak-line in markdown:

(defun emacsvox-markdown--present-code-line (code arg)
  "Read CODE literally, using the presentation rules for whole fences.
ARG restricts the source range as for `emacsvox-speak-line'."
  (let ((facts (emacsvox-markdown--code-facts code 'focus-entered (unless arg 'line))))
    (if (or arg (not emacsvox-markdown-reading-mode) (eq (car code) 'body))
        (emacsvox-markdown--present-current-line facts 'navigation arg)
      ;; Reading mode omits the fence itself.  Give its actions a span
      ;; after an exit announcement even if the fence has no label.
      (let* ((language (and (eq (car code) 'opening) (cdr code)))
             (exit (emacsvox-text-tree--document-line
                    (or language " ") (pos-bol) (pos-eol))))
        (if (or exit language)
            (emacsvox-markdown--submit-text (or exit language) facts 'navigation)
          (emacsvox-markdown--submit-actions facts 'navigation))))))

(defun emacsvox--advice-markdown-speak-line-around (original &rest arguments)
  "Present a Markdown line natively or call ORIGINAL with ARGUMENTS elsewhere.
When reading mode is active, strip markup from speech."
  (if (not (derived-mode-p 'markdown-mode))
      (apply original arguments)
    (let ((code (emacsvox-markdown--code-at-point)))
      (cond
       (code (emacsvox-markdown--present-code-line code (car arguments)))
       ((car arguments)
        (emacsvox-markdown--present-current-line
         (emacsvox-markdown--prose-facts 'focus-entered nil)
         'navigation (car arguments)))
       (emacsvox-markdown-reading-mode
        (emacsvox-markdown--speak-line-clean))
       (t
        (let ((facts (emacsvox-markdown--prose-facts 'focus-entered 'line)))
          (if-let* ((heading (emacsvox-markdown--get-heading-info t)))
              (emacsvox-markdown--submit-text heading facts 'navigation)
            (emacsvox-markdown--present-current-line facts 'navigation))))))))

(defun emacsvox-markdown--present-step (origin item step)
  "Read the heading or list item reached from ORIGIN.
ITEM is the original list item's start for commands that follow lists.
STEP gives the direction, or nil for a direct return to the heading."
  (let* ((heading (emacsvox-markdown--heading-data))
         (destination
          (cond (heading (emacsvox-markdown--heading-start heading))
                (item (car (markdown-cur-list-item-bounds))))))
    (cond
     ((eq step 0)
      (if heading (emacsvox-markdown-speak-heading) (emacsvox-speak-line)))
     ((and step (or (null destination) (= destination origin)))
      (emacsvox-aural-submit
       (if item
           (if (> step 0) "No next item" "No previous item")
         (if (> step 0) "No next heading" "No previous heading"))
       :facts '(:events (operation-failed)) :module 'markdown :occasion 'navigation))
     (heading
      (emacsvox-markdown--submit-text
       (emacsvox-markdown--get-heading-info)
       (emacsvox-markdown--prose-facts 'markdown-heading-navigated 'structural)
       'navigation))
     (t (emacsvox-markdown--read-jump item)))))

(advice-add
 'emacsvox-speak-line :around
 #'emacsvox--advice-markdown-speak-line-around
 '((name . emacsvox-markdown)))

;;;  Advice navigation commands:

(defvar emacsvox-markdown--advice nil
  "Markdown Mode targets and their native advice functions.")

(cl-loop
 for (target step list-aware) in
 '((markdown-next-heading 1)
   (markdown-previous-heading -1)
   (markdown-next-visible-heading (car args))
   (markdown-previous-visible-heading (- (car args)))
   ;; These commands only iterate for positive counts.
   (markdown-forward-same-level (max 0 (car args)))
   (markdown-backward-same-level (- (max 0 (car args))))
   (markdown-up-heading (- (max 0 (car args))))
   (markdown-back-to-heading nil)
   (markdown-outline-next 1 t)
   (markdown-outline-previous -1 t)
   (markdown-outline-next-same-level 1 t)
   (markdown-outline-previous-same-level -1 t)
   (markdown-outline-up -1 t)
   (markdown-up-list -1 t))
 for advice-function = (intern (format "emacsvox--advice-%s-around" target))
 do
 (eval
  `(defun ,advice-function (original &rest args)
     "Report the destination of an interactive heading or list step."
     (if (not (ems-interactive-p ',target))
         (apply original args)
       (let* ((item ,(when list-aware '(car (markdown-cur-list-item-bounds))))
              (origin (or item (line-beginning-position))))
         (prog1 (apply original args)
           (emacsvox-markdown--present-step origin item ,step))))))
 (push (list target :around advice-function) emacsvox-markdown--advice))

(defun emacsvox-markdown--link-label (start end)
  "Read a link label from its source, keeping voices inside markup."
  ;; Expand password masks before a string of stars can become emphasis.
  (emacsvox-markdown--table-plain-text
   (emacsvox-aural--describe-passwords
    (emacsvox-aural-source-substring start end) t)))

(defun emacsvox-markdown--link-target (link label-start)
  "Read the source destination of an unlabeled LINK with optional LABEL-START."
  (pcase-let ((`(,begin ,end ,text ,url ,ref ,title ,_) link))
    (cond
     (ref
      ;; Reference definitions can be far from the link at point.
      (if-let* ((definition (markdown-reference-definition
                             (if (string-empty-p ref) text ref))))
          (emacsvox-aural-source-substring (nth 1 definition) (nth 2 definition))
        (emacsvox-aural-source-substring (- end 1 (length ref)) (1- end))))
     ((and url label-start)
      ;; Use the parsed end, which also covers parentheses in the URL.
      ;; Decode spaces only after capturing source properties and masks.
      (let* ((raw (string-trim (emacsvox-aural-source-substring
                                (+ label-start (length text) 2) (1- end))))
             (address (cond
                       ((and (string-prefix-p "<" raw) (string-suffix-p ">" raw))
                        (substring raw 1 -1))
                       (title (substring raw 0 (string-search " " raw)))
                       (t raw))))
        (if (fboundp 'markdown--unhex-url-string)
            (markdown--unhex-url-string address)
          address)))
     (url
      (let ((start (if (eq (char-after begin) ?<) (1+ begin) begin)))
        (emacsvox-aural-source-substring start (+ start (length url))))))))

(defun emacsvox-markdown--link-text (&optional origin)
  "Return the selected link's label, or its destination when unlabeled.
Ignore a move from ORIGIN into the URL of the same link."
  (save-match-data
    (if (markdown-wiki-link-p)
        ;; Wiki link groups 3 and 5 are the two sides of the separator.
        (let ((group (if (or markdown-wiki-link-alias-first
                             (not (match-beginning 5))) 3 5)))
          (emacsvox-markdown--link-label (match-beginning group) (match-end group)))
      (let* ((link (markdown-link-at-pos (point)))
             (text (nth 2 link))
             ;; An image starts with ![ and an ordinary link with [.
             (start (and text (+ (car link) (if (nth 6 link) 2 1))))
             (label (when start
                      (string-trim
                       (emacsvox-markdown--link-label start (+ start (length text)))))))
        (when (and (car link)
                   (not (and origin (<= (car link) origin) (< origin (cadr link)))))
          (or (and label (not (string-empty-p label)) label)
              (emacsvox-markdown--link-target link start)
              "Unnamed link"))))))

(defun emacsvox-markdown--link-stop (begin end)
  "Find a position from BEGIN to END where following opens this link.
Return the position paired with a label override for overlapping references."
  ;; The preceding link can own the opening bracket and the whole label.
  ;; A following wiki link can own the closing character.  Check against
  ;; the same parser as the command that follows the link.
  (save-excursion
    (save-match-data
      (or (cl-loop for pos in (list begin (1- end) (- end 2))
                   do (goto-char pos)
                   when (equal begin (cond ((markdown-wiki-link-p) (match-beginning 1))
                                           ((markdown-link-p) (car (markdown-link-at-pos pos)))))
                   return (cons pos nil))
          ;; In [One][id][Two][][[Three]], [id][Two] has the same
          ;; destination as [Two][].  Use the actual label for speech.
          (when (and (eq (char-after begin) ?\[)
                     (eq (char-before end) ?\]) (eq (char-after (- end 2)) ?\[))
            (goto-char (- end 2))
            (when (and (markdown-link-p)
                       (equal (nth 4 (markdown-link-at-pos (point)))
                              (buffer-substring-no-properties (1+ begin) (- end 3))))
              (cons (point) (emacsvox-markdown--link-label (1+ begin) (- end 3)))))))))

(defun emacsvox-markdown--adjacent-link (origin forward)
  "Find a link beside another link in the requested direction from ORIGIN.
Scan the current line in document order, even for a backwards search.
FORWARD is non-nil for the next link."
  (save-excursion
    (save-match-data
      (beginning-of-line)
      (let ((end (line-end-position)) previous candidate adjacent)
        (when (and (save-excursion
                     (re-search-forward
                      (rx (any "]>)") (or "[" "![" "<" (seq (any " \t\n") "[[")))
                      (min (point-max) (+ end 3)) t))
                   (not (markdown-code-block-at-point-p)))
          (let ((regexp (markdown-make-regex-link-generic)))
            (while (and (< (point) end) (not (and forward candidate))
                        (re-search-forward regexp end t))
              (let* ((begin (or (match-beginning 1) (match-beginning 0)))
                     (open (match-beginning 5))
                     ;; The regexp ends at the first closing parenthesis.
                     (finish (or (and open (eq (char-after open) ?\()
                                      (eq (char-before (point)) ?\))
                                      (ignore-errors (scan-sexps open 1)))
                                 (point))))
                (when (if forward (> begin origin) (<= finish origin))
                  (setq candidate (cons begin (point))
                        adjacent (or (and previous (<= (match-beginning 0) previous))
                                     (save-excursion
                                       (goto-char finish)
                                       (looking-at-p (rx (or "[" "![" "<"
                                                             (seq (any " \t\n") "[["))))))))
                ;; Wiki links include the preceding character in the match.
                (setq previous finish)
                (goto-char (1- finish))))))
        (when adjacent
          (emacsvox-markdown--link-stop (car candidate) (cdr candidate)))))))

(defun emacsvox-markdown--navigate-link (forward original arguments)
  "Call ORIGINAL with ARGUMENTS and present a link in the requested direction.
FORWARD is non-nil for the next link."
  (let* ((start (point))
         (native (apply original arguments))
         (stop (or (save-excursion
                     (goto-char start)
                     (emacsvox-markdown--adjacent-link start forward))
                   ;; A wiki link can claim the previous line's newline.
                   (when (and forward (> (point) start) (bolp) (looking-at-p (rx "[[")))
                     (save-excursion
                       (forward-line -1)
                       (emacsvox-markdown--adjacent-link start forward)))
                   (unless (<= (line-beginning-position) start (line-end-position))
                     (emacsvox-markdown--adjacent-link start forward))))
         (result (if stop (goto-char (car stop)) native))
         (text (and (if forward (> (point) start) (< (point) start))
                    (or (cdr stop)
                        (emacsvox-markdown--link-text (and forward (not stop) start))))))
    (if text
        (progn
          ;; View mode can otherwise move off hidden markup after the
          ;; command and land on a different link than the one spoken.
          (when stop (setq disable-point-adjustment t))
          (emacsvox-markdown--submit-text
           (if (string-blank-p text) "Empty link" text)
           '(:role markdown-link :events (markdown-link-navigated)
             :markdown-navigation-kind structural)
           'navigation)
          result)
      ;; At the end of a buffer the next-link command can move backwards
      ;; to the beginning of the link it was trying to leave.
      (goto-char start)
      (emacsvox-markdown--submit-text
       (if forward "No next link" "No previous link")
       '(:role markdown-content :events (operation-failed)
         :markdown-navigation-kind structural)
       'navigation)
      nil)))

(cl-loop
 for target in
 '(markdown-next-link markdown-previous-link)
 for advice-function = (intern (format "emacsvox--advice-%s-around" target))
 do
 (eval
  `(defun ,advice-function (original &rest arguments)
     "Present a link reached by ORIGINAL or describe the boundary."
     (if (ems-interactive-p ',target)
         (emacsvox-markdown--navigate-link ,(eq target 'markdown-next-link) original arguments)
       (apply original arguments))))
 (push (list target :around advice-function) emacsvox-markdown--advice))

(defvar voice-setup-local-map)

(defun emacsvox--advice-markdown-reference-links-buffer-return (buffer)
  "Use the source document's voice settings in the reference list BUFFER.
Copy local overrides before Markdown creates its buttons.  A later
change in the list must leave the source document alone."
  (let ((enabled voice-lock-mode)
        (faces voice-setup-local-map)
        (suppressed emacsvox-aural-suppressed-personalities))
    (with-current-buffer buffer
      (setq-local voice-lock-mode enabled
                  voice-setup-local-map (and faces (copy-hash-table faces))
                  emacsvox-aural-suppressed-personalities
                  (and suppressed (copy-hash-table suppressed)))))
  buffer)

(push '(markdown-reference-links-buffer
        :filter-return emacsvox--advice-markdown-reference-links-buffer-return)
      emacsvox-markdown--advice)

(defun emacsvox-markdown--label-source (start end)
  "Keep the spelling and speech mask for a label from START to END.
The speech copy can already contain stars in place of protected letters."
  (cons (buffer-substring start end) (emacsvox-aural--source-masks start end)))

(defun emacsvox-markdown--restore-label (start source)
  "Restore explicit voices and masks on a copy of SOURCE at START.
Leave highlighting, folding and button actions to the destination."
  (when source
    (let* ((text (car source))
           (end (+ start (length text))))
      (when (and (<= (point-min) start end (point-max))
                 (string-equal-ignore-case text (buffer-substring-no-properties start end)))
        (emacsvox--restore-inserted-masks start (cdr source))
        (emacsvox--restore-inserted-voices start end text)))))

(declare-function markdown-table-at-point-p "markdown-mode")
(declare-function markdown-table-begin "markdown-mode")
(declare-function markdown-table-end "markdown-mode")
(declare-function markdown-table-get-column "markdown-mode")

(defvar emacsvox-markdown--table-operation nil
  "Last table operation within the current interactive Markdown command.")

(defvar emacsvox-markdown--keeping-table-properties nil
  "Non-nil when a column move also runs alignment.")

(defun emacsvox-markdown--marked-range-p (start end)
  "Check START to END for explicit voices and masks that must survive an edit."
  (or (seq-some (lambda (property) (text-property-not-all start end property nil))
                '(personality secret emacsvox-aural--password-source emacsvox--overlay-secret))
      (seq-some (lambda (overlay) (overlay-get overlay 'secret)) (overlays-in start end))))

(defun emacsvox-markdown--literal-pipe-p ()
  "Does Markdown treat the pipe at point as part of the current value?"
  (or (eq (char-before) ?\\)
      (and (bound-and-true-p markdown-enable-wiki-links)
           (save-match-data
             (and (thing-at-point-looking-at markdown-regex-wiki-link)
                  (< (match-beginning 1) (point) (match-end 1)))))))

(defun emacsvox-markdown--table-value-spans ()
  "Return the raw cells on this line without their alignment padding."
  (mapcar
   (lambda (span)
     (goto-char (car span))
     (skip-chars-forward " \t" (cdr span))
     (let ((start (point)))
       (goto-char (cdr span))
       (skip-chars-backward " \t" start)
       (cons start (point))))
   (emacsvox-table-reader--pipe-spans
    (line-beginning-position) (line-end-position) #'emacsvox-markdown--literal-pipe-p)))

(defun emacsvox-markdown--marked-cells (start end swap)
  "Record affected cells between START and END before Markdown rewrites them.
SWAP is the first column exchanged, counting from one, or
`transpose' for an exchange of rows and columns without separators."
  (when (emacsvox-markdown--marked-range-p start end)
    (save-excursion
      (goto-char start)
      (let ((row 0) (transpose (eq swap 'transpose)) cells)
        (while (< (point) end)
          (unless (and transpose (emacsvox-markdown--table-separator-p
                                  (buffer-substring-no-properties (point) (line-end-position))))
            (cl-loop
             for (from . to) in (when (emacsvox-markdown--marked-range-p (point) (line-end-position))
                                  (emacsvox-markdown--table-value-spans))
             for col from 1
             when (and (< from to) (emacsvox-markdown--marked-range-p from to))
             do (push (list (if transpose (1- col) row)
                            (cond (transpose (1+ row))
                                  ((eq col swap) (1+ col))
                                  ((eq (1- col) swap) (1- col))
                                  (t col))
                            (copy-marker from)
                            (emacsvox-markdown--label-source from to)) cells))
            (cl-incf row))
          (forward-line 1))
        (if transpose (seq-sort-by #'car #'< cells) (nreverse cells))))))

(defun emacsvox-markdown--restore-cells (start cells)
  "Return explicit voices and masks to matching CELLS below START."
  (save-excursion
    (goto-char start)
    (let ((row 0) spans)
      (pcase-dolist (`(,line ,col ,origin ,source) cells)
        (unless (and spans (= row line))
          (forward-line (- line row))
          (setq row line spans (emacsvox-markdown--table-value-spans)))
        ;; If the marker is still at this value, the cell was untouched.
        ;; Leave its temporary overlays alone.
        (when-let* ((span (nth (1- col) spans))
                    ((/= origin (car span)))
                    ((= (length (car source)) (- (cdr span) (car span)))))
          (emacsvox-markdown--restore-label (car span) source))))))

(defun emacsvox-markdown--keep-table-properties (original args &optional swap)
  "Run ORIGINAL with ARGS, retaining speech marks through alignment or SWAP.
Markdown rebuilds uneven rows and swapped cells from plain strings."
  (if (or emacsvox-markdown--keeping-table-properties (not (markdown-table-at-point-p)))
      (apply original args)
    (let* ((emacsvox-markdown--keeping-table-properties t)
           (start (markdown-table-begin))
           (cells (save-match-data
                    (emacsvox-markdown--marked-cells start (markdown-table-end) swap)))
           (tick (buffer-chars-modified-tick)))
      (unwind-protect (apply original args)
        (when (and cells (/= tick (buffer-chars-modified-tick)))
          (save-match-data (emacsvox-markdown--restore-cells start cells)))))))

(defun emacsvox--advice-markdown--table-line-to-columns-around (original line)
  "Keep wiki links and short final values intact when ORIGINAL parses LINE.
Some Markdown versions compare a buffer position with a string length.
Accept the result with an explicit closing pipe only if the parser
adds exactly the missing value and leaves every other cell alone."
  (cond
   ((not emacsvox-markdown--keeping-table-properties) (funcall original line))
   ;; Markdown parses each line in a temporary buffer, losing local
   ;; wiki link support.  Use the same spans as the table reader.
   ((or (and (string-search "[[" line) (string-search "]]" line))
        ;; Transpose strips the face that protects literal pipes in code.
        (and (eq emacsvox-markdown--table-operation 'transpose)
             (string-search "`" line)))
    (let ((wiki (bound-and-true-p markdown-enable-wiki-links)))
      (with-temp-buffer
        (insert line)
        (let ((markdown-enable-wiki-links wiki))
          (mapcar (lambda (span) (buffer-substring-no-properties (car span) (cdr span)))
                  (emacsvox-markdown--table-value-spans))))))
   (t
    (let ((cells (funcall original line)))
      (if (string-match-p "|[ \t]*[^| \t\n]\\'" line)
          (let ((closed (save-match-data (funcall original (concat line " |")))))
            (if (equal closed (append cells (list (substring-no-properties line -1))))
                closed
              cells))
        cells)))))

(push '(markdown--table-line-to-columns :around
        emacsvox--advice-markdown--table-line-to-columns-around)
      emacsvox-markdown--advice)

(defun emacsvox-markdown--transpose-source (begin end)
  "Read the raw data rows between BEGIN and END, without formatting markup."
  (emacsvox-table-reader--source-cell
   (cons begin end) #'emacsvox-markdown--literal-pipe-p
   #'identity #'emacsvox-markdown--table-separator-p))

(defun emacsvox-markdown--prepare-transpose (table)
  "Give Markdown a rectangular TABLE with unambiguous row boundaries.
Transpose takes its width from the first row and starts replacing
text at the first pipe.  It only recognises separators starting
with a pipe immediately followed by a dash or colon."
  (let* ((rows (plist-get table :rows))
         (width (plist-get table :column-count))
         (begin (car (plist-get table :region)))
         (end (cdr (plist-get table :region))))
    (when (or (/= width (length (car rows)))
              (save-excursion
                (goto-char begin)
                (catch 'irregular
                  (while (< (point) end)
                    (unless (and (looking-at-p "[ \t]*|")
                                 (eq (looking-at-p "[ \t]*|[-:]")
                                     (emacsvox-markdown--table-separator-p
                                      (buffer-substring-no-properties
                                       (point) (line-end-position)))))
                      (throw 'irregular t))
                    (forward-line 1))
                  nil)))
      (goto-char begin)
      (let ((indent (buffer-substring-no-properties begin (progn (back-to-indentation) (point)))))
        (delete-region begin end)
        (dolist (row rows)
          (let ((padded (append row (make-list (- width (length row)) ""))))
            (insert indent "| " (string-join padded " | ") " |\n"))))
      (goto-char begin)
      (forward-line (plist-get table :row-index))
      (goto-char (car (nth (plist-get table :column-index)
                           (emacsvox-markdown--table-value-spans)))))))

(defun emacsvox-markdown--transpose (original args)
  "Preserve values and their speech marks when ORIGINAL transposes with ARGS."
  (if-let* (((eq emacsvox-markdown--table-operation 'transpose))
            ((markdown-table-at-point-p))
            (begin (markdown-table-begin))
            (end (markdown-table-end))
            (table (emacsvox-markdown--transpose-source begin end)))
      (let ((emacsvox-markdown--keeping-table-properties t)
            (cells (emacsvox-markdown--marked-cells begin end 'transpose))
            (origin (point)) done)
        (unwind-protect
            (prog1 (atomic-change-group
                     (emacsvox-markdown--prepare-transpose table)
                     (prog1 (apply original args)
                       (emacsvox-markdown--restore-cells begin cells)))
              (setq done t))
          (unless done (goto-char origin))))
    (apply original args)))

(defun emacsvox--advice-markdown-table-transpose-around (original &rest args)
  "Follow the cell transposed by ORIGINAL with ARGS."
  (emacsvox-markdown--table-command
   'markdown-table-transpose 'transpose
   (lambda () (emacsvox-markdown--transpose original args))))

(push '(markdown-table-transpose :around emacsvox--advice-markdown-table-transpose-around)
      emacsvox-markdown--advice)

(define-error 'emacsvox-markdown--not-at-table "Not at a table" 'user-error)

(defun emacsvox--advice-markdown-table-align-around (original &rest args)
  "Keep voices and masks in rows realigned by ORIGINAL with ARGS."
  (cond
   ((markdown-table-at-point-p)
    (emacsvox-markdown--table-command
     'markdown-table-align 'align
     (lambda () (emacsvox-markdown--keep-table-properties original args))))
   ;; On prose, direct alignment can overwrite the next line.
   ((ems-interactive-p 'markdown-table-align) (signal 'emacsvox-markdown--not-at-table nil))
   (t (apply original args))))

(defun emacsvox--advice-markdown-table-move-column-around (original &rest args)
  "Track both columns exchanged by ORIGINAL with ARGS."
  (emacsvox-markdown--table-command
   'markdown-table-move-column 'move-column
   (lambda ()
     (emacsvox-markdown--keep-table-properties
      original args (- (markdown-table-get-column) (if (car args) 1 0))))))

(push '(markdown-table-align :around emacsvox--advice-markdown-table-align-around)
      emacsvox-markdown--advice)
(push '(markdown-table-move-column :around emacsvox--advice-markdown-table-move-column-around)
      emacsvox-markdown--advice)

(defun emacsvox--advice-markdown-insert-link-button-around (original link oldbuf)
  "Keep speech properties on the label ORIGINAL copies from OLDBUF for LINK."
  ;; Markdown records the start of the link, including the image prefix.
  (let ((start (point))
        (source
         (with-current-buffer oldbuf
           (let* ((pos (nth 1 link))
                  (from (+ pos (if (eq (char-after pos) ?!) 2 1)))
                  (to (+ from (length (car link)))))
             (when (<= (point-min) from to (point-max))
               (emacsvox-markdown--label-source from to))))))
    (prog1 (funcall original link oldbuf)
      (emacsvox-markdown--restore-label start source))))

(push '(markdown-insert-link-button :around emacsvox--advice-markdown-insert-link-button-around)
      emacsvox-markdown--advice)

(defun emacsvox--advice-markdown-insert-reference-definition-around (original label &rest args)
  "Retain speech properties if ORIGINAL creates a definition from the link here.
LABEL and ARGS are the unmodified arguments to ORIGINAL."
  ;; With no URL, Markdown leaves point after the new label and colon.
  ;; A shorthand link uses the link text itself as its label.
  (let ((source
         (and (null (car args))
              (save-match-data
                (when (looking-at markdown-regex-link-reference)
                  (let ((group (if (= (match-beginning 6) (match-end 6)) 3 6)))
                    (emacsvox-markdown--label-source
                     (match-beginning group) (match-end group))))))))
    (prog1 (apply original label args)
      (emacsvox-markdown--restore-label (1+ (line-beginning-position)) source))))

(push '(markdown-insert-reference-definition
        :around emacsvox--advice-markdown-insert-reference-definition-around)
      emacsvox-markdown--advice)

(defun emacsvox-markdown--read-jump (&optional item)
  "Announce a structural jump, giving the list item precedence for an ITEM move."
  (let* ((code (emacsvox-markdown--code-at-point))
         (box (and item code (emacsvox-markdown--task-start)))
         (facts
          (if code
              ;; A sample checkbox can be a live button.  Its own sound
              ;; identifies the destination without announcing a task.
              (emacsvox-markdown--code-facts
               code (if (and box (button-at box))
                        'focus-entered
                      'markdown-structure-navigated)
               'structural)
            (emacsvox-markdown--prose-facts 'markdown-structure-navigated 'structural item))))
    (if (and emacsvox-markdown-reading-mode (not code))
        (emacsvox-markdown--speak-line-clean facts)
      (emacsvox-markdown--present-current-line facts 'navigation))))

(defvar emacsvox-markdown--following-link nil
  "How the current interactive command followed its link.")

(defun emacsvox--advice-markdown--browse-url-after (url)
  "Record when Markdown's own file opener discards a section in URL.
A custom handler can follow the section without calling this function."
  (when emacsvox-markdown--following-link
    (save-match-data
      (let ((parsed (url-generic-parse-url url)))
        (setq emacsvox-markdown--following-link
              (if (and (not (url-fullness parsed))
                       (not (string-empty-p (or (url-target parsed) ""))))
                  'section-skipped
                'opened))))))

(push '(markdown--browse-url :after emacsvox--advice-markdown--browse-url-after)
      emacsvox-markdown--advice)

(defun emacsvox-markdown--follow-link (original arguments)
  "Follow a link with ORIGINAL and ARGUMENTS, then describe its destination."
  (let ((source (window-buffer)) (origin (window-point))
        (emacsvox-markdown--following-link 'pending))
    (prog1 (apply original arguments)
      ;; A custom handler can work in a buffer it never displays.
      (with-current-buffer (window-buffer)
        (let ((name (unless (eq source (current-buffer))
                      (emacsvox-aural--spoken-buffer-name))))
          (cond
           ((eq emacsvox-markdown--following-link 'section-skipped)
            (emacsvox-markdown--submit-text
             (concat (when name (concat name ". ")) "Section link not followed")
             (list :role 'markdown-link :markdown-navigation-kind 'structural
                   :events (if name '(focus-entered operation-failed) '(operation-failed)))
             'navigation))
           (name
            (emacsvox-markdown--submit-text name '(:event focus-entered) 'navigation))
           ((and (eq emacsvox-markdown--following-link 'pending)
                 (/= origin (window-point)))
            (emacsvox-markdown--read-jump))))))))

;; Link commands call file-opening functions noninteractively, so their usual
;; buffer-change feedback does not run.  Consume the outer command's marker
;; before following nested links to announce the destination only once.
(cl-loop
 for target in
 '(markdown-follow-thing-at-point markdown-follow-link-at-point
   markdown-follow-wiki-link-at-point)
 for advice-function = (intern (format "emacsvox--advice-%s-around" target))
 do
 (eval
  `(defun ,advice-function (original &rest arguments)
     "Describe the result of following a Markdown link."
     (if (or (ems-interactive-p ',target) (ems-interactive-p 'markdown-do))
         (emacsvox-markdown--follow-link original arguments)
       (apply original arguments))))
 (push (list target :around advice-function) emacsvox-markdown--advice))

(defvar emacsvox--message-presenter)

(defun emacsvox-markdown--present-reference-button (button)
  "Read the first reference BUTTON and its line number as one destination."
  (let ((line (emacsvox-aural--feedback-copy
               (emacsvox-aural-source-substring (line-beginning-position)
                                                (line-end-position)) t)))
    ;; The movement cue already identifies the selected button.
    (remove-text-properties 0 (length line) '(auditory-icon nil) line)
    (put-text-property 0 (length line) emacsvox-aural-object-property
                       (list 'button (button-start button) (button-end button)) line)
    (emacsvox-markdown--submit-text
     line '(:role button :events (markdown-structure-navigated)) 'navigation)))

(defun emacsvox-markdown--jump (target original arguments)
  "Read the destination of TARGET when ORIGINAL moves with ARGUMENTS.
The context command delegates to the same reference and footnote commands."
  (let ((direct (ems-interactive-p target)))
    (if (not (or direct (ems-interactive-p 'markdown-do)))
        (apply original arguments)
      (let* ((source (current-buffer)) (origin (point))
             (tick (buffer-chars-modified-tick))
             (outer (bound-and-true-p emacsvox--message-presenter))
             ;; Multiple references open a View buffer.  Keep the visual
             ;; help message without speaking over its first result.
             (emacsvox--message-presenter
              (lambda (args value)
                (or (and (eq target 'markdown-reference-goto-link)
                         (stringp value) (string-prefix-p "View mode: " value))
                    (and outer (funcall outer args value))))))
        (prog1 (apply original arguments)
          (cond
           ((not (eq source (current-buffer)))
            (when-let* ((button (button-at (point))))
              (emacsvox-markdown--present-reference-button button)))
           ((and (eq target 'markdown-reference-goto-definition)
                 (/= tick (buffer-chars-modified-tick)))
            ;; Both commands leave point ready for the missing address.
            (let ((line (emacsvox-aural-source-substring
                         (line-beginning-position) (line-end-position))))
              (emacsvox-markdown--submit-text
               (concat "Definition created. "
                       (or (and emacsvox-markdown-reading-mode
                                (emacsvox-markdown--definition-text line nil))
                           line))
               '(:role markdown-link :events (object-changed)) 'edit)))
           ((and direct (eq target 'markdown-reference-goto-definition)
                 (= origin (point)))
            (emacsvox-markdown--submit-text
             "No reference link" '(:role markdown-content :events (operation-failed)
                                   :markdown-navigation-kind structural)
             'navigation))
           ((/= origin (point)) (emacsvox-markdown--read-jump))))))))

(cl-loop
 for target in '(markdown-reference-goto-definition markdown-reference-goto-link
                 markdown-footnote-goto-text markdown-footnote-return)
 for advice-function = (intern (format "emacsvox--advice-%s-around" target))
 do
 (eval
  `(defun ,advice-function (original &rest arguments)
     "Read the reference or footnote reached by ORIGINAL with ARGUMENTS."
     (emacsvox-markdown--jump ',target original arguments)))
 (push (list target :around advice-function) emacsvox-markdown--advice))

;;;  Advice editing/movement commands:

(defvar emacsvox-markdown--cutting nil
  "Non-nil when a nested footnote cut still needs its own change group.")

(defun emacsvox-markdown--speech-overlays ()
  "Remember speech and visibility marks that can collapse on deletion."
  (cl-loop for ov in (overlays-in (point-min) (point-max))
           when (or (overlay-get ov 'secret) (overlay-get ov 'personality)
                    (overlay-get ov 'invisible))
           collect (list ov (overlay-start ov) (overlay-end ov)
                         (alist-get ov (bound-and-true-p emacsvox--secret-overlays)))))

(defun emacsvox-markdown--restore-overlays (overlays)
  "Restore OVERLAYS when the original text is back in place."
  (pcase-dolist (`(,overlay ,start ,end ,token) overlays)
    (unless (and (equal start (overlay-start overlay))
                 (equal end (overlay-end overlay)))
      (move-overlay overlay start end)
      ;; An evaporating overlay gets a new identity on restoration.
      (when token (emacsvox--refresh-overlay-secrets start end token)))))

(defun emacsvox-markdown--protect-cut (original arguments)
  "Undo a refused or incomplete cut if ORIGINAL fails with ARGUMENTS."
  ;; Markdown deletes the marker before finding and deleting the
  ;; definition.  Undo alone can leave a collapsed speech overlay.
  (let ((origin (point))
        (overlays (emacsvox-markdown--speech-overlays))
        done)
    (unwind-protect
        (prog1 (atomic-change-group (apply original arguments))
          (setq done t))
      (unless done
        (goto-char origin)
        (emacsvox-markdown--restore-overlays overlays)))))

(defun emacsvox-markdown--cut (target original arguments)
  "Confirm the text removed by interactive TARGET via ORIGINAL and ARGUMENTS."
  (if (not (ems-interactive-p target))
      (if (and emacsvox-markdown--cutting (eq target 'markdown-footnote-kill))
          (emacsvox-markdown--protect-cut original arguments)
        (apply original arguments))
    (let* ((size (buffer-size))
           (protect (or kill-transform-function (eq target 'markdown-footnote-kill)))
           (emacsvox-markdown--cutting (not protect))
           ;; Some cuts have already deleted the text by the time the
           ;; copy filter runs.  Check for refusal inside the change group.
           (run (lambda ()
                  (let ((copy (emacsvox--observe-copy original arguments nil 'declined)))
                    (when (eq (cdr copy) 'declined)
                      (user-error "Markdown cut cancelled. Nothing copied"))
                    copy)))
           (copy (if protect (emacsvox-markdown--protect-cut run nil) (funcall run)))
           (count (- size (buffer-size))))
      (when (and (> count 0) (stringp (cdr copy)))
        (emacsvox--speak-region-result
         (format "Cut %d character%s" count (if (= count 1) "" "s"))
         'edit 'deletion 'delete-object 'cut))
      (car copy))))

(cl-loop
 for target in '(markdown-kill-thing-at-point markdown-kill-block
                 markdown-kill-outline markdown-footnote-kill)
 for advice-function = (intern (format "emacsvox--advice-%s-around" target))
 do
 (eval
  `(defun ,advice-function (original &rest arguments)
     "Present the Markdown cut by ORIGINAL with ARGUMENTS."
     (emacsvox-markdown--cut ',target original arguments)))
 (push (list target :around advice-function) emacsvox-markdown--advice))

(defun emacsvox--advice-markdown-outdent-or-delete-around (original &rest arguments)
  "Present the deletion or outdent made by ORIGINAL with ARGUMENTS."
  (if (not (eq ems--interactive-fn-name 'markdown-outdent-or-delete))
      (apply original arguments)
    (let* ((count (prefix-numeric-value (car arguments)))
           (region (use-region-p))
           (selection (and region delete-active-region (= count 1)))
           (indentation (current-indentation))
           (at-indent (and (not region) (> indentation 0)
                           (= (current-column) indentation))))
      (emacsvox--deletion-around
       'markdown-outdent-or-delete original arguments nil
       (lambda (removed)
         (let* ((outdent (and at-indent (< (current-indentation) indentation)))
                (text (cond (selection "Deleted selection")
                            (outdent "Outdented")
                            (t (emacsvox--deletion-text removed))))
                (facts (emacsvox-markdown--merge-facts
                        (emacsvox-markdown-facts-at-point (and outdent 'object-changed))
                        '(:edit-operation deletion))))
           (if text
               (emacsvox-markdown--submit-text text facts 'edit)
             (emacsvox-markdown--submit-actions facts 'edit))))))))

(push '(markdown-outdent-or-delete :around emacsvox--advice-markdown-outdent-or-delete-around)
      emacsvox-markdown--advice)

(defun emacsvox-markdown--command-presentation (command)
  "Return the event and occasion for Markdown COMMAND."
  (cond
   ((eq command 'markdown-edit-code-block)
    '(markdown-code-edit-opened . state-change))
   ((eq command 'markdown-cycle)
    (cond
     (current-prefix-arg '(visibility-changed . state-change))
     ((emacsvox-markdown--at-table-row-p)
      '(markdown-structure-navigated . navigation))
     ((emacsvox-markdown--heading-data)
      '(visibility-changed . state-change))
     (t '(object-changed . edit))))
   ((eq command 'markdown-shifttab)
    (if (emacsvox-markdown--at-table-row-p)
        '(markdown-structure-navigated . navigation)
      '(visibility-changed . state-change)))
   ((memq command '(markdown-indent-region markdown-blockquote-region))
    '(object-changed . edit))
   ((string-match-p
     "\\`markdown-\\(?:edit\\|enter\\|indent\\|insert\\|move\\|promote\\|demote\\)"
     (symbol-name command))
    '(object-changed . edit))
   (t '(markdown-structure-navigated . navigation))))

(defun emacsvox-markdown--present-command (command)
  "Present the ordinary Markdown object reached by COMMAND."
  (pcase-let ((`(,event . ,occasion) (emacsvox-markdown--command-presentation command)))
    (emacsvox-markdown--present-current-line
     (emacsvox-markdown-facts-at-point event 'structural) occasion)))

(defun emacsvox-markdown--cycle-target (command)
  "Return the heading or `document' for COMMAND, excluding table moves and edits."
  (cond
   ((eq command 'markdown-shifttab)
    (unless (markdown-table-at-point-p) 'document))
   ((eq command 'markdown-cycle)
    (cond (current-prefix-arg 'document)
          ((markdown-on-heading-p) (emacsvox-markdown--heading-data))))))

(defun emacsvox-markdown--cycle-document ()
  "Report the visible heading levels without reading an unrelated line."
  ;; Markdown calls the all-headings view OVERVIEW and the top level CONTENTS.
  (let* ((headings (save-excursion
                     (save-match-data
                       (goto-char (point-min))
                       (or (outline-on-heading-p t) (outline-next-heading)))))
         (view (cond ((not headings) "No heading here")
                     ((eq markdown-cycle-global-status 2) "All headings")
                     ((eq markdown-cycle-global-status 3) "Top level headings")
                     (t "All text"))))
    (emacsvox-aural-submit
     view :module 'markdown :occasion 'state-change
     :delivery-policy 'replaceable :interruption-policy 'lane
     :facts (if headings '(:role markdown-content :events (visibility-changed))
              '(:role markdown-content :events (operation-failed)))
     :compatibility-actions
     (when headings
       (list (emacsvox-aural-compatibility-icon
              (if (eq markdown-cycle-global-status 1) 'open-object 'close-object)))))))

(defun emacsvox-markdown--cycle-view (target run)
  "Perform RUN and report the resulting view of TARGET once."
  (let ((before (unless (eq target 'document)
                  (emacsvox-markdown--heading-view target))))
    ;; From a Setext underline, Markdown Mode can search backward
    ;; past its own title and fold an earlier section.
    (when (and (consp target) (plist-get target :underline))
      (goto-char (emacsvox-markdown--heading-start target)))
    (prog1 (let ((emacsvox-speak-messages nil)) (funcall run))
      (if (eq target 'document) (emacsvox-markdown--cycle-document)
        (let* ((heading (emacsvox-markdown--heading-data))
               (after (emacsvox-markdown--heading-view heading))
               (changed (not (eq before after)))
               (description (cond
                             ((not markdown-cycle-subtree-status) "No content")
                             ((eq after 'hide-all) "Folded")
                             ((eq after 'headings-only) "Child headings")
                             (t "All text"))))
          (emacsvox-aural-submit
           (emacsvox-markdown--identify-heading
            (concat (emacsvox-markdown--get-heading-info) " " description) heading)
           :module 'markdown :occasion 'state-change
           :delivery-policy 'replaceable :interruption-policy 'lane
           :facts (emacsvox-markdown-facts-at-point
                   (and changed 'visibility-changed) 'structural)))))))

(defun emacsvox-markdown--table-command (command operation run)
  "Call RUN for COMMAND, recording any actual table OPERATION.
Tab can call the next cell command, which can insert a row.
Wait for the outer command to finish positioning point before speaking."
  ;; At the edges Markdown inserts an ordinary newline.  Point can
  ;; still be in the original row after inserting a line above it.
  (when (and (eq command 'markdown-table-next-row)
             (or (looking-at-p "[ \t]*$")
                 (save-excursion (skip-chars-backward " \t") (bolp))))
    (setq operation 'newline))
  (cond
   ;; The editor may finish a table command by aligning the result.
   ((and operation emacsvox-markdown--table-operation
         (not (memq operation '(align transpose))))
    (setq emacsvox-markdown--table-operation operation)
    (funcall run))
   ((not (ems-interactive-p command)) (funcall run))
   (t
    (if-let* ((target (emacsvox-markdown--cycle-target command)))
        (emacsvox-markdown--cycle-view target run)
      (let ((emacsvox-markdown--table-operation (or operation 'pending))
            (tick (buffer-chars-modified-tick)))
        (prog1 (funcall run)
          (let ((result emacsvox-markdown--table-operation))
            (cond
             ((eq result 'pending) (emacsvox-markdown--present-command command))
             ((eq result 'newline) (emacsvox-markdown--present-command 'markdown-enter-key))
             ((eq result 'navigate)
              (unless (emacsvox-markdown--present-table-result nil)
                (emacsvox-markdown--present-command command)))
             ((/= tick (buffer-chars-modified-tick))
              (emacsvox-markdown--present-table-result result))))))))))

(cl-loop
 for (target operation) in
 '((markdown-cycle) (markdown-shifttab) (markdown-enter-key)
   (markdown-move-up) (markdown-move-down) (markdown-promote) (markdown-demote)
   (markdown-table-next-row navigate)
   (markdown-table-forward-cell navigate)
   (markdown-table-backward-cell navigate)
   (markdown-table-insert-row insert-row)
   (markdown-table-delete-row delete-row)
   (markdown-table-insert-column insert-column)
   (markdown-table-delete-column delete-column)
   (markdown-table-move-row move-row)
   (markdown-table-move-row-up move-row)
   (markdown-table-move-row-down move-row)
   (markdown-table-move-column-left move-column)
   (markdown-table-move-column-right move-column))
 for advice-function = (intern (format "emacsvox--advice-%s-around" target))
 do
 (eval
  `(defun ,advice-function (original &rest args)
     "Follow the Markdown command that ORIGINAL runs with ARGS."
     (emacsvox-markdown--table-command
      ',target ',operation (lambda () (apply original args)))))
 (push (list target :around advice-function) emacsvox-markdown--advice))

(cl-loop
 for target in
 '(markdown-backward-block markdown-backward-page
   markdown-beginning-of-list markdown-beginning-of-text-block
   markdown-edit-code-block markdown-end-of-list
   markdown-end-of-text-block markdown-forward-block markdown-forward-page
   markdown-insert-kbd markdown-insert-strike-through
   markdown-demote-subtree markdown-demote-list-item
   markdown-promote-subtree markdown-move-subtree-up markdown-move-subtree-down
   markdown-backward-paragraph markdown-beginning-of-defun
   markdown-insert-footnote markdown-insert-code
   markdown-insert-bold markdown-insert-blockquote
   markdown-forward-paragraph
   markdown-end-of-defun markdown-insert-gfm-code-block
   markdown-insert-header markdown-insert-header-atx-1
   markdown-insert-header-atx-2 markdown-insert-header-atx-3
   markdown-insert-header-atx-4 markdown-insert-header-atx-5
   markdown-insert-header-atx-6 markdown-insert-header-dwim
   markdown-insert-header-setext-1 markdown-insert-header-setext-2
   markdown-insert-header-setext-dwim
   markdown-insert-hr markdown-insert-image
   markdown-insert-italic markdown-insert-link
   markdown-insert-list-item markdown-insert-pre
   markdown-insert-reference-image
   markdown-insert-uri markdown-insert-wiki-link
   markdown-move-list-item-down markdown-move-list-item-up
   markdown-indent-line markdown-indent-region markdown-blockquote-region
   markdown-promote-list-item)
 for advice-function = (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
 `(defun ,advice-function (&rest _)
     "Present the Markdown object affected by this command."
     (when (ems-interactive-p ',target)
       (emacsvox-markdown--present-command ',target))))
 (push (list target :after advice-function) emacsvox-markdown--advice))

(defun emacsvox-markdown--present-task-change (start &optional added)
  "Read the changed checkbox and item at START, even from a continuation.
ADDED distinguishes a new checkbox from a change to an existing one."
  (save-excursion
    (save-match-data
      (goto-char start)
      (when (and (looking-at markdown-regex-list) (match-beginning 4))
        (let* ((box (1+ (match-beginning 4)))
               (body (match-end 4))
               (event (if added 'object-changed 'state-changed))
               (facts (emacsvox-markdown--prose-facts event nil))
               (state (plist-get facts :markdown-task-state))
               (label (if added "Checkbox added" (capitalize (symbol-name state))))
               (item (emacsvox-aural-source-substring body (line-end-position))))
          ;; A new box can fall inside the item's mask.  Only a spoken
          ;; checkbox state represents the character inside the box.
          (unless added
            (let ((source (emacsvox-aural-source-substring box (1+ box))))
              (set-text-properties 0 (length label) (text-properties-at 0 source) label)
              (remove-text-properties 0 (length label) '(auditory-icon nil) label)))
          (when (and emacsvox-markdown-reading-mode (not (emacsvox-markdown--code-at-point)))
            (setq item (emacsvox-markdown--table-plain-text
                        (emacsvox-aural--describe-passwords item t))))
          (emacsvox-markdown--submit-text
           (string-trim-right (concat label " " item)) facts 'state-change nil '(button)))))))

(defun emacsvox--advice-markdown-insert-gfm-checkbox-return (added)
  "Announce a checkbox only when Markdown reports that it was ADDED."
  (when (and added (or (ems-interactive-p 'markdown-insert-gfm-checkbox)
                       (ems-interactive-p 'markdown-do)))
    (save-match-data
      (emacsvox-markdown--present-task-change
       (or (car (markdown-cur-list-item-bounds)) (line-beginning-position)) t)))
  added)

(push '(markdown-insert-gfm-checkbox
        :filter-return emacsvox--advice-markdown-insert-gfm-checkbox-return)
      emacsvox-markdown--advice)

(defun emacsvox--advice-markdown-toggle-gfm-checkbox-around (original &rest arguments)
  "Report the result of ORIGINAL with ARGUMENTS for interactive checkbox edits."
  (let* ((start (car (markdown-cur-list-item-bounds)))
         (result (apply original arguments)))
    ;; Consume the outer activation only when Markdown changed a checkbox.
    ;; Other buttons and the other actions of `markdown-do' keep their cues.
    (cond
     ((and start result
           (or (ems-interactive-p 'markdown-toggle-gfm-checkbox)
               (ems-interactive-p 'markdown-do)
               (ems-interactive-p 'push-button)))
      (emacsvox-markdown--present-task-change start))
     ((ems-interactive-p 'markdown-toggle-gfm-checkbox)
      (emacsvox-markdown--submit-text
       "No checkbox" '(:role markdown-content :events (operation-failed)) 'inspection)))
    result))

(push '(markdown-toggle-gfm-checkbox :around emacsvox--advice-markdown-toggle-gfm-checkbox-around)
      emacsvox-markdown--advice)

(defun emacsvox-markdown--operation-message (target)
  "Return the completion message for Markdown operation TARGET."
  (pcase target
    ('markdown-check-refs "Markdown reference check complete")
    ('markdown-preview "Markdown preview opened")
    ('markdown-export-and-preview "Markdown export and preview complete")
    (_ "Markdown export complete")))

(defvar emacsvox-markdown--export-file nil
  "HTML file being filled by the current Markdown export.")

(defvar-local emacsvox-markdown--live-output nil
  "Name and file attributes of this buffer's disposable HTML preview.")

(defun emacsvox-markdown--check-output (file &optional expected)
  "Stop before overwriting changes to FILE or losing its EXPECTED buffer."
  (let ((buffer (find-buffer-visiting file)))
    (when (and expected (not (eq buffer expected)))
      (user-error "HTML destination changed during export"))
    (when buffer
      (with-current-buffer buffer
        (when (buffer-modified-p)
          (user-error "HTML destination has unsaved edits"))
        (require 'emacsvox-speak)
        (unless (emacsvox--generated-file-current-p file)
          (user-error "HTML destination changed on disk"))))))

(defun emacsvox-markdown--conversion-source (&optional visible-file)
  "Capture speech marks on the text Markdown converts.
For a VISIBLE-FILE copy use the current restriction."
  (save-restriction
    (when (and markdown-command-needs-filename (not visible-file)) (widen))
    (let* ((region (and (not markdown-command-needs-filename) (use-region-p)))
           (start (if region (region-beginning) (point-min)))
           (end (if region (region-end) (point-max))))
      (when (emacsvox-markdown--marked-range-p start end)
        (emacsvox--protect-typed-text (buffer-substring-no-properties start end) start end)))))

(defun emacsvox-markdown--mark-html-value (value kind voice)
  "Restore privacy KIND and VOICE on occurrences of VALUE in HTML."
  (let (found)
    ;; The converter may escape a value differently in a URL and a label.
    (dolist (rendered (delete-dups (list value (xml-escape-string value t))))
      (goto-char (point-min))
      (while (and (not (string-empty-p rendered)) (search-forward rendered nil t))
        (setq found t)
        (let ((start (- (point) (length rendered))))
          (when kind
            (emacsvox--protect-yanked-range start (point) kind t))
          (when voice
            (with-silent-modifications
              (put-text-property start (point) 'personality voice)
              (emacsvox--overlay-nonsticky start (point) '(personality)))))))
    ;; A converter can rewrite the entire value.  Its original offsets
    ;; no longer identify a safe excerpt for the history.
    (when (and kind (not found))
      (emacsvox--protect-yanked-range (point-min) (point-max) kind t))))

(defun emacsvox-markdown--mark-html (source)
  "Keep the speech properties of SOURCE on converted HTML in this buffer."
  (save-excursion
    (save-match-data
      (let ((case-fold-search nil)
            (text (string-trim source)))
        (goto-char (point-min))
        (if (and (not (string-empty-p text)) (search-forward text nil t)
                 (not (save-excursion (search-forward text nil t))))
            ;; A paragraph wrapped in tags still has its original offsets.
            (emacsvox-markdown--restore-label
             (- (point) (length text)) (cons text (emacsvox-aural--mask-passwords text)))
          (require 'xml)
          (pcase-dolist (`(,from ,to ,properties) (object-intervals source))
            (let ((kind (plist-get properties 'emacsvox-aural--password-source))
                  (voice (plist-get properties 'personality)))
              (when (or kind voice)
                (emacsvox-markdown--mark-html-value
                 (substring-no-properties source from to) kind voice)))))))))

(defun emacsvox-markdown--convert (original name &optional exporting)
  "Run ORIGINAL with NAME and keep speech marks on the result.
While EXPORTING a narrowed document, give file readers just the
visible text, including unsaved changes."
  (let* ((copy (and exporting markdown-command-needs-filename
                    buffer-file-name (buffer-narrowed-p)))
         (source (emacsvox-markdown--conversion-source copy))
         (result
          (if (not copy)
              (funcall original name)
            (let ((file (make-temp-file
                         (expand-file-name ".markdown-input-" (file-name-directory buffer-file-name))
                         nil (file-name-extension buffer-file-name t))))
              (unwind-protect
                  (progn
                    (write-region (point-min) (point-max) file nil 'silent)
                    (let ((buffer-file-name file)) (funcall original name)))
                (when (file-exists-p file) (delete-file file)))))))
    (when (and source result (get-buffer result))
      (with-current-buffer result (emacsvox-markdown--mark-html source)))
    result))

(defun emacsvox--advice-markdown-around (original &optional name)
  "Run ORIGINAL in a temporary buffer before replacing a file buffer named NAME."
  (let ((file emacsvox-markdown--export-file)
        (target (and name (get-buffer name)))
        (source (current-buffer)))
    (if (not (and file target (eq target (find-buffer-visiting file))))
        (emacsvox-markdown--convert original name)
      ;; Markdown erases its output before running the converter.  A
      ;; failed command must leave the visiting buffer and its marks alone.
      (emacsvox-markdown--check-output file target)
      (with-temp-buffer
        (let ((staged (current-buffer))
              (emacsvox-markdown--export-file nil))
          (with-current-buffer source
            (emacsvox-markdown--convert original (buffer-name staged) t))
          (emacsvox-markdown--check-output file target)
          (with-current-buffer target
            (atomic-change-group
              (erase-buffer)
              (insert-buffer-substring staged)))))
      name)))

(defun emacsvox-markdown--output-state (file)
  "Identify FILE and its last change, ignoring reads by the previewer."
  (when-let* ((attributes (and file (file-attributes file))))
    (cons (expand-file-name file) (nthcdr 5 attributes))))

(defun emacsvox-markdown--export (original file)
  "Export the visible text to FILE and let ORIGINAL save the complete source."
  (let* ((source (current-buffer))
         (narrowed (buffer-narrowed-p))
         (start (point-min)) (end (point-max)) (here (point))
         ;; Markdown takes its source snapshot before the export hooks
         ;; run.  Its later erase-buffer widens before reinserting it.
         (markdown-before-export-hook
          (if narrowed
              (cons (lambda () (narrow-to-region start end)) markdown-before-export-hook)
            markdown-before-export-hook))
         bounds)
    (unwind-protect
        (save-restriction
          (when narrowed (widen))
          (let* ((overlays (emacsvox-markdown--speech-overlays))
                 (text (when (or narrowed overlays)
                         (buffer-substring-no-properties (point-min) (point-max))))
                 (restore
                  (lambda (beg limit old)
                    (when (and text (zerop old) (eq source (current-buffer))
                               (= beg (point-min)) (= limit (point-max))
                               (equal text (buffer-substring-no-properties beg limit)))
                      (setq text nil)
                      (emacsvox-markdown--restore-overlays overlays)
                      ;; Recreate the restriction markers before save hooks
                      ;; can change offsets in the restored document.
                      (when narrowed
                        (setq bounds (list (copy-marker start) (copy-marker end t)
                                           (copy-marker here)))))))
                 (after-change-functions (if text (cons restore after-change-functions)
                                           after-change-functions)))
            (funcall original file)))
      (when (and bounds (buffer-live-p source))
        (with-current-buffer source
          (widen)
          (narrow-to-region (car bounds) (cadr bounds))
          (goto-char (nth 2 bounds)))))))

(defun emacsvox--advice-markdown-export-around (original &optional output)
  "Check the HTML destination and announce an actual export by ORIGINAL."
  (let* ((file (or output (markdown-export-file-name ".html")))
         (emacsvox-markdown--export-file (and file (expand-file-name file)))
         (live (bound-and-true-p markdown-live-preview-currently-exporting)))
    (when file
      (when (and live
                 (equal emacsvox-markdown--export-file (car emacsvox-markdown--live-output))
                 (not (equal emacsvox-markdown--live-output
                             (emacsvox-markdown--output-state file))))
        (user-error "HTML destination changed on disk"))
      (emacsvox-markdown--check-output file))
    (let ((result (emacsvox-markdown--export original file)))
      (when result
        (when (and live (equal (expand-file-name result) (car emacsvox-markdown--live-output)))
          (setq emacsvox-markdown--live-output (emacsvox-markdown--output-state result)))
        (when (ems-interactive-p 'markdown-export)
          (emacsvox-markdown--submit-message
           (emacsvox-markdown--operation-message 'markdown-export)
           (emacsvox-markdown-facts-at-point 'markdown-operation-completed)
           'notification)))
      result)))

(defun emacsvox-markdown--preview-file (file)
  "Use the active temporary preview in place of the usual export FILE."
  (or (car emacsvox-markdown--live-output) file))

(defun emacsvox-markdown--release-preview ()
  "Remove only our own unchanged preview, preserving later edits."
  (when-let* ((state emacsvox-markdown--live-output)
              (file (car state)))
    (setq emacsvox-markdown--live-output nil)
    (remove-hook 'kill-buffer-hook #'emacsvox-markdown--release-preview t)
    (remove-hook 'change-major-mode-hook #'emacsvox-markdown--release-preview t)
    ;; An unsuccessful conversion can leave an empty temporary file
    ;; buffer behind.  Never close a displayed or modified buffer here.
    (when-let* ((buffer (find-buffer-visiting file))
                ((not (buffer-modified-p buffer)))
                ((not (get-buffer-window buffer t)))
                ((equal state (emacsvox-markdown--output-state file))))
      (kill-buffer buffer))
    (when (and (not (find-buffer-visiting file))
               (equal state (emacsvox-markdown--output-state file)))
      (delete-file file))))

(defun emacsvox-markdown--preview (original)
  "Run ORIGINAL with a separate HTML file for disposable previews.
Keep the file beside the source so relative links still resolve.
An intentionally retained export keeps its ordinary name."
  (let ((policy markdown-live-preview-delete-export)
        (directory (and buffer-file-name (file-name-directory buffer-file-name))))
    (when (and emacsvox-markdown--live-output
               (or (not policy)
                   (not (equal directory (file-name-directory
                                          (car emacsvox-markdown--live-output))))))
      (emacsvox-markdown--release-preview))
    (if (not (and directory (memq policy '(delete-on-export delete-on-destroy))))
        (funcall original)
      (let ((first (not emacsvox-markdown--live-output))
            (source (current-buffer))
            (markdown-live-preview-delete-export nil)
            done)
        (unless emacsvox-markdown--live-output
          (let ((file (make-temp-file (expand-file-name ".markdown-preview-" directory)
                                      nil ".html")))
            (setq emacsvox-markdown--live-output (emacsvox-markdown--output-state file))
            (add-hook 'kill-buffer-hook #'emacsvox-markdown--release-preview 95 t)
            (add-hook 'change-major-mode-hook #'emacsvox-markdown--release-preview nil t)))
        (unwind-protect
            (let* ((preview (car emacsvox-markdown--live-output))
                   (backup backup-enable-predicate)
                   (backup-enable-predicate
                    (lambda (path) (and (not (equal path preview)) (funcall backup path)))))
              (prog1 (funcall original) (setq done t)))
          (when (and (buffer-live-p source)
                     (or (eq policy 'delete-on-export) (and first (not done))))
            (with-current-buffer source (emacsvox-markdown--release-preview))))))))

(defun emacsvox--advice-markdown-live-preview-remove-around (original)
  "Let ORIGINAL close the view and remove only the owned preview file."
  (let ((markdown-live-preview-delete-export nil))
    (prog1 (funcall original) (emacsvox-markdown--release-preview))))

(defun emacsvox--advice-markdown-kill-ring-save-around (original)
  "Confirm the HTML that ORIGINAL put on the kill ring."
  (if (not (ems-interactive-p 'markdown-kill-ring-save))
      (funcall original)
    (pcase-let ((`(,result . ,saved) (emacsvox--observe-copy original nil t 'declined)))
      (cond
       ((stringp saved)
        (emacsvox--speak-region-result
         (format "Copied %d character%s" (length saved) (if (= (length saved) 1) "" "s"))
         nil nil 'mark-object 'copy))
       ((eq saved 'declined)
        (emacsvox--speak-region-result "Nothing copied" nil nil nil 'copy-declined)))
      result)))

(push '(markdown-kill-ring-save :around emacsvox--advice-markdown-kill-ring-save-around)
      emacsvox-markdown--advice)
(push '(markdown :around emacsvox--advice-markdown-around)
      emacsvox-markdown--advice)
(push '(markdown-export :around emacsvox--advice-markdown-export-around)
      emacsvox-markdown--advice)
(push '(markdown-live-preview-get-filename :filter-return emacsvox-markdown--preview-file)
      emacsvox-markdown--advice)
(push '(markdown-live-preview-export :around emacsvox-markdown--preview)
      emacsvox-markdown--advice)
(push '(markdown-live-preview-remove :around
        emacsvox--advice-markdown-live-preview-remove-around)
      emacsvox-markdown--advice)

(cl-loop
 for target in
 '(markdown-check-refs markdown-export-and-preview markdown-preview)
 for advice-function = (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
 `(defun ,advice-function (&rest _)
     "Present a completed Markdown operation."
     (when (ems-interactive-p ',target)
       (emacsvox-markdown--submit-message
        (emacsvox-markdown--operation-message ',target)
        (emacsvox-markdown-facts-at-point
         'markdown-operation-completed)
        'notification))))
 (push (list target :after advice-function) emacsvox-markdown--advice))

(defvar emacsvox-markdown--completion nil
  "Marker for the last change during interactive markup completion.")

(defun emacsvox--advice-markdown-completion-change-around (original)
  "Remember where ORIGINAL completed a heading or horizontal rule."
  (if (not emacsvox-markdown--completion)
      (funcall original)
    (let ((tick (buffer-chars-modified-tick)))
      (prog1 (funcall original)
        (unless (= tick (buffer-chars-modified-tick))
          (set-marker emacsvox-markdown--completion (point)))))))

(dolist (target '(markdown-complete-atx markdown-complete-setext markdown-complete-hr))
  (push (list target :around #'emacsvox--advice-markdown-completion-change-around)
        emacsvox-markdown--advice))

(defun emacsvox-markdown--complete (target original arguments)
  "Read the last change ORIGINAL made with ARGUMENTS for interactive TARGET."
  (if (not (ems-interactive-p target))
      (apply original arguments)
    ;; Region completion scans to the end after the last edit.  Each
    ;; heading formatter leaves point on its title, even for Setext.
    (let ((emacsvox-markdown--completion (make-marker)))
      (unwind-protect
          (prog1 (apply original arguments)
            (when (eq (marker-buffer emacsvox-markdown--completion) (current-buffer))
              (save-excursion
                (goto-char emacsvox-markdown--completion)
                (emacsvox-markdown--present-current-line
                 (emacsvox-markdown-facts-at-point 'markdown-completion-completed)
                 'edit))))
        (set-marker emacsvox-markdown--completion nil)))))

(cl-loop
 for target in '(markdown-complete-region markdown-complete-buffer
                 markdown-complete-at-point markdown-complete)
 for advice-function = (intern (format "emacsvox--advice-%s-around" target))
 do
 (eval
  `(defun ,advice-function (original &rest arguments)
     "Present the changed Markdown content from ORIGINAL and ARGUMENTS."
     (emacsvox-markdown--complete ',target original arguments)))
 (push (list target :around advice-function) emacsvox-markdown--advice))

(defconst emacsvox-markdown--removed-targets
  '(markdown-beginning-of-block
    markdown-end-of-block
    markdown-end-of-block-element
    markdown-exdent-or-delete
    markdown-hide-body
    markdown-hide-sublevels
    markdown-hide-subtree
    markdown-insert-inline-link-dwim
    markdown-insert-reference-link-dwim
    markdown-jump)
  "Obsolete Markdown Mode commands no longer advised by Emacsvox.")

(defun emacsvox-markdown--install-advice ()
  "Install advice for commands present in the current Markdown Mode."
  (dolist (entry emacsvox-markdown--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target where function '((name . emacsvox)))))))

;;;  Setup:

(defun emacsvox-markdown-setup ()
  "Setup Emacsvox support for Markdown-Mode."
  (when (boundp 'markdown-mode-map)
    (define-key markdown-mode-map (kbd "C-c C-s h") #'emacsvox-markdown-speak-heading)
    (define-key markdown-mode-map (kbd "C-c C-s r") #'emacsvox-markdown-reading-mode)))

(defun emacsvox-markdown--text-tree-bounds ()
  "Return the body of a closed plain-text fence at point."
  (syntax-propertize (line-end-position))
  (pcase (markdown-get-enclosing-fenced-block-construct)
    (`(,(and (pred integerp) start) ,(and (pred integerp) end))
     (emacsvox-text-tree--fence-body
      start (save-excursion (goto-char end) (line-beginning-position))))))

(defun emacsvox-markdown-mode-hook ()
  "Hook for markdown buffers."
  (setq-local emacsvox-aural-module 'markdown)
  (setq-local emacsvox-text-tree--document-bounds #'emacsvox-markdown--text-tree-bounds)
  (when emacsvox-markdown-auto-reading-mode
    (emacsvox-markdown-reading-mode 1)))

(eval-after-load "markdown-mode"
  (lambda ()
    (emacsvox-markdown--install-advice)
    (emacsvox-markdown-setup)
    (add-hook 'markdown-mode-hook #'emacsvox-markdown-mode-hook)))


;;; Explicit table reading:

(defun emacsvox-markdown--table-separator-p (line)
  "Return non-nil for a Markdown table delimiter LINE."
  (let ((text (string-trim line)))
    (setq text (string-remove-prefix "|" (string-remove-suffix "|" text)))
    (and (not (string-empty-p text))
         (seq-every-p (lambda (cell)
                        (string-match-p "\\`[ \t]*:?-+:?[ \t]*\\'" cell))
                      (split-string text "|")))))

(defun emacsvox-markdown--table-line-p ()
  "Recognize a candidate pipe row outside Markdown code blocks."
  (and (not (markdown-code-block-at-point-p))
       (save-excursion
         (beginning-of-line)
         (and (not (looking-at-p "    \\|\t"))
              (search-forward "|" (line-end-position) t)
              (let ((spans (emacsvox-table-reader--pipe-spans
                            (line-beginning-position) (line-end-position)
                            #'emacsvox-markdown--literal-pipe-p)))
                (or (> (length spans) 1)
                    (save-excursion
                      (back-to-indentation) (eq (char-after) ?|))))))))

(defun emacsvox-markdown--table-region ()
  "Find a source pipe table at point, rejecting prose and fenced code.
Rows without outer pipes require a delimiter immediately after the header.
Outer-pipe tables may omit the header delimiter."
  (syntax-propertize (point-max))
  (when (emacsvox-markdown--table-line-p)
    (save-excursion
      (let ((origin (line-beginning-position)))
        (beginning-of-line)
        (while (and (not (bobp))
                    (save-excursion (forward-line -1)
                                    (emacsvox-markdown--table-line-p)))
          (forward-line -1))
        (let ((begin (point))
              (outer (looking-at-p "[ \t]*|"))
              (header (save-excursion
                        (forward-line 1)
                        (emacsvox-markdown--table-separator-p
                         (buffer-substring-no-properties
                          (line-beginning-position) (line-end-position))))))
          ;; A prose line may contain a pipe immediately before a valid header.
          ;; In that case the delimiter identifies the real table start.
          (unless (or outer header)
            (save-excursion
              (while (and (not header) (zerop (forward-line 1))
                          (emacsvox-markdown--table-line-p))
                (when (emacsvox-markdown--table-separator-p
                       (buffer-substring-no-properties
                        (line-beginning-position) (line-end-position)))
                  (setq header t
                        begin (save-excursion (forward-line -1) (point)))))))
          (goto-char begin)
          (when (and (<= begin origin) (or outer header))
            (while (and (not (eobp)) (emacsvox-markdown--table-line-p)
                        (or header (looking-at-p "[ \t]*|")))
              (forward-line 1))
            (when (< origin (point)) (cons begin (point)))))))))

(defun emacsvox-markdown--table-delimited-end (open close)
  "Return the end of a balanced OPEN/CLOSE construct at point, or nil."
  (when (eq (char-after) open)
    (save-excursion
      (forward-char)
      (let ((depth 1))
        (while (and (> depth 0) (not (eobp)))
          (cond
           ((eq (char-after) ?\\) (forward-char (min 2 (- (point-max) (point)))))
           ((eq (char-after) open) (cl-incf depth) (forward-char))
           ((eq (char-after) close) (cl-decf depth) (forward-char))
           (t (forward-char))))
        (when (zerop depth) (point))))))

(defun emacsvox-markdown--table-link ()
  "Return (LABEL . END) for a complete inline or reference link at point."
  (save-excursion
    (when (eq (char-after) ?!) (forward-char))
    (let ((start (point))
          (end (emacsvox-markdown--table-delimited-end ?\[ ?\])))
      (when end
        (goto-char end)
        (when-let* ((finish
                     (pcase (char-after)
                       (?\( (emacsvox-markdown--table-delimited-end ?\( ?\)))
                       (?\[ (emacsvox-markdown--table-delimited-end ?\[ ?\])))))
          (cons (buffer-substring (1+ start) (1- end)) finish))))))

(defun emacsvox-markdown--table-plain-text (text)
  "Return logical TEXT, preserving literal code and escaped punctuation.
Use labels for inline/reference links and images.  Unknown markup remains
literal; cell values are never truncated to their displayed width."
  (if (not (string-match-p "[\\\\`*_~![]" text)) text
    (with-temp-buffer
      (insert text)
      (goto-char (point-min))
      (let (pieces)
	(while (not (eobp))
          (cond
           ((looking-at "\\\\\\([[:punct:]]\\)")
            (push (match-string 1) pieces)
            (goto-char (match-end 0)))
           ((eq (char-after) ?`)
            (let* ((begin (point)) (width (skip-chars-forward "`"))
                   (start (point)) close finish)
              (while (and (not close) (re-search-forward "`+" nil t))
		(when (= width (- (match-end 0) (match-beginning 0)))
                  (setq close (match-beginning 0) finish (match-end 0))))
              (if close
                  (progn (push (buffer-substring start close) pieces)
			 (goto-char finish))
		(push (buffer-substring begin start) pieces)
		(goto-char start))))
           ((when-let* ((link (emacsvox-markdown--table-link)))
              (push (emacsvox-markdown--table-plain-text (car link)) pieces)
              (goto-char (cdr link))
              t))
           ((and (eq (char-after) ?_)
                 (or (bobp) (save-excursion
                              (backward-char) (looking-at-p "[^[:alnum:]_]")))
                 (looking-at "\\(__?\\)\\([^_ \t\n]\\(?:.*?[^ \t\n]\\)?\\)\\(\\1\\)\\(?:\\'\\|[^[:alnum:]_]\\)"))
            (push (match-string 2) pieces)
            (goto-char (match-end 3)))
           ((looking-at "\\(\\*\\*\\|~~\\|\\*\\)\\([^ \t\n].*?\\)\\1")
            (push (match-string 2) pieces)
            (goto-char (match-end 0)))
           (t
            (push (buffer-substring (point) (1+ (point))) pieces)
            (forward-char))))
	(apply #'concat (nreverse pieces))))))

(defun emacsvox-markdown--table-snapshot ()
  "Return a fresh logical Markdown table cell at point."
  (when-let* ((region (emacsvox-markdown--table-region))
              (cell (emacsvox-table-reader--source-cell
                     region #'emacsvox-markdown--literal-pipe-p
                     #'emacsvox-markdown--table-plain-text
                     #'emacsvox-markdown--table-separator-p)))
    (plist-put cell :source-option 'markdown-enable-wiki-links)))

(defun emacsvox-markdown--table-facts (cell presentation event)
  "Describe the selected CELL, kind of PRESENTATION and EVENT.
Keep whole row readings distinct from reading the cell at point.
Leaving the table has no destination coordinates."
  (append
   (list :role (cond ((not cell) 'markdown-content)
                     ((eq presentation 'row) 'markdown-table-row)
                     (t 'markdown-table-cell))
         :events (list event) :markdown-navigation-kind 'structural)
   (when cell
     (list :markdown-table-presentation presentation
           :markdown-table-row-number (1+ (plist-get cell :row-index))
           :markdown-table-column-number (1+ (plist-get cell :column-index))))))

(defun emacsvox-markdown--present-table-result (action)
  "Read the actual table destination after editing ACTION or a move.
Return nil for an ordinary newline outside a cell."
  (let* ((separator (emacsvox-markdown--at-table-separator-p))
         (cell (unless separator (emacsvox-table-reader--snapshot)))
         (facts (emacsvox-markdown--table-facts
                 cell 'cell (if action 'object-changed 'markdown-structure-navigated))))
    (when (or cell separator action)
      (when action (setq facts (plist-put facts :markdown-table-action action)))
      (when separator (setq facts (plist-put facts :role 'markdown-separator)))
      (emacsvox-table-reader--submit-source
       (cond (separator "Table separator")
             (cell (emacsvox-table-reader--format cell 'cell t))
             (t ""))
       'markdown facts (if action 'edit 'navigation) nil)
      t)))

(defun emacsvox-markdown--table-submit (text occasion presentation icon)
  "Submit reader TEXT for PRESENTATION under Markdown OCCASION with ICON."
  (emacsvox-table-reader--submit-source
   text 'markdown
   (emacsvox-markdown--table-facts
    emacsvox-table-reader--presentation-cell presentation
    (if (eq occasion 'state-change) 'state-changed 'focus-entered))
   occasion icon))

(emacsvox-table-reader--register
 'markdown-mode #'emacsvox-markdown--table-snapshot #'emacsvox-markdown--table-submit)

(provide 'emacsvox-markdown)

;;; emacsvox-markdown.el ends here

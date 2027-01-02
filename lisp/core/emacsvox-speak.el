;;; emacsvox-speak.el --- Core Speech Lib -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Spoken Output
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

;; This module defines the core speech services used by emacsvox.
;; It depends on the speech server interface modules
;; It protects other parts of emacsvox
;; from becoming dependent on the speech server modules
;; Tracked buffer reading lives in `emacsvox-tracked-reading'.
;; Column filtering and saved filters live in `emacsvox-speak-filters'.

;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'subr-x)
(require 'voice-setup)
(require 'voice-defs)
(require 'tts-speak)
(require 'emacsvox-pronounce)
(require 'emacsvox-sounds)
(require 'emacsvox-aural-submission)
(require 'emacsvox-reading-lines)
(require 'emacsvox-text-tree)
(add-hook 'after-change-major-mode-hook #'emacsvox-reading-lines--apply-mode)
(add-hook 'post-command-hook #'emacsvox-reading-lines--track-place)
(require 'shr)
(declare-function operate-on-rectangle "rect" (function start end coerce-tabs))
(declare-function extract-rectangle-bounds "rect" (start end))

(require 'text-property-search)

;;;  This line:

(defsubst ems--this-line ()
  "Return current line as string."
  (emacsvox-aural-source-substring
   (line-beginning-position) (line-end-position)))

;;; Clause Boundary Helper:

(defun emacsvox-speak-adjust-clause-boundaries ()
  "Adjust clause boundaries so that newlines dont delimit clauses."
  
  (setq tts-chunk-separator-syntax ".)$\""))
;;; Helper: Read URL

(defun ems--read-url (&optional history)
  (or
   (shr-url-at-point nil)
   (read-string "URL:" (browse-url-url-at-point) history)))

;;; Helpers: subdirs

(defconst ems--subdirs-filter
  (eval-when-compile
    (concat (regexp-opt '("/.." "/." "/.git")) "$"))
  "Pattern to filter out dirs during traversal.")

(defsubst ems--subdirs (d)
  "Return list of subdirs in directory d"
  (cl-remove-if-not #'file-directory-p (cddr (directory-files d 'full))))

(defun ems--subdirs-recursively (d)
  "Recursive list of  subdirs"
  
  (let ((result (list d))
        (subdirs (ems--subdirs d)))
    (cond
     ((string-match ems--subdirs-filter d) nil)                              
     (t
      (cl-loop
       for dir in subdirs
       if (not (string-match ems--subdirs-filter dir)) do
       (setq result  (nconc result (ems--subdirs-recursively dir))))))
    result))

(require 'emacsvox-speak-status)

(require 'emacsvox-speak-messages)

(require 'emacsvox-speak-characters)

(add-hook 'post-self-insert-hook 'emacsvox-post-self-insert-hook)

;;;  Shell Command Helper:

;; Emacsvox silences messages from shell-command when called
;; non-interactively.  This replacement is used within Emacsvox to
;; invoke commands whose output we want to hear.

(defun emacsvox-shell-command (command)
  "Run shell command COMMANDAND speak its output."
  (interactive "sCommand:")
  
  (let ((directory default-directory)
        (output (get-buffer-create "*Emacsvox Shell Command*")))
    (with-current-buffer output
      (erase-buffer)
      (setq default-directory directory)
      (ems-with-messages-silenced
       (shell-command command output))
      (emacsvox-icon 'open-object)
      (tts-speak (buffer-string)))))

;;;  Utility command to run and tabulate shell output

;;;  Notifications:

(defvar emacsvox-notifications-buffer
  (emacsvox--notifications-init)
  "Notifications buffer. Retains at most `emacsvox-notifications-max lines.")

(defvar emacsvox-notifications-gc-timer
  (run-at-time 43200 43200 #'emacsvox-notifications-truncate)
  "Idle timer that runs every 12 hours  to cleanup notifications.")

(require 'emacsvox-speak-completion)

(require 'emacsvox-speak-time)

;;;   Macros

;; Save read-only and modification state, perform some actions and
;; restore state

(defmacro ems-set-personality-temporarily (start end value &rest body)
  "Temporarily set personality.
Arguments start and end specify the region.
Argument VALUE is the personality to set temporarily
Argument BODY specifies forms to execute."
  (declare (indent 1) (debug t))
  `(let ((saved-personality (get-text-property ,start 'personality)))
     (with-silent-modifications
       (unwind-protect
           (progn
             (put-text-property
              (max (point-min) ,start)
              (min (point-max) ,end)
              'personality ,value)
             ,@body)
         (put-text-property
          (max (point-min) ,start)
          (min (point-max) ,end) 'personality saved-personality)))))

(defmacro ems-set-pause-temporarily (start end duration &rest body)
  "Temporarily set property pause.
Arguments start and end specify region.
Argument duration specifies duration in milliseconds.
Argument BODY specifies forms to execute."
  (declare (indent 1) (debug t))
  `(let ((saved-pause (get-text-property ,start 'pause)))
     (with-silent-modifications
       (unwind-protect
           (progn
             (put-text-property
              (max (point-min) ,start)
              (min (point-max) ,end)
              'pause ,duration)
             ,@body)
         (put-text-property
          (max (point-min) ,start)
          (min (point-max) ,end) 'pause saved-pause)))))

(defmacro ems-with-errors-silenced (&rest body)
  "Evaluate body  after temporarily silencing auditory error feedback."
  (declare (indent 1) (debug t))
  `(let ((emacsvox-speak-messages nil))
     ,@body))

;;;   Apply audio annotations

(defun emacsvox-audio-annotate-paragraphs ()
  "Set property auditory-icon at front of all paragraphs."
  (save-excursion
    (goto-char (point-max))
    (with-silent-modifications
      (let ((sound-cue 'paragraph))
        (while (not (bobp))
          (backward-paragraph)
          (put-text-property (point) (+ 2 (point))
                             'auditory-icon sound-cue))))))

(defvar emacsvox-speak-paragraph-personality 'voice-animate
  "Personality used to mark start of paragraph.")

(defvar-local  emacsvox-speak-voice-annotated-paragraphs nil
  "Records if paragraphs in this buffer have been voice annotated.")

(defun emacsvox-speak--mark-paragraphs (start end &optional copy)
  "Mark unvoiced parts of paragraph openings between START and END.
Write to the speech COPY when supplied.  Only explicit annotation
writes to the buffer."
  (let ((offset (if copy start 0)))
    (save-excursion
      (save-match-data
        (goto-char start)
        (while (re-search-forward "\n[ \t\n\r]*\n" end t)
          (skip-syntax-forward " " end)
          (let ((pos (point)))
            (skip-syntax-forward "^ " end)
            (while (< pos (point))
              (let ((next (next-char-property-change pos (point))))
                ;; A single word can contain several voices, including
                ;; a muted suffix.  Keep mapped faces and overlays too.
                (unless (or (get-text-property (- pos offset) 'personality copy)
                            (cl-some #'tts-get-voice-for-face
                                     (emacsvox-aural--source-face-names
                                      (emacsvox-aural-capture-source-faces pos))))
                  (put-text-property (- pos offset) (- next offset)
                                     'personality emacsvox-speak-paragraph-personality copy))
                (setq pos next)))))))))

(defun emacsvox-speak-voice-annotate-paragraphs ()
  "Locate paragraphs and voice annotate the first word.
Here, paragraph is taken to mean a chunk of text preceded by a blank line.
Useful to do this before you listen to an entire buffer."
  (interactive)
  (when (and emacsvox-speak-paragraph-personality
             (not emacsvox-speak-voice-annotated-paragraphs))
    (with-silent-modifications
      (emacsvox-speak--mark-paragraphs (point-min) (point-max)))
    (setq emacsvox-speak-voice-annotated-paragraphs t)))

(require 'emacsvox-speak-presentation)

(require 'emacsvox-speak-navigation)

;;; Column filtering and saved settings:

(require 'emacsvox-speak-filters)

;;; Match Parens:
(defun emacsvox-speak-matching-paren ()
  "Speak matched paren with context."
  (when-let* ((there (cl-fourth (show-paren--default))))
    (save-excursion
      (goto-char there)
      (tts-speak
       (emacsvox-aural-source-substring ; left or right context
        (if (eolp) (line-beginning-position) there)
        (line-end-position))))))

;;;   Speak units of text

(defun emacsvox-speak--spacing-description (&optional position)
  "Describe horizontal spacing in the current field or the POSITION in it.
Return nil for concealed input and keep marked counts out of records."
  ;; A fold just outside the run can cover the next newline.  That
  ;; matters for inspecting the newline, but leaves the count intact.
  (unless (or (emacsvox-aural--concealed-input-p)
              (and position (emacsvox-aural--hidden-at-p (point))))
    (let* ((start (save-excursion
                    (skip-chars-backward " \t" (field-beginning))
                    (point)))
           (end (save-excursion
                  (skip-chars-forward " \t" (field-end))
                  (point)))
           (source (emacsvox-aural-source-substring start end))
           (run (unless (text-property-not-all
                         0 (length source) 'emacsvox-aural--masked-password nil source)
                  (emacsvox-aural--feedback-copy source t)))
           (size (length run)))
      ;; Distinguish an empty run from one with no visible characters.
      (when (or (> size 0)
                (and (= start end) (not (emacsvox-aural--hidden-at-p (point)))))
        (let ((description
               (if position
                   (cond
                    ((eq (char-after) ?\n) "Newline")
                    ((>= (point) end) "Not on white space")
                    (t
                     (let ((index (1+ (- (point) start))))
                       (when (< size (length source))
                         (setq index (length (emacsvox-aural--feedback-copy
                                              (substring source 0 index) t))))
                       (format "%s %d of %d" (if (eq (char-after) ?\t) "Tab" "Space")
                               index size))))
                 (let* ((tabs (cl-count ?\t run))
                        (spaces (- size tabs)))
                   (string-join
                    (delq nil
                          (list (when (or (> spaces 0) (= tabs 0))
                                  (format "%d space%s" spaces (if (= spaces 1) "" "s")))
                                (when (> tabs 0)
                                  (format "%d tab%s" tabs (if (= tabs 1) "" "s")))))
                    " and ")))))
          (if (emacsvox-aural--marked-string-p run)
              (propertize description 'emacsvox-aural--password-source 'hidden)
            description))))))

(defun emacsvox-speak-spaces ()
  "Speak the number of spaces and tabs around point on this line."
  (interactive)
  (let ((emacsvox-aural-submission-module
         (or emacsvox-aural-submission-module emacsvox-aural-module 'core)))
    (tts-notify (or (emacsvox-speak--spacing-description) "Hidden text"))))

(defvar ems--large-text-size 40000
  "Upper limit on what we attempt to speak in one shot.")

(defun emacsvox-speak-region-content (start end)
  "Prepare and return speech content from START to END.

For a region smaller than `ems--large-text-size', preserve source formatting
and apply the paragraph voice annotation used by `emacsvox-speak-region'.
Return nil for a region large enough to require windowful speech."
  (when (< (abs (- start end)) ems--large-text-size)
    (let ((inhibit-modification-hooks t)
          (deactivate-mark nil))
      (when (> start end) (cl-rotatef start end))
      (let ((text (emacsvox-aural-source-substring start end)))
        (when (and emacsvox-speak-paragraph-personality
                   (not emacsvox-speak-voice-annotated-paragraphs))
          (emacsvox-speak--mark-paragraphs start end text))
        text))))

(defun emacsvox-speak--windowful-in-range (start end &optional icon)
  "Read one windowful from START through END, with ICON before the scroll cue.
Point may be at the far end of the selection or partway along a line.
Measure the text in place without recentering or changing the layout."
  (save-excursion
    (save-restriction
      (narrow-to-region start end)
      (goto-char (point-min))
      (let ((window (get-buffer-window (current-buffer))))
        (vertical-motion (max 1 (window-body-height window)) window))
      (emacsvox-aural--submit-passage
       (emacsvox-aural-source-substring (point-min) (point))
       (if icon (list icon 'scroll) 'scroll)))))

(defvar emacsvox-speak--passage-icon nil
  "Movement cue to present with the passage after interrupting old speech.")

(defun emacsvox-speak-region (start end)
  "Speak region bounded by start and end. "
  (interactive "r")
  (let ((inhibit-modification-hooks t)
        (deactivate-mark nil))
    (let ((content (emacsvox-speak-region-content start end)))
      (if content
          (emacsvox-aural--submit-passage content emacsvox-speak--passage-icon)
        (emacsvox-speak--windowful-in-range start end emacsvox-speak--passage-icon)))))

(defun emacsvox-speak-extent (beg end &optional no-case)
  "Speak extent delimited by beg and end.
Match patterns beg and end define the extent; optional arg
  no-case determines if the match is case sensitive.  Point is
  left at the start of beg on success."
  (interactive
   (list (read-string "Beg:") (read-string "End: :") current-prefix-arg))
  (let ((case-fold-search no-case)
        (start nil))
    (goto-char (point-min))
    (re-search-forward beg)
    (forward-line 0)
    (setq start (point))
    (save-excursion
      (goto-char (line-end-position))
      (re-search-forward end)
      (emacsvox-speak-region start (line-beginning-position)))))

(defconst emacsvox-horizontal-rule "^\\([=_-]\\)\\1+$"
  "Regular expression to match horizontal rules in ascii text.")

(defconst emacsvox-decoration-rule
  "^[ \t!@#$%^&*()<>|_=+/\\,.;:-]+$"
  "Regular expressions to match lines that are purely decorative ascii.")

(defconst emacsvox-unspeakable-rule
  "^[^[:alnum:]]+$"
  "Match lines without letters or numbers in the current locale.
With some punctuation, Emacsvox speaks symbols that have an enabled
speech name.  Other matching lines use the appropriate line cue.")

(defvar-local ems--speak-max-length 512
  "Length above which nontext lines require confirmation.
Ordinary prose does not change reading mode or prompt.  Lines containing
control bytes beyond this length, and lines over 100,000 characters, ask
before speaking.  Confirmation applies only to the current reading.")

(defconst emacsvox-speak-blank-line-regexp
  ;; `[:space:]' follows the mode's syntax table, where newline can instead
  ;; end a comment.  Keep ordinary line endings and Unicode spacing literal,
  ;; including the zero-width space recognized by the standard syntax table.
  "\\`[ \t\n\r\f\v\u00a0\u2000-\u200b\u202f\u205f\u3000]+\\'"
  "Pattern that matches a string containing only white space.")

(defun emacsvox-speak--line-condition (line)
  "Return the semantic condition represented by LINE, or nil for speech."
  (cond
   ((string-empty-p line) 'empty)
   ((string-match-p emacsvox-speak-blank-line-regexp line)
    'whitespace-only)
   ((text-property-not-all 0 (length line) 'emacsvox-aural--masked-password nil line)
    nil)
   ((or (eq 'all tts-punctuation-mode)
        (omnivox-punctuation-profiles--mode-p tts-punctuation-mode)) nil)
   ((string-match-p emacsvox-horizontal-rule line) 'separator)
   ((string-match-p emacsvox-decoration-rule line) 'decorative)
   ((and (string-match-p emacsvox-unspeakable-rule line)
         (not (plist-get
               (emacsvox-emoji--prepare
                line (or (plist-get emacsvox-aural-submission-context :emoji-policy)
                         (emacsvox-emoji--snapshot)))
               :replacements)))
    'unspeakable)))

(defun emacsvox-speak--visual-row-end (start)
  "Return the exclusive end of the displayed row starting at START.
At a hard wrap, the cursor stops on the last character.  Use the next
row's start to include that character, without crossing the newline."
  (save-excursion
    (end-of-visual-line)
    (let ((end (point)) (limit (pos-eol)))
      (if (or (<= end start) (>= end limit) (memq (char-after end) '(?\s ?\t)))
          end
        (goto-char start)
        (if (= (vertical-motion 1) 1)
            (max end (min limit (point)))
          end)))))

(defun emacsvox-speak--visual-line-condition ()
  "Return the blank condition at the current visual line, or nil.

An empty visual segment counts only when its containing physical line is
empty or whitespace-only.  This avoids treating the empty segment at a wrap
boundary as a blank line."
  (save-excursion
    (let* ((inhibit-field-text-motion t)
           (physical-start (line-beginning-position))
           (physical-end (line-end-position)))
      (beginning-of-visual-line)
      (let ((start (point)))
        (let ((line (buffer-substring-no-properties
                     start (emacsvox-speak--visual-row-end start))))
          (cond
           ((string-empty-p line)
            (let ((physical-line
                   (buffer-substring-no-properties
                    physical-start physical-end)))
              (cond
               ((string-empty-p physical-line) 'empty)
               ((string-match-p
                 emacsvox-speak-blank-line-regexp physical-line)
                'whitespace-only))))
           ((string-match-p emacsvox-speak-blank-line-regexp line)
            'whitespace-only)))))))

(defun emacsvox-speak--action-facts (key value)
  "Return current semantic facts extended with KEY and VALUE.

Object content belongs to text-bearing submissions and is deliberately
excluded from this action-only presentation."
  (let ((tail emacsvox-aural-submission-facts)
        facts)
    (while tail
      (unless (eq (car tail) :content)
        (setq
         facts
         (append
          facts
          (list (car tail) (copy-tree (cadr tail))))))
      (setq tail (cddr tail)))
    (plist-put facts key value)))

(defun emacsvox-speak--present-action-fact
    (key value default-occasion
         &optional inherit-facts compatibility-actions)
  "Present KEY and VALUE under DEFAULT-OCCASION without text content.

When INHERIT-FACTS is non-nil, compose with compatible outer submission facts.
COMPATIBILITY-ACTIONS are delivered in the same native transaction.  Preserve
the silence and server-lifecycle behavior of legacy tone helpers."
  (unless
      (or
       tts-quiet
       (not (process-live-p tts-speaker-process)))
    (let* ((facts
            (if inherit-facts
                (emacsvox-speak--action-facts key value)
              (list key value)))
           (emacsvox-aural-submission-facts facts))
      (emacsvox-aural-submit-actions
       :facts facts
       :module emacsvox-aural-submission-module
       :occasion
       (or emacsvox-aural-submission-occasion default-occasion)
       :compatibility-actions compatibility-actions))))

(defun emacsvox-speak--present-line-condition
    (condition &optional compatibility-actions)
  "Present semantic line CONDITION with COMPATIBILITY-ACTIONS.

Preserve the legacy silence and server-lifecycle policy."
  (emacsvox-speak--present-action-fact
   :line-condition condition 'navigation t compatibility-actions))

;;;###autoload
(defun emacsvox-speak-edit-operation (operation)
  "Present semantic editing OPERATION without text content.

This compatibility adapter preserves the silence and server-lifecycle
behavior of legacy edit-tone helpers.  It deliberately does not inherit
surrounding object facts or content."
  (emacsvox-speak--present-action-fact
   :edit-operation operation 'edit))

(defvar-local emacsvox-speak--reading-transform-function nil
  "Optional mode function preparing a selected reading unit for speech.
Called with TEXT, source START and END, and UNIT (`line', `partial-line', or
`word'; `word-navigation' for a word reached by movement) before presentation
prefixes and concrete speech plans are added.")

(defvar emacsvox-speak--word-navigation-p nil
  "Non-nil while speaking the destination of a word movement command.")

(defun emacsvox-speak--reading-text (text start end unit)
  "Prepare source TEXT between START and END for reading UNIT."
  (if emacsvox-speak--reading-transform-function
      (funcall emacsvox-speak--reading-transform-function text start end unit)
    text))

(defun emacsvox-speak--remove-captured-line-icon
    (content icon source-offset source-length)
  "Return CONTENT without the ICON captured at SOURCE-OFFSET.

SOURCE-LENGTH is the selected source-line length before indentation or line
number prefixes are added.  Other text properties and auditory icons remain."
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
             (< expected (length result))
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
          (remove-text-properties
           start end '(auditory-icon nil) result)))
      result)))

(defvar emacsvox-speak--line-highlight nil
  "Optional (START END PERSONALITY) to highlight in a spoken line copy.")

(defun emacsvox-speak--highlight-text (text start end voice)
  "Apply VOICE to audible parts of START through END in the speech copy TEXT.
Look beneath temporary search overlays for a silenced face or personality."
  (while (< start end)
    (let* ((next (next-property-change start text end))
           (faces (cl-remove-if
                   (lambda (record)
                     (let ((face (plist-get record :face)))
                       (and (eq (plist-get record :source) 'overlay)
                            (or (memq face '(query-replace isearch isearch-fail lazy-highlight))
                                (string-prefix-p "isearch-group-" (symbol-name face))))))
                   (emacsvox-aural--string-face-snapshot text start)))
           (source (emacsvox-aural--string-style text start faces)))
      (put-text-property start next 'personality
                         (if (emacsvox-aural-voice-inaudible-p source) 'inaudible voice)
                         text)
      (setq start next))))

(defun emacsvox-speak-line-with-speaker (speaker &optional arg)
  "Present the current line, delivering speakable text to SPEAKER.

ARG and all line-selection and presentation behavior match
`emacsvox-speak-line'.  SPEAKER is called only when line policy selects
speech; empty, whitespace, decorative, and otherwise unspeakable lines retain
their established tone paths without calling SPEAKER.  The caller owns
interruption so native submissions can apply their complete delivery policy."
  (when arg (setq arg (prefix-numeric-value arg)))
  (let* ((inhibit-field-text-motion t)
         (inhibit-read-only t)
         (inhibit-modification-hooks t)
         (icon (get-char-property (point) 'auditory-icon))
         (before (get-char-property (point) 'before-string))
         (after (get-char-property (point) 'after-string))
         (display (get-char-property (point) 'display))
         (start (line-beginning-position))
         (end (line-end-position))
         (line nil)
         (point-facts nil)
         (orig (point))
         (linenum
          (when
              (or (bound-and-true-p display-line-numbers)
                  (bound-and-true-p linenum-mode))
            (line-number-at-pos)))
         (indent nil))
    ;; determine what to speak based on prefix arg
    (cond
     ((null arg))
     ((> arg 0) (setq start orig))
     (t (setq end orig)))
    (setq point-facts (emacsvox-speak--point-facts orig start end))
    (when icon (emacsvox-icon icon))
    (setq line (emacsvox-aural-source-substring start end))
    (when emacsvox-speak--line-highlight
      ;; Apply buffer offsets before filtering columns or adding prefixes.
      (pcase-let* ((`(,from ,to ,voice) emacsvox-speak--line-highlight)
                   (left (max start from)) (right (min end to)))
        (when (< left right)
          (emacsvox-speak--highlight-text line (- left start) (- right start) voice))))
    (setq line
          (emacsvox-speak--annotate-point
           (emacsvox-speak--remove-captured-line-icon
            line icon (- orig start) (- end start))
           orig start end point-facts))
    (when (and (null arg) emacsvox-speak-line-column-filter)
      (setq
       line
       (emacsvox-speak-line-apply-column-filter
        line emacsvox-speak-line-invert-filter)))
    (setq line
          (emacsvox-speak--reading-text
           line start end (if arg 'partial-line 'line)))
    (unless (or arg emacsvox-speak-line-column-filter)
      (setq line (or (emacsvox-text-tree--document-line line start end) line)))
    (when emacsvox-audio-indentation (setq indent (current-indentation)))
    (when (or (invisible-p end)
              (get-text-property start 'emacsvox-hidden-block))
      (emacsvox-icon 'ellipses))
    (when (or display before after)
      (emacsvox-icon
       (cond
        (before 'left)
        (after 'right)
        (t 'more))))
    (if-let* ((condition (emacsvox-speak--line-condition line)))
        (emacsvox-speak--present-line-condition condition)
      (let ((speakable
             (or (not (or (> (length line) 100000)
                          (and (> (length line) ems--speak-max-length)
                               (string-match-p "[\000-\010\013\014\016-\037\177]" line))))
                 (y-or-n-p "Read this unusually large or nontext line? "))))
        (when speakable
          (when
              (and (null arg) indent (> indent 0))
            (setq
             line
             (emacsvox-speak--annotate-indentation
              ;; A mask expands to fresh words.  Put the cue on the
              ;; description so it precedes the entire spoken line.
              (emacsvox-aural--describe-passwords line t)
              (emacsvox-speak--indentation-facts indent))))
          (when linenum
            (setq linenum (format "%d" linenum))
            (setq linenum (propertize linenum 'personality 'voice-lighten))
            (setq line (concat linenum " " line)))
          (funcall speaker line))))))

(defun emacsvox-speak--line-block ()
  "Return the block identity when reading a folded header."
  (when (and (get-text-property (point) 'emacsvox-hidden-block)
             (fboundp 'emacsvox-hide--block-bounds))
    (pcase-let ((`(,start . ,end) (emacsvox-hide--block-bounds)))
      (when (= start (line-beginning-position))
        (list 'block start end)))))

(defun emacsvox-speak--line-facts (block)
  "Include the current state of BLOCK without announcing a change."
  (if block
      (emacsvox-aural-merge-facts
       emacsvox-aural-submission-facts '(:states (folded) :visibility folded))
    (copy-tree emacsvox-aural-submission-facts)))

(defun emacsvox-speak--line-object (text object)
  "Identify OBJECT in TEXT unless the source has a more specific object."
  (if (and object
           (not (text-property-not-all
                 0 (length text) emacsvox-aural-object-property nil text)))
      ;; Masking builds fresh text to discard sensitive properties.
      ;; Assign the destination to the resulting description as well.
      (propertize (emacsvox-aural--describe-passwords text t)
                  emacsvox-aural-object-property object)
    text))

(defun emacsvox-speak--present-physical-line
    (&optional arg compatibility-actions object hint lead-in)
  "Present the current physical line as one native transaction.

ARG selects the same range as in `emacsvox-speak-line'.  Include
COMPATIBILITY-ACTIONS and the cues from reading the line in order.
OBJECT identifies the destination unless the text supplies its own identity.
Read LEAD-IN before the line and HINT after it.  If the line itself
gets only a tone, keep these words and the tone together."
  (when arg (setq arg (prefix-numeric-value arg)))
  (let* ((block (emacsvox-speak--line-block))
         (context
          (or
           emacsvox-aural-submission-context
           (emacsvox-aural-capture-context
            (or emacsvox-aural-submission-module emacsvox-aural-module (and block 'core))
            (or emacsvox-aural-submission-occasion 'navigation))))
         (module
          (or
           emacsvox-aural-submission-module
           (plist-get context :module)))
         (occasion
          (or
           emacsvox-aural-submission-occasion
           (plist-get context :occasion)
           'navigation))
         (facts (emacsvox-speak--line-facts block))
         action-arguments
         content
         icons)
    (let ((emacsvox-aural-submission-context context)
          (emacsvox-aural-submission-module module)
          (emacsvox-aural-submission-occasion occasion)
          (emacsvox-aural-submission-facts facts))
      (cl-letf
          (((symbol-function 'emacsvox-icon)
            (lambda (icon)
              (setq icons (append icons (list icon)))))
           ((symbol-function 'emacsvox-aural-submit-actions)
            (lambda (&rest arguments)
              (setq action-arguments arguments))))
        (emacsvox-speak-line-with-speaker
         (lambda (text) (setq content text))
         arg))
      ;; Keep the line condition in the same submission as any caller's
      ;; context, even when the only words come from the caller.
      (let ((emacsvox-aural-submission-facts
             (if action-arguments (plist-get action-arguments :facts) facts))
            (compatibility-actions
             (append
              compatibility-actions
              (mapcar #'emacsvox-aural-compatibility-icon icons)
              (plist-get action-arguments :compatibility-actions))))
        (cond
         ((or content (and action-arguments (or lead-in hint)))
          (emacsvox-aural-submit
           (emacsvox-speak--line-object
            (if (or lead-in hint)
                (string-join (delq nil (list lead-in content hint)) " ")
              content)
            (or object block))
           :facts emacsvox-aural-submission-facts
           :context context
           :module module
           :occasion occasion
           :compatibility-actions compatibility-actions))
         (action-arguments
          (apply
           #'emacsvox-aural-submit-actions
           (plist-put
            (plist-put action-arguments :context context)
            :compatibility-actions compatibility-actions))))))))

(defun emacsvox-speak--present-source-line (module &optional preview)
  "Read the source line for a jump or PREVIEW in MODULE.
A jump highlights point.  A preview keeps the configured point setting
and plays the selection sound after the line."
  (unless preview (tts-stop 'all))
  (let ((emacsvox-aural-submission-module module)
        (emacsvox-aural-submission-occasion 'navigation)
        (emacsvox-aural-submission-facts '(:events (focus-entered)))
        (emacsvox-show-point (or (not preview) emacsvox-show-point)))
    (emacsvox-speak--present-physical-line
     nil (list (if preview
                   (emacsvox-aural-compatibility-icon 'select-object 'after)
                 (emacsvox-aural-compatibility-icon 'large-movement))))))

(defun emacsvox-speak-line (&optional arg)
  "Speaks current line.  With prefix ARG, speaks the rest of the
line from point.  Negative prefix optional arg speaks from start
of line to point.  Indicates indentation with a spoken message if
audio indentation is on see `emacsvox-toggle-audio-indentation'
bound to \\[emacsvox-toggle-audio-indentation].  Indicates
position of point with an aural highlight if option
`emacsvox-show-point' is on --see command
`emacsvox-toggle-show-point' bound to
\\[emacsvox-toggle-show-point].  Lines that start hidden blocks
of text, e.g.  outline header lines, or header lines of blocks
created by command `emacsvox-hide-or-expose-block' are indicated
with auditory icon ellipses. Presence of additional
presentational overlays (created via property display,
before-string, or after-string) is indicated with auditory icon
`left', `right', or `more' as appropriate.  These can then be
spoken using command \\[emacsvox-speak-overlay-properties]."
  (interactive "P")
  (emacsvox-speak--present-physical-line arg))

(defun ems--display-props-get (&optional inspect)
  "Return the display text at point.
Name bookmark symbols on explicit review when INSPECT is non-nil.
The character Emacs uses to draw the symbol is never part of the line."
  (let* ((before (get-char-property (point) 'before-string))
         (after (get-char-property (point) 'after-string))
         (display (get-char-property (point) 'display))
         (symbol (and (stringp before) (length= before 1)
                      (get-text-property 0 'display before))))
    (concat
     (cond
      ((and (consp symbol) (memq (car symbol) '(left-fringe right-fringe))
            (eq (cadr symbol) 'bookmark-fringe-mark))
       (when inspect "Bookmark"))
      ((stringp before) before))
     (when (stringp display) display)
     (when (stringp after) after))))

(defun emacsvox-speak-overlay-properties ()
  "Speak display, before-string or after-string property if any."
  (interactive)
  (let ((display (get-char-property (point) 'display))
        (text (ems--display-props-get t)))
    (cond
     ((not (string-empty-p text))
      (let ((icon (cond ((get-char-property (point) 'before-string) 'left)
                        ((get-char-property (point) 'after-string) 'right)
                        (t 'more))))
        (if tts-quiet
            (emacsvox-icon icon)
          (emacsvox-aural-submit
           text :module (or emacsvox-aural-module 'core) :occasion 'inspection
           :interruption-policy (if tts-stop-immediately 'lane 'none)
           :compatibility-actions (list (emacsvox-aural-compatibility-icon icon))))))
     ((null display) (message "No display properties here"))
     ((emacsvox-aural--private-printed-value-p display) (message "Hidden text"))
     (t (message "%S" display)))))

(defun emacsvox-speak--folded-ranges (overlays &optional property)
  "Return the accessible ranges folded by OVERLAYS in reverse order.
When PROPERTY is set, consider only overlays carrying that property.
Merge adjoining and nested ranges so a new overlay over text already
folded by this command does not count as a change."
  (let (ranges merged)
    (dolist (ov overlays)
      (when (and (eq (overlay-buffer ov) (current-buffer))
                 (or (not property) (overlay-get ov property))
                 (invisible-p (overlay-get ov 'invisible)))
        (push (cons (max (point-min) (overlay-start ov))
                    (min (point-max) (overlay-end ov)))
              ranges)))
    (dolist (range (sort ranges :key #'car :lessp #'<))
      (when (< (car range) (cdr range))
        (if (and merged (<= (car range) (cdar merged)))
            (setcdr (car merged) (max (cdar merged) (cdr range)))
          (push range merged))))
    merged))

(defun emacsvox-speak--visible-text-p (start end)
  "Return non-nil if START to END contains visible, nonblank text."
  (save-excursion
    (goto-char start)
    (catch 'visible
      (while (re-search-forward "[^[:space:]]" end t)
        (let ((position (match-beginning 0)))
          (if-let* ((next (emacsvox-aural--hidden-end position end)))
              (goto-char next)
            (throw 'visible t))))
      nil)))

(defun emacsvox-speak--visual-row (start end)
  "Describe visible row START to END within its source line.
Ignore hidden text and wrap whitespace when deciding whether readable text
continues above or below.  The caller supplies bounds from the current window;
no layout is cached, so edits and window changes take effect immediately."
  (save-excursion
    (goto-char start)
    (let* ((source-start (line-beginning-position))
           (source-end (progn (goto-char end) (line-end-position)))
           (above (emacsvox-speak--visible-text-p source-start start))
           (below (emacsvox-speak--visible-text-p end source-end)))
      (list :type (cond ((and above below) 'middle) (above 'last)
                        (below 'first) (t 'complete))
            :source-start source-start :source-end source-end
            :start start :end end))))

;;;###autoload
(defun emacsvox-speak-row-position ()
  "Report source line number and screen-row position without moving point.
The source must be displayed.  Row counts use the current window's layout and
are computed only on request, without adding counts to ordinary navigation."
  (interactive)
  (let ((window (get-buffer-window (current-buffer) t)) (origin (point)))
    (unless window (user-error "Display the source buffer to inspect its screen rows"))
    (with-selected-window window
      (save-excursion
        (goto-char origin)
        (let ((line (line-number-at-pos)) (end (line-end-position))
              (index 1) (count 0) row-start finished)
          (beginning-of-visual-line) (setq row-start (point))
          (goto-char (line-beginning-position))
          (while (and (not finished) (<= (point) end))
            (cl-incf count)
            (when (= (point) row-start) (setq index count))
            (let ((previous (point)))
              (beginning-of-visual-line 2)
              (when (<= (point) previous) (setq finished t))))
          (emacsvox-aural-submit
           (format "Source line %d, screen row %d of %d" line index count)
           :occasion 'navigation))))))

(defun emacsvox-speak-visual-line ()
  "Speak the current screen row with configured continuation feedback.
Complete source lines keep their ordinary boundary feedback.  Wrapped rows
use independent first, middle and last cues in the same speech transaction."
  (interactive)
  ;; Integration advice can hide the interactive call from the reader.
  ;; An explicit review repeats the cue even with feedback set to entry only.
  (let* ((review (or (called-interactively-p 'interactive)
                     (and (not (or executing-kbd-macro noninteractive))
                          (fboundp 'ems-interactive-p)
                          (ems-interactive-p 'emacsvox-speak-visual-line))))
         (inhibit-field-text-motion t)
         (inhibit-read-only t)
         (inhibit-modification-hooks t)
         (orig (point))
         (condition (emacsvox-speak--visual-line-condition))
         (icon
          (cond
           ((looking-at "^ *") 'left)
           ((looking-at " *$") 'right)))
         (block (emacsvox-speak--line-block))
         (context
          (or
           emacsvox-aural-submission-context
           (emacsvox-aural-capture-context
            (or emacsvox-aural-submission-module emacsvox-aural-module 'core)
            (or emacsvox-aural-submission-occasion 'navigation))))
         (module
          (or
           emacsvox-aural-submission-module
           (plist-get context :module)))
         (occasion
          (or
           emacsvox-aural-submission-occasion
           (plist-get context :occasion)
           'navigation))
         (facts (emacsvox-speak--line-facts block))
         (compatibility-actions
          (when
              (and icon (not (memq condition '(empty whitespace-only))))
            (list (emacsvox-aural-compatibility-icon icon))))
         start end line point-facts row)
    (save-excursion
      (beginning-of-visual-line)
      (setq start (point))
      (setq end (emacsvox-speak--visual-row-end start))
      (setq point-facts (emacsvox-speak--point-facts orig start end))
      (setq line
            (emacsvox-speak--annotate-point
             (emacsvox-aural-source-substring start end)
             orig start end point-facts)))
    (setq row (emacsvox-speak--visual-row start end))
    (when (eq (plist-get row :type) 'complete)
      (setq line (emacsvox-speak--reading-text line start end 'line)))
    (when-let* ((tree (emacsvox-text-tree--document-line line start end)))
      (setq line tree condition nil))
    (unless (or condition (eq (plist-get row :type) 'complete))
      ;; A wrapped row has one meaning; do not also emit the generic boundary.
      (setq compatibility-actions nil))
    (when (and block (memq (plist-get row :type) '(first complete)))
      (push (emacsvox-aural-compatibility-icon 'ellipses) compatibility-actions))
    (when condition (setq emacsvox-reading-lines--last-visit nil))
    (unless condition
      (pcase-let ((`(,new-context ,new-facts)
                   (emacsvox-reading-lines--presentation row context facts review)))
        (setq context new-context facts new-facts)))
    (let ((emacsvox-aural-submission-context context)
          (emacsvox-aural-submission-module module)
          (emacsvox-aural-submission-occasion occasion)
          (emacsvox-aural-submission-facts facts))
      (cond
       (condition
        (emacsvox-speak--present-line-condition
         condition compatibility-actions))
       ((not (string-empty-p line))
        (emacsvox-aural-submit
         (emacsvox-speak--line-object line (or block (list 'screen-row start end)))
         :facts facts
         :context context
         :module module
         :occasion occasion
         :compatibility-actions compatibility-actions))))))

(defvar-local emacsvox-speak-last-spoken-word-position nil
  "Records position of the last word spoken  .
Local to each buffer.  Used to decide if we  spell or speak the word. ")

(defun emacsvox-speak--spelled-letter (word index)
  "Space out one letter at INDEX in WORD, retaining voice and redaction."
  (let* ((char (aref word index))
         (letter (format "%c " char))
         (voice (or (emacsvox-aural--string-style
                     word index (emacsvox-aural--string-face-snapshot word index))
                    (and (char-uppercase-p char) 'voice-animate)))
         (mark (get-text-property index 'emacsvox-aural--password-source word)))
    (when voice (put-text-property 0 1 'personality voice letter))
    (when mark (put-text-property 0 2 'emacsvox-aural--password-source mark letter))
    letter))

(defun emacsvox-speak-spell-word (word)
  "Spell WORD."
  (when word (setq word (emacsvox-aural--mask-passwords word nil t)))
  (if (and word (text-property-not-all
                 0 (length word) 'emacsvox-aural--masked-password nil word))
      (tts-speak word)
    (let ((letters
           (cl-loop for index below (length word)
                    unless (get-text-property
                            index emacsvox-aural-source-invisible-property word)
                    collect (emacsvox-speak--spelled-letter word index))))
      (when letters (tts-speak (apply #'concat letters))))))

(defun emacsvox-speak-spell-current-word ()
  "Spell word at  point."
  (interactive)
  (when-let* ((bounds (bounds-of-thing-at-point 'word)))
    (emacsvox-speak-spell-word
     (emacsvox-aural-source-substring (car bounds) (cdr bounds)))))

(defun emacsvox-speak-word (&optional arg)
  "Speak current word.
With prefix ARG, speaks the rest of the word from point.
Negative prefix arg speaks from start of word to point.
If executed  on the same buffer position a second time, the word is
spelled out  instead of being spoken."
  (interactive "P")
  
  (when arg (setq arg (prefix-numeric-value arg)))
  (save-excursion
    (let ((orig (point))
          (inhibit-modification-hooks t)
          (inhibit-field-text-motion  t)
          (start nil)
          (end nil)
          (speaker 'tts-speak))
      (forward-word 1)
      (setq end (point))
      (backward-word 1)
      (setq start (min orig (point)))
      (cond
       ((null arg))
       ((> arg 0) (setq start orig))
       ((< arg 0) (setq end orig)))
      ;; select speak or spell
      (cond
       ((and (called-interactively-p 'interactive)
             (eq emacsvox-speak-last-spoken-word-position orig))
        (setq speaker 'emacsvox-speak-spell-word)
        (setq emacsvox-speak-last-spoken-word-position nil))
       (t (setq emacsvox-speak-last-spoken-word-position orig)))
      (let ((text (emacsvox-aural-source-substring start end)))
        (funcall speaker
                 (if (eq speaker 'tts-speak)
                     (emacsvox-speak--reading-text
                      text start end
                      (if (and emacsvox-speak--word-navigation-p (null arg))
                          'word-navigation
                        'word))
                   text))))))

;; `:init-value' initializes the option but does not run the mode body.
;; Respect a previously customized value when installing the cancellation hooks.
(emacsvox-delayed-phonetic-mode (if emacsvox-delayed-phonetic-mode 1 -1))

(defun emacsvox-speak-sentence (&optional arg)
  "Speak current sentence.
With prefix ARG, speaks the rest of the sentence  from point.
Negative prefix arg speaks from start of sentence to point."
  (interactive "P")
  (when arg (setq arg (prefix-numeric-value arg)))
  (save-excursion
    (let ((orig (point))
          (inhibit-modification-hooks t)
          (start nil)
          (end nil))
      (forward-sentence 1)
      (setq end (point))
      (backward-sentence 1)
      (setq start (point))
      (cond
       ((null arg))
       ((> arg 0) (setq start orig))
       ((< arg 0) (setq end orig)))
      (emacsvox-aural--submit-passage (emacsvox-aural-source-substring start end)))))

(defun emacsvox-speak-sexp (&optional arg)
  "Speak current sexp.
With prefix ARG, speaks the rest of the sexp  from point.
Negative prefix arg speaks from start of sexp to point. "
  (interactive "P")
  (when arg (setq arg (prefix-numeric-value arg)))
  (save-excursion
    (let ((orig (point))
          (inhibit-modification-hooks t)
          (start nil)
          (end nil))
      (condition-case nil
          (forward-sexp 1)
        (error nil))
      (setq end (point))
      (condition-case nil
          (backward-sexp 1)
        (error nil))
      (setq start (point))
      (cond
       ((null arg))
       ((> arg 0) (setq start orig))
       ((< arg 0) (setq end orig)))
      (emacsvox-aural--submit-passage
       (emacsvox-aural-source-substring start end) 'select-object))))

(defun emacsvox-speak-page (&optional arg)
  "Speak a page.
With prefix ARG, speaks rest of current page.
Negative prefix arg will read from start of current page to point. "
  (interactive "P")
  (when arg (setq arg (prefix-numeric-value arg)))
  (save-excursion
    (let ((orig (point))
          (start nil)
          (end nil))
      ;; Use the same bounds as mark-page without pushing or activating a mark.
      (save-match-data
        (forward-page)
        (setq end (point))
        (forward-page -1)
        (setq start (point)))
      (cond
       ((null arg))
       ((> arg 0) (setq start orig))
       ((< arg 0) (setq end orig)))
      (emacsvox-aural--submit-passage
       (emacsvox-aural-source-substring start end) emacsvox-speak--passage-icon))))

(defun emacsvox-speak-paragraph (&optional arg)
  "Speak paragraph.
With prefix arg, speaks rest of current paragraph.
Negative prefix arg will read from start of current paragraph to point. "
  (interactive "P")
  (when arg (setq arg (prefix-numeric-value arg)))
  (save-excursion
    (let ((orig (point))
          (start nil)
          (end nil))
      (forward-paragraph 1)
      (setq end (point))
      (backward-paragraph 1)
      (setq start (point))
      (cond
       ((null arg))
       ((> arg 0) (setq start orig))
       ((< arg 0) (setq end orig)))
      (emacsvox-aural--submit-passage
       (emacsvox-aural-source-substring start end) emacsvox-speak--passage-icon))))

;;;   Speak buffer objects such as help, completions minibuffer etc

(defun emacsvox-speak-buffer (&optional arg)
  "Speak current buffer  contents.
With prefix ARG, speaks the rest of the buffer from point.
Negative prefix arg speaks from start of buffer to point. "
  (interactive "P")
  (emacsvox-speak--buffer arg))

(defun emacsvox-speak--buffer (arg &optional icon)
  "Read the range selected by ARG, putting ICON on the first passage."
  (when arg (setq arg (prefix-numeric-value arg)))
  (tts-stop 'all)
  (let ((tts-stop-immediately nil) ; Both lanes have already stopped.
        (start nil)
        (end nil))
    (cond
     ((null arg)
      (setq start (point-min)
            end (point-max)))
     ((> arg 0)
      (setq start (point)
            end (point-max)))
     (t (setq start (point-min)
              end (point))))
    (if-let* ((text (emacsvox-speak-region-content start end)))
        (emacsvox-aural--submit-passage text icon)
      ;; A whole-buffer fallback starts on the current display line.
      ;; A background buffer has no selected line, so start at its point.
      (unless arg
        (setq start (save-excursion
                      (when (eq (current-buffer) (window-buffer)) (vertical-motion 0))
                      (point))))
      (emacsvox-speak--windowful-in-range start end icon))))

(defun emacsvox-speak-other-buffer (buffer)
  "Speak specified buffer.
Useful to listen to a buffer without switching  contexts."
  (interactive
   (list
    (read-buffer "Speak buffer: "
                 nil t)))
  (save-current-buffer
    (set-buffer buffer)
    (emacsvox-speak-buffer)))

(require 'emacsvox-tracked-reading)

(defun emacsvox-speak--read-from-point (module &optional icon)
  "Read a result from point for MODULE, following optional ICON.
Use tracked reading when possible.  Otherwise read a short passage
or one screenful without moving point or rearranging windows."
  (emacsvox-aural-call-with-submission
   (lambda ()
     (emacsvox--tracked-reading-cancel)
     (tts-stop 'all)
     (when icon (emacsvox-icon icon))
     (if (and (not tts-quiet) (tts-tracked-playback-completion-p))
         (emacsvox--tracked-reading-start)
       (let ((tts-stop-immediately nil)
             (start (point)))
         (emacsvox-aural--submit-passage
          (or (emacsvox-speak-region-content start (point-max))
              (save-excursion
                (let ((window (get-buffer-window (current-buffer))))
                  (vertical-motion (max 1 (window-body-height window)) window)
                  (emacsvox-aural-source-substring start (point)))))
          'select-object))))
   :module module :occasion 'continuous))

(declare-function emacsvox--choice-active-p "emacsvox-advice-input")
(declare-function emacsvox--choice-help "emacsvox-advice-input")

(defun emacsvox-speak--help-page (buffer)
  "Select BUFFER and play one Help cue before reading its first page."
  (pop-to-buffer buffer)
  (goto-char (point-min))
  (emacsvox-speak--buffer nil 'help))

(defun emacsvox-speak-help ()
  "Select Help and read it from the beginning.
While answering a multiple-choice question, review its explanation
and choices.  In that Help buffer, q returns to the question and
C-g cancels it."
  (interactive)
  (cond
   ((and (fboundp 'emacsvox--choice-active-p) (emacsvox--choice-active-p))
    (emacsvox--choice-help))
   ((get-buffer "*Help*") (emacsvox-speak--help-page "*Help*"))
   (t
    (emacsvox-aural-submit
     "First ask for help" :module 'core :occasion 'inspection
     :interruption-policy (if tts-stop-immediately 'lane 'none)
     :compatibility-actions (list (emacsvox-aural-compatibility-icon 'help))))))

(voice-setup-add-map '((header-line voice-bolden)))

;;;   Speak text without moving point

;; Functions to browse without moving:
(defun emacsvox-read-line-internal (arg)
  "Read a line without moving.
Line to read is specified relative to the current line, prefix args gives the
offset. Default  is to speak the previous line. "
  (save-excursion
    (cond
     ((zerop arg) (emacsvox-speak-line))
     ((zerop (forward-line arg))
      (emacsvox-speak-line))
     (t (tts-speak "Not that many lines in buffer ")))))

(defun emacsvox-read-previous-line (&optional arg)
  "Read previous line, specified by an offset, without moving.
Default is to read the previous line. "
  (interactive "p")
  (emacsvox-read-line-internal (- (or arg 1))))

(defun emacsvox-read-next-line (&optional arg)
  "Read next line, specified by an offset, without moving.
Default is to read the next line. "
  (interactive "p")
  (emacsvox-read-line-internal (or arg 1)))

(defun emacsvox-read-word-internal (arg)
  "Read a word without moving.
word  to read is specified relative to the current word, prefix args gives the
offset. Default  is to speak the previous word. "
  (save-excursion
    (cond
     ((= arg 0) (emacsvox-speak-word))
     ((forward-word arg)
      (skip-syntax-forward " ")
      (emacsvox-speak-word 1))
     (t (tts-speak "Not that many words ")))))

;;;  Codenames etc.
(defvar emacsvox-codename
  (propertize "DreamDog" 'face 'bold)
  "Code name of present release.")
(defvar emacsvox-version
  (format
   "%s, %s%s"
   emacsvox-version-number
   emacsvox-codename
   (if (> (length emacsvox-git-revision) 0)
       (concat " " emacsvox-git-revision)
     ""))
  "Display version for Emacsvox, including codename and Git revision.")

(defun emacsvox-speak-version ()
  "Announce version information for running emacsvox. "
  (interactive)
  (emacsvox-icon 'emacsvox)
  (message "Emacsvox %s" emacsvox-version))

(defun emacsvox-speak--copy-content (text &optional source)
  "Describe folds in TEXT without announcing Org markup around visible text.
For automatic copy feedback, SOURCE supplies the original markup.
With no SOURCE, read the body of a copied Org section on request."
  (let ((inspect (null source))
        (source (or source text))
        (hidden emacsvox-aural-source-invisible-property)
        (limit (length text)) (end 0) start parts)
    (while (setq start (text-property-not-all end limit hidden nil text))
      (push (substring text end start) parts)
      (setq end (next-single-property-change start hidden text limit))
      (cond
       ((and inspect (eq (get-text-property start hidden text) 'org-fold))
        ;; Open the copied prose for this inspection only.  Leave the
        ;; kill ring and the original document unchanged.
        (let ((body (substring text start end)))
          (remove-list-of-text-properties 0 (length body) (list hidden) body)
          (push body parts)))
       ((and (< (- end start) limit)
             (or (not (text-property-not-all start end 'invisible 'org-link source))
                 (and (not (text-property-not-all start end 'invisible t source))
                      (not (text-property-any start end 'org-emphasis nil source))))))
       (t (push " hidden text " parts))))
    (if parts (apply #'concat (nreverse (cons (substring text end) parts))) text)))

(defun emacsvox-speak-current-kill (&optional count)
  "Speak the kill that \\[yank] would insert with the same prefix COUNT.
With no prefix or a plain \\[universal-argument], read the current kill.
A numeric prefix selects that entry without rotating the kill ring.
This inspection reads copied Org sections even if they were folded.
Paste feedback follows visibility at the destination.
Passwords stay masked."
  (interactive "P")
  (let* ((number (if (listp count) 1 (prefix-numeric-value count)))
         (context (propertize (format "kill %d " number) 'personality 'voice-annotate))
         (text (emacsvox-speak--copy-content (current-kill (1- number) t))))
    (emacsvox-aural-submit
     (concat context text) :module (or emacsvox-aural-module 'core)
     :occasion 'inspection :delivery-policy 'replaceable
     :replacement-key 'speaker :interruption-policy 'lane)))

(defun emacsvox-zap-tts ()
  "Send this command to the TTS directly."
  (interactive)
  (tts-dispatch
   (read-from-minibuffer "Enter TTS command string: ")))

(defun emacsvox-speak-string-to-phone-number (string)
  "Convert alphanumeric phone number to true phone number.
Argument STRING specifies the alphanumeric phone number."
  (setq string (downcase string))
  (let ((i 0))
    (cl-loop for character across string
             do
             (aset string i
                   (cl-case character
                     (?a ?2)
                     (?b ?2)
                     (?c ?2)
                     (?d ?3)
                     (?e ?3)
                     (?f ?3)
                     (?g ?4)
                     (?h ?4)
                     (?i ?4)
                     (?j ?5)
                     (?k ?5)
                     (?l ?5)
                     (?m ?6)
                     (?n ?6)
                     (?o ?6)
                     (?p ?7)
                     (?r ?7)
                     (?s ?7)
                     (?t ?8)
                     (?u ?8)
                     (?v ?8)
                     (?w ?9)
                     (?x ?9)
                     (?y ?9)
                     (?q ?1)
                     (?z ?1)
                     (otherwise character)))
             (cl-incf i))
    string))

;;;  speaking marks

;; Intelligent mark feedback for emacsvox:
;;

(defun emacsvox-speak-current-mark (count)
  "Speak the line at the mark without moving point.
With no prefix or a zero prefix, review the current mark.
A positive prefix COUNT reviews that entry in the local mark ring,
starting at one for the most recent entry."
  (interactive "p")
  (save-excursion
    (let* ((index (if current-prefix-arg count 0))
           (pos (emacsvox-speak--mark-position
                 (cond ((zerop index) (mark-marker))
                       ((> index 0) (nth (1- index) mark-ring)))))
           (context (propertize (format "mark %d " index) 'personality 'voice-annotate))
           (inhibit-field-text-motion t))
      (goto-char pos)
      (let* ((line (ems--this-line))
             (offset (- pos (pos-bol)))
             (condition (emacsvox-speak--line-condition line)))
        (when (< offset (length line))
          (put-text-property offset (1+ offset) 'personality 'voice-animate line))
        (emacsvox-aural-submit
         (concat context line) :module (or emacsvox-aural-module 'core)
         :occasion 'inspection :facts (when condition (list :line-condition condition))
         :delivery-policy 'replaceable :replacement-key 'speaker
         :interruption-policy 'lane)))))

;;;   Intelligent interactive commands for reading:

;; Prompt the user if asked to prompt.
;; Prompt is:
;; press 'b' for beginning of unit,
;; 'r' for rest of unit,
;; any other key for entire unit
;; returns 1, -1, or nil accordingly.
;; If prompt is nil, does not prompt: just gets the input

(defun emacsvox-ask-how-to-speak (unit-name prompt)
  "Argument UNIT-NAME specifies kind of unit that is being spoken.
Argument PROMPT specifies the prompt to display."
  (let ((char
         (read-char
          (when prompt
            (format
             "Press s to speak start of %s, r for rest of %s. Any key for entire %s "
             unit-name unit-name unit-name)))))
    (cond
     ((= char ?s) -1)
     ((= char ?r) 1)
     (t nil))))

(defun emacsvox-speak-buffer-interactively ()
  "Speak the start of, rest of, or the entire buffer.
 `s' to speak the start.
 `r' to speak the rest.
any other key to speak entire buffer."
  (interactive)
  (emacsvox-speak-buffer
   (emacsvox-ask-how-to-speak "buffer" (sit-for 1))))

(defun emacsvox-speak-line-interactively ()
  "Speak the start of, rest of, or the entire line.
 `s' to speak the start.
 `r' to speak the rest.
any other key to speak entire line."
  (interactive)
  (emacsvox-speak-line
   (emacsvox-ask-how-to-speak "line" (sit-for 1))))

(defun emacsvox-speak-paragraph-interactively ()
  "Speak the start of, rest of, or the entire paragraph.
 `s' to speak the start.
 `r' to speak the rest.
any other key to speak entire paragraph."
  (interactive)
  (emacsvox-speak-paragraph
   (emacsvox-ask-how-to-speak "paragraph" (sit-for 1))))

(defun emacsvox-speak-page-interactively ()
  "Speak the start of, rest of, or the entire page.
 `s' to speak the start.
 `r' to speak the rest.
any other key to speak entire page."
  (interactive)
  (emacsvox-speak-page
   (emacsvox-ask-how-to-speak "page" (sit-for 1))))

(defun emacsvox-speak-word-interactively ()
  "Speak the start of, rest of, or the entire word.
 `s' to speak the start.
 `r' to speak the rest.
any other key to speak entire word."
  (interactive)
  (emacsvox-speak-word
   (emacsvox-ask-how-to-speak "word" (sit-for 1))))

(defun emacsvox-speak-sexp-interactively ()
  "Speak the start of, rest of, or the entire sexp.
 `s' to speak the start.
 `r' to speak the rest.
any other key to speak entire sexp."
  (interactive)
  (emacsvox-speak-sexp
   (emacsvox-ask-how-to-speak "sexp" (sit-for 1))))

;;;   emacs rectangles and regions:

;; These help you listen to columns of text. Useful for tabulated data
(defun emacsvox-speak-rectangle (start end)
  "Speak a rectangle of text.
Rectangle is delimited by point and mark.  When call from a
program, arguments specify the START and END of the rectangle."
  (interactive "r")
  (require 'rect)
  ;; Rectangle strings lose the source positions needed to protect input.
  (tts-speak-list
   (if (emacsvox-aural--password-input-start)
       (mapcar (lambda (bounds)
                 (emacsvox-aural-source-substring (car bounds) (cdr bounds)))
               (extract-rectangle-bounds start end))
     (extract-rectangle start end))))

;;;   Auxiliary functions:

(defun emacsvox-kill-buffer-carefully (buffer)
  "Kill BUFFER BUF if it exists."
  (and buffer
       (get-buffer buffer)
       (kill-buffer buffer)))

(defun emacsvox-overlay-get-text (o)
  "Return text under overlay OVERLAY.
Argument O specifies overlay."
  (save-current-buffer
    (set-buffer (overlay-buffer o))
    (emacsvox-aural-source-substring
     (overlay-start o) (overlay-end o))))

;;;  Speaking spaces

(defun emacsvox-speak-spaces-at-point ()
  "Name the white space at point and its position within the run."
  (interactive)
  (emacsvox-speak--status-report
   (or (emacsvox-speak--spacing-description t) "Hidden text")
   (called-interactively-p 'interactive) t))

;; Make all occurrences of string inaudible
(defun emacsvox-make-string-inaudible (string)
  (unless (string-match "^ *$" string)
    (with-silent-modifications
      (save-excursion
        (goto-char (point-min))
        (while (search-forward string nil t)
          (put-text-property
           (match-beginning 0) (match-end 0)
           'personality 'inaudible))))))

;; Run after Emacs sets up completion-list-mode and clears local variables.
(add-hook 'completion-setup-hook #'emacsvox-completion-setup-hook 90)

(cl-declaim (special completion-list-mode-map))
(define-key completion-list-mode-map
            "\C-o" 'emacsvox-switch-to-reference-buffer)
(define-key completion-list-mode-map
            (kbd "<backspace>") 'previous-completion)
(define-key completion-list-mode-map " " 'next-completion)
(define-key completion-list-mode-map "\C-m" 'choose-completion)
(let ((chars
       "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789"))
  (cl-loop for char across chars
           do
           (define-key completion-list-mode-map
                       (format "%c" char)
                       'emacsvox-completions-move-to-completion-group)))

;;;  mark convenience commands

(defun emacsvox-mark-speak-mark-line ()
  "Helper to speak line containing mark."
  (let ((emacsvox-speak--line-highlight (list (point) (1+ (point)) 'voice-animate))
        (emacsvox-aural-submission-module (or emacsvox-aural-module 'core))
        (emacsvox-aural-submission-occasion 'navigation)
        (emacsvox-aural-submission-facts '(:events (focus-entered))))
    (emacsvox-speak--present-physical-line
     nil (list (emacsvox-aural-compatibility-icon 'mark-object)))))

;;;  Directory specific settings

(defvar emacsvox-speak-directory-settings
  ".espeak.el"
  "Name of file that holds directory specific settings.")

(defun emacsvox-speak-load-directory-settings (&optional dir)
  "Load a directory specific Emacsvox settings file.
This is typically used to load up settings that are specific to
an electronic book consisting of many files in the same
directory."
  (interactive "DDirectory")
  
  (unless dir (setq dir default-directory))
  (ems-with-messages-silenced
   (let ((emacsvox-speak-messages nil)
         (inhibit-message t)
         (res (locate-dominating-file dir emacsvox-speak-directory-settings)))
     (when
         (and res
              (file-exists-p
               (expand-file-name emacsvox-speak-directory-settings res)))
       (ems--fastload (expand-file-name
                       emacsvox-speak-directory-settings res))
       (when (called-interactively-p 'interactive)
         (message "loaded %s"
                  (expand-file-name emacsvox-speak-directory-settings res)))
       (emacsvox-icon 'task-done)))))

;;;  silence:

(defcustom emacsvox-silence-hook nil
  "Functions run after emacsvox-silence is called."
  :type '(repeat function)
  :group 'emacsvox)

(defun emacsvox-silence ()
  "Silence is golden. Stop speech, and pause/resume any media
streams. Runs `emacsvox-silence-hook' which can be used to
configure which media players get silenced or paused/resumed."
  (interactive)
  
  (tts-stop 'all)
  (run-hooks 'emacsvox-silence-hook))

;; ;;;  Open Emacsvox Info Pages:

(defun emacsvox-open-info ()
  "Open Emacsvox Info Manual."
  (interactive)
  
  (funcall-interactively
   #'info
   (expand-file-name "emacsvox.info" emacsvox-info-directory)
   "*Emacsvox Info*"))

;;;  Describe help map:

(defun describe-help-keys ()
  "Show bindings under C-h."
  (interactive)
  (describe-bindings "\C-h")
  (emacsvox-icon 'help)
  (with-current-buffer (window-buffer (selected-window))
    (emacsvox-speak-mode-line)))

;;; Utility: Persist variable to a file:
(defun emacsvox--generated-file-current-p (file)
  "Check the visiting buffer against FILE, including same-time replacements."
  (and (verify-visited-file-modtime (current-buffer))
       (if (not (file-exists-p file)) (not buffer-file-number)
         (and (or (not buffer-file-number)
                  (equal buffer-file-number
                         (file-attribute-file-identifier
                          (file-attributes (file-truename file))))
                  ;; After saving through a symbolic link, Emacs records
                  ;; the link's file number instead of the target's.
                  (and (file-symlink-p buffer-file-name)
                       (file-equal-p buffer-file-name file)
                       (equal buffer-file-number
                              (file-attribute-file-identifier
                               (file-attributes buffer-file-name)))))
              ;; An edit can preserve both the timestamp and the byte count.
              (save-restriction
                (widen)
                (let ((editor (current-buffer))
                      (coding-system-for-read buffer-file-coding-system))
                  (with-temp-buffer
                    (insert-file-contents file)
                    (let ((case-fold-search nil))
                      (zerop (compare-buffer-substrings editor nil nil nil nil nil))))))))))

(defun emacsvox--generated-save-conflict (file)
  "Explain why FILE cannot safely be replaced, returning nil when safe."
  (cond
   ((buffer-modified-p)
    (message "Save skipped. %s has unsaved edits" (file-name-nondirectory file))
    'unsaved-edits)
   ((not (emacsvox--generated-file-current-p file))
    (message "Save skipped. %s changed on disk" (file-name-nondirectory file))
    'file-changed)))

(defun emacsvox--save-generated-settings (file generate)
  "Use GENERATE to fill a temporary buffer and save its contents to FILE.
Keep visiting buffers open.  Return t on success, `unsaved-edits' for
a modified buffer or `file-changed' for a stale one."
  ;; The first save can run from an exit hook, before the profile exists.
  ;; Leave the usual prompt in place for paths chosen outside the profile.
  (let ((directory (file-name-directory (expand-file-name file))))
    (when (and (equal directory (file-name-as-directory emacsvox-user-directory))
               (not (file-directory-p directory)))
      (with-file-modes #o700 (make-directory directory t))))
  (let* ((file (expand-file-name file))
         (editor (find-buffer-visiting file))
         (buffer (or editor (find-file-noselect file))))
    (unwind-protect
        (or (and editor (with-current-buffer editor (emacsvox--generated-save-conflict file)))
            (with-temp-buffer
              (let ((print-length nil) (print-level nil)
                    (contents (current-buffer)))
                (funcall generate)
                (with-current-buffer buffer
                  (or (emacsvox--generated-save-conflict file)
                      (save-restriction
                        (widen)
                        (atomic-change-group
                          ;; Emacs 30 calls a function for the replacement.
                          ;; Emacs 31 accepts the source buffer directly.
                          (replace-region-contents
                           (point-min) (point-max)
                           (if (< emacs-major-version 31) (lambda () contents) contents))
                          (save-buffer))
                        t))))))
      (when (and (not editor) (buffer-live-p buffer) (not (buffer-modified-p buffer)))
        (kill-buffer buffer)))))

(defun emacsvox--persist-variable (var file)
  "Save VAR so loading FILE restores its value.
Keep editors open.  Return the result of `emacsvox--save-generated-settings'."
  (interactive)
  (when (and (not noninteractive) (boundp var))
    (let ((value (symbol-value var)))
      (emacsvox--save-generated-settings
       file
       (lambda ()
         (insert ";;; Auto-generated. -*- lexical-binding: t; -*-\n\n")
         (insert (format "(setq %s \n" var))
         (when (listp value) (insert "'"))
         (pp value (current-buffer))
         (insert (format ") ;;; set %s\n\n" var)))))))

;;; Battery:
(require 'battery "battery" 'no-error)
(when (boundp 'battery-update-functions)
  (add-to-list 'battery-update-functions 'emacsvox-battery-alarm))

(add-hook 'repeat-mode-hook 'emacsvox-repeat-mode-hook )

;;; Utility: Accumulate

(defun emacsvox-accumulate-to-register (reg generator)
  "Call generator and append resulting content to specified register.
Appended entries are separated by newlines."
  (set-register reg
                (concat
                 (get-register reg) "\n" (funcall generator )))
  (message
   "Accumulated %d lines"
   (length (split-string (get-register reg) "\n"))))

;;; Bug Reporter:
(defconst emacsvox-bug-address "emacsvox@emacsvox.net" "List address")

(defun emacsvox-submit-bug ()
  "Function to submit a bug to the Emacsvox list"
  (interactive)
  (require 'reporter)
  (when
      (yes-or-no-p "Are you sure you want to submit a bug report? ")
    (let ((reporter-prompt-for-summary-p t)
          (vars
           '(
             window-system window-system-version emacs-version system-type
             emacsvox-version emacsvox-show-point
             emacsvox-show-point-presentation
             tts-program tts-speech-rate tts-character-scale
             tts-split-caps tts-punctuation-mode visual-line-mode
             emacsvox-line-echo  emacsvox-word-echo emacsvox-character-echo
             emacsvox-audio-indentation)))
      (mapc
       #'(lambda (x)
           (if (not (and (boundp x) (symbol-value x)))
               (setq vars (delq x vars))))
       vars)
      (when reporter-prompt-for-summary-p ; to appease compiler
        (reporter-submit-bug-report
         emacsvox-bug-address
         (concat "Emacsvox: " emacsvox-version)
         vars nil nil
         "Description of Problem:")))))
(provide 'emacsvox-speak)

;;; emacsvox-speak.el ends here

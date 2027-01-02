;;; emacsvox-advice-editing.el --- Core editing feedback -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1995, 1996, 1997 by T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, Speech, Advice, Spoken output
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

;; Core editing feedback.
;; Load through `emacsvox-advice'.  The facade owns activation.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'emacsvox-preamble)
(require 'emacsvox-input-protection)
(require 'emacsvox-aural-submission)

(defun emacsvox--interactive-edit-p (target operation)
  "Recognize TARGET and commands delegating OPERATION to TARGET."
  (or (ems-interactive-p target)
      (and (memq target '(comment-region uncomment-region))
           (or (ems-interactive-p 'comment-or-uncomment-region)
               (ems-interactive-p 'comment-line)))
      (pcase operation
        ('uppercase (ems-interactive-p 'upcase-dwim))
        ('lowercase (ems-interactive-p 'downcase-dwim))
        ('capitalize (ems-interactive-p 'capitalize-dwim)))))

(defun emacsvox--case-word-around
    (target operation final-message original arguments)
  "Call ORIGINAL with ARGUMENTS and confirm TARGET's completed case change.
Keep forward word review, using FINAL-MESSAGE after editing the last word.
For a negative count read the affected span.  Cue OPERATION only on change."
  (if (or (not (emacsvox--interactive-edit-p target operation))
          (emacsvox-aural--password-input-start))
      (apply original arguments)
    (let* ((source (current-buffer))
           (count (car arguments))
           (before (point))
           changed
           ;; Case conversion advances the modification tick even for
           ;; identical text.  It reports a changed range only for edits.
           (record (lambda (_start _end _old-length)
                     (when (eq source (current-buffer)) (setq changed t))))
           (result (let ((after-change-functions
                          (cons record after-change-functions)))
                     (apply original arguments))))
      (when changed (emacsvox-speak-edit-operation operation))
      (cond
       ((zerop count) nil)
       ((and (not changed) (= before (point))) (message "No change"))
       ((< count 0)
        (let ((end (point)))
          (save-excursion
            (forward-word count)
            (emacsvox-speak-region (point) end))))
       (t
        (save-excursion
          (skip-syntax-forward " ")
          (if (eobp)
              (message "%s" (if changed final-message "No change"))
            (emacsvox-speak-word)))))
      result)))

(defun emacsvox--tie-tex-words (n module command)
  "Join words across N horizontal gaps and report COMMAND in MODULE."
  (let ((count (prefix-numeric-value n))
        (speak (ems-interactive-p command))
        start end)
    (when (> count 0)
      (save-match-data
        (save-excursion
          (skip-chars-forward " \t")
          (when (looking-at "[[:alnum:]]")
            (skip-chars-backward "[:alnum:]")
            (setq start (point))
            (skip-chars-forward "[:alnum:]")
            (while (and (> count 0) (looking-at "\\([ \t]+\\)[[:alnum:]]"))
              (delete-region (point) (match-end 1))
              (insert "~")
              (skip-chars-forward "[:alnum:]")
              (setq end (point) count (1- count)))))))
    (when end
      (goto-char end)
      (when speak
        (emacsvox-aural-submit
         (subst-char-in-string ?~ ?\s (emacsvox-aural-source-substring start end))
         :module module :occasion 'edit
         :facts (list :role 'code-construct :events '(object-changed)
                      :code-edit-kind command)
         :compatibility-actions (list (emacsvox-aural-compatibility-icon 'modified-object))
         :delivery-policy 'replaceable :replacement-key 'speaker
         :interruption-policy 'lane)))))

(defun emacsvox--advice-upcase-word-around (original &rest arguments)
  "Report the result of `upcase-word'."
  (emacsvox--case-word-around
   'upcase-word 'uppercase "Upper cased final word in buffer"
   original arguments))

(defun emacsvox--advice-downcase-word-around (original &rest arguments)
  "Report the result of `downcase-word'."
  (emacsvox--case-word-around
   'downcase-word 'lowercase "Lower cased final word in buffer"
   original arguments))

(defun emacsvox--advice-capitalize-word-around (original &rest arguments)
  "Report the result of `capitalize-word'."
  (emacsvox--case-word-around
   'capitalize-word 'capitalize "Capitalized final word in buffer"
   original arguments))

(defun emacsvox--advice-insert-char-after (character &optional count &rest _)
  "Speak the name of CHARACTER when COUNT copies were inserted."
  (when (and (ems-interactive-p 'insert-char) (> (or count 1) 0))
    (emacsvox-speak--inserted-character character t)))

(defun emacsvox--protected-deletion-p (text)
  "Return non-nil if the removal includes protected characters in TEXT."
  (or (text-property-not-all 0 (length text) 'emacsvox-aural--masked-password nil text)
      (text-property-not-all 0 (length text) 'secret nil text)))

(defun emacsvox--hidden-deletion-p (text)
  "Return non-nil if the whole of TEXT was folded before deletion."
  (and (> (length text) 0)
       (not (text-property-not-all
             0 (length text) emacsvox-aural-source-invisible-property t text))))

(defvar emacsvox-speak--redact-character)
(declare-function emacsvox-speak--character-text "emacsvox-speak-characters" (text))

(defun emacsvox--deleted-character-voice (text)
  "Return the active source voice of the first character removed in TEXT."
  (when (emacsvox-aural-voice-lock-enabled-p)
    (emacsvox-aural--string-style
     text 0 (emacsvox-aural--string-face-snapshot text 0))))

(defcustom emacsvox-whitespace-deletion-feedback 'column
  "What to hear when Backspace or forward deletion removes several spaces or tabs.
`column' says the column you reached.  `count' says how many characters
you deleted, counting each tab once.  `cue-only' leaves just the configured
edit cue.  Single characters and mode-specific indentation reports keep
their usual feedback."
  :type '(choice (const :tag "Say the new column" column)
                 (const :tag "Count deleted characters" count)
                 (const :tag "Play only the edit cue" cue-only))
  :group 'emacsvox-aural)

(defun emacsvox--horizontal-deletion-p (text)
  "Return non-nil when TEXT consists of several spaces or tabs."
  (and (> (length text) 1) (string-match-p "\\`[ \t]+\\'" text)))

(defun emacsvox--deletion-text (text &optional description)
  "Describe removed TEXT, keeping source voices.
Use DESCRIPTION for an edit such as a change in indentation."
  (cond
   ((emacsvox--protected-deletion-p text) "dot")
   ((emacsvox--hidden-deletion-p text) "Deleted hidden text")
   (description)
   ((emacsvox--horizontal-deletion-p text)
    (pcase emacsvox-whitespace-deletion-feedback
      ('count (format "%d characters" (length text)))
      ('cue-only nil)
      (_ (format "Column %d" (current-column)))))
   ((= 1 (length text))
    (let* ((char (aref text 0))
           (voice (emacsvox--deleted-character-voice text))
           (name (if (or (emacsvox-is-alpha-p char) (emacsvox--route-script-letter-p char))
                     (char-to-string char)
                   (tts-char-to-speech char))))
      (unless (emacsvox-aural-voice-inaudible-p voice)
        (let ((emacsvox-speak--redact-character
               (get-text-property 0 'emacsvox-aural--password-source text)))
          (emacsvox-speak--character-text (if voice (propertize name 'personality voice) name))))))
   (t
    (remove-text-properties 0 (length text) '(auditory-icon nil) text)
    text)))

(defun emacsvox--present-whitespace-deletion (removed)
  "Present a character command that deleted the spaces and tabs in REMOVED."
  (let ((module (or emacsvox-aural-submission-module emacsvox-aural-module 'core))
        (facts '(:edit-operation deletion)))
    (if-let* ((text (emacsvox--deletion-text removed)))
        (emacsvox-aural-submit text :module module :occasion 'edit :facts facts)
      (emacsvox-aural-submit-actions :module module :occasion 'edit :facts facts))))

(defun emacsvox--speak-deleted-character (text)
  "Use the character reader for TEXT unless its voice is muted."
  (unless (emacsvox-aural-voice-inaudible-p (emacsvox--deleted-character-voice text))
    (let ((emacsvox-speak--redact-character
           (get-text-property 0 'emacsvox-aural--password-source text)))
      (emacsvox-speak-this-char (aref text 0)))))

(defun emacsvox--present-deletion (target text)
  "Announce TEXT removed by TARGET, using the character reader for one key."
  (cond
   ((emacsvox--protected-deletion-p text)
    (tts-speak "dot")
    (when (memq target '(evil-delete-char evil-delete-backward-char
                         evil-delete evil-delete-line))
      (emacsvox-speak-edit-operation 'deletion)))
   ((emacsvox--hidden-deletion-p text)
    (emacsvox-aural-submit
     "Deleted hidden text"
     :module (or emacsvox-aural-submission-module emacsvox-aural-module 'core)
     :occasion 'edit :facts '(:edit-operation deletion)))
   ((eq target 'delete-blank-lines)
    ;; Count the final line even when the buffer ended without a newline.
    (let ((lines (+ (cl-count ?\n text) (if (string-suffix-p "\n" text) 0 1))))
      (emacsvox--speak-region-result
       (format "Deleted %d blank line%s" lines (if (= lines 1) "" "s"))
       'edit 'deletion)))
   ((and (= (length text) 1)
         (memq target '(evil-delete-char evil-delete-backward-char)))
    ;; Evil has always played the edit cue after the character.
    (emacsvox--speak-deleted-character text)
    (emacsvox-speak-edit-operation 'deletion))
   ((and (= (length text) 1)
         (memq target '(delete-char delete-forward-char delete-backward-char
                        backward-delete-char backward-delete-char-untabify)))
    (emacsvox-speak-edit-operation 'deletion)
    (emacsvox--speak-deleted-character text))
   (t
    (let ((line-kill (memq target '(kill-line kill-visual-line kill-whole-line widget-kill-line
                                    ido-kill-buffer-at-head evil-delete-line))))
      (emacsvox-aural-submit
       text :occasion 'edit :facts '(:edit-operation deletion)
       :delivery-policy (when line-kill 'replaceable)
       :interruption-policy (when line-kill 'lane)
       :compatibility-actions
       (when (or line-kill (memq target '(kill-sexp kill-sentence evil-delete)))
         (list (emacsvox-aural-compatibility-icon 'delete-object))))))))

(defvar emacsvox--character-deletion-presenter nil
  "Buffer and presenter for a delegated interactive character deletion.
The car is the input buffer and the cdr handles the removed text.")

(defun emacsvox--deletion-around
    (target original arguments &optional separator present first-only)
  "Call ORIGINAL with ARGUMENTS and report the deletion made by TARGET.
Capture the range Emacs chooses, including a selection or a negative count.
Use SEPARATOR between disjoint pieces such as rows in a block selection.
If supplied, PRESENT receives the removed text after a successful edit.
It can submit one main speech transaction that replaces pending repeats.
FIRST-ONLY ignores later removals such as automatic alignment edits.
The password prompt owns its own feedback."
  (if (or (not (ems-interactive-p target))
          (emacsvox-aural--password-input-start))
      (apply original arguments)
    (let* ((source (current-buffer))
           (present (or present
                        (and (eq source (car emacsvox--character-deletion-presenter))
                             (memq target '(delete-char delete-forward-char
                                            backward-delete-char delete-backward-char
                                            backward-delete-char-untabify))
                             (cdr emacsvox--character-deletion-presenter))))
           (size (buffer-size))
           pending removed first final-length
           (capture
            (lambda (start end)
              (when (and (eq (current-buffer) source) (< start end)
                         (not (and first-only removed)))
                (setq pending (emacsvox-aural-source-substring start end)))))
           (record
            (lambda (start end old-length)
              (when (and pending (eq source (current-buffer)))
                ;; A whole-line kill deletes the two sides of point separately.
                (when (and (= start end) (= old-length (length pending)))
                  (setq removed (if (and first (< start first))
                                    (concat pending separator removed)
                                  (concat removed (and removed separator) pending))
                        first start final-length old-length))
                (setq pending nil))))
           ;; Modes such as Smartparens can install their own hooks during
           ;; the edit.  A temporary binding would discard those hooks on exit.
           (result
            (unwind-protect
                (progn
                  (add-hook 'before-change-functions capture nil t)
                  (add-hook 'after-change-functions record nil t)
                  (apply original arguments))
              (when (buffer-live-p source)
                (with-current-buffer source
                  (remove-hook 'before-change-functions capture t)
                  (remove-hook 'after-change-functions record t))))))
      (when (eq source (current-buffer))
        (when (and removed (emacsvox--horizontal-deletion-p removed)
                   (or present
                       (memq target '(delete-char delete-forward-char delete-backward-char
                                      backward-delete-char backward-delete-char-untabify
                                      evil-delete-char evil-delete-backward-char))))
          ;; Untabifying expands a tab, deletes it and then deletes spaces.
          ;; Count the final edit once.  Keep the tab for a single Backspace.
          (when (and (< final-length (length removed))
                     (< (- size (buffer-size)) (length removed))
                     (string-match-p "\\` +\t+\\'" removed)
                     (not (emacsvox--protected-deletion-p removed)))
            (setq removed (substring removed (- final-length))))
          (when (and (not present) (> (length removed) 1))
            (setq present #'emacsvox--present-whitespace-deletion)))
        (cond
         ((and removed present)
          (let ((emacsvox-aural-submission-lane 'main)
                (emacsvox-aural-submission-delivery-policy 'replaceable)
                (emacsvox-aural-submission-replacement-key target)
                (emacsvox-aural-submission-interruption-policy 'lane))
            (funcall present removed)))
         (removed (emacsvox--present-deletion target removed))
         ((eq target 'delete-blank-lines)
          (emacsvox--speak-region-result "No blank lines deleted"))
         ((and (eq target 'evil-delete-char) (eobp))
          (emacsvox-speak-char t))))
      result)))

(declare-function emacsvox-speak--present-physical-line "emacsvox-speak")

(defun emacsvox--present-code-line (module icon &optional phase)
  "Read MODULE's destination with ICON at its usual PHASE."
  (emacsvox-aural-call-with-submission
   #'emacsvox-speak--present-physical-line
   :arguments (list nil (list (emacsvox-aural-compatibility-icon icon phase)))
   :module module :occasion 'navigation :facts '(:events (focus-entered))))

(defun emacsvox--code-movement-around (module target icon phase original &rest arguments)
  "Read the destination of TARGET in MODULE only when ORIGINAL moves.
Pass ARGUMENTS through unchanged.  Play ICON at PHASE with the line."
  (let ((start (point)) (buffer (current-buffer)))
    (prog1 (apply original arguments)
      (when (and (ems-interactive-p target)
                 (or (not (eq buffer (current-buffer))) (/= (point) start)))
        (emacsvox--present-code-line module icon phase)))))

(defun emacsvox--code-deletion-around
    (module target original arguments &optional line-break region-command)
  "Present a character or selection removed by TARGET in MODULE.
Pass ARGUMENTS unchanged to ORIGINAL.  For a whitespace run that
crosses a line boundary, LINE-BREAK can request the name of the
`newline' character or t for the new column.
REGION-COMMAND means the command treats a selection as the target even
with a count or when ordinary deletion ignores the selection."
  (if (not (eq ems--interactive-fn-name target))
      (apply original arguments)
    (let* ((count (prefix-numeric-value (car arguments)))
           (region (and (or region-command (and (= count 1) delete-active-region))
                        (use-region-p)
                        (cons (region-beginning) (region-end)))))
      (emacsvox--deletion-around
       target original arguments nil
       (lambda (removed)
         ;; A forward command may leave the active selection in place.
         (let* ((selection (and region (= (point) (car region))
                                (= (+ (point) (length removed)) (cdr region))))
                (run (and line-break (> (length removed) 1)
                          (string-match-p "[\n\r\f]" removed)
                          (string-match-p "\\`[ \t\n\r\f]+\\'" removed)))
                (text (if selection "Deleted selection"
                        (emacsvox--deletion-text
                         removed (when run
                                   (if (eq line-break 'newline)
                                       (tts-char-to-speech ?\n)
                                     (format "Column %d" (current-column)))))))
                (facts (list :role 'code-construct :events '(object-changed)
                             :syntax-role 'character
                             :code-edit-kind (if selection 'delete-selection 'delete-character)
                             :edit-operation 'deletion)))
           (if text
               (emacsvox-aural-submit text :module module :facts facts :occasion 'edit)
             (emacsvox-aural-submit-actions :module module :facts facts :occasion 'edit))))))))

(defvar emacsvox--backward-deletion-buffer nil
  "Buffer where the calling command reports a delegated Backspace.")

(defun emacsvox--backward-delete-char-around (target original arguments)
  "Present the deletion made by TARGET with ORIGINAL and ARGUMENTS."
  (if (eq emacsvox--backward-deletion-buffer (current-buffer))
      (apply original arguments)
    (emacsvox--deletion-around target original arguments)))

(defun emacsvox--advice-delete-forward-char-around (original &rest arguments)
  "Announce the text removed by delete-forward-char."
  (emacsvox--deletion-around 'delete-forward-char original arguments))

(defvar emacsvox--delete-char-observer nil
  "Function to observe a delegated `delete-char' before it removes text.
Receives the signed count.  The calling command owns confirmation.")

(defun emacsvox--advice-delete-char-around (original &rest arguments)
  "Announce the text removed by delete-char."
  (when emacsvox--delete-char-observer
    (funcall emacsvox--delete-char-observer (car arguments)))
  (emacsvox--deletion-around 'delete-char original arguments))

(defun emacsvox--advice-kill-word-around (original &rest arguments)
  "Announce the text removed by kill-word."
  (emacsvox--deletion-around 'kill-word original arguments))

(defun emacsvox--advice-backward-kill-word-around (original &rest arguments)
  "Announce the text removed by backward-kill-word."
  (emacsvox--deletion-around 'backward-kill-word original arguments))

(defun emacsvox--advice-kill-sexp-around (original &rest arguments)
  "Announce the text removed by kill-sexp."
  (emacsvox--deletion-around 'kill-sexp original arguments))

(defun emacsvox--advice-kill-sentence-around (original &rest arguments)
  "Announce the text removed by kill-sentence."
  (emacsvox--deletion-around 'kill-sentence original arguments))

(defun emacsvox--advice-kill-line-around (original &rest arguments)
  "Announce the text removed by kill-line."
  (emacsvox--deletion-around 'kill-line original arguments))

(defun emacsvox--advice-kill-visual-line-around (original &rest arguments)
  "Announce the text removed by kill-visual-line."
  (emacsvox--deletion-around 'kill-visual-line original arguments))

(defun emacsvox--advice-kill-whole-line-around (original &rest arguments)
  "Announce the text removed by kill-whole-line."
  (emacsvox--deletion-around 'kill-whole-line original arguments))

(defun emacsvox--advice-delete-blank-lines-around (original &rest arguments)
  "Report the blank lines removed by ORIGINAL with ARGUMENTS."
  (emacsvox--deletion-around 'delete-blank-lines original arguments))

(defun emacsvox--advice-delete-space-around (original &rest arguments)
  "Cue whitespace deletion only if ORIGINAL with ARGUMENTS removed text."
  (if (or (not (or (ems-interactive-p 'delete-horizontal-space)
                   (ems-interactive-p 'delete-all-space)))
          (emacsvox-aural--password-input-start))
      (apply original arguments)
    (let ((size (buffer-size)))
      (prog1 (apply original arguments)
        (when (< (buffer-size) size)
          (emacsvox-aural-submit-actions
           :module (or emacsvox-aural-submission-module emacsvox-aural-module 'core)
           :occasion 'edit :facts '(:edit-operation deletion)
           :compatibility-actions
           (list (emacsvox-aural-compatibility-icon 'delete-object))))))))

(defun emacsvox--advice-untabify-after (start end &rest _)
  "Fix NBSP chars."
  (save-excursion
    (save-restriction
      (narrow-to-region start end) (goto-char start)
      (while (re-search-forward (format "[%c]+" 160) end 'no-error)
        (replace-match " ")))))

(declare-function emacsvox-speak--echo-result "emacsvox-speak-status"
                  (module text facts occasion &optional icon))
(declare-function track-changes-register "track-changes")
(declare-function track-changes-fetch "track-changes" (id func))
(declare-function track-changes-unregister "track-changes" (id))

(defun emacsvox--format-result (original arguments)
  "Return (RESULT . CHANGED) after ORIGINAL formats text with ARGUMENTS.
Filling and centering can delete and reinsert identical whitespace.
Compare only the affected range, ignoring changes in text properties."
  (require 'track-changes)
  (let* ((source (current-buffer))
         (tracker (track-changes-register #'ignore)))
    (unwind-protect
        (let ((result (apply original arguments)))
          (cons result
                (and (eq source (current-buffer))
                     (track-changes-fetch
                      tracker
                      (lambda (start end before)
                        (and (stringp before)
                             (not (equal before (buffer-substring-no-properties start end)))))))))
      (when (buffer-live-p source)
        (with-current-buffer source (track-changes-unregister tracker))))))

(defun emacsvox--format-around (target original arguments icon &optional text)
  "Give ICON and optional TEXT only for a change by interactive TARGET.
Return the result of ORIGINAL with ARGUMENTS."
  (if (not (ems-interactive-p target))
      (apply original arguments)
    (pcase-let ((`(,result . ,changed) (emacsvox--format-result original arguments)))
      (when changed
        (if text
            (emacsvox-speak--echo-result
             (or emacsvox-aural-module 'core) text '(:events (object-changed)) 'edit icon)
          (emacsvox-icon icon)))
      result)))

(defun emacsvox--advice-center-line-around (original &rest arguments)
  "Report centering by ORIGINAL with ARGUMENTS."
  (emacsvox--format-around
   'center-line original arguments 'center
   (if (= 1 (abs (prefix-numeric-value (car arguments))))
       "Centered current line" "Centered lines")))

(defun emacsvox--advice-center-region-around (original &rest arguments)
  "Report the selection centered by ORIGINAL with ARGUMENTS."
  (emacsvox--region-edit-around
   'center-region "Centered" original arguments 'center))

(defun emacsvox--advice-center-paragraph-around (original &rest arguments)
  "Report a paragraph centered by ORIGINAL with ARGUMENTS."
  (emacsvox--format-around
   'center-paragraph original arguments 'center "Centered current paragraph"))

(defun emacsvox--advice-fill-paragraph-around (original &rest arguments)
  "Follow ORIGINAL with ARGUMENTS to the paragraph or active selection."
  (if (and (eq ems--interactive-fn-name 'fill-paragraph)
           (cadr arguments) (use-region-p))
      ;; Emacs delegates the active selection to `fill-region'.
      (let ((ems--interactive-fn-name 'fill-region)) (apply original arguments))
    (emacsvox--format-around
     'fill-paragraph original arguments 'fill-object "Filled current paragraph")))

(defun emacsvox--advice-lisp-fill-paragraph-around (original &rest arguments)
  "Report a Lisp paragraph filled by ORIGINAL with ARGUMENTS."
  (emacsvox--format-around
   'lisp-fill-paragraph original arguments 'fill-object "Filled current paragraph"))

(defun emacsvox--advice-fill-region-around (original &rest arguments)
  "Report the selection filled by ORIGINAL with ARGUMENTS."
  (emacsvox--region-edit-around
   'fill-region "Filled" original arguments 'fill-object))

(defun emacsvox--advice-comment-dwim-after (&rest _)
  "Speak the affected text after an interactive comment command."
  (when (ems-interactive-p 'comment-dwim)
    (cond
     ((use-region-p)
      (emacsvox-speak-region (region-beginning) (region-end)))
     (t (emacsvox-speak-line)))
    (emacsvox-icon 'task-done)))

(defun emacsvox--advice-comment-region-around (original &rest arguments)
  "Report the comment operation performed by ORIGINAL with ARGUMENTS."
  (let ((prefix (nth 2 arguments)))
    (emacsvox--region-edit-around
     'comment-region
     (if (or (consp prefix) (< (prefix-numeric-value prefix) 0))
         "Uncommented"
       "Commented")
     original arguments)))

(defun emacsvox--advice-uncomment-region-around (original &rest arguments)
  "Report the comments removed by ORIGINAL with ARGUMENTS."
  (emacsvox--region-edit-around
   'uncomment-region "Uncommented" original arguments))

(defvar-local emacsvox--output-flush-start nil
  "Marker at the last notice inserted by Eshell or Comint on clearing output.")

(defun emacsvox--command-output-start (start end)
  "Skip a known flush notice at START of the command result ending at END.
A command can print the very same string.  Only skip a notice we observed."
  (let* ((notice "*** output flushed ***\n")
         (after (+ start (length notice))))
    (if (and emacsvox--output-flush-start
             (= start emacsvox--output-flush-start)
             (<= after end)
             (equal notice (buffer-substring-no-properties start after)))
        after
      start)))

(defvar emacsvox-speak--passage-icon)
(declare-function emacsvox-speak--present-line-condition "emacsvox-speak")

(defun emacsvox--review-command-output (start end)
  "Read the nonempty result from START to END with the movement cue.
Preserve the usual blank line feedback for a result with no words."
  (let ((emacsvox-speak--passage-icon 'large-movement))
    (if (save-excursion
          (goto-char start)
          (skip-chars-forward " \t\r\n" end)
          (= (point) end))
        (emacsvox-speak--present-line-condition
         (if (eq (char-after start) ?\n) 'empty 'whitespace-only)
         (list (emacsvox-aural-compatibility-icon 'large-movement)))
      (emacsvox-speak-region start end))))

(defun emacsvox--kill-ring-facts (result)
  "Return the presentation facts for a kill ring RESULT."
  (list :kill-ring-result result
        :events (pcase result
                  ('copy '(operation-completed))
                  ('copy-declined '(operation-failed))
                  ((or 'cut 'cut-declined) '(object-changed)))))

(defun emacsvox--speak-region-result (text &optional occasion operation icon result)
  "Display and speak TEXT once for OCCASION, OPERATION, ICON and kill ring RESULT."
  (let ((emacsvox-speak-messages nil))
    (message "%s" text))
  (emacsvox-aural-submit
   text :module (or emacsvox-aural-module 'core)
   :occasion (or occasion 'state-change) :lane 'main
   :facts (append (when operation (list :edit-operation operation))
                  (when result (emacsvox--kill-ring-facts result)))
   :compatibility-actions
   (when icon (list (emacsvox-aural-compatibility-icon icon)))
   :delivery-policy 'replaceable :replacement-key 'speaker
   :interruption-policy 'lane))

(defun emacsvox--region-edit-around
    (target action original arguments &optional icon operation)
  "Report ACTION, ICON and OPERATION when interactive TARGET edits a region.
Count the range in ARGUMENTS before ORIGINAL can move its end."
  (let ((line-command (eq ems--interactive-fn-name 'comment-line)))
    (if (not (emacsvox--interactive-edit-p target operation))
        (apply original arguments)
      (let* ((start (car arguments))
             (end (cadr arguments))
             ;; A backward comment-line range starts at the newline
             ;; just before the first affected line.
             (count (count-lines
                     (if (and line-command (< start end) (eq (char-after start) ?\n))
                         (1+ start) start)
                     end))
             (source (current-buffer))
             (tick (buffer-chars-modified-tick))
             changed
             (record (lambda (_start _end _old-length)
                       (when (eq source (current-buffer)) (setq changed t))))
             (result
              (if (memq target '(center-region fill-region))
                  (let ((edit (emacsvox--format-result original arguments)))
                    (setq changed (cdr edit))
                    (car edit))
                (let ((after-change-functions (cons record after-change-functions)))
                  (apply original arguments)))))
        ;; Combined comment edits can run change hooks without editing text.
        ;; Conversely, case conversion may advance the tick without a change.
        (if (and changed (/= tick (buffer-chars-modified-tick)))
            (emacsvox--speak-region-result
             (format "%s %d %sline%s" action count
                     (if line-command "" "selected ")
                     (if (= count 1) "" "s"))
             'edit operation icon)
          (emacsvox--speak-region-result "No change"))
        result))))

(defvar emacsvox--message-presenter)
(defvar emacsvox--quiet-progress-text)

(defun emacsvox--advice-indent-for-tab-command-around (original &rest args)
  "Report the column reached by ORIGINAL with ARGS unless Tab completed a field."
  (cond
   ((not (eq ems--interactive-fn-name 'indent-for-tab-command))
    (apply original args))
   ((use-region-p)
    (setq ems--interactive-fn-name 'indent-region)
    (apply original args))
   (t
    (let* ((start (point))
           (source (current-buffer))
           (edit (emacsvox--format-result original args)))
      ;; Completion consumes the marker, even when it reports no match.
      (when (and (ems-interactive-p 'indent-for-tab-command)
                 (eq source (current-buffer)) (or (cdr edit) (/= start (point))))
        (emacsvox-speak--echo-result
         (or emacsvox-aural-module 'core) (format "Column %d" (current-column))
         (if (cdr edit) '(:events (object-changed)) '(:events (focus-entered)))
         (if (cdr edit) 'edit 'navigation) 'fill-object))
      (car edit)))))

(defun emacsvox--advice-indent-region-around (original &rest args)
  "Report one completed indentation when ORIGINAL with ARGS changes the region."
  (if (not (eq ems--interactive-fn-name 'indent-region))
      (apply original args)
    (let* ((emacsvox--quiet-progress-text "Indenting region...")
           (outer (bound-and-true-p emacsvox--message-presenter))
           (emacsvox--message-presenter
            (lambda (message result)
              (or (and outer (funcall outer message result))
                  (equal result "Indenting region...done"))))
           (edit (emacsvox--format-result original args)))
      ;; A mode such as Python can report a more specific result.
      (when (and (ems-interactive-p 'indent-region) (cdr edit))
        (emacsvox-speak--echo-result
         (or emacsvox-aural-module 'core) "Indented region"
         '(:events (object-changed)) 'edit 'fill-object))
      (car edit))))

(defun emacsvox--repl-return-result
    (module position start current output-start output-end prompt)
  "Read MODULE's result for Return at POSITION, using the REPL's markers.
START and CURRENT are the input start before and after the command.
OUTPUT-START, OUTPUT-END and PROMPT describe the reply, if one arrived."
  (cond
   ;; The same input can now contain a recalled expression or a new
   ;; indented line.  Keep the native incomplete input message audible.
   ((= current start)
    (cond ((< position start) (emacsvox--present-code-line module 'select-object))
          ((or (not emacsvox-speak-messages) inhibit-message)
           (emacsvox-speak-line))))
   ((and output-start output-end (<= start output-start)
         (< output-start output-end) (<= output-end current))
    (emacsvox-aural-submit
     (emacsvox-aural-source-substring output-start output-end)
     :module module :occasion 'navigation
     :compatibility-actions (list (emacsvox-aural-compatibility-icon 'close-object 'after))))
   ((and prompt (>= prompt start))
    (emacsvox--present-code-line module 'close-object))
   (t (emacsvox-icon 'close-object))))

(defun emacsvox--repl-history-pattern (pattern previous start)
  "Protect a literal prefix from START quoted in a REPL history PATTERN.
A repeated search reuses PREVIOUS with its existing marks."
  (if (or (not (stringp pattern)) (eq pattern previous)
          (not start) (not (<= (point-min) start (point))))
      pattern
    (let* ((raw (buffer-substring-no-properties start (point)))
           (prefix (emacsvox--protect-choice-text raw start (point))))
      (if (or (eq prefix raw) (not (equal pattern (concat "^" (regexp-quote raw)))))
          pattern
        ;; Quoting a metacharacter drops text properties and shifts all
        ;; subsequent ranges.  Quote each run with its own speech marks.
        (concat (propertize "^" 'emacsvox--repl-prefix-length (length raw))
                (mapconcat
                 (pcase-lambda (`(,from ,to ,props))
                   (apply #'propertize (regexp-quote (substring raw from to)) props))
                 (object-intervals prefix) ""))))))

(defun emacsvox--repl-recall-prefix (args pattern start)
  "Keep a marked PATTERN prefix when ARGS replaces REPL input from START."
  (if-let* (start pattern
            ((not (string-empty-p pattern)))
            (size (get-text-property 0 'emacsvox--repl-prefix-length pattern))
            (text (car args))
            ((<= size (length text)))
            ((<= (point-min) start (+ start size) (point-max)))
            (prefix (substring text 0 size))
            ((equal pattern (concat "^" (regexp-quote prefix)))))
      (cons (concat (emacsvox--protect-choice-text prefix start (+ start size))
                    (substring text size))
            (cdr args))
    args))

(defun emacsvox--repl-history-around
    (module key start-function target original &rest arguments)
  "Read MODULE's input from START-FUNCTION after a recall by TARGET.
Use KEY for repeated requests and preserve native boundary messages."
  (if (not (ems-interactive-p target))
      (apply original arguments)
    (let* ((tick (buffer-chars-modified-tick))
           (outer (bound-and-true-p emacsvox--message-presenter))
           (emacsvox--message-presenter
            (lambda (args result)
              (or (and (member (car args) '("%s%s" "History item: %d")) (stringp result)
                       (string-prefix-p "History item: " result))
                  (and outer (funcall outer args result))))))
      (prog1 (apply original arguments)
        (when-let* (((/= tick (buffer-chars-modified-tick)))
                    (start (funcall start-function)))
          (emacsvox-aural-submit
           (emacsvox-aural-source-substring start (point-max))
           :module module :occasion 'navigation :facts '(:events (focus-entered))
           :compatibility-actions (list (emacsvox-aural-compatibility-icon 'large-movement))
           :delivery-policy 'replaceable :replacement-key key
           :interruption-policy 'lane))))))

(defun emacsvox--region-deletion-around
    (target original beginning end arguments)
  "Call ORIGINAL and announce an interactive region deletion.
TARGET identifies the advised command.  BEGINNING and END are the affected
range, and ARGUMENTS contains any remaining arguments for ORIGINAL."
  (if (not (ems-interactive-p target))
      (apply original beginning end arguments)
    (let* ((count (count-lines beginning end))
           (size (buffer-size))
           (cut (not (eq target 'delete-region)))
           (outer (bound-and-true-p emacsvox--message-presenter))
           (transform kill-transform-function)
           declined
           (result
            (if (not (and cut transform))
                (apply original beginning end arguments)
              (let ((kill-transform-function
                     (lambda (text)
                       (let* ((kill-transform-function transform)
                              (saved (funcall transform text)))
                         (setq declined (null saved))
                         saved)))
                    ;; Emacs can report a successful read-only copy even
                    ;; after the filter has refused it.
                    (emacsvox--message-presenter
                     (lambda (args message)
                       (or (and declined
                                (equal args '("Read only text copied to kill ring"))
                                (setq declined 'read-only))
                           (and outer (funcall outer args message))))))
                (apply original beginning end arguments)))))
      (cond
       ((< (buffer-size) size)
        (emacsvox--speak-region-result
         (if declined
             (format "Deleted %d line%s. Not copied" count (if (= count 1) "" "s"))
           (format "%s region containing %d line%s"
                   (if cut "Killed" "Deleted") count (if (= count 1) "" "s")))
         'edit 'deletion 'delete-object
         (when cut (if declined 'cut-declined 'cut))))
       ((eq declined 'read-only)
        (emacsvox--speak-region-result
         "Read only. Nothing copied" nil nil nil 'copy-declined)))
      result)))

(defun emacsvox--advice-delete-region-around
    (original beginning end)
  "Call ORIGINAL and announce interactive deletion from BEGINNING to END."
  (emacsvox--region-deletion-around
   'delete-region original beginning end nil))

(defun emacsvox--observe-copy (original arguments &optional source declined)
  "Call ORIGINAL with ARGUMENTS and return (RESULT . COPIED-TEXT).
Emacs offers the accepted text to the clipboard writer after filtering,
even for a duplicate.  If a filter refuses the copy, return DECLINED
instead of COPIED-TEXT.  If there was no attempt to copy, return nil there.
Reading the clipboard here could import an unrelated value into the ring.
For plain text copies, SOURCE can supply the original speech protection.
Use t to retain protection from the text passed directly to `kill-new'."
  (let* ((write interprogram-cut-function) copied
         (transform kill-transform-function)
         (kill-transform-function
          (if (not (or source (and transform declined))) transform
            (lambda (text)
              (let* ((kill-transform-function transform)
                     (input (if (eq source t) text source))
                     (filter (lambda () (if transform (funcall transform text) text)))
                     ;; The comparison entry imported from the clipboard
                     ;; has its own source and must keep its own properties.
                     (saved (if (and input interprogram-cut-function)
                                (emacsvox--filter-kill 0 (length input) filter input)
                              (funcall filter))))
                ;; Emacs disables the writer during a clipboard import.
                (when (and (not saved) interprogram-cut-function)
                  (setq copied declined))
                saved))))
         (interprogram-cut-function
          (lambda (text)
            (let ((interprogram-cut-function write))
              (setq copied text)
              (when write (funcall write text))))))
    (cons (apply original arguments) copied)))

(defun emacsvox--copy-with-confirmation (text confirmation)
  "Copy TEXT and return CONFIRMATION only if the full text was accepted.
For a replacement, report its size without reading out a report or code."
  (let ((saved (cdr (emacsvox--observe-copy #'kill-new (list text) t 'declined))))
    (cond
     ((not (stringp saved)) "Nothing copied")
     ((equal saved text) confirmation)
     (t (format "Copied %d character%s" (length saved) (if (= (length saved) 1) "" "s"))))))

(defun emacsvox--advice-protect-kill-around (original &rest arguments)
  "Protect the ranges that ORIGINAL actually copies or deletes."
  (let* ((filter-buffer-substring-function
          (apply-partially #'emacsvox--extract-kill filter-buffer-substring-function))
         (transform kill-transform-function)
         (kill-transform-function
          (and transform
               (lambda (text)
                 (let ((kill-transform-function transform))
                   (emacsvox--filter-kill
                    0 (length text) (lambda () (funcall transform text)) text))))))
    (apply original arguments)))

(defun emacsvox--mark-printed-value (start end value &optional sensitive)
  "Keep marks and voices on VALUE as printed from START to END.
Protect the complete printed form for SENSITIVE settings, nested
values or an escaped string whose original offsets cannot be verified."
  (when (< start end)
    (save-excursion
      (save-match-data
        (let ((case-fold-search nil) (buffer-invisibility-spec nil) found)
          (when (and (stringp value) (not (string-empty-p value)))
            (goto-char start)
            ;; The property list can contain more than one copy of a
            ;; field value.  Mark each one before speaking the result.
            (while (search-forward value end t)
              (let ((from (- (point) (length value))))
                (setq found t)
                (emacsvox--restore-inserted-voices from (point) value)
                (when (emacsvox-aural--marked-string-p value)
                  (emacsvox--restore-inserted-masks from (emacsvox-aural--mask-passwords value))))))
          ;; The printer can also include a tooltip or button action
          ;; inside the string's own properties, beyond the matched text.
          (when (or sensitive
                    (and found (emacsvox-aural--private-printed-value-p (object-intervals value)))
                    (and (not found) (emacsvox-aural--private-printed-value-p value)))
            (put-text-property start end 'emacsvox-aural--password-source 'hidden)))))))

(defun emacsvox--correction-voice (start end)
  "Return the explicit voice shared by the whole spelling from START to END.
A correction can change every letter, so leave partial emphasis behind.
A temporary spelling highlight can cover the original voice."
  (let (voice)
    (catch 'mixed
      (while (< start end)
        (let* ((current (emacsvox-aural-source-text-property start 'personality))
               (mirror (get-text-property start 'emacsvox--overlay-personality))
               (original (if (and (consp mirror) (equal (car mirror) current))
                             (cdr mirror) current)))
          (unless (and original (or (null voice) (equal original voice)))
            (throw 'mixed nil))
          (setq voice original start (next-property-change start nil end))))
      voice)))

(defun emacsvox--apply-correction-voice (start end voice)
  "Keep VOICE on the spelling correction from START to END only."
  (when voice
    (with-silent-modifications
      (put-text-property start end 'personality voice)
      (emacsvox--overlay-nonsticky start end '(personality)))))

(defun emacsvox--replace-punctuation (start original args)
  "Keep speech marks if ORIGINAL replaces text from START to point.
A mode can replace a pair or cycle through several choices.  Restore
the marks before each hint or typing echo.  Pass ARGS through unchanged."
  (if (not (and start (<= (point-min) start) (< start (point))))
      (apply original args)
    (let* ((source (current-buffer))
           (mask (emacsvox-aural--word-protection start (point)))
           (voice (or (emacsvox--correction-voice start (point))
                      (cl-loop for pos from start below (point)
                               when (emacsvox-aural-voice-inaudible-p
                                     (emacsvox--correction-voice pos (1+ pos)))
                               return 'inaudible)))
           (restore
            (lambda (beg end _)
              (when (and (eq source (current-buffer)) (= beg start) (< beg end))
                (when mask (emacsvox--protect-yanked-range beg end mask t))
                (emacsvox--apply-correction-voice beg end voice)))))
      (if (not (or mask voice)) (apply original args)
        (unwind-protect
            (progn
              (add-hook 'after-change-functions restore nil t)
              (apply original args))
          (when (buffer-live-p source)
            (with-current-buffer source (remove-hook 'after-change-functions restore t))))))))

(declare-function emacsvox--refresh-overlay-secrets "emacsvox-advice")

(defun emacsvox--observe-choice-copy (original arguments source)
  "Observe ORIGINAL with ARGUMENTS and reapply speech marks from SOURCE.
SOURCE is the result of `emacsvox--plain-yank-choice' or t to use the
actual argument to `kill-new'.  Give filters the usual input and retain
voices only when the saved text matches."
  (let* ((transform kill-transform-function)
         (kill-transform-function
          (lambda (text)
            (let* ((kill-transform-function transform)
                   (choice (if (and interprogram-cut-function (eq source t))
                               (emacsvox--plain-yank-choice text)
                             source))
                   (saved (if transform (funcall transform text) text)))
              (if (and interprogram-cut-function (equal choice saved))
                  (let ((copy (copy-sequence saved)))
                    (pcase-dolist (`(,from ,to ,props) (object-intervals choice))
                      (when props (add-text-properties from to props copy)))
                    copy)
                saved)))))
    (emacsvox--observe-copy original arguments source 'declined)))

(defvar emacsvox--yank-rows nil
  "During a rectangle insertion, the target buffer followed by its rows.
Each entry has the form (STRING START END), most recent first.")

(defun emacsvox--protect-rectangle (string mask rows)
  "Apply MASK from STRING to the inserted ROWS in document order.
The old text between rows belongs to the destination.  A transform
that changed the rectangle can only affect the inserted pieces."
  (let ((matches (equal string (mapconcat #'car rows "\n")))
        (offset 0))
    (pcase-dolist (`(,row ,start ,end) rows)
      (let ((limit (+ offset (length row))))
        (if matches
            (emacsvox--protect-insertion row (substring mask offset limit) start end)
          (emacsvox--protect-yanked-range start end 'hidden t))
        (setq offset (1+ limit))))))

(defvar emacsvox--yank-handler nil
  "Single handler for the current paste, or nil.
Set to `protected' when the handler has applied the masks to the
text it inserts itself.  Point can move across unrelated text.")

(defun emacsvox--advice-insert-for-yank-around (original string)
  "Keep protected parts of STRING private if ORIGINAL strips their properties."
  (let* ((buffer (current-buffer)) (start (point))
         (mask (and (stringp string)
                    (or yank-transform-functions
                        (eq yank-excluded-properties t)
                        (memq 'secret yank-excluded-properties)
                        (memq 'emacsvox--overlay-secret yank-excluded-properties)
                        (memq 'eww-form yank-excluded-properties)
                        (memq 'emacsvox-aural--password-source yank-excluded-properties)
                        (text-property-not-all 0 (length string) 'yank-handler nil string))
                    (emacsvox-aural--mask-passwords string)))
         (parent emacsvox--yank-rows)
         (emacsvox--yank-handler
          (and mask (> (length string) 0)
               (not (next-single-property-change 0 'yank-handler string))
               (car-safe (get-text-property 0 'yank-handler string))))
         ;; Emacs hands each row back to `insert-for-yank'.  Record the
         ;; actual bounds after padding, tab expansion and transforms.
         (emacsvox--yank-rows
          (and mask (or parent (not (eq string mask)))
               (eq emacsvox--yank-handler 'rectangle--insert-for-yank)
               (list buffer))))
    (prog1 (funcall original (if (stringp string) (emacsvox--text-for-insertion string) string))
      (when (and (eq (car parent) buffer) (eq (current-buffer) buffer) (<= start (point)))
        (setcdr parent (append (or (cdr emacsvox--yank-rows)
                                  (list (list string start (point))))
                              (cdr parent))))
      (when (and mask (not (eq emacsvox--yank-handler 'protected))
                 (eq buffer (current-buffer)) (<= (point-min) start) (< start (point)))
        ;; Emacs can strip all properties after the insertion hook ran.
        (when (bound-and-true-p emacsvox--secret-overlays)
          (emacsvox--refresh-overlay-secrets start (point)))
        (unless (eq string mask)
          (if (cdr emacsvox--yank-rows)
              (emacsvox--protect-rectangle string mask (nreverse (cdr emacsvox--yank-rows)))
            (emacsvox--protect-insertion string mask start (point))))))))

(defun emacsvox--advice-read-from-kill-ring-around (original prompt)
  "Keep protection on the result of ORIGINAL without importing formatting."
  ;; Completion and history edits can change the text.  Read the properties
  ;; that survived in the prompt, then keep just the protected ranges.
  (if minibuffer-allow-text-properties (funcall original prompt)
    (let* ((minibuffer-allow-text-properties t)
           (selected (funcall original prompt))
           (result (substring-no-properties selected))
           (mask (emacsvox-aural--mask-passwords selected))
           (property 'emacsvox-aural--masked-password)
           (pos 0) start)
      ;; The chooser and the paste can have different active folds.
      (while (setq start (text-property-not-all pos (length mask) property nil mask))
        (setq pos (next-single-property-change start property mask (length mask)))
        (put-text-property start pos 'emacsvox-aural--password-source 'hidden result)
        (emacsvox--overlay-nonsticky start pos '(emacsvox-aural--password-source) result))
      result)))

(defun emacsvox--password-yank-p (start end)
  "Check whether START through END was pasted into a password field.
EWW may attach the field to the inserted characters after the command.
An isolated password at the start of a copy only masks its own span."
  (or (emacsvox-aural--password-input-start)
      (equal (plist-get (or (get-text-property end 'eww-form)
                            (and (> start (point-min))
                                 (get-text-property (1- start) 'eww-form)))
                        :type)
             "password")
      (and (< start end)
           (emacsvox-aural--concealed-at-p start)
           (>= (next-char-property-change start end) end))))

(declare-function emacsvox-speak--copy-content "emacsvox-speak" (text &optional source))

(defun emacsvox--present-copy (module text &optional facts)
  "Report MODULE's copy of TEXT, or the symbol `declined', with extra FACTS."
  (let ((accepted (stringp text)))
    (emacsvox-aural-submit
     (if accepted (emacsvox-speak--copy-content text text) "Nothing copied")
     :module module :occasion 'state-change :lane 'main
     :facts (append facts (emacsvox--kill-ring-facts
                           (if accepted 'copy 'copy-declined)))
     :compatibility-actions
     (when accepted (list (emacsvox-aural-compatibility-icon 'mark-object)))
     :delivery-policy 'replaceable :replacement-key 'speaker :interruption-policy 'lane)))

(defun emacsvox--advice-kill-region-around
    (original beginning end &rest arguments)
  "Call ORIGINAL and announce an interactive kill from BEGINNING to END."
  ;; With `kill-region-dwim', BEGINNING can be nil or an unrelated old mark.
  (if (memq (car arguments) '(emacs-word unix-word))
      (emacsvox--deletion-around
       'kill-region original (cons beginning (cons end arguments)))
    (emacsvox--region-deletion-around
     'kill-region original beginning end arguments)))

(defun emacsvox--advice-completion-kill-region-around
    (original beginning end &rest arguments)
  "Call ORIGINAL and announce an interactive completion-region kill.
BEGINNING, END, and ARGUMENTS are passed to ORIGINAL unchanged."
  (emacsvox--region-deletion-around
   'completion-kill-region original beginning end arguments))

(declare-function emacsvox--protect-logged-message "emacsvox-advice-messages" (text))

(defun emacsvox--protect-copy-sample (result)
  "Restore speech protection on a logged off-screen selection sample.
Emacs quotes the text next to mark without its properties.  Use the
actual sample length so either end can include newlines and quotes."
  (when (and message-log-max (stringp result) (mark t))
    (let* ((forward (< (point) (mark)))
           (prefix (if forward "Copied text until \"" "Copied text from \""))
           (size (- (length result) (length prefix) 1))
           (start (if forward (- (mark) size) (mark)))
           (end (+ start size)))
      (when (and (> size 0) (<= (point-min) start end (point-max))
                 (string-prefix-p prefix result) (string-suffix-p "\"" result))
        (let ((sample (emacsvox--filter-kill
                       start end (lambda () (substring result (length prefix) -1)))))
          (emacsvox--protect-logged-message (concat prefix sample "\""))))))
  result)

(defun emacsvox--advice-kill-ring-save-around (original &rest arguments)
  "Stop main speech before interactive copying or its visual feedback.
Call ORIGINAL with ARGUMENTS unchanged.  Suppress automatic message speech
while copying and skip the visual blink delay so the result is prompt.
Leave successful copies to the result after-advice."
  (if (eq ems--interactive-fn-name 'kill-ring-save)
      (let ((emacsvox-speak-messages nil)
            (copy-region-blink-delay 0))
        (tts-stop)
        (pcase-let ((`(,result . ,saved)
                     (emacsvox--observe-copy #'funcall-interactively
                                             (cons original arguments))))
          (emacsvox--protect-copy-sample result)
          (when (and (not saved) (ems-interactive-p 'kill-ring-save))
            (emacsvox--speak-region-result "Nothing copied" nil nil nil 'copy-declined))
          result))
    (apply original arguments)))

(defun emacsvox--advice-kill-ring-save-after (&rest _)
  "Present the accepted copy and its line count together."
  (when (ems-interactive-p 'kill-ring-save)
    (let ((count (count-lines (region-beginning) (region-end))))
      (emacsvox--speak-region-result
       (format "region containing %d line%s copied to kill ring "
               count (if (= count 1) "" "s"))
       nil nil 'mark-object 'copy))))

(defun emacsvox--advice-downcase-region-around (original &rest arguments)
  "Report the selection downcased by ORIGINAL with ARGUMENTS."
  (emacsvox--region-edit-around
   'downcase-region "Downcased" original arguments nil 'lowercase))

(defun emacsvox--advice-upcase-region-around (original &rest arguments)
  "Report the selection upcased by ORIGINAL with ARGUMENTS."
  (emacsvox--region-edit-around
   'upcase-region "Upcased" original arguments nil 'uppercase))

(defun emacsvox--advice-capitalize-region-around (original &rest arguments)
  "Report the selection capitalized by ORIGINAL with ARGUMENTS."
  (emacsvox--region-edit-around
   'capitalize-region "Capitalized" original arguments nil 'capitalize))

(defvar emacsvox--newline-echo-count nil
  "Number of separators in the next typing echo for a newline command.
Zero means the command already owns all remaining feedback.")

(defun emacsvox--advice-newline-around (original &rest arguments)
  "Announce one completed line or one creation cue after ORIGINAL.
Use the count in ARGUMENTS even when Emacs inserts one newline at a time."
  (let ((command ems--interactive-fn-name))
    (if (not (and (memq command '(newline newline-and-indent electric-newline-and-maybe-indent))
                  (ems-interactive-p command)))
        (apply original arguments)
      (let* ((count (prefix-numeric-value (car arguments)))
             (emacsvox--newline-echo-count
              (cond ((or emacsvox-line-echo (<= count 0)) 0)
                    ((eq command 'newline) count)
                    (t 1))))
        (prog1 (apply original arguments)
          (when (> count 0)
            (if emacsvox-line-echo
                (emacsvox-read-previous-line count)
              (emacsvox-speak-edit-operation 'line-created))))))))

(defun emacsvox--advice-open-line-after (count)
  "Report the COUNT line breaks inserted by an interactive `open-line'."
  (when (and (ems-interactive-p 'open-line) (> count 0))
    (emacsvox--speak-region-result
     (if (= count 1) "Inserted a line break" (format "Inserted %d line breaks" count))
     'edit 'line-created 'open-object)))

(declare-function emacsvox-speak--visible-text-p "emacsvox-speak" (start end))

(defun emacsvox--speak-transposition (command start text)
  "Report TEXT moved to START by COMMAND without moving point."
  (let ((emacsvox-aural-submission-module
         (or emacsvox-aural-submission-module emacsvox-aural-module 'core))
        (emacsvox-aural-submission-occasion 'edit)
        (emacsvox-aural-submission-facts '(:events (object-changed)))
        (actions (list (emacsvox-aural-compatibility-icon 'yank-object)))
        (end (+ start (length text)))
        content)
    (save-excursion
      (cond
       ;; The mask can replace letters, so check it before comparing the text.
       ((text-property-not-all 0 (length text) 'emacsvox-aural--masked-password nil text)
        (setq content "Moved hidden text"))
       ((not (and (<= (point-min) start end (point-max))
                  (equal text (buffer-substring-no-properties start end))))
        (setq content "Transposed"))
       ((and (emacsvox-aural--hidden-at-p start)
             (not (save-match-data (emacsvox-speak--visible-text-p start end))))
        (setq content "Moved hidden text"))
       (t
        (goto-char start)
        (pcase command
          ('transpose-chars
           ;; A letter uses its own protocol command.  Present the event
           ;; once even if the character reader uses ordinary speech.
           (emacsvox-aural-submit-actions
            :module emacsvox-aural-submission-module :occasion 'edit
            :facts emacsvox-aural-submission-facts :compatibility-actions actions)
           (let ((emacsvox-aural-submission-facts nil))
             (emacsvox-speak-char t)))
          ('transpose-lines (emacsvox-speak--present-physical-line nil actions))
          (_
           (setq content (emacsvox-aural-source-substring start end))
           (when (eq command 'transpose-words)
             (setq content (emacsvox-speak--reading-text content start end 'word))))))))
    (when (and content (not (string-empty-p content)))
      (emacsvox-aural-submit
       content :module emacsvox-aural-submission-module :occasion 'edit
       :facts emacsvox-aural-submission-facts :compatibility-actions actions))))

(defun emacsvox--advice-transpose-around (original &rest arguments)
  "Speak the unit moved by ORIGINAL with ARGUMENTS, preserving its destination.
Point usually ends after the moved text.  A zero prefix exchanges point
and mark, which can leave point on either boundary."
  (let ((command ems--interactive-fn-name))
    (if (or (not (and (memq command '(transpose-chars transpose-lines
                                       transpose-words transpose-sexps))
                      (ems-interactive-p command)))
            (emacsvox-aural--password-input-start))
        (apply original arguments)
      (let* ((source (current-buffer))
             (count (car arguments))
             (backwards (or (< count 0) (and (zerop count) (mark t) (< (mark t) (point)))))
             first last moved
             ;; Emacs removes the original left unit at the start of the
             ;; new left unit, then the right one at the end of the new
             ;; right unit.  Copy only the unit that travelled with point.
             (capture (lambda (start end)
                        (when (and (eq source (current-buffer)) (< start end))
                          (when (if backwards first (not first))
                            (setq moved (emacsvox-aural-source-substring start end)))
                          (if first (setq last start) (setq first start)))))
             (result (progn
                       (add-hook 'before-change-functions capture nil t)
                       (unwind-protect (apply original arguments)
                         (when (buffer-live-p source)
                           (with-current-buffer source
                             (remove-hook 'before-change-functions capture t)))))))
        (when (eq source (current-buffer))
          (if (and last moved)
              (emacsvox--speak-transposition
               command (if backwards first (- last (length moved))) moved)
            (emacsvox--speak-region-result "No change")))
        result))))

(defun emacsvox--advice-expand-abbrev-around
    (original &rest arguments)
  "Call ORIGINAL once and speak an interactive abbrev expansion."
  (if (not (ems-interactive-p 'expand-abbrev))
      (apply original arguments)
    (let ((start (save-excursion (backward-word 1) (point-marker)))
          (concealed (emacsvox-aural--concealed-input-p))
          (tick (buffer-chars-modified-tick)))
      (unwind-protect
          (let ((result (apply original arguments)))
            (when (and (eq (marker-buffer start) (current-buffer))
                       (not (and result (emacsvox-speak--password-edit
                                         (1- (point)) (point))))
                       ;; The result carries its own marks.  A refusal
                       ;; names the operation without quoting the input.
                       (not concealed)
                       (not (emacsvox-aural--concealed-input-p)))
              (cond
               ((not result)
                (emacsvox-aural-submit
                 "No abbreviation to expand" :module 'abbrev :occasion 'state-change
                 :facts '(:events (operation-failed))))
               ((/= tick (buffer-chars-modified-tick))
                ;; An abbrev can contain spaces or use its own syntax rules.
                (let ((beg (if (and (eq result last-abbrev)
                                    (integer-or-marker-p last-abbrev-location))
                               last-abbrev-location
                             start)))
                  (when (and (<= (point-min) beg (1- (point)))
                             (not (emacsvox--insertion-invisible-p beg (point))))
                    (emacsvox-aural-submit
                     (emacsvox-aural-source-substring beg (point))
                     :module 'abbrev :occasion 'edit))))))
            result)
        (set-marker start nil)))))

(provide 'emacsvox-advice-editing)
;;; emacsvox-advice-editing.el ends here

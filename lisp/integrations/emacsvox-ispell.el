;;; emacsvox-ispell.el --- Speech enable Ispell -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, Ispell, Spoken Output, Ispell version 2.30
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
;; This module speech enables ispell.  Implementation note: This is
;; hard because of how ispell.el is written Namely, all of the work is
;; done by one huge hairy function.  This makes advising it hard.  The
;; ispell commands work well with Emacsvox as long as the list of
;; correction choices are few.  For interactively moving through
;; corrections, install package flyspell-correct from MELPA
;; (package-install "flyspell-correct") Then use M-x flyspell-mode.
;; Package flyspell is speech-enabled by Emacsvox module
;; emacsvox-flyspell.  That module uses standard completion by default, so
;; Vertico or another active completion frontend presents correction choices.
;; IDO, Popup, and Helm remain available as explicit alternatives.

;;; Code:

;;;  requires

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)

(defvar ispell-format-word-function)
(defvar ispell-region-end)
(defvar ispell-check-only)
(autoload 'ems-canonicalize-key-description "emacsvox-advice-help")
(defvar ispell-quit)
(defvar emacsvox-last-message)
(defvar emacsvox-speak-messages)

;;;   ispell command cl-loop:

;; defun ispell-command-loop (miss guess word start end)
;; Advice speaks the line containing the error with the erroneous
;; word highlighted.

(defgroup emacsvox-ispell nil
  "Spell checking group."
  :group  'emacsvox)

(defcustom emacsvox-ispell-max-choices 8
  "Maximum number of correction choices Emacsvox will speak.
When Ispell returns more choices, Emacsvox speaks this many of the
highest-ranked corrections and announces the total."
  :type 'number
  :group 'emacsvox-ispell)

(defconst emacsvox-ispell--command-characters
  '(?\s ?i ?a ?A ?r ?R ?? ?x ?X ?q ?l ?u ?m)
  "Characters reserved for commands by `ispell-command-loop'.")

(defun emacsvox-ispell--choice-keys (count)
  "Return the first COUNT correction keys used by Ispell."
  (let ((key ?0)
        keys)
    (dotimes (_ count)
      (while (memq key emacsvox-ispell--command-characters)
        (setq key (1+ key)))
      (push key keys)
      (setq key (1+ key)))
    (nreverse keys)))

(defvar emacsvox-ispell--correction nil
  "Source buffer and pending edit during a spelling check.")

(defun emacsvox-ispell--candidate (index)
  "Return speech properties for Ispell choice INDEX or the input at -1."
  (list emacsvox-aural-object-property (list 'ispell-completion index)
        emacsvox-aural-facts-property (list :role 'candidate :completion-index index)))

(defun emacsvox-ispell--line (start end &optional completion)
  "Highlight START to END in the speech copy for a check or COMPLETION."
  (save-excursion
    (goto-char start)
    (let* ((begin (line-beginning-position))
           (line (emacsvox-aural-source-substring begin (line-end-position)))
           (from (- start begin))
           (to (min (length line) (- end begin))))
      (when (< from to)
        (emacsvox-speak--highlight-text line from to 'voice-bolden)
        (add-text-properties
         from to
         (if completion
             (emacsvox-ispell--candidate -1)
           (list emacsvox-aural-object-property 'ispell-word
                 emacsvox-aural-facts-property '(:events (spelling-error-located))))
         line))
      line)))

(defvar emacsvox-flyspell-use-tone)
(defvar emacsvox-flyspell-use-earcon)

(defun emacsvox-ispell--protect (word kind)
  "Keep WORD out of records according to KIND, including in editable prompts."
  (if kind (propertize word 'emacsvox-aural--password-source kind) word))

(defun emacsvox--advice-ispell-command-loop-before
    (choices _guess _word start end)
  "Speak the text from START to END with its correction or completion CHOICES."
  ;; Keep the established voices for the target and choice keys.  A
  ;; Flyspell overlay on this line need not announce the error again.
  (let* ((voice-lock-mode t)
         (emacsvox-flyspell-use-tone nil)
         (emacsvox-flyspell-use-earcon nil)
         (private (emacsvox-aural--word-protection start end))
         (total (length choices))
         (limit (min total (max 0 emacsvox-ispell-max-choices)))
         (keys (emacsvox-ispell--choice-keys limit))
         (completion (plist-get emacsvox-ispell--correction :completion))
         (line (emacsvox-ispell--line start end completion))
         (prompt
          (with-temp-buffer
            (insert line "\n")
            (if (zerop total)
                (insert "No suggested corrections.\n")
              (when (> total limit)
                (insert (format "%d %s available; speaking the first %d.\n"
                                total (if completion "completions" "corrections") limit)))
              (insert "Choose by key.\n")
              (cl-loop for choice in choices
                       for key in keys
                       for index from 0
                       for from = (point) do
                       (insert (propertize (single-key-description key)
                                           'personality 'voice-smoothen)
                               " " (emacsvox-ispell--protect choice private))
                       (when completion
                         (add-text-properties from (point) (emacsvox-ispell--candidate index)))
                       (insert "\n")))
            (insert "Space keeps the spelling.")
            (buffer-string))))
    (tts-with-punctuations 'all
      (emacsvox-aural-submit prompt :module 'ispell
                             :occasion (if completion 'navigation 'notification)))))

(declare-function emacsvox--protect-yanked-range "emacsvox-advice-editing")
(declare-function emacsvox--insertion-invisible-p "emacsvox-advice-editing")
(declare-function emacsvox--correction-voice "emacsvox-advice-editing")
(declare-function emacsvox--apply-correction-voice "emacsvox-advice-editing")
(declare-function emacsvox--restore-inserted-masks "emacsvox-advice-editing")
(declare-function emacsvox--restore-inserted-voices "emacsvox-advice-editing")
(declare-function emacsvox--text-for-insertion "emacsvox-advice-editing")
(declare-function emacsvox-advice-completion--typed-text "emacsvox-advice-completion")
(declare-function emacsvox-advice-completion--report-expansion "emacsvox-advice-completion")

(defun emacsvox-ispell--protect-insertion (start end _old)
  "Restore the voice and speech mask on a correction from START to END."
  (when-let* (((< start end))
              ((eq (current-buffer) (plist-get emacsvox-ispell--correction :buffer)))
              (at (plist-get emacsvox-ispell--correction :start)))
    (plist-put emacsvox-ispell--correction :start nil)
    (when (and (= at start)
               (equal (plist-get emacsvox-ispell--correction :replacement)
                      (buffer-substring-no-properties start end)))
      (let* ((fragment (plist-get emacsvox-ispell--correction :fragment))
             (case-fold-search t)
             (position (and fragment
                            (string-match-p (regexp-quote fragment)
                                            (buffer-substring-no-properties start end)))))
        (when fragment
          ;; A typed replacement can start a second spelling check.  Follow
          ;; the inserted word until that check has finished.
          (setq emacsvox-ispell--correction
                (plist-put emacsvox-ispell--correction :inserted
                           (cons start (copy-marker end t)))))
        ;; A completion can retain the typed letters inside a longer word.
        ;; Keep surrounding public letters available for review.
        (cond
         (position
          (let ((pos (+ start position)))
            (emacsvox--restore-inserted-masks pos (emacsvox-aural--mask-passwords fragment))
            (emacsvox--restore-inserted-voices pos (+ pos (length fragment)) fragment)))
         ((plist-get emacsvox-ispell--correction :word)
          (emacsvox--protect-yanked-range start end 'hidden t))))
      (emacsvox--apply-correction-voice
       start end (plist-get emacsvox-ispell--correction :voice)))))

(defun emacsvox-ispell--call (target original arguments)
  "Run TARGET's ORIGINAL with ARGUMENTS and protect each correction.
Word checking inserts before deleting.  Region checking deletes first.
Watch for the actual insertion so the spell checker, abbreviations and
other occurrences in a query replacement keep their original strings."
  (if (not (memq target '(ispell-word ispell-region ispell-complete-word)))
      (apply original arguments)
    (let* ((completion (eq target 'ispell-complete-word))
           (report (and completion
                        (or (ems-interactive-p 'ispell-complete-word)
                            (ems-interactive-p 'ispell-complete-word-interior-frag))))
           (emacsvox-ispell--correction (list :buffer (current-buffer) :completion completion))
           (after-change-functions (cons #'emacsvox-ispell--protect-insertion
                                         after-change-functions)))
      (prog1 (apply original arguments)
        (when-let* (report
                    (bounds (plist-get emacsvox-ispell--correction :inserted))
                    (start (car bounds)) (end (cdr bounds))
                    ((eq (current-buffer) (marker-buffer end)))
                    ((and (<= (point-min) start) (< start end) (<= end (point-max)))))
          (emacsvox-advice-completion--report-expansion
           (emacsvox-aural-source-substring start end) 'ispell 'accepted 'complete))))))

(defun emacsvox-ispell--completion-word (result)
  "Keep explicit speech marks on the word in a completion lookup RESULT.
Ispell prints this word directly when no candidate matches."
  (if (and (plist-get emacsvox-ispell--correction :completion)
           (eq (current-buffer) (plist-get emacsvox-ispell--correction :buffer)))
      (pcase-let ((`(,word ,start ,end) result))
        (list (emacsvox--text-for-insertion
               (emacsvox-advice-completion--typed-text word start end))
              start end))
    result))

(advice-add 'ispell-get-word :filter-return
            #'emacsvox-ispell--completion-word '((name . emacsvox)))

(defun emacsvox--advice-ispell-complete-word-around (original &rest arguments)
  "Keep speech marks through ORIGINAL's lookup and edit with ARGUMENTS."
  (emacsvox-ispell--call 'ispell-complete-word original arguments))

(advice-add 'ispell-complete-word :around
            #'emacsvox--advice-ispell-complete-word-around '((name . emacsvox)))

(defvar emacsvox--private-completion-source)

(defun emacsvox-ispell--save-abbrev (original word replacement)
  "Keep a protected WORD and REPLACEMENT private when ORIGINAL reports them."
  (let ((emacsvox--private-completion-source
         (if (and (eq (plist-get emacsvox-ispell--correction :word) word)
                  (eq (plist-get emacsvox-ispell--correction :buffer) (current-buffer)))
             (current-buffer)
           (bound-and-true-p emacsvox--private-completion-source))))
    (funcall original word replacement)))

(with-eval-after-load 'ispell
  (when (fboundp 'ispell--maybe-save-correction-abbrev)
    (advice-add 'ispell--maybe-save-correction-abbrev :around
                #'emacsvox-ispell--save-abbrev)))

(declare-function ispell-highlight-spelling-error-overlay
                  "ispell" (start end &optional highlight))

(defun emacsvox--advice-ispell-highlight-around (original start end &optional highlight refresh)
  "Keep Ispell highlighting from replacing text on a monochrome terminal.
Use Ispell's overlay for START to END.  HIGHLIGHT selects or clears
the word.  Pass REFRESH through to ORIGINAL on colour displays."
  (if (display-color-p)
      (funcall original start end highlight refresh)
    (ispell-highlight-spelling-error-overlay start end highlight)))

(advice-add 'ispell-highlight-spelling-error :around
            #'emacsvox--advice-ispell-highlight-around '((name . emacsvox)))

(defvar emacsvox-ispell--outcome nil
  "Outcome of the interactive check that owns the current choices.")

(defvar emacsvox-ispell--skipped-sections nil
  "Number of sections skipped in an explicit message check, or nil outside one.")

(defvar emacsvox-ispell--choice nil
  "Waiting for one word, or its bounds, original spelling and mute status.")

(defun emacsvox-ispell--choose (original choices guess word start end)
  "Call ORIGINAL with CHOICES, GUESS and WORD for START through END."
  (let* ((private (emacsvox-aural--word-protection start end))
         (voice (emacsvox--correction-voice start end))
         (protect (lambda (item) (emacsvox-ispell--protect item private)))
         (options (if private (mapcar protect choices) choices))
         (initial (funcall protect word))
         (result (funcall original options (if private (mapcar protect guess) guess)
                          initial start end))
         (value (if (consp result) (car result) result))
         (index (and private (cl-position value options :test #'eq)))
         (raw (cond (index (nth index choices))
                    ((eq value initial) word)
                    (t value))))
    (when (and (or private voice (plist-get emacsvox-ispell--correction :completion))
               (stringp raw)
               (eq (plist-get emacsvox-ispell--correction :buffer) (current-buffer)))
      (setq emacsvox-ispell--correction
            (list :buffer (current-buffer) :word (and private word)
                  :fragment (and (plist-get emacsvox-ispell--correction :completion) word)
                  :replacement raw :voice voice
                  :start (if (markerp start) (marker-position start) start))))
    (cond ((not private) result)
          ((consp result) (cons raw (cdr result)))
          (t raw))))

(defun emacsvox--advice-ispell-command-loop-around
    (original choices guess word start end)
  "Speak CHOICES, then call ORIGINAL without generic prompt speech.
GUESS, WORD, START, and END are the remaining native arguments to
`ispell-command-loop'.  Generic message feedback is silenced while Ispell
waits for a correction key, but its visual prompt remains available."
  ;; A typed replacement starts another check.  Keep the first word's
  ;; bounds through that check and read the result after the edit.
  (when (eq emacsvox-ispell--choice 'waiting)
    (setq emacsvox-ispell--choice
          (list start (copy-marker end t) word (emacsvox-ispell--silent-p start end t))))
  (emacsvox--advice-ispell-command-loop-before
   choices guess word start end)
  (let ((emacsvox-speak-messages nil))
    (prog1 (emacsvox-ispell--choose original choices guess word start end)
      ;; A region resets this flag before returning.  Only a numeric
      ;; position leaves a region that the resume command can visit.
      (when (and emacsvox-ispell--outcome (bound-and-true-p ispell-quit))
        ;; In a draft, x ends the current section.  Ispell can go on
        ;; to check the body after the subject.
        (when (and emacsvox-ispell--skipped-sections (eq ispell-quit t))
          (cl-incf emacsvox-ispell--skipped-sections))
        (setq emacsvox-ispell--outcome
              (if (numberp ispell-quit) 'suspended 'exited))))))

(advice-remove
 'ispell-command-loop
 #'emacsvox--advice-ispell-command-loop-before)
(advice-add
 'ispell-command-loop :around
 #'emacsvox--advice-ispell-command-loop-around
 '((name . emacsvox)))

(defvar emacsvox--message-presenter)
(defvar emacsvox-ispell--silent-word nil
  "Non-nil if Ispell formatted a spelling that should stay silent.")

(defun emacsvox-ispell--present-result (text)
  "Present the current spelling check's TEXT and outcome together."
  (let* ((event (pcase emacsvox-ispell--outcome
                  ('failed 'operation-failed)
                  ((or 'suspended 'exited) 'activity-ended)
                  (_ 'operation-completed)))
         (done (eq event 'operation-completed))
         (result (unless (memq emacsvox-ispell--outcome '(checking failed))
                   (list :spelling-result emacsvox-ispell--outcome)))
         (options (list :module 'ispell :occasion 'inspection
                        :interruption-policy 'lane
                        :facts (append (list :events (list event)) result)
                        :compatibility-actions
                        (when done
                          (list (emacsvox-aural-compatibility-icon 'task-done 'after))))))
    (if text
        (apply #'emacsvox-aural-submit text options)
      (unless (and done emacsvox-use-icons) (tts-stop))
      (apply #'emacsvox-aural-submit-actions options))))

(defun emacsvox-ispell--word-result-p (control)
  "Recognize a final Ispell message with format CONTROL."
  (or (member control
              '("%s is correct" "%s is correct because of root %s" "%s is incorrect"
                "Spell-checking %s using %s with %s dictionary...done"))
      (and (equal control "Error checking word %s using %s with %s dictionary")
           (setq emacsvox-ispell--outcome 'failed))))

(defun emacsvox-ispell--choice-text (abbrev)
  "Report the word Ispell left in the buffer or the saved ABBREV message."
  (pcase-let* ((`(,start ,end ,before ,muted) emacsvox-ispell--choice)
               (changed (not (equal before (buffer-substring-no-properties start end))))
               (word (unless (or muted (emacsvox-ispell--silent-p start end t)
                                 (emacsvox--insertion-invisible-p start end))
                       (emacsvox-aural-source-substring start end))))
    (setq emacsvox-ispell--outcome (if changed 'corrected 'kept))
    (cond
     ((not changed) (if word (concat "Kept " word) "Kept"))
     ;; The abbrev message contains an unformatted copy of the whole word.
     ((and word abbrev (not (emacsvox-ispell--silent-p start end))) abbrev)
     (t word))))

(defun emacsvox-ispell--end-text (source)
  "Offer the resume keys only for a suspended check in SOURCE."
  (if (and (eq emacsvox-ispell--outcome 'suspended)
           (eq source (marker-buffer ispell-region-end)))
      (concat "Spell-checking suspended. Use "
              (ems-canonicalize-key-description
               (substitute-command-keys "\\[universal-argument] \\[ispell-word]"))
              " to resume")
    (setq emacsvox-ispell--outcome 'exited)
    "Exited spell-checking"))

(defun emacsvox-ispell--resume-refusal (result)
  "Keep the buffer title's speech protection in Ispell's refusal RESULT."
  (if-let* ((buffer (marker-buffer ispell-region-end))
            ((not (eq buffer (current-buffer))))
            (name (buffer-name buffer))
            ((string-suffix-p name result)))
      (concat (substring result 0 (- (length name)))
              (emacsvox-aural--spoken-buffer-name buffer))
    result))

(defun emacsvox--ispell-call-with-completion-feedback
    (target original arguments)
  "Run ORIGINAL with ARGUMENTS and report only interactive TARGET's result."
  (if (not (ems-interactive-p target))
      (emacsvox-ispell--call target original arguments)
    (let* ((tts-stop-immediately t)
           (word (eq target 'ispell-word))
           (source (current-buffer))
           (emacsvox-ispell--choice
            (and word (not (nth 2 arguments))
                 (not (and (nth 3 arguments) (use-region-p)))
                 'waiting))
           (emacsvox-ispell--outcome 'checking)
           (emacsvox-ispell--skipped-sections (and (eq target 'ispell-message) 0))
           (outer (bound-and-true-p emacsvox--message-presenter))
           text abbrev
           ;; Capture a fresh result, including one identical to the last.
           ;; The last line of Messages may predate the entire check.
           (emacsvox--message-presenter
            (lambda (args value)
              (let ((local (and word (eq source (current-buffer)) (stringp value))))
                (cond
                 ((and local (equal (car args) "\"%s\" now expands to \"%s\" globally"))
                  (setq abbrev value))
                 ((and local (emacsvox-ispell--word-result-p (car args))) (setq text value))
                 (outer (funcall outer args value)))))))
      (when word (setq emacsvox-last-message nil))
      (let ((result (ems-with-messages-silenced
                      (emacsvox-ispell--call target original arguments))))
        (cond
         ;; Resume returns a message on refusal and a region result otherwise.
         ((and (or (eq target 'ispell-continue) (and word (nth 2 arguments)))
               (stringp result))
          (setq emacsvox-ispell--outcome 'failed
                text (emacsvox-ispell--resume-refusal result)))
         ((and emacsvox-ispell--skipped-sections (> emacsvox-ispell--skipped-sections 0))
          (setq text (format (if (= 1 emacsvox-ispell--skipped-sections)
                                 "%d section skipped" "%d sections skipped")
                             emacsvox-ispell--skipped-sections)))
         ((memq emacsvox-ispell--outcome '(exited suspended))
          (setq text (emacsvox-ispell--end-text source)))
         ((consp emacsvox-ispell--choice)
          (setq text (emacsvox-ispell--choice-text abbrev)))
         ((eq emacsvox-ispell--choice 'waiting)
          (when (and (null result) (not ispell-check-only)
                     (eq emacsvox-ispell--outcome 'checking))
            (setq emacsvox-ispell--outcome 'already-correct))
          (when emacsvox-ispell--silent-word (setq text nil))))
        (emacsvox-ispell--present-result text)
        result))))

(defun emacsvox--advice-ispell-comments-and-strings-around
    (original &rest arguments)
  "Suppress chatter from interactive comment and string spell checking."
  (emacsvox--ispell-call-with-completion-feedback
   'ispell-comments-and-strings original arguments))

(advice-add
 'ispell-comments-and-strings :around
 #'emacsvox--advice-ispell-comments-and-strings-around
 '((name . emacsvox)))

(defun emacsvox--advice-ispell-comment-or-string-at-point-around (original)
  "Report the result of ORIGINAL when checking one comment or string."
  (emacsvox--ispell-call-with-completion-feedback
   'ispell-comment-or-string-at-point original nil))

(advice-add
 'ispell-comment-or-string-at-point :around
 #'emacsvox--advice-ispell-comment-or-string-at-point-around
 '((name . emacsvox)))

(defun emacsvox--advice-ispell-continue-around (original)
  "Report whether ORIGINAL refused, completed or stopped a resumed check."
  (emacsvox--ispell-call-with-completion-feedback 'ispell-continue original nil))

(advice-add
 'ispell-continue :around #'emacsvox--advice-ispell-continue-around
 '((name . emacsvox)))

(defun emacsvox--advice-ispell-help-before (&rest _)
  "Speak the help message. "
  (let ((tts-stop-immediately nil))
    (tts-speak (documentation 'ispell-help))))

(advice-add
 'ispell-help :before #'emacsvox--advice-ispell-help-before
 '((name . emacsvox)))

;;;   Advice top-level ispell commands:

(defun emacsvox--advice-ispell-around (original)
  "Report the check that ORIGINAL dispatches to the region or buffer."
  (emacsvox--ispell-call-with-completion-feedback 'ispell original nil))

(advice-add 'ispell :around #'emacsvox--advice-ispell-around '((name . emacsvox)))

(defun emacsvox--advice-ispell-message-around (original)
  "Report the whole draft when ORIGINAL was requested interactively."
  (emacsvox--ispell-call-with-completion-feedback 'ispell-message original nil))

(advice-add 'ispell-message :around #'emacsvox--advice-ispell-message-around
            '((name . emacsvox)))

(defun emacsvox--advice-ispell-buffer-around (original)
  "Suppress chatter from interactive whole-buffer spell checking."
  (emacsvox--ispell-call-with-completion-feedback
   'ispell-buffer original nil))

(advice-add
 'ispell-buffer :around #'emacsvox--advice-ispell-buffer-around
 '((name . emacsvox)))

(defun emacsvox--advice-ispell-buffer-with-debug-around (original &rest arguments)
  "Report the whole-buffer result while ORIGINAL logs with ARGUMENTS."
  (emacsvox--ispell-call-with-completion-feedback
   'ispell-buffer-with-debug original arguments))

(advice-add
 'ispell-buffer-with-debug :around #'emacsvox--advice-ispell-buffer-with-debug-around
 '((name . emacsvox)))

(defun emacsvox--advice-ispell-region-around (original &rest arguments)
  "Suppress chatter from interactive region spell checking."
  (emacsvox--ispell-call-with-completion-feedback
   'ispell-region original arguments))

(advice-add
 'ispell-region :around #'emacsvox--advice-ispell-region-around
 '((name . emacsvox)))

(defun emacsvox-ispell--silent-p (start end &optional voice-only)
  "Check for muted or folded text between START and END.
With VOICE-ONLY, leave visibility to the reader of the resulting text."
  (let ((voices (emacsvox-aural-voice-lock-enabled-p)))
    (cl-loop for pos = start then (next-char-property-change pos end)
             while (< pos end)
             thereis (or (and (not voice-only) (invisible-p pos))
                         (and voices (emacsvox-aural-voice-inaudible-p
                                      (tts-get-style pos)))))))

(defun emacsvox--advice-ispell-word-around (original &rest arguments)
  "Run ORIGINAL with ARGUMENTS and protect the spelling in native messages."
  (let* ((source (current-buffer))
         (formatter ispell-format-word-function)
         (emacsvox-ispell--silent-word nil)
         private
         ;; Ispell strips properties from the word and leaves point at
         ;; its end.  Protect any dictionary root it formats as well.
         (ispell-format-word-function
          (lambda (word)
            (let ((start (- (point) (length word))))
              (when (and (eq source (current-buffer)) (>= start (point-min))
                         (equal word (buffer-substring-no-properties start (point))))
                (setq private (or (emacsvox-aural--word-protection start (point)) private)
                      emacsvox-ispell--silent-word
                      (or emacsvox-ispell--silent-word
                          (emacsvox-ispell--silent-p start (point)))))
              (cond
               ((or (not private) (not (eq source (current-buffer))))
                (funcall formatter word))
               ((eq private 'concealed-text) "hidden text")
               (t (emacsvox-ispell--protect (funcall formatter word) private)))))))
    (emacsvox--ispell-call-with-completion-feedback
     'ispell-word original arguments)))

(advice-add
 'ispell-word :around #'emacsvox--advice-ispell-word-around
 '((name . emacsvox)))

(provide 'emacsvox-ispell)

;;; emacsvox-ispell.el ends here

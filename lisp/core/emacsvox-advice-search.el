;;; emacsvox-advice-search.el --- Core search and replacement feedback -*- lexical-binding: t; -*-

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

;; Core search and replacement feedback.
;; Load through `emacsvox-advice'.  The facade owns activation.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'emacsvox-preamble)
(require 'emacsvox-input-protection)
(require 'emacsvox-aural-submission)

(declare-function emacsvox-advice--navigation-facts "emacsvox-advice")
(declare-function emacsvox-speak--present-physical-line "emacsvox-speak")
(declare-function emacsvox-speak--highlight-text "emacsvox-speak" (text start end voice))
(defvar occur-mode-find-occurrence-hook)
(defvar occur-revert-arguments)
(defvar emacsvox--message-presenter)
(defvar emacsvox-last-message)
(defvar emacsvox--replacement-status)
(defvar emacsvox-speak--line-highlight)
(defvar emacsvox-speak--reading-transform-function)
(defvar emacsvox-speak-line-column-filter)
(defvar menu-bar-last-search-type)

(defvar emacsvox-replace--prompt-state nil
  "Current replacement context, or nil outside replacement.
`automatic' needs no decision unless the template asks for editing.
`private' marks the prompt for redaction on replay.  `concealed'
omits one match from the prompt, `concealed-query' the whole search.")

(defun emacsvox-search--masked-p (string)
  "Return non-nil if a password or secret in STRING needs protection on copy."
  (and (stringp string)
       (text-property-not-all 0 (length string) 'emacsvox-aural--masked-password nil
                              (emacsvox-aural--mask-passwords string))))

(defun emacsvox-search--result-mask (query)
  "Return the protected offsets of a literal QUERY, or t for an uncertain match."
  (when-let* ((mask (emacsvox-search--query-mask query)))
    (if (and (equal query (regexp-quote query)) (not (string-search "\n" query)))
        mask
      t)))

(defun emacsvox-search--mark-result (text mask)
  "Read visible TEXT and mark copies of the query for redaction using MASK.
A pattern or a mode's reading transform can change the offsets.  If we
cannot locate the marked words, keep the whole reading out of records."
  (if (not (and mask (stringp text))) text
    (save-match-data
      (let ((copy (copy-sequence text)) (case-fold-search t) (offset 0) found)
        (when (consp mask)
          (let ((pattern (regexp-quote (car mask))))
            (while (string-match pattern text offset)
              (let ((start (match-beginning 0)) (end (match-end 0)))
                (emacsvox-search--copy-query-mask mask copy start end)
                (setq found t offset (1+ start))))))
        (unless found (emacsvox-search--hide-span copy 0 (length copy)))
        copy))))

(defun emacsvox-search--reading-filter (mask)
  "Apply MASK after the current mode prepares its reading."
  (let ((prepare emacsvox-speak--reading-transform-function))
    (if (not mask) prepare
      (lambda (text start end unit)
        (emacsvox-search--mark-result
         (if prepare (funcall prepare text start end unit) text) mask)))))

(defconst emacsvox-search--commands
  '(search-forward search-backward word-search-forward word-search-backward
    word-search-forward-lax word-search-backward-lax
    re-search-forward re-search-backward search-forward-regexp search-backward-regexp
    nonincremental-search-forward nonincremental-search-backward
    nonincremental-re-search-forward nonincremental-re-search-backward
    nonincremental-repeat-search-forward nonincremental-repeat-search-backward)
  "Commands that locate one nonincremental search result.")

(defun emacsvox-search--retain-protected-query ()
  "Keep properties in this prompt only while the query is protected."
  (setq-local minibuffer-allow-text-properties
              (emacsvox-search--masked-p (minibuffer-contents))))

(defun emacsvox-search--prepare-query ()
  "Protect pasted input to nonincremental search commands.
Emacs reads their string arguments directly, bypassing Lisp readers.
Keep ordinary search history plain unless properties were already enabled."
  (when (and (or (memq this-command emacsvox-search--commands)
                 (eq this-command 'org-occur)
                 (and (eq this-command 'org-sparse-tree)
                      (equal (minibuffer-prompt) "Regexp: ")))
             (not minibuffer-allow-text-properties))
    (add-hook 'post-command-hook #'emacsvox-search--retain-protected-query nil t)))

(defun emacsvox-search--command-query (command input)
  "Return the query used by COMMAND, including history for empty menu INPUT."
  (if (and (string-prefix-p "nonincremental-" (symbol-name command))
           (or (null input) (equal input "")))
      (car (if (eq menu-bar-last-search-type 'regexp) regexp-search-ring search-ring))
    input))

(defun emacsvox-search--present-match (start end query)
  "Announce the match from START to END without changing QUERY or the buffer."
  (let* ((inhibit-field-text-motion t)
         (emacsvox-aural-submission-module (or emacsvox-aural-module 'core))
         (emacsvox-aural-submission-occasion 'navigation)
         (emacsvox-aural-submission-facts (emacsvox-advice--navigation-facts))
         (actions (list (emacsvox-aural-compatibility-icon 'search-hit 'after)))
         (mask (emacsvox-search--result-mask query))
         ;; Preserve mode-specific line presentation and column filtering.
         (text (when (and (not emacsvox-speak-line-column-filter)
                          (not emacsvox-speak--reading-transform-function)
                          (save-excursion
                            (goto-char start)
                            (and (< (pos-eol) (1- end)) (<= (1- end) (pos-eol 2)))))
                 (emacsvox-search--hit-text (if (= (point) start) end start)))))
    (if text
        (emacsvox-aural-submit
         (emacsvox-search--mark-result text mask)
         :module emacsvox-aural-submission-module :occasion 'navigation
         :facts emacsvox-aural-submission-facts :compatibility-actions actions)
      (save-excursion
        (when (and (< start end) (= (point) end) (bolp)) (goto-char (1- end)))
        (let ((emacsvox-speak--line-highlight (list start end 'voice-bolden))
              (emacsvox-speak--reading-transform-function
               (emacsvox-search--reading-filter mask)))
          (emacsvox-speak--present-physical-line nil actions))))))

(defun emacsvox-search--interactive-around (original command &rest args)
  "Report successful interactive searches without advising inner search loops."
  (let ((result (apply original command args)))
    (when (and result (memq command emacsvox-search--commands)
               (not (eq (nth 3 args) 0)))
      (save-match-data
        (let ((start (match-beginning 0))
              (end (match-end 0))
              (query (emacsvox-search--command-query command (car args))))
          (when (and start end (<= (point-min) start end (point-max)))
            (emacsvox-search--present-match start end query)))))
    result))

(declare-function emacsvox-advice-completion--protect-prefix
                  "emacsvox-advice-completion" (prefix start end))

(defvar emacsvox-replace--template nil
  "Text and speech marks from the current replacement prompt.")

(defun emacsvox-replace--template-input ()
  "Keep speech marks on the replacement entered in this minibuffer.
A recalled search and replacement pair uses just one prompt."
  (let* ((start (minibuffer-prompt-end))
         (end (point-max))
         (sep (text-property-any start end 'separator t))
         (from (if sep (next-single-property-change sep 'separator nil end) start)))
    (emacsvox--text-for-insertion
     (emacsvox--protect-typed-text
      (buffer-substring-no-properties from end) from end))))

(defun emacsvox-replace--read-template (original &rest arguments)
  "Observe the input before ORIGINAL strips properties from the replacement.
Pass ARGUMENTS to the usual reader.  Ignore nested prompts."
  (let* ((depth (1+ (minibuffer-depth)))
         (emacsvox-replace--template nil)
         (minibuffer-exit-hook
          (cons (lambda ()
                  (when (= depth (minibuffer-depth))
                    (setq emacsvox-replace--template (emacsvox-replace--template-input))))
                minibuffer-exit-hook)))
    (apply original arguments)))

(defun emacsvox-replace--mark-template (text &rest _)
  "Restore the speech marks on matching replacement TEXT.
Emacs compiles the same string it just saved in replacement history.
Keep it readable on recall without carrying display or editing properties."
  (when (and emacsvox-replace--template (equal text emacsvox-replace--template))
    (pcase-dolist (`(,start ,end ,props) (object-intervals emacsvox-replace--template))
      (when props (add-text-properties start end props text))))
  text)

(defvar read-regexp-map)
(defvar query-replace-to-history-variable)
(defvar emacsvox-replace--value-depth nil
  "Minibuffer depth of a value being read for insertion or replacement.")

(defun emacsvox-search--read-input (original &rest arguments)
  "Retain speech marks in regexp and replacement prompts.
Pass other prompts and ARGUMENTS straight through to ORIGINAL."
  ;; Map Query Replace reads the list directly after the regexp.
  ;; The edit keys and embedded prompts use a separate string reader.
  (if (or (and emacsvox-replace--value-depth
               (= emacsvox-replace--value-depth (1+ (minibuffer-depth)))
               (null (nth 2 arguments)))
          (and (bound-and-true-p read-regexp-map)
               (eq (nth 2 arguments) read-regexp-map))
          (and (stringp (car arguments))
               (or (and emacsvox-replace--prompt-state
                        (string-prefix-p "Edit replacement string" (car arguments)))
                   (and (boundp 'query-replace-to-history-variable)
                        (eq (nth 4 arguments) query-replace-to-history-variable)
                        (string-suffix-p " with (space-separated strings): "
                                         (car arguments))))))
      (emacsvox-replace--read-template
       (lambda () (emacsvox-replace--mark-template (apply original arguments))))
    (apply original arguments)))

(defun emacsvox-replace--annotated-match-p (data)
  "Return non-nil if DATA can contain masks or explicit voices."
  (let ((start (car data)) (end (cadr data)))
    (or (text-property-not-all start end 'personality nil)
        (text-property-not-all start end 'secret nil)
        (text-property-not-all start end 'emacsvox-aural--password-source nil)
        (text-property-not-all start end 'emacsvox--overlay-secret nil)
        (text-property-not-all start end 'eww-form nil))))

(defun emacsvox-replace--copied-text (text literal data)
  "Find the parts of TEXT copied from the match in DATA.
LITERAL disables backreferences.  Expand before changing case so that
capitalizing the result cannot strip the original masks or voices."
  (save-match-data
    (set-match-data data)
    (cond
     ((and (not literal) (string-search "\\" text))
      ;; Let the command itself handle an invalid or unfinished template.
      (ignore-errors (match-substitute-replacement text t)))
     ((string-equal-ignore-case text (match-string-no-properties 0))
      (match-string 0)))))

(defvar emacsvox-replace--saved-matches nil
  "Annotated matches by position, scoped to one query replacement.")

(defun emacsvox-replace--undo-copy (text data annotated)
  "Recover masks and voices when Query Replace restores TEXT at the start of DATA.
Emacs saves the original letters without properties.  Keep a copy for
ANNOTATED matches.  Several successive deletions can share one position,
so remember intervening public matches there too."
  (when emacsvox-replace--saved-matches
    (let* ((pos (car data))
           (start (if (markerp pos) (marker-position pos) pos))
           (saved (gethash start emacsvox-replace--saved-matches)))
      (cond
       ((equal text (car saved))
        (pop (gethash start emacsvox-replace--saved-matches)))
       ((or saved annotated)
        (push (buffer-substring start (cadr data))
              (gethash start emacsvox-replace--saved-matches))
        nil)))))

(defvar emacsvox-replace--query-mask nil
  "Marks in the active search pattern, including automatic replacement prompts.")

(defun emacsvox-replace--read-line (start end)
  "Read the proposed match from START to END on its first line."
  (let ((emacsvox-speak--reading-transform-function
         (emacsvox-search--reading-filter emacsvox-replace--query-mask))
        (emacsvox-speak--line-highlight
         (when-let* (((and start end (bound-and-true-p query-replace-highlight)))
                     (voice (tts-get-voice-for-face 'query-replace)))
           (list start end voice)))
        (emacsvox-aural-submission-module (or emacsvox-aural-module 'core))
        (emacsvox-aural-submission-facts (emacsvox-advice--navigation-facts))
        (emacsvox-aural-submission-occasion 'navigation))
    (save-excursion
      (when start (goto-char start))
      (emacsvox-speak-line))))

(defun emacsvox-replace--copy-around (original text fixed literal noedit data &rest args)
  "Keep masks and voices when ORIGINAL reuses parts of a match.
TEXT, FIXED, LITERAL, NOEDIT, DATA and ARGS have the meanings used by
`replace-match-maybe-edit'.  Emacs leaves the new bounds in match data,
even when replacing backwards."
  ;; Automatic Replace Regexp can still ask for input.  Only the expanded
  ;; template tells us whether an unescaped \\? opens a prompt here.
  (when (and (eq emacsvox-replace--prompt-state 'automatic)
             (not literal) (not noedit)
             (string-match-p (rx (or string-start (not (any "\\"))) (* "\\\\") "\\?")
                             text))
    (emacsvox-replace--read-line (car data) (cadr data)))
  (let* ((annotated (emacsvox-replace--annotated-match-p data))
         (restored (emacsvox-replace--undo-copy text data annotated)))
    (if (not (or restored annotated))
        (apply original text fixed literal noedit data args)
      (let* ((copy (or restored (emacsvox-replace--copied-text text literal data)))
             (source (current-buffer))
             (depth (minibuffer-depth))
             ;; With \\? the final template is known only after editing.
             (minibuffer-exit-hook
              (if (or literal noedit (not (string-search "\\?" text)))
                  minibuffer-exit-hook
                (cons (lambda ()
                        (when (= (minibuffer-depth) (1+ depth))
                          (let ((edited (minibuffer-contents-no-properties)))
                            (with-current-buffer source
                              (setq copy
                                    (emacsvox-replace--copied-text edited nil data))))))
                      minibuffer-exit-hook))))
        (prog1 (apply original text fixed literal noedit data args)
          (when copy
            (save-match-data
              (let ((start (match-beginning 0)) (end (match-end 0)))
                (emacsvox-advice-completion--protect-prefix copy start end)
                (emacsvox--restore-inserted-voices start end copy)))))))))

(defun emacsvox--advice-perform-replace-around
    (original &rest arguments)
  "Silence repeated prompts from ORIGINAL and report interactive results."
  (let* ((command ems--interactive-fn-name)
         (query (nth 2 arguments))
         (emacsvox-replace--saved-matches (when query (make-hash-table :test #'eql)))
         (emacsvox-replace--query-mask (emacsvox-search--result-mask (car arguments)))
         (emacsvox-replace--prompt-state
          (cond ((not query) 'automatic)
                ((emacsvox-aural--private-printed-value-p (car arguments) t t)
                 'concealed-query)
                (t 'query)))
         (emacsvox--replacement-status
          (when (and (memq command '(query-replace query-replace-regexp
                                     map-query-replace-regexp replace-string replace-regexp
                                     isearch-query-replace isearch-query-replace-regexp))
                     (ems-interactive-p command))
            'pending))
         (result (ems-with-messages-silenced (apply original arguments))))
    (when (consp emacsvox--replacement-status)
      ;; Query replacement returns nil on an early stop, even after edits.
      (let ((completed (and (> (car emacsvox--replacement-status) 0)
                            (or (not query) result))))
        (emacsvox-aural-submit
         (cdr emacsvox--replacement-status)
         :module (or emacsvox-aural-module 'core) :occasion 'state-change
         :facts (if completed '(:events (operation-completed)) '(:events (activity-ended)))
         :compatibility-actions
         (when (and completed (memq command '(query-replace query-replace-regexp)))
           (list (emacsvox-aural-compatibility-icon 'task-done))))))
    result))

(defun emacsvox--advice-replace-highlight-after (&optional start end &rest _)
  "Read a proposed match from START to END when a decision is pending."
  (unless (eq emacsvox-replace--prompt-state 'automatic)
    (when (and emacsvox-replace--prompt-state start end
               (not (eq emacsvox-replace--prompt-state 'concealed-query)))
      (let ((match (emacsvox-aural-source-substring start end)))
        (setq emacsvox-replace--prompt-state
              (cond
               ((not (equal match (emacsvox-aural--feedback-copy match t))) 'concealed)
               ((or emacsvox-replace--query-mask (emacsvox-aural--marked-string-p match))
                'private)
               (t 'query)))))
    (emacsvox-replace--read-line start end)))

(defun emacsvox-replace--protect-key-prompt (args)
  "Keep visible matches in the key prompt in ARGS.
  Emacs 31 reads the answer with `read-key'.  A backreference can lose
  its source properties.  Keep the parameters out of replay in that
  case.  Only replace the displayed question for concealed content."
  (let ((prompt (car args)))
    (if (not (and (stringp prompt) (string-prefix-p "Query replacing " prompt)))
        args
      (pcase emacsvox-replace--prompt-state
        ((or 'concealed 'concealed-query)
         (cons "Replace hidden text? Press question mark for help." (cdr args)))
        ('private
         (let* ((copy (copy-sequence (emacsvox-aural--mark-visible-secrets prompt)))
                (help (substitute-command-keys ": (\\<query-replace-map>\\[help] for help) "))
                (end (if (string-suffix-p help copy)
                         (- (length copy) (length help))
                       (length copy))))
           (put-text-property (length "Query replacing ") end
                              'emacsvox-aural--password-source 'hidden copy)
           (cons copy (cdr args))))
        (_ args)))))

(defun emacsvox-search--query-mask (text)
  "Pair TEXT with the protected intervals to carry over to a matching copy."
  (when (stringp text)
    (let ((mask (emacsvox-aural--mask-passwords text)))
      (when (text-property-not-all 0 (length text) 'emacsvox-aural--masked-password nil mask)
        (cons text
              (cl-loop for (start end props) in (object-intervals mask)
                       when (plist-get props 'emacsvox-aural--masked-password)
                       collect (cons start end)))))))

(defun emacsvox-search--hide-span (text start end &optional concealed)
  "Mark TEXT from START to END, preserving any visually CONCEALED field."
  (let ((pos start) (property 'emacsvox-aural--password-source))
    (while (< pos end)
      (let ((next (next-single-property-change pos property text end)))
        (when (or concealed (not (get-text-property pos property text)))
          (put-text-property pos next property (if concealed 'concealed-text 'hidden) text))
        (setq pos next)))
    (emacsvox--overlay-nonsticky start end (list property) text)))

(defun emacsvox-search--copy-query-mask (mask target start end)
  "Carry MASK over to TARGET between START and END.
Isearch can change case.  Quoting or flexible whitespace can change
offsets, so protect the whole copy when the letters no longer match."
  (if (and (= (length (car mask)) (- end start))
           (string-equal-ignore-case (car mask) (substring-no-properties target start end)))
      (dolist (span (cdr mask))
        (emacsvox-search--hide-span target (+ start (car span)) (+ start (cdr span))))
    (emacsvox-search--hide-span target start end)))

(defvar emacsvox-isearch--private-yank nil
  "Protected intervals while Isearch transforms text into a query.")

(defvar emacsvox-isearch--ring-start nil
  "Start of the addition while Isearch reads a kill in the minibuffer.")

(defun emacsvox--advice-isearch-yank-from-kill-ring-around (original)
  "Track a kill selected while ORIGINAL suspends Isearch.
This path builds the resumed query without calling `isearch-yank-string'."
  (let ((emacsvox-isearch--ring-start (length isearch-string))
        emacsvox-isearch--private-yank)
    (funcall original)))

(defun emacsvox-isearch--selected-kill (text)
  "Remember whether TEXT needs protection before Isearch transforms it."
  (when emacsvox-isearch--ring-start
    (setq emacsvox-isearch--private-yank (emacsvox-search--query-mask text)))
  text)

(defun emacsvox-isearch--protect-resumed-query (query)
  "Restore protection after Isearch lowercases or quotes the selected kill."
  (when (and emacsvox-isearch--ring-start emacsvox-isearch--private-yank
             (< emacsvox-isearch--ring-start (length query)))
    (emacsvox-search--copy-query-mask
     emacsvox-isearch--private-yank query emacsvox-isearch--ring-start (length query))
    (setq emacsvox-isearch--private-yank nil)))

(defun emacsvox-isearch--range-mask (start end)
  "Keep the mask for START to END while Isearch copies the same characters.
A password field can contain mask characters in the speech copy."
  (when-let* ((mask (emacsvox-search--query-mask
                     (emacsvox-aural-source-substring start end))))
    (cons (buffer-substring-no-properties start end) (cdr mask))))

(defun emacsvox--advice-isearch-yank-internal-around (original jump)
  "Remember the source range before ORIGINAL strips its properties.
JUMP runs at the actual yank position, even in failed or reverse searches."
  (let (emacsvox-isearch--private-yank)
    (funcall original
             (lambda ()
               (let* ((start (point)) (end (funcall jump)))
                 (setq emacsvox-isearch--private-yank
                       (emacsvox-isearch--range-mask start end))
                 end)))))

(defun emacsvox--advice-isearch-yank-string-around (original string)
  "Carry protection through case conversion and regexp quoting in ORIGINAL."
  (let ((emacsvox-isearch--private-yank
         (or emacsvox-isearch--private-yank
             (emacsvox-search--query-mask string)
             ;; These commands copy the text at point without properties.
             (and (memq this-command '(isearch-forward-symbol-at-point
                                       isearch-forward-thing-at-point))
                  (let ((end (+ (point) (length string))))
                    (and (<= end (point-max))
                         (emacsvox-isearch--range-mask (point) end)))))))
    (funcall original string)))

(defun emacsvox--advice-isearch-process-search-string-args (args)
  "Protect the query addition in ARGS without changing what it matches."
  (if (not emacsvox-isearch--private-yank) args
    (let ((text (copy-sequence (car args))))
      (emacsvox-search--copy-query-mask emacsvox-isearch--private-yank text 0 (length text))
      (setq emacsvox-isearch--private-yank nil)
      (cons text (cdr args)))))

(defvar emacsvox-isearch--query-cue nil
  "Cue for an interactive yank or search history selection.")

(defun emacsvox--advice-isearch-message-around (original &rest args)
  "Protect the rendered query and speak only the final search status.
With ELLIPSIS in ARGS, ORIGINAL displays a prompt before trying the query."
  (let ((emacsvox-speak-messages (and emacsvox-speak-messages (not (cadr args))
                                      (not emacsvox-isearch--query-cue)))
        (isearch-message
         (if (emacsvox-search--masked-p isearch-string)
             (propertize isearch-message 'emacsvox-aural--password-source 'hidden)
           isearch-message)))
    (apply original args)))

(defvar emacsvox-isearch--message-states nil
  "Stack of message preferences and pending feedback for active searches.
Each search owns a replacement key.  Keep the original buffer because a
multi-buffer search can end elsewhere.")

(defun emacsvox-isearch--restore-message-state ()
  "Restore and retire the innermost owned message-speech state."
  (when emacsvox-isearch--message-states
    (let* ((state (pop emacsvox-isearch--message-states))
           (buffer (plist-get state :buffer)))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (if (plist-get state :local)
              (setq-local emacsvox-speak-messages (plist-get state :value))
            (kill-local-variable 'emacsvox-speak-messages)))))))

(defun emacsvox-isearch-setup ()
  "Setup emacsvox isearch."
  (push (list :buffer (current-buffer)
              :local (local-variable-p 'emacsvox-speak-messages)
              :value emacsvox-speak-messages
              :key (make-symbol "isearch") :owner nil :rapid nil)
        emacsvox-isearch--message-states)
  (condition-case error-data
      (progn
        (emacsvox-icon 'open-object)
        (setq-local emacsvox-speak-messages isearch-lazy-count)
        (tts-speak (isearch-message-prefix)))
    ((error quit)
     (emacsvox-isearch--restore-message-state)
     (signal (car error-data) (cdr error-data)))))

(defun emacsvox-search--hit-text (other)
  "Highlight a match between point and OTHER in a speech copy of its lines.
Include both lines of a match across a line break.  For longer spans,
keep the line at the destination.  A final newline belongs to the line
it ends, even when point has advanced to the following line."
  (let* ((inhibit-field-text-motion t)
         (first (min (point) other))
         (limit (max (point) other))
         (last (max first (1- limit)))
         (destination (if (= first (point)) first last))
         (short (save-excursion (goto-char first) (<= last (pos-eol 2))))
         (start (save-excursion (goto-char (if short first destination)) (pos-bol)))
         (end (save-excursion (goto-char (if short last destination)) (pos-eol)))
         (line (emacsvox-aural-source-substring start end))
         (from (- (max start first) start))
         (to (- (min end limit) start)))
    (when (< from to)
      (emacsvox-speak--highlight-text line from to 'voice-bolden))
    line))

(defun emacsvox-isearch--present (text cue &optional event condition)
  "Present TEXT and CUE together for a search EVENT and line CONDITION."
  (let* ((state (car emacsvox-isearch--message-states))
         (options
          (list :module (or emacsvox-aural-module 'core) :occasion 'navigation
                :facts (append (when event (list :events (list event)))
                               (when condition (list :line-condition condition)))
                :compatibility-actions
                (append (when cue (list (emacsvox-aural-compatibility-icon cue)))
                        (when emacsvox-isearch--query-cue
                          (list (emacsvox-aural-compatibility-icon
                                 emacsvox-isearch--query-cue 'after))))
                :delivery-policy 'replaceable
                :replacement-key (or (plist-get state :key) 'speaker)
                :interruption-policy 'lane)))
    (when state
      (setf (plist-get state :owner) tts-speaker-process
            (plist-get state :rapid)
            (and (eq cue 'search-hit) (not text) (not condition)
                 (list (current-buffer) (point) isearch-other-end emacsvox-isearch--query-cue))))
    (if text (apply #'emacsvox-aural-submit text options)
      (apply #'emacsvox-aural-submit-actions options))))

(defun emacsvox-isearch--spoken-query ()
  "Emphasise the query as shown by Isearch, keeping masks and muted text.
Isearch displays the characters of a kill even when the search string
retains its original folds.  Leave the search string and history intact."
  (let ((text (copy-sequence isearch-string)))
    (remove-list-of-text-properties
     0 (length text) (list 'invisible emacsvox-aural-source-invisible-property) text)
    (emacsvox-speak--highlight-text text 0 (length text) 'voice-bolden)
    text))

(defun emacsvox--isearch-speak-hit (&optional finish)
  "Present a single hit with its cue, or just the cue during rapid input.
On FINISH read immediately.  A delivered cue needs only the missing line."
  (if (not (or finish (sit-for 0.1)))
      (emacsvox-isearch--present nil 'search-hit 'focus-entered)
    (let* ((text (emacsvox-search--mark-result
                  (emacsvox-search--hit-text (or isearch-other-end (point)))
                  (emacsvox-search--result-mask isearch-string)))
           (blank (cond ((string-empty-p text) 'empty)
                        ((string-match-p emacsvox-speak-blank-line-regexp text)
                         'whitespace-only))))
      (when (and emacsvox-isearch--query-cue (not blank))
        (unless (equal text isearch-string)
          (setq text (concat text ", " (emacsvox-isearch--spoken-query))))
        (when isearch-lazy-count
          (setq text (concat (isearch-lazy-count-format) text
                             (isearch-lazy-count-format t)))))
      (emacsvox-isearch--present
       (unless blank text) (unless (eq finish 'line) 'search-hit)
       (unless (eq finish 'line) 'focus-entered) blank))))

(defvar emacsvox-isearch--continuing-p nil
  "Predicate for a caller that will skip this match and continue searching.")

(defun emacsvox-isearch--finish (state)
  "Discard cancelled feedback or finish the accepted hit in STATE before closing."
  (when-let* ((owner (plist-get state :owner)) (key (plist-get state :key)))
    (if (or (bound-and-true-p isearch-mode-end-hook-quit)
            (bound-and-true-p isearch-suspended) (not (eq owner tts-speaker-process))
            (and emacsvox-isearch--continuing-p (funcall emacsvox-isearch--continuing-p)))
        (emacsvox-aural-cancel-pending-deliveries owner key)
      (when-let* ((rapid (plist-get state :rapid))
                  ((and (eq (car rapid) (current-buffer)) isearch-success
                        (not isearch-error) (not (string-empty-p isearch-string))
                        (equal isearch-other-end (nth 2 rapid)))))
        ;; A quick Return can interrupt the wait for quieter input.
        ;; Use the match bounds from before cursor adjustments on exit.
        (save-excursion
          (goto-char (nth 1 rapid))
          (let* ((pending (emacsvox-aural--pending-delivery-keys owner key))
                 (emacsvox-isearch--query-cue (and pending (nth 3 rapid))))
            (emacsvox--isearch-speak-hit (if pending 'hit 'line)))))
      (emacsvox-aural-flush-pending-deliveries owner key))))

(defun emacsvox-isearch-teardown ()
  "Teardown emacsvox isearch."
  (when emacsvox-isearch--message-states
    (unwind-protect
        (emacsvox-isearch--finish (car emacsvox-isearch--message-states))
      (emacsvox-isearch--restore-message-state)
      (emacsvox-icon 'close-object))))

(defun emacsvox-isearch--report-nonmatch (&optional review)
  "Report an error, miss or empty search and return non-nil when handled.
REVIEW includes the restored query after undo.  The live Isearch message
already includes the query and failure when match counting is enabled."
  (cond
   ((or isearch-error (not isearch-success))
    (let* ((status (cond ((equal isearch-error "incomplete input") "Incomplete regexp")
                         ((equal isearch-error "No previous search string") isearch-error)
                         (isearch-error "Search error")
                         ((not emacsvox-use-icons) "No match")))
           (query (when (and review (not (string-empty-p isearch-string)))
                    (emacsvox-isearch--spoken-query))))
      (emacsvox-isearch--present
       (unless emacsvox-speak-messages
         (if (and status query) (concat status ", " query) (or status query)))
       'search-miss 'operation-failed))
    t)
   ((string-empty-p isearch-string)
    (unless emacsvox-speak-messages
      (emacsvox-isearch--present "Empty search" nil))
    t)))

(defvar emacsvox-isearch--defer-result nil
  "Non-nil while Isearch computes the final result of one command.")

(defun emacsvox-isearch--query-around (original &rest args)
  "Present the final query and result of ORIGINAL together."
  (let* ((command ems--interactive-fn-name)
         (yank (memq command '(isearch-yank-word isearch-yank-kill isearch-yank-line))))
    (if (not (and (or yank (memq command '(isearch-ring-advance isearch-ring-retreat
                                            isearch-ring-advance-edit isearch-ring-retreat-edit)))
                  (ems-interactive-p command)))
        (apply original args)
      (let ((before (if isearch-mode isearch-string ""))
            (history (if isearch-regexp regexp-search-ring search-ring))
            (emacsvox-isearch--query-cue (if yank 'yank-object 'item)))
        (prog1 (let ((emacsvox-isearch--defer-result t)) (apply original args))
          (when isearch-mode
            ;; An empty ring can still repeat an active search.
            (when (or (string-empty-p isearch-string)
                      (if yank (equal before isearch-string) (not history)))
              (setq emacsvox-isearch--query-cue nil))
            (cond
             ((string-empty-p isearch-string)
              (emacsvox-isearch--present
               (cond (yank "Nothing to yank")
                     (history "Empty search")
                     (t "Search history is empty"))
               'search-miss 'operation-failed))
             ((let ((emacsvox-speak-messages nil))
                (emacsvox-isearch--report-nonmatch t)))
             (t (emacsvox--isearch-speak-hit)))))))))

(defun emacsvox--advice-isearch-search-after (&rest _)
  "Speak a hit only when a complete query matched."
  (unless (or emacsvox-isearch--defer-result
              (emacsvox-isearch--report-nonmatch))
    (emacsvox--isearch-speak-hit)))

(defun emacsvox--advice-isearch-result-around (original &rest args)
  "Report the result when ORIGINAL finishes a search command.
Repeating can cross several matches, wrap or restore the direction.
Extending a reverse match can skip `isearch-search' altogether."
  (if (or emacsvox-isearch--defer-result (not isearch-mode))
      (apply original args)
    (let ((start (point)) (query isearch-string))
      (prog1 (let ((emacsvox-isearch--defer-result t)) (apply original args))
        (when (and isearch-mode
                   (not (and (eq 0 (car args)) (= start (point))
                             (equal query isearch-string))))
          (emacsvox--advice-isearch-search-after))))))

(defun emacsvox--advice-isearch-delete-char-after (&rest _)
  "Speak the restored query and match after undo or failure recovery."
  (unless (emacsvox-isearch--report-nonmatch t)
    (unless emacsvox-speak-messages
      (tts-speak (emacsvox-isearch--spoken-query)))
    (emacsvox--isearch-speak-hit)))

(defun emacsvox--advice-isearch-toggle-case-fold-after (&rest _)
  "Announce the new isearch case-fold state."
  (emacsvox-icon (if isearch-case-fold-search 'off 'on))
  (tts-speak
   (format " Case is %s significant in search"
           (if isearch-case-fold-search " not" " "))))

(defun emacsvox--advice-isearch-toggle-regexp-after (&rest _)
  "Announce the new isearch regexp state."
  (emacsvox-icon (if isearch-regexp 'on 'off))
  (tts-speak (if isearch-regexp "Regexp search" "text search")))

(defun emacsvox-isearch--protect-occur-regexp (args)
  "Restore protection lost when Isearch quoted its query for Occur in ARGS.
The regexp is also saved in the results buffer for later refreshes."
  (if-let* (((eq ems--interactive-fn-name 'isearch-occur))
            (mask (emacsvox-search--query-mask isearch-string)))
      (let ((pattern (copy-sequence (car args))))
        (emacsvox-search--copy-query-mask mask pattern 0 (length pattern))
        (cons pattern (cdr args)))
    args))

(defvar emacsvox-occur--collection nil
  "The active Occur collection pattern, or nil for a regular listing.")

(defvar emacsvox-occur--private-query nil
  "Mask for a literal query, t for an ambiguous one, nil for public text.")

(defun emacsvox-occur--collect-around (original regexp lines &rest args)
  "Track query protection while ORIGINAL gathers matches for REGEXP.
When LINES is a string, Occur substitutes captures instead of copying lines."
  (let* ((emacsvox-occur--collection (and (stringp lines) lines))
         (emacsvox-occur--private-query (emacsvox-search--result-mask regexp))
         (command ems--interactive-fn-name)
         result found
         (emacsvox--message-presenter
          (if (and (memq command '(isearch-occur occur list-matching-lines
                                   multi-occur multi-occur-in-matching-buffers))
                   (ems-interactive-p command))
              (lambda (args text)
                ;; Occur reports its count before removing an empty buffer.
                ;; Its return value can also come from a custom Occur hook.
                (when (and (equal (car args) "Searched %d %s%s; %s %s%s")
                           (stringp (nth 4 args)) (stringp text))
                  (setq result (emacsvox-aural--feedback-copy text t)
                        found (> (string-to-number (nth 4 args)) 0)
                        emacsvox--message-presenter nil)
                  t))
            emacsvox--message-presenter)))
    (prog1 (apply original regexp lines args)
      (when result
        (setq emacsvox-last-message (emacsvox-aural--replay-copy result))
        (emacsvox-aural-submit
         result :module (or emacsvox-aural-module 'core) :occasion 'state-change
         :facts (if found '(:events (operation-completed)) '(:events (activity-ended)))
         :compatibility-actions
         (list (emacsvox-aural-compatibility-icon
                (if found 'open-object 'search-miss))))))))

(defun emacsvox-occur--protect-collection (original replacement &rest args)
  "Keep masks when ORIGINAL expands REPLACEMENT for an Occur collection."
  (let ((text (apply original replacement args)))
    (when (and emacsvox-occur--collection (eq replacement emacsvox-occur--collection)
               (not args) (stringp text))
      (setq text (emacsvox--text-for-insertion text))
      (when (or emacsvox-occur--private-query
                (save-match-data
                  (emacsvox-search--masked-p
                   (emacsvox-aural-source-substring (match-beginning 0) (match-end 0)))))
        ;; A pattern may reorder or repeat groups, changing their offsets.
        (setq text (propertize text 'emacsvox-aural--password-source 'hidden))))
    text))

(defun emacsvox-occur--protect-line (original start end &rest args)
  "Keep speech protection when ORIGINAL copies START to END for Occur.
Occur uses the text to find matches and map edits back to their source.
Preserve its characters and offsets, even when copying without properties."
  (let ((line (emacsvox--text-for-insertion (apply original start end args)))
        (pos start))
    (while (< pos end)
      (let ((next (next-char-property-change pos end)))
        (let ((concealed (emacsvox-aural--concealed-at-p pos)))
          (when (or concealed (eq emacsvox-occur--private-query t)
                    (emacsvox-aural--marked-at-p pos))
            (emacsvox-search--hide-span line (- pos start) (- next start) concealed)))
        (setq pos next)))
    ;; Use the same case folding and non-overlapping matches as Occur.
    ;; Context lines keep their own marks even when there is no match.
    (when (consp emacsvox-occur--private-query)
      (save-match-data
        (let ((pattern (car emacsvox-occur--private-query)) (offset 0))
          (while (and (< offset (length line)) (string-match pattern line offset))
            (let ((from (match-beginning 0)) (to (match-end 0)))
              (emacsvox-search--copy-query-mask emacsvox-occur--private-query line from to)
              (setq offset (max (1+ from) to)))))))
    line))

(defun emacsvox-occur--protected-results-p (buffer)
  "Return the mask to use when visiting a result from BUFFER."
  (and (buffer-live-p buffer)
       (with-current-buffer buffer
         (and (derived-mode-p 'occur-mode)
              (emacsvox-search--result-mask (car occur-revert-arguments))))))

(defun emacsvox-occur--present-target (private cue)
  "Announce an Occur destination and CUE, retaining PRIVATE query marks."
  (let ((emacsvox-speak--reading-transform-function
         (emacsvox-search--reading-filter private))
        (emacsvox-aural-submission-module (or emacsvox-aural-module 'core))
        (emacsvox-aural-submission-occasion 'navigation)
        (emacsvox-aural-submission-facts (emacsvox-advice--navigation-facts))
        (actions (list (emacsvox-aural-compatibility-icon
                        cue (if (eq cue 'open-object) 'before 'after)))))
    (emacsvox-speak--present-physical-line nil actions)))

(defun emacsvox-occur--move-around (original &rest args)
  "Mark point on the result line when ORIGINAL moved to another match."
  (let ((start (point)) (command ems--interactive-fn-name))
    (prog1 (apply original args)
      (when (and (memq command '(occur-next occur-prev))
                 (ems-interactive-p command)
                 (/= (point) start))
        (let ((emacsvox-show-point t))
          (emacsvox-occur--present-target nil 'large-movement))))))

(defun emacsvox-occur--display-around (original &rest args)
  "Read the temporary source window before ORIGINAL returns to the list."
  (if (not (ems-interactive-p 'occur-mode-display-occurrence))
      (apply original args)
    (let* ((private (emacsvox-occur--protected-results-p (current-buffer)))
           (occur-mode-find-occurrence-hook
            (append occur-mode-find-occurrence-hook
                    (list (lambda () (emacsvox-occur--present-target private 'open-object))))))
      (prog1 (apply original args)
        (let ((emacsvox-speak-messages nil))
          (message "Displayed occurrence in other window"))))))

(defun emacsvox-occur--visit-around (original &rest args)
  "Remember the query before ORIGINAL leaves its results buffer."
  ;; Next Error calls occur-next-error with the results current.  Read its
  ;; target before a preview restores the old window and before generic
  ;; compilation feedback can read an unprotected copy of the query.
  (let* ((command ems--interactive-fn-name)
         (preview (memq command '(next-error-no-select previous-error-no-select
                                  next-error-this-buffer-no-select
                                  previous-error-this-buffer-no-select))))
    (if (not (and (or preview
                      (memq command '(occur-mode-goto-occurrence occur-mode-mouse-goto
                                      occur-mode-goto-occurrence-other-window occur-next-error
                                      next-error previous-error first-error
                                      goto-next-locus next-match)))
                  (ems-interactive-p command)))
        (apply original args)
      (let* ((event (and (memq command '(occur-mode-goto-occurrence occur-mode-mouse-goto))
                         (car args)))
             (window (when event (posn-window (event-end event))))
             (private (emacsvox-occur--protected-results-p
                       (if (window-live-p window) (window-buffer window) (current-buffer)))))
        (prog1 (apply original args)
          (with-current-buffer (window-buffer)
            (emacsvox-occur--present-target
             private (if preview 'select-object 'large-movement))))))))

(provide 'emacsvox-advice-search)
;;; emacsvox-advice-search.el ends here

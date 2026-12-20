;;; emacsvox-advice-input.el --- Core prompts and minibuffer interaction   -*- lexical-binding: t; -*-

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

;; Prompt and password feedback, question cues, and minibuffer setup/cleanup.
;; Keep password edit tracking, prompt caches and pronunciation state beside
;; their consumers.  The facade installs advice, hooks, face maps and keys.

;; Setup suppresses default-directory pronunciation when generic minibuffer
;; speech owns the content; completion UIs that own initial presentation retain
;; it.  Exit removes the temporary entry.  The dictionary also suppresses
;; pronunciation of emacsvox-media-shortcuts.

;;; Code:

(require 'cl-lib)
(require 'emacsvox-preamble)

(defvar emacsvox-last-message)
(cl-declaim (special emacsvox-media-shortcuts))

(defun emacsvox--advice-quoted-insert-after (count)
  "Speak the character inserted by interactive `quoted-insert'."
  (when (and (ems-interactive-p 'quoted-insert)
             (> count 0)
             (not (emacsvox-speak--protected-insertion)))
    (emacsvox-speak-this-char (preceding-char))))

(defun emacsvox--advice-read-event-before (&optional prompt &rest _)
  "Speak PROMPT before reading an event."
  (when prompt (tts-speak prompt)))

(defvar emacsvox--choice-context nil
  "Dynamically scoped question being answered or reviewed.")
(defvar emacsvox--choice-reading nil
  "Non-nil while a modal question is reading an event.")
(defvar emacsvox-prefix)
(defvar read-char-choice-use-read-key)
(defvar y-or-n-p-use-read-key)
(defvar ems--message-filter)
(defvar emacsvox--message-presenter)

(declare-function emacsvox--announce-message "emacsvox-advice-messages")
(declare-function emacsvox--key-event-description "emacsvox-advice-help"
                  (key &optional literal-punctuation))

(declare-function rmc--show-help "rmc")
(declare-function rmc--add-key-description "rmc")

(defun emacsvox--choice-active-p ()
  "Return non-nil when the current input belongs to the pending question."
  (and emacsvox--choice-context
       (= (minibuffer-depth) (plist-get emacsvox--choice-context :depth))))

(defun emacsvox--choice-text ()
  "Return the full pending question, or nil outside its input context."
  (when (emacsvox--choice-active-p)
    (plist-get emacsvox--choice-context :text)))

(defvar emacsvox--confirmation nil
  "Prompt, origin, input depth and cue state of the current yes or no question.")

(defun emacsvox--matching-confirmation (prompt)
  "Return the pending confirmation for PROMPT at this input depth."
  (and emacsvox--confirmation (stringp prompt)
       (= (plist-get emacsvox--confirmation :depth) (minibuffer-depth))
       (string-prefix-p (plist-get emacsvox--confirmation :prompt) prompt)
       emacsvox--confirmation))

(defun emacsvox--begin-prompt (prompt &optional all)
  "Stop old speech before the cues for PROMPT, including notifications if ALL.
A confirmation has already stopped speech before its question cue.
Only its first matching read can reuse that stop.  Return the matching question."
  (let ((question (emacsvox--matching-confirmation prompt)))
    (cond ((plist-get question :first)
           (setf (plist-get question :first) nil))
          ((or all (and tts-stop-immediately (not tts-quiet)
                        (not emacsvox-aural-submission-controls-interruption)))
           (tts-stop all)))
    question))

(defun emacsvox--speak-input-prompt (text question)
  "Present TEXT with the origin of a matching confirmation QUESTION."
  (if question
      (emacsvox-aural-submit
       text :facts '(:role confirmation-request)
       :module (plist-get question :module) :occasion 'notification :lane 'main)
    (tts-speak text)))

(defun emacsvox--speak-choice (text &optional initial)
  "Present TEXT in the context that asked the question.
Only INITIAL speech follows the prompt stop and includes the question cue."
  (let ((context (plist-get emacsvox--choice-context :origin)))
    (emacsvox-aural-submit
     text :lane 'main
     :context (if initial context
                (plist-put (copy-sequence context) :occasion 'inspection))
     :interruption-policy (if (or initial (not tts-stop-immediately)) 'none 'lane)
     :compatibility-actions
     (when initial (list (emacsvox-aural-compatibility-icon 'ask-question))))))

(defun emacsvox--choice-announce ()
  "Announce the pending question once, after its input is ready."
  (unless (plist-get emacsvox--choice-context :announced)
    (setf (plist-get emacsvox--choice-context :announced) t)
    (when (plist-get emacsvox--choice-context :modal)
      (emacsvox--begin-prompt nil))
    (emacsvox--speak-choice (plist-get emacsvox--choice-context :text) t)))

(defun emacsvox--choice-return ()
  "Return from Help to the pending question."
  (interactive)
  (if (plist-get emacsvox--choice-context :modal)
      (exit-recursive-edit)
    (quit-window)
    (select-window (active-minibuffer-window))
    (emacsvox--speak-choice (plist-get emacsvox--choice-context :prompt))))

(defun emacsvox--choice-cancel ()
  "Cancel the pending question from its Help buffer."
  (interactive)
  (when (active-minibuffer-window)
    (select-window (active-minibuffer-window)))
  (abort-recursive-edit))

(defun emacsvox--choice-help ()
  "Review the pending question in its native Help buffer."
  (let* ((context emacsvox--choice-context)
         (buffer
          (rmc--show-help
           (plist-get context :prompt) (plist-get context :text)
           (plist-get context :name) (plist-get context :choices)
           (mapcar #'rmc--add-key-description (plist-get context :choices))))
         (old-map (with-current-buffer buffer (current-local-map)))
         (map (make-sparse-keymap)))
    (set-keymap-parent map old-map)
    (define-key map (kbd "q") #'emacsvox--choice-return)
    (define-key map (kbd "C-g") #'emacsvox--choice-cancel)
    (push (list buffer old-map map) (plist-get context :maps))
    (with-current-buffer buffer (use-local-map map))
    (if (and (plist-get context :modal) (not (plist-get context :reviewing)))
        (save-window-excursion
          (emacsvox-speak--help-page buffer)
          (setf (plist-get context :reviewing) t)
          (unwind-protect (recursive-edit)
            (setf (plist-get context :reviewing) nil)))
      (emacsvox-speak--help-page buffer))))

(defun emacsvox--advice-read-multiple-choice-around
    (original prompt choices &optional help-string show-help long-form)
  "Keep PROMPT, CHOICES and HELP-STRING reviewable while ORIGINAL reads input.
SHOW-HELP and LONG-FORM retain their native meaning."
  (require 'rmc)
  (let* ((modal (and (not long-form)
                     (or (not (fboundp 'read-multiple-choice--from-minibuffer))
                         (bound-and-true-p read-char-choice-use-read-key)
                         (use-dialog-box-p))))
         (emacsvox--choice-reading nil)
         (emacsvox--choice-context
          (list :prompt prompt :choices choices :maps nil :announced nil :reviewing nil
                :origin (emacsvox-aural-capture-context
                         (or emacsvox-aural-submission-module emacsvox-aural-module 'core)
                         'notification)
                :name (if (stringp show-help) show-help "*Multiple Choice Help*")
                :modal modal :depth (+ (minibuffer-depth) (if modal 0 1))
                :text
                (concat
                 prompt "\n\n"
                 (when help-string (concat help-string "\n\n"))
                 (when long-form "Type a name and press Return.\n")
                 (mapconcat
                  (lambda (choice)
                    (concat
                     (unless long-form
                       (format "%s: " (key-description (vector (car choice)))))
                     (cadr choice)
                     (when (nth 2 choice) (concat ". " (nth 2 choice)))))
                  choices "\n")
                 "\n"
                 (substitute-command-keys
                  "\\[emacsvox-speak-message-again] repeats this question. \\[emacsvox-speak-help] reviews Help; q returns to the question. C-g cancels."))))
         ;; Match the same protected, trimmed text as message feedback.
         ;; A retry begins with “Invalid choice” and should still be heard.
         (ems--message-filter
          (concat ems--message-filter "\\|\\`"
                  (regexp-quote
                   (string-trim-left
                    (concat (emacsvox-aural--feedback-copy prompt) " ("))))))
    (ems--log-message (plist-get emacsvox--choice-context :text))
    (unwind-protect
        (progn
          (when (and modal (use-dialog-box-p)) (emacsvox--choice-announce))
          (funcall original prompt choices help-string show-help long-form))
      (dolist (entry (plist-get emacsvox--choice-context :maps))
        (pcase-let ((`(,buffer ,old-map ,map) entry))
          (when (buffer-live-p buffer)
            (with-current-buffer buffer
              (when (eq (current-local-map) map) (use-local-map old-map))))))
      (when modal (tts-stop 'all)))))

(defun emacsvox--advice-choice-read-around (original &rest arguments)
  "Let modal questions use the existing Help, repeat and stop commands.
Call ORIGINAL with ARGUMENTS for all answer events.  Emacs 30 uses
`read-event'; Emacs 31's optional modal reader uses `read-key'."
  (if (or emacsvox--choice-reading
          (not (emacsvox--choice-active-p))
          (not (plist-get emacsvox--choice-context :modal)))
      (apply original arguments)
    (let ((emacsvox--choice-reading t)
          event done)
      (emacsvox--choice-announce)
      (while (not done)
        (setq event (let ((emacsvox-speak-messages nil))
                      (apply original arguments)))
        (cond
         ((eq event ?\C-g) (signal 'quit nil))
         ((and (boundp 'emacsvox-prefix)
               (equal event (aref emacsvox-prefix 0))
               (not (assq event (plist-get emacsvox--choice-context :choices))))
          (setq unread-command-events (cons event unread-command-events))
          (let* ((keys (let ((emacsvox-speak-messages nil))
                         (read-key-sequence-vector nil)))
                 (command (key-binding keys)))
            (when (eq (aref keys (1- (length keys))) ?\C-g)
              (signal 'quit nil))
            (if (memq command '(emacsvox-speak-help emacsvox-speak-message-again
                               tts-stop))
                (call-interactively command)
              (tts-speak "Use Help, repeat or stop, or type an answer."))))
         (t (setq done t))))
      event)))

(defvar-local emacsvox--password-modified-tick nil
  "Character modification tick at the last password masking update.")

(defun emacsvox--advice-read-passwd--hide-password-after (&rest _)
  "Give password feedback only when the input changes."
  ;; Masking also runs during setup and after navigation.  Text-property
  ;; changes made by masking must not count as password edits.
  (let* ((tick (buffer-chars-modified-tick))
         (changed (and emacsvox--password-modified-tick
                       (/= tick emacsvox--password-modified-tick))))
    (setq emacsvox--password-modified-tick tick)
    ;; A kill can outlive the minibuffer.  Carry the visibility decision
    ;; with copies without changing the characters Emacs stores or yanks.
    (when (and (minibufferp) (bound-and-true-p read-passwd-mode))
      (with-silent-modifications
        (if (emacsvox--password-hidden-p)
            (put-text-property (minibuffer-prompt-end) (point-max)
                               'emacsvox-aural--password-source t)
          (remove-list-of-text-properties (minibuffer-prompt-end) (point-max)
                                          '(emacsvox-aural--password-source)))))
    (when changed
      (tts-notify
       (if (or (emacsvox--password-hidden-p)
               (not (eq this-command 'self-insert-command)))
           "dot"
         (if (characterp last-input-event) (format "%c" last-input-event)
           "dot")))
      (emacsvox-icon 'repeat-active))))

(defun emacsvox--advice-read-passwd-toggle-visibility-after (&rest _)
  "Announce an interactive password visibility change."
  (when (ems-interactive-p 'read-passwd-toggle-visibility)
    (emacsvox-icon (if (emacsvox--password-hidden-p) 'off 'on))))

(defvar emacsvox-read-char-prompt-cache nil
  "Cache prompt from read-char etc.")

(defun emacsvox--key-prompt-copy (prompt)
  "Make a replayable copy of PROMPT using the current buffer's visibility."
  (let ((copy (emacsvox-aural--feedback-copy prompt)))
    ;; Hidden spans have been removed.  Another buffer's invisibility
    ;; settings must not hide any of the remaining prompt.
    (when (and copy (text-property-not-all 0 (length copy) 'invisible nil copy))
      (remove-list-of-text-properties 0 (length copy) '(invisible) copy))
    copy))

(defvar emacsvox--char-choice nil
  "The expected input depth, original prompt and spoken character choices.")

(defun emacsvox--char-choice-text (prompt)
  "Return the choices for PROMPT at the expected input depth."
  (and emacsvox--char-choice
       (= (minibuffer-depth) (car emacsvox--char-choice))
       (equal prompt (cadr emacsvox--char-choice))
       (nth 2 emacsvox--char-choice)))

(defun emacsvox--read-key-prompt (prompt)
  "Announce PROMPT with any choices supplied by the enclosing reader."
  (let ((choices (emacsvox--char-choice-text prompt)))
    (setq emacsvox-last-message (or choices (emacsvox--key-prompt-copy prompt))
          emacsvox-read-char-prompt-cache emacsvox-last-message)
    ;; A command can silence progress messages while it waits for an answer.
    (when (or choices emacsvox-speak-messages (emacsvox--matching-confirmation prompt))
      (let ((question (emacsvox--begin-prompt prompt))
            (tts-stop-immediately nil))
        (when emacsvox-speak-messages (emacsvox-icon 'char))
        (tts-with-punctuations 'all
          (emacsvox--speak-input-prompt (or choices prompt "key") question))))))

(defmacro emacsvox-advice--define-read-prompt-advice (targets)
  "Define native prompt advice for each key reader in TARGETS."
  `(progn
     ,@(mapcar
        (lambda (target)
          (let ((function
                 (intern (format "emacsvox--advice-%s-before" target))))
            `(progn
               (defun ,function (&optional prompt &rest _)
                 ,(format "Speak PROMPT before calling `%s'." target)
                 (emacsvox--read-key-prompt prompt))
               (advice-add
                ',target :before #',function '((name . emacsvox))))))
        targets)))

(defun emacsvox--choice-key-name (character)
  "Name CHARACTER as a key, including whitespace and control keys."
  (pcase character
    (?\s "space")
    (?\e "escape")
    (?\r "return")
    (?\177 "delete")
    (?\t "tab")
    (_ (emacsvox--key-event-description (single-key-description character) t))))

(defun emacsvox--advice-read-char-choice-around (original prompt characters &rest args)
  "Present PROMPT and CHARACTERS once, when ORIGINAL is ready for input.
Pass ARGS and the original prompt through without changing the display."
  (let* ((text (concat (string-trim-right (emacsvox--key-prompt-copy prompt))
                       " " (mapconcat #'emacsvox--choice-key-name characters ", ")))
         (emacsvox--char-choice
          (list (+ (minibuffer-depth) (if read-char-choice-use-read-key 0 1)) prompt text))
         (emacsvox--message-presenter (emacsvox--answer-presenter prompt characters)))
    (ems--log-message text)
    (apply original prompt characters args)))

(defvar emacsvox-minibuffer-dictionary
  (let ((table (make-hash-table)))
    (puthash emacsvox-media-shortcuts " " table)
    table)
  "Dictionary used in minibuffer.")

(declare-function emacsvox-vertico--owns-minibuffer-content-p
                  "emacsvox-vertico" nil)

(declare-function emacsvox--mask-source-folds "emacsvox-advice-messages")
(declare-function emacsvox--protect-yanked-range "emacsvox-advice-editing")

(defun emacsvox--prompt-default-copies (value)
  "Locate VALUE in the formatted prompt and any matching initial input."
  (let* ((prompt (minibuffer-prompt))
         ;; Mark the conversion to distinguish the value from a word in the
         ;; prompt.  A custom format can omit the default altogether.
         (field (ignore-errors
                  (format (substitute-command-keys minibuffer-default-prompt-format)
                          (propertize value 'emacsvox--default-value t))))
         (offset (and field (text-property-any 0 (length field)
                                               'emacsvox--default-value t field)))
         (pos 0) copies)
    (when (and offset (stringp prompt)
               (or (not (equal field value))
                   (string-suffix-p (concat field ": ") prompt)
                   (string-suffix-p field prompt))
               (<= (+ offset (length value)) (length field))
               (equal (substring field offset (+ offset (length value))) value))
      (while (setq pos (string-search field prompt pos))
        (push (+ (point-min) pos offset) copies)
        (cl-incf pos (length field))))
    ;; Readers with their own prompt format can mark the default in place.
    (when-let* (((stringp prompt))
                (start (text-property-any 0 (length prompt) 'emacsvox--default-value t prompt))
                ((<= (+ start (length value)) (length prompt)))
                ((equal value (substring prompt start (+ start (length value))))))
      (cl-pushnew (+ (point-min) start) copies))
    (when (equal value (minibuffer-contents-no-properties))
      (push (minibuffer-prompt-end) copies))
    copies))

(defun emacsvox--protect-default-copies (value copies &optional choice partial keep-folds)
  "Keep masks from VALUE and its COPIES on each copy or on CHOICE.
Mark CHOICE alone when supplied.  PARTIAL marks a shared prefix
whose protection can be replaced when the choice is known.
Each copy has its own visibility.  Use KEEP-FOLDS when describing the
original object, as in Help for a button label."
  (let ((size (length value)) (property 'emacsvox-aural--masked-password)
        (protect (if keep-folds #'emacsvox--mask-source-folds
                   #'emacsvox-aural--mask-passwords)))
    (dolist (source (cons nil copies))
      (let ((mask (funcall protect (if source
                                      (emacsvox-aural-source-substring source (+ source size))
                                    value)))
            (end 0) start)
        (while (setq start (text-property-not-all end size property nil mask))
          (setq end (next-single-property-change start property mask size))
          (let ((kind (get-text-property start property mask)))
            (if choice
                (put-text-property start end 'emacsvox-aural--password-source kind choice)
              (dolist (dest copies)
                (emacsvox--protect-yanked-range
                  (+ dest start) (+ dest end)
                  (cond (partial (if (eq kind 'hidden) 'hidden-prefix 'completion-prefix))
                        ((eq kind t) 'completion-default)
                        (t kind))
                  (null source))))))))))

(defun emacsvox--buffer-name-prompt-p ()
  "Return non-nil while a buffer reader owns this prompt."
  (or (memq minibuffer-history-variable '(buffer-name-history ido-buffer-history))
      (eq minibuffer-completion-table 'internal-complete-buffer)))

(defun emacsvox--completion-field-mask (end &optional default)
  "Return explicit field masks on input up to END, excluding candidate rows.
Masks restored from DEFAULT protect that choice alone.  Each displayed
choice and the completed input have their own visibility."
  (when (minibufferp)
    (let* ((start (minibuffer-prompt-end))
           (pos start)
           (copy (and default (equal default (buffer-substring-no-properties start end))))
           (titles (emacsvox--buffer-name-prompt-p))
           kind)
      (while (and (< pos end) (not kind))
        (let ((source (emacsvox-aural--password-at-p pos))
              (restored (and copy (get-text-property
                                   (- pos start) 'emacsvox-aural--password-source default))))
          (setq kind
                (cond
                 ((get-char-property pos 'secret) t)
                 ((and restored (or (eq source 'completion-default)
                                    (and (eq source 'hidden) (eq restored 'hidden)))) nil)
                 ((memq source '(completion-prefix hidden-prefix)) nil)
                 ((eq source 'hidden) 'hidden)
                 ;; Each buffer candidate has its own title masks.
                 ((and (not titles) source) t))
                pos (next-char-property-change pos end))))
      kind)))

(defun emacsvox--protect-buffer-name (name)
  "Restore the title's masks on a speech copy of NAME."
  (when-let* ((buffer (get-buffer name))
              ((not (equal name (emacsvox-aural--feedback-buffer-name buffer))))
              (source (car (buffer-local-value 'emacsvox-aural--protected-source-name buffer)))
              ((equal name source)))
    (setq name (copy-sequence name))
    (pcase-dolist (`(,start ,end ,props) (object-intervals source))
      (when props (add-text-properties start end props name))))
  name)

(defun emacsvox--protect-command-buffer-names ()
  "Keep live buffer title masks in the editable command history.
Match the strings Emacs printed without reading or evaluating the input."
  (when (and (minibufferp) (eq minibuffer-history-variable 'command-history))
    (let ((input (minibuffer-contents-no-properties))
          (start (minibuffer-prompt-end)))
      (dolist (buffer (buffer-list))
        (when-let* ((name (buffer-name buffer))
                    (literal (prin1-to-string name))
                    (pos (string-search literal input))
                    (source (emacsvox--protect-buffer-name name))
                    ((not (eq name source))))
          ;; A quote or backslash needs more space in the printed string.
          ;; Count the opening quote, omitting the closing one on each prefix.
          (while pos
            (pcase-dolist (`(,from ,to ,props) (object-intervals source))
              (when-let* ((kind (plist-get props 'emacsvox-aural--password-source)))
                (emacsvox--protect-yanked-range
                 (+ start pos -1 (length (prin1-to-string (substring name 0 from))))
                 (+ start pos -1 (length (prin1-to-string (substring name 0 to))))
                 kind)))
            (setq pos (string-search literal input (+ pos (length literal))))))))))

(defvar-local emacsvox--protected-completion-default nil
  "Default with masks from the prompt, the value and matching input.")

(defun emacsvox--completion-table-item (name table)
  "Find the original string for NAME in TABLE without querying a provider."
  (when (and (stringp name) (consp table) (not (functionp table)))
    (let* ((entry (assoc-string name table))
           (key (if (consp entry) (car entry) entry)))
      (and (stringp key) key))))

(defun emacsvox--file-default-offset (value)
  "Return the file name offset if VALUE names a file in the prompt directory."
  (when (and minibuffer-completing-file-name (stringp default-directory))
    ;; The file reader can abbreviate the directory before entering the prompt.
    (let* ((directory (if (string-prefix-p default-directory value)
                          default-directory
                        (abbreviate-file-name default-directory)))
           (offset (length directory)))
      (and (< 0 offset (length value))
           (string-prefix-p directory value)
           (not (string-search "/" value offset))
           offset))))

(defun emacsvox--remember-completion-default (value &optional candidate)
  "Protect copies of VALUE and any matching CANDIDATE, returning the positions."
  (when (and (stringp value) (not (string-empty-p value)))
    (let ((copies (emacsvox--prompt-default-copies value))
          (copy (substring-no-properties value))
          short-copies)
      (emacsvox--protect-default-copies value copies copy)
      (when (and (equal value candidate) (not (eq value candidate)))
        (emacsvox--protect-default-copies candidate nil copy))
      ;; Save prompts can display just the file name for an absolute default.
      ;; Exchange masks only over the characters shared by both copies.
      (when-let* ((offset (emacsvox--file-default-offset value))
                  (name (substring copy offset))
                  ((setq short-copies (emacsvox--prompt-default-copies name))))
        (emacsvox--protect-default-copies name short-copies name)
        (emacsvox--protect-default-copies name short-copies)
        (setq copy (concat (substring copy 0 offset) name)))
      (when (text-property-not-all 0 (length copy) 'emacsvox-aural--password-source nil copy)
        (setq emacsvox--protected-completion-default copy)
        (emacsvox--protect-default-copies copy copies))
      (or copies short-copies))))

(defun emacsvox--completion-default-form (value name)
  "Return default VALUE in the same form as NAME in this prompt.
File choices can omit the directory, as can the editable input.
A name in another directory denotes a different file."
  (if-let* (((stringp value))
            ((stringp name))
            ((minibufferp))
            (offset (emacsvox--file-default-offset value))
            ((not (file-name-directory name)))
            (dir (or (file-name-directory (minibuffer-contents-no-properties))
                     default-directory))
            ((or (equal dir default-directory)
                 (equal dir (substring value 0 offset))
                 (equal dir (abbreviate-file-name default-directory)))))
      (substring value offset)
    value))

(defun emacsvox--protect-default-choice (name)
  "Return NAME with the default's masks when it is the same choice."
  (when-let* ((source (emacsvox--completion-default-form
                        emacsvox--protected-completion-default name))
              ((equal name source)))
    (setq name (copy-sequence name))
    (emacsvox--protect-default-copies source nil name))
  name)

(defun emacsvox--protect-default-input (&optional partial)
  "Restore the default's masks on matching input, allowing a prefix if PARTIAL."
  (when-let* (((minibufferp))
              (input (minibuffer-contents-no-properties))
              ((not (string-empty-p input)))
              (source (emacsvox--completion-default-form
                       emacsvox--protected-completion-default input))
              ((if partial (string-prefix-p input source) (equal input source))))
    (emacsvox--protect-default-copies (substring source 0 (length input))
                                       (list (minibuffer-prompt-end)) nil
                                       (< (length input) (length source)))))

(defun emacsvox--prepare-minibuffer-default ()
  "Protect existing copies of the default and return any separate value."
  (let* ((raw (if (consp minibuffer-default) (car minibuffer-default) minibuffer-default))
         (value (if (and (stringp raw) (emacsvox--buffer-name-prompt-p))
                    (emacsvox--protect-buffer-name raw)
                  raw))
         (copies (emacsvox--remember-completion-default
                  value (emacsvox--completion-table-item value minibuffer-completion-table))))
    (and (not copies) (stringp minibuffer-default) value)))

(defun emacsvox--minibuffer-prompt-text ()
  "Read the prompt, editable input and any separate default once."
  (emacsvox--protect-command-buffer-names)
  (let* ((value (emacsvox--prepare-minibuffer-default))
         (text (emacsvox-aural-source-substring (point-min) (point-max))))
    (if (and value (not (string-empty-p value))
             (not (emacsvox-aural--protected-input-p)))
        (cond
         ((string-blank-p (emacsvox-aural--feedback-copy value)) text)
         ((< (minibuffer-prompt-end) (point-max))
          (concat text ", default " value))
         ((or (string-empty-p text) (string-match-p "[[:space:]]\\'" text))
          (concat text value))
         (t (concat text " " value)))
      text)))

(declare-function emacsvox-ido--speak-directory-prompt "emacsvox-ido" (text))
(declare-function emacsvox-ido--setting-refresh-p "emacsvox-ido" (&optional leaving))

(declare-function emacsvox-icomplete--prepare-prompt "emacsvox-icomplete" ())

(defun emacsvox-minibuffer-setup-hook ()
  "Actions to take when entering the minibuffer with emacsvox running."
  (let ((question (emacsvox--begin-prompt (minibuffer-prompt) 'all))
        (inhibit-field-text-motion t)
        (tts-stop-immediately nil)
        (ido-directory (bound-and-true-p emacsvox-ido--directory-prompt))
        (vertico-owns-content-p
         (and
          (fboundp 'emacsvox-vertico--owns-minibuffer-content-p)
          (emacsvox-vertico--owns-minibuffer-content-p))))
    ;; A nested prompt can use the same directory.  Keep this temporary
    ;; abbreviation local even if the directory changes before exit.
    (setq emacsvox-pronounce-table (copy-hash-table emacsvox-minibuffer-dictionary))
    (unless (or vertico-owns-content-p ido-directory)
      (puthash default-directory "" emacsvox-pronounce-table))
    (unless (and (fboundp 'emacsvox-ido--setting-refresh-p)
                 (emacsvox-ido--setting-refresh-p))
      (emacsvox-icon 'open-object)
      (when minibuffer-default (emacsvox-icon 'help)))
    (cond
     ((emacsvox--choice-active-p)
      (emacsvox--choice-announce))
     ((emacsvox--char-choice-text (minibuffer-prompt))
      (tts-with-punctuations 'all (tts-speak (nth 2 emacsvox--char-choice))))
     ((bound-and-true-p read-passwd-mode)
      ;; Announce after the setup stop, and never include a default secret.
      (emacsvox-icon 'pwd)
      (tts-speak (minibuffer-prompt)))
     ((or vertico-owns-content-p
          (and (not question)
               (eq (bound-and-true-p emacsvox-ido--initial-display) 'filter)))
      ;; The refreshed choices include the input after an Ido filter change.
      (emacsvox--prepare-minibuffer-default))
     ((and ido-directory (not question))
      (emacsvox-ido--speak-directory-prompt (emacsvox--minibuffer-prompt-text)))
     ((and (not question) (fboundp 'emacsvox-icomplete--prepare-prompt)
           (emacsvox-icomplete--prepare-prompt)))
     (t
      (tts-with-punctuations
       'all
       (emacsvox--speak-input-prompt (emacsvox--minibuffer-prompt-text) question))))))

(defvar-local emacsvox--minibuffer-choice nil
  "Input count and presentation arguments for a choice that can exit the prompt.")

(defun emacsvox--remember-minibuffer-choice (module facts icon)
  "Save MODULE, FACTS and ICON until the prompt stops its previous speech."
  (setq emacsvox--minibuffer-choice
        (list num-input-keys :module module :facts facts
              :compatibility-actions (list (emacsvox-aural-compatibility-icon icon)))))

(defun emacsvox-minibuffer-exit-hook ()
  "Actions performed when exiting the minibuffer with Emacsvox loaded."
  (tts-stop 'all)
  (let ((choice emacsvox--minibuffer-choice))
    (setq emacsvox--minibuffer-choice nil)
    (if (and choice (= (car choice) num-input-keys))
        (apply #'emacsvox-aural-submit-actions :occasion 'state-change (cdr choice))
      (unless (and (fboundp 'emacsvox-ido--setting-refresh-p)
                   (emacsvox-ido--setting-refresh-p t))
        (emacsvox-icon 'close-object)))))

(defun emacsvox--question-around
    (question-icon yes-icon no-icon original arguments)
  "Call ORIGINAL with ARGUMENTS and cue the question and answer.
QUESTION-ICON is played before the call.  YES-ICON or NO-ICON is
played afterward according to the result."
  (let* ((key (and (eq question-icon 'ask-short-question) y-or-n-p-use-read-key))
         (emacsvox--confirmation
          (list :prompt (car arguments) :first t
                :module (or emacsvox-aural-submission-module emacsvox-aural-module 'core)
                :depth (+ (minibuffer-depth) (if key 0 1)))))
    (emacsvox--begin-prompt nil (unless key 'all))
    (emacsvox-icon question-icon)
    (let ((result (apply original arguments)))
      (emacsvox-icon (if result yes-icon no-icon))
      result)))

(defun emacsvox--advice-yes-or-no-p-around (original &rest arguments)
  "Call ORIGINAL with ARGUMENTS and cue a long question and answer."
  (if use-short-answers
      ;; Emacs delegates to `y-or-n-p', which gives its own pair of cues.
      (apply original arguments)
    (emacsvox--question-around
     'ask-question 'yes-answer 'no-answer original arguments)))

(defun emacsvox--answer-presenter (prompt &optional characters)
  "Speak just the answer when Emacs echoes PROMPT with the result.
CHARACTERS lists the allowed keys for a character choice."
  (let ((outer emacsvox--message-presenter)
        (depth (minibuffer-depth)))
    (lambda (args result)
      (if (and (= depth (minibuffer-depth))
               (if characters
                   (and (equal (car args) "%s%s") (equal prompt (cadr args))
                        (stringp (nth 2 args)) (= 1 (length (nth 2 args)))
                        (memq (aref (nth 2 args) 0) characters))
                 (and (equal (car args) "%s%c") (memq (nth 2 args) '(?y ?n))
                      (stringp (cadr args)) (string-prefix-p prompt (cadr args))))
               (stringp result) (> (length result) 0))
          (progn
            (when (and emacsvox-speak-messages (not inhibit-message))
              (let* ((key (emacsvox-aural--feedback-copy (substring result -1)))
                     (answer (if (and characters (= 1 (length key)))
                                 (emacsvox--choice-key-name (aref key 0)) key))
                     (copy (if characters
                               (concat (string-trim-right
                                        (emacsvox--key-prompt-copy (substring result 0 -1)))
                                       " " answer)
                             (emacsvox-aural--feedback-copy result))))
                (unless (or (string-blank-p answer) (string-match-p ems--message-filter copy))
                  (emacsvox--announce-message answer t)
                  ;; Repeat should still give the question and its answer.
                  (setq emacsvox-last-message copy))))
            t)
        (and outer (funcall outer args result))))))

(defun emacsvox--advice-y-or-n-p-around (original &rest arguments)
  "Call ORIGINAL with ARGUMENTS and cue a short question and answer."
  (let ((emacsvox--message-presenter (emacsvox--answer-presenter (car arguments))))
    (emacsvox--question-around
     'ask-short-question 'y-answer 'n-answer original arguments)))

(defun emacsvox--advice-ask-user-about-lock-around
    (original &rest arguments)
  "Call ORIGINAL once and cue an interactive lock question and answer."
  (if (ems-interactive-p 'ask-user-about-lock)
      (progn
        (emacsvox-icon 'ask-short-question)
        (let ((result (apply original arguments)))
          (emacsvox-icon (if result 'y-answer 'n-answer))
          result))
    (apply original arguments)))

(defun emacsvox--advice-ask-user-about-lock-help-after (&rest _)
  "Cue the display of lock-conflict help."
  (emacsvox-icon 'help))

(provide 'emacsvox-advice-input)

;;; emacsvox-advice-input.el ends here

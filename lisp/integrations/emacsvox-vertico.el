;;; emacsvox-vertico.el --- Speech-enable Vertico  -*- lexical-binding: t; -*-

;; Copyright (C) 2021 Krzysztof Drewniak <krzysdrewniak@gmail.com>
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Krzysztof Drewniak <krzysdrewniak@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, Audio Desktop, Vertico, completion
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
;; Vertico shows completion candidates in the minibuffer.  Emacsvox reads
;; the selected name.  Use Down or Up to check a single match again, or
;; to hear when no candidates match.

;;; Code:

;;; Forward variable declarations:

(defvar vertico--allow-prompt)
(defvar vertico--base)
(defvar vertico--index)
(defvar vertico--input)
(defvar vertico--metadata)
(defvar vertico--total)
(defvar emacsvox-flyspell--suggestion-count)
;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-aural-source)
(require 'emacsvox-aural-submission)
(require 'emacsvox-aural-transport)
(require 'emacsvox-aural-provider-workflows)
(require 'vertico nil 'noerror)

(defgroup emacsvox-vertico nil
  "Speech feedback for Vertico completion."
  :group 'emacsvox
  :group 'vertico)

(defcustom emacsvox-vertico-repeat-sole-match t
  "Repeat the only selected Vertico match as you edit the input.
This lets you finish typing and hear the whole match even if typing
cut off an earlier announcement.  Set this to nil to hear the name
only when it becomes the sole match or the selection changes.
In either case, moving through the choices reads the sole match again."
  :type 'boolean
  :group 'emacsvox-vertico)

;;;  Map faces to voices:

(defconst emacsvox-vertico--face-map
  '((vertico-group-title voice-smoothen)
    (vertico-group-separator voice-overlay-0))
  "Voice mappings for current Vertico faces.")

(voice-setup-add-map emacsvox-vertico--face-map)

;;;  Define bookkeeping variables for UI state

(defvar-local emacsvox-vertico--prev-candidate nil
  "Previously spoken candidate")

(defvar-local emacsvox-vertico--prev-index nil
  "Index of previously spoken candidate")

(defvar-local emacsvox-vertico--prev-single-match-p nil
  "Non-nil if the previous Vertico display had one match.")

(defvar-local emacsvox-vertico--suppress-next-exhibit-p nil
  "Non-nil when a command already presented the next display update.")

(defun emacsvox-vertico--owns-minibuffer-content-p ()
  "Return non-nil when Vertico owns the current minibuffer's content speech.

Vertico sets `vertico--input' buffer-locally from its setup hook before the
appended Emacsvox minibuffer setup hook runs."
  (bound-and-true-p vertico--input))

(defun emacsvox-vertico--note-minibuffer-content-presented ()
  "Suppress Vertico's next display presentation when its content was spoken.

The next `vertico--exhibit' still updates Emacsvox's candidate bookkeeping."
  (when (emacsvox-vertico--owns-minibuffer-content-p)
    (setq-local emacsvox-vertico--suppress-next-exhibit-p t)))

;;; 
(declare-function vertico--candidate "vertico.el" (&optional hl))
(declare-function 'vertico--match-p "vertico.el" (input))

(declare-function emacsvox--buffer-name-prompt-p "emacsvox-advice-input")
(declare-function emacsvox--protect-buffer-name "emacsvox-advice-input")
(declare-function emacsvox-advice-completion--protect-buffer-input "emacsvox-advice-completion")
(declare-function emacsvox--protect-yanked-range "emacsvox-advice-editing")
(declare-function emacsvox--remember-minibuffer-choice "emacsvox-advice-input")
(declare-function emacsvox--prepare-minibuffer-default "emacsvox-advice-input")
(declare-function emacsvox--prompt-default-copies "emacsvox-advice-input")
(declare-function emacsvox--protect-default-copies "emacsvox-advice-input")
(declare-function emacsvox--protect-default-choice "emacsvox-advice-input")

(declare-function emacsvox--completion-field-mask "emacsvox-advice-input")

(defun emacsvox-vertico--field-mask ()
  "Check the editable input before Vertico replaces it or drops its properties."
  (when (fboundp 'emacsvox--completion-field-mask)
    (emacsvox--completion-field-mask (point-max))))

(defun emacsvox-vertico--protect-choice (choice)
  "Preserve input, default and title masks on a speech copy of CHOICE."
  (when (and (minibufferp) (fboundp 'emacsvox--buffer-name-prompt-p))
    (let ((mask (emacsvox-vertico--field-mask))
          (default (or (car-safe minibuffer-default) minibuffer-default)))
      (when (emacsvox--buffer-name-prompt-p)
        (setq choice (emacsvox--protect-buffer-name choice)))
      (cond
       (mask (setq choice (propertize choice 'emacsvox-aural--password-source mask)))
       ((and (equal choice default) (not (string-empty-p choice)))
        (setq choice (copy-sequence choice))
        (emacsvox--protect-default-copies
         (emacsvox--protect-default-choice default)
         (emacsvox--prompt-default-copies default) choice)))))
  choice)

;;;  Semantic aural presentation:

(defun emacsvox-vertico-candidate-facts (&optional event unselected-p)
  "Return facts for the current candidate.

EVENT defaults to `focus-entered'.  For compatibility, t means `accepted'.
When UNSELECTED-P is non-nil, describe raw completion input instead of the
currently highlighted candidate."
  (append
   (list
    :role 'candidate
    :events
    (list
     (cond
      ((eq event t) 'accepted)
      (event event)
      (t 'focus-entered)))
    :completion-index (if unselected-p -1 vertico--index))
   (when (and (not unselected-p) (>= vertico--index 0))
     '(:states (selected)))))

(defun emacsvox-vertico--submit-candidate-feedback (facts icon text)
  "Submit candidate TEXT with FACTS and optional leading ICON."
  (let ((arguments
         (list
          :facts facts
          :module 'vertico
          :occasion
          (if (memq 'focus-entered (plist-get facts :events))
              'navigation
            'state-change)
          :compatibility-actions
          (when icon
            (list (emacsvox-aural-compatibility-icon icon))))))
    (if (and (stringp text) (not (string-empty-p text)))
        (apply #'emacsvox-aural-submit text arguments)
      (apply #'emacsvox-aural-submit-actions arguments))))

(defun emacsvox-vertico--no-match (occasion &optional explanation)
  "Report an empty result or Vertico's EXPLANATION for OCCASION."
  (emacsvox-aural-submit
   (or explanation "No match") :module 'vertico :occasion occasion
   :facts (emacsvox-vertico-candidate-facts 'operation-failed t)
   :delivery-policy (unless tts-stop-immediately 'ordered)
   :interruption-policy (if tts-stop-immediately 'lane 'none)))

(defun emacsvox-vertico--inserted-content (before at-end)
  "Read the result of replacing BEFORE, shortening only an extension AT-END."
  (let ((after (minibuffer-contents-no-properties)))
    (unless (equal before after)
      (let ((start (minibuffer-prompt-end)))
        (when (and at-end (string-prefix-p before after))
          (cl-incf start (length before)))
        (emacsvox-aural-source-substring start (point-max))))))

(defun emacsvox-vertico--spell (word)
  "Spell WORD, keeping each letter's voice and recording mark on its name."
  (mapconcat
   (lambda (run)
     (pcase-let ((`(,start ,end ,properties) run))
       (let ((text (mapconcat #'tts-char-to-speech (substring word start end) " ")))
         (add-text-properties 0 (length text) properties text)
         text)))
   (or (object-intervals word) (list (list 0 (length word) nil))) " "))

(defun emacsvox-vertico--candidate-speech (candidate)
  "Return CANDIDATE with its quick key and spelling for Flyspell suggestions."
  (save-match-data
    (if (and (>= vertico--index 0)
             (eq (completion-metadata-get vertico--metadata 'category) 'flyspell)
             (or
              ;; Some profiles move the quick key to the end.  Flyspell
              ;; marks the key with a face, even when the word starts in digits.
              (and (not (memq 'minibuffer-prompt
                              (ensure-list (get-text-property 0 'face candidate))))
                   (string-match (rx bos (group (+ not-newline)) " " (group (+ digit)) eos)
                                 candidate))
              (string-match (rx bos (group-n 2 (+ digit)) " " (group-n 1 (+ not-newline)) eos)
                            candidate)))
        (let* ((word (match-string 1 candidate))
               (key (match-string 2 candidate))
               (spoken (emacsvox-aural--feedback-copy word t)))
          (concat spoken " " key
                  (when (equal word spoken)
                    (concat " " (emacsvox-vertico--spell spoken)))))
      candidate)))

(defun emacsvox-vertico--initial-choice (candidate)
  "Read CANDIDATE once, distinguishing editable input from a separate default."
  (when (and candidate (not (string-empty-p candidate)))
    (let ((default (or (car-safe minibuffer-default) minibuffer-default)))
      (cond
       ((not (and (minibufferp) (stringp default)
                  (fboundp 'emacsvox--prepare-minibuffer-default)))
        candidate)
       ;; The prompt can already contain this value in a custom format.
       ((and (equal candidate default)
             (cl-some (lambda (pos) (< pos (minibuffer-prompt-end)))
                      (emacsvox--prompt-default-copies default)))
        nil)
       ((and (equal candidate (minibuffer-contents-no-properties))
             (not (emacsvox-vertico--field-mask))
             (setq default (emacsvox--prepare-minibuffer-default))
             (not (string-blank-p (emacsvox-aural--feedback-copy default))))
        (concat candidate ", default " default))
       (t candidate)))))

(defun emacsvox-vertico--initial-candidate-content (candidate)
  "Return one utterance containing the minibuffer prompt and CANDIDATE."
  (let* ((raw-prompt (if (minibufferp)
                         (emacsvox-aural-source-substring (point-min) (minibuffer-prompt-end))
                       (minibuffer-prompt)))
         (prompt (and raw-prompt (string-trim raw-prompt)))
         (suggestion-count
          (and (boundp 'emacsvox-flyspell--suggestion-count)
               (numberp emacsvox-flyspell--suggestion-count)
               emacsvox-flyspell--suggestion-count)))
    (mapconcat
     #'identity
     (delq
      nil
      (list
       (and prompt (not (string-empty-p prompt)) prompt)
       (when suggestion-count
         (format "%d suggestion%s"
                 suggestion-count
                 (if (= suggestion-count 1) "" "s")))
       (emacsvox-vertico--initial-choice candidate)))
     " ")))

(defun emacsvox-vertico--interactive-exit-p ()
  "Return non-nil for either interactive Vertico exit command."
  (or (ems-interactive-p 'vertico-exit)
      (ems-interactive-p 'vertico-exit-input)))

(defvar emacsvox-vertico--exit-request nil
  "Minibuffer and raw input flag for one interactive Vertico exit.")

;;;  Advice interactive commands

(defun emacsvox--advice-vertico-insert-around (orig-fun &rest args)
  "Call ORIG-FUN once and present the updated completion input."
  ;; Character navigation can read the prompt.  When input is empty,
  ;; `delete-minibuffer-contents' leaves point there; Vertico's insertion would
  ;; then target read-only prompt text instead of the editable input.
  (when (and (minibufferp) (< (point) (minibuffer-prompt-end)))
    (goto-char (minibuffer-prompt-end)))
  (let* ((interactive-p (ems-interactive-p 'vertico-insert))
         (before (and interactive-p (minibuffer-contents-no-properties)))
         (at-end (= (point) (point-max)))
         (mask (emacsvox-vertico--field-mask))
         (tick (buffer-chars-modified-tick))
         result)
    (setq result (apply orig-fun args))
    ;; Vertico also inserts the candidate during an ordinary exit.
    (when (and (minibufferp) (/= tick (buffer-chars-modified-tick)))
      (when mask
        (emacsvox--protect-yanked-range (minibuffer-prompt-end) (point-max) mask))
      (when (fboundp 'emacsvox--prepare-minibuffer-default)
        (emacsvox--prepare-minibuffer-default))
      (when (fboundp 'emacsvox-advice-completion--protect-buffer-input)
        (emacsvox-advice-completion--protect-buffer-input)))
    (when interactive-p
      (if (zerop vertico--total)
          (emacsvox-vertico--no-match 'state-change)
        ;; Tab inserts the first match even when the prompt had focus.
        (let ((vertico--index (max 0 vertico--index)))
          (emacsvox-vertico--submit-candidate-feedback
           (emacsvox-vertico-candidate-facts 'completion-input-updated)
           'item (emacsvox-vertico--inserted-content before at-end))))
      (setq-local emacsvox-vertico--suppress-next-exhibit-p t))
    result))

(declare-function emacsvox--plain-yank-choice "emacsvox-advice-editing")
(declare-function emacsvox--observe-copy "emacsvox-advice-editing")
(declare-function emacsvox--present-copy "emacsvox-advice-editing")

(defun emacsvox-vertico--copy-source ()
  "Get only the speech properties of the choice Vertico copies as plain text."
  (let ((choice (vertico--candidate)))
    (emacsvox--plain-yank-choice
     (if (and (< vertico--index 0) (equal choice (minibuffer-contents-no-properties)))
         (emacsvox-aural-source-substring (minibuffer-prompt-end) (point-max))
       (emacsvox-vertico--protect-choice choice)))))

(defun emacsvox-vertico--save-around (original &rest args)
  "Report the text ORIGINAL saves with ARGS, leaving region copies to Emacs."
  (if (or (not (ems-interactive-p 'vertico-save))
          (use-region-p) (not transient-mark-mode))
      (apply original args)
    (let* ((source (emacsvox-vertico--copy-source))
           (transform kill-transform-function)
           ;; Give a user filter the same plain text as Vertico.  Restore
           ;; speech marks only where the original offsets still apply.
           (kill-transform-function
            (lambda (text)
              (let* ((kill-transform-function transform)
                     (saved (if transform (funcall transform text) text)))
                (if (and interprogram-cut-function (equal source saved))
                    (let ((copy (copy-sequence saved)))
                      (pcase-dolist (`(,from ,to ,props) (object-intervals source))
                        (when props (add-text-properties from to props copy)))
                      copy)
                  saved))))
           (copy (emacsvox--observe-copy original args source 'declined)))
      (when (cdr copy)
        (emacsvox-vertico--note-minibuffer-content-presented)
        (emacsvox--present-copy 'vertico (cdr copy)))
      (car copy))))

(defvar emacsvox--minibuffer-completion-status)

(defun emacsvox--advice-vertico-exit-around (orig-fun &rest args)
  "Track the exit ORIG-FUN checks with ARGS and read any refusal once."
  (let* ((emacsvox-vertico--exit-request
          (and (emacsvox-vertico--interactive-exit-p)
               (cons (current-buffer) (car args))))
         (status (and emacsvox-vertico--exit-request (minibufferp) (list (current-buffer))))
         (emacsvox--minibuffer-completion-status
          (or status emacsvox--minibuffer-completion-status)))
    (prog1 (apply orig-fun args)
      (when (and emacsvox-vertico--exit-request (cdr status))
        (emacsvox-vertico--note-minibuffer-content-presented)
        (emacsvox-vertico--no-match 'state-change (cdr status))))))

(defun emacsvox-vertico--report-match (matched)
  "Record the accepted choice and return MATCHED unchanged.
The match check can prompt or run an application validator.  Only
Vertico should perform that check."
  (when (and matched (eq (car-safe emacsvox-vertico--exit-request) (current-buffer)))
    (let ((raw (cdr emacsvox-vertico--exit-request)))
      (setq emacsvox-vertico--exit-request nil)
      (let ((facts (emacsvox-vertico-candidate-facts 'accepted raw)))
        (if (fboundp 'emacsvox--remember-minibuffer-choice)
            (emacsvox--remember-minibuffer-choice 'vertico facts 'complete)
          (emacsvox-vertico--submit-candidate-feedback facts 'complete nil)))))
  matched)

(defconst emacsvox-vertico--navigation-icons
  '((vertico-next . select-object)
    (vertico-previous . select-object)
    (vertico-first . large-movement)
    (vertico-last . large-movement)
    (vertico-scroll-up . scroll)
    (vertico-scroll-down . scroll)
    (vertico-next-group . large-movement)
    (vertico-previous-group . large-movement))
  "Cues folded into native Vertico candidate transactions.")

(defun emacsvox-vertico--interactive-navigation-icon ()
  "Consume and return the cue for an interactive Vertico navigation command."
  (catch 'icon
    (dolist (entry emacsvox-vertico--navigation-icons)
      (when (ems-interactive-p (car entry))
        (throw 'icon (cdr entry))))))

(defvar-local emacsvox-vertico--pending-navigation-icon nil
  "Cue for the next display after an interactive Vertico movement.")

(defun emacsvox-vertico--remember-navigation (&rest _)
  "Remember a deliberate movement until Vertico displays its result.
The interactive command marker expires before `post-command-hook' runs."
  (when-let* ((icon (emacsvox-vertico--interactive-navigation-icon)))
    (setq-local emacsvox-vertico--pending-navigation-icon icon)))

(defun emacsvox--advice-vertico--exhibit-around (original &rest args)
  "Compare the input Vertico actually displayed before and after ORIGINAL."
  ;; Vertico can postpone an update while further keys are pending.
  ;; Ignore point motion and avoid keeping a separate copy of the input.
  (let ((before (car-safe vertico--input)))
    (prog1 (apply original args)
      (emacsvox-vertico--present-display
       (and (stringp before) (stringp (car-safe vertico--input))
            (not (equal before (car vertico--input))))))))

(defun emacsvox-vertico--present-display (&optional input-changed)
  "Present the selection after redisplay.
INPUT-CHANGED excludes point motion."
  (let* ((initial-p (null emacsvox-vertico--prev-index))
         (navigation-icon
          (or emacsvox-vertico--pending-navigation-icon
              (emacsvox-vertico--interactive-navigation-icon)))
         (no-match-p (and navigation-icon (zerop vertico--total)))
         (new-cand
          (substring
           (emacsvox-vertico--protect-choice (vertico--candidate))
           (if (>= vertico--index 0)
               (if (stringp vertico--base)
                   (length vertico--base)
                 vertico--base)
             0)))
         (single-match-p (= vertico--total 1))
         (changed-p (not (equal emacsvox-vertico--prev-candidate new-cand)))
         (selected-only-p (and single-match-p (>= vertico--index 0)))
         (repeat-p
          (and emacsvox-vertico-repeat-sole-match input-changed
               selected-only-p emacsvox-vertico--prev-single-match-p
               (not changed-p)))
         (present-text-p
          (or changed-p repeat-p
              (and selected-only-p
                   (or navigation-icon
                       (not emacsvox-vertico--prev-single-match-p)))))
         (suppress-p emacsvox-vertico--suppress-next-exhibit-p)
         (content
          (cond
           (initial-p
            (emacsvox-vertico--initial-candidate-content
             (emacsvox-vertico--candidate-speech new-cand)))
           (present-text-p (emacsvox-vertico--candidate-speech new-cand))))
         (icon
          (or navigation-icon
              (when (and (not repeat-p)
                         (or (equal vertico--index emacsvox-vertico--prev-index)
                             (and (not (equal vertico--index -1))
                                  (equal emacsvox-vertico--prev-index -1))))
                'select-object))))
    (setq-local emacsvox-vertico--suppress-next-exhibit-p nil
                emacsvox-vertico--pending-navigation-icon nil)
    (unless suppress-p
      (cond
       (no-match-p (emacsvox-vertico--no-match 'navigation))
       ((or initial-p navigation-icon (and present-text-p (>= vertico--index 0)))
        (emacsvox-vertico--submit-candidate-feedback
         (emacsvox-vertico-candidate-facts) icon content))))
    (setq-local emacsvox-vertico--prev-candidate new-cand
                emacsvox-vertico--prev-index vertico--index
                emacsvox-vertico--prev-single-match-p single-match-p)))

(defconst emacsvox-vertico--advice
  (append
   '((vertico-insert :around emacsvox--advice-vertico-insert-around)
     (vertico-exit :around emacsvox--advice-vertico-exit-around)
     (vertico-save :around emacsvox-vertico--save-around)
     (vertico--match-p :filter-return emacsvox-vertico--report-match)
     (vertico--exhibit :around emacsvox--advice-vertico--exhibit-around))
   (mapcar (lambda (entry)
             (list (car entry) :after 'emacsvox-vertico--remember-navigation))
           emacsvox-vertico--navigation-icons))
  "Current Vertico targets and their native advice functions.")

(defun emacsvox-vertico--install-advice ()
  "Install native advice after Vertico loads."
  (dolist (entry emacsvox-vertico--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target where function '((name . emacsvox)))))))

(with-eval-after-load 'vertico
  (emacsvox-vertico--install-advice))

(provide 'emacsvox-vertico)

;;; emacsvox-vertico.el ends here

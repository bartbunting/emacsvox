;;; emacsvox-flyspell.el --- Speech enable flyspell -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, Ispell, Spoken Output, fly spell checking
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

;; This module speech enables flyspell.
;; It loads flyspell-correct if available and uses its native completion
;; interface by default, allowing the active completion frontend (such as
;; Vertico) to present corrections.  Three alternate styles remain available:
;; @itemize @bullet
;; @item ido: IDO-like completion with C-s and C-r moving through choices.
;; @item popup:Use  up and down arrows to move through  corrections.
;; @item helm: A helm interface for picking amongst  corrections.
;; @end itemize
;; See documentation for package flyspell-correct for additional
;; details.
;;
;; Use Customization emacsvox-flyspell-correct to choose native completion or
;; an explicit IDO, Popup, or Helm interface.

;;; Code:

;;;  Requires

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-input-protection)
(require 'flyspell)

;;;  define personalities

(defgroup emacsvox-flyspell nil
  "Emacsvox support for on the
fly spell checking."
  :group 'emacsvox
  :group 'flyspell
  :prefix "emacsvox-flyspell-")

(voice-setup-add-map
 '((flyspell-incorrect voice-bolden)
   (flyspell-duplicate voice-monotone-extra)
   (flyspell-correct-highlight-face voice-animate)))

(defcustom emacsvox-flyspell-use-voice t
  "Use the mapped spelling voice when reading flagged words.
This changes reading feedback, not Flyspell highlighting or checking."
  :type 'boolean :group 'emacsvox-flyspell)

(defcustom emacsvox-flyspell-use-tone nil
  "Play a tone at flagged words and when editing detects a spelling error."
  :type 'boolean :group 'emacsvox-flyspell)

(defcustom emacsvox-flyspell-use-earcon t
  "Play the help earcon at flagged words and newly checked spelling errors."
  :type 'boolean :group 'emacsvox-flyspell)

(defcustom emacsvox-flyspell-tone-pitch 880
  "Pitch of the spelling tone in hertz."
  :type '(number :tag "Hertz") :group 'emacsvox-flyspell)

(defcustom emacsvox-flyspell-tone-duration 40
  "Duration of the spelling tone in milliseconds."
  :type '(number :tag "Milliseconds") :group 'emacsvox-flyspell)

(defcustom emacsvox-flyspell-tone-timing 'overlay
  "When to play spelling tones during reading.
`insert' finishes each tone before its flagged word, adding a pause.
`overlay' plays alongside the word without inserting a pause for the tone.
This global setting does not change voice or earcon feedback.  Editing
feedback and tone-only previews have no accompanying speech to overlap."
  :type '(choice (const :tag "Before speech" insert)
                 (const :tag "Alongside speech" overlay))
  :group 'emacsvox-flyspell)

(defcustom emacsvox-flyspell-tone-volume 100
  "Spelling tone volume as a percentage from 0 to 100.
Zero silences the tone; 100 preserves its original level.  The shared
`tts-main-tone-volume' still scales the result.  Values below 100 require
a worker with richer-tone support; older workers omit that tone while
retaining speech and earcons.  Preview reports missing support."
  :type 'integer :group 'emacsvox-flyspell
  :set (lambda (symbol value)
         (unless (and (integerp value) (<= 0 value 100))
           (user-error "Spelling tone volume must be an integer from 0 to 100"))
         (set-default symbol value)))

(defcustom emacsvox-flyspell-tone-shape '(:waveform sine)
  "Waveform and optional ADSR envelope of the spelling tone.
Waveform is sine, triangle, square, pulse or sawtooth. Pulse requires
:pulse-width from 0.05 to 0.95. Omit the envelope for Classic fades.
ADSR contains :attack-ms, :decay-ms, :sustain-level and :release-ms.
Times are integer milliseconds from 0 to 60000; sustain is from 0 to 1.
Optional :end-frequency-hz makes a linear pitch sweep; :envelope-curve selects
linear or exponential ADSR. These extensions need extended-tone support.
Total duration stays fixed: oversized stages are shortened proportionally.
Non-Classic shapes require richer-tone support.  Older workers omit the tone;
explicit previews report missing support.  Speech and earcons remain usable."
  :type 'sexp :group 'emacsvox-flyspell
  :set (lambda (symbol value)
         (set-default symbol (emacsvox-aural--validate-tone-shape value))))

(defvar-local emacsvox-flyspell--read-errors nil
  "Flagged source ranges captured for reading during this command.")

(defun emacsvox-flyspell--clear-read-errors ()
  "Begin a new command's spelling feedback ownership."
  (setq emacsvox-flyspell--read-errors nil))

(add-hook 'pre-command-hook #'emacsvox-flyspell--clear-read-errors)

(defun emacsvox-flyspell--facts ()
  "Return the selected nonverbal spelling feedback as semantic facts."
  (list :events '(spelling-error-located)
        :spelling-tone emacsvox-flyspell-use-tone
        :spelling-earcon emacsvox-flyspell-use-earcon
        :spelling-tone-pitch emacsvox-flyspell-tone-pitch
        :spelling-tone-duration emacsvox-flyspell-tone-duration
        :spelling-tone-timing emacsvox-flyspell-tone-timing
        :spelling-tone-shape (copy-tree emacsvox-flyspell-tone-shape)
        :spelling-tone-volume (/ emacsvox-flyspell-tone-volume 100.0)))

(defun emacsvox-flyspell--capture (original start end &optional buffer)
  "Capture spelling spans with ORIGINAL from START to END in BUFFER.
Only the returned speech string is annotated; source text is unchanged."
  (let ((text (funcall original start end buffer)))
    (with-current-buffer (or buffer (current-buffer))
      (when (bound-and-true-p flyspell-mode)
        (dolist (overlay (overlays-in start end))
          (when (flyspell-overlay-p overlay)
            (let ((beg (max start (overlay-start overlay)))
                  (stop (min end (overlay-end overlay))))
              (when (< beg stop)
                (cl-pushnew (cons (overlay-start overlay) (overlay-end overlay))
                            emacsvox-flyspell--read-errors :test #'equal)
                (put-text-property
                 (- beg start) (- stop start) 'emacsvox-flyspell-word
                 (list (overlay-start overlay) (overlay-end overlay)) text)))))))
    text))

(advice-add 'emacsvox-aural-source-substring :around #'emacsvox-flyspell--capture)

(defun emacsvox-flyspell--word-voice (text start end)
  "Apply the current spelling settings to the speech copy TEXT from START to END."
  (let* ((faces (get-text-property start emacsvox-aural-source-faces-property text))
         (others (cl-remove-if
                  (lambda (record)
                    (and (eq (plist-get record :source) 'overlay)
                         (memq (plist-get record :face)
                               '(flyspell-incorrect flyspell-duplicate))))
                  faces))
         (mirror (get-text-property start 'emacsvox--overlay-personality text))
         (mirrored (and (consp mirror)
                        (equal (car mirror) (get-text-property start 'personality text)))))
    ;; The mirrored voice can predate the current mapping.  Resolve the
    ;; live faces in the speech copy, leaving later explicit voices intact.
    (when mirrored
      (remove-list-of-text-properties
       start end '(personality emacsvox--overlay-personality) text))
    (let ((highlight (emacsvox-aural--string-style text start faces)))
      (when mirrored (put-text-property start end 'personality (cdr mirror) text))
      (unless emacsvox-flyspell-use-voice
        (put-text-property start end emacsvox-aural-source-faces-property others text))
      (cond
       ((or (emacsvox-aural-voice-inaudible-p highlight)
            (emacsvox-aural-voice-inaudible-p
             (emacsvox-aural--string-style text start others)))
        (put-text-property start end 'personality 'inaudible text))
       ((and mirrored emacsvox-flyspell-use-voice)
        (remove-list-of-text-properties start end '(personality) text))))))

(defun emacsvox-flyspell--style-word (text start end)
  "Resolve the spelling voice across all runs in TEXT from START to END."
  (while (< start end)
    (let ((next (next-property-change start text end)))
      (emacsvox-flyspell--word-voice text start next)
      (setq start next))))

(defun emacsvox-flyspell--annotate (text)
  "Add word-positioned spelling cues to a copy of captured TEXT.
Voice feedback remains independent of the selected tone and earcon."
  (let ((result (copy-sequence text)) (position 0))
    (while (< position (length result))
      (let ((end (next-single-property-change
                  position 'emacsvox-flyspell-word result (length result))))
        (when (get-text-property position 'emacsvox-flyspell-word result)
          (let ((entries (copy-tree (get-text-property
                                    position emacsvox-aural-positioned-facts-property result)))
                (facts (emacsvox-flyspell--facts)))
            (unless (member facts entries)
              (put-text-property position (1+ position)
                                 emacsvox-aural-positioned-facts-property
                                 (append entries (list facts)) result)))
          (emacsvox-flyspell--style-word result position end))
        (setq position end)))
    result))

(add-hook 'emacsvox-aural-source-annotation-functions #'emacsvox-flyspell--annotate)

;;;  advice

(defvar emacsvox-flyspell--reported-errors nil
  "Errors already announced during the current automatic checking pass.")

(defvar emacsvox-flyspell--checking-unchanged-text nil
  "Non-nil during an automatic check with no pending text edits.")

(defvar emacsvox-flyspell--navigating nil
  "Non-nil when a movement triggered the automatic spelling check.")

(defvar-local emacsvox-flyspell--sent-changes nil
  "Pending Flyspell change records created by successful message sends.")

(defun emacsvox-flyspell--mail-send (original &rest arguments)
  "Call ORIGINAL with ARGUMENTS and mark send edits for quiet checking."
  (let ((draft (current-buffer))
        (before flyspell-changes))
    (when-let* ((sent (apply original arguments)))
      (when (buffer-live-p draft)
        (with-current-buffer draft
          ;; Flyspell pushes a distinct range for each change.  A later edit
          ;; at the same position gets a new range and can still be heard.
          (let ((changes flyspell-changes))
            (while (and changes (not (eq changes before)))
              (unless emacsvox-flyspell--sent-changes
                (setq emacsvox-flyspell--sent-changes
                      (make-hash-table :test #'eq :weakness 'key)))
              (puthash (pop changes) t emacsvox-flyspell--sent-changes)))))
      sent)))

(with-eval-after-load 'message
  (advice-add 'message-send :around #'emacsvox-flyspell--mail-send))

(defun emacsvox-flyspell--cue-enabled-p ()
  "Return non-nil when a spelling check can use a tone or an earcon."
  (or emacsvox-flyspell-use-tone
      (and emacsvox-use-icons emacsvox-flyspell-use-earcon)))

(defun emacsvox-flyspell--automatic-check (original &rest arguments)
  "Run ORIGINAL with ARGUMENTS and cue automatic spelling checks.
Check and highlight mail setup and send edits quietly.
Announce each misspelling at most once during an ordinary editing pass."
  (let* ((checking-draft (and (derived-mode-p 'message-mode)
                              (not (eq flyspell-pre-buffer (current-buffer)))))
         (emacsvox-use-icons (and emacsvox-use-icons (not checking-draft)))
         (emacsvox-flyspell-use-tone (and emacsvox-flyspell-use-tone (not checking-draft)))
         (emacsvox-flyspell--reported-errors (make-hash-table :test #'equal))
         (emacsvox-flyspell--checking-unchanged-text (null flyspell-changes))
         (start
          (and emacsvox-flyspell--checking-unchanged-text
               (eq flyspell-pre-buffer (current-buffer))
               (integer-or-marker-p flyspell-pre-point)
               flyspell-pre-point))
         ;; Check before Flyspell visits each word in turn.
         (emacsvox-flyspell--navigating (and start (/= start (point))))
         (character-navigation
          (and start (memq this-command '(forward-char backward-char left-char right-char))))
         (result
          (let ((emacsvox-use-icons (and emacsvox-use-icons (not character-navigation)))
                (emacsvox-flyspell-use-tone
                 (and emacsvox-flyspell-use-tone (not character-navigation))))
            (apply original arguments))))
    ;; Flyspell may check the preceding word while point is on a space.
    ;; Character feedback instead belongs to entry into the destination word.
    (when (and character-navigation (emacsvox-flyspell--cue-enabled-p))
      (when-let* ((overlay
                   (cl-find-if
                    (lambda (candidate)
                      (and (flyspell-overlay-p candidate)
                           (memq (overlay-get candidate 'face)
                                 '(flyspell-incorrect flyspell-duplicate))
                           (not (and (<= (overlay-start candidate) flyspell-pre-point)
                                     (< flyspell-pre-point (overlay-end candidate))))))
                    (overlays-at (point)))))
        (let ((emacsvox-flyspell--checking-unchanged-text nil))
          (emacsvox-flyspell--incorrect
           (overlay-start overlay) (overlay-end overlay) nil))))
    (when (and emacsvox-flyspell--sent-changes (null flyspell-changes))
      (setq emacsvox-flyspell--sent-changes nil))
    result))

(advice-add 'flyspell-post-command-hook :around
            #'emacsvox-flyspell--automatic-check)
(advice-add 'flyspell-check-changes :around
            #'emacsvox-flyspell--automatic-check)

(defun emacsvox--advice-flyspell-buffer-around (orig-fun &rest args)
  "Run the scan without individual spelling cues."
  (let ((emacsvox-use-icons nil) (emacsvox-flyspell-use-tone nil))
    (apply orig-fun args)))

(advice-add 'flyspell-buffer :around
            #'emacsvox--advice-flyspell-buffer-around)

(defun emacsvox--advice-flyspell-region-around (orig-fun &rest args)
  "Run the scan without individual spelling cues."
  (let ((emacsvox-use-icons nil) (emacsvox-flyspell-use-tone nil))
    (apply orig-fun args)))

(advice-add 'flyspell-region :around
            #'emacsvox--advice-flyspell-region-around)

(declare-function emacsvox--correction-voice "emacsvox-advice-editing")
(declare-function emacsvox--apply-correction-voice "emacsvox-advice-editing")
(declare-function emacsvox--refresh-overlay-secrets "emacsvox-advice" (start end &optional released))

(defun emacsvox-flyspell--muted-p (position)
  "Check both the correction highlight and the original voice at POSITION."
  (when (emacsvox-aural-voice-lock-enabled-p)
    (let* ((current (get-text-property position 'personality))
           (mirror (get-text-property position 'emacsvox--overlay-personality))
           (original (if (and (consp mirror) (equal (car mirror) current))
                         (cdr mirror) current)))
      (or (emacsvox-aural-voice-inaudible-p (tts-get-style position))
          (emacsvox-aural-voice-inaudible-p
           (emacsvox-aural-filter-compatibility-voice
            (or original
                (tts-get-voice-for-face
                 (or (get-text-property position 'face)
                     (get-text-property position 'font-lock-face))))))))))

(defun emacsvox-flyspell--word-protection (start end)
  "Keep recording protection and muting separate across a correction."
  (cons (emacsvox-aural--word-protection start end)
        (cl-loop for position = start then (next-char-property-change position end)
                 while (< position end)
                 thereis (emacsvox-flyspell--muted-p position))))

(defun emacsvox-flyspell--replacement (start end protection)
  "Return the spoken replacement from START to END, respecting PROTECTION."
  (when (car protection)
    ;; A correction can change every letter of a marked word.
    (emacsvox--protect-yanked-range start end (car protection) t))
  (if (or (cdr protection) (emacsvox--insertion-invisible-p start end))
      'muted
    (emacsvox-aural-source-substring start end)))

(defun emacsvox-flyspell--original-word (range)
  "Read the original spelling in RANGE after Flyspell highlights it again."
  (let* ((word (emacsvox-aural-source-substring (car range) (cdr range)))
         (end (length word)))
    ;; This whole result carries the cue.  Keep the spelling voice
    ;; without also adding a second cue at the first letter.
    (remove-list-of-text-properties 0 end '(emacsvox-flyspell-word) word)
    (emacsvox-flyspell--style-word word 0 end)
    word))

(defun emacsvox-flyspell--present-correction (outcome text)
  "Present OUTCOME and TEXT once, leaving the suggestions available on screen."
  (let* ((facts (pcase outcome
                  ('original (emacsvox-flyspell--facts))
                  ((or 'no-word 'no-suggestions) '(:events (operation-failed)))
                  (_ '(:events (operation-completed)))))
         (options
          (list :module 'flyspell :occasion 'state-change
                :facts (append (list :spelling-result outcome) facts)
                :lane 'main :delivery-policy 'replaceable
                :replacement-key 'speaker :interruption-policy 'lane
                :compatibility-actions
                (when (eq outcome 'corrected)
                  (list (emacsvox-aural-compatibility-icon 'select-object 'after))))))
    (if (eq text 'muted)
        (apply #'emacsvox-aural-submit-actions options)
      (apply #'emacsvox-aural-submit text options))))

(defvar emacsvox--private-completion-source)

(defun emacsvox-flyspell--check-target (word start end)
  "Stop if WORD at START and END has changed since the spelling lookup."
  (unless (and (<= (point-min) start end (point-max))
               (string= word (buffer-substring-no-properties start end))
               (equal (list word start end)
                      (save-match-data
                        (save-excursion
                          (goto-char start)
                          (flyspell-get-word)))))
    (user-error "Spelling correction cancelled because the word changed or moved")))

(defun emacsvox-flyspell--guard-corrections (original arguments automatic)
  "Protect each replacement by ORIGINAL with ARGUMENTS separately.
For the chooser, begin after accepting a suggestion.  An AUTOMATIC
correction removes the spelling highlight just before deletion."
  (let* ((source (current-buffer))
         (insert-word flyspell-insert-function)
         (unhighlight (symbol-function 'flyspell-unhighlight-at))
         (correct (symbol-function 'flyspell-do-correct))
         (cycling (and automatic (eq (point) flyspell-auto-correct-pos)
                       (memq last-command '(flyspell-auto-correct-word
                                            flyspell-auto-correct-previous-word))
                       (consp flyspell-auto-correct-region)
                       (car flyspell-auto-correct-ring)))
         group overlays origin)
    (cl-labels
        ((begin (word start end)
           (emacsvox-flyspell--check-target word start end)
           (setq origin (point)
                 overlays
                 (cl-loop for ov in (overlays-in start end)
                          when (or (flyspell-overlay-p ov) (overlay-get ov 'secret)
                                   (overlay-get ov 'personality) (overlay-get ov 'invisible))
                          collect (list ov (overlay-start ov) (overlay-end ov)
                                        (alist-get ov (bound-and-true-p emacsvox--secret-overlays))))
                 group (prepare-change-group))
           (activate-change-group group))
         (run ()
           (let ((flyspell-insert-function
                  (lambda (word)
                    (let ((size (buffer-size source)))
                      (prog1 (funcall insert-word word)
                        (when (and group (eq source (current-buffer)))
                          (unless (> (buffer-size) size)
                            (user-error "Spelling correction cancelled because no text was inserted"))
                          (accept-change-group group)
                          (setq group nil)))))))
             (apply original arguments))))
      (unwind-protect
          (if automatic
              (cl-letf (((symbol-function 'flyspell-unhighlight-at)
                         (lambda (position)
                           (when (and automatic (eq source (current-buffer))
                                      (eq position (car-safe flyspell-auto-correct-region)))
                             (let ((word (or cycling flyspell-auto-correct-word)))
                               (begin word position (+ position (length word))))
                             (setq automatic nil))
                           (funcall unhighlight position))))
                (run))
            (cl-letf (((symbol-function 'flyspell-do-correct)
                       (lambda (choice suggestions word cursor start end saved)
                         (when (and (eq source (current-buffer)) (stringp choice)
                                    (not (equal choice (car suggestions))))
                           (begin word start end))
                         (funcall correct choice suggestions word cursor start end saved))))
              (run)))
        (when (and group (buffer-live-p source))
          (with-current-buffer source
            (cancel-change-group group)
            (goto-char origin)
            (setq flyspell-auto-correct-region nil)
            (pcase-dolist (`(,ov ,start ,end ,token) overlays)
              (unless (and (equal start (overlay-start ov)) (equal end (overlay-end ov)))
                (move-overlay ov start end)
                (when token (emacsvox--refresh-overlay-secrets start end token))))))))))

(defun emacsvox-flyspell--track-replacements (original arguments report &optional automatic)
  "Call ORIGINAL with ARGUMENTS and REPORT the text each correction inserts.
Pass REPORT the spoken replacement and its source protection.  During an
AUTOMATIC correction, mark Flyspell's printed suggestions for redaction."
  (let* ((source (current-buffer))
         (insert-word flyspell-insert-function)
         removed-at protection voice
         (emacsvox--private-completion-source
          (bound-and-true-p emacsvox--private-completion-source))
         (before-change-functions
          (cons (lambda (start end)
                  (when (and (eq source (current-buffer)) (< start end)
                             (or (not automatic)
                                 (eq start (car-safe flyspell-auto-correct-region))))
                    (setq removed-at start
                          voice (emacsvox--correction-voice start end)
                          protection (emacsvox-flyspell--word-protection start end))
                    (when (and automatic (car protection))
                      (setq emacsvox--private-completion-source source))))
                before-change-functions))
         (flyspell-insert-function
          (lambda (word)
            (let ((start (point)))
              (prog1 (funcall insert-word word)
                (when (and (eq source (current-buffer)) (< start (point)))
                  (when (eq start removed-at)
                    (emacsvox--apply-correction-voice start (point) voice))
                  (let ((guard (and (eq removed-at start) protection)))
                    (funcall report (emacsvox-flyspell--replacement start (point) guard) guard))
                  (setq removed-at nil protection nil voice nil)))))))
    (if (eq automatic 'background)
        (apply original arguments)
      (emacsvox-flyspell--guard-corrections original arguments automatic))))

(defvar emacsvox--message-presenter)
(defvar emacsvox-speak-messages)

(defun emacsvox--advice-flyspell-auto-correct-word-around
    (orig-fun &rest args)
  "Read the replacement from this call to ORIG-FUN with ARGS.
Leave point where Flyspell put it so the next command can cycle."
  ;; Keep the previous-word command's spoken suggestions when enabled.
  ;; Otherwise confirm the inserted word as for a direct correction.
  (if (not (or (ems-interactive-p 'flyspell-auto-correct-word)
               (and (not (bound-and-true-p emacsvox-speak-messages))
                    (ems-interactive-p 'flyspell-auto-correct-previous-word))))
      (let ((emacsvox-speak-messages (bound-and-true-p emacsvox-speak-messages)))
        (emacsvox-flyspell--track-replacements
         orig-fun args
         (lambda (_text guard)
           (when (cdr guard) (setq emacsvox-speak-messages nil)))
         (if (eq ems--interactive-fn-name 'flyspell-auto-correct-previous-word)
             t 'background)))
    ;; An unchanged buffer alone cannot tell a correct word from one
    ;; with no suggestions.  Observe Flyspell's own lookup and answer.
    (let ((source (current-buffer))
          (lookup (symbol-function 'flyspell-get-word))
          (parse (symbol-function 'ispell-parse-output))
          (emacsvox-speak-messages nil)
          outcome replacement original-range)
      (prog1
          (cl-letf (((symbol-function 'flyspell-get-word)
                     (lambda (&rest arguments)
                       (let ((word (apply lookup arguments)))
                         (when (and (eq (current-buffer) source) (null outcome))
                           (setq outcome (if word 'checking 'no-word)))
                         word)))
                    ((symbol-function 'ispell-parse-output)
                     (lambda (&rest arguments)
                       (let ((answer (apply parse arguments)))
                         (when (and (eq (current-buffer) source) (eq outcome 'checking))
                           (setq outcome
                                 (cond ((or (eq answer t) (stringp answer)) 'already-correct)
                                       ((and (consp answer) (null (nth 2 answer)))
                                        'no-suggestions)
                                       (t 'checked))))
                         answer))))
            (emacsvox-flyspell--track-replacements
             orig-fun args
             (lambda (text _guard)
               (setq replacement text)
               ;; Flyspell checks the inserted word before it returns.
               ;; Keep that check from flushing the previous suggestion.
               (when (and (consp flyspell-auto-correct-region)
                          (equal (car flyspell-auto-correct-ring) flyspell-auto-correct-word))
                 (setq original-range (cons (car flyspell-auto-correct-region) (point)))
                 (push original-range emacsvox-flyspell--read-errors)))
             t))
        (cond
         (original-range
          (emacsvox-flyspell--present-correction
           'original (if (eq replacement 'muted) replacement
                       (emacsvox-flyspell--original-word original-range))))
         (replacement (emacsvox-flyspell--present-correction 'corrected replacement))
         (t
          (when-let* ((label (pcase outcome
                               ('already-correct "Already correct")
                               ('no-suggestions "No suggestions")
                               ('no-word "No word"))))
            (emacsvox-flyspell--present-correction outcome label))))))))

(advice-add 'flyspell-auto-correct-word :around
            #'emacsvox--advice-flyspell-auto-correct-word-around)

(defun emacsvox-flyspell--incorrect (start end _possible)
  "Cue a spelling error or repeated word from START to END.
Leave Flyspell's highlighting intact."
  (when (and (emacsvox-flyspell--cue-enabled-p)
             ;; Both automatic checkers leave the current change at the head
             ;; of the queue while checking its word.
             (not (and emacsvox-flyspell--reported-errors
                       emacsvox-flyspell--sent-changes
                       (gethash (car flyspell-changes)
                                emacsvox-flyspell--sent-changes)))
             ;; Navigation can recheck the word on the line just left.
             ;; Keep its highlight, but do not repeat its editing alert.
             (not (and emacsvox-flyspell--checking-unchanged-text
                       (cl-some
                        (lambda (overlay)
                          (and (flyspell-overlay-p overlay)
                               (= start (overlay-start overlay))
                               (= end (overlay-end overlay))))
                        (overlays-at start))))
             (not (cl-some (lambda (range)
                             (and (< start (cdr range)) (> end (car range))))
                           emacsvox-flyspell--read-errors)))
    (let ((key (list (current-buffer) start end
                     (buffer-substring-no-properties start end))))
      (unless (and emacsvox-flyspell--reported-errors
                   (gethash key emacsvox-flyspell--reported-errors))
        (when emacsvox-flyspell--reported-errors
          (puthash key t emacsvox-flyspell--reported-errors))
        (emacsvox-aural-submit-actions
         :facts (emacsvox-flyspell--facts) :module 'flyspell
         :occasion (cond (emacsvox-flyspell--navigating 'navigation)
                         ((eq ems--interactive-fn-name 'flyspell-word) 'inspection)
                         (t 'edit))
         ;; Append to character speech.  Replacing a pending cue can
         ;; stop the letter already playing on a legacy server.
         :lane 'main :delivery-policy 'ordered :interruption-policy 'none))))
  nil)

(add-hook 'flyspell-incorrect-hook #'emacsvox-flyspell--incorrect)

;;;  Use flyspell-correct if available:

(defvar flyspell-correct-interface)
(declare-function flyspell-correct-completing-read
                  "flyspell-correct" (candidates word))

(defvar emacsvox-flyspell--suggestion-count nil
  "Number of suggestions in the active native Flyspell correction.")

(defun emacsvox-flyspell--query-protection (word)
  "Check WORD against the original spelling, including overlay masks."
  ;; The chooser can supply a property-free word, even for marked text.
  (or (when-let* ((source (save-match-data
                            (save-excursion (ignore-errors (flyspell-get-word)))))
                  ((equal (car source) word)))
        (emacsvox-aural--word-protection (nth 1 source) (nth 2 source)))
      (when (emacsvox-aural--marked-string-p word)
        (emacsvox-aural--printed-mask word t))))

(defun emacsvox-flyspell-correct-completing-read (candidates word)
  "Correct WORD from CANDIDATES through native completion.
Publish the suggestion count dynamically so a speech-enabled completion
frontend can include it in the initial presentation."
  (let* ((emacsvox-flyspell--suggestion-count (length candidates))
         (private (emacsvox-flyspell--query-protection word))
         (default (propertize word 'emacsvox--default-value t))
         (choices (if private
                      (mapcar (lambda (text)
                                (propertize text 'emacsvox-aural--password-source private))
                              candidates)
                    candidates)))
    (when private
      (put-text-property 0 (length default) 'emacsvox-aural--password-source private default))
    ;; Keep presentation properties out of dictionary actions and edits.
    (let ((answer (flyspell-correct-completing-read choices default)))
      (cond
       ((eq answer default) word)
       ((and (consp answer) (eq (cdr answer) default)) (cons (car answer) word))
       ((and private (memq answer choices))
        (nth (cl-position answer choices :test #'eq) candidates))
       (t answer)))))

(defcustom emacsvox-flyspell-correct
  (and (locate-library "flyspell-correct") 'flyspell-correct)
  "Correction interface module to use with Flyspell.
The default `flyspell-correct' value uses standard completion and therefore
honors the active completion frontend.  Alternate IDO, Popup, and Helm modules
remain available for explicit selection."
  :type
  '(choice
    (const :tag "Native completion" flyspell-correct)
    (const :tag "IDO" flyspell-correct-ido)
    (const :tag "Popup" flyspell-correct-popup)
    (const :tag "Helm" flyspell-correct-helm)
    (const :tag "Disabled" nil)))

;; flyspell-correct is available on melpa:
(cl-declaim (special flyspell-mode-map))

(defun emacsvox-flyspell--setup-correction ()
  "Install the selected optional correction interface and its keys."
  (when emacsvox-flyspell-correct
    (require emacsvox-flyspell-correct)
    (define-key flyspell-mode-map (kbd "C-x .") 'flyspell-correct-at-point)
    (define-key flyspell-mode-map (kbd "C-'") 'flyspell-correct-previous)
    (define-key flyspell-mode-map (kbd "C-;") 'flyspell-correct-wrapper)
    (when (eq emacsvox-flyspell-correct 'flyspell-correct)
      (setq flyspell-correct-interface
            #'emacsvox-flyspell-correct-completing-read))))

(when
    (and (bound-and-true-p flyspell-mode-map)
         (locate-library "flyspell-correct"))
  (define-key flyspell-mode-map (kbd "s-b") 'flyspell-buffer)
  (define-key flyspell-mode-map (kbd "s-r") 'flyspell-region)
  (emacsvox-flyspell--setup-correction))

(defconst emacsvox-flyspell--correct-targets
  '(flyspell-correct-next
    flyspell-correct-previous
    flyspell-correct-at-point
    flyspell-correct-wrapper
    flyspell-correct-region)
  "Commands supplied by the optional flyspell-correct package.")

(defun emacsvox-flyspell--no-more-words ()
  "Report the boundary of a search for a spelling error."
  (emacsvox-aural-submit
   "No more misspelled words" :module 'flyspell :occasion 'navigation
   :facts '(:events (operation-failed))))

(defvar emacsvox-flyspell--search-buffer nil
  "Buffer awaiting the first word of a directional correction.")

(defun emacsvox-flyspell--choose (chooser choices word)
  "Keep track of WORD while CHOOSER offers CHOICES.
Inserting an identical word at the old offset can defeat a text check."
  (let* ((source (current-buffer))
         (start (save-match-data (save-excursion (cadr (flyspell-get-word)))))
         (anchor (and start (copy-marker start t))))
    (unwind-protect
        (let ((answer (funcall chooser choices word)))
          (when (and answer (not (memq (car-safe answer) '(skip break stop)))
                     (not (and (eq source (current-buffer)) anchor
                               (equal start (marker-position anchor)))))
            (user-error "Spelling correction cancelled because the word changed or moved"))
          answer)
      (when anchor (set-marker anchor nil)))))

(defun emacsvox--advice-flyspell-correct-around (original &rest arguments)
  "Confirm the replacement made by ORIGINAL with ARGUMENTS.
A directional or region command calls the same correction command at
each word.  Leave point and the result to the outer command."
  (if-let* ((command ems--interactive-fn-name)
            ((memq command emacsvox-flyspell--correct-targets))
            ((ems-interactive-p command)))
      (let* ((source (current-buffer))
             (emacsvox-flyspell--search-buffer
              (and (memq command '(flyspell-correct-wrapper flyspell-correct-previous
                                   flyspell-correct-next))
                   source))
             (flyspell-correct-interface
              (and flyspell-correct-interface
                   (apply-partially #'emacsvox-flyspell--choose flyspell-correct-interface)))
             (formatter ispell-format-word-function)
             ;; A correctly spelled word bypasses the chooser.  Protect it
             ;; before Ispell formats it for the echo area and Messages.
             (ispell-format-word-function
              (lambda (word)
                (pcase (and (eq source (current-buffer))
                            (emacsvox-flyspell--query-protection word))
                  ('concealed-text "hidden text")
                  ('hidden (propertize (funcall formatter word)
                                       'emacsvox-aural--password-source 'hidden))
                  (_ (funcall formatter word)))))
             ;; Two universal arguments reverse direction without enabling
             ;; rapid correction.  The directional commands use any prefix.
             (multiple
              (pcase command
                ('flyspell-correct-region t)
                ('flyspell-correct-wrapper (member current-prefix-arg '((4) (64))))
                ((or 'flyspell-correct-previous 'flyspell-correct-next) current-prefix-arg)))
             (count 0) replacement)
        (prog1
            (emacsvox-flyspell--track-replacements
             original arguments
             (lambda (text _)
               (cl-incf count)
               (unless multiple (setq replacement text))))
          ;; A number key can accept a suggestion before the completion
          ;; frontend announces it.  Confirm only what reached the buffer.
          (when (and multiple (> count 0))
            (setq replacement (if (= count 1) "1 correction" (format "%d corrections" count))))
          (cond
           ((stringp replacement)
            (emacsvox-aural-submit
             replacement :module 'flyspell :occasion 'state-change
             :facts '(:events (operation-completed) :spelling-result corrected)))
           (emacsvox-flyspell--search-buffer (emacsvox-flyspell--no-more-words)))))
    ;; A search calls flyspell-correct-at-point for each flagged word.
    ;; Even a skip or a quit means the search found a word.
    (when (eq emacsvox-flyspell--search-buffer (current-buffer))
      (setq emacsvox-flyspell--search-buffer nil))
    (apply original arguments)))

(defun emacsvox-flyspell--install-correct-advice ()
  "Attach feedback to available flyspell-correct commands."
  (dolist (target emacsvox-flyspell--correct-targets)
    (when (and (fboundp target)
               (not (advice-member-p #'emacsvox--advice-flyspell-correct-around target)))
      (advice-add target :around #'emacsvox--advice-flyspell-correct-around))))

(with-eval-after-load 'flyspell-correct
  (emacsvox-flyspell--install-correct-advice))

(declare-function emacsvox-speak--present-physical-line "emacsvox-speak")

(defun emacsvox--advice-flyspell-goto-next-error-around (original &rest arguments)
  "Read the error reached by ORIGINAL or report the boundary."
  (if (not (ems-interactive-p 'flyspell-goto-next-error))
      (apply original arguments)
    (let* ((outer (bound-and-true-p emacsvox--message-presenter))
           restart
           (emacsvox--message-presenter
            (lambda (args value)
              (pcase (car args)
                ("Restarting from beginning of buffer" (setq restart "From the beginning"))
                ("Restarting from end of the buffer" (setq restart "From the end"))
                ("No more miss-spelled words" t)
                (_ (and outer (funcall outer args value)))))))
      (prog1
          ;; Emacs 31 starts the wrap at point-min and advances to the
          ;; next overlay boundary before checking for a spelling error.
          (if (and (not (car arguments)) (eobp)
                   (eq flyspell-old-buffer-error (current-buffer))
                   (eq flyspell-old-pos-error (point))
                   (seq-find #'flyspell-overlay-p (overlays-at (point-min))))
              (progn
                (message "Restarting from beginning of buffer")
                (goto-char (point-min))
                (setq flyspell-old-pos-error (point))
                nil)
            (apply original arguments))
        ;; A backward jump can reach an error at the start of the buffer
        ;; and still produce Flyspell's end-of-search message.
        (if-let* ((flag (cl-find-if #'flyspell-overlay-p (overlays-at (point)))))
            (emacsvox-aural-call-with-submission
             #'emacsvox-speak--present-physical-line
             :module 'flyspell :occasion 'navigation :facts '(:events (focus-entered))
             :arguments (list nil nil (list 'flyspell-error (overlay-start flag)
                                             (overlay-end flag))
                              (and emacsvox-speak-messages (not inhibit-message) restart)))
          (emacsvox-flyspell--no-more-words))))))

(advice-remove 'flyspell-goto-next-error 'emacsvox--advice-flyspell-goto-next-error-after)
(advice-add 'flyspell-goto-next-error :around
            #'emacsvox--advice-flyspell-goto-next-error-around)

(provide 'emacsvox-flyspell)
;;;  emacs local variables

;;; emacsvox-flyspell.el ends here

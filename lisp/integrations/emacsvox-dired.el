;;; emacsvox-dired.el --- Speech enable Dired Mode -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, Dired, Spoken Output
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
;; This module speech enables dired.
;; It reduces the amount of speech you hear:
;; Typically you hear the file names as you move through the dired buffer
;; Voicification is used to indicate directories, marked files etc.

;;; Code:

;;; Forward variable declarations:

(defvar emacsvox-m-player-options)
(defvar emacsvox-last-message)
(declare-function emacsvox--protect-logged-message "emacsvox-advice-messages" (text))

;;;   required packages

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-aural-submission)
(require 'emacsvox-aural-transport)
(require 'emacsvox-aural-provider-workflows)
(require 'dired)
(require 'text-property-search)

;;;  Define personalities

(defconst emacsvox-dired--face-voice-map
  '((dired-broken-symlink voice-monotone-extra)
   (dired-set-id  voice-animate)
   (dired-special voice-lighten)
   (dired-header voice-smoothen)
   (dired-mark voice-lighten)
   (dired-marked voice-lighten)
   (dired-perm-write voice-lighten-extra)
   (dired-warning voice-animate-extra)
   (dired-directory voice-bolden)
   (dired-symlink voice-animate)
   (dired-ignored voice-lighten-extra)
    (dired-flagged voice-animate-extra))
  "Voice personalities for the current Dired interface faces.")

(voice-setup-add-map emacsvox-dired--face-voice-map)

(defconst emacsvox-dired-aural-fragment
  '(:schema-version 1
    :id dired-entry-navigation
    :summary "State-aware navigation feedback for Dired entries"
    :rules
    ((:id dired-marked-navigation
      :match
      (:role filesystem-entry :module dired :state marked
       :occasion navigation)
      :render
      (:before
       (:remove (legacy-cue)
        :append
        ((:id dired-marked-navigation-cue
          :kind cue :cue mark-object)))))))
  "Always-on Dired presentation rules supplied by the module.")

(unless
    (gethash
     'dired-entry-navigation emacsvox-aural-module-fragment-registry)
  (emacsvox-aural-register-module-fragment
   'dired emacsvox-dired-aural-fragment :source "emacsvox-dired"))

;;;   functions:

(defun emacsvox-dired--expand-ellipsis (text start end)
  "Restore Dired's shortened spans in TEXT copied from START through END."
  ;; A separate fold can cover the same letters as Dired's ellipsis.
  (let ((pos start)
        (buffer-invisibility-spec
         (if (listp buffer-invisibility-spec)
             (remove '(dired-filename-hide . t) buffer-invisibility-spec)
           buffer-invisibility-spec)))
    (while (< pos end)
      (let ((next (next-char-property-change pos end))
            (mirror (get-text-property pos 'emacsvox--overlay-invisible)))
        (when (and (eq (get-char-property pos 'invisible) 'dired-filename-hide)
                   (not (emacsvox-aural--invisible-value-p (get-text-property pos 'invisible)))
                   (not (emacsvox-aural--invisible-value-p (cdr-safe mirror)))
                   (not (cl-some
                         (lambda (overlay)
                           (emacsvox-aural--invisible-value-p (overlay-get overlay 'invisible)))
                         (overlays-at pos))))
          (put-text-property (- pos start) (- next start)
                             emacsvox-aural-source-invisible-property nil text))
        (setq pos next)))))

(defun emacsvox-dired--private-p (text)
  "Return non-nil for an explicit mask in TEXT."
  (or (text-property-not-all 0 (length text) 'emacsvox-aural--masked-password nil text)
      (text-property-not-all 0 (length text) 'emacsvox-aural--password-source nil text)))

(defun emacsvox-dired--masked-p (text)
  "Return non-nil when TEXT contains a fold or a protected span."
  (or (text-property-not-all 0 (length text) emacsvox-aural-source-invisible-property nil text)
      (emacsvox-dired--private-p text)))

(defun emacsvox-dired--changed-name (name source)
  "Cover NAME when the original offsets in SOURCE no longer line up."
  (let ((copy (copy-sequence name)))
    (when (emacsvox-dired--private-p source)
      (put-text-property 0 (length copy) 'emacsvox-aural--password-source
                         (if (text-property-not-all 0 (length source)
                                                    'emacsvox-aural--masked-password nil source)
                             'concealed-text 'hidden)
                         copy))
    (when (text-property-not-all 0 (length source)
                                 emacsvox-aural-source-invisible-property nil source)
      (put-text-property 0 (length copy) emacsvox-aural-source-invisible-property t copy))
    copy))

(defun emacsvox-dired--transfer-masks (name text)
  "Copy folds and masks from TEXT to the corresponding suffix of NAME."
  (let ((copy (copy-sequence name))
        (offset (- (length name) (length text)))
        (pos 0))
    (while (< pos (length text))
      (let ((next (next-property-change pos text (length text))))
        (when-let* ((mask (if (get-text-property pos 'emacsvox-aural--masked-password text)
                              'concealed-text
                            (get-text-property pos 'emacsvox-aural--password-source text))))
          (put-text-property (+ pos offset) (+ next offset)
                             'emacsvox-aural--password-source mask copy))
        (when (get-text-property pos emacsvox-aural-source-invisible-property text)
          (put-text-property (+ pos offset) (+ next offset)
                             emacsvox-aural-source-invisible-property t copy))
        (setq pos next)))
    copy))

(declare-function emacsvox-speak--copy-content "emacsvox-speak")

(defun emacsvox-dired--protect-decoded (decoded text start end)
  "Transfer masks in TEXT from START to END to a copy of DECODED.
Dired can add a directory prefix.  If unescaping changed the name,
its original character offsets no longer identify the protected part."
  (if (string-suffix-p (buffer-substring-no-properties start end) decoded)
      (emacsvox-dired--transfer-masks decoded text)
    (emacsvox-dired--changed-name decoded text)))

(defun emacsvox-dired--entry-voices (text)
  "Keep voices and face origins in TEXT without copying Dired actions."
  (let ((name (substring-no-properties text)))
    (pcase-dolist (`(,start ,end ,properties) (object-intervals text))
      (dolist (property (list 'personality 'face 'font-lock-face
                              'emacsvox--overlay-personality
                              'emacsvox-aural--password-source
                              emacsvox-aural-source-faces-property))
        (when-let* ((value (plist-get properties property)))
          (put-text-property start end property value name))))
    name))

(defun emacsvox-dired--voiced-name (filename text)
  "Match the displayed TEXT to FILENAME before carrying its voices.
If decoding changed the offsets, use the displayed spelling for
separately voiced words.  Leave plain filenames decoded as usual."
  (let ((label (emacsvox-dired--entry-voices text)))
    (when (and (not (string-suffix-p label filename))
               (stringp dired-actual-switches)
               (dired-switches-escape-p dired-actual-switches))
      (setq label (replace-regexp-in-string (rx (group "\\\\") " ") "" label t t 1)))
    (cond
     ((string-suffix-p label filename)
      (concat (substring filename 0 (- (length filename) (length label))) label))
     ((next-property-change 0 label) label)
     (t (propertize filename 'personality (tts-get-style))))))

(defun emacsvox-dired--protected-filename (&optional target decoded spoken)
  "Return a safe name when Dired's filename or link TARGET has hidden spans.
If TARGET is `listed', return the printed link target even when unmarked.
With DECODED, mark the name for speech while retaining its characters.
With SPOKEN, preserve the voices of that filename during navigation."
  ;; `dired-get-filename' decodes escapes and strips all properties.
  ;; Offsets in the decoded filename need not match the displayed name.
  (save-excursion
    (when-let* ((name (dired-move-to-filename))
                (after-name (dired-move-to-end-of-filename t))
                (start (if target (search-forward " -> " (line-end-position) t) name))
                (end (if target (line-end-position) after-name)))
      ;; Dired shortens names to fit the window.  Speech needs the
      ;; whole name to distinguish files.  An explicit link inspection
      ;; also requests the target when Dired folds the details column.
      (let* ((buffer-invisibility-spec
              (if (and target (listp buffer-invisibility-spec))
                  (remq 'dired-hide-details-link buffer-invisibility-spec)
                buffer-invisibility-spec))
             (text (emacsvox-aural-source-substring start end))
             (hidden emacsvox-aural-source-invisible-property)
             (replace (lambda (_ _size) " hidden text ")))
        (when (and (not target) dired-filename-display-length)
          (emacsvox-dired--expand-ellipsis text start end))
        (cond
         ((emacsvox-dired--masked-p text)
          (if decoded
              (emacsvox-dired--protect-decoded decoded text start end)
            (let ((label
                   (string-trim
                    (emacsvox-aural--replace-property-runs
                     (emacsvox-aural--replace-property-runs text hidden replace)
                     'emacsvox-aural--masked-password replace))))
              (emacsvox-dired--entry-voices label))))
         ((eq target 'listed) (emacsvox-dired--entry-voices text))
         (spoken (emacsvox-dired--voiced-name spoken text)))))))

(defun emacsvox-dired--current-entry-content ()
  "Return voice-preserving speech content for the current Dired entry."
  (when-let* ((filename
               (dired-get-filename (if (eq major-mode 'locate-mode) nil 'no-dir) t)))
    (or (emacsvox-dired--protected-filename nil nil filename)
        (propertize filename 'personality (tts-get-style)))))

(defun emacsvox-dired--speak-line-compatibility ()
  "Speak the Dired line intelligently.
If in locate-mode, speak the full pathname."
  (if-let* ((content (emacsvox-dired--current-entry-content)))
      (progn
        (tts-speak content)
        (setq emacsvox-speak-last-spoken-word-position (point)))
    (emacsvox-speak-line)
    (ding)))

(defun emacsvox-dired-speak-line ()
  "Speak the current Dired entry with semantic navigation context."
  (emacsvox-dired--call-with-aural-presentation
   (emacsvox-dired-entry-facts 'focus-entered)
   'navigation #'emacsvox-dired--speak-line-compatibility))

;;; Semantic aural presentation:

(defun emacsvox-dired-enable-aural-context ()
  "Identify the current Dired buffer to Aural Presentation."
  (setq-local emacsvox-aural-module 'dired))

(add-hook 'dired-mode-hook #'emacsvox-dired-enable-aural-context)

(defun emacsvox-dired--call-with-aural-presentation
    (facts occasion function &rest arguments)
  "Call FUNCTION with ARGUMENTS in a frozen Dired presentation.
FACTS describe the object or event, and OCCASION describes the interaction."
  (emacsvox-aural-call-with-submission
   function
   :facts (or facts '(:role filesystem-listing))
   :module 'dired
   :occasion (or occasion 'navigation)
   :arguments arguments))

(defun emacsvox-dired--present-feedback
    (facts occasion icon function &rest arguments)
  "Under FACTS and OCCASION, present ICON then call FUNCTION with ARGUMENTS."
  (emacsvox-dired--call-with-aural-presentation
   facts occasion
   (lambda ()
     (when icon (emacsvox-icon icon))
     (apply function arguments))))

(defun emacsvox-dired--submit-actions (facts occasion &rest icons)
  "Submit FACTS and compatibility ICONS as one action-only transaction."
  (emacsvox-aural-submit-actions
   :facts facts
   :module 'dired
   :occasion occasion
   :compatibility-actions
   (mapcar #'emacsvox-aural-compatibility-icon icons)))

(defun emacsvox-dired--submit-text
    (content facts occasion
             &optional icon icon-phase module delivery-policy interruption-policy)
  "Submit CONTENT under FACTS and OCCASION with optional compatibility ICON.
ICON-PHASE defaults to `before'.  MODULE defaults to `dired'.
DELIVERY-POLICY and INTERRUPTION-POLICY, when non-nil, control delivery."
  (let ((arguments
         (append
          (list
           :facts facts
           :module (or module 'dired)
           :occasion occasion
           :compatibility-actions
           (when icon
             (list
              (emacsvox-aural-compatibility-icon icon icon-phase))))
          (when delivery-policy
            (list :delivery-policy delivery-policy))
          (when interruption-policy
            (list :interruption-policy interruption-policy)))))
    (if (and (stringp content) (> (length content) 0))
        (apply #'emacsvox-aural-submit content arguments)
      (when icon
        (apply #'emacsvox-aural-submit-actions arguments)))))

(defun emacsvox-dired--submit-message
    (content facts occasion &optional icon)
  "Display and natively present CONTENT under FACTS and OCCASION.
Optional ICON precedes the spoken result.  Ordinary message speech is
suppressed because the aural submission owns audible presentation."
  (let ((emacsvox-speak-messages nil))
    (message "%s" content))
  (emacsvox-dired--submit-text content facts occasion icon))

(defun emacsvox-dired--buffer-summary ()
  "Return a concise voice-preserving summary of the selected Dired buffer."
  (concat
   (emacsvox-aural--spoken-buffer-name nil 'voice-lighten-medium)
   ", "
   (propertize
    (downcase
     (or
      (and (stringp mode-name) mode-name)
      (and (listp mode-name) (cl-find-if #'stringp mode-name))
      "Dired"))
    'personality 'voice-animate)))

(defun emacsvox-dired--line-content ()
  "Return the current line with speech-relevant properties intact."
  (concat
   (emacsvox-aural-source-substring (line-beginning-position) (line-end-position))
   (ems--display-props-get)))

(defun emacsvox-dired--virtual-p ()
  "Return non-nil when Dired is displaying a saved listing."
  (let ((reverter revert-buffer-function))
    ;; Look through Wdired's override without changing the buffer's handler.
    (when (eq major-mode 'wdired-mode)
      (remove-function (var reverter) 'wdired-revert))
    (eq reverter 'dired-virtual-revert)))

(defun emacsvox-dired--listed-detail (start end)
  "Read a requested detail from START to END, even with details folded."
  (let* ((buffer-invisibility-spec
          (if (listp buffer-invisibility-spec)
              (remq 'dired-hide-details-detail buffer-invisibility-spec)
            buffer-invisibility-spec))
         (text (emacsvox-aural-source-substring start end)))
    (if (or (text-property-not-all 0 (length text) emacsvox-aural-source-invisible-property nil text)
            (text-property-not-all 0 (length text) 'emacsvox-aural--masked-password nil text))
        "hidden text"
      (emacsvox-dired--entry-voices text))))

(defun emacsvox-dired--listed-permissions ()
  "Return the printed mode string before the current entry's name."
  (save-excursion
    (save-match-data
      (when-let* ((end (dired-move-to-filename)))
        (beginning-of-line)
        (when (re-search-forward dired-re-perms end t)
          (emacsvox-dired--listed-detail (match-beginning 0) (match-end 0)))))))

(defun emacsvox-dired-entry-facts (&optional event extra-states)
  "Return semantic facts for the Dired entry at point.

EVENT names an optional state change and EXTRA-STATES augments states inferred
from the Dired marker column."
  ;; Wdired stores the original path just before an edited name.
  ;; The proposed name can already belong to a different entry.
  (let* ((original
          (when-let* (((eq major-mode 'wdired-mode))
                      (pos (text-property-not-all
                            (line-beginning-position) (line-end-position) 'old-name nil))
                      (path (get-text-property pos 'old-name))
                      ((stringp path)))
            path))
         (filename (or original (ignore-errors (dired-get-filename nil t))))
         (marker (char-after (line-beginning-position)))
         (kind
          (cond
           ((null filename) 'other)
           ((emacsvox-dired--virtual-p)
            ;; A live path of the same name can identify a different file.
            (pcase (string-to-char (or (emacsvox-dired--listed-permissions) ""))
              (?d 'directory) (?l 'symbolic-link) (?- 'file) (_ 'other)))
           ((file-symlink-p filename) 'symbolic-link)
           ((file-directory-p filename) 'directory)
           ((file-regular-p filename) 'file)
           (t 'other)))
         (states (copy-sequence extra-states)))
    (when (eq marker dired-marker-char) (push 'marked states))
    (when (eq marker dired-del-marker) (push 'deletion-flagged states))
    (append
     (list :role 'filesystem-entry :entry-kind kind)
     (when event (list :events (list event)))
     (when states (list :states (delete-dups (nreverse states)))))))

(defun emacsvox-dired-present-current
    (icon occasion event &optional speaker)
  "Present the current entry with ICON, OCCASION, EVENT, and SPEAKER.

The established icon-then-speech ordering is preserved."
  (let ((facts (emacsvox-dired-entry-facts event)))
    (if speaker
        (emacsvox-dired--present-feedback
         facts occasion icon speaker)
      (if-let* ((content (emacsvox-dired--current-entry-content)))
          (prog1
              (emacsvox-aural-submit
               content
               :facts facts
               :module 'dired
               :occasion occasion
               :compatibility-actions
               ;; The Dired fragment owns marked-entry navigation cues.
               (when
                   (and
                    icon
                    (not (memq 'marked (plist-get facts :states))))
                 (list (emacsvox-aural-compatibility-icon icon))))
            (setq emacsvox-speak-last-spoken-word-position (point)))
        (emacsvox-dired--present-feedback
         facts occasion icon #'emacsvox-dired-speak-line)))))

(defun emacsvox-dired-inspection-facts (kind &optional failed)
  "Return current-entry facts for inspection KIND.
When FAILED is non-nil, include a failed-operation event."
  (append
   (emacsvox-dired-entry-facts)
   (list
    :events
    (if failed
        '(entry-inspected operation-failed)
      '(entry-inspected)))
   (list :entry-inspection-kind kind)))

(defun emacsvox-dired--present-inspection
    (kind content &optional icon failed)
  "Present CONTENT as entry inspection KIND.
ICON defaults to `select-object'.  FAILED marks unsuccessful inspection."
  (emacsvox-dired--submit-message
   content
   (emacsvox-dired-inspection-facts kind failed)
   'inspection
   (or icon 'select-object)))

(defun emacsvox-dired--present-missing-entry (kind)
  "Present a failed entry inspection of KIND at a non-entry row."
  (emacsvox-dired--present-inspection
   kind "No file on current line" 'warn-user t))

(defun emacsvox-dired-action-facts (event &optional state)
  "Return frozen current-entry facts for action EVENT and resulting STATE."
  (let ((entry (emacsvox-dired-entry-facts)))
    (append
     (list
      :role 'filesystem-entry
      :entry-kind (plist-get entry :entry-kind)
      :events (list event))
     (when state (list :states (list state))))))

(defun emacsvox-dired--present-marking-result (facts context icon &optional summary)
  "Present a marking result and its destination as one transaction.

FACTS, ICON and optional SUMMARY describe the changes.  CONTEXT is
captured before the command moves point.  The second object owns the
destination row's navigation feedback."
  (let* ((entry-content (emacsvox-dired--current-entry-content))
         (destination-facts
          (if entry-content
              (emacsvox-dired-entry-facts 'focus-entered)
            (list :role 'filesystem-listing :events '(focus-entered))))
         (line-content
          (unless entry-content (emacsvox-dired--line-content)))
         (line-condition
          (and
           line-content
           (emacsvox-speak--line-condition
            (substring-no-properties line-content))))
         ;; A non-whitespace sentinel ensures TTS visits the action plan;
         ;; leading whitespace is skipped before concrete plans are queued.
         (action-content (if summary (concat summary ". ")
                           (propertize "x" 'personality 'inaudible)))
         (destination-content
          (copy-sequence
           (if line-condition
               (propertize "x" 'personality 'inaudible)
             (or entry-content line-content
                 (propertize "x" 'personality 'inaudible))))))
    (when line-condition
      (setq
       destination-facts
       (plist-put destination-facts :line-condition line-condition)))
    (add-text-properties
     0 (length action-content)
     (list
      emacsvox-aural-object-property 'dired-marking-action
      emacsvox-aural-facts-property facts
      emacsvox-aural-occasion-property 'state-change)
     action-content)
    (add-text-properties
     0 (length destination-content)
     (list
      emacsvox-aural-object-property 'dired-marking-destination
      emacsvox-aural-facts-property destination-facts
      emacsvox-aural-occasion-property 'navigation)
     destination-content)
    (prog1
        (emacsvox-aural-submit
         (concat action-content destination-content)
         :context context
         :module 'dired
         :occasion 'navigation
         :delivery-policy 'replaceable
         :replacement-key 'dired-marking
         :compatibility-actions
         (when icon (list (emacsvox-aural-compatibility-icon icon))))
      (setq emacsvox-speak-last-spoken-word-position (point)))))

(defun emacsvox-dired--marking-around
    (orig-fun arguments target icon event &optional state)
  "Call ORIG-FUN with ARGUMENTS and present a Dired marking action.

TARGET controls interactive feedback.  ICON, EVENT, and resulting STATE
describe the entry actually changed, even for a negative prefix.
The action cue precedes destination speech in one replaceable transaction."
  (if (ems-interactive-p target)
      (pcase-let* ((context (emacsvox-aural-capture-context 'dired 'state-change))
                   (`(,result . ,changes) (emacsvox-aural--track-entry-marks orig-fun arguments))
                   (count (length changes)))
        (if (= count 1)
            (emacsvox-dired--present-marking-result
             (save-excursion
               (goto-char (caar changes))
               (emacsvox-dired-action-facts event state))
             context icon)
          (emacsvox-dired--present-marking-result
           (append (list :role 'filesystem-operation :filesystem-operation-kind
                         (pcase event
                           ('entry-marked 'mark)
                           ('entry-unmarked 'clear-marks)
                           (_ 'flag-for-deletion)))
                   (when changes '(:events (operation-completed))))
           context (and changes icon)
           (if (zerop count) "No marks changed"
             (format (pcase event
                       ('entry-marked "%d entries marked")
                       ('entry-unmarked "%d marks removed")
                       (_ "%d entries flagged for deletion"))
                     count))))
        result)
    (apply orig-fun arguments)))

(declare-function emacsvox--quit-window "emacsvox-advice-windows")

(defun emacsvox--advice-dired-quit-window-around (orig-fun &rest arguments)
  "Call ORIG-FUN and report an interactive dismissal originating in Dired."
  (if (not (and (derived-mode-p 'dired-mode) (ems-interactive-p 'quit-window)))
      (apply orig-fun arguments)
    (let ((context (emacsvox-aural-capture-context 'dired 'state-change)))
      (emacsvox--quit-window
       orig-fun arguments
       (lambda ()
         (let ((emacsvox-aural-submission-context context))
           (emacsvox-dired--call-with-aural-presentation
            '(:role filesystem-listing :events (filesystem-listing-closed))
            'state-change #'emacsvox-speak--destination 'close-object)))))))

(advice-add
 'quit-window :around
 #'emacsvox--advice-dired-quit-window-around
 '((name . emacsvox-dired)))

;;;   advice:

(defun emacsvox--advice-dired-sort-toggle-or-edit-around
    (orig-fun &rest args)
  "Present the updated Dired sort state."
  (if (ems-interactive-p 'dired-sort-toggle-or-edit)
      (let (result)
        (ems-with-messages-silenced
          (setq result (apply orig-fun args)))
        (emacsvox-dired--submit-text
         (emacsvox-dired--buffer-summary)
         (emacsvox-dired-operation-facts 'sort)
         'state-change 'task-done)
        result)
    (apply orig-fun args)))

(advice-add 'dired-sort-toggle-or-edit :around
            #'emacsvox--advice-dired-sort-toggle-or-edit-around)

(defun emacsvox-dired--new-current-message (prior-message)
  "Return a non-empty current message different from PRIOR-MESSAGE."
  (let ((current (current-message)))
    (and
     (stringp current)
     (not (string-empty-p current))
     (not (equal current prior-message))
     current)))

(defun emacsvox-dired-operation-facts (operation &optional outcome)
  "Return facts for filesystem OPERATION.
OUTCOME may be `started' or `failed'; nil means successful completion.
For compatibility, any other non-nil value also means failure."
  (list
   :role 'filesystem-operation
   :filesystem-operation-kind operation
   :events
   (list
    (pcase outcome
      ('started 'operation-started)
      ('nil 'operation-completed)
      (_ 'operation-failed)))))

(defun emacsvox-dired--failed-result-message-p (text)
  "Return non-nil when Dired result TEXT describes failure or cancellation."
  (and
   (stringp text)
   (string-match-p
    (rx word-start
        (or (seq "cancel" (* alpha)) "error" "failed" "failure"
            (seq "no" (+ space) (*? anychar) "requested"))
        word-end)
    (downcase text))))

(defun emacsvox-dired--copy-directory (directory)
  "Return DIRECTORY with any masks from its Dired heading."
  (save-excursion
    (goto-char (cdr (assoc directory dired-subdir-alist)))
    (when (looking-at dired-subdir-regexp)
      (let* ((start (match-beginning 1)) (end (match-end 1))
             (buffer-invisibility-spec
              (if (listp buffer-invisibility-spec)
                  (remq 'dired-hide-details-absolute-location buffer-invisibility-spec)
                buffer-invisibility-spec))
             (text (emacsvox-aural-source-substring start end)))
        (when (emacsvox-dired--masked-p text)
          ;; `file-name-as-directory' would strip the restored properties.
          (let ((path (directory-file-name directory)))
            (concat (emacsvox-dired--protect-decoded path text start end)
                    (substring directory (length path)))))))))

(defun emacsvox-dired--quote-name (name)
  "Keep masks when Dired quotes NAME among several copied files."
  (if (not (string-match-p "[ \"']" name)) name
    (let ((quoted (format "%S" (substring-no-properties name))))
      (cond
       ((equal quoted (concat "\"" name "\"")) (concat "\"" name "\""))
       ((emacsvox-dired--masked-p name)
        (emacsvox-dired--changed-name quoted name))
       (t quoted)))))

(defun emacsvox-dired--copy-row (local)
  "Preserve this row's masks in a file name using Dired's LOCAL format."
  (when-let* ((name (dired-get-filename local t)))
    (setq name (or (emacsvox-dired--protected-filename nil name) name))
    (if-let* ((path (and (not (eq local 'no-dir)) (dired-current-directory local)))
              (directory (and (not (string-empty-p path))
                              (emacsvox-dired--copy-directory (dired-current-directory)))))
        (if (and (string-suffix-p path directory) (string-prefix-p path name))
            (concat (substring directory (- (length path))) (substring name (length path)))
          (emacsvox-dired--changed-name name (concat directory name)))
      name)))

(defun emacsvox-dired--copy-name-masks (prefix)
  "Reconstruct the selected names with masks for a copy using PREFIX.
Only use the offsets when the text matches Dired's actual output."
  (if-let* ((directory (dired-get-subdir)))
      (emacsvox-dired--copy-directory directory)
    ;; Zero and C-u change the path format.  From Emacs 31, one asks
    ;; for project-relative paths.  Only a count changes the selection.
    (let* ((project (and (>= emacs-major-version 31) (eq prefix 1)))
           (local (cond ((or project (eq prefix 0)) nil)
                        ((consp prefix) t)
                        (t 'no-dir)))
           (count (and (eq local 'no-dir) prefix (prefix-numeric-value prefix)))
           (names (save-excursion
                    (nreverse
                     (delq nil (dired-map-over-marks (emacsvox-dired--copy-row local) count))))))
      (when (seq-some #'emacsvox-dired--masked-p names)
        (if (cdr names) (mapconcat #'emacsvox-dired--quote-name names " ")
          (car names))))))

(defun emacsvox-dired--protect-name-list (text masks)
  "Apply MASKS to TEXT, including when a kill filter has changed it."
  (if (string-suffix-p masks text)
      (emacsvox-dired--transfer-masks text masks)
    (emacsvox-dired--changed-name text masks)))

(defun emacsvox-dired--copy-names (original arguments icon)
  "Report the names accepted by the kill ring, retaining their masks.
Pass ARGUMENTS to ORIGINAL and use ICON only for an accepted copy."
  (let* ((context (emacsvox-aural-capture-context 'dired 'state-change))
         (emacsvox-speak-messages nil)
         (masks (emacsvox-dired--copy-name-masks (car arguments)))
         (transform kill-transform-function)
         (appending (eq last-command 'kill-region))
         (prefix (and appending (car kill-ring)))
         accepted result)
    (let ((kill-transform-function
           (lambda (text)
             (let* ((source (if masks (copy-sequence text) text))
                    (value (if transform (funcall transform text) text)))
               (setq accepted
                     (cond ((or (null value) (null masks)) value)
                           ((equal value source)
                            (emacsvox-dired--protect-name-list value masks))
                           (t (emacsvox-dired--changed-name value masks))))))))
      (setq result (apply original arguments)))
    (when (and masks message-log-max (stringp result))
      (emacsvox--protect-logged-message
       (emacsvox-dired--protect-name-list result masks)))
    (let* ((emacsvox-aural-submission-context context)
           (names (if (and prefix accepted (string-prefix-p prefix accepted))
                      (substring accepted (length prefix))
                    accepted))
           (copied (and names (not (string-empty-p names))))
           (text (if copied (emacsvox-speak--copy-content names names)
                   "No file names copied")))
      (setq emacsvox-last-message (emacsvox-aural--replay-copy text))
      (emacsvox-dired--submit-text
       text
       (if copied (emacsvox-dired-operation-facts 'copy-filenames)
         '(:role filesystem-operation :filesystem-operation-kind copy-filenames))
       'state-change (and copied icon)))
    result))

(defun emacsvox-dired--bulk-marks (original arguments operation icon fallback)
  "Report the actual marks changed by ORIGINAL with ARGUMENTS.
Use OPERATION, ICON and FALLBACK for the usual direction of the change."
  (pcase-let* ((prior (current-message))
               (context (emacsvox-aural-capture-context 'dired 'state-change))
               (emacsvox-speak-messages nil)
               (`(,result . ,rows) (emacsvox-aural--track-entry-marks original arguments))
               (emacsvox-aural-submission-context context)
               (count (length rows)))
    (cond
     ((null rows)
      (emacsvox-dired--submit-message
       "No marks changed"
       (list :role 'filesystem-operation :filesystem-operation-kind operation)
       'state-change))
     ((cl-every (lambda (row) (eq (char-after (car row)) ?\s)) rows)
      (emacsvox-dired--submit-message
       (format "%d mark%s removed" count (if (= count 1) "" "s"))
       (emacsvox-dired-operation-facts 'clear-marks) 'state-change 'deselect-object))
     ((and (eq operation 'change-marks)
           (eq (char-after (caar rows)) dired-del-marker))
      (emacsvox-dired--submit-message
       (format "%d %s flagged for deletion" count (if (= count 1) "entry" "entries"))
       (emacsvox-dired-operation-facts 'flag-for-deletion) 'state-change 'delete-object))
     (t
      (emacsvox-dired--submit-message
       (or (emacsvox-dired--new-current-message prior) fallback)
       (emacsvox-dired-operation-facts operation) 'state-change icon)))
    result))

(defvar emacsvox--message-presenter)

(defvar emacsvox-dired--operation-names nil
  "Protected filenames from the listing before an operation started.")

(defun emacsvox-dired--collect-name-masks ()
  "Index only rows carrying explicit protection in the current listing.
A failure can be reported after Dired has redisplayed the directory.
Use both absolute and listing-relative names without searching the
whole buffer for each selected file."
  (when (derived-mode-p 'dired-mode)
    (save-match-data
      (save-excursion
        (let (names)
          (dolist (property '(secret emacsvox-aural--password-source emacsvox--overlay-secret))
            (let ((pos (point-min)))
              (while (< pos (point-max))
                (if (not (get-char-property pos property))
                    (setq pos (next-single-char-property-change pos property))
                  (goto-char pos)
                  (setq pos (1+ (line-end-position)))
                  (when-let* ((file (dired-get-filename nil t))
                              (copy (emacsvox-dired--prompt-name file))
                              ((emacsvox-dired--private-p copy)))
                    (unless names (setq names (make-hash-table :test #'equal)))
                    (puthash file copy names)
                    (let ((relative (dired-make-relative copy)))
                      (puthash relative relative names)))))))
          names)))))

(defun emacsvox-dired--marked-files-args (args)
  "Carry filename masks to the list Dired shows before asking for input."
  (if (not emacsvox-dired--operation-names) args
    (let ((files (mapcar (lambda (file)
                           (or (gethash file emacsvox-dired--operation-names) file))
                         (nth 2 args))))
      (cons (car args) (cons (cadr args) (cons files (cdddr args)))))))

(advice-add 'dired-mark-pop-up :filter-args #'emacsvox-dired--marked-files-args)

(defun emacsvox-dired--report-field (field)
  "Keep protected paths in a log FIELD printed with %s.
A file error can repeat the path inside a list.  Emacs drops its
properties there.  Check the printed spelling before restoring them."
  (or (gethash field emacsvox-dired--operation-names)
      (when (and (consp field) (proper-list-p field)
                 (seq-some (lambda (item) (gethash item emacsvox-dired--operation-names))
                           field))
        (let ((copy
               (concat "(" (mapconcat
                            (lambda (item)
                              (or (gethash item emacsvox-dired--operation-names)
                                  (format "%s" item)))
                            field " ") ")"))
              (printed (format "%s" field)))
          (if (equal copy printed) copy
            (propertize printed 'emacsvox-aural--password-source 'hidden))))
      field))

(defun emacsvox-dired--log-args (args)
  "Preserve filename masks in ARGS for Dired's own error log."
  (if (not (and emacsvox-dired--operation-names (stringp (car args)) (cdr args)))
      args
    ;; Keep the operation label even if a file has the same name.
    (let ((skip (if (string-match-p (rx string-start (or "Cannot %s " "%s: " "%s--"))
                                    (car args))
                    2 1)))
      (append (seq-take args skip)
              (mapcar #'emacsvox-dired--report-field (nthcdr skip args))))))

(advice-add 'dired-log :filter-args #'emacsvox-dired--log-args)

(defvar emacsvox-dired--failure-observer nil
  "Function to receive the current operation's error or skip summary.")

(defun emacsvox-dired--note-failure (summary _files)
  "Remember SUMMARY even if Dired displays a single log entry instead."
  (when emacsvox-dired--failure-observer
    (funcall emacsvox-dired--failure-observer summary)))

(advice-add 'dired-log-summary :before #'emacsvox-dired--note-failure)

(defun emacsvox-dired--run-operation (original arguments fallback)
  "Return the result, final report and any failure of ORIGINAL with ARGUMENTS.
Capture Dired's own reports even if the same text was already on display.
Use FALLBACK when there is no fresh report."
  (let* ((prior (current-message))
         (source (current-buffer))
         (outer (bound-and-true-p emacsvox--message-presenter))
         (emacsvox-speak-messages nil)
         (emacsvox-dired--operation-names (emacsvox-dired--collect-name-masks))
         report failure
         (emacsvox-dired--failure-observer
          (lambda (summary)
            (when (eq source (current-buffer)) (setq failure summary))))
         (emacsvox--message-presenter
          (lambda (args value)
            (if (and (eq source (current-buffer)) (stringp value)
                     (member (car args)
                             '("(No changes to be performed)" "(No changes need to be saved)"
                               "(No deletions performed)" "(No deletions requested)"
                               "Changes aborted" "OK, canceled" "%sdone" "%s--type ? for details"
                               "%s--type ? for details (%s)")))
                (if (and emacsvox-dired--operation-names
                         (equal (car args) "%s--type ? for details (%s)"))
                    (progn
                      (setq report (apply #'format-message (emacsvox-dired--log-args args)))
                      (when message-log-max (emacsvox--protect-logged-message report))
                      t)
                  (setq report value))
              (and outer (funcall outer args value)))))
         (result (apply original arguments)))
    (let ((text (emacsvox-dired--new-current-message prior)))
      (list result
            (or (and report (equal report (current-message)) report)
                (and text (not (string-blank-p text)) text) failure report fallback)
            failure))))

(defvar emacsvox-dired--wdired-change nil
  "Observer for Wdired saves and deletion flags during an interactive finish.")

(defun emacsvox-dired--operation-around
    (orig-fun arguments target operation icon fallback)
  "Call ORIG-FUN with ARGUMENTS and present a Dired operation result.
TARGET restricts feedback to the matching interactive command.  OPERATION
identifies the semantic operation, ICON indicates success, and FALLBACK is
spoken when Dired did not produce a new result message."
  (cond
   ((not (ems-interactive-p target)) (apply orig-fun arguments))
   ((eq operation 'copy-filenames)
    (emacsvox-dired--copy-names orig-fun arguments icon))
   ((memq operation '(toggle-marks clear-marks change-marks mark-directories
                      mark-executables mark-containing mark-regexp mark-subdirectory
                      mark-symbolic-links flag-auto-save-files flag-backup-files
                      flag-regexp flag-garbage-files clean-directory))
    (emacsvox-dired--bulk-marks orig-fun arguments operation icon fallback))
   (t
    (pcase-let* ((context (emacsvox-aural-capture-context 'dired 'state-change))
                 (source (current-buffer))
                 (saved nil)
                 (flags nil)
                 (emacsvox-dired--wdired-change
                  (when (memq operation '(wdired-commit wdired-exit))
                    (lambda (change)
                      (when (eq source (current-buffer))
                        (if (eq change 'saved) (setq saved t) (setq flags change))))))
                 (`(,result ,text ,failure)
                  (emacsvox-dired--run-operation orig-fun arguments fallback))
                 (failed (or failure (equal text "(No deletions performed)")
                             (emacsvox-dired--failed-result-message-p text)))
                 (flags-only (and flags (not saved) (not failed)))
                 (unchanged (or (and flags-only (zerop flags))
                                (and (eq operation 'wdired-commit)
                                     (equal text "(No changes to be performed)"))))
                 (emacsvox-aural-submission-context context))
      (emacsvox-dired--submit-message
       (if flags
           (concat (unless flags-only (concat text ". "))
                   (if (zerop flags) "0 files newly flagged for deletion"
                     (format "%d %s flagged for deletion"
                             flags (if (= flags 1) "file" "files"))))
         text)
       (if unchanged
           (list :role 'filesystem-operation :filesystem-operation-kind operation)
         (emacsvox-dired-operation-facts operation failed))
       'state-change
       (cond (failed 'warn-user) (unchanged nil) (flags-only 'mark-object) (t icon)))
      result))))

(defmacro emacsvox-dired--define-operation-advice (&rest specifications)
  "Define Dired operation advice from SPECIFICATIONS.
Each specification has the form (TARGET OPERATION ICON FALLBACK)."
  (declare (indent 0) (debug (&rest (symbolp symbolp symbolp stringp))))
  `(progn
     ,@(mapcar
        (lambda (specification)
          (pcase-let*
              ((`(,target ,operation ,icon ,fallback) specification)
               (function
                (intern (format "emacsvox--dired-%s-around" target))))
            `(progn
               (defun ,function (orig-fun &rest arguments)
                 ,(format "Present interactive `%s' feedback." target)
                 (emacsvox-dired--operation-around
                  orig-fun arguments ',target ',operation ',icon ,fallback))
               (advice-add
                ',target :around #',function '((name . emacsvox))))))
        specifications)))

(emacsvox-dired--define-operation-advice
  (dired-create-directory create-directory save-object "Directory created")
  (dired-create-empty-file create-file save-object "File created")
  (dired-do-copy copy save-object "Copy completed")
  (dired-do-copy-regexp copy-regexp save-object "Regexp copy completed")
  (dired-do-rename rename task-done "Rename completed")
  (dired-do-rename-regexp rename-regexp task-done
                          "Regexp rename completed")
  (dired-do-delete delete delete-object "Deletion completed")
  (dired-do-flagged-delete delete-flagged delete-object
                           "Flagged deletion completed")
  (dired-do-symlink create-symbolic-link save-object
                    "Symbolic link created")
  (dired-do-symlink-regexp create-symbolic-link-regexp save-object
                           "Regexp symbolic links created")
  (dired-do-relsymlink create-relative-symbolic-link save-object
                       "Relative symbolic link created")
  (dired-do-relsymlink-regexp create-relative-symbolic-link-regexp
                              save-object
                              "Regexp relative symbolic links created")
  (dired-do-hardlink create-hard-link save-object "Hard link created")
  (dired-do-hardlink-regexp create-hard-link-regexp save-object
                            "Regexp hard links created")
  (dired-do-compress compress save-object "Compression completed")
  (dired-do-compress-to compress-to save-object "Compression completed")
  (dired-do-chmod change-mode task-done "File mode changed")
  (dired-do-chown change-owner task-done "File owner changed")
  (dired-do-chgrp change-group task-done "File group changed")
  (dired-do-touch change-time task-done "File timestamp changed")
  (dired-downcase downcase-name task-done "File names downcased")
  (dired-upcase upcase-name task-done "File names upcased"))

(emacsvox-dired--define-operation-advice
  (dired-toggle-marks toggle-marks mark-object "Marks toggled")
  (dired-unmark-all-files clear-marks deselect-object "Marks cleared")
  (dired-unmark-all-marks clear-marks deselect-object "Marks cleared")
  (dired-change-marks change-marks mark-object "Marks changed")
  (dired-mark-directories mark-directories mark-object
                          "Directories marked")
  (dired-mark-executables mark-executables mark-object
                          "Executable files marked")
  (dired-mark-files-containing-regexp mark-containing mark-object
                                      "Matching files marked")
  (dired-mark-files-regexp mark-regexp mark-object "Matching files marked")
  (dired-mark-subdir-files mark-subdirectory mark-object
                           "Subdirectory files marked")
  (dired-mark-symlinks mark-symbolic-links mark-object
                       "Symbolic links marked")
  (dired-flag-auto-save-files flag-auto-save-files delete-object
                              "Auto-save files flagged")
  (dired-flag-backup-files flag-backup-files delete-object
                           "Backup files flagged")
  (dired-flag-files-regexp flag-regexp delete-object
                           "Matching files flagged")
  (dired-flag-garbage-files flag-garbage-files delete-object
                            "Garbage files flagged")
  (dired-clean-directory clean-directory delete-object
                         "Old versions flagged")
  (dired-copy-filename-as-kill copy-filenames mark-object
                               "File names copied")
  (dired-do-kill-lines hide-entries close-object "Entries hidden")
  (dired-do-redisplay redisplay task-done "Entries redisplayed")
  (dired-undo undo task-done "Dired change undone"))

(emacsvox-dired--define-operation-advice
  (dired-diff compare open-object "Comparison opened")
  (dired-do-find-regexp find-regexp open-object "Search results opened")
  (dired-do-find-regexp-and-replace replace-regexp task-done
                                    "Regexp replacement completed")
  (dired-do-info show-info open-object "Info documentation opened")
  (dired-do-man show-manual open-object "Manual pages opened")
  (dired-do-open system-open open-object "Files opened")
  (dired-do-print print task-done "Printing completed")
  (dired-do-byte-compile byte-compile task-done "Byte compilation completed")
  (dired-do-load load task-done "Files loaded")
  (dired-do-shell-command shell-command task-done "Shell command completed")
  (dired-vc-next-action vc-next-action task-done
                        "Version-control action completed")
  (browse-url-of-dired-file browse-url open-object "URL opened"))

(defun emacsvox--advice-dired-do-async-shell-command-around
    (orig-fun &rest arguments)
  "Present an interactively started asynchronous Dired shell command."
  (if (ems-interactive-p 'dired-do-async-shell-command)
      (let* ((prior-message (current-message))
             (context
              (emacsvox-aural-capture-context 'dired 'state-change))
             result)
        (let ((emacsvox-speak-messages nil))
          (setq result (apply orig-fun arguments)))
        (let ((emacsvox-aural-submission-context context))
          (emacsvox-dired--submit-message
           (or
            (emacsvox-dired--new-current-message prior-message)
            "Asynchronous shell command started")
           (emacsvox-dired-operation-facts 'async-shell-command 'started)
           'state-change 'progress))
        result)
    (apply orig-fun arguments)))

(advice-add
 'dired-do-async-shell-command :around
 #'emacsvox--advice-dired-do-async-shell-command-around
 '((name . emacsvox)))

(defun emacsvox-dired--marked-files-summary ()
  "Return Dired's count and total-size summary for marked files."
  (let* ((files (dired-get-marked-files nil nil nil t))
         (count
          (cond
           ((null (cdr files)) 0)
           ((and (= (length files) 2) (eq (car files) t)) 1)
           (t (length files))))
         (size
          (cl-loop
           for file in files
           when (stringp file)
           sum (file-attribute-size (file-attributes file)))))
    (if (zerop count)
        "No marked files"
      (format
       "%d marked file%s (%s total size)"
       count
       (if (= count 1) "" "s")
       (funcall byte-count-to-string-function size)))))

(defun emacsvox--advice-dired-number-of-marked-files-around
    (orig-fun &rest arguments)
  "Present an interactive summary of marked Dired files."
  (if (ems-interactive-p 'dired-number-of-marked-files)
      (let ((context
             (emacsvox-aural-capture-context 'dired 'inspection))
            result)
        (let ((emacsvox-speak-messages nil))
          (setq result (apply orig-fun arguments)))
        (let ((emacsvox-aural-submission-context context))
          (emacsvox-dired--submit-message
           (emacsvox-dired--marked-files-summary)
           '(:role filesystem-listing
             :events (entry-inspected)
             :entry-inspection-kind marked-summary)
           'inspection 'select-object))
        result)
    (apply orig-fun arguments)))

(advice-add
 'dired-number-of-marked-files :around
 #'emacsvox--advice-dired-number-of-marked-files-around
 '((name . emacsvox)))

(defun emacsvox-dired--prompt-name (name)
  "Restore explicit masks when NAME is shown in a Dired prompt.
The prompt can show a name folded in the listing.  Keep those visible
letters and preserve the spelling Dired passes to its reader."
  (or
   (and (stringp name) (derived-mode-p 'dired-mode)
        (save-match-data
          (save-excursion
            (when-let* ((path (expand-file-name name))
                        ((or (equal path (dired-get-filename nil t))
                             (dired-goto-file path)))
                        (copy (emacsvox-dired--protected-filename nil name))
                        ((emacsvox-dired--private-p copy)))
              (remove-list-of-text-properties
               0 (length copy) (list emacsvox-aural-source-invisible-property) copy)
              copy))))
   name))

(defun emacsvox-dired--mark-prompt-around (original arg files)
  "Keep a single filename's masks when ORIGINAL formats ARG and FILES."
  (let* ((prompt (funcall original arg files))
         (names (if (eq t (car files)) (cdr files) files)))
    (if (and (not (cdr names)) (equal prompt (car names)))
        (emacsvox-dired--prompt-name prompt)
      prompt)))

(advice-add 'dired-mark-prompt :around #'emacsvox-dired--mark-prompt-around)

(defun emacsvox--advice-dired-query-filter-args (args)
  "Cue a pending question and preserve filename masks in its ARGS."
  (unless (memq (symbol-value (car args)) '(?! ?q ?\e))
    (emacsvox-dired--present-feedback
     '(:role confirmation-request) 'notification
     'ask-short-question #'ignore)
    (pcase (car args)
      ('dired-unmark-all-files-query
       (when-let* ((name (emacsvox-dired--protected-filename nil (nth 2 args))))
         ;; This prompt shows the name independently of the listing.
         (remove-list-of-text-properties
          0 (length name) (list emacsvox-aural-source-invisible-property) name)
         (setq args (list (car args) (cadr args) name))))
      ((or 'overwrite-query 'overwrite-backup-query 'rename-non-directory-query
           'rename-regexp-query)
       (let ((names (mapcar #'emacsvox-dired--prompt-name (cddr args))))
         (when-let* ((from (car names)) (to (cadr names))
                     ((eq (car args) 'rename-non-directory-query))
                     ((emacsvox-dired--private-p from))
                     ((or (equal to (upcase from)) (equal to (downcase from)))))
           (setcar (cdr names)
                   (if (= (length to) (length from))
                       (emacsvox-dired--transfer-masks to from)
                     (emacsvox-dired--changed-name to from))))
         (setq args (append (list (car args) (cadr args)) names))))))
  args)

(advice-add 'dired-query :filter-args
            #'emacsvox--advice-dired-query-filter-args)

(defun emacsvox-dired-initialize ()
  "Set up emacsvox dired."
  (emacsvox-dired-enable-aural-context)
  (emacsvox-dired-label-fields)
  (emacsvox-dired-setup-keys))

(defmacro emacsvox-dired--define-after-advice
    (targets docstring &rest body)
  "Define native after advice for each command in TARGETS.
DOCSTRING and BODY define the feedback function for each command."
  (declare (indent 2) (debug (sexp stringp body)))
  `(progn
     ,@(mapcar
        (lambda (target)
          (let ((function
                 (intern (format "emacsvox--dired-%s-after" target))))
            `(progn
               (defun ,function (&rest _)
                 ,docstring
                 (when (ems-interactive-p ',target)
                   ,@body))
               (advice-add
                ',target :after #',function '((name . emacsvox))))))
        targets)))

(emacsvox-dired--define-after-advice
    (dired ido-dired dired-jump dired-other-window dired-other-frame)
    "Set up Emacsvox."
  (emacsvox-dired-initialize)
  (emacsvox-dired--submit-text
   (emacsvox-dired--buffer-summary)
   '(:role filesystem-listing
     :events (filesystem-listing-opened))
   'state-change 'open-object nil nil 'replaceable 'lane))

(defun emacsvox-dired--opened-destination-buffer (result filename)
  "Return the destination buffer represented by RESULT and FILENAME."
  (cond
   ((bufferp result) result)
   ((windowp result) (window-buffer result))
   ((and filename (get-file-buffer filename)))
   ((buffer-live-p (current-buffer)) (current-buffer))))

(defun emacsvox-dired--present-opened-destination
    (destination source-buffer directory-p source-facts)
  "Present DESTINATION after opening an entry from SOURCE-BUFFER.
DIRECTORY-P distinguishes directory listings from ordinary files, and
SOURCE-FACTS preserve the selected Dired entry."
  (if
      (and
       directory-p
       (buffer-live-p source-buffer)
       (eq destination source-buffer))
      (with-current-buffer source-buffer
        (emacsvox-dired-present-current
         'large-movement 'navigation 'focus-entered))
    (when (buffer-live-p destination)
      (with-current-buffer destination
        (when (derived-mode-p 'dired-mode)
          (emacsvox-dired-label-fields))
        (emacsvox-dired--submit-text
         (emacsvox-dired--buffer-summary)
         (if directory-p
             '(:role filesystem-listing
               :events (filesystem-listing-opened))
           source-facts)
         'state-change 'open-object nil
         (or emacsvox-aural-module 'dired)
         'replaceable 'lane)))))

(declare-function emacsvox--present-displayed-window "emacsvox-advice-windows")

(defun emacsvox-dired--open-around
    (orig-fun arguments target)
  "Call ORIG-FUN with ARGUMENTS and present TARGET's opened destination."
  (if (ems-interactive-p target)
      (let* ((source-buffer (current-buffer))
             (filename (dired-get-file-for-visit))
             (directory-p (file-directory-p filename))
             (facts (emacsvox-dired-entry-facts 'entry-opened))
             (result (apply orig-fun arguments)))
        ;; A file buffer can exist even if a display rule refused the preview.
        (if (and (eq target 'dired-display-file) (not (window-live-p result)))
            (emacsvox--present-displayed-window result 'dired)
          (emacsvox-dired--present-opened-destination
           (emacsvox-dired--opened-destination-buffer result filename)
           source-buffer directory-p facts))
        result)
    (apply orig-fun arguments)))

(defmacro emacsvox-dired--define-open-advice (&rest targets)
  "Define destination-aware Dired opening advice for TARGETS."
  (declare (indent 0) (debug (&rest symbolp)))
  `(progn
     ,@(mapcar
        (lambda (target)
          (let ((function
                 (intern (format "emacsvox--advice-%s-around" target))))
            `(progn
               (defun ,function (orig-fun &rest arguments)
                 ,(format "Present the destination opened by `%s'." target)
                 (emacsvox-dired--open-around
                  orig-fun arguments ',target))
               (advice-add
                ',target :around #',function '((name . emacsvox))))))
        targets)))

(emacsvox-dired--define-open-advice
  dired-find-file
  dired-find-alternate-file
  dired-find-file-other-window
  dired-display-file
  dired-view-file)

(defun emacsvox-dired--present-listing-visibility
    (aspect visibility text &optional unchanged)
  "Present TEXT for ASPECT at VISIBILITY, omitting change cues if UNCHANGED."
  (emacsvox-dired--submit-text
   text
   (append '(:role filesystem-listing)
           (unless unchanged '(:events (visibility-changed)))
           (list :visibility visibility :filesystem-listing-aspect aspect))
   'state-change
   (unless unchanged (if (eq visibility 'folded) 'close-object 'open-object))))

(defun emacsvox--advice-dired-hide-details-mode-around
    (orig-fun &rest arguments)
  "Present interactive changes to Dired detail visibility."
  (if (ems-interactive-p 'dired-hide-details-mode)
      (let* ((before dired-hide-details-mode)
             (result (apply orig-fun arguments)))
        (emacsvox-dired--present-listing-visibility
         'details
         (if dired-hide-details-mode 'folded 'expanded)
         (if dired-hide-details-mode
             "File details hidden"
           "File details shown")
         (eq before dired-hide-details-mode))
        result)
    (apply orig-fun arguments)))

(advice-add
 'dired-hide-details-mode :around
 #'emacsvox--advice-dired-hide-details-mode-around
 '((name . emacsvox)))

(defun emacsvox-dired--report-subdirectories (hidden shown)
  "Present the directories actually HIDDEN and SHOWN by one command."
  (cond
   ((not (or hidden shown))
    (emacsvox-dired--submit-text
     "No subdirectories changed"
     '(:role filesystem-listing :filesystem-listing-aspect subdirectory) 'state-change))
   ((and hidden shown)
    (let ((facts '(:role filesystem-listing :events (visibility-changed)
                   :filesystem-listing-aspect subdirectory)))
      (emacsvox-dired--submit-text
       (concat
        (propertize
         (format "%d %s hidden, " (length hidden)
                 (if (cdr hidden) "subdirectories" "subdirectory"))
         emacsvox-aural-object-property 'dired-folded
         emacsvox-aural-facts-property (append facts '(:visibility folded)))
        (propertize
         (format "%d shown" (length shown))
         emacsvox-aural-object-property 'dired-expanded
         emacsvox-aural-facts-property (append facts '(:visibility expanded))))
       facts 'state-change)))
   (t
    (let* ((changed (or hidden shown))
           (directory (car changed))
           (subject
            (if (cdr changed)
                (format "%d subdirectories" (length changed))
              (let* ((path (or (emacsvox-dired--copy-directory directory) directory))
                     (end (length (directory-file-name path)))
                     (size (length (file-name-nondirectory (directory-file-name path))))
                     (name (if (zerop size) path (substring path (- end size) end))))
                (concat "Subdirectory " (emacsvox-speak--copy-content name name))))))
      (emacsvox-dired--present-listing-visibility
       'subdirectory (if hidden 'folded 'expanded)
       (concat subject (if hidden " hidden" " shown")))))))

(defun emacsvox--advice-dired-hide-subdir-around (orig-fun &rest arguments)
  "Compare subdirectory visibility before and after the interactive command."
  (if (not (ems-interactive-p 'dired-hide-subdir))
      (apply orig-fun arguments)
    (let* ((before (mapcar (lambda (entry)
                             (cons (car entry) (dired-subdir-hidden-p (car entry))))
                           dired-subdir-alist))
           (context (emacsvox-aural-capture-context 'dired 'state-change))
           (result (apply orig-fun arguments))
           (emacsvox-aural-submission-context context)
           hidden shown)
      (pcase-dolist (`(,directory . ,was-hidden) before)
        (unless (eq was-hidden (dired-subdir-hidden-p directory))
          (if was-hidden (push directory shown) (push directory hidden))))
      (emacsvox-dired--report-subdirectories hidden shown)
      result)))

(advice-add
 'dired-hide-subdir :around
 #'emacsvox--advice-dired-hide-subdir-around
 '((name . emacsvox)))

(defun emacsvox--advice-dired-hide-all-around
    (orig-fun &rest arguments)
  "Present interactive changes to all Dired subdirectory visibility."
  (if (ems-interactive-p 'dired-hide-all)
      (let* ((hidden-before
              (text-property-any
               (point-min) (point-max) 'invisible 'dired))
             (result (apply orig-fun arguments))
             (visibility (if hidden-before 'expanded 'folded)))
        (emacsvox-dired--present-listing-visibility
         'all-subdirectories visibility
         (if (eq visibility 'folded)
             "All subdirectories hidden"
           "All subdirectories shown"))
        result)
    (apply orig-fun arguments)))

(advice-add
 'dired-hide-all :around
 #'emacsvox--advice-dired-hide-all-around
 '((name . emacsvox)))

(defun emacsvox--advice-dired-revert-buffer-around
    (orig-fun &rest arguments)
  "Present an interactive Dired listing refresh."
  (if
      (and
       (derived-mode-p 'dired-mode)
       (ems-interactive-p 'revert-buffer))
      (let ((result
             (let ((emacsvox-speak-messages nil))
               (apply orig-fun arguments))))
        (emacsvox-dired-label-fields)
        (emacsvox-dired--submit-text
         (emacsvox-dired--buffer-summary)
         (emacsvox-dired-operation-facts 'refresh)
         'state-change 'task-done)
        result)
    (apply orig-fun arguments)))

(advice-add
 'revert-buffer :around
 #'emacsvox--advice-dired-revert-buffer-around
 '((name . emacsvox-dired)))

(emacsvox-dired--define-after-advice
    (dired-next-subdir dired-prev-subdir
     dired-tree-up dired-tree-down dired-up-directory
     dired-goto-file dired-goto-subdir
     dired-next-marked-file dired-prev-marked-file
     dired-next-dirline dired-prev-dirline)
    "Speak the filename."
  (emacsvox-dired-present-current
   'large-movement 'navigation 'focus-entered))

(emacsvox-dired--define-after-advice
    (dired-next-line dired-previous-line)
    "Speak the filename without a redundant movement cue."
  (emacsvox-dired-present-current
   nil 'navigation 'focus-entered))

(emacsvox-dired--define-after-advice
    (dired-maybe-insert-subdir)
    "Speak the filename."
  (emacsvox-dired-present-current
   'select-object 'navigation 'focus-entered))

;; Producing auditory icons:
;; These dired commands do some action that causes a state change:
;; e.g. marking a file, and then change
;; the current selection, ie
;; move to the next line:
;; We speak the line moved to, and indicate the state change
;; with an auditory icon.

(defun emacsvox--advice-dired-mark-around (orig-fun &rest arguments)
  "Present the entry marked by Dired while preserving its next-row speech."
  (emacsvox-dired--marking-around
   orig-fun arguments 'dired-mark 'mark-object 'entry-marked 'marked))

(advice-add 'dired-mark :around
            #'emacsvox--advice-dired-mark-around)

(defun emacsvox--advice-dired-flag-file-deletion-around
    (orig-fun &rest arguments)
  "Present the Dired entry flagged for deletion and then the next row."
  (emacsvox-dired--marking-around
   orig-fun arguments 'dired-flag-file-deletion
   'delete-object 'entry-deletion-flagged 'deletion-flagged))

(advice-add 'dired-flag-file-deletion :around
            #'emacsvox--advice-dired-flag-file-deletion-around)

(defun emacsvox--advice-dired-unmark-around (orig-fun &rest arguments)
  "Present the entry unmarked by Dired and then the newly selected row."
  (emacsvox-dired--marking-around
   orig-fun arguments 'dired-unmark
   'deselect-object 'entry-unmarked))

(advice-add 'dired-unmark :around
            #'emacsvox--advice-dired-unmark-around)

(defun emacsvox--advice-dired-unmark-backward-around (orig-fun &rest arguments)
  "Present marks removed while moving backward through Dired."
  (emacsvox-dired--marking-around
   orig-fun arguments 'dired-unmark-backward 'deselect-object 'entry-unmarked))

(advice-add 'dired-unmark-backward :around
            #'emacsvox--advice-dired-unmark-backward-around)

;;;   labeling fields in the dired buffer:

(defun emacsvox-dired--label-columns (start end labels)
  "Label successive nonblank columns from START to END with LABELS."
  (goto-char start)
  (while (and labels (re-search-forward "[^ \t\n]+" end t))
    (put-text-property (match-beginning 0) (match-end 0)
                       'field-name (pop labels))))

(defun emacsvox-dired--label-date (start end)
  "Label the date and time between START and END in a directory listing."
  (goto-char start)
  (skip-chars-forward " \t" end)
  (setq start (point))
  (goto-char end)
  (skip-chars-backward " \t" start)
  (setq end (point))
  (goto-char start)
  (cond
   ((looking-at (rx (? (= 4 digit) "-") (= 2 digit) "-" (= 2 digit)))
    (put-text-property start (match-end 0) 'field-name "modified on")
    (goto-char (match-end 0))
    (skip-chars-forward " T\t" end)
    (when (< (point) end)
      (put-text-property (point) end 'field-name "modified at")))
   (t
    (let ((day-first (looking-at-p "[0-9]"))
          (year (and (>= (- end start) 5)
                     (string-match-p (rx blank (= 4 digit) eos)
                                     (buffer-substring-no-properties (- end 5) end)))))
      (emacsvox-dired--label-columns
       start end (list (if day-first "modified on" "modified in")
                       (if day-first "modified in" "modified on")
                       (if year "modified in" "modified at")))))))

(defun emacsvox-dired-label-fields-on-current-line ()
  "Label the fields present in the current Dired row."
  (save-excursion
    (save-match-data
      (when-let* ((name (dired-move-to-filename)))
        (dired-move-to-end-of-filename)
        (put-text-property name (point) 'field-name "name")
        (when-let* ((size (emacsvox-dired--size-bounds name)))
          (put-text-property (car size) (cdr size) 'field-name "size")
          (emacsvox-dired--label-date (cdr size) name)
          (beginning-of-line)
          (when (re-search-forward dired-re-perms (car size) t)
            (let* ((permissions (match-beginning 0))
                   (switches (or (and dired-switches-alist
                                      (cdr (assoc-string (dired-current-directory)
                                                         dired-switches-alist)))
                                 dired-actual-switches dired-listing-switches)))
              ;; Some ls implementations put the inode before Dired's padding.
              (goto-char (pos-bol))
              (skip-chars-forward "^0-9" permissions)
              (emacsvox-dired--label-columns
               (point) permissions
               (delq nil (list (when (dired-check-switches switches "i" "inode") "inode")
                               (when (dired-check-switches switches "s" "size") "blocks"))))
              (emacsvox-dired--label-columns
               permissions (car size)
               (delq nil (list "permissions" "links"
                               (unless (dired-check-switches switches "g") "owner")
                               (unless (dired-check-switches switches "[oG]" "no-group")
                                 "group")))))))))))

(defvar-local emacsvox-dired--field-tick nil
  "Buffer modification tick when the listing fields were labelled.")

(defun emacsvox-dired-label-fields ()
  "Label the visible and folded fields of a long Dired listing."
  (interactive)
  (with-silent-modifications
    (save-excursion
      (remove-text-properties (point-min) (point-max) '(field-name nil))
      (goto-char (point-min))
      (dired-goto-next-nontrivial-file)
      (while (not (eobp))
        (emacsvox-dired-label-fields-on-current-line)
        (forward-line 1))))
  (setq emacsvox-dired--field-tick (buffer-chars-modified-tick)))

;; Fixed boundary messages cannot quote the contents of a folded field.
(define-error 'emacsvox-dired--no-previous-field "No previous field" 'user-error)
(define-error 'emacsvox-dired--no-next-field "No next field" 'user-error)

(defun emacsvox-dired--next-field ()
  "Move to the next labelled listing field and read its name and value."
  (interactive)
  (emacsvox-dired--move-field nil))

(defun emacsvox-dired--previous-field ()
  "Move to the previous listing field and read its name and value."
  (interactive)
  (emacsvox-dired--move-field t))

(defun emacsvox-dired--move-field (backward)
  "Visit and announce the adjacent field, going left when BACKWARD."
  ;; Existing listings and noninteractive refreshes can bypass entry advice.
  (unless (eq emacsvox-dired--field-tick (buffer-chars-modified-tick))
    (emacsvox-dired-label-fields))
  (let* ((row-start (pos-bol))
         (row-end (pos-eol))
         ;; ls can place optional columns directly at the start of a row.
         (at-first (and (bolp)
                        (not (memq last-command '(emacsvox-dired--next-field
                                                 emacsvox-dired--previous-field)))
                        (member (get-text-property (point) 'field-name) '("inode" "blocks"))))
         (match (save-excursion
                  (if backward
                      (text-property-search-backward 'field-name nil nil t)
                    (text-property-search-forward 'field-name nil nil (not at-first))))))
    (unless match
      (signal (if backward 'emacsvox-dired--no-previous-field
                'emacsvox-dired--no-next-field) nil))
    (goto-char (prop-match-beginning match))
    ;; Emacs would otherwise move point past a folded details column.
    (when (and dired-hide-details-mode
               (eq (get-char-property (point) 'invisible) 'dired-hide-details-detail))
      (setq disable-point-adjustment t))
    (let* ((field (prop-match-value match))
           (label (concat field " "))
           (kind (intern (string-replace " " "-" field)))
           (facts (list :role 'field :field-kind kind :events '(focus-entered)))
           (end (prop-match-end match))
           (value
            (let ((buffer-invisibility-spec
                   (if (listp buffer-invisibility-spec)
                       (remq 'dired-hide-details-detail buffer-invisibility-spec)
                     buffer-invisibility-spec)))
              (emacsvox-aural-source-substring (point) end))))
      (when (and dired-filename-display-length (equal field "name"))
        (emacsvox-dired--expand-ellipsis value (point) end))
      ;; The label can announce entry into a different row.  The field
      ;; value keeps its own voice without replaying the row's mark cue.
      (unless (<= row-start (point) row-end)
        (add-text-properties
         0 (length label)
         (list emacsvox-aural-object-property 'dired-row
               emacsvox-aural-facts-property (emacsvox-dired-entry-facts 'focus-entered))
         label)
        (add-text-properties
         0 (length value)
         (list emacsvox-aural-object-property 'dired-field
               emacsvox-aural-facts-property facts)
         value)
        (setq facts nil))
      (emacsvox-dired--submit-text (concat label value) facts 'navigation))))

;;;  Additional status speaking commands

(defvar emacsvox-dired-file-cmd-options "-b"
  "Options passed to Unix builtin `file' command.")

(defun emacsvox-dired-show-file-type (&optional file deref-symlinks)
  "Report the type of FILE, following symlinks with a prefix DEREF-SYMLINKS.
In Dired, run the file program with `emacsvox-dired-file-cmd-options'.
In Virtual Dired, use the type recorded on the current row.  A saved
link identifies its target by name only."
  (interactive (list (dired-get-filename t t) current-prefix-arg))
  (let* ((protected (and file (emacsvox-dired--protected-filename)))
         (listed (and file (emacsvox-dired--virtual-p) (equal file (dired-get-filename t t))
                      (plist-get (emacsvox-dired-entry-facts) :entry-kind)))
         (link (and file (not listed) (not deref-symlinks) (file-symlink-p file)))
         (target (and link (emacsvox-dired--protected-filename t))))
    (cond
     ((not file) (emacsvox-dired--present-missing-entry 'file-type))
     (listed
      (let ((type (pcase listed
                    ('directory "directory")
                    ('file "regular file")
                    ('symbolic-link
                     (unless deref-symlinks
                       (if-let* ((name (emacsvox-dired--protected-filename 'listed)))
                           (concat "Symbolic link to " name)
                         "Symbolic link"))))))
        (if type (emacsvox-dired--present-inspection 'file-type type)
          (emacsvox-dired--present-inspection
           'file-type "File type unavailable in this listing" 'warn-user t))))
     ;; Some versions of file print an error and exit successfully.
     ((not (or link (file-exists-p file)))
      (emacsvox-dired--present-inspection
       'file-type (format "Cannot access %s" (or protected file)) 'warn-user t))
     (target
      (emacsvox-dired--present-inspection
       'file-type (format "Symbolic link to %s" target)))
     (t
      (let ((options (split-string-and-unquote emacsvox-dired-file-cmd-options))
            status output)
        (when (and protected (not (member "-b" options)) (not (member "--brief" options)))
          (push "-b" options))
        (when deref-symlinks (push "-L" options))
        (with-temp-buffer
          (setq status (condition-case nil
                           (apply #'call-process "file" nil t nil
                                  (append options (list "--" file)))
                         (file-error nil))
                output (string-trim-right (buffer-string))))
        (if (and (equal status 0) (not (string-empty-p output)))
            (emacsvox-dired--present-inspection 'file-type output)
          (emacsvox-dired--present-inspection
           'file-type
           (if (or protected (string-empty-p output))
               (format "Could not determine file type for %s" (or protected file))
             output)
           'warn-user t)))))))

(defun emacsvox-dired-speak-header-line()
  "Speak the header line of the dired buffer. "
  (interactive)
  (save-excursion
    (goto-char (point-min))
    (forward-line 1)
    ;; The line of totals is optional.
    (when (dired-between-files) (forward-line 1))
    (emacsvox-dired--submit-text
     (string-trim-right
      (emacsvox-aural-source-substring (point-min) (point)))
     '(:role filesystem-listing
       :events (entry-inspected)
       :entry-inspection-kind header)
     'inspection 'section)))

(defun emacsvox-dired--listed-time (kind)
  "Return the time printed in a saved listing if its switches report KIND."
  (save-excursion
    (save-match-data
      (let* ((switches (or dired-actual-switches ""))
             (option (and (string-match
                           (rx (or bos blank) "--time" (or "=" (+ blank)) (group (+ (not blank))))
                           switches)
                          (match-string 1 switches)))
             (field (cond
                     ((member option '("atime" "use" "access")) 'access-time)
                     ((member option '("mtime" "modification")) 'modification-time)
                     ((or option (dired-check-switches switches "c")) nil)
                     ((dired-check-switches switches "u") 'access-time)
                     (t 'modification-time))))
        (when-let* (((eq field kind))
                    (name (dired-move-to-filename))
                    (size (emacsvox-dired--size-bounds name))
                    (value (string-trim (emacsvox-dired--listed-detail (cdr size) name)))
                    ((not (string-empty-p value))))
          (concat (if (eq kind 'access-time) "Last accessed on " "Modified on ") value))))))

(defun emacsvox-dired--inspect-attribute (kind filename accessor describe)
  "Present KIND from FILENAME using ACCESSOR and DESCRIBE, or report failure."
  (cond
   ((not filename) (emacsvox-dired--present-missing-entry kind))
   ((emacsvox-dired--virtual-p)
    (if-let* ((description
               (pcase kind
                 ('permissions
                  (when-let* ((bits (emacsvox-dired--listed-permissions)))
                    (funcall describe bits)))
                 ('size (when-let* ((size (funcall accessor nil))) (funcall describe size)))
                 (_ (emacsvox-dired--listed-time kind)))))
        (emacsvox-dired--present-inspection kind description)
      (emacsvox-dired--present-inspection
       kind (format "%s unavailable in this listing"
                    (pcase kind
                      ('permissions "Permissions") ('size "Size")
                      ('access-time "Access time") (_ "Modification time")))
       'warn-user t)))
   (t
    (if-let* ((attributes (condition-case nil (file-attributes filename)
                             (file-error nil)))
              (value (funcall accessor attributes)))
        (emacsvox-dired--present-inspection kind (funcall describe value))
      (emacsvox-dired--present-inspection
       kind (format "Cannot read file attributes for %s"
                    (or (emacsvox-dired--protected-filename) filename))
       'warn-user t)))))

(defvar-local emacsvox-dired--last-size nil
  "Entry, completion time and optional disk usage for a quick repeat of z.")

(defun emacsvox-dired--spoken-size (number unit)
  "Expand a size NUMBER and UNIT for speech."
  (format "%s %sbyte%s" number
          (pcase (upcase unit)
            ("K" "kilo") ("M" "mega") ("G" "giga")
            ("T" "tera") ("P" "peta") ("E" "exa")
            ("Z" "zetta") ("Y" "yotta") ("R" "ronna") ("Q" "quetta"))
          (if (equal number "1") "" "s")))

(defun emacsvox-dired--size-text (bytes exact)
  "Describe BYTES in spoken units, keeping the byte count when EXACT."
  (if (or exact (< bytes 1024))
      (format "%d byte%s" bytes (if (= bytes 1) "" "s"))
    (apply #'emacsvox-dired--spoken-size
           (split-string (file-size-human-readable bytes nil " ")))))

(defun emacsvox-dired--size-bounds (&optional name)
  "Return bounds of the size preceding Dired's date and filename at NAME."
  (save-excursion
    ;; Searching backwards finds the last digit before the date even when
    ;; a mark, block count or missing owner changes the column numbers.
    (when (and (if name (goto-char name) (dired-move-to-filename))
               (re-search-backward directory-listing-before-filename-regexp (pos-bol) t))
      (skip-chars-backward "^ \t" (pos-bol))
      (let ((start (point)))
        (skip-chars-forward "^ \t" (pos-eol))
        (cons start (point))))))

(defun emacsvox-dired--listed-size (text)
  "Read a byte count or a rounded size in TEXT from a remote listing."
  (cond
   ((or (text-property-not-all 0 (length text) emacsvox-aural-source-invisible-property nil text)
        (text-property-not-all 0 (length text) 'emacsvox-aural--masked-password nil text))
    "hidden text")
   ((string-match-p (rx bos (+ digit) (? "B") eos) text)
    (if (string-match-p "--block-size" (or dired-actual-switches ""))
        (concat text (if (equal text "1") " block" " blocks"))
      (string-to-number text)))
   ((string-match (rx bos (group (+ digit) (? (any ".,") (+ digit)))
                      (group (any "kKMGTPEZYRQ")) eos) text)
    (emacsvox-dired--spoken-size (match-string 1 text) (match-string 2 text)))))

(defun emacsvox-dired--file-size (attributes repeat)
  "Describe ATTRIBUTES or the listed size.  Request exact bytes on REPEAT."
  (let ((size (and attributes (file-attribute-size attributes))) text)
    (when (or (not attributes) (eq size -1))
      (setq size nil)
      (when-let* ((bounds (emacsvox-dired--size-bounds)))
        (let ((buffer-invisibility-spec
               (if (listp buffer-invisibility-spec)
                   (remq 'dired-hide-details-detail buffer-invisibility-spec)
                 buffer-invisibility-spec)))
          (setq text (emacsvox-aural-source-substring (car bounds) (cdr bounds))
                size (emacsvox-dired--listed-size text)))))
    (when size
      (let* ((exact (numberp size))
             (value (if exact (emacsvox-dired--size-text size repeat) size)))
        (concat (cond ((and exact (not attributes)) "Listed size ")
                      (exact "File size ")
                      (repeat "Exact byte count unavailable. Listed size ")
                      (t "Listed size "))
                ;; Conversion to bytes discards the source properties.
                (if (emacsvox-aural--marked-string-p text)
                    (propertize value 'emacsvox-aural--password-source 'hidden)
                  value))))))

(defun emacsvox-dired--disk-usage (filename)
  "Return space used by FILENAME in bytes, or nil if du fails."
  (emacsvox-dired--submit-actions
   (emacsvox-dired-inspection-facts 'size) 'inspection 'progress)
  (with-temp-buffer
    ;; Specify the block size.  The default depends on the host and environment.
    (when (and (equal 0 (condition-case nil
                            (process-file "du" nil t nil "-sk" "--"
                                          (file-local-name filename))
                          (file-error nil)))
               (progn (goto-char (point-min)) (looking-at "[0-9]+[ \t]")))
      (* 1024 (string-to-number (match-string 0))))))

(defun emacsvox-dired-speak-file-size ()
  "Speak the size of the file at point in units such as kilobytes.
Press z again within half a second for the byte count when available.
For a directory, report disk usage measured by du in 1024-byte blocks.
In Virtual Dired, read the size printed on the row.  For a directory
this excludes its contents."
  (interactive)
  ;; Stop obsolete main speech before a potentially slow directory scan.
  (tts-stop)
  (let* ((filename (dired-get-filename nil t))
         (previous emacsvox-dired--last-size)
         (repeat (and previous (eq last-command 'emacsvox-dired-speak-file-size)
                      (equal filename (car previous))
                      (<= 0 (- (float-time) (cadr previous)) 0.5))))
    (setq emacsvox-dired--last-size nil)
    (if (and filename (not (emacsvox-dired--virtual-p)) (file-directory-p filename))
        (let ((name (or (emacsvox-dired--protected-filename)
                        (pcase (dired-get-filename 'no-dir t)
                          ("." "current directory")
                          (".." "parent directory")
                          (name name))))
              (bytes (or (and repeat (caddr previous))
                         (emacsvox-dired--disk-usage filename))))
          (if bytes
              (progn
                (unless repeat
                  (setq emacsvox-dired--last-size (list filename (float-time) bytes)))
                (emacsvox-dired--present-inspection
                 'size (format "%s on disk for %s"
                               (emacsvox-dired--size-text bytes repeat) name)))
            (emacsvox-dired--present-inspection
             'size (format "Could not determine directory size for %s" name)
             'warn-user t)))
      (emacsvox-dired--inspect-attribute
       'size filename (lambda (attributes) (emacsvox-dired--file-size attributes repeat))
       (lambda (description)
         (unless repeat
           (setq emacsvox-dired--last-size (list filename (float-time))))
         description)))))

(defun emacsvox-dired-speak-file-modification-time ()
  "Speak the current file's modification time.
In Virtual Dired this requires a listing that shows modification times."
  (interactive)
  (emacsvox-dired--inspect-attribute
   'modification-time (dired-get-filename nil t) #'file-attribute-modification-time
   (lambda (value)
     (format "Modified on: %s" (format-time-string emacsvox-speak-time-format value)))))

(defun emacsvox-dired-speak-file-access-time ()
  "Speak the current file's access time.
In Virtual Dired this requires a listing that shows access times."
  (interactive)
  (emacsvox-dired--inspect-attribute
   'access-time (dired-get-filename nil t) #'file-attribute-access-time
   (lambda (value)
     (format "Last accessed on %s" (format-time-string emacsvox-speak-time-format value)))))

(defun emacsvox-dired-speak-symlink-target ()
  "Speak the link target on this line, using the saved name in Virtual Dired."
  (interactive)
  (let* ((filename (dired-get-filename nil t))
         (name (and filename (or (emacsvox-dired--protected-filename) filename))))
    (cond
     ((not filename)
      (emacsvox-dired--present-missing-entry 'symbolic-link-target))
     ((emacsvox-dired--virtual-p)
      (if-let* (((eq 'symbolic-link (plist-get (emacsvox-dired-entry-facts) :entry-kind)))
                (target (emacsvox-dired--protected-filename 'listed)))
          (emacsvox-dired--present-inspection
           'symbolic-link-target (concat "Target is " target))
        (emacsvox-dired--present-inspection
         'symbolic-link-target "No link target in this listing" 'warn-user t)))
     ((file-symlink-p filename)
      (emacsvox-dired--present-inspection
       'symbolic-link-target
       (format "Target is %s" (or (emacsvox-dired--protected-filename t)
                                  (file-chase-links filename)))))
     (t
      (emacsvox-dired--present-inspection
       'symbolic-link-target
       (if (file-exists-p filename)
           (format "%s is not a symbolic link" name)
         (format "Cannot access %s" name))
       'warn-user t)))))

(defun emacsvox-dired-speak-file-permissions ()
  "Speak this file's permissions, using the saved mode in Virtual Dired."
  (interactive)
  (emacsvox-dired--inspect-attribute
   'permissions (dired-get-filename nil t) #'file-attribute-modes
   (lambda (value)
     (format "Permissions %s" value))))

;;;   keys
(cl-eval-when (load))

(defun emacsvox-dired-setup-keys ()
  "Add emacsvox keys to dired."
  
  (define-key dired-mode-map "F" 'emacsvox-wizards-find-file-as-root)
  (define-key dired-mode-map "E" 'emacsvox-dired-epub-eww)
  (define-key dired-mode-map (kbd "C-j") 'emacsvox-dired-open-this-file)
  (define-key dired-mode-map (kbd "C-RET") 'emacsvox-dired-open-this-file)
  (define-key dired-mode-map [C-return] 'emacsvox-dired-open-this-file)
  (define-key dired-mode-map "'" 'emacsvox-dired-show-file-type)
  (define-key  dired-mode-map "/" 'emacsvox-dired-speak-file-permissions)
  (define-key  dired-mode-map ";" 'emacsvox-dired-play-duration)
  (define-key  dired-mode-map
               (kbd "M-;") 'emacsvox-m-player-add-dynamic)
  (define-key  dired-mode-map "a" 'emacsvox-dired-speak-file-access-time)
  (define-key dired-mode-map "c" 'emacsvox-dired-speak-file-modification-time)
  (define-key dired-mode-map "z" 'emacsvox-dired-speak-file-size)
  (define-key dired-mode-map "\M-t" 'emacsvox-dired-speak-symlink-target)
  (define-key dired-mode-map "\C-i" 'emacsvox-dired--next-field)
  (dolist (key '("<backtab>" "S-<tab>" "S-TAB"))
    (unless (lookup-key dired-mode-map (kbd key))
      (define-key dired-mode-map (kbd key) #'emacsvox-dired--previous-field)))
  (define-key dired-mode-map  "," 'emacsvox-dired-speak-header-line))

;; Cover existing listings and entry through callers such as `dired-noselect'.
(emacsvox-dired-setup-keys)

;;;  Advice locate:
(defun emacsvox-dired-open-this-directory ()
  "Open directory corresponding to file on current line."
  (interactive)
  (cl-assert (dired-get-filename) t "No file here.")
  (funcall-interactively
   #'dired (file-name-directory    (dired-get-filename))))

(emacsvox-dired--define-after-advice
    (locate locate-with-filter)
    "Speak the Locate results."
  (emacsvox-dired--submit-text
   (emacsvox-dired--line-content)
   '(:role filesystem-listing
     :events (filesystem-listing-opened))
   'state-change 'open-object 'before nil 'replaceable 'lane))
(load "locate" t t)

(cl-declaim (special locate-mode-map))
(define-key locate-mode-map  "j" 'emacsvox-dired-open-this-directory)
(define-key locate-mode-map  (kbd "C-j") 'emacsvox-dired-open-this-file)
(define-key locate-mode-map  [C-return] 'emacsvox-dired-open-this-file)

;;;  Context-sensitive openers:

(defun emacsvox-dired-play-this-media ()
  "Plays media on current line."
  (emacsvox-empv-play-file (dired-get-filename)))

(defun emacsvox-dired-play-this-playlist ()
  "Plays playlist on current line."
  (emacsvox-m-player (dired-get-filename) 'playlist))
(declare-function emacsvox-epub-eww "emacsvox-dired" t)

(defun emacsvox-dired-rpm-query-in-dired ()
  "Run rpm -qi on current dired entry."
  (interactive)
  (unless (eq major-mode 'dired-mode)
    (error "This command should be used in dired mode."))
  (let* ((filename (dired-get-filename))
         (protected (emacsvox-dired--protected-filename))
         (facts
          (append
           (emacsvox-dired-entry-facts 'entry-inspected)
           '(:entry-inspection-kind package)))
         package)
    (with-temp-buffer
      (let ((status (call-process "rpm" nil t nil "-qf" filename)))
        (unless (and (integerp status) (zerop status))
          ;; rpm can echo the entire unprotected path in its diagnostic.
          (if protected
              (user-error "Could not find the package owning %s" protected)
            (user-error "Could not find the package owning %s: %s"
                        filename (string-trim (buffer-string))))))
      (setq package (string-trim (buffer-string))))
    (let ((buffer (get-buffer-create "*RPM Query*")))
      (with-current-buffer buffer
        (let ((inhibit-read-only t))
          (erase-buffer)
          (let ((status (call-process "rpm" nil t nil "-qi" package)))
            (unless (and (integerp status) (zerop status))
              (user-error "Could not query package %s" package)))
          (goto-char (point-min))
          (search-forward "Summary" nil t)
          (beginning-of-line)))
      (pop-to-buffer buffer)
      (emacsvox-dired--submit-text
       (emacsvox-dired--line-content)
       facts 'inspection 'open-object))))

(defconst emacsvox-dired-opener-table
  `(("\\.am$"  emacsvox-amark-file-load)
    ("\\.epub$"  emacsvox-dired-epub-eww)
    ("\\.rpm$" emacsvox-dired-rpm-query-in-dired)
    ("\\.mid$"  emacsvox-dired-midi-play)
    ("\\.xhtml" emacsvox-dired-eww-open)
    ("\\.html" emacsvox-dired-eww-open)
    ("\\.htm" emacsvox-dired-eww-open)
    ("\\.pdf" emacsvox-dired-pdf-open)
    ("\\.md" emacsvox-dired-md-open)
    ("\\.csv" emacsvox-dired-csv-open)
    (,emacsvox-media-extensions emacsvox-dired-play-this-media)
    (,emacsvox-playlist-pattern emacsvox-dired-play-this-playlist))
  "Association of filename extension patterns to Emacsvox handlers.")

(defun emacsvox-dired-open-this-file  ()
  "Smart dired opener. Invokes appropriate Emacsvox handler on
current file in DirEd."
  (interactive)
  (let* ((f (dired-get-filename nil t))
         (ext (and f (file-name-extension f)))
         (case-fold-search t)
         (handler nil))
    (unless f (error "No file here."))
    (when ext
      (setq handler
            (cl-second
             (cl-find
              (format ".%s" ext)
              emacsvox-dired-opener-table
              :key #'car
              :test
              (lambda (extension pattern)
                (string-match pattern extension))))))
    (cond
     ((and handler (fboundp handler))
      (funcall-interactively handler))
     (t (call-interactively #'dired-find-file)))))

(defun emacsvox-dired-eww-open ()
  "Open HTML file on current dired line."
  (interactive)
  (eww-open-file (dired-get-filename)))
(declare-function markdown-preview "markdown-mode" (&optional output))
(defun emacsvox-dired-md-open ()
  "Preview markdown  file on current dired line."
  (interactive)
  (let ((buffer (find-file-noselect  (dired-get-filename))))
    (with-current-buffer buffer
      (markdown-preview))))

(declare-function emacsvox-wizards-pdf-open
                  "emacsvox-wizards" (filename &optional ask-pwd))

(defun emacsvox-dired-pdf-open ()
  "Open PDF file on current dired line."
  (interactive)
  (emacsvox-wizards-pdf-open (dired-get-filename current-prefix-arg)))

(defun emacsvox-dired-midi-play ()
  "Play midi  file on current dired line."
  (interactive)
  (emacsvox-wizards-midi-using-m-score
   (dired-get-filename current-prefix-arg)))

(defun emacsvox-dired-epub-eww ()
  "Open epub on current line  in EWW"
  (interactive)
  ;; `emacsvox-epub-eww' owns destination feedback and expects a Lisp
  ;; filename, not shell-quoted text.
  (emacsvox-epub-eww (dired-get-filename)))

(defun emacsvox-dired-csv-open ()
  "Open CSV file on current dired line."
  (interactive)
  (emacsvox-table-find-csv-file (dired-get-filename current-prefix-arg)))

;;;  Locate results as a play-list:

(defun emacsvox-locate-play-results-as-playlist (&optional shuffle)
  "Treat locate results as a play-list.
Optional interactive prefix arg shuffles playlist."
  (interactive "P")
  
  (cl-assert (eq major-mode 'locate-mode) t "Not in a locate buffer")
  (save-excursion
    (goto-char (point-min))
    (dired-next-line 3)
    (let* ((m3u (make-temp-file "locate-playlist" nil ".m3u"))
           (buff (find-file-noselect m3u))
           (results nil)
           (file (dired-file-name-at-point)))
      (while file
        (push file results)
        (dired-next-line 1)
        (setq file  (dired-file-name-at-point)))
      (setq results (nreverse results))
      (with-current-buffer buff
        (cl-loop
         for f in results do
         (insert (format "%s\n" (expand-file-name f))))
        (save-buffer))
      (emacsvox-dired--submit-message
       (format "%s tracks matching" (length results))
       (emacsvox-dired-operation-facts 'playlist 'started)
       'state-change 'progress)
      (let ((emacsvox-m-player-options
             (if shuffle
                 (append emacsvox-m-player-options (list "-shuffle"))
               emacsvox-m-player-options)))
        (emacsvox-m-player  m3u 'play-list)))))

;;;  Play Duration Using Soxi:

(defun emacsvox-dired--album-duration (directory)
  "Return the MP3 duration of DIRECTORY, `empty' or nil on failure."
  ;; Find calls soxi only for actual files.  Its exit status includes
  ;; failed batches, whose partial totals would otherwise sound complete.
  (with-temp-buffer
    (let* ((status
            (condition-case nil
                (call-process "find" nil '(t nil) nil directory
                              "-name" "*.mp3" "(" "-type" "f" "-o" "-type" "l" ")"
                              "-exec" "soxi" "-TD" "{}" "+")
              (file-error nil)))
           (batches (split-string (buffer-string))))
      (when (equal status 0)
        (cond
         ((null batches) 'empty)
         ((cl-every (lambda (value)
                      (string-match-p "\\`[0-9]+\\(?:\\.[0-9]+\\)?\\'" value))
                    batches)
          (let ((ticks (round (* 100 (apply #'+ (mapcar #'string-to-number batches))))))
            (format "%s.%02d" (format-seconds "%02h:%02m:%02s" (/ ticks 100))
                    (% ticks 100)))))))))

(defun emacsvox-dired-play-duration ()
  "Speak duration of sound files.
If on a file, speak its duration.
If on a directory, speak the total duration of all sound files under
  that directory."
  (interactive)
  
  (cl-assert sox-soxi
             t "This command needs soxi installed.")
  (cl-assert (eq major-mode 'dired-mode)
             t "This command is only available in dired buffers.")
  (let* ((f (dired-get-filename))
         (safe (or (emacsvox-dired--protected-filename) f))
         ;; File name operations drop properties.  Keep the part of
         ;; the original string that identifies the song or album.
         (start (- (length safe) (length (file-name-nondirectory safe))))
         (base (substring safe start (+ start (length (file-name-base safe)))))
         (case-fold-search t))
    (cond
     ((and (not (file-directory-p f))
           (string-match emacsvox-media-extensions f))
      (let (status output)
        (with-temp-buffer
          (setq
           status (condition-case nil (call-process "soxi" nil '(t nil) nil "-d" f)
                    (file-error nil))
           output (string-trim (buffer-string))))
        (if (and (equal status 0) (not (string-empty-p output)))
            (emacsvox-dired--present-inspection
             'duration (format "%s %s" output base) 'select-object nil)
          (emacsvox-dired--present-inspection
           'duration (format "Could not determine duration for %s" safe) 'warn-user t))))
     ((file-directory-p f)
      (let ((total (emacsvox-dired--album-duration f)))
        (emacsvox-dired--present-inspection
         'duration
         (cond ((eq total 'empty) (format "No MP3 files under %s" base))
               (total (format "%s in %s" total base))
               (t (format "Could not determine duration for %s" safe)))
         (if (stringp total) 'select-object 'warn-user)
         (not (stringp total)))))
     (t
      (emacsvox-dired--present-inspection
       'duration "No media on current line" 'warn-user t)))))

;;;  Open Downloads:

(defun emacsvox-dired-downloads ()
  "Open Downloads directory."
  (interactive)
  (funcall-interactively 'dired (expand-file-name "~/Downloads") "-alt"))

;;; Smarter replacement for find-dired wizard:

(defvar ems--find-switches
  '(
    "name" "iname" "path" "ipath" "regexp" "iregexp" "exec" "ok"
    "newer" "anewer" "cnewer" "used" "user" "uid" "nouser"
    "nogroup" "perm" "fstype" "lname" "ilname" "empty" "prune"
    "or" "not" "inum" "atime" "ctime" "mtime" "amin" "mmin"
    "cmin" "size" "type" "maxdepth" "mindepth" "mount" "noleaf" "xdev"
    )
  "Find switches")

;;;###autoload
(defun emacsvox-find-dired ()
  "Prompt for find-dired arguments using context and completion."
  (interactive)
  
  (let ((directory (read-directory-name "Directory:"))
        (f-args nil)
        (arg (completing-read "Switch:" ems--find-switches nil t)))
    (while (not (string= "" arg))
      (cl-pushnew (concat "-" arg) f-args :test #'string=)
      (cl-pushnew (read-string "Value:") f-args)
      (setq arg (completing-read "Switch:" ems--find-switches nil t)))
    (find-dired directory (mapconcat #'identity (nreverse f-args) " "))
    (emacsvox-dired-initialize)
    (emacsvox-dired--submit-text
     (emacsvox-dired--buffer-summary)
     '(:role filesystem-listing
       :events (filesystem-listing-opened))
     'state-change 'open-object nil nil 'replaceable 'lane)))

(provide 'emacsvox-dired)
;;;  emacs local variables

;;; emacsvox-dired.el ends here

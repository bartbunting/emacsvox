;;; emacsvox-aural-source.el --- Aural source boundary -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Emacsvox contributors
;; Maintainer: Emacsvox contributors
;; Keywords: accessibility, multimedia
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

;; Immutable submission context, semantic text properties, source formatting
;; records, and data-only face snapshots captured before speech text enters a
;; scratch buffer.  This module does not compile or queue presentations.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'emacsvox-emoji)
(require 'omnivox-language)
(require 'emacsvox-aural-history)
(require 'emacsvox-aural-schemes)

(cl-defstruct
    (emacsvox-aural-source-run
     (:constructor emacsvox-aural--make-source-run))
  "One source formatting run captured inside an aural object."
  start end facts context icon)

(defvar emacsvox-aural-submission-context nil
  "Dynamically bound source context for the current speech submission.")

(defvar emacsvox-aural--submission-depth 0
  "Dynamic submission depth guarding deferred playback callbacks.")

(defvar emacsvox-aural--submission-failure-cleanups nil
  "Shared cleanup cell for dispatches in the current submission call.")

(defvar emacsvox-aural-submission-facts nil
  "Dynamically bound semantic facts for the current speech submission.")

(defvar emacsvox-aural-submission-module nil
  "Dynamically bound module for the current speech submission.")

(defvar emacsvox-aural-submission-occasion nil
  "Dynamically bound occasion for the current speech submission.")

(defconst emacsvox-aural-submission-lanes
  '(main notification)
  "Supported ownership lanes for complete aural submissions.")

(defvar emacsvox-aural-submission-lane nil
  "Dynamically bound ownership lane for the current aural submission.")

(defconst emacsvox-aural-delivery-policies
  '(ordered replaceable urgent)
  "Supported delivery policies for complete aural submissions.")

(defvar emacsvox-aural-submission-delivery-policy nil
  "Dynamically bound delivery policy for the current aural submission.")

(defvar emacsvox-aural-submission-replacement-key nil
  "Dynamically bound replacement key for the current aural submission.")

(defconst emacsvox-aural-interruption-policies
  '(none lane)
  "Supported onset interruption policies for aural submissions.")

(defvar emacsvox-aural-submission-interruption-policy nil
  "Dynamically bound onset interruption policy for an aural submission.")

(defvar emacsvox-aural-submission-controls-interruption nil
  "Non-nil when the native delivery policy owns speech interruption.

`emacsvox-aural-submit' and `emacsvox-aural-submit-actions' bind this while
their complete transactions are delivered.  Compatibility callers and bare
`tts-speak' calls leave it nil and retain legacy stop-before-speaking
behaviour.")

(defvar-local emacsvox-aural-source-transform-function nil
  "Optional function that transforms source text before aural preparation.

The function receives one nonempty source string and must return a string.
It is intended for mode-specific, presentation-only transformations that must
remain synchronized with the concrete plans frozen by a native submission.")

(defvar emacsvox-aural-source-annotation-functions nil
  "Functions that add presentation properties before source planning.

Each function receives a source string and must return a string.  Annotation
must preserve the visible characters; transformations belong in
`emacsvox-aural-source-transform-function'.")

(defvar emacsvox-aural-ui-interface-buffer)

(defconst emacsvox-aural-facts-property
  'emacsvox-aural-facts
  "Text property holding semantic facts for one formatted text run.")

(defconst emacsvox-aural-positioned-facts-property
  'emacsvox-aural-positioned-facts
  "Text property holding semantic facts anchored inside a formatting run.

Its value is a list of fact plists.  Unlike
`emacsvox-aural-facts-property', this property does not create an object or
speech-run boundary; the planner compiles its presentation at the property's
source position.")

(defconst emacsvox-aural-module-property
  'emacsvox-aural-module
  "Text property overriding the semantic module for one text run.")

(defconst emacsvox-aural-occasion-property
  'emacsvox-aural-occasion
  "Text property overriding presentation occasion for one text run.")

(defconst emacsvox-aural-object-property
  'emacsvox-aural-object
  "Text property explicitly identifying one aural object.

Adjacent text with the same non-nil value belongs to one object even when
run-local semantic or presentation properties change.  Without this property,
the complete submission is one inferred object until semantic facts, module,
occasion, or a new queued icon changes.")

(defconst emacsvox-aural-source-faces-property
  'emacsvox-aural-source-faces
  "Text property holding an authoritative named source-face snapshot.")

(defcustom emacsvox-folded-content-feedback 'automatic
  "How to cue folded text in Org, Markdown, and the table browser.
By default, play the ellipses sound once if the reading skips text.
Also say “Hidden text” for a value that is entirely folded.  Choose
speech or both to hear that phrase at each gap in a value too.

The sound choice omits the phrase while auditory icons are on.
With icons off, a fully folded value always says “Hidden text”.
This setting leaves copying and ordinary line reading unchanged."
  :type '(choice (const :tag "Sound, with words for a fully folded value" automatic)
                 (const :tag "Sound" sound)
                 (const :tag "Speech" speech)
                 (const :tag "Sound and speech" both))
  :group 'emacsvox-aural)

(defconst emacsvox-aural-source-invisible-property
  'emacsvox-aural-source-invisible
  "Text property recording effective source invisibility.

A non-nil value records text hidden by an effective invisible property
or selective display.  The decision survives a change of buffer.")

(defconst emacsvox-aural--source-visibility-captured-property
  'emacsvox-aural--source-visibility-captured
  "Non-nil on text whose effective visibility was captured, including visible text.")

(defvar read-passwd--password-hidden)
(defvar read-passwd--hide-password)

(defvar-local emacsvox-aural--private-completions nil
  "Non-nil when this completion list came from a protected input field.")

(defun emacsvox--password-hidden-p ()
  "Return whether password input is masked in the current minibuffer.
Emacs 30 and 31 use different names for the visibility state.
Treat unknown state as hidden."
  (cond
   ((boundp 'read-passwd--password-hidden) read-passwd--password-hidden)
   ((boundp 'read-passwd--hide-password) read-passwd--hide-password)
   (t t)))

(defun emacsvox-aural--password-input-start ()
  "Return the first protected position in a masked prompt or its list."
  (cond
   (emacsvox-aural--private-completions (point-min))
   ((and (bound-and-true-p read-passwd-mode) (emacsvox--password-hidden-p))
    (minibuffer-prompt-end))))

(defvar emacsvox-aural--separate-choice-masks nil
  "How to separate a candidate's own masks from a field check.
Non-nil ignores a provisional mask on a common prefix.  The value
`confirmed' also ignores the mask of the accepted choice.  The
inserted text still supplies its own masks.")

(defvar emacsvox-aural--concealment-check nil
  "Non-nil when checking what is concealed in the current view.")

(defun emacsvox-aural--marked-at-p (position)
  "Return non-nil if POSITION has a mark to keep out of records."
  (and (<= (point-min) position) (< position (point-max))
       (or (get-char-property position 'secret)
           (get-text-property position 'emacsvox--overlay-secret)
           (get-text-property position 'emacsvox-aural--password-source))
       t))

(defun emacsvox-aural--concealed-at-p (position &optional insertion-end)
  "Check for an actual mask at POSITION, allowing for a new INSERTION-END.
Use the ordinary check so modes with their own concealed text still apply."
  (let ((emacsvox-aural--concealment-check t))
    (emacsvox-aural--password-at-p position insertion-end)))

(defun emacsvox-aural--word-protection (start end)
  "Return the redaction needed for the word between START and END."
  (let (kind)
    (while (and (< start end) (not (eq kind 'concealed-text)))
      (cond ((emacsvox-aural--concealed-at-p start) (setq kind 'concealed-text))
            ((emacsvox-aural--marked-at-p start) (setq kind 'hidden)))
      (setq start (next-char-property-change start end)))
    kind))

(defun emacsvox-aural--password-at-p (position &optional insertion-end)
  "Return whether the character at POSITION belongs to a masked password.
For newly inserted text, check the field at INSERTION-END or just before
POSITION.  EWW uses those positions to identify the field when it updates
the display, which may happen after the command has spoken."
  (and (<= (point-min) position)
       (< position (point-max))
       (or (if emacsvox-aural--concealment-check
               (or (memq (get-text-property position 'emacsvox-aural--password-source)
                         '(concealed concealed-text))
                   (emacsvox-aural--secret-field-p position))
             (or (let ((mask (get-text-property position 'emacsvox-aural--password-source)))
                   (unless (and emacsvox-aural--separate-choice-masks
                                (or (memq mask '(buffer-prefix completion-prefix hidden-prefix))
                                    (and (eq emacsvox-aural--separate-choice-masks 'confirmed)
                                         (eq mask 'completion-default))))
                     mask))
                 (get-text-property position 'emacsvox--overlay-secret)))
           (when-let* ((start (emacsvox-aural--password-input-start)))
             (>= position start))
           (let ((form (or (and insertion-end
                                (get-text-property insertion-end 'eww-form))
                           (and insertion-end (> position (point-min))
                                (get-text-property (1- position) 'eww-form))
                           (get-text-property position 'eww-form))))
             (equal (plist-get form :type) "password")))))

(defun emacsvox-aural--completion-password-at-p (position insertion-end separate-choices)
  "Check POSITION and INSERTION-END with SEPARATE-CHOICES for this call only.
Other integrations extend the two-argument password check to detect
concealed characters, including those under a completion mask."
  (let ((emacsvox-aural--separate-choice-masks separate-choices))
    (or (emacsvox-aural--password-at-p position insertion-end)
        (and (not emacsvox-aural--concealment-check)
             (get-char-property position 'secret)))))

(defun emacsvox-aural--masked-input-p (&optional separate-choices)
  "Return non-nil for a protected field or mark on either side of point.
For SEPARATE-CHOICES each candidate has its own masks.  Ignore a
provisional mask on their common prefix when checking the field.
Use this for edits whose actual range supplies its own visibility."
  (or (emacsvox-aural--password-input-start)
      (cl-some (lambda (pos)
                 (and (<= (point-min) pos) (< pos (point-max))
                      (emacsvox-aural--completion-password-at-p pos nil separate-choices)))
               (list (point) (1- (point))))))

(defun emacsvox-aural--protected-input-p (&optional separate-choices)
  "Return non-nil when feedback could quote masked or hidden input.
Completion and error strings can lose source properties.  Inspect both
sides of point for folds as well as the masks checked by
`emacsvox-aural--masked-input-p' with SEPARATE-CHOICES."
  (or (emacsvox-aural--masked-input-p separate-choices)
      (and (< (point) (point-max)) (invisible-p (point)))
      (and (> (point) (point-min)) (invisible-p (1- (point))))))

(defun emacsvox-aural--completion-range-p (start end)
  "Check that START and END still delimit input in the current buffer.
The previous completion can leave markers in another or a closed buffer."
  (and (or (integerp start)
           (and (markerp start) (eq (marker-buffer start) (current-buffer))))
       (or (integerp end)
           (and (markerp end) (eq (marker-buffer end) (current-buffer))))
       (<= (point-min) start end (point-max))))

(defun emacsvox-aural--masked-completion-p (start end &optional separate-choices)
  "Check the input from START to END for passwords and explicit secrets.
The candidate list has its own visibility.  If the bounds are unknown,
check the field around point.  SEPARATE-CHOICES checks the field
independently of any provisional mask on a shared prefix."
  (or (emacsvox-aural--masked-input-p separate-choices)
      (when (emacsvox-aural--completion-range-p start end)
        (catch 'masked
          (while (< start end)
            (when (emacsvox-aural--completion-password-at-p start nil separate-choices)
              (throw 'masked t))
            (setq start (next-char-property-change start end)))))))

(defun emacsvox-aural--concealed-input-p (&optional start end)
  "Check whether a password field conceals point or input from START to END.
A visible mark can travel with the text for redaction during recording."
  (let ((emacsvox-aural--concealment-check t))
    (emacsvox-aural--masked-completion-p start end)))

(defun emacsvox-aural--selective-ranges (start end)
  "Return spans hidden by selective display in START through END.
A carriage return can hide the start of the requested range.  Numeric
selective display folds lines after a newline, so the first accessible
line stays visible even when indented."
  (save-excursion
    (save-match-data
      (let (ranges)
        (goto-char start)
        (forward-line 0)
        (cond
         ((eq selective-display t)
          (while (search-forward "\r" end t)
            (let ((from (max start (1- (point)))) (to (min end (pos-eol))))
              (when (< from to) (push (cons from to) ranges))
              (goto-char to))))
         ((and (integerp selective-display) (> selective-display 0))
          (while (< (point) end)
            (let ((from (point))
                  (folded (and (not (bobp))
                               (>= (current-indentation) selective-display))))
              (forward-line 1)
              (when folded
                (push (cons (max start from) (min end (point))) ranges))))))
        (nreverse ranges)))))

(defun emacsvox-aural--hidden-end (position limit)
  "Return a position to skip to if text at POSITION is hidden.
Stop at the next visibility change or LIMIT.  Adjacent hidden ranges
can have different causes, so check again there."
  (when (< position limit)
    (cond
     ((invisible-p position)
      (next-single-char-property-change position 'invisible nil limit))
     (selective-display
      (let* ((end (save-excursion (goto-char position) (min limit (pos-bol 2))))
             (range (car (emacsvox-aural--selective-ranges position end))))
        (when (and range (= (car range) position)) (cdr range)))))))

(defun emacsvox-aural--hidden-at-p (position)
  "Whether a property or selective display hides POSITION in this buffer."
  (and (< position (point-max))
       (emacsvox-aural--hidden-end position (1+ position)) t))

(defun emacsvox-aural--invisible-value-p (value)
  "Check whether an `invisible' property VALUE hides text in this buffer.
Wrap a number or marker so `invisible-p' treats it as a tag."
  (and value (invisible-p (if (integer-or-marker-p value) (list value) value))))

(defun emacsvox-aural--string-invisible-p (text position)
  "Check visibility in TEXT at POSITION, preferring a captured source value."
  (or (get-text-property position emacsvox-aural-source-invisible-property text)
      (and (not (get-text-property
                 position emacsvox-aural--source-visibility-captured-property text))
           (emacsvox-aural--invisible-value-p
            (get-text-property position 'invisible text)))))

(defun emacsvox-aural--word-neighbour-p (text position step)
  "Does the next audible character in TEXT need a word separator?
Start at POSITION and move by STEP over folded text."
  (let ((limit (length text)))
    (while (and (<= 0 position) (< position limit)
                (emacsvox-aural--string-invisible-p text position))
      (setq position (+ position step)))
    (and (<= 0 position) (< position limit)
         (or (string-match-p (rx alnum) (char-to-string (aref text position)))
             ;; Adjacent descriptions need just one separator.
             (and (< step 0)
                  (get-text-property position 'emacsvox-aural--masked-password text))))))

(defun emacsvox-aural--replace-property-runs (text property replace &optional words)
  "Replace runs of PROPERTY in TEXT, preserving surrounding text.
REPLACE receives the property value and run length.  A nil result keeps
the original run.  With WORDS, separate spoken descriptions from words."
  (let ((limit (length text)) (offset 0) (end 0) start parts)
    (while (setq start (text-property-not-all end limit property nil text))
      (setq end (next-single-property-change start property text limit))
      (when-let* ((replacement
                   (funcall replace (get-text-property start property text)
                            (- end start))))
        (push (substring text offset start) parts)
        (when (and words (emacsvox-aural--word-neighbour-p text (1- start) -1))
          (push " " parts))
        (push replacement parts)
        (when (and words (emacsvox-aural--word-neighbour-p text end 1))
          (push " " parts))
        (setq offset end)))
    (if parts (apply #'concat (nreverse (cons (substring text offset) parts)))
      text)))

(defun emacsvox-aural--password-mask (length &optional source)
  "Keep LENGTH character positions and the kind of protected SOURCE.
Build fresh text because EWW also stores the value in form properties."
  (propertize (make-string length ?*) 'emacsvox-aural--masked-password
              (cond ((or emacsvox-aural--private-completions (eq source 'completion)) 'completion)
                    ((memq source '(hidden hidden-prefix concealed-text)) 'hidden)
                    (t t))))

(defun emacsvox-aural--secret-field-p (position)
  "Return non-nil when a widget conceals its value at POSITION."
  (and (fboundp 'widget-field-at)
       (or (get-char-property position 'field) (get-char-property position 'secret))
       (let ((field (widget-field-at position)))
         (and (consp field) (widget-get field :secret)))))

(defun emacsvox-aural--mark-visible-secrets (text)
  "Keep the characters in TEXT and mark their runs for redaction.
Never copy the value of a secret property into a presentation.  It
can be the original character behind a widget's displayed mask."
  (let (copy)
    (dolist (property '(secret emacsvox--overlay-secret))
      (let ((end 0) (size (length text)) start)
        (while (setq start (text-property-not-all end size property nil text))
          (setq end (next-single-property-change start property text size))
          (unless copy (setq copy (copy-sequence text)))
          (remove-list-of-text-properties start end (list property) copy)
          (let ((pos start))
            (while (< pos end)
              (let ((next (next-single-property-change
                           pos 'emacsvox-aural--password-source copy end)))
                (unless (get-text-property pos 'emacsvox-aural--password-source copy)
                  (put-text-property pos next 'emacsvox-aural--password-source t copy))
                (setq pos next)))))))
    (or copy text)))

(defun emacsvox-aural--mask-passwords (text &optional start live)
  "Mask protected spans in a copy of TEXT for records.
START gives the source position in a buffer.  For LIVE speech,
keep visible marked words and conceal only actual password fields."
  (let ((input (and start (emacsvox-aural--password-input-start))))
    (if (and input (< input (+ start (length text))))
        (let ((offset (max 0 (- input start))))
          (concat (emacsvox-aural--mask-passwords (substring text 0 offset) nil live)
                  (emacsvox-aural--password-mask (- (length text) offset))))
      (if live
          (setq text (emacsvox-aural--mark-visible-secrets text))
        (dolist (property '(secret emacsvox--overlay-secret))
          (setq text (emacsvox-aural--replace-property-runs
                      text property (lambda (_ length)
                                      (emacsvox-aural--password-mask length))))))
      (setq text
            (emacsvox-aural--replace-property-runs
             text 'emacsvox-aural--password-source
             (lambda (value length)
               (when (or (not live) (memq value '(concealed concealed-text)))
                 (emacsvox-aural--password-mask length value)))))
      (emacsvox-aural--replace-property-runs
       text 'eww-form
       (lambda (form length)
         (when (equal (plist-get form :type) "password")
           (emacsvox-aural--password-mask length)))))))

(defun emacsvox-aural--describe-passwords (text &optional live)
  "Describe masks in TEXT, keeping visible marked values only for LIVE speech."
  (emacsvox-aural--replace-property-runs
   (emacsvox-aural--mask-passwords text nil live) 'emacsvox-aural--masked-password
   (lambda (value _length)
     (pcase value
       ('completion "hidden completion")
       ('hidden "hidden text")
       (_ "hidden password")))
   t))

(defun emacsvox-aural--describe-folds (text)
  "Omit folded spans from captured TEXT and mark the result for one cue.
Call this after removing markup so unused syntax does not signal a fold.
A fully folded value marked `cue-only' still occupies a logical cell."
  (let ((property emacsvox-aural-source-invisible-property))
    (if (not (text-property-not-all 0 (length text) property nil text))
        text
      (let* ((visible (string-trim (emacsvox-aural--replace-property-runs
                                    text property (lambda (_ _length) " "))))
             (full (string-empty-p visible))
             (result
              (cond
               (full (copy-sequence "Hidden text"))
               ((memq emacsvox-folded-content-feedback '(speech both))
                (string-trim (emacsvox-aural--replace-property-runs
                              text property (lambda (_ _length) "Hidden text") t)))
               (t visible))))
        (put-text-property 0 (length result) 'emacsvox-aural--folded
                           (if (and full (eq emacsvox-folded-content-feedback 'sound)
                                    (emacsvox-aural-icons-enabled-p))
                               'cue-only t)
                           result)
        result))))

(defun emacsvox-aural-transform-source-text (text)
  "Apply the current mode-specific source transformation to TEXT."
  (setq text (emacsvox-aural--describe-passwords text t))
  (let ((result
         (if emacsvox-aural-source-transform-function
             (funcall emacsvox-aural-source-transform-function text)
           text)))
    (unless (stringp result)
      (error "Aural source transformation returned non-string: %S" result))
    result))

(defun emacsvox-aural-annotate-source-text (text)
  "Apply registered source annotation functions to TEXT in order."
  (let ((result (emacsvox-aural--describe-passwords text t)))
    (dolist (function emacsvox-aural-source-annotation-functions)
      (setq result (funcall function result))
      (unless (stringp result)
        (error "Aural source annotation returned non-string: %S" result)))
    result))

(defun emacsvox-aural-source-text-property (position property &optional object)
  "Return the actual PROPERTY at POSITION in OBJECT.

Unlike `get-text-property', do not resolve `char-property-alias-alist'.
OBJECT defaults to the current buffer and may also be a string."
  (plist-get (text-properties-at position object) property))

(defun emacsvox-aural-capture-context (&optional module occasion)
  "Capture immutable source context for MODULE and OCCASION."
  (let ((context
         (copy-tree
          (emacsvox-aural-current-context
           (or module emacsvox-aural-submission-module)
           (or
            occasion
            emacsvox-aural-submission-occasion
            'continuous)))))
    (when
        (and
         (boundp 'emacsvox-aural-ui-interface-buffer)
         (or emacsvox-aural-ui-interface-buffer
             ;; Prompts belong to the interface that opened them, including
             ;; candidate navigation and the minibuffer's exit-hook sound.
             (and (minibufferp)
                  (when-let* ((window (minibuffer-selected-window)))
                    (buffer-local-value 'emacsvox-aural-ui-interface-buffer
                                        (window-buffer window)))))
         (not emacsvox-aural-history-record-interface-presentations))
      (setq
       context
       (plist-put context :history-recording-inhibited t)))
    (when-let* ((language (omnivox-language--capture (plist-get context :occasion))))
      (setq context (plist-put context :reading-language language)))
    (plist-put context :emoji-policy (emacsvox-emoji--snapshot))))

(defun emacsvox-aural-delivery-policy-for-occasion (occasion)
  "Return the default complete-submission delivery policy for OCCASION.

Navigation replaces an older pending presentation because only the current
location remains useful.  All other occasions retain submission order unless a
caller explicitly requests another policy."
  (if (eq occasion 'navigation) 'replaceable 'ordered))

(defun emacsvox-aural-interruption-policy-for (lane occasion)
  "Return the default onset interruption policy for LANE and OCCASION."
  (if (and (eq lane 'main) (eq occasion 'navigation)) 'lane 'none))

(defun emacsvox-aural--validate-delivery
    (lane policy replacement-key interruption-policy)
  "Validate LANE, delivery POLICY, REPLACEMENT-KEY, and INTERRUPTION-POLICY."
  (unless (memq lane emacsvox-aural-submission-lanes)
    (error "Unsupported aural submission lane: %S" lane))
  (unless (memq policy emacsvox-aural-delivery-policies)
    (error "Unsupported aural delivery policy: %S" policy))
  (when (and (eq policy 'replaceable) (null replacement-key))
    (error "Replaceable aural delivery requires a replacement key"))
  (unless (memq interruption-policy emacsvox-aural-interruption-policies)
    (error "Unsupported aural interruption policy: %S"
           interruption-policy)))

(cl-defun emacsvox-aural-call-with-submission
    (function
     &key facts context module occasion lane delivery-policy replacement-key
     interruption-policy arguments)
  "Call FUNCTION with ARGUMENTS inside one frozen aural submission.

FACTS, CONTEXT, MODULE, and OCCASION describe the source presentation.  LANE
is `main' or `notification' and defaults to `main'.
DELIVERY-POLICY is `ordered', `replaceable', or `urgent'.  Replaceable
submissions with the same REPLACEMENT-KEY supersede one another before
delivery; the default key is `speaker'.  INTERRUPTION-POLICY is `none' or
`lane'; main-lane navigation defaults to `lane'.  An enclosing submission
remains authoritative so nested compatibility helpers cannot replace more
specific presentation or delivery intent."
  (let* ((outermost (null emacsvox-aural--submission-failure-cleanups))
         (emacsvox-aural--submission-failure-cleanups
          (or emacsvox-aural--submission-failure-cleanups (list nil)))
         (emacsvox-aural--submission-depth (1+ emacsvox-aural--submission-depth))
         (effective-facts
          (or emacsvox-aural-submission-facts facts))
         (effective-module
          (or emacsvox-aural-submission-module module))
         (effective-occasion
          (or emacsvox-aural-submission-occasion occasion 'continuous))
         (effective-lane
          (or emacsvox-aural-submission-lane lane 'main))
         (effective-delivery-policy
          (or
           emacsvox-aural-submission-delivery-policy
           delivery-policy
           (emacsvox-aural-delivery-policy-for-occasion
            effective-occasion)))
         (effective-replacement-key
          (when (eq effective-delivery-policy 'replaceable)
            (or
             (and
              emacsvox-aural-submission-delivery-policy
              emacsvox-aural-submission-replacement-key)
             replacement-key
             'speaker)))
         (effective-interruption-policy
          (or
           emacsvox-aural-submission-interruption-policy
           interruption-policy
           (emacsvox-aural-interruption-policy-for
            effective-lane effective-occasion)))
         (effective-context
          (or
           emacsvox-aural-submission-context
           context
           (emacsvox-aural-capture-context
            effective-module effective-occasion)))
         (emacsvox-aural-submission-facts effective-facts)
         (emacsvox-aural-submission-context effective-context)
         (emacsvox-aural-submission-module effective-module)
         (emacsvox-aural-submission-occasion effective-occasion)
         (emacsvox-aural-submission-lane effective-lane)
         (emacsvox-aural-submission-delivery-policy
          effective-delivery-policy)
         (emacsvox-aural-submission-replacement-key
          effective-replacement-key)
         (emacsvox-aural-submission-interruption-policy
          effective-interruption-policy))
    (emacsvox-aural--validate-delivery
     effective-lane effective-delivery-policy effective-replacement-key
     effective-interruption-policy)
    (let (complete)
      (unwind-protect
          (prog1 (apply function arguments) (setq complete t))
        (when (and outermost (not complete))
          (let ((inhibit-quit t))
            (dolist (cleanup (cdr emacsvox-aural--submission-failure-cleanups))
              (funcall cleanup))))))))

(defun emacsvox-aural-face-names (value)
  "Return ordered named faces explicitly represented by face VALUE.

Anonymous attribute plists contribute only named faces reached through
`:inherit'.  Duplicate names retain their first, strongest position."
  (cl-labels
      ((collect
        (item)
        (cond
         ((and (symbolp item) (facep item)) (list item))
         ((and (stringp item) (facep item))
          (when-let* ((name (intern-soft item)))
            (list name)))
         ((and (proper-list-p item) (keywordp (car item)))
          (collect (plist-get item :inherit)))
         ((proper-list-p item)
          (apply #'append (mapcar #'collect item)))
         (t nil))))
    (delete-dups (collect value))))

(defun emacsvox-aural--source-face-records
    (value source property &optional overlay)
  "Return provenance records for named faces in VALUE.

SOURCE is `overlay' or `text-property', PROPERTY is `face' or
`font-lock-face', and OVERLAY supplies source range and priority metadata."
  (mapcar
   (lambda (face)
     (append
      (list
       :face face
       :source source
       :property property)
      (when overlay
        (list
         :priority (copy-tree (overlay-get overlay 'priority))
         :overlay-start (overlay-start overlay)
         :overlay-end (overlay-end overlay)))))
   (emacsvox-aural-face-names value)))

(defun emacsvox-aural--normalize-source-face-records (records)
  "Deduplicate ordered source-face RECORDS and assign stable order."
  (let (seen result)
    (dolist (record records)
      (let ((face (plist-get record :face)))
        (unless (memq face seen)
          (push face seen)
          (setq
           result
           (append
            result
            (list
             (plist-put
              (copy-tree record) :order (length result))))))))
    result))

(defun emacsvox-aural-capture-source-faces (&optional position buffer)
  "Capture ordered named source faces at POSITION in BUFFER.

Overlay faces are ordered by decreasing Emacs overlay priority, followed by
the explicit `face' and `font-lock-face' text properties.  Within each source,
`face' precedes `font-lock-face'.  Returned provenance is data-only and never
retains an overlay object.  POSITION and BUFFER default to point and the
current buffer."
  (with-current-buffer (or buffer (current-buffer))
    (let ((position (or position (point)))
          records)
      (dolist (overlay (overlays-at position t))
        (dolist (property '(face font-lock-face))
          (when-let* ((value (overlay-get overlay property)))
            (setq
             records
             (append
              records
              (emacsvox-aural--source-face-records
               value 'overlay property overlay))))))
      (dolist (property '(face font-lock-face))
        (when-let* ((value
                     (emacsvox-aural-source-text-property
                      position property)))
          (setq
           records
           (append
            records
            (emacsvox-aural--source-face-records
             value 'text-property property)))))
      (emacsvox-aural--normalize-source-face-records records))))

(defun emacsvox-aural--mark-list-bullets (text start)
  "Mark black-circle list items in the speech copy TEXT from START.
Check the original line even when a selection begins or ends at the circle."
  (when (string-search "●" text)
    (save-excursion
      (save-restriction
        (widen)
        (save-match-data
          (goto-char start)
          (forward-line 0)
          (let ((limit (+ start (length text))))
            (while (re-search-forward
                    (rx line-start (* blank) (* ">" (* blank)) "●") limit t)
              (when (and (> (point) start)
                         (looking-at-p (rx (+ blank) (not (any blank "\n\r")))))
                (let ((end (- (point) start)))
                  (put-text-property (1- end) end 'emacsvox-list-bullet t text))))))))))

(defun emacsvox-aural--live-button (position)
  "Return the active button at POSITION when it needs a generic cue.
Check the same properties as `button-at' without allocating a text
button marker at every change of face."
  (when-let* ((button (get-char-property position 'button)))
    (and (get-char-property position 'category)
         (not (get-char-property position 'emacsvox-aural--inhibit-button-cue))
         button)))

(defun emacsvox-aural--overlay-voice-properties (position)
  "Capture an explicit overlay voice at POSITION in the speech copy.
Keep the underlying voice for muting and for edits that retain text
after the overlay goes away.  Face mappings are resolved separately."
  (when-let* ((overlay (cdr (get-char-property-and-overlay position 'personality)))
              (voice (overlay-get overlay 'personality)))
    (let* ((current (emacsvox-aural-source-text-property position 'personality))
           (mirror (get-text-property position 'emacsvox--overlay-personality))
           (original (if (and (consp mirror) (equal current (car mirror)))
                         (cdr mirror)
                       current)))
      (list 'personality voice 'emacsvox--overlay-personality (cons voice original)))))

(defun emacsvox-aural-source-substring (start end &optional buffer)
  "Copy START through END from BUFFER with source presentation snapshots.

This is the source-boundary counterpart of `buffer-substring'.  It preserves
ordinary text properties and annotates the returned string with ordered,
data-only face provenance, effective invisibility, and effective auditory icons
without changing BUFFER."
  (with-current-buffer (or buffer (current-buffer))
    ;; `buffer-substring' accepts either order.  Walk the same range when
    ;; collecting overlays and attaching their properties to the copy.
    (when (> start end) (cl-rotatef start end))
    (let ((text (buffer-substring start end))
          (position start)
          (folded (and selective-display
                       (emacsvox-aural--selective-ranges start end)))
          previous-snapshot previous-button button-cued)
      (while (< position end)
        (when (and folded (>= position (cdar folded))) (pop folded))
        (let* ((inside (and folded (>= position (caar folded))))
               (limit (cond (inside (cdar folded)) (folded (caar folded)) (t end)))
               (next (next-char-property-change position limit))
               (snapshot
                (emacsvox-aural-capture-source-faces position))
               (frozen-snapshot
                (cond
                 ((null snapshot)
                  (setq previous-snapshot nil))
                 ((equal snapshot previous-snapshot)
                  previous-snapshot)
                 (t
                  (setq previous-snapshot (copy-tree snapshot)))))
               (invisible (get-char-property position 'invisible))
               (effectively-invisible (or inside (invisible-p position)))
               (icon (get-char-property position 'auditory-icon))
               (secret (get-char-property position 'secret))
               (button (emacsvox-aural--live-button position))
               (properties
                (append
                 (emacsvox-aural--overlay-voice-properties position)
                 (when frozen-snapshot
                   (list
                    emacsvox-aural-source-faces-property
                    frozen-snapshot))
                 (when invisible
                   (list 'invisible (copy-tree invisible)))
                 ;; Wid-edit can store the original character in `secret'.
                 (cond
                  ((and (or secret (get-char-property position 'field))
                        (emacsvox-aural--secret-field-p position))
                   '(emacsvox-aural--password-source concealed))
                  ((and secret (not (get-text-property position 'emacsvox-aural--password-source)))
                   '(emacsvox-aural--password-source t)))
                 (list emacsvox-aural--source-visibility-captured-property t
                       emacsvox-aural-source-invisible-property
                       (and effectively-invisible t))
                 (when icon
                   (list 'auditory-icon (copy-tree icon))))))
          (when properties
            (add-text-properties
             (- position start) (- next start)
             properties
             text))
          (unless (eq button previous-button)
            (setq previous-button button button-cued nil))
          ;; Put one cue on the first visible part of this control in
          ;; the requested range.  Keep its action out of the cue.
          (when (and button (not button-cued) (not effectively-invisible)
                     (not (emacsvox-aural--concealed-at-p position)))
            (unless icon
              (let ((offset (- position start)))
                (add-text-properties
                 offset (1+ offset)
                 (list 'auditory-icon 'button 'emacsvox-aural--button-start position)
                 text)))
            (setq button-cued t))
          (setq position next)))
      (emacsvox-aural--mark-list-bullets text start)
      (emacsvox-aural--mask-passwords text start t))))

(defun emacsvox-aural--source-masks (start end &optional buffer)
  "Return the marks from START to END in BUFFER to transfer to a copy.
Keep the source offsets, including for marks supplied by overlays.
Use `emacsvox-aural-source-substring' for reading the actual words."
  (emacsvox-aural--mask-passwords (emacsvox-aural-source-substring start end buffer)))

(defun emacsvox-aural--field-value (text start end)
  "Match EWW's stored TEXT to the field from START to END.
Return the annotated text or nil during a pending edit.  EWW pads
each line of a text area to the requested width."
  (save-excursion
    (goto-char start)
    (catch 'mismatch
      (let (parts)
        (dolist (line (split-string text "\n"))
          (when parts
            (skip-chars-forward " " end)
            (unless (and (< (point) end) (eq (char-after) ?\n))
              (throw 'mismatch nil))
            (forward-char 1))
          (let ((to (+ (point) (length line))))
            (unless (and (<= to end) (equal line (buffer-substring-no-properties (point) to)))
              (throw 'mismatch nil))
            (push (emacsvox-aural-source-substring (point) to) parts)
            (goto-char to)))
        (skip-chars-forward " \n" end)
        (when (= (point) end)
          (string-join (nreverse parts) "\n"))))))

(defun emacsvox-aural--field-property-copy (property value &optional remember)
  "Keep EWW field PROPERTY's VALUE consistent with visible marked input.
EWW stores a plain string even when the field has marks.  Pass the
annotated string to REMEMBER so formatting can use the original
property list.  Otherwise return a copy safe to retain."
  (if-let* (((memq property '(field eww-form)))
            ((consp value))
            (type (plist-get value :type))
            ((and (not (equal type "password"))
                  (member type (bound-and-true-p eww-text-input-types))))
            (text (plist-get value :value))
            ((stringp text)))
      (save-restriction
        (widen)
        (if-let* ((start (text-property-any (point-min) (point-max) 'eww-form value))
                  (end (next-single-property-change start 'eww-form nil (point-max))))
            (let ((input (emacsvox-aural--field-value text start end)))
              (cond
               ((null input) (plist-put (copy-sequence value) :value "Update pending"))
               (remember (funcall remember input) value)
               (t (plist-put (copy-sequence value) :value
                             (substring-no-properties
                              (emacsvox-aural--describe-passwords input))))))
          value))
    value))

(defun emacsvox-aural--string-face-snapshot (text position)
  "Return authoritative source-face records for TEXT at POSITION."
  (or
   (copy-tree
    (get-text-property
     position emacsvox-aural-source-faces-property text))
   (let (records)
     (dolist (property '(face font-lock-face))
       (when-let* ((value
                    (emacsvox-aural-source-text-property
                     position property text)))
         (setq
          records
          (append
           records
           (emacsvox-aural--source-face-records
            value 'text-property property)))))
     (emacsvox-aural--normalize-source-face-records records))))

(defun emacsvox-aural--source-face-names (snapshot)
  "Return ordered names from source-face SNAPSHOT."
  (mapcar
   (lambda (record) (plist-get record :face))
   snapshot))

(defun emacsvox-aural--source-face-summary (snapshot)
  "Return the strongest source identifier represented by SNAPSHOT."
  (when-let* ((record (car snapshot))
              (source (plist-get record :source))
              (property (plist-get record :property)))
    (if (eq source 'overlay)
        (intern (format "overlay-%s" property))
      property)))

(provide 'emacsvox-aural-source)

;;; emacsvox-aural-source.el ends here

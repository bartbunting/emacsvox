;;; emacsvox-aural-transport.el --- Concrete aural transport -*- lexical-binding: t; -*-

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

;; Queue backend-ready ordered actions through speech and sound transports,
;; and expose the immediate and compatibility presentation entry points.

;;; Code:

(require 'cl-lib)
(require 'tts-queue-state)
(require 'json)
(require 'subr-x)
(require 'omnivox-remote)
(require 'emacsvox-aural-concrete)
(require 'emacsvox-aural-timeline-codec)
(require 'emacsvox-aural-compiler)
(require 'emacsvox-aural-history)
(require 'emacsvox-aural-planner)
(require 'emacsvox-aural-source)
(require 'emacsvox-aural-submission)
(require 'emacsvox-aural-schemes)

(declare-function emacsvox-sounds-play-concrete-cue
                  "emacsvox-sounds" (resource sample-id &optional balance))
(declare-function emacsvox-queue-resource
                  "emacsvox-sounds" (resource))
(declare-function omnivox-scale-average-pitch
                  "omnivox-voices" (value))
(declare-function tts--protocol-dispatch "tts-speak" ())
(declare-function tts--dispatch-data-bytes "tts-lifecycle" (value))
(declare-function tts--dispatch-copy-data "tts-lifecycle" (value &optional copy-leaf))
(declare-function tts--dispatch-bind-semantics "tts-lifecycle" (owner semantics))
(declare-function tts--dispatch-owner-semantics-bound "tts-lifecycle" (owner) t)
(declare-function tts--interrupt-process "tts-lifecycle"
                  (process &optional notifications preserved preview))
(declare-function tts--preparation-check "tts-lifecycle" (&optional preparation))
(declare-function tts--preparation-interrupt "tts-lifecycle" (process))
(declare-function tts--preparation-before-delivery "tts-lifecycle" (process))
(declare-function tts--call-with-preparation "tts-lifecycle" (process function &rest arguments))
(declare-function tts--protocol-queue-code "tts-speak" (code))
(declare-function tts--protocol-queue-text "tts-speak" (text))
(declare-function tts--protocol-silence "tts-speak" (duration &optional force))
(declare-function tts--protocol-tone "tts-speak"
                  (pitch duration &optional force))
(declare-function tts--omnivox-program-p "tts-speak" (&optional program))
(declare-function tts--prepare-structured-dispatch
                  "tts-lifecycle"
                  (marker-callback completion-callback semantic-actions))
(declare-function tts-initialize "tts-speak" ())
(declare-function tts-notify-process "tts-speak" ())
(declare-function tts-voice-reset-code "tts-speak" ())

(declare-function tts--preparation-output-guard "tts-lifecycle" (process))

(defvar emacsvox-play-program)
(defvar emacsvox-speak-messages)
(defvar tts-speaker-process)
(defvar tts--marker-event-function)
(defvar tts--tracked-completion-function)
(defvar tts--current-preparation)
(defvar tts--dispatch-origin)
(defvar tts-notify-process)
(defvar emacsvox-aural--current-submission-id)
(defvar emacsvox-aural--presented-plan-collector)
(defvar omnivox--choice-registration-property)

(declare-function omnivox--choice-current-registration "omnivox-voices" (process))
(declare-function omnivox--choice-provenance "omnivox-voices" (snapshot logical))
(declare-function omnivox--choice-tuning-supported-p "omnivox-voices" (process))
(declare-function omnivox--process-supports-p "omnivox-voices" (process feature))
(declare-function omnivox--prepare-choice-dispatch "omnivox-voices" (owner snapshot spans &optional reading-context))
(declare-function emacsvox-aural-replay--attach "emacsvox-aural-replay"
                  (owner snapshot built runs capture associations))
(declare-function omnivox--choice-span-projection "omnivox-choice-codec" (registration logical request balance))
(declare-function omnivox--choice-registration-version "omnivox-voices" (snapshot))
(declare-function omnivox--native-tuning-supported-p "omnivox-voices" (process))
(declare-function omnivox--rich-tones-supported-p "omnivox-voices" (process))
(declare-function omnivox--extended-tones-supported-p "omnivox-voices" (process))
(declare-function omnivox--choice-validate-wire-patch "omnivox-choice-codec" (patch))
(declare-function omnivox--choice-object-keys "omnivox-choice-codec" (object keys))
(declare-function omnivox--choice-string "omnivox-choice-codec" (value maximum &optional nullable empty))
(declare-function omnivox--choice-unsigned "omnivox-choice-codec" (value &optional maximum positive))

(defvar emacsvox-aural--queued-run-leading-pause nil
  "Leading pause retained while queueing one concrete formatting run.")

(cl-defstruct
    (emacsvox-aural--delivery-entry
     (:constructor emacsvox-aural--make-delivery-entry))
  "One server command captured inside a complete delivery transaction."
  process command kind owners queue-description)

(cl-defstruct
    (emacsvox-aural--pending-delivery
     (:constructor emacsvox-aural--make-pending-delivery))
  "One replaceable delivery waiting for an input-idle boundary."
  sequence owner replacement-key entries effects timer transaction-id result)

(defcustom emacsvox-aural-replacement-idle-delay 0.025
  "Seconds of input idle before sending a replaceable presentation.

Each newer transaction with the same speaker and replacement key restarts this
delay.  Ordered and urgent transactions are never delayed."
  :type 'number
  :group 'emacsvox-aural)

(defvar emacsvox-aural--delivery-transaction-active-p nil
  "Non-nil while complete server commands are being collected.")

(defvar emacsvox-aural--delivery-transaction-entries nil
  "Reverse-ordered server commands in the current delivery transaction.")

(defvar emacsvox-aural--delivery-transaction-effects nil
  "Reverse-ordered effects committed after the current transaction is sent.")

(defvar emacsvox-aural--delivery-dispatch-owners nil
  "Inactive or armed dispatch owners captured by the current transaction.")

(declare-function tts--dispatch-write-packet "tts-lifecycle" (process command owners &optional description))
(declare-function tts--dispatch-abandon "tts-lifecycle" (owner &optional status))
(declare-function tts--dispatch-owner-id "tts-lifecycle" (owner))
(declare-function tts--dispatch-owner-published "tts-lifecycle" (owner))
(declare-function tts--dispatch-publish "tts-lifecycle" (owner))
(declare-function tts--preparation-cancel-current "tts-lifecycle" ())
(declare-function tts--preparation-set-queue-guard "tts-lifecycle" (guard))

(defvar emacsvox-aural--delivery-timeline-runs nil
  "Reverse-ordered concrete runs captured for structured delivery.")

(defvar emacsvox-aural--capture-journal nil
  "Reverse-ordered run and original command references in this capture.")
(defvar emacsvox-aural--capture-count 0)
(defvar emacsvox-aural--capture-bytes 0)
(defvar emacsvox-aural--capture-sealed-p nil)
(defvar emacsvox-aural--named-queue-active-p nil)

(defconst emacsvox-aural--queue-limitation-property
  'emacsvox-aural--queue-limitation)

(defvar emacsvox-aural--delivery-entry-kind nil
  "Dynamic origin tag applied to captured delivery entries.")

(defvar emacsvox-aural--structured-runs-recorded-p nil
  "Non-nil when the enclosing run queue already captured structured runs.")

(defvar emacsvox-aural--pending-deliveries
  (make-hash-table :test #'equal)
  "Replaceable server transactions indexed by owner and replacement key.")

(defvar emacsvox-aural--delivery-result nil
  "Private data-only selection and execution facts for the current delivery.
This is not a backend receipt and is never used to decide whether to retry.")

(defvar emacsvox-aural--recording-observer nil
  "Private optional recorder observer; nil during ordinary delivery.")
(defvar emacsvox-aural--recording-error nil
  "Symbol identifying an observer failure, without retaining its arguments.")

(defun emacsvox-aural--recording-event (event &rest values)
  "Observe EVENT and VALUES without letting a recorder error affect speech."
  (condition-case nil
      (apply emacsvox-aural--recording-observer event values)
    (error (setq emacsvox-aural--recording-observer nil
                 emacsvox-aural--recording-error 'observer-error))))

(defun emacsvox-aural--delivery-note (&rest fields)
  "Update explicit FIELDS in the current private delivery result."
  (when emacsvox-aural--delivery-result
    (while fields
      (setf (plist-get emacsvox-aural--delivery-result (pop fields)) (pop fields)))))

(defun emacsvox-aural--log-delivery-result ()
  "Record bounded delivery facts without payloads or live references."
  (when emacsvox-aural--delivery-result
    (when emacsvox-aural--recording-observer
      (emacsvox-aural--recording-event 'outcome))
    (apply #'emacsvox-aural-diagnostic-log-event
           'delivery-outcome (copy-sequence emacsvox-aural--delivery-result))))

(defvar emacsvox-aural--delivery-sequence 0
  "Sequence preserving order across independent replacement keys.")

(defvar emacsvox-aural-last-delivery-failure nil
  "Data-only description of the most recent asynchronous delivery failure.")

(defvar emacsvox-aural-delivery-failed-hook nil
  "Abnormal hook run after an asynchronous delivery failure.

Each function receives the failure plist stored in
`emacsvox-aural-last-delivery-failure'.")

(defconst emacsvox-aural--framed-delivery-process-property
  'emacsvox-aural-framed-delivery
  "Process property enabling complete replaceable transaction framing.")

(defconst emacsvox-aural--structured-timeline-process-property
  'emacsvox-aural-structured-timeline
  "Process property recording the negotiated structured timeline version.")

(defconst emacsvox-aural--relative-rate-process-property
  'emacsvox-aural-relative-rate
  "Process property enabling signed relative rate in timelines.")

(defconst emacsvox-aural--presentation-tone-process-property
  'emacsvox-aural-presentation-tone
  "Process property recording negotiated presentation-tone support.")

(defconst emacsvox-aural--delivery-readiness-process-property
  'emacsvox-aural-delivery-readiness
  "Process property gating aural delivery during server negotiation.")

(defconst emacsvox-aural--presentation-tone-version 1
  "Version of the explicit insert/overlay tone command emitted by Emacsvox.")

(defconst emacsvox-aural--presentation-tone-max-frequency-hz 24000.0
  "Highest frequency accepted by the presentation-tone protocol.")

(defconst emacsvox-aural--presentation-tone-max-duration-ms 60000
  "Longest duration accepted by the presentation-tone protocol.")

(defun emacsvox-aural--call-independent-callback (function &rest arguments)
  "Call FUNCTION with ARGUMENTS in fresh capture state.
Preserve the ambient speech process, including replacements made by FUNCTION."
  (let ((emacsvox-aural--delivery-result nil)
        (tts--current-preparation nil)
        (emacsvox-aural--isolated-letter nil)
        (tts--marker-event-function nil)
        (tts--tracked-completion-function nil)
        (tts--dispatch-origin nil)
        (emacsvox-aural--delivery-transaction-active-p nil)
        (emacsvox-aural--delivery-transaction-entries nil)
        (emacsvox-aural--delivery-transaction-effects nil)
        (emacsvox-aural--delivery-dispatch-owners nil)
        (emacsvox-aural--submission-failure-cleanups nil)
        (emacsvox-aural--delivery-timeline-runs nil)
        (emacsvox-aural--capture-journal nil)
        (emacsvox-aural--capture-count 0)
        (emacsvox-aural--capture-bytes 0)
        (emacsvox-aural--capture-sealed-p nil)
        (emacsvox-aural--delivery-entry-kind nil)
        (emacsvox-aural--structured-runs-recorded-p nil)
        (emacsvox-aural--history-transaction-id nil)
        (emacsvox-aural--history-transaction-runs nil)
        (emacsvox-aural--delivery-history-registrar nil)
        (emacsvox-aural--current-submission-id nil)
        (emacsvox-aural--presented-plan-collector nil)
        (emacsvox-aural-submission-context nil)
        (emacsvox-aural-submission-facts nil)
        (emacsvox-aural-submission-module nil)
        (emacsvox-aural-submission-occasion nil)
        (emacsvox-aural-submission-lane
         (if (and tts-speaker-process (eq tts-speaker-process tts-notify-process))
             'notification 'main))
        (emacsvox-aural-submission-delivery-policy nil)
        (emacsvox-aural-submission-replacement-key nil)
        (emacsvox-aural-submission-interruption-policy nil)
        (emacsvox-aural-submission-controls-interruption nil))
    (apply function arguments)))

(defun emacsvox-aural-enable-framed-delivery (process)
  "Enable complete replaceable transaction framing for PROCESS."
  (process-put
   process emacsvox-aural--framed-delivery-process-property t)
  process)

(defun emacsvox-aural-enable-structured-timeline (process &optional version)
  "Record structured aural timeline VERSION support for PROCESS.

VERSION defaults to 3 for direct callers.  Older versions are recorded only
so an installation mismatch can be reported before Aural semantics are
lowered."
  (setq version (or version 3))
  (unless (memq version '(1 2 3 4 5 6 7))
    (error "Unsupported structured timeline version: %S" version))
  (process-put
   process emacsvox-aural--structured-timeline-process-property version)
  process)

(defun emacsvox-aural-enable-relative-rate (process)
  "Enable signed relative speech-rate fields for PROCESS."
  (process-put process emacsvox-aural--relative-rate-process-property t)
  process)

(defun emacsvox-aural-enable-presentation-tone (process &optional version)
  "Record explicit presentation-tone VERSION support for PROCESS."
  (setq version (or version emacsvox-aural--presentation-tone-version))
  (unless (memq version '(1 2 3))
    (error "Unsupported presentation-tone version: %S" version))
  (process-put
   process emacsvox-aural--presentation-tone-process-property version)
  process)

(defun emacsvox-aural-set-delivery-readiness (process readiness)
  "Set PROCESS aural delivery READINESS.

READINESS is one of `pending', `ready', or `failed'.  Complete aural
transactions are suppressed while readiness is pending.  A ready or failed
process proceeds through ordinary capability validation, so a failed or stale
server still produces the relevant protocol diagnostic."
  (unless (memq readiness '(pending ready failed))
    (error "Invalid aural delivery readiness: %S" readiness))
  (process-put
   process emacsvox-aural--delivery-readiness-process-property readiness)
  process)

(defun emacsvox-aural-delivery-pending-p (process)
  "Return non-nil when PROCESS is still negotiating aural capabilities."
  (and
   (processp process)
   (eq
    (process-get
     process emacsvox-aural--delivery-readiness-process-property)
    'pending)))

(defvar emacsvox-aural--exact-tone-preview nil
  "Non-nil makes unsupported tone previews fail instead of omitting their cue.")

(defvar emacsvox-aural--exact-cue-preview nil
  "Non-nil makes unsupported inserted cue previews fail.")

(defvar emacsvox-aural--inserted-cues nil
  "Inserted cues in the current delivery, paired with exact-preview flags.")

(defun emacsvox-aural--omit-inserted-cues (cues &optional owner)
  "Report CUES omitted from OWNER's delivery, or reject an exact preview."
  (when cues
    (if (seq-some #'cdr cues)
        (user-error "Before speech needs a structured speech timeline; cannot preview this timing")
      (let ((owner (or owner tts-speaker-process)))
        (unless (and (processp owner)
                     (process-get owner 'emacsvox-aural-inserted-cue-warning))
          (when (processp owner)
            (process-put owner 'emacsvox-aural-inserted-cue-warning t))
          (display-warning
           'emacsvox-aural
           "Before-speech earcons omitted: this delivery cannot wait for recorded audio. Speech continues."
           :warning))))))

(defun emacsvox-aural--tone-volume-supported-p ()
  "Return non-nil when the selected worker supports standalone tone gain."
  (and (processp tts-speaker-process)
       (let ((version (process-get tts-speaker-process emacsvox-aural--presentation-tone-process-property)))
         (when emacsvox-aural--recording-observer
           (emacsvox-aural--recording-event 'capability 'presentation-tone-version version))
         (memq version '(2 3)))))

(defun emacsvox-aural--tone-volume-deliverable-p (gain)
  "Validate GAIN and decide whether the selected worker can deliver it."
  (unless (and (numberp gain) (<= 0 gain 1))
    (emacsvox-aural--transport-error "Tone volume must be from 0 to 1: %S" gain))
  (cond ((or (= gain 1) (emacsvox-aural--tone-volume-supported-p)) t)
        (emacsvox-aural--exact-tone-preview
         (user-error "This speech worker lacks richer-tone support; cannot preview tone volume"))))

(defun emacsvox-aural--tone-shape-deliverable-p (shape &optional timeline-version)
  "Validate SHAPE and decide whether this worker can deliver it.
TIMELINE-VERSION, when non-nil, also checks the frozen timeline format."
  (when shape (emacsvox-aural--validate-tone-shape shape))
  (cond ((or (emacsvox-aural--classic-tone-shape-p shape)
             (and (emacsvox-aural--tone-volume-supported-p)
                  (or (null timeline-version) (memq timeline-version '(6 7)))
                  (or (not (emacsvox-aural--extended-tone-shape-p shape))
                      (and (omnivox--extended-tones-supported-p tts-speaker-process)
                           (eql (process-get tts-speaker-process emacsvox-aural--presentation-tone-process-property) 3)
                           (or (null timeline-version) (eql timeline-version 7)))))) t)
        (emacsvox-aural--exact-tone-preview
         (user-error "This speech worker lacks richer-tone support; cannot preview tone shape"))))

(defun emacsvox-aural--tone-shape-wire (shape)
  "Project validated SHAPE to the richer-tone timeline representation."
  (when shape
    (emacsvox-aural--validate-tone-shape shape)
    (append (list :waveform (symbol-name (plist-get shape :waveform)))
            (when (plist-member shape :pulse-width) (list :pulse_width (plist-get shape :pulse-width)))
            (when (plist-member shape :end-frequency-hz) (list :end_frequency_hz (plist-get shape :end-frequency-hz)))
            (when (plist-member shape :envelope-curve) (list :envelope_curve (symbol-name (plist-get shape :envelope-curve))))
            (when-let* ((envelope (plist-get shape :envelope)))
              (list :envelope
                    (list :attack_ms (plist-get envelope :attack-ms)
                          :decay_ms (plist-get envelope :decay-ms)
                          :sustain_level (plist-get envelope :sustain-level)
                          :release_ms (plist-get envelope :release-ms)))))))

(defun emacsvox-aural--tone-shape-command (shape)
  "Return validated SHAPE as standalone tone arguments."
  (when shape (emacsvox-aural--validate-tone-shape shape))
  (concat (symbol-name (or (plist-get shape :waveform) 'sine))
          (if-let* ((envelope (plist-get shape :envelope)))
              (format " adsr %s %s %s %s"
                      (plist-get envelope :attack-ms) (plist-get envelope :decay-ms)
                      (plist-get envelope :sustain-level) (plist-get envelope :release-ms))
            " classic")))

(defun emacsvox-aural--protocol-presentation-tone (pitch duration mode &optional gain shape)
  "Queue a bounded PITCH/DURATION tone using MODE and per-tone GAIN.
GAIN defaults to 1; SHAPE defaults to sine with Classic fades.
Unsupported non-default gain or shape omits the cue.

Use the explicit presentation-tone protocol when the speaker advertises it.
Otherwise lower both modes to the legacy ordered tone command; this preserves
the tone and surrounding speech but cannot preserve overlay timing."
  (unless (memq mode '(insert overlay))
    (emacsvox-aural--transport-error
     "Presentation tone mode must be insert or overlay: %S" mode))
  (unless
      (and
       (numberp pitch)
       (> pitch 0)
       (<= pitch emacsvox-aural--presentation-tone-max-frequency-hz))
    (emacsvox-aural--transport-error
     "Presentation tone frequency must be greater than zero and at most %s Hz: %S"
     emacsvox-aural--presentation-tone-max-frequency-hz pitch))
  (unless
      (and
       (integerp duration)
       (> duration 0)
       (<= duration emacsvox-aural--presentation-tone-max-duration-ms))
    (emacsvox-aural--transport-error
     "Presentation tone duration must be from 1 through %d ms: %S"
     emacsvox-aural--presentation-tone-max-duration-ms duration))
  (setq gain (or gain 1.0))
  (unless (or (emacsvox-aural--classic-tone-shape-p shape) (<= pitch 20000))
    (emacsvox-aural--transport-error "Shaped tone frequency must be at most 20000 Hz"))
  (when (and (emacsvox-aural--tone-volume-deliverable-p gain)
             (emacsvox-aural--tone-shape-deliverable-p shape))
    (let ((version (and (processp tts-speaker-process)
                        (process-get tts-speaker-process
                                     emacsvox-aural--presentation-tone-process-property))))
      (if (memq version '(1 2 3))
          (emacsvox-aural--delivery-send-typed
           tts-speaker-process
           (if (>= version 2)
               (format "emacsvox_tone %d %s %s %d %s %s%s\n" version mode pitch duration gain
                       (emacsvox-aural--tone-shape-command shape)
                       (if (= version 3)
                           (format " %s %s %s" (or (plist-get shape :pulse-width) "-")
                                   (or (plist-get shape :end-frequency-hz) "-")
                                   (or (plist-get shape :envelope-curve) "-")) ""))
             (format "emacsvox_tone 1 %s %s %d\n" mode pitch duration)) 'queue)
        (tts--protocol-tone (max 1 (round pitch)) duration)))))

(defun emacsvox-aural--capture-record (kind value bytes)
  "Retain a bounded journal reference to VALUE of KIND, charging BYTES."
  (tts--preparation-check)
  (when emacsvox-aural--capture-sealed-p
    (tts--preparation-cancel-current)
    (signal 'tts--preparation-cancelled nil))
  (when (or (>= emacsvox-aural--capture-count
                 (+ emacsvox-aural--timeline-max-spans
                    emacsvox-aural--timeline-max-actions 128))
            (> (+ emacsvox-aural--capture-bytes bytes)
               emacsvox-aural--timeline-aggregate-max-bytes))
    (tts--preparation-cancel-current)
    (emacsvox-aural--transport-error "Speech capture capacity is exhausted"))
  (push (cons kind value) emacsvox-aural--capture-journal)
  (cl-incf emacsvox-aural--capture-count)
  (cl-incf emacsvox-aural--capture-bytes bytes))

(defun emacsvox-aural--capture-delivery-entry (entry)
  "Capture original command ENTRY and its exact position in the journal."
  (emacsvox-aural--capture-record
   'entry entry (+ (string-bytes (emacsvox-aural--delivery-entry-command entry))
                   (if (emacsvox-aural--delivery-entry-queue-description entry)
                       tts-queue--metadata-bytes 0)))
  (push entry emacsvox-aural--delivery-transaction-entries))

(defun emacsvox-aural-delivery-send (process command &optional kind)
  "Send COMMAND to PROCESS through the current delivery transaction.

KIND may be `stop'.  Stops are delivery control rather than presentation
payload, so they remain immediate and cannot accumulate behind idle delivery."
  (emacsvox-aural--delivery-submit process command kind nil))

(defun emacsvox-aural--delivery-send-typed (process command effects &optional kind guard own-stop)
  "Submit constructor COMMAND with private EFFECTS and existing delivery KIND."
  (emacsvox-aural--delivery-submit
   process command kind (tts-queue--describe command effects) guard own-stop))

(defun emacsvox-aural--delivery-submit (process command kind description &optional guard own-stop)
  "Capture or send COMMAND with its exact private DESCRIPTION."
  (if (and emacsvox-aural--delivery-transaction-active-p (not (eq kind 'stop)))
      (emacsvox-aural--capture-delivery-entry
       (emacsvox-aural--make-delivery-entry
        :process process :command command :queue-description description
        :kind (or kind emacsvox-aural--delivery-entry-kind)))
    (tts-queue--send process command description nil guard own-stop)))

(defun emacsvox-aural--extended-tone-frame-projection (fields)
  "Validate version-three FIELDS and project only for legacy frame checking."
  (condition-case nil
      (when (memq (length fields) '(10 14))
        (let* ((adsr (equal (nth 6 fields) "adsr"))
               (tail (nthcdr (- (length fields) 3) fields))
               (number (lambda (value)
                         (unless (emacsvox-aural--legacy-frame-float-p value) (error "Invalid number"))
                         (string-to-number value)))
               (shape (list :waveform (intern (nth 5 fields)))))
          (unless (and (member (nth 1 fields) '("insert" "overlay"))
                       (<= 0 (funcall number (nth 4 fields)) 1)
                       (or (and (not adsr) (= (length fields) 10) (equal (nth 6 fields) "classic"))
                           (and adsr (= (length fields) 14)))) (error "Invalid tone"))
          (when adsr
            (unless (cl-every (lambda (s) (emacsvox-aural--legacy-frame-uint-p s 60000))
                             (list (nth 7 fields) (nth 8 fields) (nth 10 fields))) (error "Invalid times"))
            (setq shape (plist-put shape :envelope
                                   (list :attack-ms (string-to-number (nth 7 fields))
                                         :decay-ms (string-to-number (nth 8 fields))
                                         :sustain-level (funcall number (nth 9 fields))
                                         :release-ms (string-to-number (nth 10 fields))))))
          (unless (equal (nth 0 tail) "-") (setq shape (plist-put shape :pulse-width (funcall number (nth 0 tail)))))
          (unless (equal (nth 1 tail) "-") (setq shape (plist-put shape :end-frequency-hz (funcall number (nth 1 tail)))))
          (unless (equal (nth 2 tail) "-") (setq shape (plist-put shape :envelope-curve (intern (nth 2 tail)))))
          (emacsvox-aural--validate-tone-shape shape)
          (unless (or (emacsvox-aural--classic-tone-shape-p shape) (<= (funcall number (nth 2 fields)) 20000))
            (error "Invalid frequency"))
          (list "1" (nth 1 fields) (nth 2 fields) (nth 3 fields))))
    (error nil)))

(defun emacsvox-aural--legacy-frame-float-p (value)
  "Return non-nil for a finite decimal VALUE representable by the server."
  (and value
       (string-match-p
        "\\`[+-]?\\(?:[0-9]+\\(?:\\.[0-9]*\\)?\\|\\.[0-9]+\\)\\(?:[eE][+-]?[0-9]+\\)?\\'"
        value)
       (<= (abs (string-to-number value)) 3.4028234e38)))

(defun emacsvox-aural--legacy-frame-uint-p (value maximum)
  "Return non-nil for an unsigned decimal VALUE at most MAXIMUM."
  (and value (string-match-p "\\`[+]?[0-9]+\\'" value)
       (<= (string-to-number value) maximum)))

(defun emacsvox-aural--legacy-frame-resource-p (argument)
  "Check ARGUMENT's quoted resource escapes without evaluating a Tcl word."
  (and argument
       (or (not (string-prefix-p "\"" argument))
           (and (>= (length argument) 2) (string-suffix-p "\"" argument)
                (let ((index 1) (end (1- (length argument))) (valid t))
                  (while (and valid (< index end))
                    (when (= (aref argument index) ?\\)
                      (cl-incf index)
                      (cond
                       ((>= index end) (setq valid nil))
                       ((memq (aref argument index) '(?\\ ?\" ?$ ?\[ ?n ?r ?t)))
                       ((= (aref argument index) ?u)
                        (let ((digits (and (< (+ index 4) end)
                                           (substring argument (1+ index) (+ index 5)))))
                          (setq valid
                                (and digits
                                     (string-match-p "\\`[0-9a-fA-F]\\{4\\}\\'" digits)
                                     (let ((scalar (string-to-number digits 16)))
                                       (and (> scalar 0)
                                            (not (<= #xd800 scalar #xdfff)))))))
                        (cl-incf index 4))
                       (t (setq valid nil))))
                    (cl-incf index))
                  valid)))))

(defun emacsvox-aural--legacy-frame-command-p (line)
  "Validate one LINE against the existing Omnivox legacy frame grammar.
This checks framing eligibility only; it does not infer inline voice semantics."
  (let ((case-fold-search nil))
    (when (string-match "\\`\\([a-z_]+\\)\\(?:[ \t]+\\(.*\\)\\)?\\'" line)
      (let ((name (match-string 1 line)) (args (match-string 2 line)))
        (when (and args (string-prefix-p "{" args) (string-suffix-p "}" args))
          (setq args (substring args 1 -1)))
        (let ((fields (and args (split-string args "[ \t]+" t))))
          (pcase name
            ((or "q" "c") (not (null args)))
            ("d" (null args))
            ("a" (emacsvox-aural--legacy-frame-resource-p args))
            ("sh" (emacsvox-aural--legacy-frame-uint-p args 4294967295))
            ((or "t" "emacsvox_tone")
             (when (and (equal name "emacsvox_tone") (equal (car fields) "3"))
               (setq fields (emacsvox-aural--extended-tone-frame-projection fields)))
             (when (and (equal name "emacsvox_tone") (equal (car fields) "2"))
               (setq fields
                     (when (and (memq (length fields) '(7 11))
                                (member (nth 1 fields) '("insert" "overlay"))
                                (emacsvox-aural--legacy-frame-float-p (nth 4 fields))
                                (<= 0 (string-to-number (nth 4 fields)) 1)
                                (member (nth 5 fields) '("sine" "triangle" "square"))
                                (or (and (= (length fields) 7) (equal (nth 6 fields) "classic"))
                                    (and (= (length fields) 11) (equal (nth 6 fields) "adsr")
                                         (cl-every (lambda (s) (emacsvox-aural--legacy-frame-uint-p s 60000))
                                                   (list (nth 7 fields) (nth 8 fields) (nth 10 fields)))
                                         (emacsvox-aural--legacy-frame-float-p (nth 9 fields))
                                         (<= 0 (string-to-number (nth 9 fields)) 1)))
                                (or (and (equal (nth 5 fields) "sine") (equal (nth 6 fields) "classic"))
                                    (<= (string-to-number (nth 2 fields)) 20000)))
                       (list "1" (nth 1 fields) (nth 2 fields) (nth 3 fields)))))
             (when (equal name "emacsvox_tone")
               (unless (and (equal (car fields) "1")
                            (member (cadr fields) '("insert" "overlay")))
                 (setq fields nil))
               (setq fields (cddr fields)))
             (and (= (length fields) 2)
                  (emacsvox-aural--legacy-frame-float-p (car fields))
                  (< 0 (string-to-number (car fields)))
                  (<= (string-to-number (car fields)) 24000)
                  (emacsvox-aural--legacy-frame-uint-p (cadr fields) 60000)
                  (< 0 (string-to-number (cadr fields)))))
            ("tts_set_punctuation_profile"
             (and args (string-match-p "\\`[a-z][a-z0-9_-]\\{0,31\\}\\'" args)
                  (not (member args '("none" "some" "all")))))
            ("tts_set_punctuations" (member args '("none" "some" "most" "all")))
            ("tts_split_caps" (member args '("0" "1")))
            ("tts_set_capitalization_presentation"
             (member args '("none" "spoken" "tone" "spoken-tone" "custom")))
            ("tts_sync_state"
             (and (= (length fields) 4)
                  (member (nth 0 fields) '("none" "some" "most" "all"))
                  (member (nth 1 fields) '("0" "1"))
                  (member (nth 2 fields) '("0" "1"))
                  (emacsvox-aural--legacy-frame-float-p (nth 3 fields))))
            ((or "tts_set_speech_rate" "tts_set_character_scale"
                 "tts_set_pitch_multiplier" "tts_set_sound_volume"
                 "tts_set_tone_volume" "tts_set_voice_volume")
             (emacsvox-aural--legacy-frame-float-p args))
            ("tts_set_voice" (and args (not (string-empty-p args))))
            ("tts_set_speech_channel" (member args '("left" "right" "both")))
            ((or "tts_set_notification_channel" "set_lang" "set_next_lang"
                 "set_previous_lang" "set_preferred_lang") t)
            (_ nil)))))))

(defun emacsvox-aural--validate-legacy-frame (payload)
  "Reject unsupported or incomplete legacy frame PAYLOAD before interruption."
  (let ((lines (split-string payload "[\r\n]+" t "[ \t]+")))
    (unless (and (<= (string-bytes (encode-coding-string payload 'utf-8 t))
                     emacsvox-aural--timeline-frame-max-bytes)
                 (<= (length lines) 4096)
                 (equal (car (last lines)) "d")
                 (= 1 (cl-count "d" lines :test #'equal))
                 (cl-every #'emacsvox-aural--legacy-frame-command-p lines))
      (emacsvox-aural--transport-error
       "Legacy replacement requires one complete supported frame ending in one plain dispatch"))))

(defun emacsvox-aural--framed-delivery-entries
    (owner generation entries)
  "Frame replaceable ENTRIES for OWNER at GENERATION when supported."
  (if
      (and
       generation
       (not
        (cl-some
         (lambda (entry)
           (memq (emacsvox-aural--delivery-entry-kind entry) '(structured framed)))
         entries))
       (processp owner)
       (process-get
        owner emacsvox-aural--framed-delivery-process-property)
       (cl-every
        (lambda (entry)
          (eq owner (emacsvox-aural--delivery-entry-process entry)))
        entries))
      (let* ((payload
              (car (tts-queue--packet
                    (mapcar #'emacsvox-aural--delivery-entry-command entries)
                    (mapcar #'emacsvox-aural--delivery-entry-queue-description
                            entries))))
             (_ (emacsvox-aural--validate-legacy-frame payload))
             (encoded
              (base64-encode-string
               (encode-coding-string payload 'utf-8 t) t))
             (command (format "emacsvox_tx %d {%s}\n" generation encoded)))
        (list
         (emacsvox-aural--make-delivery-entry
          :process owner :kind 'framed
          :owners (delete-dups
                   (apply #'append
                          (mapcar #'emacsvox-aural--delivery-entry-owners entries)))
          :command command :queue-description (tts-queue--describe command 'frame))))
    entries))

(defun emacsvox-aural--delivery-process-name (process)
  "Return a diagnostic name for PROCESS without requiring a live process."
  (if (processp process)
      (process-name process)
    (format "%s" process)))

(defun emacsvox-aural--record-delivery-failure
    (reason process owner generation transaction-id &optional error-data)
  "Record one delivery failure for PROCESS and return nil.

REASON identifies the failure category.  OWNER, GENERATION and TRANSACTION-ID
identify the logical delivery.  ERROR-DATA is the caught Lisp condition, when
one was signalled."
  (let ((failure
         (list
          :time (current-time)
          :reason reason
          :process-name (emacsvox-aural--delivery-process-name process)
          :owner-name
          (and owner (emacsvox-aural--delivery-process-name owner))
          :process-generation
          (and
           (processp process)
           (process-get process 'tts--speech-process-generation))
          :generation generation
          :transaction-id transaction-id
          :condition (car-safe error-data)
          :error-message
          (and error-data (emacsvox-aural--feedback-error-text error-data)))))
    (emacsvox-aural--delivery-note
     :failure-reason reason
     :disposition (if (eq (plist-get emacsvox-aural--delivery-result :write-status) 'uncertain)
                      'ambiguous 'rejected))
    (setq emacsvox-aural-last-delivery-failure failure)
    (condition-case hook-error
        (emacsvox-aural--call-independent-callback
         #'run-hook-with-args 'emacsvox-aural-delivery-failed-hook failure)
      (error
       (let ((emacsvox-speak-messages nil))
         (message
          "Emacsvox delivery failure hook failed: %s"
          (emacsvox-aural--feedback-error-text hook-error)))))
    ;; Always display the diagnostic.  Retrying the failed process here
    ;; can replace the original failure or start a new speech server.
    (emacsvox-aural--call-independent-callback
     (lambda ()
       (let ((emacsvox-aural-submission-lane 'notification)
             (emacsvox-speak-messages
              (and (bound-and-true-p emacsvox-speak-messages)
                   (processp tts-notify-process)
                   (not (eq process tts-notify-process))
                   (eq (tts-notify-process) tts-notify-process))))
         (message
          "Emacsvox discarded speech delivery to %s: %s"
          (plist-get failure :process-name)
          (or (plist-get failure :error-message) reason)))))
    nil))

(defun emacsvox-aural--write-delivery-packet (process packet owners)
  "Write PACKET for PROCESS and OWNERS while observing the exact attempt."
  (let ((tts-queue--write-observation (list 'not-attempted process (car packet)))
        completed)
    (emacsvox-aural--delivery-note :stage 'write)
    (unwind-protect
        (progn
          (if owners
              (tts--dispatch-write-packet process (car packet) owners (cdr packet))
            (tts-queue--send process (car packet) (cdr packet) nil
                             (tts--preparation-output-guard process)))
          (setq completed t)
          (emacsvox-aural--delivery-note :write-status 'succeeded))
      (when (and (not completed) (eq (car tts-queue--write-observation) 'attempted))
        (emacsvox-aural--delivery-note :write-status 'uncertain)))))

(defun emacsvox-aural--send-delivery-entries
    (entries &optional owner generation transaction-id)
  "Send ordered delivery ENTRIES, combining adjacent writes per process.

Return non-nil when every entry was sent to a live process."
  (tts--preparation-check)
  (setq
   entries
   (emacsvox-aural--framed-delivery-entries
    owner generation entries))
  (let ((sent t)
        current-process commands descriptions dispatch-owners)
    (cl-labels
        ((flush
           ()
           (when (and sent current-process)
             (tts--preparation-check)
             (if
                 (and
                  (processp current-process)
                  (not (process-live-p current-process)))
                 (progn
                   (setq sent nil)
                   (emacsvox-aural--record-delivery-failure
                    'process-not-live current-process owner generation
                    transaction-id))
               (condition-case error-data
                   (let ((packet (tts-queue--packet (nreverse commands) (nreverse descriptions))))
                     (emacsvox-aural--write-delivery-packet
                      current-process packet (delete-dups (nreverse dispatch-owners))))
                 (tts--preparation-cancelled
                  (signal (car error-data) (cdr error-data)))
                 (error
                  (setq sent nil)
                  (emacsvox-aural--record-delivery-failure
                   'process-send-error current-process owner generation
                   transaction-id error-data)))))
           (setq current-process nil commands nil descriptions nil dispatch-owners nil)))
      (dolist (entry entries)
        (let ((process (emacsvox-aural--delivery-entry-process entry))
              (command (emacsvox-aural--delivery-entry-command entry)))
          (unless (eq process current-process)
            (flush)
            (setq current-process process))
          (dolist (dispatch (emacsvox-aural--delivery-entry-owners entry))
            (push dispatch dispatch-owners))
          (push (emacsvox-aural--delivery-entry-queue-description entry) descriptions)
          (push command commands)))
      (flush))
    sent))

(defun emacsvox-aural--commit-delivery-effects (effects)
  "Run forward-ordered delivery EFFECTS."
  (emacsvox-aural--delivery-note :stage 'effects)
  (dolist (effect effects)
    (tts--preparation-check)
    (funcall effect)))

(defun emacsvox-aural--notify-plan-presented (plan)
  "Notify presentation observers of PLAN without losing a written owner.
Contain each observer's ordinary errors; Stop and nonlocal exits retain their
meaning.  Keep publication after observers so an explicit Stop can cancel it."
  (run-hook-wrapped
   'emacsvox-aural-plan-presented-hook
   (lambda (observer)
     (condition-case error-data
         (funcall observer plan)
       (tts--preparation-cancelled
        (signal (car error-data) (cdr error-data)))
       (error
        ;; Do not speak this report through the same faulty observer.
        (let ((text (emacsvox-aural--feedback-error-text error-data))
              (emacsvox-speak-messages nil))
          (emacsvox-aural-diagnostic-log-event
           'presentation-observer-error :condition (car error-data) :error-message text)
          (message "Emacsvox presentation observer failed: %s" text))))
     ;; A non-nil observer return must not stop the rest of this abnormal hook.
     nil)))

(defun emacsvox-aural--defer-delivery-effect (effect)
  "Commit EFFECT after the current packet is sent, or immediately outside one."
  (if emacsvox-aural--delivery-transaction-active-p
      (push effect emacsvox-aural--delivery-transaction-effects)
    (funcall effect)))

(defun emacsvox-aural--pending-delivery-table-key
    (owner replacement-key)
  "Return the scheduler table key for OWNER and REPLACEMENT-KEY."
  (list owner replacement-key))

(defun emacsvox-aural--deliver-pending (table-key)
  "Deliver and remove the pending transaction at TABLE-KEY."
  (when-let* ((pending
               (gethash table-key emacsvox-aural--pending-deliveries)))
    (remhash table-key emacsvox-aural--pending-deliveries)
    (setf (emacsvox-aural--pending-delivery-timer pending) nil)
    (let ((emacsvox-aural--delivery-result (emacsvox-aural--pending-delivery-result pending)))
      (emacsvox-aural--delivery-note :stage 'admission :disposition nil)
      (unwind-protect
          (condition-case error-data
              (when (emacsvox-aural--send-delivery-entries
                     (emacsvox-aural--pending-delivery-entries pending)
                     (emacsvox-aural--pending-delivery-owner pending)
                     (emacsvox-aural--pending-delivery-sequence pending)
                     (emacsvox-aural--pending-delivery-transaction-id pending))
                (emacsvox-aural--commit-delivery-effects
                 (emacsvox-aural--pending-delivery-effects pending))
                (emacsvox-aural--delivery-note :disposition 'written))
            (error
             (emacsvox-aural--delivery-note
              :disposition (pcase (plist-get emacsvox-aural--delivery-result :write-status)
                             ('succeeded 'failed-after-write)
                             ('uncertain 'ambiguous)
                             (_ 'rejected))
              :failure-reason (car error-data))
             (signal (car error-data) (cdr error-data))))
        (unless (plist-get emacsvox-aural--delivery-result :disposition)
          (emacsvox-aural--delivery-note :disposition 'aborted))
        (emacsvox-aural--log-delivery-result)))))

(defun emacsvox-aural--pending-delivery-keys
    (owner &optional replacement-key)
  "Return pending scheduler keys for OWNER and optional REPLACEMENT-KEY."
  (let (keys)
    (maphash
     (lambda (table-key pending)
       (when
           (and
            (eq
             owner
             (emacsvox-aural--pending-delivery-owner pending))
            (or
             (null replacement-key)
             (equal
              replacement-key
              (emacsvox-aural--pending-delivery-replacement-key
               pending))))
         (push table-key keys)))
     emacsvox-aural--pending-deliveries)
    (sort
     keys
     :key
     (lambda (table-key)
       (emacsvox-aural--pending-delivery-sequence
        (gethash table-key emacsvox-aural--pending-deliveries))))))

(defun emacsvox-aural-cancel-pending-deliveries
    (owner &optional replacement-key)
  "Discard pending deliveries for OWNER and optional REPLACEMENT-KEY."
  (dolist
      (table-key
       (emacsvox-aural--pending-delivery-keys owner replacement-key))
    (when-let* ((pending (gethash table-key emacsvox-aural--pending-deliveries)))
      (when-let* ((timer (emacsvox-aural--pending-delivery-timer pending)))
        (cancel-timer timer))
      (let ((emacsvox-aural--delivery-result (emacsvox-aural--pending-delivery-result pending)))
        (emacsvox-aural--delivery-note :disposition 'cancelled)
        (emacsvox-aural--log-delivery-result)))
    (remhash table-key emacsvox-aural--pending-deliveries)))

(defun emacsvox-aural-flush-pending-deliveries
    (owner &optional replacement-key)
  "Send pending deliveries for OWNER and optional REPLACEMENT-KEY now."
  (dolist
      (table-key
       (emacsvox-aural--pending-delivery-keys owner replacement-key))
    (when-let* ((pending
                 (gethash table-key emacsvox-aural--pending-deliveries))
                (timer (emacsvox-aural--pending-delivery-timer pending)))
      (cancel-timer timer))
    (emacsvox-aural--deliver-pending table-key)))

(defun emacsvox-aural--schedule-replaceable-delivery
    (owner replacement-key entries effects generation)
  "Schedule ENTRIES and EFFECTS for OWNER, replacing older keyed work."
  (let* ((table-key
          (emacsvox-aural--pending-delivery-table-key
           owner replacement-key))
         (pending
          (emacsvox-aural--make-pending-delivery
           :sequence generation
           :owner owner
           :replacement-key replacement-key
           :entries entries
           :effects effects
           :transaction-id emacsvox-aural--history-transaction-id
           :result emacsvox-aural--delivery-result)))
    (let (complete)
      (unwind-protect
          (progn
            (tts--preparation-check)
            (puthash table-key pending emacsvox-aural--pending-deliveries)
            (setf (emacsvox-aural--pending-delivery-timer pending)
                  (run-with-idle-timer
                   emacsvox-aural-replacement-idle-delay nil
                   #'emacsvox-aural--deliver-pending table-key))
            (tts--preparation-check)
            (setq complete t))
        (unless complete
          (when-let* ((timer (emacsvox-aural--pending-delivery-timer pending)))
            (cancel-timer timer))
          (when (eq pending (gethash table-key emacsvox-aural--pending-deliveries))
            (remhash table-key emacsvox-aural--pending-deliveries)))))))

(defun emacsvox-aural--tracked-submission-p ()
  "Return non-nil when the current submission promises terminal callbacks."
  (or tts--tracked-completion-function tts--marker-event-function
      emacsvox-aural--delivery-dispatch-owners))

(defun emacsvox-aural--native-replacement-delivery-p (owner entries)
  "Return non-nil when OWNER natively replaces structured ENTRIES."
  (and
   (processp owner)
   (memq (process-get owner emacsvox-aural--structured-timeline-process-property) '(3 4 5 6 7))
   (cl-some
    (lambda (entry)
      (eq 'structured (emacsvox-aural--delivery-entry-kind entry)))
    entries)))

(defun emacsvox-aural--submit-delivery-entries
    (owner entries effects generation)
  "Submit protocol ENTRIES and commit EFFECTS under current source policy.

Return `sent' after a successful write, `pending' after idle scheduling, and
nil when no complete write occurred.  Tracked submissions and structured
timelines with native replacement are never left pending."
  (emacsvox-aural--delivery-note :stage 'admission)
  (when entries
    (tts--preparation-check)
    (when-let* ((foreign
                 (cl-find-if
                  (lambda (entry)
                    (not
                     (eq
                      owner
                      (emacsvox-aural--delivery-entry-process entry))))
                  entries)))
      (error
       "Aural transaction for %s contains a command for %s"
       (emacsvox-aural--delivery-process-name owner)
       (emacsvox-aural--delivery-process-name
        (emacsvox-aural--delivery-entry-process foreign))))
    (when (condition-case error-data
              (progn
                (setq entries
                      (emacsvox-aural--framed-delivery-entries
                       owner
                       (and (eq emacsvox-aural-submission-delivery-policy 'replaceable)
                            generation)
                       entries))
                (when emacsvox-aural--recording-observer
                  (emacsvox-aural--recording-event
                   'wire (mapcar #'emacsvox-aural--delivery-entry-command entries)))
                (dolist (entry entries)
                  (when-let* ((description (emacsvox-aural--delivery-entry-queue-description entry)))
                    (unless (tts-queue--matches-p description (emacsvox-aural--delivery-entry-command entry))
                      (error "Speech command changed before delivery admission"))))
                (tts--preparation-before-delivery owner)
                t)
            (tts--preparation-cancelled
             (signal (car error-data) (cdr error-data)))
            (error
             (emacsvox-aural--record-delivery-failure
              'dispatch-admission-failed owner owner generation
              emacsvox-aural--history-transaction-id error-data)))
      (pcase (or emacsvox-aural-submission-delivery-policy 'ordered)
	('replaceable
	 (emacsvox-aural-cancel-pending-deliveries
          owner emacsvox-aural-submission-replacement-key)
	 (let ((native
		(emacsvox-aural--native-replacement-delivery-p owner entries)))
           ;; Replace pending reminders without stopping the word or
           ;; letter they follow.  Navigation requests a lane stop even
           ;; on a server with native replacement.
           (when (and emacsvox-aural-submission-controls-interruption
                      (eq emacsvox-aural-submission-interruption-policy 'lane))
             (emacsvox-aural-cancel-pending-deliveries owner)
             (tts--preparation-interrupt owner))
           (if
               (or (emacsvox-aural--tracked-submission-p) native)
               (when
		   (emacsvox-aural--send-delivery-entries
                    entries owner generation
                    emacsvox-aural--history-transaction-id)
		 (emacsvox-aural--commit-delivery-effects effects)
		 'sent)
             (emacsvox-aural--schedule-replaceable-delivery
              owner emacsvox-aural-submission-replacement-key
              entries effects generation)
             (emacsvox-aural--delivery-note :stage 'scheduled :disposition 'scheduled)
             'pending)))
        ;; An ordered confirmation can request a stop too.  Flushing an
        ;; older pending preview here would speak it before the result.
	((or 'urgent
             (guard (and emacsvox-aural-submission-controls-interruption
                         (eq emacsvox-aural-submission-interruption-policy 'lane))))
	 (emacsvox-aural-cancel-pending-deliveries owner)
	 (when emacsvox-aural-submission-controls-interruption
           (tts--preparation-interrupt owner))
	 (when
             (emacsvox-aural--send-delivery-entries
              entries owner nil emacsvox-aural--history-transaction-id)
           (emacsvox-aural--commit-delivery-effects effects)
           'sent))
	(_
	 (emacsvox-aural-flush-pending-deliveries owner)
	 (when
             (emacsvox-aural--send-delivery-entries
              entries owner nil emacsvox-aural--history-transaction-id)
           (emacsvox-aural--commit-delivery-effects effects)
           'sent))))))

(defun emacsvox-aural-call-with-delivery-transaction
    (owner function &rest arguments)
  "Call FUNCTION with ARGUMENTS and deliver its server writes for OWNER.

Nested calls join the enclosing transaction.  The outer source submission's
delivery policy determines whether the complete captured payload is sent now
or supersedes an older pending payload.  Every captured command must target
OWNER so a logical transaction cannot be partially delivered across streams."
  (if emacsvox-aural--delivery-transaction-active-p
      (apply function arguments)
    (let ((emacsvox-aural--delivery-result
           (list :submission-id emacsvox-aural--current-submission-id
                 :process-name (emacsvox-aural--delivery-process-name owner)
                 :process-generation (and (processp owner)
                                          (process-get owner 'tts--speech-process-generation))
                 :delivery-sequence nil :selection 'unselected :reason nil :version nil
                 :stage 'capture :disposition nil :write-status 'not-attempted
                 :failure-reason nil)))
      (when emacsvox-aural--recording-observer
        (emacsvox-aural--recording-event
         'begin (if (and owner (eq owner tts-notify-process)) 'notification 'main)))
      (unwind-protect
          (condition-case error-data
              (prog1 (apply #'emacsvox-aural--capture-and-deliver owner function arguments)
                (unless (plist-get emacsvox-aural--delivery-result :disposition)
                  (emacsvox-aural--delivery-note
                   :disposition (if (eq (plist-get emacsvox-aural--delivery-result :stage) 'published)
                                    'written 'cancelled))))
            (error
             (emacsvox-aural--delivery-note
              :disposition (pcase (plist-get emacsvox-aural--delivery-result :write-status)
                             ('succeeded 'failed-after-write)
                             ('uncertain 'ambiguous)
                             (_ 'rejected))
              :failure-reason (car error-data))
             (signal (car error-data) (cdr error-data))))
        (unless (plist-get emacsvox-aural--delivery-result :disposition)
          (emacsvox-aural--delivery-note :disposition 'aborted))
        (emacsvox-aural--log-delivery-result)))))

(defun emacsvox-aural--capture-and-deliver (owner function &rest arguments)
  "Capture FUNCTION's writes and finalise them for live OWNER."
  (cond
   ((and
     (not emacsvox-aural--delivery-transaction-active-p)
     (emacsvox-aural-delivery-pending-p owner))
    (emacsvox-aural--delivery-note :selection 'no-output :reason 'readiness-pending
                                   :disposition 'suppressed)
    nil)
   (emacsvox-aural--delivery-transaction-active-p
    (apply function arguments))
   ((and (processp owner) (not (process-live-p owner)))
    (emacsvox-aural--record-delivery-failure
     'process-not-live owner owner nil emacsvox-aural--history-transaction-id))
   (t
    (tts--call-with-preparation
     owner
     (lambda ()
       (let ((emacsvox-aural--history-playback
              (or emacsvox-aural--history-playback
                  (emacsvox-aural--make-playback)))
             (emacsvox-aural--history-captured-plans nil)
             (emacsvox-aural--delivery-transaction-active-p t)
             (emacsvox-aural--delivery-transaction-entries nil)
             (emacsvox-aural--delivery-transaction-effects nil)
             (emacsvox-aural--delivery-timeline-runs nil)
             (emacsvox-aural--inserted-cues nil)
             (emacsvox-aural--capture-journal nil)
             (emacsvox-aural--capture-count 0)
             (emacsvox-aural--capture-bytes 0)
             (emacsvox-aural--capture-sealed-p nil)
             (emacsvox-aural--delivery-dispatch-owners nil)
             result)
	 (unwind-protect
             (progn
               (setq result (apply function arguments))
               (setq emacsvox-aural--capture-sealed-p t)
               (tts--preparation-check)
               (let* ((entries (nreverse emacsvox-aural--delivery-transaction-entries))
                      (effects (nreverse emacsvox-aural--delivery-transaction-effects))
                      (history-effect
                       (and
			entries
			(functionp emacsvox-aural--delivery-history-registrar)
			(funcall emacsvox-aural--delivery-history-registrar)))
                      (generation (cl-incf emacsvox-aural--delivery-sequence))
                      (structured
                       (emacsvox-aural--finalize-structured-delivery
			owner generation entries effects
			(nreverse emacsvox-aural--delivery-timeline-runs))))
		 (setq entries (car structured)
                       effects (cadr structured))
		 (when (integerp (caddr structured))
                   (setq result (caddr structured)))
		 (when (and entries history-effect)
                   (setq effects (cons history-effect effects)))
		 (let ((outcome
			(emacsvox-aural--submit-delivery-entries
			 owner entries effects generation)))
                   (when (eq outcome 'sent)
                     (dolist (dispatch emacsvox-aural--delivery-dispatch-owners)
                       (tts--dispatch-publish dispatch)))
                   (when
                       (and
			(integerp result)
			(emacsvox-aural--tracked-submission-p)
			(not (eq outcome 'sent)))
                     (setq result nil))))
               (tts--preparation-check)
               (unless (plist-get emacsvox-aural--delivery-result :disposition)
                 (emacsvox-aural--delivery-note :stage 'published))
               (when (cl-some (lambda (dispatch)
				(and (eql result (tts--dispatch-owner-id dispatch))
                                     (not (tts--dispatch-owner-published dispatch))))
                              emacsvox-aural--delivery-dispatch-owners)
		 (setq result nil))
               result)
           (dolist (dispatch emacsvox-aural--delivery-dispatch-owners)
             (unless (tts--dispatch-owner-published dispatch)
               (tts--dispatch-abandon dispatch))))))))))

(defun emacsvox-aural--structured-capture-p ()
  "Return non-nil when the current transaction can carry a timeline."
  (and
   emacsvox-aural--delivery-transaction-active-p
   (emacsvox-aural-structured-timeline-available-p)))

(defun emacsvox-aural-structured-timeline-available-p ()
  "Return non-nil when the speaker accepts versions 3 through 7 timelines.

Signal a clear installation error when negotiation found an older version."
  (when (processp tts-speaker-process)
    (let ((version
           (process-get
            tts-speaker-process
            emacsvox-aural--structured-timeline-process-property)))
      (when emacsvox-aural--recording-observer
        (emacsvox-aural--recording-event 'capability 'timeline-version version))
      (cond
       ((memq version '(3 4 5 6 7)) t)
       ((memq version '(1 2))
        (error
         "Omnivox timeline V3 is required; rebuild and restart the speech server"))
       (version
        (error "Unsupported negotiated Omnivox timeline version: %S" version))))))

(defun emacsvox-aural--capture-structured-run
    (plan text pause positioned-actions)
  "Capture PLAN, final TEXT, PAUSE, and POSITIONED-ACTIONS for the timeline."
  (let* ((run (list plan text pause positioned-actions))
         (print-circle t) (print-length nil) (print-level nil)
         (bytes (tts--dispatch-data-bytes run)))
    (emacsvox-aural--capture-record 'run run bytes)
    (push run emacsvox-aural--delivery-timeline-runs)))

(defun emacsvox-aural--structured-compatible-delivery-entry-p (entry)
  "Return non-nil when ENTRY can accompany a structured timeline."
  (memq (emacsvox-aural--delivery-entry-kind entry)
        '(structured-fallback named-fallback sync-state sync-character-scale sync-capitalization sync-punctuation-profile
          ordinary-dispatch explicit-dispatch)))

(defun emacsvox-aural--call-with-named-queue (name text function)
  "Retain unevaluated NAME and TEXT around original compatibility FUNCTION."
  (if (or (not emacsvox-aural--delivery-transaction-active-p)
          emacsvox-aural--delivery-entry-kind emacsvox-aural--named-queue-active-p)
      (funcall function)
    (let* ((emacsvox-aural--named-queue-active-p t)
           (reading-context
            (when (or emacsvox-reading-language (plist-get emacsvox-aural-submission-context :reading-language))
              (let ((context (or emacsvox-aural-submission-context (emacsvox-aural-capture-context))))
                (when-let* ((request (plist-get context :reading-language)))
                  (list :reading-language request :source-buffer (plist-get context :source-buffer))))))
           (palette (emacsvox-aural-effective-voice-palette))
           (owned (and (symbolp name)
                       (emacsvox-aural-voice-runtime--owned name palette)))
           (style (and owned
                       (condition-case nil
                           (emacsvox-aural-voice-runtime--definition-style
                            (plist-get owned :definition))
                         (user-error nil))))
           (compiled (and style (emacsvox-aural-compile-voice-style name palette)))
           (plan (and compiled
                      (emacsvox-aural--make-concrete-plan
                       :voice-palette palette
                       :content (emacsvox-aural--make-concrete-content
                                 :speak t :voice-command (emacsvox-aural-compiled-voice-command compiled)
                                 :voice-request (emacsvox-aural-compiled-voice-request compiled)
                                 :voice-style (emacsvox-aural-compiled-voice-style compiled)))))
           (data (list :name name :owned owned :run (and plan (list plan text nil nil))
                       :entries nil :complete nil :reading-context reading-context))
           (print-circle t) (print-length nil) (print-level nil)
           (bytes (tts--dispatch-data-bytes data))
           (prior emacsvox-aural--delivery-transaction-entries)
           result entries)
      ;; Charge before retaining copied input; original commands remain only in
      ;; the delivery journal.  This helper never preprocesses text or rules.
      (emacsvox-aural--capture-record 'named data bytes)
      (setq data (tts--dispatch-copy-data data))
      (setcdr (car emacsvox-aural--capture-journal) data)
      (setq result (funcall function))
      (let ((tail emacsvox-aural--delivery-transaction-entries))
        (while (not (eq tail prior))
          (push (pop tail) entries)))
      (setf (plist-get data :entries) entries)
      ;; Only the exact three constructor records can be replaced.  Additional
      ;; writes from advice, raw fragments and whitespace-only queues stay legacy.
      (when (and plan (= (length entries) 3)
                 (equal (emacsvox-aural--delivery-entry-command (nth 1 entries))
                        (format "q {%s }\n" (nth 1 (plist-get data :run))))
                 (cl-every
                  (lambda (entry)
                    (let ((command (emacsvox-aural--delivery-entry-command entry)))
                      (and (null (emacsvox-aural--delivery-entry-kind entry))
                           (tts-queue--record-valid-p command)
                           (tts-queue--matches-p
                            (emacsvox-aural--delivery-entry-queue-description entry) command))))
                  entries)
                 (cl-every (lambda (entry)
                             (string-prefix-p "c {" (emacsvox-aural--delivery-entry-command entry)))
                           (list (car entries) (nth 2 entries))))
        (setf (plist-get data :complete) t)
        (dolist (entry entries)
          (setf (emacsvox-aural--delivery-entry-kind entry) 'named-fallback)))
      result)))

(defun emacsvox-aural--named-queue-records ()
  "Return named contributions in original capture order."
  (cl-loop for (kind . value) in (reverse emacsvox-aural--capture-journal)
           when (eq kind 'named) collect value))

(defun emacsvox-aural--queue-shape-reason (entries named)
  "Return a bounded compatibility reason for ordered ENTRIES and NAMED queues."
  (let (last-dispatch tail named-after-dispatch states reason (dispatches 0) owners)
    (dolist (record (reverse emacsvox-aural--capture-journal))
      (pcase (car record)
        ((or 'run 'named)
         (when (and (eq (car record) 'named) last-dispatch)
           (setq named-after-dispatch t))
         (when (eq last-dispatch 'explicit-dispatch) (setq reason 'multiple-flushes))
         (setq tail t))
        ('entry
         (let* ((entry (cdr record)) (kind (emacsvox-aural--delivery-entry-kind entry))
                (command (emacsvox-aural--delivery-entry-command entry)))
           (cond
            ((memq kind '(ordinary-dispatch explicit-dispatch))
             (when (and last-dispatch
                        (or named-after-dispatch (eq kind 'explicit-dispatch)
                            (eq last-dispatch 'explicit-dispatch)))
               (setq reason 'multiple-flushes))
             (cl-incf dispatches)
             (setq owners (append (emacsvox-aural--delivery-entry-owners entry) owners)
                   last-dispatch kind tail nil))
            ((memq kind '(sync-state sync-character-scale sync-capitalization sync-punctuation-profile))
             (let ((prior (assq kind states)))
               (if prior
                   (unless (equal (cdr prior) command) (setq reason 'state-transition))
                 (push (cons kind command) states)))))))))
    (cond
     ((cl-some (lambda (data) (not (plist-get data :run))) named) 'opaque-definition)
     ((or (cl-some (lambda (data) (not (plist-get data :complete))) named)
          (not (cl-every #'emacsvox-aural--structured-compatible-delivery-entry-p entries)))
      'opaque-command)
     ((and named (= dispatches 0)) 'queue-only)
     ((and tail (> dispatches 0)) 'unsealed-tail)
     ((and owners (> dispatches 1)) 'multiple-owners)
     (t reason))))

(defun emacsvox-aural--capture-single-timeline-p (entries)
  "Check ordered ENTRIES for one complete timeline without moving boundaries."
  (not (emacsvox-aural--queue-shape-reason
        entries (emacsvox-aural--named-queue-records))))

(defun emacsvox-aural-structured-delivery-pending-p ()
  "Return non-nil when the current transaction can replace its legacy queue."
  (and
   emacsvox-aural--delivery-timeline-runs
   (cl-some #'emacsvox-aural--timeline-run-has-speech-p
    emacsvox-aural--delivery-timeline-runs)
   (emacsvox-aural--capture-single-timeline-p
    emacsvox-aural--delivery-transaction-entries)))

(defun emacsvox-aural--timeline-run-has-speech-p (run)
  "Return non-nil when concrete RUN contains a nonempty speech span."
  (pcase-let* ((`(,plan ,text ,_ . ,_) run)
               (content (emacsvox-aural-concrete-plan-content plan)))
    (or
     (and
      (emacsvox-aural-concrete-content-speak content)
      (stringp text) (not (string-empty-p text)))
     (cl-some
      (lambda (action)
        (and
         (eq 'speech (emacsvox-aural-concrete-action-kind action))
         (stringp (emacsvox-aural-concrete-action-text action))
         (not
          (string-empty-p
           (emacsvox-aural-concrete-action-text action)))))
      (append
       (emacsvox-aural-concrete-plan-before plan)
       (emacsvox-aural-concrete-plan-after plan))))))

(defun emacsvox-aural--timeline-normalize-value (value)
  "Normalize portable zero-to-nine VALUE for the timeline wire."
  (when (numberp value)
    (/ (float (max 0 (min 9 value))) 9.0)))

(defun emacsvox-aural--timeline-style-acss (style)
  "Return JSON ACSS fields carried by concrete voice STYLE."
  (let (result)
    (dolist
        (mapping
         '((average-pitch :average-pitch :average_pitch)
           (pitch-range :pitch-range :pitch_range)
           (stress :stress :stress)
           (richness :richness :richness)))
      (when-let* ((value
                   (emacsvox-aural--timeline-normalize-value
                    (plist-get style (cadr mapping)))))
        (when
            (and
             (eq (car mapping) 'average-pitch)
             (fboundp 'omnivox-scale-average-pitch)
             (tts--omnivox-program-p))
          (setq value (omnivox-scale-average-pitch value)))
        (setq result (plist-put result (caddr mapping) value))))
    (or result (make-hash-table :test #'equal))))

(defun emacsvox-aural--timeline-rate-offset (style)
  "Return STYLE's nonzero relative rate when the live process supports it."
  (let ((value (plist-get style :rate-offset)))
    (and
     (numberp value)
     (not (zerop value))
     (processp tts-speaker-process)
     (let ((supported (process-get tts-speaker-process emacsvox-aural--relative-rate-process-property)))
       (when emacsvox-aural--recording-observer
         (emacsvox-aural--recording-event 'capability 'relative-rate (and supported t)))
       supported)
     value)))

(defun emacsvox-aural--timeline-style-effects (style &optional balance)
  "Return JSON post-synthesis effects carried by STYLE and stereo BALANCE."
  (let (result)
    (dolist
        (mapping
         '((gain :gain :gain)
           (low-pass :low-pass :low_pass)
           (high-pass :high-pass :high_pass)
           (pan :pan :pan)
           (reverb :reverb :reverb)
           (echo :echo :echo)
           (chorus :chorus :chorus)))
      (when-let* ((value
                   (emacsvox-aural-normalize-post-synthesis-value
                    (car mapping)
                    (plist-get style (cadr mapping)))))
        (setq result (plist-put result (caddr mapping) value))))
    (when (numberp balance)
      (setq
       result
       (plist-put
        result :pan
        (/ (1+ (float (max -1.0 (min 1.0 balance)))) 2.0))))
    result))

(defun emacsvox-aural--timeline-effect-transition (previous effects span-id)
  "Return (DIRECTIVE . NEXT-STATE) for PREVIOUS, EFFECTS, and SPAN-ID.
EFFECTS is an already normalized effects plist.  Neither input is modified.
Retaining effects returns PREVIOUS as the next state; replacing them copies
EFFECTS for the next state while the directive shares EFFECTS."
  (cond
   ((equal effects previous) (cons '(:mode "retain") previous))
   (effects
    (cons (list :mode "replace"
                :state_id (format "emacsvox.effects.%d" span-id)
                :style effects)
          (copy-tree effects)))
   (t (cons '(:mode "end") nil))))

(defun emacsvox-aural--timeline-action-pan (action)
  "Return ACTION's normalized concrete stereo position, defaulting to center."
  (let ((balance (emacsvox-aural-concrete-action-balance action)))
    (if (numberp balance)
        (/ (1+ (float (max -1.0 (min 1.0 balance)))) 2.0)
      0.5)))

(defun emacsvox-aural--timeline-logical-voice (command request)
  "Return the logical voice ID frozen in portable REQUEST or COMMAND.

A named portable request owns routing identity.  Generated legacy commands
may contain an ACSS implementation name such as `acss-a6'; use that only when
the concrete request has no named preset."
  (cond
   ((and request (symbolp request)) (symbol-name request))
   ((stringp request) request)
   ((and
     (listp request)
     (plist-get request :preset)
     (symbolp (plist-get request :preset)))
    (symbol-name (plist-get request :preset)))
   ((and (listp request) (stringp (plist-get request :preset)))
    (plist-get request :preset))
   ((and
     (stringp command)
     (string-match
      "\\[\\[logical_voice \\([A-Za-z0-9_.-]+\\)\\]\\]" command))
    (match-string 1 command))))

(defun emacsvox-aural--timeline-position (span-id affinity)
  "Return one span-boundary JSON position for SPAN-ID and AFFINITY."
  (list
   :position "span_boundary"
   :span_id span-id
   :affinity (symbol-name affinity)))

(defun emacsvox-aural--timeline-text-offset-position
    (span-id utf8-offset affinity)
  "Return an internal UTF-8 position in SPAN-ID at UTF8-OFFSET."
  (list
   :position "text_offset"
   :span_id span-id
   :utf8_offset utf8-offset
   :affinity (symbol-name affinity)))

(defun emacsvox-aural--timeline-lifecycle (action)
  "Return ACTION's valid lifecycle anchor as a JSON string."
  (symbol-name
   (or (emacsvox-aural-concrete-action-anchor action) 'object)))

(defun emacsvox-aural--timeline-delivery-fields ()
  "Return V3 delivery fields for the current Aural submission."
  (emacsvox-aural--encode-timeline-delivery-fields
   emacsvox-aural-submission-delivery-policy
   emacsvox-aural-submission-replacement-key))

(defun emacsvox-aural--encode-timeline-delivery-fields (policy replacement-key)
  "Return V3 fields for POLICY and REPLACEMENT-KEY, checking wire bounds.
Nil POLICY means ordered delivery.  Only replaceable delivery uses the key."
  (let ((policy (or policy 'ordered)))
    (unless (memq policy '(ordered replaceable urgent))
      (error "Unsupported aural delivery policy: %S" policy))
    (append
     (list :delivery_policy (symbol-name policy))
     (when (eq policy 'replaceable)
       (unless replacement-key
         (error "Replaceable aural delivery requires a replacement key"))
       (let ((key
              (cond
               ((symbolp replacement-key) (symbol-name replacement-key))
               ((stringp replacement-key) replacement-key)
               (t
                (let ((print-circle t))
                  (prin1-to-string replacement-key))))))
         (when
             (or
              (string-empty-p key)
              (>
               (string-bytes key)
               emacsvox-aural--timeline-replacement-key-max-bytes))
           (error
            "Aural replacement key must contain 1 to %d UTF-8 bytes"
            emacsvox-aural--timeline-replacement-key-max-bytes))
         (list :replacement_key key))))))

(defun emacsvox-aural--timeline-semantic-value (action)
  "Return the richer client value associated with concrete ACTION."
  (list
   :id (emacsvox-aural-concrete-action-id action)
   :kind (emacsvox-aural-concrete-action-kind action)
   :anchor (emacsvox-aural-concrete-action-anchor action)
   :source (emacsvox-aural-concrete-action-source action)
   :cue (emacsvox-aural-concrete-action-cue action)
   :tone (emacsvox-aural-concrete-action-tone action)
   :audio-mode (emacsvox-aural-concrete-action-audio-mode action)))

(defun emacsvox-aural--concrete-content-transport-key (content)
  "Return the legacy speech-transport settings that distinguish CONTENT."
  (list
   (emacsvox-aural-concrete-content-speak content)
   (emacsvox-aural-concrete-content-voice-command content)
   (emacsvox-aural-concrete-content-balance content)))

(defun emacsvox-aural--structured-content-transport-key (content layered)
  "Return settings distinguishing CONTENT, including provenance when LAYERED."
  (list
   (emacsvox-aural-concrete-content-speak content)
   (emacsvox-aural-concrete-content-voice-request content)
   (and layered
        (emacsvox-aural-concrete-content-voice-provenance content))
   (emacsvox-aural-concrete-content-voice-style content)
   (emacsvox-aural-concrete-content-voice-command content)
   (emacsvox-aural-concrete-content-balance content)))

(defun emacsvox-aural--coalescible-concrete-run-boundary-p (left right)
  "Return non-nil when no presentation boundary separates LEFT and RIGHT."
  (pcase-let
      ((`(,left-plan ,left-text ,_ . ,left-extra) left)
       (`(,right-plan ,right-text ,right-pause . ,right-extra) right))
    (let ((left-content
           (emacsvox-aural-concrete-plan-content left-plan))
          (right-content
           (emacsvox-aural-concrete-plan-content right-plan))
          (left-positioned (car left-extra))
          (right-positioned (car right-extra)))
      (and
       (not right-pause)
       (stringp left-text)
       (not (string-empty-p left-text))
       (stringp right-text)
       (not (string-empty-p right-text))
       (null left-positioned)
       (null right-positioned)
       (emacsvox-aural-concrete-content-speak left-content)
       (emacsvox-aural-concrete-content-speak right-content)
       (emacsvox-aural-concrete-plan-object-id left-plan)
       (equal
        (emacsvox-aural-concrete-plan-object-id left-plan)
        (emacsvox-aural-concrete-plan-object-id right-plan))
       (null (emacsvox-aural-concrete-plan-after left-plan))
       (null (emacsvox-aural-concrete-plan-before right-plan))))))

(defun emacsvox-aural--coalescible-structured-runs-p (left right layered)
  "Whether LEFT and RIGHT share a span under explicit LAYERED projection."
  (and
   (emacsvox-aural--coalescible-concrete-run-boundary-p left right)
   (pcase-let ((`(,left-plan . ,_) left)
               (`(,right-plan . ,_) right))
     (equal
      (emacsvox-aural--structured-content-transport-key
       (emacsvox-aural-concrete-plan-content left-plan) layered)
      (emacsvox-aural--structured-content-transport-key
       (emacsvox-aural-concrete-plan-content right-plan) layered)))))

(defun emacsvox-aural--coalesce-structured-runs (runs layered)
  "Join wire-equivalent RUNS for explicit LAYERED projection.
Retain outer plan boundaries.

A joined run carries its last plan as a private fifth element so timeline
construction can retain that plan's trailing actions and context."
  (let (coalesced group previous)
    (cl-labels
        ((flush
          ()
          (when group
            (let* ((forward (nreverse group))
                   (first (car forward))
                   (last (car (last forward))))
              (push
               (if (cdr forward)
                   (list
                    (car first)
                    (mapconcat (lambda (run) (nth 1 run)) forward "")
                    (nth 2 first)
                    nil
                    (car last))
                 first)
               coalesced))
            (setq group nil
                  previous nil))))
      (dolist (run runs)
        (unless
            (and
             previous
             (emacsvox-aural--coalescible-structured-runs-p previous run layered))
          (flush))
        (push run group)
        (setq previous run))
      (flush))
    (nreverse coalesced)))

(cl-defstruct (emacsvox-aural--assembly (:constructor emacsvox-aural--make-assembly))
  "Owned timeline data accumulated without live reads or effects."
  (span-sequence 0) (action-sequence 0) active-effects spans actions bindings span-contexts)

(defun emacsvox-aural--assembly-id (assembly prefix)
  "Allocate the next action identifier in ASSEMBLY using PREFIX."
  (when emacsvox-aural--recording-observer
    (emacsvox-aural--recording-event 'operation assembly "id" (list prefix)))
  (format "%s.%d" prefix (cl-incf (emacsvox-aural--assembly-action-sequence assembly))))

(defun emacsvox-aural--assembly-action (assembly id position lifecycle fields semantic)
  "Place resolved action FIELDS and SEMANTIC in ASSEMBLY at POSITION.
ID and LIFECYCLE are explicit; this function never resolves resources."
  (when emacsvox-aural--recording-observer
    (emacsvox-aural--recording-event
     'operation assembly "action" (list id position lifecycle fields semantic)))
  (push (append (list :id id :position position :lifecycle_anchor lifecycle) fields)
        (emacsvox-aural--assembly-actions assembly))
  (when semantic
    (push (cons id (copy-tree semantic)) (emacsvox-aural--assembly-bindings assembly))))

(defun emacsvox-aural--assembly-span
    (assembly text logical layered acss effects rate-offset provenance)
  "Append resolved span data to ASSEMBLY and return its identifier.
TEXT, LOGICAL, LAYERED, ACSS, EFFECTS, RATE-OFFSET and PROVENANCE are values
captured by the coordinator.  No adapter or process state is consulted."
  (when emacsvox-aural--recording-observer
    (emacsvox-aural--recording-event
     'operation assembly "span" (list text logical layered acss effects rate-offset provenance)))
  (let ((id (cl-incf (emacsvox-aural--assembly-span-sequence assembly)))
        (contexts (emacsvox-aural--assembly-span-contexts assembly)))
    (if layered
        (progn
          (setf (emacsvox-aural--assembly-active-effects assembly) nil)
          (push (list :mode (if (eq (plist-get (cadr layered) :mode) 'engine-layered)
                               "engine_layered" "layered")
                      :span (append (list :id id :text text) (car layered)))
                (emacsvox-aural--assembly-spans assembly))
          (puthash id (append (cadr layered) (list :voice-provenance (copy-tree provenance))) contexts))
      (let* ((transition (emacsvox-aural--timeline-effect-transition
                          (emacsvox-aural--assembly-active-effects assembly) effects id))
             (span (append (list :id id :text text :logical_voice_id (or logical :null)
                                 :acss acss :effects (car transition))
                           (when rate-offset (list :rate_offset rate-offset)))))
        (setf (emacsvox-aural--assembly-active-effects assembly) (cdr transition))
        (push (if contexts (list :mode "legacy" :span span) span)
              (emacsvox-aural--assembly-spans assembly))
        (when contexts (puthash id (list :mode 'legacy :logical-id logical) contexts))))
    id))

(defun emacsvox-aural--assembly-finish (assembly header delivery)
  "Consume ASSEMBLY, returning its document, bindings and span index.
HEADER and DELIVERY contain explicit protocol identity and policy fields."
  (when emacsvox-aural--recording-observer
    (emacsvox-aural--recording-event 'operation assembly "finish" (list header delivery)))
  (when (emacsvox-aural--assembly-spans assembly)
    (list (append header delivery
                  (list :spans (vconcat (nreverse (emacsvox-aural--assembly-spans assembly)))
                        :actions (vconcat (nreverse (emacsvox-aural--assembly-actions assembly)))))
          (nreverse (emacsvox-aural--assembly-bindings assembly))
          (emacsvox-aural--assembly-span-contexts assembly))))

(defun emacsvox-aural--build-structured-timeline
    (generation dispatch-id runs &optional registration)
  "Build a timeline for GENERATION, DISPATCH-ID, and RUNS.
REGISTRATION selects versions 4 through 7 using its frozen acknowledged
definitions.
Return envelope, opaque semantic bindings and a compact span index, or nil
when the recorded plans have no speech span and require legacy lowering."
  (let ((assembly (emacsvox-aural--make-assembly
                   :span-contexts (and registration (make-hash-table :test #'eql))))
        deferred-actions)
    (when emacsvox-aural--recording-observer
      (emacsvox-aural--recording-event 'assembly assembly (and registration t)))
    (cl-labels
        ((wire-id (prefix) (emacsvox-aural--assembly-id assembly prefix))
         (add-wire-action (id position lifecycle fields semantic)
           (emacsvox-aural--assembly-action assembly id position lifecycle fields semantic))
         (add-action
           (action span-id affinity context &optional explicit-position)
           (let* ((position
                   (or
                    explicit-position
                    (emacsvox-aural--timeline-position span-id affinity)))
                  (lifecycle
                   (emacsvox-aural--timeline-lifecycle action))
                  (semantic-value
                   (emacsvox-aural--timeline-semantic-value action))
                  (kind (emacsvox-aural-concrete-action-kind action))
                  (wire-action-id (wire-id "action"))
                  (modelled t))
             (pcase kind
               ('cue
                (if (emacsvox-aural-icons-enabled-p context)
                    (add-wire-action
                     wire-action-id position lifecycle
                     (list
                      :type "audio"
                      :path
                      (omnivox-remote-resource
                       (expand-file-name
                        (emacsvox-aural-concrete-action-resource action)))
                      :mode (symbol-name
                             (or (emacsvox-aural-concrete-action-audio-mode action)
                                 'overlay))
                      :volume (or (emacsvox-aural-concrete-action-requested-volume action) 1.0)
                      :pan (emacsvox-aural--timeline-action-pan action)
                      :effect_bus "dry")
                     semantic-value)
                  (setq modelled nil)))
               ('pause
                (add-wire-action
                 wire-action-id position lifecycle
                 (list
                  :type "silence"
                  :duration_ms
                  (emacsvox-aural-concrete-action-duration action))
                 semantic-value))
               ('tone
                (if (not (and (emacsvox-aural--tone-volume-deliverable-p
                               (or (emacsvox-aural-concrete-action-requested-volume action) 1.0))
                              (emacsvox-aural--tone-shape-deliverable-p
                               (emacsvox-aural-concrete-action-shape action)
                               (if registration (omnivox--choice-registration-version registration)
                                 emacsvox-aural--structured-timeline-version))))
                    (setq modelled nil)
                  (add-wire-action
                   wire-action-id position lifecycle
                   (append
                    (when (and (emacsvox-aural-concrete-action-shape action)
                               (memq (if registration (omnivox--choice-registration-version registration)
                                      emacsvox-aural--structured-timeline-version) '(6 7)))
                      (list :shape (emacsvox-aural--tone-shape-wire
                                    (emacsvox-aural-concrete-action-shape action))))
                    (list
                    :type "tone"
                    :frequency_hz
                    (float (emacsvox-aural-concrete-action-pitch action))
                    :duration_ms
                    (emacsvox-aural-concrete-action-duration action)
                    :mode
                    (symbol-name
                     (or
                      (emacsvox-aural-concrete-action-audio-mode action)
                      'overlay))
                    :volume (or (emacsvox-aural-concrete-action-requested-volume action) 1.0)
                    :pan (emacsvox-aural--timeline-action-pan action)
                    :effect_bus "dry"))
                   semantic-value)))
               (_ (setq modelled nil)))
             (when (and (not modelled) emacsvox-aural--recording-observer)
               (emacsvox-aural--recording-event 'omitted-action kind))
             (when modelled
               (let ((semantic-id (wire-id "semantic")))
                 (add-wire-action
                  semantic-id position lifecycle
                  '(:type "semantic_event") semantic-value)))))
         (add-silence
           (duration span-id affinity)
           (add-wire-action
            (wire-id "pause")
            (emacsvox-aural--timeline-position span-id affinity)
            "run"
            (list :type "silence" :duration_ms duration)
            nil))
         (add-pending
           (pending span-id affinity)
           (dolist (entry pending)
             (if (numberp (car entry))
                 (add-silence (car entry) span-id affinity)
               (add-action (car entry) span-id affinity (cdr entry)))))
         (add-span
           (text request style command balance lifecycle pending provenance)
           (let* ((logical (emacsvox-aural--timeline-logical-voice command request))
                  (layered (and registration
                                (omnivox--choice-span-projection registration logical request balance)))
                  (rate-offset (emacsvox-aural--timeline-rate-offset style))
                  (span-id (emacsvox-aural--assembly-span
                            assembly text logical layered
                            (unless layered (emacsvox-aural--timeline-style-acss style))
                            (unless layered (emacsvox-aural--timeline-style-effects style balance))
                            rate-offset provenance)))
             (add-pending (append deferred-actions pending) span-id 'before)
             (setq deferred-actions nil)
             (when lifecycle
               (let ((semantic-id (wire-id "semantic")))
                 (add-wire-action
                  semantic-id
                  (emacsvox-aural--timeline-position span-id 'before)
                  (emacsvox-aural--timeline-lifecycle lifecycle)
                  '(:type "semantic_event")
                  (emacsvox-aural--timeline-semantic-value lifecycle))))
             span-id))
         (speech-action-p
           (action)
           (and
            (eq 'speech (emacsvox-aural-concrete-action-kind action))
            (stringp (emacsvox-aural-concrete-action-text action))
            (not
             (string-empty-p
              (emacsvox-aural-concrete-action-text action))))))
      (dolist (run (emacsvox-aural--coalesce-structured-runs runs (and registration t)))
        (pcase-let* ((`(,plan ,text ,pause . ,extra) run)
                     (positioned-actions (car extra))
                     (after-plan (or (cadr extra) plan))
                     (content (emacsvox-aural-concrete-plan-content plan))
                     (context (emacsvox-aural-concrete-plan-context plan))
                     (after-context
                      (emacsvox-aural-concrete-plan-context after-plan))
                     (pending (and pause (list (cons pause context))))
                     (last-span nil))
          (dolist (action (emacsvox-aural-concrete-plan-before plan))
            (if (speech-action-p action)
                (progn
                  (setq
                   last-span
                   (add-span
                    (emacsvox-aural-concrete-action-text action)
                    (emacsvox-aural-concrete-action-voice-request action)
                    (emacsvox-aural-concrete-action-voice-style action)
                    (emacsvox-aural-concrete-action-voice-command action)
                    (emacsvox-aural-concrete-action-balance action)
                    action pending (emacsvox-aural-concrete-action-voice-provenance action))
                   pending nil))
              (setq pending (append pending (list (cons action context))))))
          (when
              (and
               (emacsvox-aural-concrete-content-speak content)
               (stringp text) (not (string-empty-p text)))
            (setq
             last-span
             (add-span
              text
              (emacsvox-aural-concrete-content-voice-request content)
              (emacsvox-aural-concrete-content-voice-style content)
              (emacsvox-aural-concrete-content-voice-command content)
              (emacsvox-aural-concrete-content-balance content)
              nil pending (emacsvox-aural-concrete-content-voice-provenance content))
             pending nil))
          ;; As in legacy content queueing, suppression also omits actions
          ;; positioned within that content.  Boundary actions remain distinct.
          (dolist (positioned (and (emacsvox-aural-concrete-content-speak content)
                                   positioned-actions))
            (let ((offset (plist-get positioned :utf8-offset)))
              (unless
                  (and last-span (integerp offset)
                       (>= offset 0) (<= offset (string-bytes text)))
                (emacsvox-aural--transport-error
                 "Invalid positioned action offset %S for %S" offset text))
              (dolist
                  (entry (plist-get positioned :actions))
                (add-action
                 (emacsvox-aural-concrete-positioned-action-action entry)
                 last-span 'before
                 (emacsvox-aural-concrete-positioned-action-context entry)
                 (emacsvox-aural--timeline-text-offset-position
                  last-span offset 'before)))))
          (dolist (action (emacsvox-aural-concrete-plan-after after-plan))
            (if (speech-action-p action)
                (progn
                  (setq
                   last-span
                   (add-span
                    (emacsvox-aural-concrete-action-text action)
                    (emacsvox-aural-concrete-action-voice-request action)
                    (emacsvox-aural-concrete-action-voice-style action)
                    (emacsvox-aural-concrete-action-voice-command action)
                    (emacsvox-aural-concrete-action-balance action)
                    action pending (emacsvox-aural-concrete-action-voice-provenance action))
                   pending nil))
              (setq pending (append pending (list (cons action after-context))))))
          (if (not last-span)
              ;; Keep each silent run's action context until the next spoken
              ;; span.  At the end of the transaction, anchor them after the
              ;; last span instead.  Output-free runs need no representation.
              (setq deferred-actions (append deferred-actions pending))
            (add-pending pending last-span 'after))))
      (when (emacsvox-aural--assembly-spans assembly)
        (add-pending deferred-actions (emacsvox-aural--assembly-span-sequence assembly) 'after)))
    ;; Policy is deliberately captured after the final resource resolution.
    (when (emacsvox-aural--assembly-spans assembly)
      (emacsvox-aural--assembly-finish
       assembly
       (append (list :protocol_version (if registration (omnivox--choice-registration-version registration)
                                         emacsvox-aural--structured-timeline-version)
                     :generation generation :dispatch_id dispatch-id)
               (when registration (list :registry_generation (plist-get registration :registry-generation))))
       (emacsvox-aural--timeline-delivery-fields)))))

(defun emacsvox-aural--named-queue-proof-reason (owner)
  "Return OWNER's compatibility reason, or nil when queue proof holds."
  (let ((state (tts-queue--state owner)))
    (cond
     ((not (pcase (process-get owner emacsvox-aural--structured-timeline-process-property)
             (4 (omnivox--choice-tuning-supported-p owner))
             (5 (omnivox--native-tuning-supported-p owner))
             (6 (omnivox--rich-tones-supported-p owner))
             (7 (omnivox--extended-tones-supported-p owner)))) 'old-server)
     ((tts-queue--known-empty-p owner) nil)
     ((and state (tts-queue--state-remote state) (tts-queue--state-unusable state))
      'remote-proof-unusable)
     ((and state (= (tts-queue--state-framing state) 1)) 'input-boundary-unproven)
     ((and state (= (tts-queue--state-queue state) 1)) 'cross-call-queue)
     (t 'unknown-queue))))

(defun emacsvox-aural--named-queue-runs (named snapshot)
  "Validate NAMED ownership against SNAPSHOT and return journal-ordered runs."
  (dolist (data named)
    (let* ((owned (plist-get data :owned))
           (name (plist-get owned :name))
           (logical (symbol-name name))
           (provenance (omnivox--choice-provenance snapshot logical)))
      (unless (and (omnivox--choice-span-projection snapshot logical name nil)
                   (cl-every (lambda (key) (equal (plist-get owned key) (plist-get provenance key)))
                             '(:palette :name :definition :choices)))
        (error "Named voice registration changed while preparing speech"))
      (dolist (entry (plist-get data :entries))
        (unless (tts-queue--matches-p (emacsvox-aural--delivery-entry-queue-description entry)
                                      (emacsvox-aural--delivery-entry-command entry))
          (error "Named voice command changed while preparing speech")))))
  (cl-loop for (kind . data) in (reverse emacsvox-aural--capture-journal)
           when (memq kind '(named run))
           collect (if (eq kind 'named) (plist-get data :run) data)))

(defun emacsvox-aural--queue-limitation-effect (owner generation named reason)
  "Create one bounded sent-delivery diagnostic for NAMED and REASON."
  (let (ids truncated)
    (dolist (data named)
      (let* ((name (or (plist-get (plist-get data :owned) :name) (plist-get data :name)))
             (id (and (symbolp name) (symbol-name name))))
        (when (and id (not (member id ids)))
          (if (and (< (length ids) 32) (<= (string-bytes id) 128))
              (push (copy-sequence id) ids)
            (setq truncated t)))))
    (let ((diagnostic (list :generation (process-get owner 'tts--speech-process-generation)
                            :submission generation :reason reason
                            :logical-ids (nreverse ids) :truncated truncated)))
      (lambda ()
        (when (and (equal (plist-get diagnostic :generation)
                          (process-get owner 'tts--speech-process-generation))
                   (> generation (or (plist-get (process-get owner emacsvox-aural--queue-limitation-property)
                                                :submission) -1)))
          (process-put owner emacsvox-aural--queue-limitation-property diagnostic))))))

(defvar emacsvox-aural--reading-context nil
  "Frozen source of a foreground language request during final delivery.")

(defun emacsvox-aural--reading-context (runs named)
  "Return the frozen reading context of speaking RUNS and NAMED queue entries."
  (unless (eq emacsvox-aural-submission-lane 'notification)
    (let (source untagged)
      (cl-flet ((observe (context)
                  (let ((request (plist-get context :reading-language)))
                    (cond ((null request) (setq untagged t))
                          ((null source) (setq source context))
                          ((not (equal request (plist-get source :reading-language)))
                           (setq untagged t))))))
        (dolist (item named) (observe (plist-get item :reading-context)))
        (dolist (run runs)
          (when (emacsvox-aural--timeline-run-has-speech-p run)
            (observe (emacsvox-aural-concrete-plan-context (car run)))))
        (unless (or named runs) (observe emacsvox-aural-submission-context)))
      (when (and source untagged)
        (user-error "Submit speech from different reading languages separately"))
      source)))

(defun emacsvox-aural--finalize-structured-delivery
    (owner generation entries effects runs)
  "Select one representation for OWNER's complete captured ENTRIES and RUNS."
  (emacsvox-aural--delivery-note :stage 'selection :delivery-sequence generation)
  (let* ((named (emacsvox-aural--named-queue-records))
         (emacsvox-aural--reading-context (emacsvox-aural--reading-context runs named))
         (reason (and named (or (emacsvox-aural--queue-shape-reason entries named)
                                (emacsvox-aural--named-queue-proof-reason owner))))
         selected)
    (setq selected
          (if reason
              (progn
                (emacsvox-aural--delivery-note :selection 'compatibility :reason reason)
                (emacsvox-aural--finalize-legacy-delivery entries effects))
            (when named
              (tts--preparation-set-queue-guard
               (or (tts-queue--guard owner omnivox--choice-registration-property)
                   (signal 'tts--preparation-cancelled nil)))
              (setq runs (emacsvox-aural--named-queue-runs
                          named (omnivox--choice-current-registration owner)))
              (tts--preparation-check))
            (emacsvox-aural--finalize-timeline-delivery owner generation entries effects runs)))
    (unless (cl-some
             (lambda (entry)
               (eq (emacsvox-aural--delivery-entry-kind entry) 'structured))
             (car selected))
      (when (and emacsvox-aural--reading-context
                 (or runs named (cl-some (lambda (entry)
                                           (string-match-p "\\`\\(?:q \\|l \\|tts_say \\)"
                                                           (emacsvox-aural--delivery-entry-command entry)))
                                         entries)))
        (omnivox-language--unsupported emacsvox-aural--reading-context))
      ;; Inserted cues have no legacy command.  Reject inaccurate previews
      ;; before submission; ordinary delivery retains the surrounding speech.
      (if (seq-some #'cdr emacsvox-aural--inserted-cues)
          (emacsvox-aural--omit-inserted-cues emacsvox-aural--inserted-cues)
        (when emacsvox-aural--inserted-cues
          (let ((cues emacsvox-aural--inserted-cues))
            (setf (cadr selected)
                  (append (cadr selected)
                          (list (lambda ()
                                  (emacsvox-aural--omit-inserted-cues cues owner)))))))))
    (when named
      (unless (cl-some (lambda (entry) (eq (emacsvox-aural--delivery-entry-kind entry) 'structured))
                       (car selected))
        (setq reason (or reason 'opaque-command))
        (tts--preparation-set-queue-guard nil))
      (setf (cadr selected)
            (append (cadr selected)
                    (list (emacsvox-aural--queue-limitation-effect owner generation named reason)))))
    selected))

(cl-defstruct (emacsvox-aural--candidate (:constructor emacsvox-aural--make-candidate))
  "Owned delivery data, independent of processes, callbacks and queue guards.
The live coordinator consumes this once; it is not a retry or replay ticket."
  representation reason version document bindings span-index commands)

(defun emacsvox-aural--own-candidate-data (data)
  "Copy DATA using existing dispatch copying, rejecting live references.
Strip string properties so editor objects cannot hide in otherwise plain text.
Capture and wire bounds remain owned by their existing validators."
  (tts--dispatch-copy-data
   data (lambda (value)
          (cond ((stringp value) (substring-no-properties value))
                ((or (symbolp value) (numberp value)) value)
                (t (error "Live or unsupported value in delivery candidate"))))))

(defun emacsvox-aural--timeline-candidate (built)
  "Take an owned data snapshot of assembled BUILT output."
  (let ((data (emacsvox-aural--own-candidate-data built)))
    (emacsvox-aural--make-candidate
     :representation 'structured :version (plist-get (car data) :protocol_version)
     :document (car data) :bindings (cadr data) :span-index (nth 2 data))))

(defun emacsvox-aural--finalize-timeline-delivery
    (owner generation entries effects runs)
  "Select and assemble data, then bind it to live OWNER's captured ENTRIES."
  (let ((reason (cond ((null runs) 'no-runs)
                      ((not (eq owner tts-speaker-process)) 'speaker-changed)
                      ((not (cl-some #'emacsvox-aural--timeline-run-has-speech-p runs)) 'no-speech)
                      ((emacsvox-aural--queue-shape-reason
                        entries (emacsvox-aural--named-queue-records))))))
    (if reason
        (progn
          (emacsvox-aural--delivery-note :selection 'compatibility :reason reason)
          (emacsvox-aural--finalize-legacy-delivery entries effects))
      (let* ((snapshot (when (memq (process-get owner emacsvox-aural--structured-timeline-process-property) '(4 5 6 7))
                         (omnivox--choice-current-registration owner)))
             (built (emacsvox-aural--build-structured-timeline generation 1 runs snapshot)))
        (if (not built)
            (progn
              (emacsvox-aural--delivery-note :selection 'compatibility :reason 'no-speech)
              (emacsvox-aural--finalize-legacy-delivery entries effects))
          (when-let* ((language (plist-get emacsvox-aural--reading-context :reading-language)))
            (if (and snapshot (omnivox--process-supports-p owner "presentation_timeline_v8"))
                (setcar built (append (plist-put (car built) :protocol_version 8)
                                      (list :language language)))
              (omnivox-language--unsupported emacsvox-aural--reading-context)))
          (emacsvox-aural--delivery-note :selection 'structured :reason nil
                                        :version (plist-get (car built) :protocol_version)
                                        :stage 'binding)
          (emacsvox-aural--bind-timeline-candidate
           owner (emacsvox-aural--timeline-candidate built) snapshot runs entries effects))))))

(defun emacsvox-aural--bind-timeline-candidate (owner candidate snapshot runs entries effects)
  "Bind CANDIDATE to live OWNER and return entries, EFFECTS and dispatch ID.
SNAPSHOT and RUNS stay in the coordinator for registration and replay guards.
Reuse any deferred reservation.  Validate frames with the actual ID before
interruption; a prior candidate or placeholder ID never authorises a write."
  (let* ((envelope (copy-sequence (emacsvox-aural--candidate-document candidate)))
         (bindings (emacsvox-aural--candidate-bindings candidate))
         (span-index (emacsvox-aural--candidate-span-index candidate))
         (reserved (car (delete-dups (apply #'append (mapcar #'emacsvox-aural--delivery-entry-owners entries)))))
         (registration
          (if reserved
              (progn
                (tts--dispatch-bind-semantics reserved bindings)
                (list (tts--dispatch-owner-id reserved) nil reserved))
            (tts--prepare-structured-dispatch
             tts--marker-event-function tts--tracked-completion-function bindings)))
         (actual-id (car registration)))
    (when snapshot
      (omnivox--prepare-choice-dispatch
       (nth 2 registration) snapshot span-index
       (and (plist-get envelope :language) emacsvox-aural--reading-context)))
    ;; Actual voice replay maps to exact wire offsets.  A redacted
    ;; transcript cannot supply that mapping or retain those spans.
    (when (and emacsvox-aural--history-captured-plans
               (not (cl-some (lambda (run) (emacsvox-aural--marked-string-p (cadr run))) runs)))
      (require 'emacsvox-aural-replay)
      (emacsvox-aural-replay--attach
       (nth 2 registration) snapshot (list envelope bindings span-index) runs
       emacsvox-aural--history-playback (reverse emacsvox-aural--history-captured-plans)))
    (setf (plist-get envelope :dispatch_id) actual-id)
    (emacsvox-aural--delivery-note :stage 'framing)
    (let ((prefix (cl-remove-if
                   (lambda (entry)
                     (memq (emacsvox-aural--delivery-entry-kind entry)
                           '(structured-fallback named-fallback ordinary-dispatch explicit-dispatch)))
                   entries)))
      (when emacsvox-aural--recording-observer
        (emacsvox-aural--recording-event
         'frame actual-id emacsvox-aural--isolated-letter
         emacsvox-aural--timeline-frame-max-bytes emacsvox-aural--timeline-encoded-fragment-max-bytes
         (mapcar #'emacsvox-aural--delivery-entry-command prefix)))
      (let ((frames (emacsvox-aural--frame-structured-timeline envelope)))
        (when emacsvox-aural--recording-observer
          (emacsvox-aural--recording-event 'constructed envelope bindings span-index))
        (list
         (append prefix
                 (mapcar
                  (lambda (command)
                    (emacsvox-aural--make-delivery-entry
                     :process owner :kind 'structured :command command
                     :queue-description (tts-queue--describe command (if emacsvox-aural--isolated-letter 'interrupt 'neutral))
                     :owners (list (nth 2 registration)))) frames))
         effects actual-id)))))

(defun emacsvox-aural--finalize-legacy-delivery (entries effects)
  "Own compatibility bytes before binding live ENTRIES and EFFECTS."
  (let ((candidate
         (emacsvox-aural--make-candidate
          :representation (if entries 'compatibility 'no-output)
          :reason (if entries (plist-get emacsvox-aural--delivery-result :reason) 'empty-capture)
          :commands (mapcar (lambda (entry)
                              (substring-no-properties (emacsvox-aural--delivery-entry-command entry)))
                            entries))))
    (unless entries
      (emacsvox-aural--delivery-note :selection 'no-output :reason 'empty-capture
                                    :disposition 'suppressed))
    (emacsvox-aural--bind-compatibility-candidate candidate entries effects)))

(defun emacsvox-aural--bind-compatibility-candidate (candidate entries effects)
  "Join CANDIDATE's owned commands to live entry guards, owners and EFFECTS."
  (let ((commands (emacsvox-aural--candidate-commands candidate)) bound)
    (dolist (entry entries)
      (unless (and commands (equal (car commands) (emacsvox-aural--delivery-entry-command entry)))
        (error "Compatibility command changed before candidate binding"))
      (let ((live (copy-emacsvox-aural--delivery-entry entry)))
        (setf (emacsvox-aural--delivery-entry-command live) (pop commands))
        (dolist (owner (emacsvox-aural--delivery-entry-owners live))
          (unless (tts--dispatch-owner-semantics-bound owner)
            (tts--dispatch-bind-semantics owner nil)))
        (push live bound)))
    (when commands (error "Compatibility candidate has unmatched commands"))
    (list (nreverse bound) effects)))

(defun emacsvox-aural-queue-concrete-action (action &optional context)
  "Queue concrete ACTION under frozen CONTEXT without resolving again."
  (pcase (emacsvox-aural-concrete-action-kind action)
    ('cue
     (when (emacsvox-aural-icons-enabled-p context)
       (if (eq (emacsvox-aural-concrete-action-audio-mode action) 'insert)
           (let ((cue (cons (emacsvox-aural-concrete-action-id action)
                            emacsvox-aural--exact-cue-preview)))
             (if emacsvox-aural--delivery-transaction-active-p
                 (push cue emacsvox-aural--inserted-cues)
               (emacsvox-aural--omit-inserted-cues (list cue))))
         (let ((resource
                (emacsvox-aural-concrete-action-resource action))
               (balance
                (emacsvox-aural-concrete-action-balance action)))
           (if
               (and
                (numberp balance)
                (not (zerop balance))
                (functionp emacsvox-aural-queued-cue-balance-function))
               (funcall
                emacsvox-aural-queued-cue-balance-function
                resource balance)
             (emacsvox-queue-resource resource))))))
    ('pause
     (tts--protocol-silence
      (emacsvox-aural-concrete-action-duration action)))
    ('tone
     (emacsvox-aural--protocol-presentation-tone
      (emacsvox-aural-concrete-action-pitch action)
      (emacsvox-aural-concrete-action-duration action)
      (or
       (emacsvox-aural-concrete-action-audio-mode action)
       'overlay)
      (emacsvox-aural-concrete-action-requested-volume action)
      (emacsvox-aural-concrete-action-shape action)))
    ('speech
     (let ((command
            (emacsvox-aural-concrete-action-voice-command action))
           (balance
            (emacsvox-aural-concrete-action-balance action)))
       (when
           (and
            (numberp balance)
            (not (zerop balance))
            (functionp emacsvox-aural-speech-balance-function))
         (funcall emacsvox-aural-speech-balance-function balance))
       (when (and command (not (string-empty-p command)))
         (tts--protocol-queue-code command))
       (tts--protocol-queue-text
        (emacsvox-aural-concrete-action-text action))
       (when command
         (tts--protocol-queue-code (tts-voice-reset-code)))
       (when
           (and
            (numberp balance)
            (not (zerop balance))
            (functionp emacsvox-aural-speech-balance-function))
         (funcall emacsvox-aural-speech-balance-function 0.0))))))

(defun emacsvox-aural--queue-positioned-content
    (payload positioned-actions)
  "Queue PAYLOAD with compiled POSITIONED-ACTIONS at internal offsets."
  (let* ((cursor 0)
         (previous-offset 0)
         (offsets
          (mapcar
           (lambda (positioned) (plist-get positioned :utf8-offset))
           positioned-actions))
         (positions
          (emacsvox-aural--utf8-offset-position-table payload offsets)))
    (dolist (offset offsets)
      (when (< offset previous-offset)
        (emacsvox-aural--transport-error
         "Positioned action offsets are not ordered: %S" positioned-actions))
      (setq previous-offset offset))
    (dolist (positioned positioned-actions)
      (let* ((offset (plist-get positioned :utf8-offset))
             (position (gethash offset positions)))
        (when (> position cursor)
          (tts--protocol-queue-text (substring payload cursor position)))
        (dolist (entry (plist-get positioned :actions))
          (emacsvox-aural-queue-concrete-action
           (emacsvox-aural-concrete-positioned-action-action entry)
           (emacsvox-aural-concrete-positioned-action-context entry)))
        (setq cursor position)))
    (when (< cursor (length payload))
      (tts--protocol-queue-text (substring payload cursor)))))

(defun emacsvox-aural--queue-concrete-content
    (content payload &optional positioned-actions)
  "Queue concrete CONTENT using PAYLOAD and POSITIONED-ACTIONS."
  (when
      (and
       (emacsvox-aural-concrete-content-speak content)
       payload
       (not (string-empty-p payload)))
    (tts--protocol-queue-code (tts-voice-reset-code))
    (let ((balance
           (emacsvox-aural-concrete-content-balance content)))
      (when
          (and
           (numberp balance)
           (not (zerop balance))
           (functionp emacsvox-aural-speech-balance-function))
        (funcall emacsvox-aural-speech-balance-function balance))
      (when-let* ((command
                   (emacsvox-aural-concrete-content-voice-command content)))
        (unless (string-empty-p command)
          (tts--protocol-queue-code command)))
      (if positioned-actions
          (emacsvox-aural--queue-positioned-content
           payload positioned-actions)
        (tts--protocol-queue-text payload))
      (when (emacsvox-aural-concrete-content-voice-command content)
        (tts--protocol-queue-code (tts-voice-reset-code)))
      (when
          (and
           (numberp balance)
           (not (zerop balance))
           (functionp emacsvox-aural-speech-balance-function))
        (funcall emacsvox-aural-speech-balance-function 0.0)))))

(defun emacsvox-aural--finish-concrete-plan
    (plan text text-supplied-p &optional pause)
  "Record and finish concrete PLAN after queueing.

TEXT is the final payload when TEXT-SUPPLIED-P is non-nil.  PAUSE is the
run's leading transport pause."
  (when (emacsvox-aural--marked-string-p text)
    (when emacsvox-aural--recording-observer
      (emacsvox-aural--recording-event 'redacted))
    ;; Deferred callbacks must also capture only the redacted payload.
    (setq text (emacsvox-aural--history-string text)))
  (let* ((emacsvox-aural--history-respect-icon-policy t)
         (presented-plan
          (when emacsvox-aural--presented-plan-collector
            (if text-supplied-p
                (emacsvox-aural--freeze-presentation-plan plan text)
              (emacsvox-aural--freeze-presentation-plan plan)))))
    (if text-supplied-p
        (emacsvox-aural-record-presentation plan text pause)
      (emacsvox-aural-record-presentation plan))
    (when emacsvox-aural--presented-plan-collector
      (funcall emacsvox-aural--presented-plan-collector presented-plan))
    (when
        (or
         (null (emacsvox-aural-concrete-plan-object-id plan))
         (emacsvox-aural-concrete-plan-object-end-p plan))
      (let ((queued-plan presented-plan))
        (emacsvox-aural--defer-delivery-effect
         (lambda ()
           (when emacsvox-aural-plan-presented-hook
             (let ((emacsvox-aural--history-respect-icon-policy t))
               (emacsvox-aural--call-independent-callback
                #'emacsvox-aural--notify-plan-presented
                (if queued-plan
                    (emacsvox-aural--history-value queued-plan)
                  (if text-supplied-p
                      (emacsvox-aural--freeze-presentation-plan plan text)
                    (emacsvox-aural--freeze-presentation-plan plan))))))))))
    plan))

(defun emacsvox-aural--coalescible-concrete-runs-p (left right)
  "Return non-nil when adjacent concrete runs LEFT and RIGHT can be joined.

Each run contains PLAN, final text, an optional leading pause, and optional
positioned actions."
  (and
   (emacsvox-aural--coalescible-concrete-run-boundary-p left right)
   (pcase-let ((`(,left-plan . ,_) left)
               (`(,right-plan . ,_) right))
     (equal
      (emacsvox-aural--concrete-content-transport-key
       (emacsvox-aural-concrete-plan-content left-plan))
      (emacsvox-aural--concrete-content-transport-key
       (emacsvox-aural-concrete-plan-content right-plan))))))

(defun emacsvox-aural--queue-concrete-run-group (runs)
  "Queue forward-ordered, transport-equivalent concrete RUNS together."
  (let* ((first (car runs))
         (last (car (last runs)))
         (first-plan (car first))
         (last-plan (car last))
         (payload
          (mapconcat
           (lambda (run) (nth 1 run))
           runs
           "")))
    (when-let* ((pause (nth 2 first)))
      (tts--protocol-silence pause))
    (dolist (action (emacsvox-aural-concrete-plan-before first-plan))
      (emacsvox-aural-queue-concrete-action
       action (emacsvox-aural-concrete-plan-context first-plan)))
    (emacsvox-aural--queue-concrete-content
     (emacsvox-aural-concrete-plan-content first-plan)
     payload)
    (dolist (action (emacsvox-aural-concrete-plan-after last-plan))
      (emacsvox-aural-queue-concrete-action
       action (emacsvox-aural-concrete-plan-context last-plan)))
    (dolist (run runs)
      (emacsvox-aural--finish-concrete-plan
       (car run) (nth 1 run) t (nth 2 run)))
    last-plan))

(defun emacsvox-aural-queue-concrete-runs (runs)
  "Queue adjacent concrete RUNS without artificial speech boundaries.

Each entry in RUNS contains PLAN, final text, an optional leading pause, and
optional positioned actions.  Adjacent runs are coalesced only within one
aural object when their effective speech transport settings match and no
action or pause separates them."
  (let* ((structured (emacsvox-aural--structured-capture-p))
         (emacsvox-aural--delivery-entry-kind
          (if structured 'structured-fallback
            emacsvox-aural--delivery-entry-kind))
         (emacsvox-aural--structured-runs-recorded-p structured)
         group previous)
    (when structured
      (dolist (run runs)
        (emacsvox-aural--capture-structured-run
         (car run) (nth 1 run) (nth 2 run) (nth 3 run))))
    (cl-labels
        ((flush
          ()
          (when group
            (setq group (nreverse group))
            (if (cdr group)
                (emacsvox-aural--queue-concrete-run-group group)
              (pcase-let ((`(,plan ,text ,pause . ,extra) (car group)))
                (when pause
                  (tts--protocol-silence pause))
                (let ((emacsvox-aural--queued-run-leading-pause pause))
                  (if (car extra)
                      (emacsvox-aural-queue-concrete-plan
                       plan text (car extra))
                    (emacsvox-aural-queue-concrete-plan plan text)))))
            (setq group nil
                  previous nil))))
      (dolist (run runs)
        (unless
            (and
             previous
             (emacsvox-aural--coalescible-concrete-runs-p previous run))
          (flush))
        (push run group)
        (setq previous run))
      (flush))))

(cl-defun emacsvox-aural-queue-concrete-plan
    (plan &optional (text nil text-supplied-p) positioned-actions)
  "Queue concrete PLAN in strict before, content, and after order.

When TEXT is supplied it replaces the plan's source text after normal TTS
cleanup, without rerunning semantic or contextual resolution.
POSITIONED-ACTIONS occur at UTF-8 offsets inside that final text."
  (let* ((structured (emacsvox-aural--structured-capture-p))
         (emacsvox-aural--delivery-entry-kind
          (if structured 'structured-fallback
            emacsvox-aural--delivery-entry-kind))
         (content (emacsvox-aural-concrete-plan-content plan))
         (payload
          (if text-supplied-p
              text
            (emacsvox-aural-concrete-content-text content))))
    (when (and structured (not emacsvox-aural--structured-runs-recorded-p))
      (emacsvox-aural--capture-structured-run
       plan payload emacsvox-aural--queued-run-leading-pause
       positioned-actions))
    (let ((context (emacsvox-aural-concrete-plan-context plan)))
      (dolist (action (emacsvox-aural-concrete-plan-before plan))
        (emacsvox-aural-queue-concrete-action action context)))
    (emacsvox-aural--queue-concrete-content
     content payload positioned-actions)
    (dolist (action (emacsvox-aural-concrete-plan-after plan))
      (emacsvox-aural-queue-concrete-action
       action (emacsvox-aural-concrete-plan-context plan)))
    (emacsvox-aural--finish-concrete-plan
     plan payload text-supplied-p
     emacsvox-aural--queued-run-leading-pause)))

(defun emacsvox-aural--standalone-cue (plan)
  "Return PLAN's one standalone cue action, or nil."
  (let* ((actions
          (append
           (emacsvox-aural-concrete-plan-before plan)
           (emacsvox-aural-concrete-plan-after plan)))
         (content (emacsvox-aural-concrete-plan-content plan)))
    (when
        (and
         (= (length actions) 1)
         (eq
          (emacsvox-aural-concrete-action-kind (car actions))
          'cue)
         (not (emacsvox-aural-concrete-content-text content)))
      (car actions))))

(defun emacsvox-aural--ensure-speaker ()
  "Ensure the TTS process needed for ordered plans is available."
  (unless
      (and
       (boundp 'tts-speaker-process)
       (process-live-p tts-speaker-process))
    (tts-initialize)))

(defun emacsvox-aural--concrete-action-output-p (action context)
  "Return non-nil when concrete ACTION produces output under CONTEXT."
  (pcase (emacsvox-aural-concrete-action-kind action)
    ('cue (emacsvox-aural-icons-enabled-p context))
    ((or 'pause 'speech 'tone) t)
    (_ nil)))

(defun emacsvox-aural--concrete-plan-output-p (plan)
  "Return non-nil when concrete PLAN has output under its frozen policy."
  (let* ((context (emacsvox-aural-concrete-plan-context plan))
         (content (emacsvox-aural-concrete-plan-content plan))
         (text (emacsvox-aural-concrete-content-text content)))
    (or
     (cl-some
      (lambda (action)
        (emacsvox-aural--concrete-action-output-p action context))
      (append
       (emacsvox-aural-concrete-plan-before plan)
       (emacsvox-aural-concrete-plan-after plan)))
     (and
      (emacsvox-aural-concrete-content-speak content)
      (stringp text)
      (not (string-empty-p text))))))

(defun emacsvox-aural--play-standalone-cue (cue)
  "Try CUE, returning nil if a local player failed to start playback."
  (let ((resource (emacsvox-aural-concrete-action-resource cue))
        (sample-id (emacsvox-aural-concrete-action-sample-id cue))
        (balance (emacsvox-aural-concrete-action-balance cue)))
    (condition-case err
        (progn
          (if (and (numberp balance) (not (zerop balance)))
              (emacsvox-sounds-play-concrete-cue resource sample-id balance)
            (emacsvox-sounds-play-concrete-cue resource sample-id))
          t)
      ((file-error emacsvox-sounds--sample-error)
       ;; A failed progress cue must not abort the command it accompanies.
       (unless emacsvox-play-program (signal (car err) (cdr err)))
       (emacsvox-aural-diagnostic-log-event
        'cue-playback-error :cue (emacsvox-aural-concrete-action-cue cue)
        :condition (car err))
       nil))))

(defun emacsvox-aural-present-legacy-icon (icon &optional context)
  "Present legacy ICON through concrete transport.
Resolve it using CONTEXT or the dynamically captured submission context."
  (pcase-let*
      ((context
        (or
         context
         (emacsvox-aural-capture-context
          nil
          (or emacsvox-aural-submission-occasion 'notification))))
       (`(,facts ,context)
        (emacsvox-aural--legacy-input
         icon emacsvox-aural-submission-facts context))
       (render
        (emacsvox-aural-resolve-legacy-icon icon context facts))
       (local-cue-p
        (let ((actions
               (append
                (emacsvox-aural-render-plan-before render)
                (emacsvox-aural-render-plan-after render))))
          (and
           (= (length actions) 1)
           (eq (emacsvox-aural-action-kind (car actions)) 'cue)
           (not (plist-get facts :content)))))
       (plan
        (emacsvox-aural-compile-plan
         render facts context
         (if local-cue-p 'local-cue 'queued-cue)))
       (cue (emacsvox-aural--standalone-cue plan))
       (icons-enabled
        (emacsvox-aural-icons-enabled-p
         (emacsvox-aural-concrete-plan-context plan))))
    (cond
     ((and cue icons-enabled)
      (when (emacsvox-aural--play-standalone-cue cue)
        (emacsvox-aural-record-presentation plan)
        (when emacsvox-aural-plan-presented-hook
          (emacsvox-aural--ensure-speaker)
          (emacsvox-aural--notify-plan-presented
           (emacsvox-aural--freeze-presentation-plan plan))
          (tts--protocol-dispatch))))
     (cue nil)
     ((or
       (emacsvox-aural-concrete-plan-before plan)
       (emacsvox-aural-concrete-plan-after plan))
      (emacsvox-aural--ensure-speaker)
      (emacsvox-aural-queue-concrete-plan plan)
      (tts--protocol-dispatch)))
    plan))

(defun emacsvox-aural-queue-legacy-icon (icon &optional context)
  "Resolve and queue legacy ICON concretely without dispatching.
Use CONTEXT when supplied, otherwise capture the submission context."
  (pcase-let*
      ((context
        (or
         context
         emacsvox-aural-submission-context
         (emacsvox-aural-capture-context nil 'continuous)))
       (`(,facts ,context)
        (emacsvox-aural--legacy-input
         icon emacsvox-aural-submission-facts context))
       (plan
        (emacsvox-aural-compile-plan
         (emacsvox-aural-resolve-legacy-icon icon context facts)
         facts context)))
    (emacsvox-aural-queue-concrete-plan plan)))

(defun emacsvox-aural-present (facts &optional context compatibility-actions)
  "Resolve, compile, queue, and dispatch semantic FACTS in CONTEXT.

COMPATIBILITY-ACTIONS are normalized source adapter records merged around the
semantic plan without resolving the semantic object more than once."
  (let* ((context
          (or
           context
           (emacsvox-aural-capture-context nil 'notification)))
         (plan
          (emacsvox-aural-compile-plan
           (emacsvox-aural--merge-object-compatibility
            (emacsvox-aural-resolve-active facts context)
            compatibility-actions facts context)
           facts context)))
    (when (emacsvox-aural--concrete-plan-output-p plan)
      (emacsvox-aural--ensure-speaker)
      (emacsvox-aural-call-with-delivery-transaction
       tts-speaker-process
       (lambda ()
         (emacsvox-aural-queue-concrete-plan plan)
         (tts--protocol-dispatch))))
    plan))

(provide 'emacsvox-aural-transport)

;;; emacsvox-aural-transport.el ends here

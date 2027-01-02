;;; emacsvox-aural-planner.el --- Source aural planner -*- lexical-binding: t; -*-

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

;; Infer presentation objects and formatting runs from captured source text,
;; resolve semantic policy once at the source boundary, and attach frozen
;; concrete plans.  This module performs no queueing or backend process work.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'emacsvox-aural-concrete)
(require 'emacsvox-aural-compiler)
(require 'emacsvox-aural-schemes)
(require 'emacsvox-aural-source)

(declare-function tts-get-voice-for-face "tts-speak" (face))

(defun emacsvox-aural--string-face-value (text position)
  "Return face value and source property for TEXT at POSITION."
  (let ((face
         (emacsvox-aural-source-text-property
          position 'face text)))
    (if face
        (cons face 'face)
      (when-let* ((font-lock-face
                   (emacsvox-aural-source-text-property
                    position 'font-lock-face text)))
        (cons font-lock-face 'font-lock-face)))))

(defun emacsvox-aural--muted-under-overlay-p (text position)
  "Check the original voice beneath a mirrored highlight in TEXT at POSITION.
Resolve local settings when reading.  They can change while the overlay
stays in place.  A later explicit voice supersedes the mirror."
  (let ((record (get-text-property position 'emacsvox--overlay-personality text)))
    (and (consp record)
         (equal (car record) (get-text-property position 'personality text))
         (emacsvox-aural-voice-inaudible-p
          (emacsvox-aural-filter-compatibility-voice
           (or (cdr record)
               (and (fboundp 'tts-get-voice-for-face)
                    (tts-get-voice-for-face
                     (car (emacsvox-aural--string-face-value text position))))))))))

(defun emacsvox-aural--string-style (text position &optional face-snapshot)
  "Return legacy personality or FACE-SNAPSHOT-derived style in TEXT."
  (let* ((faces (emacsvox-aural--source-face-names face-snapshot))
         (selection
          (when (and (memq 'region faces) (fboundp 'tts-get-voice-for-face))
            (cl-loop for record in face-snapshot
                     for face = (plist-get record :face)
                     for voice = (tts-get-voice-for-face face)
                     when voice return (and (eq face 'region)
                                            (eq (plist-get record :source) 'overlay)
                                            voice))))
         (source
          (emacsvox-aural-filter-compatibility-voice
           (or (emacsvox-aural-source-text-property position 'personality text)
               (when (fboundp 'tts-get-voice-for-face)
                 (or (cl-loop for face in (if selection (remq 'region faces) faces)
                              thereis (tts-get-voice-for-face face))
                     (tts-get-voice-for-face
                      (car (emacsvox-aural--string-face-value text position)))))))))
    ;; Highlight ordinary selected text without flattening emphasis.
    ;; A muted selection or source must still be silent.
    (when selection
      (setq selection (emacsvox-aural-filter-compatibility-voice selection)))
    (cond
     ((emacsvox-aural-voice-inaudible-p selection) selection)
     ((emacsvox-aural--muted-under-overlay-p text position) 'inaudible)
     (t (or source selection)))))

(defun emacsvox-aural--next-non-nil-property
    (text position property limit)
  "Return next position after POSITION where PROPERTY becomes non-nil.

Return LIMIT when PROPERTY has no later non-nil value in TEXT."
  (let ((next position)
        found)
    (while (and (< next limit) (not found))
      (setq
       next
       (next-single-property-change next property text limit))
      (when
          (and
           (< next limit)
           (get-text-property next property text))
        (setq found next)))
    (or found limit)))

(defun emacsvox-aural--object-end (text position)
  "Return the inferred aural-object boundary in TEXT after POSITION."
  (let* ((limit (length text))
         (explicit
          (get-text-property
           position emacsvox-aural-object-property text))
         (icon-boundary
          (emacsvox-aural--next-non-nil-property
           text position 'auditory-icon limit))
         (object-boundary
          (next-single-property-change
           position emacsvox-aural-object-property text limit)))
    ;; Two touching single-character controls share the same icon
    ;; value.  Their separate starts still identify two actions.
    (when (eq (get-text-property position 'auditory-icon text) 'button)
      (setq icon-boundary
            (emacsvox-aural--next-non-nil-property
             text position 'emacsvox-aural--button-start icon-boundary)))
    (if explicit
        (min object-boundary icon-boundary)
      (min
       object-boundary
       icon-boundary
       (next-single-property-change
        position emacsvox-aural-facts-property text limit)
       (next-single-property-change
        position emacsvox-aural-module-property text limit)
       (next-single-property-change
        position emacsvox-aural-occasion-property text limit)))))

(defun emacsvox-aural--run-end (text position limit)
  "Return the next formatting-run boundary in TEXT before LIMIT."
  (let (
        boundaries)
    (dolist
        (property
         (list
          'personality 'emacsvox--overlay-personality 'face 'font-lock-face
          emacsvox-aural-source-faces-property
          'pause
          emacsvox-aural-facts-property
          emacsvox-aural-module-property
          emacsvox-aural-occasion-property
          emacsvox-aural-object-property))
      (push
       (next-single-property-change position property text limit)
       boundaries))
    (apply #'min boundaries)))

(defun emacsvox-aural--merge-facts (base local)
  "Return semantic facts formed from BASE and run-local LOCAL."
  (unless
      (or
       (null local)
       (and
        (listp local)
        (proper-list-p local)
        (zerop (% (length local) 2))))
    (emacsvox-aural--transport-error
     "Run-local semantic facts must be a plist: %S" local))
  (emacsvox-aural-merge-facts base local))

(defun emacsvox-aural--legacy-input (icon facts context)
  "Return concrete source FACTS and CONTEXT for legacy ICON."
  (let* ((semantic
          (alist-get icon emacsvox-aural-legacy-icon-semantics))
         (facts (copy-tree facts))
         (events
          (append
           (when-let* ((event (plist-get facts :event))) (list event))
           (copy-sequence (plist-get facts :events))
           (when semantic (list semantic)))))
    (list
     (if events
         (plist-put facts :events (delete-dups events))
       facts)
     (plist-put (copy-tree context) :legacy-cue icon))))

(defun emacsvox-aural--capture-source-run
    (text position end base-facts base-context object-icon)
  "Capture one source formatting run from POSITION to END in TEXT."
  (let* ((explicit
          (emacsvox-aural-source-text-property
           position 'personality text))
         (face-snapshot
          (emacsvox-aural--string-face-snapshot text position))
         (legacy-faces
          (emacsvox-aural--source-face-names face-snapshot))
         (run-context (copy-tree base-context))
         (legacy
          (and
           (if (plist-member run-context :voice-lock-enabled)
               (plist-get run-context :voice-lock-enabled)
             (emacsvox-aural-voice-lock-enabled-p))
           (emacsvox-aural--string-style
            text position face-snapshot)))
         (local-facts
          (get-text-property
           position emacsvox-aural-facts-property text))
         (run-facts
          (emacsvox-aural--merge-facts base-facts local-facts))
         (module
          (get-text-property
           position emacsvox-aural-module-property text))
         (occasion
          (get-text-property
           position emacsvox-aural-occasion-property text)))
    (when module
      (setq run-context (plist-put run-context :module module)))
    (when occasion
      (setq run-context (plist-put run-context :occasion occasion)))
    (when legacy-faces
      (setq
       run-context
       (plist-put
        run-context :legacy-faces (copy-sequence legacy-faces)))
      (setq
       run-context
       (plist-put
        run-context :legacy-face-source
        (emacsvox-aural--source-face-summary face-snapshot)))
      (setq
       run-context
       (plist-put
        run-context :legacy-face-provenance
        (copy-tree face-snapshot))))
    (when legacy
      (setq
       run-context
       (plist-put run-context :legacy-personality legacy))
      (setq
       run-context
       (plist-put
        run-context :legacy-source
        (if explicit 'personality-property 'face))))
    (when object-icon
      (pcase-let
          ((`(,legacy-facts ,legacy-context)
            (emacsvox-aural--legacy-input
             object-icon run-facts run-context)))
        (setq
         run-facts legacy-facts
         run-context legacy-context)))
    (emacsvox-aural--make-source-run
     :start position
     :end end
     :facts run-facts
     :context run-context
     :icon object-icon)))

(defun emacsvox-aural--resolve-source-run-anchors (run anchors)
  "Resolve source RUN's presentation once for lifecycle ANCHORS."
  (let ((facts (emacsvox-aural-source-run-facts run))
        (context (emacsvox-aural-source-run-context run))
        (icon (emacsvox-aural-source-run-icon run)))
    (if icon
        (emacsvox-aural--resolve-legacy-icon-inputs-for-anchors
         icon (list (cons facts context)) anchors)
      (emacsvox-aural--resolve-active-inputs-for-anchors
       (list (cons facts context)) anchors))))

(defun emacsvox-aural--resolve-source-object (runs anchor)
  "Resolve RUNS as one aural object for ANCHOR."
  (let* ((icon (emacsvox-aural-source-run-icon (car runs)))
         (inputs
          (mapcar
           (lambda (run)
             (cons
              (emacsvox-aural-source-run-facts run)
              (emacsvox-aural-source-run-context run)))
           runs)))
    (if icon
        (emacsvox-aural-resolve-legacy-icon-inputs
         icon inputs anchor)
      (emacsvox-aural-resolve-active-inputs inputs anchor))))

(defun emacsvox-aural--actions-not-in
    (actions other id-function)
  "Return ACTIONS whose IDs do not occur in OTHER using ID-FUNCTION."
  (let ((other-ids (mapcar id-function other)))
    (cl-remove-if
     (lambda (action)
       (memq (funcall id-function action) other-ids))
     actions)))

(defun emacsvox-aural--merge-rule-provenance (&rest plans)
  "Return matching rules, scores, and semantic matches from render PLANS."
  (let (rules scores semantic-matches)
    (dolist (plan plans)
      (when plan
        (dolist (rule (emacsvox-aural-render-plan-matched-rules plan))
          (unless (memq rule rules)
            (setq rules (append rules (list rule)))))
        (dolist (score (emacsvox-aural-render-plan-rule-scores plan))
          (setq scores (assq-delete-all (car score) scores))
          (setq scores (append scores (list score))))
        (dolist
            (match (emacsvox-aural-render-plan-semantic-matches plan))
          (setq semantic-matches (assq-delete-all (car match) semantic-matches))
          (setq semantic-matches (append semantic-matches (list match))))))
    (list
     :rules rules
     :scores scores
     :semantic-matches semantic-matches)))

(defun emacsvox-aural--compatibility-action-id
    (icon index action-id)
  "Return a transaction-local ID for ICON action ACTION-ID at INDEX."
  (intern
   (format
    "compatibility-%s-%d-%s"
    icon index action-id)))

(defun emacsvox-aural--compatibility-render-plan
    (action facts context index)
  "Resolve compatibility ACTION under FACTS and CONTEXT at INDEX."
  (let ((phase (plist-get action :phase))
        (kind (plist-get action :kind))
        (icon (plist-get action :value)))
    (unless (and (memq phase '(before after))
                 (eq kind 'legacy-icon)
                 (symbolp icon))
      (emacsvox-aural--transport-error
       "Invalid source compatibility action: %S" action))
    (let* ((render
            (emacsvox-aural-resolve-legacy-icon-adapter
             icon context facts))
           (actions
            (mapcar
             (lambda (source-action)
               (let ((copy (copy-emacsvox-aural-action source-action)))
                 (setf
                  (emacsvox-aural-action-id copy)
                  (emacsvox-aural--compatibility-action-id
                   icon index
                   (emacsvox-aural-action-id source-action)))
                 copy))
             (append
              (emacsvox-aural-render-plan-before render)
              (emacsvox-aural-render-plan-after render)))))
      (emacsvox-aural--make-render-plan
       :before (and (eq phase 'before) actions)
       :content (emacsvox-aural--make-content-style :speak t)
       :after (and (eq phase 'after) actions)
       :matched-rules
       (copy-sequence (emacsvox-aural-render-plan-matched-rules render))
       :rule-scores
       (copy-tree (emacsvox-aural-render-plan-rule-scores render))
       :semantic-matches
       (copy-tree
        (emacsvox-aural-render-plan-semantic-matches render))))))

(defun emacsvox-aural--merge-object-compatibility
    (object-plan actions facts context)
  "Merge ordered compatibility ACTIONS into semantic OBJECT-PLAN."
  (if (null actions)
      object-plan
    (let* ((compatibility-plans
            (cl-loop
             for action in actions
             for index from 1
             collect
             (emacsvox-aural--compatibility-render-plan
              action facts context index)))
           (provenance
            (apply
             #'emacsvox-aural--merge-rule-provenance
             object-plan compatibility-plans)))
      (emacsvox-aural--make-render-plan
       :before
       (append
        (apply
         #'append
         (mapcar
          #'emacsvox-aural-render-plan-before
          compatibility-plans))
        (emacsvox-aural-render-plan-before object-plan))
       :content (emacsvox-aural-render-plan-content object-plan)
       :after
       (append
        (emacsvox-aural-render-plan-after object-plan)
        (apply
         #'append
         (mapcar
          #'emacsvox-aural-render-plan-after
          compatibility-plans)))
       :matched-rules (plist-get provenance :rules)
       :rule-scores (plist-get provenance :scores)
       :semantic-matches (plist-get provenance :semantic-matches)))))

(defun emacsvox-aural--combine-run-plan
    (object-plan run-plan transition-plan previous-transition next-transition
     first-p last-p)
  "Return one render plan combining object, run, and transition lifetimes."
  (let* ((transition-before
          (emacsvox-aural--actions-not-in
           (emacsvox-aural-render-plan-before transition-plan)
           (and
            previous-transition
            (emacsvox-aural-render-plan-before previous-transition))
           #'emacsvox-aural-action-id))
         (transition-after
          (emacsvox-aural--actions-not-in
           (emacsvox-aural-render-plan-after transition-plan)
           (and
            next-transition
            (emacsvox-aural-render-plan-after next-transition))
           #'emacsvox-aural-action-id))
         (provenance
          (emacsvox-aural--merge-rule-provenance
           object-plan run-plan transition-plan)))
    (emacsvox-aural--make-render-plan
     :before
     (append
      (and first-p (emacsvox-aural-render-plan-before object-plan))
      transition-before
      (emacsvox-aural-render-plan-before run-plan))
     :content (emacsvox-aural-render-plan-content run-plan)
     :after
     (append
      (emacsvox-aural-render-plan-after run-plan)
      transition-after
      (and last-p (emacsvox-aural-render-plan-after object-plan)))
     :matched-rules (plist-get provenance :rules)
     :rule-scores (plist-get provenance :scores)
     :semantic-matches (plist-get provenance :semantic-matches))))

(defun emacsvox-aural--compile-run-plan
    (source-plan run object-id run-id first-p last-p)
  "Compile SOURCE-PLAN once for RUN nested in OBJECT-ID."
  (let ((concrete
         (emacsvox-aural-compile-plan
          source-plan
          (emacsvox-aural-source-run-facts run)
          (emacsvox-aural-source-run-context run))))
    (setf (emacsvox-aural-concrete-plan-object-id concrete) object-id
          (emacsvox-aural-concrete-plan-run-id concrete) run-id
          (emacsvox-aural-concrete-plan-object-start-p concrete) first-p
          (emacsvox-aural-concrete-plan-object-end-p concrete) last-p)
    concrete))

(defun emacsvox-aural--compile-positioned-facts (facts context)
  "Compile semantic FACTS into actions frozen at one source position."
  (unless
      (and (listp facts) (proper-list-p facts)
           (zerop (% (length facts) 2)))
    (emacsvox-aural--transport-error
     "Positioned semantic facts must be a plist: %S" facts))
  (let* ((render
          (emacsvox-aural-resolve-active-inputs
           (list (cons facts context)) 'run))
         (concrete (emacsvox-aural-compile-plan render facts context))
         (actions
          (append
           (emacsvox-aural-concrete-plan-before concrete)
           (emacsvox-aural-concrete-plan-after concrete))))
    (when
        (cl-some
         (lambda (action)
           (eq (emacsvox-aural-concrete-action-kind action) 'speech))
         actions)
      (emacsvox-aural--transport-error
       "Positioned speech actions require a speech-span boundary: %S" facts))
    (mapcar
     (lambda (action)
       (emacsvox-aural--make-concrete-positioned-action
        :action action :context (copy-tree context)))
     actions)))

(defun emacsvox-aural--prepare-positioned-actions (text start end)
  "Compile positioned semantic facts between START and END in TEXT."
  (let ((position start))
    (while (< position end)
      (when-let* ((entries
                   (get-text-property
                    position emacsvox-aural-positioned-facts-property text)))
        (unless (and (listp entries) (proper-list-p entries))
          (emacsvox-aural--transport-error
           "Positioned semantic facts must be a list: %S" entries))
        (let* ((plan
                (get-text-property
                 position emacsvox-aural-concrete-plan-property text))
               (context
                (and plan (emacsvox-aural-concrete-plan-context plan)))
               actions)
          (unless context
            (emacsvox-aural--transport-error
             "Positioned semantic facts have no concrete source context"))
          (dolist (facts entries)
            (setq
             actions
             (append
              actions
              (emacsvox-aural--compile-positioned-facts facts context))))
          (when actions
            (add-text-properties
             position (1+ position)
             (list emacsvox-aural-concrete-positioned-actions-property actions)
             text))))
      (setq
       position
       (next-single-property-change
        position emacsvox-aural-positioned-facts-property text end)))))

(defun emacsvox-aural--compile-source-runs (runs object-id compatibility-actions &optional previous)
  "Compile RUNS in OBJECT-ID with COMPATIBILITY-ACTIONS after the PREVIOUS plan."
  (let* ((object-render
            (emacsvox-aural--merge-object-compatibility
             (emacsvox-aural--resolve-source-object runs 'object)
             compatibility-actions
             (emacsvox-aural-source-run-facts (car runs))
             (emacsvox-aural-source-run-context (car runs))))
           (lifetime-renders
            (let ((emacsvox-aural--match-cache
                   (and (> (length runs) 8) (make-hash-table :test #'eq)))
                  (emacsvox-aural--match-cache-count 0))
              (mapcar
               (lambda (run)
                 (emacsvox-aural--resolve-source-run-anchors
                  run '(run transition)))
               runs)))
           (run-renders
            (mapcar
             (lambda (renders) (alist-get 'run renders))
             lifetime-renders))
           (transition-renders
            (mapcar
             (lambda (renders) (alist-get 'transition renders))
             lifetime-renders))
           (count (length runs)))
      (cl-loop
       for run in runs
       for run-render in run-renders
       for transition-render in transition-renders
       for index from 0
       for previous-render in (cons nil transition-renders)
       for next-render in (append (cdr transition-renders) (list nil))
       for first-p = (zerop index)
       for last-p = (= index (1- count))
       collect
       (let* ((source-plan
               (emacsvox-aural--combine-run-plan
                object-render run-render transition-render
                previous-render next-render first-p last-p))
              ;; An inline control starts a new plan inside the same
              ;; quotation.  Keep the control's cue without introducing
              ;; the passage again.  A link read alone has no prior plan.
              (continued
               (and first-p previous (emacsvox-aural-source-run-icon run)
                    (eq (car-safe object-id) 'mail-quotation)
                    (equal object-id (emacsvox-aural-concrete-plan-object-id previous)))))
         (when continued
           (setf (emacsvox-aural-render-plan-before source-plan)
                 (cl-remove-if
                  (lambda (action)
                    (memq (emacsvox-aural-action-id action)
                          '(mail-quote-sound-1 mail-quote-sound-2
                            mail-quote-sound-3 mail-quote-sound-4)))
                  (emacsvox-aural-render-plan-before source-plan))))
         (emacsvox-aural--compile-run-plan source-plan run object-id index first-p last-p)))))

(defun emacsvox-aural-replan-runs (runs &optional context-function)
  "Resolve captured RUNS using current rules, preserving object boundaries.
RUNS contain (PLAN TEXT PAUSE) entries, as returned by presentation history.
CONTEXT-FUNCTION may return a private context for each captured context.
No source buffer is read and the original plans are never changed.  Older
native records without captured adapter inputs must be recorded again."
  (let (result)
    (while runs
      (let* ((first (caar runs))
             (object-id (emacsvox-aural-concrete-plan-object-id first))
             (context (emacsvox-aural-concrete-plan-context first))
             (group (list (pop runs))))
        (while (and object-id runs
                    (not (emacsvox-aural-concrete-plan-object-end-p
                          (caar group)))
                    (not (emacsvox-aural-concrete-plan-object-start-p (caar runs)))
                    (equal object-id
                           (emacsvox-aural-concrete-plan-object-id (caar runs))))
          (push (pop runs) group))
        (setq group (nreverse group))
        (when (and object-id
                   (not (plist-member context :aural-source-compatibility-actions)))
          (user-error "This older record lacks preview inputs; record the feedback again"))
        (let* ((source-runs
                (mapcar
                 (lambda (entry)
                   (let* ((plan (car entry))
                          (captured (copy-tree (emacsvox-aural-concrete-plan-context plan))))
                     (emacsvox-aural--make-source-run
                      :facts (plist-put (copy-tree (emacsvox-aural-concrete-plan-facts plan))
                                        :content (cadr entry))
                      :context (if context-function (funcall context-function captured) captured)
                      :icon (plist-get captured :legacy-cue))))
                 group))
               (plans (if object-id
                          (emacsvox-aural--compile-source-runs
                           source-runs object-id
                           (plist-get context :aural-source-compatibility-actions)
                           (caar result))
                        (mapcar
                         (lambda (run)
                           (let ((facts (emacsvox-aural-source-run-facts run))
                                 (ctx (emacsvox-aural-source-run-context run)))
                             (emacsvox-aural-compile-plan
                              (emacsvox-aural-resolve-active facts ctx) facts ctx)))
                         source-runs))))
          (cl-mapc
           (lambda (plan original)
             (push (list plan (cadr original) (caddr original)) result))
           plans group))))
    (nreverse result)))

(defun emacsvox-aural--prepare-object
    (text start end base-facts base-context object-id
          &optional compatibility-actions)
  "Attach frozen nested plans to one object from START to END in TEXT."
  (setq base-context
        (plist-put (copy-tree base-context) :aural-source-compatibility-actions
                   (copy-tree compatibility-actions)))
  (setq base-context
        (plist-put base-context :emoji-policy
                   (emacsvox-emoji--item-policy
                    (substring text start end) (plist-get base-context :emoji-policy))))
  (let ((object-icon (get-text-property start 'auditory-icon text))
        (position start)
        runs)
    (while (< position end)
      (let ((run-end (emacsvox-aural--run-end text position end)))
        (push
         (emacsvox-aural--capture-source-run
          text position run-end base-facts base-context object-icon)
         runs)
        (setq position run-end)))
    (setq runs (nreverse runs))
    (cl-mapc
     (lambda (run concrete)
       (add-text-properties
        (emacsvox-aural-source-run-start run)
        (emacsvox-aural-source-run-end run)
        (list emacsvox-aural-concrete-plan-property concrete) text))
     runs (emacsvox-aural--compile-source-runs
           runs object-id compatibility-actions
           (and (> start 0)
                (get-text-property (1- start) emacsvox-aural-concrete-plan-property text))))
    (emacsvox-aural--prepare-positioned-actions text start end)))

(defun emacsvox-aural-prepare-text
    (text &optional facts context compatibility-actions)
  "Freeze object and formatting-run decisions in TEXT.

FACTS default to `emacsvox-aural-submission-facts'.  CONTEXT defaults to the
dynamically captured submission context or a fresh source-buffer snapshot.
The returned string retains legacy properties and adds concrete nested plans.
One inferred object spans the submission until semantic context or a queued
icon changes.  `emacsvox-aural-object-property' can group complex runs
explicitly.  COMPATIBILITY-ACTIONS, when non-nil, are normalized source
adapter records applied to the first explicit presentation object."
  (unless (stringp text)
    (emacsvox-aural--transport-error
     "Aural text preparation requires a string: %S" text))
  (emacsvox-aural-voice-runtime--call-with-resolution-snapshot
   (lambda ()
     (emacsvox-aural--prepare-text-with-voices
      text facts context compatibility-actions))))

(defun emacsvox-aural--prepare-text-with-voices
    (text facts context compatibility-actions)
  "Prepare TEXT with FACTS, CONTEXT and COMPATIBILITY-ACTIONS in one snapshot."
  (let* ((prepared
          (copy-sequence (emacsvox-aural-annotate-source-text text)))
         (base-facts (or facts emacsvox-aural-submission-facts))
         (base-context
          (copy-tree
           (or
            context
            emacsvox-aural-submission-context
            (emacsvox-aural-capture-context))))
         (position 0)
         (length (length prepared))
         (sequence 0))
    (unless (plist-member base-context :emoji-policy)
      (setq base-context (plist-put base-context :emoji-policy (emacsvox-emoji--snapshot))))
    (while (< position length)
      (let* ((end (emacsvox-aural--object-end prepared position))
             (explicit
              (get-text-property
               position emacsvox-aural-object-property prepared))
             (object-id
              (or explicit
                  (list 'inferred-object (cl-incf sequence)))))
        (emacsvox-aural--prepare-object
         prepared position end base-facts base-context object-id
         compatibility-actions)
        (setq position end
              compatibility-actions nil)))
    prepared))

(defun emacsvox-aural--prepare-emoji-text (text)
  "Name emoji in prepared TEXT once, using each object's captured policy.
This runs after explicit pronunciations and before transport chunking.  Clone
plans when adding explanation evidence; never alter retained source plans."
  (let ((position 0) enabled)
    (while (and (not enabled) (< position (length text)))
      (let ((plan (get-text-property position emacsvox-aural-concrete-plan-property text)))
        (setq enabled (and plan (plist-get (plist-get (emacsvox-aural-concrete-plan-context plan)
                                                      :emoji-policy) :enabled))))
      (setq position (next-single-property-change position emacsvox-aural-concrete-plan-property
                                                  text (length text))))
    (if (not enabled) text
      (let ((text (copy-sequence text)) (position 0) pieces)
        ;; An object boundary is allowed inside a joined sequence.  Protect the
        ;; entire sequence before dividing into items, so neither piece is named.
        (while (< position (length text))
          (let ((end (emacsvox-emoji--sequence-end text position)))
            (unless (emacsvox-emoji--replaceable-p text position end)
              (put-text-property position end 'emacsvox-emoji-blocked t text))
            (setq position end)))
        (setq position 0)
        (while (< position (length text))
          (let* ((plan (get-text-property position emacsvox-aural-concrete-plan-property text))
                 (id (and plan (emacsvox-aural-concrete-plan-object-id plan)))
                 (end (next-single-property-change position emacsvox-aural-concrete-plan-property
                                                   text (length text))))
            (while (and id (< end (length text))
                        (let ((next (get-text-property end emacsvox-aural-concrete-plan-property text)))
                          (and next (equal id (emacsvox-aural-concrete-plan-object-id next))
                               (not (emacsvox-aural-concrete-plan-object-start-p next)))))
              (setq end (next-single-property-change end emacsvox-aural-concrete-plan-property
                                                     text (length text))))
            (let* ((policy (and plan (plist-get (emacsvox-aural-concrete-plan-context plan) :emoji-policy)))
                   (result (emacsvox-emoji--prepare (substring text position end) policy))
                   (output (plist-get result :text))
                   (replacements (plist-get result :replacements))
                   (offset 0) (copies (make-hash-table :test #'eq)))
              (when (or replacements (plist-get result :diagnostics))
                (while (< offset (length output))
                  (let* ((original (get-text-property offset emacsvox-aural-concrete-plan-property output))
                         (limit (next-single-property-change offset emacsvox-aural-concrete-plan-property
                                                             output (length output))))
                    (when original
                      (let ((copy (or (gethash original copies)
                                      (let ((copy (copy-emacsvox-aural-concrete-plan original)))
                                        (setf (emacsvox-aural-concrete-plan-context copy)
                                              (plist-put (copy-tree (emacsvox-aural-concrete-plan-context original))
                                                         :emoji-naming
                                                         (list :replacements replacements
                                                               :diagnostics (plist-get result :diagnostics))))
                                        (puthash original copy copies)))))
                        (put-text-property offset limit emacsvox-aural-concrete-plan-property copy output)))
                    (setq offset limit))))
              (push output pieces))
            (setq position end)))
        (apply #'concat (nreverse pieces))))))

(defun emacsvox-aural-prepared-text-p (text)
  "Return non-nil when every character of nonempty TEXT has a concrete plan."
  (and
   (stringp text)
   (> (length text) 0)
   (not
    (text-property-any
     0 (length text) emacsvox-aural-concrete-plan-property nil text))))

(defun emacsvox-aural-concrete-plan-at (position &optional object)
  "Return the concrete aural plan at POSITION in OBJECT."
  (get-text-property
   position emacsvox-aural-concrete-plan-property object))

(provide 'emacsvox-aural-planner)

;;; emacsvox-aural-planner.el ends here

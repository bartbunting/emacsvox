;;; emacsvox-corfu.el --- Speech-enable Corfu -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop corfu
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
;; CORFU ==  Completion Overlay Region FUnction.
;; This module speech-enables corfu.

;;; Code:

;;; Forward variable declarations:

(defvar corfu--candidates)
(defvar corfu--index)
(defvar corfu--metadata)
(defvar corfu--preselect)
(defvar corfu--total)
(defvar corfu-auto)
(defvar corfu-map)
(defvar corfu-mode-major-mode)
(defvar corfu-mode-set-explicitly)
(defvar corfu-mode--set-explicitly)
(defvar emacsvox-terminal--draft-completion-function)
(defvar emacsvox-advice-completion--provider)
(defvar emacsvox-advice-completion--voice-state)
(defvar emacsvox--completion-choice)

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-aural-provider-workflows)
(require 'emacsvox-aural-submission)
(require 'corfu nil 'noerror)
(declare-function global-corfu-mode-enable-in-buffer "corfu" ())
(declare-function corfu-mode "corfu" (&optional arg))
(declare-function corfu-insert "corfu" ())
(declare-function corfu-quit "corfu" ())
(declare-function corfu--preview-current-p "corfu" ())
(declare-function emacsvox-advice-completion--clear-voices "emacsvox-advice-completion")
(declare-function emacsvox-advice-completion--preview-choice "emacsvox-advice-completion")
(declare-function emacsvox-advice-completion--restore-result "emacsvox-advice-completion")
(declare-function emacsvox-speak--highlight-text "emacsvox-speak" (text start end voice))
(declare-function emacsvox--insertion-invisible-p "emacsvox-advice-editing")

;;;  Map Faces:

(defconst emacsvox-corfu--face-map
  '((corfu-default voice-smoothen)
    (corfu-current voice-bolden)
    (corfu-bar voice-monotone)
    (corfu-border voice-smoothen)
    (corfu-annotations voice-annotate)
    (corfu-deprecated voice-monotone-extra))
  "Voice mappings for current Corfu faces.")

(voice-setup-add-map emacsvox-corfu--face-map)

;;;  State tracking:

(defvar emacsvox-corfu--start nil
  "Start of the input for an exact match confirmed without inserting a row.")

(defvar-local emacsvox-corfu--voices nil
  "Provisional voices for the current expansion or cycle.")

(defvar-local emacsvox-corfu--prev-candidate nil
  "Previously spoken candidate.")

(defvar-local emacsvox-corfu--prev-index -1
  "Previously spoken candidate index.")

(defvar-local emacsvox-corfu--prev-total 0
  "Previously announced number of candidates.")

(defvar-local emacsvox-corfu--session-active-p nil
  "Non-nil after the current Corfu completion session is announced.")

(defvar-local emacsvox-corfu--pending-expansion nil
  "Initial completion expansion awaiting Corfu's candidate update.")

(defvar-local emacsvox-corfu--draft-provider nil
  "Corfu provider enabled for a temporary editable draft in this buffer.")

(defvar emacsvox-corfu--draft-buffer nil
  "Buffer whose explicit draft lookup is in progress.")

(defun emacsvox-corfu--prepare-draft ()
  "Recheck global Corfu on explicit completion in a newly editable draft.
Global mode may have skipped the buffer while it was read-only.
Respect local completion providers, mode exclusions and explicit opt-outs."
  (when (and (bound-and-true-p global-corfu-mode)
             (not (bound-and-true-p corfu-mode))
             (not (local-variable-p 'completion-in-region-function))
             (fboundp 'global-corfu-mode-enable-in-buffer))
    ;; Emacs 30 remembers a previous attempt in the same major mode.
    ;; Keep the temporary activation separate from an explicit mode change.
    (let ((corfu-mode-major-mode nil)
          (corfu-mode-set-explicitly (bound-and-true-p corfu-mode-set-explicitly))
          (corfu-auto nil))
      (global-corfu-mode-enable-in-buffer))
    (when (bound-and-true-p corfu-mode)
      (setq emacsvox-corfu--draft-provider completion-in-region-function))))

(defun emacsvox-corfu--complete-draft (original complete)
  "Call ORIGINAL on COMPLETE with Corfu's keys confined to the draft popup.
A local binding for physical Return can otherwise submit the line even
though Corfu owns Control-M.  Keep the global Corfu map unchanged."
  (emacsvox-corfu--prepare-draft)
  (if (not (bound-and-true-p corfu-mode))
      (funcall original complete)
    (let ((map (make-sparse-keymap)))
      (set-keymap-parent map corfu-map)
      (unless (lookup-key corfu-map [return])
        (define-key map [return] (or (lookup-key corfu-map "\r") #'corfu-insert)))
      (unless (lookup-key corfu-map [tab])
        (define-key map [tab] (lookup-key corfu-map "\t")))
      (let ((corfu-map map)
            (emacsvox-corfu--draft-buffer (current-buffer)))
        (funcall original complete)))))

(defun emacsvox-corfu--draft-candidates (function)
  "Report stale positions returned by FUNCTION before Corfu tries another source.
Corfu silently skips a field that no longer contains point.  The draft
reader can retry the original lookup if only its location changed."
  (let* ((start (point-min)) (end (point-max))
         (data (funcall function)))
    (pcase data
      (`(,from ,to ,_ . ,_)
       (when (and (eq emacsvox-corfu--draft-buffer (current-buffer))
                  (/= start (point-min))
                  (integer-or-marker-p from) (integer-or-marker-p to)
                  (<= start from to end)
                  (not (<= (point-min) from (point) to (point-max))))
         (signal 'args-out-of-range (list (current-buffer) from to)))))
    data))

(defun emacsvox-corfu--draft-capf (original function &rest args)
  "Let ORIGINAL check FUNCTION while preserving its identity for later calls."
  (if (not (eq emacsvox-corfu--draft-buffer (current-buffer)))
      (apply original function args)
    (let* ((checked (lambda () (emacsvox-corfu--draft-candidates function)))
           (result (apply original checked args)))
      (if (eq checked (car-safe result)) (cons function (cdr result)) result))))

(defun emacsvox-corfu--finish-draft ()
  "Close this draft's popup and release only the provider enabled for it."
  (when-let* ((completion-in-region-mode)
              ((bound-and-true-p corfu-mode))
              (map (cdr (assq 'completion-in-region-mode minor-mode-overriding-map-alist)))
              ((or (eq map corfu-map) (eq (keymap-parent map) corfu-map)))
              (end (nth 1 (bound-and-true-p completion-in-region--data)))
              ((markerp end)) ((eq (marker-buffer end) (current-buffer))))
    (corfu-quit))
  (when-let* ((provider emacsvox-corfu--draft-provider))
    (setq emacsvox-corfu--draft-provider nil)
    (when (and (bound-and-true-p corfu-mode) (eq provider completion-in-region-function)
               (not (bound-and-true-p corfu-mode-set-explicitly))
               (not (bound-and-true-p corfu-mode--set-explicitly)))
      ;; Emacs 30 and 31 use different names for the explicit choice flag.
      (let ((corfu-mode-set-explicitly nil) (corfu-mode--set-explicitly nil))
        (corfu-mode -1)))))

(with-eval-after-load 'emacsvox-terminal-draft-completion
  (add-function :around emacsvox-terminal--draft-completion-function
                #'emacsvox-corfu--complete-draft)
  (add-hook 'emacsvox-terminal--draft-finish-hook #'emacsvox-corfu--finish-draft))

;;;  Helper functions:

(defun emacsvox-corfu--reset-state ()
  "Reset aural state for the current Corfu completion session."
  (setq emacsvox-corfu--prev-candidate nil
        emacsvox-corfu--prev-index -1
        emacsvox-corfu--prev-total 0
        emacsvox-corfu--session-active-p nil
        emacsvox-corfu--pending-expansion nil))

(defun emacsvox-corfu--total ()
  "Return the number of current Corfu candidates."
  (if (and (boundp 'corfu--total)
           (integerp corfu--total))
      corfu--total
    (length (and (boundp 'corfu--candidates) corfu--candidates))))

(defun emacsvox-corfu--voice (text personality)
  "Use PERSONALITY for the parts of TEXT without an explicit voice."
  (when (and (stringp text) (not (string-empty-p text)))
    (let ((copy (copy-sequence text)) (start 0))
      (while (< start (length text))
        (let ((end (next-single-property-change start 'personality text (length text))))
          (unless (get-text-property start 'personality text)
            (emacsvox-speak--highlight-text copy start end personality))
          (setq start end)))
      copy)))

(defun emacsvox-corfu--metadata-function (property)
  "Return the current Corfu metadata function for PROPERTY."
  (when (bound-and-true-p corfu--metadata)
    (if (fboundp 'corfu--metadata-get)
        (corfu--metadata-get property)
      (completion-metadata-get corfu--metadata property))))

(defun emacsvox-corfu--candidate-affixes (candidate)
  "Return speech prefix and suffix for CANDIDATE."
  (let ((affixation
         (emacsvox-corfu--metadata-function 'affixation-function))
        (annotation
         (emacsvox-corfu--metadata-function 'annotation-function)))
    (cond
     ((functionp affixation)
      (pcase (car (funcall affixation (list candidate)))
        (`(,_candidate ,prefix ,suffix)
         (list prefix suffix))
        (_ nil)))
     ((functionp annotation)
      (list nil (funcall annotation candidate))))))

(defun emacsvox-corfu--choice (&optional index count-only-p)
  "Save the choice, affixes and position before Corfu clears the list.
INDEX defaults to the current candidate.  Use just the total for COUNT-ONLY-P."
  (let ((index (or index corfu--index)))
    (when-let* (((>= index 0))
                (candidate (nth index corfu--candidates)))
      (pcase-let ((`(,prefix ,suffix) (emacsvox-corfu--candidate-affixes candidate))
                  (total (emacsvox-corfu--total))
                  (field (bound-and-true-p completion-in-region--data)))
        (list (emacsvox-advice-completion--preview-choice candidate (car field) (cadr field))
              prefix suffix
              (if count-only-p
                  (format "%d completion%s" total (if (= total 1) "" "s"))
                (format "%d of %d" (1+ index) total)))))))

(defun emacsvox-corfu--format-choice (choice &optional inserted omit-position)
  "Read CHOICE using the matching part of INSERTED when available.
A file completion can also include the directory before the candidate.
Use OMIT-POSITION for a suggestion while the input has focus."
  (when choice
    (pcase-let* ((`(,candidate ,prefix ,suffix ,position) choice)
                 (value (if (and inserted (string-suffix-p candidate inserted t))
                            (substring inserted (- (length inserted) (length candidate)))
                          candidate))
                 (parts (list (emacsvox-corfu--voice
                               (and prefix (string-trim prefix)) 'voice-annotate)
                              (emacsvox-corfu--voice value 'voice-bolden)
                              (emacsvox-corfu--voice
                               (and suffix (string-trim suffix)) 'voice-annotate))))
      (concat (mapconcat #'identity (delq nil parts) " ")
              (unless omit-position
                (concat ", " (emacsvox-corfu--voice position 'voice-annotate)))))))

(defun emacsvox-corfu--candidate-with-annotation (&optional index count-only-p)
  "Format the current candidate or INDEX, with just the total for COUNT-ONLY-P."
  (emacsvox-corfu--format-choice (emacsvox-corfu--choice index count-only-p)))

(defun emacsvox-corfu--protected-p ()
  "Check whether a password field conceals the live completion range."
  (let ((data (bound-and-true-p completion-in-region--data)))
    (emacsvox-aural--concealed-input-p (car data) (cadr data))))

(defun emacsvox-corfu--count-text (&optional prefix)
  "Return voiced candidate count, optionally preceded by PREFIX."
  (let ((total (emacsvox-corfu--total)))
    (emacsvox-corfu--voice
     (format "%s%d completion%s"
             (or prefix "")
             total
             (if (= total 1) "" "s"))
     'voice-annotate)))

(defun emacsvox-corfu--candidate-facts (&optional event index)
  "Return semantic facts for the current candidate.

EVENT defaults to `focus-entered'.  For compatibility, t means `accepted'.
INDEX snapshots a selection that Corfu may clear while completing."
  (let ((index
         (if (integerp index)
             index
           (and (boundp 'corfu--index) corfu--index))))
    (append
     (list
      :role 'candidate
      :events
      (list
       (cond
        ((eq event t) 'accepted)
        (event event)
        (t 'focus-entered))))
     (cond
      ((natnump index) (list :states '(selected) :completion-index index))
      ((eq index -1) '(:completion-index -1))))))

(defun emacsvox-corfu--submit (text facts occasion icon)
  "Submit voiced TEXT with FACTS, OCCASION, and compatibility ICON."
  (let ((arguments
         (list
          :facts facts
          :module 'corfu
          :occasion occasion
          :compatibility-actions
          (when icon
            (list (emacsvox-aural-compatibility-icon icon))))))
    (if (and (stringp text) (not (string-empty-p text)))
        (apply #'emacsvox-aural-submit text arguments)
      (apply #'emacsvox-aural-submit-actions arguments))))

(defun emacsvox-corfu--closed-facts ()
  "Return facts for a dismissed Corfu completion session."
  '(:role candidate :events (completion-session-closed)))

(defun emacsvox-corfu--navigation-icon ()
  "Return the auditory icon for the current Corfu position."
  (if (or (< corfu--index 0)
          (= corfu--index 0)
          (= corfu--index (1- (emacsvox-corfu--total))))
      'large-movement
    'select-object))

(defun emacsvox-corfu--no-completions ()
  "Announce an empty popup once and remember it for the next update."
  (emacsvox-corfu--submit
   (emacsvox-corfu--voice "No completions" 'voice-annotate)
   '(:role candidate :events (operation-failed))
   'navigation 'warn-user)
  (setq emacsvox-corfu--prev-candidate "No completions"
        emacsvox-corfu--prev-index -1
        emacsvox-corfu--prev-total 0
        emacsvox-corfu--session-active-p t))

(defun emacsvox-corfu--speak-candidate (&optional icon force snapshot)
  "Speak the current Corfu selection.

ICON overrides the position-derived cue.  FORCE presents feedback even when
the selection has not changed, which makes repeated boundary navigation
audible.  SNAPSHOT, when non-nil, is the already formatted candidate text."
  (if (emacsvox-corfu--protected-p)
      (emacsvox-corfu--reset-state)
    (emacsvox-corfu--present-candidate icon force snapshot)))

(defun emacsvox-corfu--focus-text ()
  "Read the selected row or the actual input retained by Return."
  (or (emacsvox-corfu--candidate-with-annotation)
      (let* ((data (bound-and-true-p completion-in-region--data))
             (beg (car data)) (end (cadr data))
             (input (when (and (emacsvox-aural--completion-range-p beg end) (< beg end))
                      (emacsvox-aural-source-substring beg end))))
        (concat (emacsvox-corfu--voice "Input" 'voice-annotate)
                (when input (concat " " (emacsvox-corfu--voice input 'voice-bolden)))
                (emacsvox-corfu--count-text ", ")))))

(defun emacsvox-corfu--opening-text (text)
  "Add the first suggestion to TEXT once, without calling it selected."
  (if-let* (((eq corfu--index -1))
            (first (emacsvox-corfu--format-choice (emacsvox-corfu--choice 0) nil t)))
      (concat text ", " first)
    text))

(defun emacsvox-corfu--present-candidate (icon force snapshot)
  "Present SNAPSHOT with ICON when the selection changed or FORCE is set."
  (let* ((index (if (boundp 'corfu--index) corfu--index -1))
         (text (or snapshot (emacsvox-corfu--focus-text))))
    (when (or force
              (not (and (equal text emacsvox-corfu--prev-candidate)
                        (= index emacsvox-corfu--prev-index))))
      (emacsvox-corfu--submit
       (if (eq icon 'open-object) (emacsvox-corfu--opening-text text) text)
       (emacsvox-corfu--candidate-facts)
       'navigation
       (or icon (emacsvox-corfu--navigation-icon)))
      (setq emacsvox-corfu--prev-candidate text
            emacsvox-corfu--prev-index index))))

(defun emacsvox-corfu--completion-markers ()
  "Return markers around the active completion input, or nil."
  (when-let* ((data (bound-and-true-p completion-in-region--data))
              (start (nth 0 data))
              (end (nth 1 data)))
    (when (emacsvox-aural--completion-range-p start end)
      (list (copy-marker start) (copy-marker end t)))))

(defun emacsvox-corfu--marker-text (markers)
  "Return buffer text delimited by MARKERS, or nil."
  (when (and markers
             (marker-buffer (car markers))
             (eq (marker-buffer (car markers))
                 (marker-buffer (cadr markers))))
    (with-current-buffer (marker-buffer (car markers))
      (emacsvox-aural-source-substring
       (marker-position (car markers)) (marker-position (cadr markers))))))

(defun emacsvox-corfu--readable-result-p (markers)
  "Check the actual result at MARKERS after Corfu may have closed."
  (if (null markers)
      (not (emacsvox-aural--protected-input-p))
    (let ((start (car markers)) (end (cadr markers)))
      (and (emacsvox-aural--completion-range-p start end)
           (not (emacsvox-aural--concealed-input-p start end))
           (or (= start end) (not (emacsvox--insertion-invisible-p start end)))))))

(defun emacsvox-corfu--clear-markers (markers)
  "Detach completion region MARKERS."
  (dolist (marker markers)
    (set-marker marker nil)))

(defun emacsvox-corfu--expansion-text (input changed-p)
  "Return voiced feedback for completion INPUT.

CHANGED-P is non-nil when common-prefix expansion changed the input."
  (if changed-p
      (concat
       (emacsvox-corfu--voice input 'voice-bolden)
       (emacsvox-corfu--voice
        (format ", %d completion%s"
                (emacsvox-corfu--total)
                (if (= (emacsvox-corfu--total) 1) "" "s"))
        'voice-annotate))
    (emacsvox-corfu--count-text "No common expansion, ")))

;;;  Advice Interactive Commands:

(defun emacsvox--advice-corfu-insert-around (orig-fun &rest args)
  "Call ORIG-FUN once with ARGS and present the accepted Corfu candidate."
  (let* ((interactive-p (and (ems-interactive-p 'corfu-insert)
                             (not (emacsvox-corfu--protected-p))))
         (markers (and interactive-p (emacsvox-corfu--completion-markers)))
         (choice (and interactive-p (emacsvox-corfu--choice)))
         (facts (and choice (emacsvox-corfu--candidate-facts t))))
    (unwind-protect
        (prog1 (apply orig-fun args)
          (when (and interactive-p (emacsvox-corfu--readable-result-p markers))
            (emacsvox-corfu--submit
             (emacsvox-corfu--format-choice choice (emacsvox-corfu--marker-text markers))
             (or facts (emacsvox-corfu--closed-facts))
             'state-change
             (if choice 'complete 'close-object))))
      (emacsvox-corfu--clear-markers markers))))

(defun emacsvox--advice-corfu-quit-after (&rest _)
  "Reset spoken candidate state after quitting Corfu."
  (when (ems-interactive-p 'corfu-quit)
    (emacsvox-corfu--submit
     nil (emacsvox-corfu--closed-facts)
     'state-change 'close-object))
  (emacsvox-corfu--reset-state))

(defun emacsvox--advice-corfu-reset-around (orig-fun &rest args)
  "Call resetting ORIG-FUN once and present its actual lifecycle result."
  (let ((interactive-p (ems-interactive-p 'corfu-reset))
        (unselecting-p
         (and (boundp 'corfu--index)
              (boundp 'corfu--preselect)
              (/= corfu--index corfu--preselect)))
        result)
    (setq result (apply orig-fun args))
    (when interactive-p
      (if (bound-and-true-p completion-in-region-mode)
          (if unselecting-p
              (emacsvox-corfu--speak-candidate 'large-movement t)
            ;; Input was restored.  Candidate state is stale until Corfu's
            ;; post-command update, so force that update to present its result.
            (setq emacsvox-corfu--prev-candidate nil
                  emacsvox-corfu--prev-index -1
                  emacsvox-corfu--prev-total 0))
        (emacsvox-corfu--submit
         nil (emacsvox-corfu--closed-facts)
         'state-change 'close-object)
        (emacsvox-corfu--reset-state)))
    result))

(defun emacsvox--advice-corfu-insert-separator-after (&rest _)
  "Confirm insertion of a Corfu separator."
  (when (ems-interactive-p 'corfu-insert-separator)
    (emacsvox-aural-submit-actions
     :facts '(:events (completion-separator-inserted))
     :module 'corfu
     :occasion 'edit
     :compatibility-actions
     (list (emacsvox-aural-compatibility-icon 'select-object)))))

(defun emacsvox-corfu--complete-around (target orig-fun args)
  "Call ORIG-FUN with ARGS for TARGET and present its completion result."
  (let* ((interactive-p (and (ems-interactive-p target)
                             (not (emacsvox-corfu--protected-p))))
         ;; Meta Tab expands the common prefix unless Corfu is
         ;; previewing a candidate.  A highlighted row alone says
         ;; nothing about which letters the command will insert.
         (selected (and interactive-p
                        (or (eq target 'corfu-complete)
                            (and (fboundp 'corfu--preview-current-p)
                                 (corfu--preview-current-p)))
                        (emacsvox-corfu--choice)))
         (selected-index (and selected corfu--index))
         (markers (and interactive-p (emacsvox-corfu--completion-markers)))
         (before (and markers (emacsvox-corfu--marker-text markers)))
         result)
    (unwind-protect
        (progn
          (let ((emacsvox-corfu--start (car markers))
                (emacsvox-advice-completion--provider
                 (list (current-buffer) (nth 2 (bound-and-true-p completion-in-region--data)))))
            (setq result (apply orig-fun args)))
          (when (and interactive-p (emacsvox-corfu--readable-result-p markers))
            (let* ((after (emacsvox-corfu--marker-text markers))
                   (changed-p (and after (not (equal before after))))
                   (finished-p
                    (not (bound-and-true-p completion-in-region-mode))))
              (cond
               ((and selected (or changed-p finished-p))
                (emacsvox-corfu--submit
                 (emacsvox-corfu--format-choice selected after)
                 (emacsvox-corfu--candidate-facts
                  (if finished-p 'accepted 'completion-input-updated)
                  selected-index)
                 'state-change
                 (if finished-p 'complete 'item)))
               (finished-p
                (emacsvox-corfu--submit
                 (emacsvox-corfu--voice (or after before "Completion accepted") 'voice-bolden)
                 '(:role candidate :events (accepted)) 'state-change 'complete))
               ((and (not changed-p) (zerop (emacsvox-corfu--total)))
                (emacsvox-corfu--no-completions))
               (t
                (emacsvox-corfu--submit
                 (emacsvox-corfu--expansion-text (or after before "") changed-p)
                 (list :role 'candidate
                       :events (list (if changed-p 'completion-input-updated 'operation-completed)))
                 'state-change 'item)))))
          (setq emacsvox-corfu--prev-total (emacsvox-corfu--total))
          result)
      (emacsvox-corfu--clear-markers markers))))

(defun emacsvox--advice-corfu-complete-around (orig-fun &rest args)
  "Call ORIG-FUN once and present direct `corfu-complete' feedback."
  (emacsvox-corfu--complete-around 'corfu-complete orig-fun args))

(defun emacsvox--advice-corfu-expand-around (orig-fun &rest args)
  "Call ORIG-FUN once and present direct `corfu-expand' feedback."
  (emacsvox-corfu--complete-around 'corfu-expand orig-fun args))

;;;  Navigation advice:

(defconst emacsvox-corfu--navigation-targets
  '(corfu-next
    corfu-previous
    corfu-first
    corfu-last
    corfu-scroll-up
    corfu-scroll-down)
  "Current Corfu candidate navigation commands.")

(cl-loop
 for target in emacsvox-corfu--navigation-targets
 for advice-function =
 (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(defun ,advice-function (&rest _)
     "Speak the current Corfu candidate."
     (when (ems-interactive-p ',target)
       (emacsvox-corfu--speak-candidate nil t)))))

;;;  Internal advice:

(defun emacsvox-corfu--insert-choice (original &rest arguments)
  "Use only the chosen row's masks when ORIGINAL inserts it with ARGUMENTS."
  (let ((emacsvox-advice-completion--provider nil)
        (emacsvox--completion-choice 'pending))
    (apply original arguments)))

(defvar emacsvox-corfu--initial nil
  "Whether a public completion is starting or has entered a cycle.")

(defvar-local emacsvox-corfu--cycle nil
  "Start and end markers for Corfu's current interactive cycle.")

(defun emacsvox-corfu--start-cycle (original total choices beg end)
  "Follow ORIGINAL cycling TOTAL CHOICES between BEG and END.
Corfu reuses the same END marker in the transient repeat command."
  (when (eq emacsvox-corfu--initial 'public)
    (setq emacsvox-corfu--cycle (list (copy-marker beg) end)
          emacsvox-corfu--initial 'cycling))
  (funcall original total choices beg end))

(defun emacsvox-corfu--confirm-exact (beg end choice)
  "Keep the explicit marks of CHOICE on the unchanged input between BEG and END."
  (let ((input (buffer-substring beg end))
        (emacsvox-advice-completion--voice-state emacsvox-corfu--voices)
        (emacsvox-advice-completion--provider nil))
    (emacsvox-advice-completion--clear-voices beg end input)
    (emacsvox-advice-completion--restore-result beg end choice input)))

(defun emacsvox-corfu--exact-exit (text status candidates)
  "Apply marks when Corfu confirms TEXT from CANDIDATES with finished STATUS."
  (when-let* ((beg emacsvox-corfu--start)
              ((eq status 'finished))
              (choice (car (member text candidates)))
              ((<= (point-min) beg (point)))
              ((equal choice (buffer-substring-no-properties beg (point)))))
    (let ((emacsvox--completion-choice 'pending))
      (emacsvox-corfu--confirm-exact beg (point) choice))))

(defun emacsvox-corfu--replacement (original beg end text)
  "Keep the previous choice's masks and voices out of TEXT replacing BEG to END."
  (let* ((cycle (and emacsvox-corfu--cycle (eq end (cadr emacsvox-corfu--cycle))))
         (emacsvox-advice-completion--voice-state emacsvox-corfu--voices)
         (emacsvox-advice-completion--provider
          (unless cycle emacsvox-advice-completion--provider))
         (emacsvox--completion-choice (if cycle 'cycling emacsvox--completion-choice))
         (same (and (memq emacsvox--completion-choice '(pending cycling))
                    (equal text (buffer-substring-no-properties beg end)))))
    (prog1 (funcall original beg end text)
      ;; Corfu omits completion--replace when the text already matches.
      (when same (emacsvox-corfu--confirm-exact beg end text)))))

(defun emacsvox-corfu--cycle-message (original &rest args)
  "Combine Corfu's cycle position in ARGS with the text it just inserted."
  (if (not (and emacsvox-corfu--cycle
                (pcase args
                  (`("Cycling %d/%d..." ,(pred natnump) ,(pred natnump)) t))))
      (apply original args)
    (prog1 (let (emacsvox-speak-messages) (apply original args))
      (when (emacsvox-corfu--readable-result-p emacsvox-corfu--cycle)
        (emacsvox-corfu--submit
         (concat (emacsvox-corfu--voice
                  (emacsvox-corfu--marker-text emacsvox-corfu--cycle) 'voice-bolden)
                 (emacsvox-corfu--voice
                  (apply #'format ", %d of %d" (cdr args)) 'voice-annotate))
         (emacsvox-corfu--candidate-facts 'completion-input-updated (1- (cadr args)))
         'state-change 'item)))))

(defun emacsvox--advice-corfu--in-region-1-around
    (original beg end table pred)
  "Let Corfu own speech for an initial interactive completion.
Keep expanded input until the popup update can announce it with the new
candidate count.  Consuming the interactive marker prevents generic
`completion-at-point' feedback from being cut off by that update."
  (let* ((interactive-p (and (ems-interactive-p 'completion-at-point)
                             (not (emacsvox-aural--concealed-input-p beg end))))
         (emacsvox-corfu--initial (and interactive-p 'public))
         (emacsvox-corfu--start beg)
         (markers (and interactive-p
                       (list (copy-marker beg) (copy-marker end t))))
         (before (emacsvox-corfu--marker-text markers)))
    (setq emacsvox-corfu--cycle nil
          emacsvox-corfu--voices (list (current-buffer)))
    (unwind-protect
        (let* ((emacsvox-advice-completion--provider (list (current-buffer) table))
               (result (funcall original beg end table pred)))
          (when (and interactive-p result (not (eq emacsvox-corfu--initial 'cycling))
                     (emacsvox-corfu--readable-result-p markers))
            (let ((after (emacsvox-corfu--marker-text markers)))
              (if (bound-and-true-p completion-in-region-mode)
                  (unless (equal before after)
                    (setq emacsvox-corfu--pending-expansion after))
                (emacsvox-corfu--submit
                 (emacsvox-corfu--voice after 'voice-bolden)
                 '(:role candidate :events (accepted))
                 'state-change 'complete))))
          result)
      (emacsvox-corfu--clear-markers markers))))

(defun emacsvox--advice-corfu--update-after (&rest _)
  "Present candidate availability after Corfu updates."
  (when (bound-and-true-p corfu-mode)
    (if (emacsvox-corfu--protected-p)
        (emacsvox-corfu--reset-state)
      (emacsvox-corfu--present-update))))

(defun emacsvox-corfu--present-update ()
  "Announce changes in the current completion session."
  (if (bound-and-true-p corfu--candidates)
      (let* ((opening-p (not emacsvox-corfu--session-active-p))
             (total-changed-p
              (/= (emacsvox-corfu--total)
                  emacsvox-corfu--prev-total))
             (snapshot (emacsvox-corfu--focus-text)))
        (setq emacsvox-corfu--session-active-p t)
        (cond
         (emacsvox-corfu--pending-expansion
          (emacsvox-corfu--submit
           (if (eq corfu--index -1)
               (if opening-p (emacsvox-corfu--opening-text snapshot) snapshot)
             (emacsvox-corfu--expansion-text emacsvox-corfu--pending-expansion t))
           (emacsvox-corfu--candidate-facts 'completion-input-updated -1)
           'state-change 'complete)
          ;; Remember the popup snapshot too, so another unchanged update
          ;; cannot replace the expansion with its first candidate.
          (setq emacsvox-corfu--pending-expansion nil
                emacsvox-corfu--prev-candidate snapshot
                emacsvox-corfu--prev-index corfu--index))
         ((or opening-p total-changed-p
              (not (equal snapshot emacsvox-corfu--prev-candidate)))
          (emacsvox-corfu--speak-candidate
           (if opening-p 'open-object 'item) nil snapshot)))
        (setq emacsvox-corfu--prev-total
              (emacsvox-corfu--total)))
    (unless (equal emacsvox-corfu--prev-candidate "No completions")
      (emacsvox-corfu--no-completions))))

(defconst emacsvox-corfu--advice
  (append
   '((corfu-insert :around emacsvox--advice-corfu-insert-around)
     (corfu-quit :after emacsvox--advice-corfu-quit-after)
     (corfu-reset :around emacsvox--advice-corfu-reset-around)
     (corfu-insert-separator :after
      emacsvox--advice-corfu-insert-separator-after)
     (corfu-complete :around emacsvox--advice-corfu-complete-around)
     (corfu-expand :around emacsvox--advice-corfu-expand-around)
     (corfu--exit-function :before emacsvox-corfu--exact-exit)
     (corfu--cycle-candidates :around emacsvox-corfu--start-cycle)
     (corfu--replace :around emacsvox-corfu--replacement)
     (corfu--message :around emacsvox-corfu--cycle-message)
     (corfu--insert :around emacsvox-corfu--insert-choice)
     (corfu--capf-wrapper :around emacsvox-corfu--draft-capf)
     (corfu--in-region-1 :around emacsvox--advice-corfu--in-region-1-around)
     (corfu--update :after emacsvox--advice-corfu--update-after))
   (mapcar
    (lambda (target)
      (list target :after
            (intern (format "emacsvox--advice-%s-after" target))))
    emacsvox-corfu--navigation-targets))
  "Current Corfu targets and their native advice functions.")

(defun emacsvox-corfu--install-advice ()
  "Install advice after the optional Corfu package loads."
  (dolist (entry emacsvox-corfu--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target where function '((name . emacsvox)))))))

(with-eval-after-load 'corfu
  (emacsvox-corfu--install-advice))

;;;  Hooks:

(defun emacsvox-corfu--completion-hook ()
  "Reset state when `completion-in-region-mode' changes."
  (unless completion-in-region-mode
    (emacsvox-corfu--reset-state)))

(add-hook 'completion-in-region-mode-hook
          #'emacsvox-corfu--completion-hook)

(provide 'emacsvox-corfu)

;;; emacsvox-corfu.el ends here

;;; emacsvox-eat-activity.el --- Track actions across EAT application redraws  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Emacsvox contributors
;; Maintainer: Emacsvox contributors
;; Keywords: accessibility, terminals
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

;; Keep the recognised display across keys, but retain an action only
;; until a matching result, cancellation or its original deadline.
;; Application readers return data. They never send keys or speak.
;;
;; A control observes a display, classifies its keys and confirms a
;; selection. A selective reader claims individual actions and follows
;; their redraws. A profile owns a separate input language and presenter.
;; The private callback signatures for each are checked against source
;; in emacsvox-eat-boundary-tests, including deferred editor functions.

;;; Code:

(require 'emacsvox-eat-render)
(require 'emacsvox-eat-presentation)
(require 'emacsvox-eat-lifecycle)
(require 'emacsvox-eat-pager)
(require 'emacsvox-eat-repl)
(require 'emacsvox-eat-finder)
(require 'emacsvox-eat-mixer)
(require 'emacsvox-eat-htop)
(require 'emacsvox-eat-mc)
(require 'emacsvox-eat-dialogue)
(require 'emacsvox-eat-patch)
(eval-when-compile (require 'cl-lib))

(defvar emacsvox-eat-verbosity)

(defconst emacsvox-eat--activity-view-timeout 3.0
  "Maximum association in seconds for a full application view repaint.")

(autoload 'emacsvox-eat--nano-display-p "emacsvox-eat-nano-display")
(autoload 'emacsvox-eat--nano-entry-prompt "emacsvox-eat-nano-display")
(autoload 'emacsvox-eat--nano-opening "emacsvox-eat-nano-display")
(autoload 'emacsvox-eat--nano-describe "emacsvox-eat-nano-display")
(autoload 'emacsvox-eat--nano-cursor-line "emacsvox-eat-nano-display")
(autoload 'emacsvox-eat--nano-shell-return-p "emacsvox-eat-nano")
(autoload 'emacsvox-eat--nano-evidence "emacsvox-eat-nano")
(autoload 'emacsvox-eat--nano-interpret "emacsvox-eat-nano")
(autoload 'emacsvox-eat--nano-resolve "emacsvox-eat-nano")
(autoload 'emacsvox-eat--nano-clear-input "emacsvox-eat-nano")
(autoload 'emacsvox-eat--vim-evidence "emacsvox-eat-vim")
(autoload 'emacsvox-eat--vim-shell-return-p "emacsvox-eat-vim")
(autoload 'emacsvox-eat--vim-entry-prompt "emacsvox-eat-vim-display")
(autoload 'emacsvox-eat--vim-visible-p "emacsvox-eat-vim-display")
(autoload 'emacsvox-eat--vim-selected-rows "emacsvox-eat-vim")
(autoload 'emacsvox-eat--vim-selection-row-text "emacsvox-eat-vim-display")
(autoload 'emacsvox-eat--vim-interpret "emacsvox-eat-vim")
(autoload 'emacsvox-eat--vim-resolve "emacsvox-eat-vim")
(autoload 'emacsvox-eat--vim-clear-input "emacsvox-eat-vim")
(autoload 'emacsvox-eat--vim-clear-state "emacsvox-eat-vim")
(autoload 'emacsvox-eat--vim-quiet-plan "emacsvox-eat-vim")
(autoload 'emacsvox-eat--vim-quiet-result "emacsvox-eat-vim")
(autoload 'emacsvox-eat--editor-call "emacsvox-eat-editor")
(autoload 'emacsvox-eat--present-editor-results "emacsvox-eat-editor")
(autoload 'emacsvox-eat--editor-blank-row "emacsvox-eat-editor")
(autoload 'emacsvox-eat--vim-describe "emacsvox-eat-vim-display")
(autoload 'emacsvox-eat--vim-display-p "emacsvox-eat-vim-display")
(autoload 'emacsvox-eat--vim-cursor-line "emacsvox-eat-vim-display")

(defconst emacsvox-eat--readers
  '((repl :selective t :launch emacsvox-eat--repl-open :track emacsvox-eat--repl-observe
          :interpret emacsvox-eat--repl-key :resolve emacsvox-eat--repl-resolve
          :after-echo emacsvox-eat--repl-after-echo :recover-field emacsvox-eat--repl-recover
          :reply-keys (?\C-c)
          :explanations ((continuation . "Interpreter needs another line")))
    (pager :selective t :launch emacsvox-eat--pager-open :track emacsvox-eat--pager-observe
           :interpret emacsvox-eat--pager-key :resolve emacsvox-eat--pager-resolve
           :receive emacsvox-eat--pager-result
           :describe emacsvox-eat--pager-describe :recover emacsvox-eat--pager-recover
           :expiry-reasons (page-incomplete scroll-unconfirmed)
           :explanations ((pager-page . "Page selected for speech")
                          (pager-line . "New line selected for speech")
                          (page-incomplete . "Page incomplete at the deadline")
                          (scroll-unconfirmed . "One-line scroll unconfirmed at the deadline")))
    (finder :label "Finder" :reason finder-choice
            :observe emacsvox-eat--finder-display :key emacsvox-eat--finder-key
            :result emacsvox-eat--finder-result :describe emacsvox-eat--finder-describe
            :resume-offset emacsvox-eat--finder-resume-offset
            :accepted-rows emacsvox-eat--finder-accepted-rows
            :explanations ((finder-choice . "Current match selected for speech")))
    (mixer :label "Mixer" :reason mixer-control
           :observe emacsvox-eat--mixer-display :key emacsvox-eat--mixer-operation
           :result emacsvox-eat--mixer-result :describe emacsvox-eat--mixer-describe
           :resume-offset emacsvox-eat--border-resume-offset
           :explanations ((mixer-control . "Control selected for speech")))
    (htop :label "htop" :reason process-selection :prompt-only t
          :observe emacsvox-eat--htop-display :key emacsvox-eat--htop-key
          :result emacsvox-eat--htop-result :describe emacsvox-eat--process-describe
          :explanations ((process-selection . "Selected process confirmed")))
    (top :label "top" :reason process-table :prompt-only t
         :observe emacsvox-eat--top-display :key emacsvox-eat--top-key
         :result emacsvox-eat--top-result :describe emacsvox-eat--process-describe
         :explanations ((process-table . "Process table confirmed")))
    (mc :label "Midnight Commander" :reason file-selection :prompt-only t :field-feedback t
        :observe emacsvox-eat--mc-display :key emacsvox-eat--mc-key
        :result emacsvox-eat--mc-result :describe emacsvox-eat--mc-describe
        :explanations ((file-selection . "Midnight Commander selection confirmed")
                       (file-viewer-page . "File viewer page selected for speech")
                       (file-viewer-line . "New file viewer line selected for speech")))
    (dialogue :label "Dialogue" :reason dialogue-control
              :observe emacsvox-eat--dialogue-display :key emacsvox-eat--dialogue-operation
              :result emacsvox-eat--dialogue-result :describe emacsvox-eat--dialogue-describe
              :resume-offset emacsvox-eat--border-resume-offset
              :prompt-position emacsvox-eat--dialogue-prompt-position
              :covered-rows emacsvox-eat--dialogue-limits
              :view-operations (accept cancel) :field-feedback t
              :explanations ((dialogue-control . "Dialogue control selected for speech")))
    (patch :label "Git staging" :reason staging-question :prompt-only t
           :observe emacsvox-eat--patch-observe :key emacsvox-eat--patch-key :covered-rows emacsvox-eat--patch-limits
           :result emacsvox-eat--patch-result :describe emacsvox-eat--patch-describe
           :view-operations (open accept cancel)
           :explanations ((staging-question . "Staging question selected for speech")))
    (nano :profile t :name "Nano" :label "Editor"
          :detect emacsvox-eat--nano-display-p :visible emacsvox-eat--nano-display-p
          :entry emacsvox-eat--nano-entry-prompt :opening emacsvox-eat--nano-opening
          :return emacsvox-eat--nano-shell-return-p :evidence emacsvox-eat--nano-evidence
          :motions (1 2 5 14 16 home end prior next) :input-keys (C-left C-right)
          :interpret emacsvox-eat--nano-interpret :resolve emacsvox-eat--nano-resolve
          :present emacsvox-eat--present-editor-results
          :cancel emacsvox-eat--nano-clear-input :reset emacsvox-eat--nano-clear-input
          :describe emacsvox-eat--nano-describe :cursor emacsvox-eat--nano-cursor-line
          :blank emacsvox-eat--editor-blank-row)
    (vim :profile t :name "Vim" :label "Editor"
         :detect emacsvox-eat--vim-display-p :visible emacsvox-eat--vim-visible-p
         :entry emacsvox-eat--vim-entry-prompt :return emacsvox-eat--vim-shell-return-p
         :evidence emacsvox-eat--vim-evidence :motions (?h ?j ?k ?l ?w ?b ?e)
         :input-keys (escape C-left C-right)
         :interpret emacsvox-eat--vim-interpret :resolve emacsvox-eat--vim-resolve
         :quiet-plan emacsvox-eat--vim-quiet-plan :quiet-result emacsvox-eat--vim-quiet-result
         :present emacsvox-eat--present-editor-results
         :cancel emacsvox-eat--vim-clear-input :reset emacsvox-eat--vim-clear-state
         :describe emacsvox-eat--vim-describe :cursor emacsvox-eat--vim-cursor-line :blank emacsvox-eat--editor-blank-row
         :selection emacsvox-eat--vim-selected-rows :selection-row emacsvox-eat--vim-selection-row-text))
  "Ordered private readers.  The first matching reader claims the evidence.
For controls, :observe returns a context with :kind, :key an operation
and :result a confirmed selection or an explicit :outcome as below.
A missing selection keeps waiting.
An optional :selection-id in a complete context identifies the same
selection across refreshes while moving or leaving a control.
A visible field with :replace-field can replace its entire value on
input. The same :selection-id and a matching input echo are required.
An optional :exit-row marks a control footer that a shell prompt can
replace on cancellation. With :exit-command the nearest visible shell
command can also identify the program that just closed. Only the
prompt can be recovered this way.
Selective readers propose plans with :launch or :interpret.  Their
:track returns display changes and :resolve returns nil to yield, or
an :outcome of waiting, quiet or results.  Only results carry ordered
triples of type, reason and value.  Quiet suppresses fallback speech.
An unclaimed submission can open another reader via :receive.  Its
:interpret can return the symbol return to resume the confirmed caller.
Profiles receive time through `emacsvox-eat--profile-call'. Their :evidence
includes :deadline while awaiting a redraw. An optional :quiet-plan can
request one :quiet-result check for an action without a visible change.
An :entry question takes precedence over the :opening description.
:input-keys selects which extra physical keys the terminal may forward.
All readers can supply :describe for review without a live terminal.")

(defun emacsvox-eat--profile-reader (&optional profile)
  "Return operations for PROFILE, defaulting to the active input profile."
  (let ((kind (or profile emacsvox-eat-application-profile)))
    (unless (eq kind 'terminal) (cdr (assq kind emacsvox-eat--readers)))))

(defun emacsvox-eat--profile-call (operation &rest args)
  "Call the active profile's OPERATION with ARGS if it supplies one."
  (when-let* ((reader (emacsvox-eat--profile-reader))
              (method (plist-get reader operation)))
    (if (memq operation '(:interpret :resolve :cancel :reset))
        (emacsvox-eat--editor-call reader operation args)
      (apply method args))))

(defun emacsvox-eat--profile-evidence ()
  "Return time-sensitive evidence about this profile's pending interaction."
  (when-let* ((method (plist-get (emacsvox-eat--profile-reader) :evidence)))
    (funcall method (float-time))))

(defun emacsvox-eat--detect-profile (screen)
  "Find the first registered profile proved by SCREEN."
  (cl-loop for (kind . options) in emacsvox-eat--readers
           for detect = (plist-get options :detect)
           when (and detect (funcall detect screen)) return kind))

(defun emacsvox-eat--reader-property (context property)
  "Look up PROPERTY for the reader that owns CONTEXT."
  (plist-get (cdr (assq (plist-get context :kind) emacsvox-eat--readers)) property))

(defun emacsvox-eat--reader-first (property &rest arguments)
  "Return the first reader claim for PROPERTY with ARGUMENTS."
  (catch 'claimed
    (dolist (reader emacsvox-eat--readers)
      (when-let* (((not (plist-get (cdr reader) :profile)))
                  (method (plist-get (cdr reader) property))
                  (result (apply method arguments)))
        (throw 'claimed result)))))

(defun emacsvox-eat--capturing-activity (screen)
  "Return the activity in SCREEN that owns all keys, including field edits."
  (when-let* ((activity (plist-get screen :activity))
              ((not (emacsvox-eat--reader-property activity :selective))))
    activity))

(defun emacsvox-eat--current-activity (screen)
  "Return the retained or pending application for orientation in SCREEN."
  (or (plist-get screen :activity) (plist-get (emacsvox-eat--tracked-action) :before)))

(defun emacsvox-eat--activity-label (activity)
  "Return the reader's short name for ACTIVITY."
  (or (plist-get activity :label) (emacsvox-eat--reader-property activity :label)))

(defun emacsvox-eat--reader-explanation (reason)
  "Return a reader's fixed explanation of REASON after the view has changed."
  (seq-some (lambda (reader) (alist-get reason (plist-get (cdr reader) :explanations)))
            emacsvox-eat--readers))

(defun emacsvox-eat--expired-reason-p (reason)
  "Whether REASON explains an action that expired, even after a fallback."
  (or (eq reason 'activity-unconfirmed)
      (seq-some (lambda (reader) (memq reason (plist-get (cdr reader) :expiry-reasons)))
                emacsvox-eat--readers)))

(defun emacsvox-eat--reader-context (screen)
  "Return the active profile or retained activity on SCREEN for explicit review."
  (or (and (emacsvox-eat--profile-reader)
           (list :kind emacsvox-eat-application-profile))
      (emacsvox-eat--current-activity screen)
      (and (plist-get screen :size) (plist-get screen :alternate-screen)
           (emacsvox-eat--reader-first :recover screen))))

(defun emacsvox-eat--begin-activity-action (activity operation &rest evidence)
  "Wait for OPERATION in ACTIVITY with the initial EVIDENCE for that action."
  (emacsvox-eat--start-reader-plan
   (append
    (list :before activity :operation operation
          :timeout (cond ((or (eq operation 'view)
                              (memq operation (emacsvox-eat--reader-property activity :view-operations)))
                          'view)
                         ((memq operation '(launch edit)) 'completion))
          :expiry (unless (eq operation 'launch) 'activity-unconfirmed))
    evidence)))

(defun emacsvox-eat--unconfirmed-entry (action)
  "Announce the screen once if ACTION expires before a confirmed result."
  (when (and (plist-get action :entry)
             (eq emacsvox-eat-application-profile 'terminal)
             (not emacsvox-eat--secure-input-active-p) (not emacsvox-eat--interaction-interrupted)
             (plist-get emacsvox-eat--screen-snapshot :alternate-screen)
             (emacsvox-eat--automatic-eligible-p))
    (emacsvox-eat--present-alternate-screen-transitions '(t))))

(defun emacsvox-eat--activity-expired (action)
  "Retain the reason for expiring ACTION and finish a deferred entry."
  (when-let* ((reason (plist-get action :expiry)))
    (emacsvox-eat--diagnose-output 'retained reason))
  (emacsvox-eat--unconfirmed-entry action))

(defun emacsvox-eat--start-reader-plan (plan)
  "Arm a reader PLAN after successful input."
  (let ((delay (pcase (plist-get plan :timeout)
                 ('completion emacsvox-eat--completion-timeout)
                 ('view emacsvox-eat--activity-view-timeout)
                 ('reply nil)
                 (_ emacsvox-eat--navigation-timeout))))
    (when-let* (((plist-get plan :follow-reply))
                (origin (plist-get plan :origin))
                ((plist-get origin :alternate-screen)))
      (emacsvox-eat--expect-shell-reply origin))
    (emacsvox-eat--schedule-activity plan delay #'emacsvox-eat--activity-expired)
    (when-let* ((waiting (plist-get plan :waiting)))
      (emacsvox-eat--diagnose-output 'waiting waiting))))

(defun emacsvox-eat--reply-key-p (screen event count)
  "Whether one EVENT belongs to the running reply on SCREEN.
Do not carry the reply across repeated keys, a prompt or another control."
  (when-let* ((action (emacsvox-eat--tracked-action))
              ((eq (plist-get action :timeout) 'reply))
              ((eql count 1))
              ((not (or (plist-get screen :activity) (plist-get screen :mux-control)
                        (plist-get screen :reader-field)))))
    (memq event (emacsvox-eat--reader-property (plist-get action :before) :reply-keys))))

(defun emacsvox-eat--navigation-plan (screen event action direction count)
  "Check EVENT with ACTION, DIRECTION and COUNT against readers of SCREEN."
  (when-let* ((intent (emacsvox-eat--reader-first :interpret screen event action direction count))
              (plan (if (eq intent 'return) (emacsvox-eat--return-plan screen) intent))
              (before (plist-get plan :before))
              ((or (plist-get before :direct)
                   (emacsvox-eat--alternate-feedback-p emacsvox-eat--alternate-screen-output
                                                    (plist-get before :area)))))
    plan))

(defun emacsvox-eat--receive-submission (action screen now)
  "Offer an unclaimed submission to a replacement display on SCREEN at NOW.
A prompt on the last row can look like a document.  In a multiplexer
the new display must have replaced the command that started ACTION."
  (when-let* (((eq (plist-get action :operation) 'submit))
              (origin (plist-get action :origin))
              (result (emacsvox-eat--reader-first :receive action origin screen now))
              (area (plist-get (plist-get result :activity) :area))
              ((or (plist-get area :direct)
                   (not (emacsvox-eat--alternate-command-row origin screen area)))))
    result))

(defun emacsvox-eat--tracked-result (screen)
  "Check SCREEN against the original action, even before a second key."
  (when-let* ((action (emacsvox-eat--tracked-action))
              (now (float-time))
              ((or (eq (plist-get action :timeout) 'reply)
                   (< now (plist-get action :deadline))))
              (before (plist-get action :before))
              (result (if (eq (plist-get before :kind) 'shell)
                          (emacsvox-eat--shell-return before screen)
                        (or (when-let* ((method (emacsvox-eat--reader-property before :resolve)))
                              (funcall method action screen now))
                            (emacsvox-eat--receive-submission action screen now)))))
    (emacsvox-eat--child-result action result)))

(defun emacsvox-eat--accept-reader-view (screen result)
  "Apply a confirmed RESULT to SCREEN and return the current view.
Release the input field when a child takes over or the caller exits."
  (let ((activity (plist-get result :activity))
        (field (plist-get screen :reader-field)))
    (when (and field (or activity (plist-get field :exit)))
      (setq screen (emacsvox-eat--refine-view :reader-field nil)))
    (if activity (emacsvox-eat--refine-view :activity activity) screen)))

(defun emacsvox-eat--accept-pending-activity (screen)
  "Keep a confirmed display when the next key precedes speech on SCREEN."
  (when-let* (((plist-get screen :alternate-screen)) ((emacsvox-eat--tracked-action))
              ((not (plist-get screen :activity))) ((emacsvox-eat--automatic-eligible-p))
              (result (emacsvox-eat--tracked-result screen)) ((plist-get result :activity)))
    (emacsvox-eat--accept-reader-view screen result)))

(defun emacsvox-eat--track-activity (old new)
  "Check every redraw from OLD to NEW against the active reader and its key."
  ;; An echo may first show the full command after Return.  Keep the
  ;; delivered action and its original deadline when a reader recognises it.
  (when-let* ((pending emacsvox-eat--activity-action)
              ((eq (plist-get pending :operation) 'launch))
              (origin (plist-get pending :origin))
              (plan (emacsvox-eat--reader-first :after-echo origin new)))
    (emacsvox-eat--record-action-evidence pending plan))
  (let* ((action (emacsvox-eat--tracked-action))
         (context (or (plist-get action :before) (plist-get old :activity)
                      (plist-get old :reader-hint) (plist-get old :reader-field)))
         (track (emacsvox-eat--reader-property context :track))
         (change (and track (funcall track old new action (float-time) emacsvox-eat--navigation-timeout))))
    (when (plist-get change :cancel) (emacsvox-eat--cancel-activity-action))
    (when-let* ((evidence (plist-get change :evidence)))
      (emacsvox-eat--record-action-evidence action evidence))
    (when-let* ((activity (plist-get change :activity)))
      (setq new (plist-put new :activity (emacsvox-eat--continue-child old new activity))))
    (dolist (key '(:reader-hint :reader-field))
      (when-let* ((value (plist-get change key)))
        (setq new (plist-put new key value))))
    (when-let* (((not context))
                ((or (null old) (eq old new) (plist-get old :mux-control)))
                ((not (or emacsvox-eat--paste-echo emacsvox-eat--secure-input-active-p
                          (eq emacsvox-eat--output-skip-row-p 'protected))))
                (field (emacsvox-eat--reader-first :recover-field new)))
      (setq new (plist-put new :reader-field field)))
    new))

(defun emacsvox-eat--settled-reply (screen)
  "Check SCREEN for a shell reply, including an unsuccessful launch."
  (let* ((action (emacsvox-eat--tracked-action))
         (origin (plist-get action :origin))
         (launch (and (eq (plist-get action :operation) 'open)
                      (plist-get origin :alternate-screen) origin))
         (reply (emacsvox-eat--alternate-reply screen launch (not (emacsvox-eat--running-eligible-p)))))
    (when (and launch reply) (emacsvox-eat--cancel-activity-action))
    reply))

(defun emacsvox-eat--activity-output-p (activity)
  "Whether ACTIVITY may present automatic results in this terminal."
  (and (or (plist-get activity :direct)
           (emacsvox-eat--alternate-feedback-p emacsvox-eat--alternate-screen-output (plist-get activity :area)))
       (not (eq emacsvox-eat-verbosity 'terse))))

(defun emacsvox-eat--selection-since (screen)
  "Return the start of a stable selection awaiting feedback in SCREEN."
  (when emacsvox-eat--activity-action
    (emacsvox-eat--stable-selection-since
     emacsvox-eat--activity-action (emacsvox-eat--capturing-activity screen))))

(defun emacsvox-eat--activity-key (activity event action direction count)
  "Classify COUNT copies of EVENT with ACTION and DIRECTION in ACTIVITY."
  (let* ((method (emacsvox-eat--reader-property activity :key))
         (operation (and method (funcall method activity event action direction)))
         (navigation (memq operation '(move cancel))))
    ;; Sending can run timers. Stop the old result before it can interrupt
    ;; this key, but defer the new action until delivery succeeds.
    (emacsvox-eat--cancel-activity-action)
    ;; After line review, sending the first arrow can restore the live
    ;; cursor. Check navigation on delivery. Field edits need live input
    ;; before the key so we can compare the field with its previous value.
    (when (and operation (or navigation (emacsvox-eat--following-live-p)))
      (emacsvox-eat--stage-input
       (lambda ()
         (when (or (not navigation)
                   (and (not emacsvox-eat--secure-input-active-p)
                        (emacsvox-eat--automatic-eligible-p)))
           (emacsvox-eat--begin-activity-action activity operation :edit action :count count)))
       nil
       (when-let* ((navigation) (token (plist-get activity :selection-token)))
         (lambda ()
           (and (not emacsvox-eat--interaction-interrupted)
                (eq token (plist-get (emacsvox-eat--capturing-activity emacsvox-eat--screen-snapshot)
                                     :selection-token))))))
      operation)))

(defun emacsvox-eat--commit-submission (screen prompt input &optional echo-pending)
  "Begin the reply to a delivered command in SCREEN.
PROMPT identifies a clear.  Visible INPUT can suggest an application.
ECHO-PENDING means the terminal may still be drawing that input."
  (emacsvox-terminal--clear-program)
  (let ((alternate (plist-get screen :alternate-screen))
        (plan (unless (or prompt emacsvox-eat--submitted-paste emacsvox-eat--paste-echo)
                (emacsvox-eat--reader-first :launch screen input))))
    (cond
     (prompt (emacsvox-eat--expect-shell-reply screen prompt))
     (plan
      ;; On the main screen EAT identifies the shell prompt itself.
      (when-let* ((alternate) ((eq (plist-get plan :operation) 'open))
                  (input) (caller (emacsvox-eat--alternate-prompt screen input)))
        (setq plan (plist-put plan :return-to
                              (list :kind 'shell :area (emacsvox-eat--application-area screen)
                                    :prompt caller))))
      (emacsvox-eat--start-reader-plan plan))
     (t
      (unless (or emacsvox-eat--submitted-paste emacsvox-eat--paste-echo)
        (emacsvox-eat--remember-caller screen echo-pending))
      (when alternate (emacsvox-eat--expect-shell-reply screen))))))

(defun emacsvox-eat--remember-caller (screen echo-pending)
  "Remember a possible shell caller on SCREEN.
With ECHO-PENDING keep the redacted view until the command can be checked."
  (let ((parent (emacsvox-eat--calling-shell screen)))
    (when (or parent (and echo-pending (emacsvox-eat--alternate-prompt screen)))
      (emacsvox-eat--start-reader-plan
       (list :operation 'launch :timeout 'completion :origin (and echo-pending screen)
             :track nil :follow-reply nil
             :before (list :area (emacsvox-eat--application-area screen) :parent parent
                           :direct (not (plist-get screen :alternate-screen))))))))

(defun emacsvox-eat--field-candidate (old new activity operation)
  "Ask ACTIVITY where a cancel OPERATION can restore a prompt over OLD in NEW."
  (when-let* (((eq operation 'cancel))
              (prompt (plist-get (plist-get activity :parent) :prompt))
              (method (emacsvox-eat--reader-property activity :resume-offset))
              (row (plist-get new :cursor-row))
              (line (nth row (plist-get new :rows)))
              (cut (funcall method activity old row line)))
    (cons cut prompt)))

(defun emacsvox-eat--activity-box (old new activity operation)
  "Find cells that may remain covered after OPERATION in ACTIVITY."
  (when (plist-get new :alternate-screen)
    (or (when-let* ((method (emacsvox-eat--reader-property activity :covered-rows)))
          (funcall method old new activity operation))
        (plist-get old :covered-rows))))

(defun emacsvox-eat--open-control (activity entry previous-id)
  "Wait for a first result from ACTIVITY after possible screen ENTRY.
PREVIOUS-ID can suppress a repeated reading when review closes."
  (when (and (not (or emacsvox-eat--interaction-interrupted
                      (emacsvox-eat--paste-input-p)))
             (emacsvox-eat--activity-output-p activity))
    (emacsvox-eat--begin-activity-action activity 'open :entry entry :previous-selection previous-id)))

(defun emacsvox-eat--apply-control-transition (screen change)
  "Apply CHANGE once and return SCREEN with its recognised control."
  (let ((activity (plist-get change :activity))
        (entry (plist-get emacsvox-eat--activity-action :entry)))
    (when activity (emacsvox-eat--cancel-submission))
    (when (plist-get change :cancel) (emacsvox-eat--cancel-activity-action))
    (when (plist-get change :open)
      (emacsvox-eat--open-control activity entry (plist-get change :previous-selection)))
    (when-let* ((hint (plist-get change :hint)))
      (setq screen (plist-put screen :reader-hint hint)))
    (cond
     (activity
      (when (plist-get screen :reader-field)
        (setq screen (plist-put screen :reader-field nil)))
      (plist-put screen :activity activity))
     ((plist-get change :exit) (plist-put screen :activity-exit t))
     (t screen))))

(defun emacsvox-eat--observe-activity (old new eligible)
  "Return NEW with the recognised activity after OLD.
ELIGIBLE permits starting an opening announcement. The application
continues to own its display when automatic feedback is disabled."
  (let* ((now (float-time))
         (history (emacsvox-eat--control-history
                   old new (emacsvox-eat--capturing-activity old)
                   emacsvox-eat--activity-action now emacsvox-eat--navigation-timeout))
         (area (plist-get history :area))
         (prior (plist-get history :prior))
         (operation (plist-get history :operation)))
    (when (plist-get history :interrupt) (emacsvox-eat--interrupt-activity-action))
    (let* ((resumed (and (or prior (plist-get old :shell-start))
                         (emacsvox-eat--resumed-field
                          old new (emacsvox-eat--field-candidate old new prior operation))))
           (box (emacsvox-eat--activity-box old new prior operation))
           (remains (emacsvox-eat--covered-rows old new box area))
           ;; A command can open a dialogue before it prints its reply.
           (current (unless (or resumed (plist-get new :activity)
                                (and (emacsvox-eat--tracked-action)
                                     (not (plist-get emacsvox-eat--activity-action :follow-reply))))
                      (emacsvox-eat--reader-first
                       :observe new area
                       (list :old old :previous (plist-get history :previous) :operation operation
                             :parent (plist-get (plist-get history :launch) :parent)
                             :box box :remains remains
                             :rendered (unless (plist-get new :alternate-screen)
                                         (emacsvox-eat--rendered-rows)))))))
      (when resumed (setq new (plist-put new :shell-start resumed)))
      (when-let* ((limits (if current (plist-get current :covered-rows) remains))
                  (width (car (plist-get new :size)))
                  ((seq-some (lambda (cut) (< cut width)) (cdr limits))))
        (setq new (plist-put new :covered-rows limits)))
      (if-let* ((change (emacsvox-eat--control-transition history current (and eligible now))))
          (emacsvox-eat--apply-control-transition new change)
        new))))

(defun emacsvox-eat--control-return-rule (activity screen)
  "Check for a reader restriction or special prompt position on SCREEN."
  (cond
   ((emacsvox-eat--reader-property activity :prompt-only) 'prompt-only)
   ((when-let* ((method (emacsvox-eat--reader-property activity :prompt-position))
                (row (plist-get (plist-get activity :parent) :row))
                (end (plist-get screen :cursor-row))
                ((>= row end)))
      (funcall method activity row end))
    'position-confirmed)))

(defun emacsvox-eat--finish-activity-return (screen)
  "Check the original action and caller at speech time, after SCREEN settles."
  (when-let* ((action emacsvox-eat--activity-action)
              (before (plist-get action :before))
              ((emacsvox-eat--activity-output-p before))
              (reply (emacsvox-eat--control-return
                      action screen (float-time) (emacsvox-eat--control-return-rule before screen))))
    (let ((rows (or (plist-get reply :rows)
                    (when-let* ((line (plist-get reply :candidate))
                                (method (emacsvox-eat--reader-property before :accepted-rows)))
                      (funcall method before line)))))
      (emacsvox-eat--cancel-activity-action)
      (list :prompt (plist-get reply :prompt) :output (and rows (emacsvox-eat--bounded-output rows))))))

(defun emacsvox-eat--control-result (action activity)
  "Resolve ACTION for an application control in ACTIVITY."
  (when-let* ((before (plist-get action :before))
              ((eq (plist-get before :kind) (plist-get activity :kind)))
              (method (emacsvox-eat--reader-property activity :result)))
    (cond
     ((not (emacsvox-eat--activity-output-p activity)) '(:outcome quiet))
     ((emacsvox-eat--selection-outcome action activity))
     ((when-let* ((value (funcall method before activity (plist-get action :operation))))
        (if (and (consp value) (plist-get value :outcome)) value
          (list :outcome 'results
                :results (list (list 'selection (emacsvox-eat--reader-property activity :reason) value))))))
     (t '(:outcome waiting)))))

(defun emacsvox-eat--resolve-activity (screen)
  "Resolve a settled SCREEN, consuming only confirmed or quiet actions.
A nil return permits generic feedback.  A waiting result reserves the
change without extending the deadline."
  (when-let* ((action emacsvox-eat--activity-action)
              (result (if (emacsvox-eat--tracked-action)
                          (emacsvox-eat--tracked-result screen)
                        (when (< (float-time) (plist-get action :deadline))
                          (emacsvox-eat--control-result action (plist-get screen :activity))))))
    (when (memq (plist-get result :outcome) '(results quiet))
      (when (and (plist-get action :follow-reply) (plist-get result :activity))
        (emacsvox-eat--cancel-submission))
      (emacsvox-eat--cancel-activity-action))
    result))

(provide 'emacsvox-eat-activity)
;;; emacsvox-eat-activity.el ends here

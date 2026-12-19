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
(require 'emacsvox-eat-pager)
(require 'emacsvox-eat-repl)
(require 'emacsvox-eat-finder)
(require 'emacsvox-eat-mixer)
(require 'emacsvox-eat-htop)
(require 'emacsvox-eat-dialogue)
(require 'emacsvox-eat-patch)
(eval-when-compile (require 'cl-lib))

(defvar emacsvox-eat-verbosity)

(defconst emacsvox-eat--activity-view-timeout 3.0
  "Maximum association in seconds for a full application view repaint.")

(autoload 'emacsvox-eat--vim-evidence "emacsvox-eat-vim")
(autoload 'emacsvox-eat--vim-shell-return-p "emacsvox-eat-vim")
(autoload 'emacsvox-eat--vim-entry-prompt "emacsvox-eat-vim-display")
(autoload 'emacsvox-eat--vim-visible-p "emacsvox-eat-vim-display")
(autoload 'emacsvox-eat--vim-selected-rows "emacsvox-eat-vim")
(autoload 'emacsvox-eat--vim-selection-row-text "emacsvox-eat-vim-display")
(autoload 'emacsvox-eat--vim-reset "emacsvox-eat-editor")
(autoload 'emacsvox-eat--vim-forget-input "emacsvox-eat-editor")
(autoload 'emacsvox-eat--vim-record-key "emacsvox-eat-editor")
(autoload 'emacsvox-eat--vim-settled "emacsvox-eat-editor")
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
          :result emacsvox-eat--htop-result :describe emacsvox-eat--htop-describe
          :explanations ((process-selection . "Selected process confirmed")))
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
    (vim :profile t :name "Vim" :label "Editor"
         :detect emacsvox-eat--vim-display-p :visible emacsvox-eat--vim-visible-p
         :entry emacsvox-eat--vim-entry-prompt :return emacsvox-eat--vim-shell-return-p
         :evidence emacsvox-eat--vim-evidence :motions (?h ?j ?k ?l ?w ?b ?e)
         :interpret emacsvox-eat--vim-record-key :resolve emacsvox-eat--vim-settled :present emacsvox-eat--present-editor-results
         :cancel emacsvox-eat--vim-forget-input :reset emacsvox-eat--vim-reset
         :describe emacsvox-eat--vim-describe :cursor emacsvox-eat--vim-cursor-line :blank emacsvox-eat--editor-blank-row
         :selection emacsvox-eat--vim-selected-rows :selection-row emacsvox-eat--vim-selection-row-text))
  "Ordered private readers.  The first matching reader claims the evidence.
For controls, :observe returns a context with :kind, :key an operation
and :result a confirmed selection.  A missing selection keeps waiting.
An optional :selection-id in a complete context identifies the same
selection across refreshes while moving or leaving a control.
An optional :exit-row marks a control footer that a shell prompt can
replace on cancellation. Only the prompt can be recovered this way.
Selective readers propose plans with :launch or :interpret.  Their
:track returns display changes and :resolve returns nil to yield, or
an :outcome of waiting, quiet or results.  Only results carry ordered
triples of type, reason and value.  Quiet suppresses fallback speech.
An unclaimed submission can open another reader via :receive.  Its
:interpret can return the symbol return to resume the confirmed caller.
Profiles use their own :interpret and :resolve via `emacsvox-eat--profile-call'.
All readers can supply :describe for review without a live terminal.")

(defun emacsvox-eat--profile-reader (&optional profile)
  "Return operations for PROFILE, defaulting to the active input profile."
  (let ((kind (or profile emacsvox-eat-application-profile)))
    (unless (eq kind 'terminal) (cdr (assq kind emacsvox-eat--readers)))))

(defun emacsvox-eat--profile-call (operation &rest args)
  "Call the active profile's OPERATION with ARGS if it supplies one."
  (when-let* ((method (plist-get (emacsvox-eat--profile-reader) operation)))
    (apply method args)))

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

(defun emacsvox-eat--return-plan (screen)
  "Request confirmation of the caller when leaving the activity on SCREEN."
  (when-let* ((activity (plist-get screen :activity))
              (caller (plist-get activity :return-to))
              ((emacsvox-eat--same-area-p (plist-get caller :area) (plist-get activity :area))))
    (list :before caller :origin screen :operation 'return :track t :timeout 'completion)))

(defun emacsvox-eat--navigation-plan (screen event action direction count)
  "Check EVENT with ACTION, DIRECTION and COUNT against readers of SCREEN."
  (when-let* ((intent (emacsvox-eat--reader-first :interpret screen event action direction count))
              (plan (if (eq intent 'return) (emacsvox-eat--return-plan screen) intent))
              (before (plist-get plan :before))
              ((or (plist-get before :direct)
                   (emacsvox-eat--alternate-feedback-p emacsvox-eat--alternate-screen-output
                                                    (plist-get before :area)))))
    plan))

(defun emacsvox-eat--with-caller (activity caller)
  "Keep CALLER with a confirmed ACTIVITY in the same area.
Only the caller's input context survives.  Never retain the submission
or a previous screen in the new activity."
  (if (and caller activity
           (equal (plist-get (plist-get caller :area) :window)
                  (plist-get (plist-get activity :area) :window))
           (emacsvox-eat--same-area-p (plist-get caller :area) (plist-get activity :area)))
      (plist-put (copy-sequence activity) :return-to caller)
    activity))

(defun emacsvox-eat--action-caller (action)
  "Return the resumable input context for a display confirmed by ACTION.
On submission, :before is the field descriptor.  On further navigation
the original caller survives only with the confirmed display."
  (pcase (plist-get action :operation)
    ('submit (plist-get action :before))
    ('open (plist-get action :return-to))
    (_ (let ((activity (plist-get (plist-get action :origin) :activity)))
         (plist-get activity :return-to)))))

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

(defun emacsvox-eat--shell-return (caller screen)
  "Confirm CALLER's exact visible shell prompt on SCREEN."
  (when-let* (((emacsvox-eat--same-area-p (plist-get caller :area) (emacsvox-eat--application-area screen)))
              (prompt (emacsvox-eat--alternate-prompt screen))
              ((equal prompt (plist-get caller :prompt))))
    (list :outcome 'results :results (list (list 'prompt 'ready prompt)))))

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
    (if-let* ((activity (plist-get result :activity))
              (caller (emacsvox-eat--action-caller action)))
        (plist-put (copy-sequence result) :activity (emacsvox-eat--with-caller activity caller))
      result)))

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
      (let* ((previous (plist-get old :activity))
             (caller (and (eq (plist-get previous :kind) (plist-get activity :kind))
                          (equal (plist-get old :size) (plist-get new :size))
                          (plist-get previous :return-to))))
        (setq new (plist-put new :activity (emacsvox-eat--with-caller activity caller)))))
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

(defun emacsvox-eat--selection-token (current previous area)
  "Return (IDENTITY . START-TIME) for uninterrupted focus in AREA.
PREVIOUS must already match the reader and size of CURRENT. Reuse
the same object only across complete observations. Returning to a
selection after a gap or switch starts a new sequence."
  (when-let* ((id (plist-get current :selection-id))
              ((not (plist-get current :incomplete))))
    (or (and (equal area (plist-get previous :area))
             (equal id (plist-get previous :selection-id))
             (plist-get previous :selection-token))
        (cons id (float-time)))))

(defun emacsvox-eat--selection-since (screen)
  "Return the start of a stable selection awaiting feedback in SCREEN.
Changing measurements can update the result without postponing it.
Keep the normal redraw delay while still on the starting item."
  (when-let* ((action emacsvox-eat--activity-action)
              (token (plist-get (emacsvox-eat--capturing-activity screen) :selection-token)))
    (when (pcase (plist-get action :operation)
            ('open t)
            ('move (not (equal (car token) (plist-get (plist-get action :before) :selection-id)))))
      (cdr token))))

(defun emacsvox-eat--activity-key (activity event action direction count)
  "Classify COUNT copies of EVENT with ACTION and DIRECTION in ACTIVITY."
  (let* ((method (emacsvox-eat--reader-property activity :key))
         (operation (and method (funcall method activity event action direction))))
    ;; Sending can run timers. Stop the old result before it can interrupt
    ;; this key, but defer the new action until delivery succeeds.
    (emacsvox-eat--cancel-activity-action)
    (when operation
      (emacsvox-eat--stage-input
       #'emacsvox-eat--begin-activity-action (list activity operation :edit action :count count)
       (when-let* (((memq operation '(move cancel)))
                   (token (plist-get activity :selection-token)))
         (lambda ()
           (and (not emacsvox-eat--interaction-interrupted)
                (emacsvox-eat--automatic-eligible-p)
                (eq token (plist-get (emacsvox-eat--capturing-activity emacsvox-eat--screen-snapshot)
                                     :selection-token)))))))
    operation))

(defun emacsvox-eat--commit-submission (screen prompt input &optional echo-pending)
  "Begin the reply to a delivered command in SCREEN.
PROMPT identifies a clear.  Visible INPUT can suggest an application.
ECHO-PENDING means the terminal may still be drawing that input."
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

(defun emacsvox-eat--resumed-field (old new activity operation)
  "Locate a restored prompt drawn over the old application.
Check the exact prefix in OLD, the known calling prompt and the cursor
in NEW. Retain the offset while typing at this prompt. OPERATION must
be a cancellation for the first such redraw of ACTIVITY."
  (when-let* ((row (plist-get new :cursor-row))
              ((emacsvox-eat--visible-cursor-p new))
              ((equal (plist-get old :size) (plist-get new :size)))
              (prior (nth row (plist-get old :rows)))
              (line (nth row (plist-get new :rows)))
              (continued
               (or (and (eql row (plist-get old :cursor-row)) (plist-get old :shell-start))
                   (when-let* (((eq operation 'cancel))
                               (prompt (plist-get (plist-get activity :parent) :prompt))
                               (method (emacsvox-eat--reader-property activity :resume-offset))
                               (cut (funcall method activity old row line)))
                     (cons cut prompt))))
              (cut (car continued))
              ((<= cut (length prior)))
              (prefix (concat (substring prior 0 cut) (cdr continued)))
              ((string-prefix-p prefix line))
              ((or (plist-get old :shell-start)
                   (= (string-width prefix) (plist-get new :cursor-column)))))
    continued))

(defun emacsvox-eat--activity-reply-rows (activity screen operation)
  "Check the output between ACTIVITY's calling row and the prompt in SCREEN.
OPERATION may also confirm an accepted value when the command scrolled away."
  ;; A field can return its answer in clear text, even when the
  ;; application masked every key in the box.
  (unless (or (plist-get screen :shell-start) (plist-get activity :private-output))
    (let* ((parent (plist-get activity :parent))
           (row (plist-get parent :row))
           (end (plist-get screen :cursor-row))
           (rows (plist-get screen :rows)))
      (cond
       ((equal (secure-hash 'sha256 (nth row rows)) (plist-get parent :fingerprint))
        (emacsvox-eat--list-slice rows (1+ row) end))
       ((eq operation 'accept)
        (when-let* ((method (emacsvox-eat--reader-property activity :accepted-rows))
                    (answer (nth (1- end) rows)))
          (funcall method activity (string-trim-right (emacsvox-eat--application-tail answer)))))))))

(defun emacsvox-eat--activity-return (activity screen operation)
  "Confirm the calling shell's result in SCREEN after OPERATION in ACTIVITY."
  (when-let* ((parent (plist-get activity :parent))
              (prompt (emacsvox-eat--alternate-prompt (emacsvox-eat--uncovered-view screen)))
              ((equal prompt (plist-get parent :prompt)))
              (end (plist-get screen :cursor-row)))
    (let ((row (plist-get parent :row)))
      (cond
       ;; After a resize only the exact prompt on the main screen survives.
       ((not row) (unless (plist-get screen :alternate-screen) (list :prompt prompt)))
       ((emacsvox-eat--reader-property activity :prompt-only) (list :prompt prompt))
       ((or (< row end)
            (when-let* ((method (emacsvox-eat--reader-property activity :prompt-position)))
              (funcall method activity row end)))
        (let ((results (emacsvox-eat--activity-reply-rows activity screen operation)))
          (list :prompt prompt :output (and results (emacsvox-eat--bounded-output results)))))))))

(defun emacsvox-eat--activity-box (old new activity operation)
  "Find cells that may remain covered after OPERATION in ACTIVITY."
  (when (plist-get new :alternate-screen)
    (or (when-let* ((method (emacsvox-eat--reader-property activity :covered-rows)))
          (funcall method old new activity operation))
        (plist-get old :covered-rows))))

(defun emacsvox-eat--resizing-control (old new area prior)
  "Remember PRIOR briefly while NEW redraws AREA at a new size.
EAT can truncate a footer or caption in OLD before the repaint.
A direct control can recover its shell prompt. A numbered window
can only confirm that the same selection was already announced.
The next key clears any unused hint."
  (when (and (plist-get old :alternate-screen) (plist-get new :alternate-screen)
             (equal (plist-get old :generation) (plist-get new :generation))
             (not (or (plist-get area :layout) (plist-get old :layout)
                      (plist-get new :mux-control) (plist-get new :activity)
                      (plist-get new :reader-hint) (plist-get new :reader-field))))
    (let* ((hint (plist-get old :reader-hint))
           (source (plist-get prior :area))
           (window (or (plist-get source :window) (plist-get hint :window)))
           (visible (plist-get area :window)))
      (cond
       ((and visible (not (equal visible window))) nil)
       ((and (not (equal (plist-get old :size) (plist-get new :size)))
             (or (plist-get prior :direct)
                 (and (plist-get prior :selection-id)
                      (emacsvox-eat--alternate-feedback-p 'automatic source))))
        (list :kind (plist-get prior :kind) :direct (plist-get prior :direct)
              :window window :selection-id (plist-get prior :selection-id)
              :parent (when-let* (((plist-get prior :direct))
                                  (prompt (plist-get (plist-get prior :parent) :prompt)))
                        (list :prompt prompt))
              :deadline (+ (float-time) emacsvox-eat--navigation-timeout)))
       ((and (emacsvox-eat--reader-property hint :observe)
             (plist-get hint :deadline) (< (float-time) (plist-get hint :deadline))) hint)))))

(defun emacsvox-eat--open-control (activity entry recovered)
  "Wait for a confirmed first result in ACTIVITY after a possible screen ENTRY.
When RECOVERED from a resize, only a changed selection warrants speech.
The first repaint can show the headings before the selected row."
  (let ((previous (plist-get recovered :selection-id)))
    (when (and (or (not recovered) previous)
               (not (or emacsvox-eat--interaction-interrupted emacsvox-eat--paste-echo emacsvox-eat--paste-ended-at))
               (emacsvox-eat--activity-output-p activity))
      (emacsvox-eat--begin-activity-action activity 'open :previous-selection previous)
      (when entry (emacsvox-eat--record-action-evidence emacsvox-eat--activity-action '(:entry t))))))

(defun emacsvox-eat--observe-activity (old new eligible)
  "Return NEW with the recognised activity after OLD.
ELIGIBLE permits starting an opening announcement. The application
continues to own its display when automatic feedback is disabled."
  ;; The calling row and cursor offsets are relative to the previous
  ;; size. No action, including a pending return, can outlive a resize.
  (when (and emacsvox-eat--activity-action (not (equal (plist-get old :size) (plist-get new :size))))
    (emacsvox-eat--interrupt-activity-action))
  (let* ((prior (emacsvox-eat--capturing-activity old))
         (operation (plist-get emacsvox-eat--activity-action :operation))
         (entry (plist-get emacsvox-eat--activity-action :entry))
         (origin (plist-get emacsvox-eat--activity-action :before))
         (area (emacsvox-eat--application-area new))
         (previous (and prior (emacsvox-eat--same-area-p (plist-get prior :area) area)
                        (equal (plist-get old :size) (plist-get new :size)) prior))
         (resumed (and (or prior (plist-get old :shell-start))
                       (emacsvox-eat--resumed-field old new prior operation)))
         (box (emacsvox-eat--activity-box old new prior operation))
         (remains (emacsvox-eat--covered-rows old new box area))
         ;; A command can open a dialogue before it prints its reply.
         (current (unless (or resumed (plist-get new :activity)
                              (and (emacsvox-eat--tracked-action)
                                   (not (plist-get emacsvox-eat--activity-action :follow-reply))))
                    (emacsvox-eat--reader-first
                     :observe new area
                     (list :old old :previous previous :operation operation
                           :parent (and (eq operation 'launch) (plist-get origin :parent))
                           :box box :remains remains
                           :rendered (unless (plist-get new :alternate-screen)
                                       (emacsvox-eat--rendered-rows))))))
         (continuing (and prior current (eq (plist-get prior :kind) (plist-get current :kind))))
         (same (and continuing previous))
         (hint (and (not previous) (or prior (plist-get old :reader-hint))
                    (emacsvox-eat--resizing-control old new area prior)))
         (recovered (and current hint (eq (plist-get current :kind) (plist-get hint :kind))
                         (equal (plist-get hint :window) (plist-get area :window)) hint)))
    (when (and hint (not current)) (setq new (plist-put new :reader-hint hint)))
    (when resumed (setq new (plist-put new :shell-start resumed)))
    (when-let* ((limits (if current (plist-get current :covered-rows) remains))
                (width (car (plist-get new :size)))
                ((seq-some (lambda (cut) (< cut width)) (cdr limits))))
      (setq new (plist-put new :covered-rows limits)))
    (cond
     (current
      (let* ((caller (cond (same prior)
                           (recovered)
                           ((and (eq operation 'launch)
                                 (emacsvox-eat--same-window-p (plist-get origin :area) area))
                            origin)))
             (direct (and (not (or (plist-get area :window) (plist-get area :layout)))
                          (or (plist-get caller :direct)
                              (and continuing (plist-get prior :direct))
                              (and old (not (plist-get old :alternate-screen))))))
             (parent (plist-get caller :parent))
             (token (and eligible (emacsvox-eat--selection-token current same area)))
             (activity (append current (when token (list :selection-token token))
                               (list :area area :direct direct :parent parent))))
        (emacsvox-eat--cancel-submission)
        (unless same
          (emacsvox-eat--cancel-activity-action)
          (when (and eligible (not prior))
            (emacsvox-eat--open-control activity entry recovered)))
        (when (plist-get new :reader-field)
          (setq new (plist-put new :reader-field nil)))
        (plist-put new :activity activity)))
     ((or prior (memq operation '(accept cancel)))
      (unless (memq operation '(accept cancel)) (emacsvox-eat--cancel-activity-action))
      (plist-put new :activity-exit t))
     (t new))))

(defun emacsvox-eat--finish-activity-return (screen)
  "Check the original action and caller at speech time, after SCREEN settles."
  (when-let* ((action emacsvox-eat--activity-action)
              (op (plist-get action :operation))
              ((memq op '(accept cancel)))
              ((< (float-time) (plist-get action :deadline)))
              (before (plist-get action :before))
              ((emacsvox-eat--activity-output-p before))
              (area (emacsvox-eat--application-area screen))
              ((emacsvox-eat--same-window-p (plist-get before :area) area))
              (result
               (if (plist-get before :parent)
                   (emacsvox-eat--activity-return before screen op)
                 ;; Re-entering a pane loses the original caller. Recover
                 ;; only a prompt in that same identified pane, never output.
                 (when-let* (((eq op 'cancel)) ((not (plist-get before :incomplete)))
                             (footer (plist-get before :exit-row))
                             ((equal area (plist-get before :area)))
                             ((emacsvox-eat--alternate-feedback-p 'automatic area))
                             (prompt (emacsvox-eat--restored-shell-prompt screen area footer)))
                   (list :prompt prompt)))))
    (emacsvox-eat--cancel-activity-action)
    result))

(defun emacsvox-eat--control-result (action activity)
  "Resolve ACTION for an application control in ACTIVITY."
  (when-let* ((before (plist-get action :before))
              ((eq (plist-get before :kind) (plist-get activity :kind)))
              (method (emacsvox-eat--reader-property activity :result)))
    (cond
     ((not (emacsvox-eat--activity-output-p activity)) '(:outcome quiet))
     ((or (plist-get activity :incomplete) (plist-get action :partial))
      '(:outcome waiting))
     ((and (plist-get action :previous-selection)
           (equal (plist-get action :previous-selection) (plist-get activity :selection-id)))
      '(:outcome quiet))
     ((when-let* ((value (funcall method before activity (plist-get action :operation))))
        (list :outcome 'results
              :results (list (list 'selection (emacsvox-eat--reader-property activity :reason) value)))))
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

;;; emacsvox-agent-shell-interaction.el --- Agent Shell interaction feedback  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Bart Bunting
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Bart Bunting <bart@ursys.com.au>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop agent-shell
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

;; Handle questions, session settings, steering, push, queue and compose
;; outcomes. Keep callback generations and interaction snapshots with cleanup.
;; The facade owns advice installation and activation; event subscriptions call
;; these helpers.
;; Load through `emacsvox-agent-shell'. Loading definitions installs no advice
;; or buffer hooks.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'emacsvox-preamble)
(require 'emacsvox-agent-shell-events)
(require 'emacsvox-agent-shell-presentation)

(declare-function emacsvox-agent-shell--permission-button-feedback "emacsvox-agent-shell" (&optional entry-occasion))
(declare-function agent-shell-markdown-open-link-at-point "agent-shell-markdown" (&optional pos))
(defvar agent-shell--state)
(defvar agent-shell--version)
(defvar agent-shell-persistent-prompt-enabled)
(defvar comint-last-prompt)
(declare-function agent-shell--prompt-input-start "agent-shell-prompt" ())

(defvar emacsvox-agent-shell-signal-processing)
(defvar emacsvox-agent-shell-foreground-speech-level)
(defvar emacsvox-agent-shell-background-speech-level)
(defvar emacsvox-agent-shell-speech-level)
(defvar emacsvox-agent-shell-processing-start-icon)
(declare-function agent-shell-status "agent-shell" t)
(declare-function agent-shell-initialized-p "agent-shell" t)
(declare-function agent-shell-config-options "agent-shell" t)
(declare-function agent-shell--config-option-value-choices "agent-shell-config" (option))
(declare-function agent-shell--config-option-value-name "agent-shell-config" (option value))
(declare-function shell-maker-busy "shell-maker" ())
(declare-function agent-shell--flush-stream-render "agent-shell" (state))
(declare-function emacsvox-agent-shell--begin-response-turn
                  "emacsvox-agent-shell-events" ())
(declare-function emacsvox-agent-shell-lifecycle-facts
                  "emacsvox-agent-shell-events" (event))
(declare-function emacsvox-agent-shell--handle-lifecycle-event
                  "emacsvox-agent-shell-events" (event))
(defvar emacsvox-agent-shell--tool-call-status-cache)
(defvar emacsvox-agent-shell--tool-output-cache)
(defvar emacsvox-agent-shell--permission-detail-cache)
(defvar agent-shell-viewport-dismiss-on-send)

;;; Link destinations

(defun emacsvox-agent-shell--open-link-at-point-around (original &rest arguments)
  "Announce the buffer selected by an interactive link through ORIGINAL.
Consume the interactive marker before nested file or browser commands run."
  (let* ((interactive
          (and (ems-interactive-p 'agent-shell-markdown-open-link-at-point)
               (derived-mode-p 'agent-shell-mode 'agent-shell-viewport-view-mode)))
         (source (current-buffer))
         (result (apply original arguments))
         (destination (window-buffer (selected-window))))
    (when (and interactive (not (eq source destination)))
      (with-current-buffer destination
        (emacsvox-agent-shell--submit-text-feedback
         (buffer-name) '(:events (focus-entered)) 'navigation 'open-object)))
    result))

;;; Question forms

(defun emacsvox-agent-shell--question-link-properties-around (original &rest arguments)
  "Keep question controls active when ORIGINAL styles a link.
Save control bindings and feedback only within the link's text span.
Link metadata remains available for explicit opening with a prefix."
  (let ((position (plist-get arguments :start))
        (end (plist-get arguments :end))
        controls)
    (while (< position end)
      (let ((next (next-property-change position nil end)))
        (when (get-text-property position 'agent-shell-elicitation-control)
          (push (list position next
                      (get-text-property position 'keymap)
                      (get-text-property position 'cursor-sensor-functions)
                      (get-text-property position 'help-echo))
                controls))
        (setq position next)))
    (prog1 (apply original arguments)
      (pcase-dolist (`(,start ,finish ,keymap ,sensor ,help) controls)
        (add-text-properties
         start finish
         (list 'keymap keymap 'cursor-sensor-functions sensor
               'help-echo (concat (when help (concat help "\n"))
                                  "C-u RET opens link: "
                                  (plist-get arguments :url))))))))

(defvar emacsvox-agent-shell--question-command-active nil
  "Origin buffer while an interactive question action owns its feedback.")

(defvar emacsvox-agent-shell--question-navigation-origin nil
  "Question control where the current explicit navigation began.")

(declare-function emacsvox-agent-shell--property-range-at-position
                  "emacsvox-agent-shell-navigation" (property position))

(defun emacsvox-agent-shell--question-part (value part &optional redraw)
  "Add current speech marks from the matching PART of the form to VALUE.
Use only the current control for its answer, even if the same words
also appear in the prompt or another field.  On REDRAW the new control
will supply its own visibility and highlights."
  (if-let* (part
            ((stringp value)) ((not (string-empty-p value)))
            (form (emacsvox-agent-shell--property-range-at-position
                   'agent-shell-ui-state (point))))
      (save-excursion
        (let* ((case-fold-search nil)
               (control (emacsvox-agent-shell--property-range-at-position
                         'agent-shell-elicitation-control (point)))
               (pos (pcase part
                      ('prompt
                       (goto-char (car form))
                       (search-forward value (or (car control) (cdr form)) t))
                      ('heading
                       (goto-char (or (car control) (point)))
                       (let (found)
                         (while (and (not found) (search-backward value (car form) t))
                           (unless (get-text-property (point) 'agent-shell-elicitation-control)
                             (setq found (+ (point) (length value)))))
                         found))
                      ('caption
                       (when control
                         (goto-char (car control))
                         (search-forward value (cdr control) t)))
                      (_ (when control
                           (goto-char (cdr control))
                           (when (search-backward value (car control) t)
                             (+ (point) (length value))))))))
          (if (not pos) value
            (let ((copy (copy-sequence value))
                  (beg (- pos (length value))))
              (if redraw
                  (progn
                    (emacsvox-agent-shell--question-carry-marks beg pos copy (- beg))
                    copy)
                (remove-list-of-text-properties
                 0 (length copy) (list 'invisible emacsvox-aural-source-invisible-property) copy)
                (emacsvox-agent-shell--permission-copy
                 copy (emacsvox-aural-source-substring beg pos) t))))))
    value))

(defun emacsvox-agent-shell--question-text (value &optional part)
  "Return nonempty question text from VALUE, checking a rendered PART."
  (when (stringp value)
    (let ((text (string-trim (emacsvox-agent-shell--event-text
                              (emacsvox-agent-shell--question-part value part)))))
      (unless (string-empty-p text) text))))

(defun emacsvox-agent-shell--question-heading (field key &optional part)
  "Return FIELD's heading from PART of a question, falling back to KEY."
  (or (and (memq (map-elt field :type) '(single-select multi-select))
           (emacsvox-agent-shell--question-text (map-elt field :description) part))
      (emacsvox-agent-shell--question-text (map-elt field :title) part)
      (emacsvox-agent-shell--question-text key part) "Question"))

(defun emacsvox-agent-shell--question-carry-marks (start end text offset)
  "Keep deliberate speech marks from START to END in TEXT at OFFSET.
Take visibility and temporary highlighting from the redrawn form."
  (while (< start end)
    (let* ((dest (+ start offset))
           (next (min (next-char-property-change start end)
                      (- (next-property-change dest text (+ end offset)) offset)))
           (voice (get-char-property start 'personality)))
      (cond
       ((emacsvox-aural--concealed-at-p start)
        (put-text-property dest (+ next offset) 'emacsvox-aural--password-source 'concealed text))
       ((and (or (get-char-property start 'secret) (emacsvox-aural--password-at-p start))
             (not (get-text-property dest 'emacsvox-aural--password-source text)))
        (put-text-property dest (+ next offset) 'emacsvox-aural--password-source t text)))
      (when (and voice
                 (or (emacsvox-aural-voice-inaudible-p voice)
                     (and (get-text-property start 'personality)
                          (not (get-text-property dest 'personality text)))))
        (put-text-property dest (+ next offset) 'personality voice text))
      (setq start next))))

(defvar emacsvox-agent-shell--question-prior-values nil
  "Original values for detecting replacements during an interactive answer.")

(defun emacsvox-agent-shell--question-copy-field (form control)
  "Add marks from CONTROL at point to the display copy of FORM."
  (when-let* ((key (map-elt control :key))
              (field (seq-find (lambda (item) (equal (map-elt item :key) key))
                               (map-elt form :fields))))
    (let* ((values (map-elt form :values))
           (action (map-elt control :action))
           (value (map-elt control :value))
           (option (and value (seq-find (lambda (item) (equal (map-elt item :value) value))
                                        (map-elt field :options))))
           (heading (if (and option (map-elt field :description)) :description :title)))
      (when (map-elt field heading)
        (setf (map-elt field heading)
              (emacsvox-agent-shell--question-part
               (map-elt field heading)
               (cond (option 'heading) ((eq action 'read) 'caption) (t 'control)) t)))
      (cond
       (option
        (setf (map-elt option :title)
              (emacsvox-agent-shell--question-part (map-elt option :title) 'control t)))
       ((and (memq action '(read custom))
             (stringp (map-elt values key))
             (equal (map-elt values key)
                    (map-elt emacsvox-agent-shell--question-prior-values key)))
        (setf (map-elt values key)
              (emacsvox-agent-shell--question-part (map-elt values key) 'control t)))))))

(defun emacsvox-agent-shell--question-redraw (form)
  "Give the renderer a marked copy of FORM without changing the response.
Agent Shell replaces the whole form on Return.  Match the old controls
by key and option, even when a preview or the summary changes layout."
  (let ((source emacsvox-agent-shell--question-command-active))
    (when (and (buffer-live-p source)
               (equal (map-elt form :id)
                      (map-elt emacsvox-agent-shell--question-navigation-origin :id))
               (or (eq source (current-buffer))
                   (eq (current-buffer) (emacsvox-agent-shell--viewport-session-buffer source))))
      (with-current-buffer source
        (save-excursion
          (save-restriction
            (widen)
            (when-let* ((property 'agent-shell-elicitation-control)
                        ((equal (get-text-property (point) property)
                                emacsvox-agent-shell--question-navigation-origin))
                        (range (emacsvox-agent-shell--property-range-at-position
                                'agent-shell-ui-state (point))))
              (setq form (copy-tree form))
              (setf (map-elt form :message)
                    (emacsvox-agent-shell--question-part (map-elt form :message) 'prompt t))
              (goto-char (car range))
              (while (< (point) (cdr range))
                (when-let* ((control (get-text-property (point) property)))
                  (emacsvox-agent-shell--question-copy-field form control))
                (goto-char (next-single-property-change (point) property nil (cdr range)))))))))
    form))

(defun emacsvox-agent-shell--question-render-around (original form)
  "Retain field headings in ORIGINAL's rendered FORM for historical reading.
Keep the speech marks on each heading and discard live form state."
  (let* ((form (emacsvox-agent-shell--question-redraw form))
         (text (funcall original form))
         (position 0))
    (while (< position (length text))
      (let* ((control (get-text-property position 'agent-shell-elicitation-control text))
             (end (next-single-property-change
                   position 'agent-shell-elicitation-control text (length text)))
             (key (map-elt control :key))
             (field (and key (seq-find (lambda (field) (equal (map-elt field :key) key))
                                       (map-elt form :fields)))))
        (when control
          (put-text-property
           position end 'emacsvox-agent-shell-question-heading
           (emacsvox-agent-shell--question-heading field key) text))
        (setq position end)))
    text))

(defun emacsvox-agent-shell--expired-question-presentation ()
  "Describe a rendered control whose authoritative form is no longer retained."
  (when-let* ((control (get-text-property (point) 'agent-shell-elicitation-control))
              (heading (get-text-property (point) 'emacsvox-agent-shell-question-heading)))
    (let ((line (string-trim (emacsvox-agent-shell--event-text (ems--this-line))))
          (same-field
           (and (map-elt control :key)
                (equal (map-elt control :id)
                       (map-elt emacsvox-agent-shell--question-navigation-origin :id))
                (equal (map-elt control :key)
                       (map-elt emacsvox-agent-shell--question-navigation-origin :key)))))
      (list (format "%s%s. Question expired."
                    (if (or same-field (eq (map-elt control :action) 'read)
                            (and (eq (map-elt control :action) 'toggle)
                                 (null (map-elt control :value))))
                        "" (concat (emacsvox-agent-shell--question-text heading 'heading) ". "))
                    line)
            '(:role agent-question :events (focus-entered))))))

(defun emacsvox-agent-shell--question-at-point ()
  "Return the question control, form and field at point, or nil.
Resolve form values in the owning shell, including from a viewport."
  (when-let* ((control (get-text-property (point) 'agent-shell-elicitation-control))
              (shell (emacsvox-agent-shell--session-buffer))
              (form (map-nested-elt (buffer-local-value 'agent-shell--state shell)
                                    (list :elicitations (map-elt control :id)))))
    (list control form
          (seq-find (lambda (field)
                      (equal (map-elt field :key) (map-elt control :key)))
                    (map-elt form :fields)))))

(defun emacsvox-agent-shell--pending-question-location (ids)
  "Return (ID . POSITION) for the last rendered form with an ID in IDS."
  (save-excursion
    (save-restriction
      (widen)
      (goto-char (point-max))
      (when-let* ((control (text-property-search-backward
                            'agent-shell-elicitation-control ids
                            (lambda (ids control)
                              (and control (member (map-elt control :id) ids)))))
                  (heading (text-property-search-backward 'agent-shell-elicitation-form-start t t)))
        (cons (map-elt (prop-match-value control) :id) (prop-match-beginning heading))))))

(defun emacsvox-agent-shell-jump-to-pending-question ()
  "Move to this conversation's newest unanswered question and speak it.
Use the selected window.  If no question is waiting, speak that result
and leave point and any unsent draft in place."
  (declare (modes agent-shell-mode agent-shell-viewport-view-mode agent-shell-viewport-edit-mode))
  (interactive)
  (let* ((shell (emacsvox-agent-shell--session-buffer))
         (forms (map-elt (buffer-local-value 'agent-shell--state shell) :elicitations))
         (pending (cl-loop for (id . form) in forms
                           when (eq (map-elt form :status) 'pending) collect id))
         (target (and pending (with-current-buffer shell
                                (emacsvox-agent-shell--pending-question-location pending)))))
    (if (not target)
        (emacsvox-agent-shell--submit-text-feedback
         "No pending question." '(:role agent-question) 'navigation)
      (unless (eq (current-buffer) shell)
        (if-let* (((derived-mode-p 'agent-shell-viewport-view-mode))
                  (here (emacsvox-agent-shell--pending-question-location (list (car target)))))
            (setq target here)
          (switch-to-buffer shell nil t)))
      (unless (<= (point-min) (cdr target) (point-max)) (widen))
      (goto-char (cdr target))
      (deactivate-mark)
      (emacsvox-agent-shell--submit-text-feedback
       (or (emacsvox-agent-shell--question-text
            (map-nested-elt forms (list (car target) :message)) 'prompt)
           (string-trim (emacsvox-agent-shell--event-text (ems--this-line))))
       '(:role agent-question) 'navigation 'item))))

(defun emacsvox-agent-shell--question-clear-hint (form key &optional remaining)
  "Describe clearing an answer to KEY in FORM with REMAINING choices."
  (condition-case nil
      (progn
        (when (fboundp 'agent-shell-elicitation--keep-required-answered)
          (agent-shell-elicitation--keep-required-answered form key remaining))
        "Press Return to clear.")
    (user-error "An answer is required.")))

(defun emacsvox-agent-shell--question-presentation (control form field &optional occasion)
  "Return speech and semantic facts for CONTROL in FORM and FIELD on OCCASION."
  (let* ((action (map-elt control :action))
         (key (map-elt control :key))
         (value (map-elt control :value))
         (current (map-nested-elt form (list :values key)))
         (option (seq-find (lambda (option) (equal value (map-elt option :value)))
                           (map-elt field :options)))
         (label (emacsvox-agent-shell--question-heading
                 field key (cond ((and value (memq action '(select toggle))) 'heading)
                                 ((eq action 'read) 'caption)
                                 (t 'control))))
         (same-field (and key
                          (equal key (map-elt
                                      emacsvox-agent-shell--question-navigation-origin :key))
                          (equal (map-elt control :id)
                                 (map-elt
                                  emacsvox-agent-shell--question-navigation-origin :id))))
         (requirement (if (map-elt field :required) 'required 'optional))
         (preview (map-elt option :preview))
         (selection
          (pcase action
            ('select (if (equal value current) 'selected 'unselected))
            ('toggle (if (if value (member value current) (eq current t))
                         'checked 'unchecked))
            ((or 'read 'custom) (if (and current (not (equal current "")))
                                   'filled 'empty))))
         (speech
          (pcase action
            ('submit "Submit answers. Press Return to submit.")
            ('decline
             (if (version<= "1.0.6" agent-shell--version)
                 "Decline question. Return will stop the turn and cancel other pending requests."
               "Decline question. Press Return to decline."))
            (_ (format "%s%s. %s%s"
                       (if same-field "" (format "%s, %s. " label requirement))
                       (pcase action
                         ((or 'select 'toggle)
                          (if (and (eq action 'toggle) (not value) (not same-field))
                              (symbol-name selection)
                            (format "%s, %s"
                                    (emacsvox-agent-shell--question-part
                                     (or (map-elt option :title) value label) 'control)
                                    selection)))
                         ('custom (format "Your own answer, %s"
                                          (if (eq selection 'empty) "empty"
                                            (emacsvox-agent-shell--question-part current 'control))))
                         (_ (format "%s" (if (eq selection 'empty) "empty"
                                           (emacsvox-agent-shell--question-part current 'control)))))
                       (pcase action
                         ('select (cond ((eq selection 'unselected) "Press Return to select.")
                                        ((fboundp 'agent-shell-elicitation--keep-required-answered)
                                         (emacsvox-agent-shell--question-clear-hint form key))
                                        (t "Choose another option to change your answer.")))
                         ('custom (if (eq selection 'filled)
                                      (emacsvox-agent-shell--question-clear-hint form key)
                                    "Press Return to enter an answer."))
                         ('toggle
                          (if (and value (eq selection 'checked)
                                   (fboundp 'agent-shell-elicitation--keep-required-answered))
                              (emacsvox-agent-shell--question-clear-hint form key (remove value current))
                            "Press Return to toggle."))
                         (_ "Press Return to edit."))
                       (cond
                        ((null preview) "")
                        ((memq selection '(selected checked))
                         (if (eq occasion 'state-change)
                             (concat " Preview: " preview)
                           " Preview shown below."))
                        (t (substitute-command-keys
                            " Preview available with \\[display-local-help]."))))))))
    (when (get-text-property (point) 'agent-shell-markdown-url)
      (setq speech (concat speech " C-u Return to open link.")))
    (list speech
          (emacsvox-agent-shell--presentation-facts
           'agent-question 'focus-entered nil
           (append (list :agent-question-control action)
                   (when key (list :agent-question-field key
                                   :agent-question-requirement requirement))
                   (when selection (list :agent-question-selection selection)))))))

(defun emacsvox-agent-shell--question-feedback (&optional occasion)
  "Speak the question control at point for OCCASION, returning non-nil."
  (when-let* ((presentation
              (if-let* ((data (emacsvox-agent-shell--question-at-point)))
                  (apply #'emacsvox-agent-shell--question-presentation (append data (list occasion)))
                (emacsvox-agent-shell--expired-question-presentation))))
    (let ((facts (cadr presentation)))
      (when (eq occasion 'state-change)
        (setq facts (plist-put facts :events '(agent-question-changed))))
      (emacsvox-agent-shell--submit-text-feedback
       (car presentation) facts (or occasion 'navigation) 'item))
    t))

(defun emacsvox-agent-shell--question-navigation-around (original &rest arguments)
  "Run ORIGINAL with ARGUMENTS and speak the destination control once.
Omit the field heading when moving between controls in the same question."
  (let* ((jump (ems-interactive-p 'agent-shell-elicitation-jump-to-latest-form))
         (interactive-p
          (or jump (ems-interactive-p 'agent-shell-elicitation-next-field)
              (ems-interactive-p 'agent-shell-elicitation-previous-field)))
         (emacsvox-agent-shell--question-navigation-origin
          (unless jump
            (get-text-property (point) 'agent-shell-elicitation-control)))
         (result (apply original arguments)))
    (when (and result interactive-p)
      (unless (emacsvox-agent-shell--question-feedback)
        (emacsvox-agent-shell--submit-text-feedback
         (ems--this-line) '(:role agent-question) 'navigation 'item)))
    result))

(defun emacsvox-agent-shell--pending-control-feedback ()
  "Identify the pending request and control where Agent Shell left point."
  (if-let* ((data (emacsvox-agent-shell--question-at-point))
            (form (cadr data))
            ((eq (map-elt form :status) 'pending))
            (presentation (apply #'emacsvox-agent-shell--question-presentation data)))
      (emacsvox-agent-shell--submit-text-feedback
       (concat (or (emacsvox-agent-shell--permission-field-text
                    (emacsvox-agent-shell--question-part (map-elt form :message) 'prompt) "question")
                   "Next question")
               " " (car presentation))
       (cadr presentation) 'state-change 'item)
    (emacsvox-agent-shell--permission-button-feedback 'state-change)))

(defun emacsvox-agent-shell--question-action-around (original &rest arguments)
  "Run ORIGINAL with ARGUMENTS and speak its confirmed question change.
On a linked control, a prefixed action opens the link without changing answers."
  (let ((act-interactive (ems-interactive-p 'agent-shell-elicitation-act)))
    (cond
     ((not (or act-interactive
               (ems-interactive-p 'agent-shell-elicitation-interrupt)))
      (apply original arguments))
     ((and act-interactive current-prefix-arg
           (get-text-property (point) 'agent-shell-elicitation-control)
           (get-text-property (point) 'agent-shell-markdown-url))
      (call-interactively #'agent-shell-markdown-open-link-at-point))
     (t
      (let* ((emacsvox-agent-shell--question-command-active (current-buffer))
             (before (emacsvox-agent-shell--question-at-point))
             (emacsvox-agent-shell--question-prior-values (map-elt (cadr before) :values))
             (control (car before))
             (emacsvox-agent-shell--question-navigation-origin control)
             (ems--message-filter
              (concat "\\(?:" ems--message-filter "\\|\\`\\(?:Answer sent\\|Declined\\)\\'\\)")))
        (prog1 (apply original arguments)
          (if (eq (map-elt control :action) 'submit)
              (emacsvox-agent-shell--pending-control-feedback)
            (when-let* ((after (emacsvox-agent-shell--question-at-point))
                        ((eq (map-elt (cadr after) :status) 'pending)))
              (emacsvox-agent-shell--question-feedback 'state-change)))))))))

(defun emacsvox-agent-shell--question-event (event)
  "Present question EVENT with session speech policy and semantic facts."
  (let* ((data (map-elt event :data))
         (request (eq (map-elt event :event) 'elicitation-request))
         (form (map-nested-elt agent-shell--state
                              (list :elicitations (map-elt data :request-id))))
         (action (map-elt data :action))
         (facts (emacsvox-agent-shell--presentation-facts
                 'agent-question
                 (if request 'agent-question-requested 'agent-question-resolved)
                 nil (list :agent-question-state
                           (if request 'pending
                             (pcase action ('accept 'answered) ('decline 'declined) (_ 'cancelled))))))
         (text (if request
                   (format "Answer needed. %s. %d fields. Use Tab to move through answers and Return to choose or edit."
                           (or (map-elt data :message)
                               (map-elt (car (map-elt form :fields)) :title)
                               "Agent question")
                           (length (seq-remove (lambda (field) (map-elt field :folded-into))
                                               (map-elt form :fields))))
                 (pcase action
                   ('accept "Answers sent.")
                   ('decline "Question declined.")
                   (_ "Question cancelled.")))))
    (when (and request (emacsvox-agent-shell--speech-level-at-least-p 'notify)
               (emacsvox-agent-shell--session-focused-p))
      ;; A newly rendered form may place point directly on a selected answer.
      (with-current-buffer (window-buffer (selected-window))
        (when-let* (((derived-mode-p 'agent-shell-mode 'agent-shell-viewport-view-mode))
                    (landing (emacsvox-agent-shell--question-at-point))
                    ((eq (cadr landing) form)))
          (setq text (concat text " " (car (apply #'emacsvox-agent-shell--question-presentation
                                                  landing)))))))
    (cond
     (emacsvox-agent-shell--question-command-active
      (emacsvox-agent-shell--submit-text-feedback text facts 'state-change 'select-object))
     ((emacsvox-agent-shell--speech-level-at-least-p 'notify)
      (emacsvox-agent-shell--deliver-announcement
       facts 'notification (if request 'warn-user 'select-object) text
       (when request 'urgent))))))

(defvar-local emacsvox-agent-shell--config-option-cache nil
  "Last observed values of session configuration options.")

(defvar-local emacsvox-agent-shell--callback-generation 0
  "Generation invalidating asynchronous callbacks on cleanup or session change.")

(defvar-local emacsvox-agent-shell--push-active-p nil
  "Non-nil while collecting an accepted server-pushed turn.")

(defvar emacsvox-agent-shell--queue-start-count nil
  "Number of pending prompts before the current queue submission, or nil.")

(defvar emacsvox-agent-shell--setting-command-active nil
  "Non-nil while an interactive model or mode command makes its request.")

(defvar emacsvox-agent-shell--setting-callback-active nil
  "Non-nil when the config option adapter owns a success announcement.")

(defun emacsvox-agent-shell--callback-current-p (buffer generation)
  "Return non-nil if BUFFER still owns a callback from GENERATION."
  (and (buffer-live-p buffer)
       (with-current-buffer buffer
         (and (derived-mode-p 'agent-shell-mode)
              (= generation emacsvox-agent-shell--callback-generation)))))

(defun emacsvox-agent-shell--interaction-cleanup ()
  "Invalidate asynchronous work and clear session interaction snapshots."
  (cl-incf emacsvox-agent-shell--callback-generation)
  (setq emacsvox-agent-shell--push-active-p nil
        emacsvox-agent-shell--tool-call-status-cache nil
        emacsvox-agent-shell--tool-output-cache nil
        emacsvox-agent-shell--permission-detail-cache nil
        emacsvox-agent-shell--config-option-cache nil))

(defun emacsvox-agent-shell--config-options ()
  "Return the current shell's normalized settings once initialization finishes."
  (when (and (derived-mode-p 'agent-shell-mode) (agent-shell-initialized-p))
    (agent-shell-config-options)))

(defun emacsvox-agent-shell--observe-config-options (options announce)
  "Remember OPTIONS and, when ANNOUNCE is non-nil, speak changed values.
Newly advertised options establish a baseline; they are not value changes."
  (unless (hash-table-p emacsvox-agent-shell--config-option-cache)
    (setq emacsvox-agent-shell--config-option-cache
          (make-hash-table :test #'equal)))
  (dolist (option options)
    (let* ((id (map-elt option :id))
           (value (map-elt option :current-value))
           (missing (make-symbol "missing"))
           (previous (gethash id emacsvox-agent-shell--config-option-cache missing)))
      (puthash id (copy-tree value) emacsvox-agent-shell--config-option-cache)
      (when (and announce id (not (eq previous missing))
                 (not (equal previous value)))
        (let ((name (or (map-elt option :name) id))
              (label (or (car (seq-find (lambda (choice)
                                       (equal value (map-elt (cdr choice) :value)))
                                     (agent-shell--config-option-value-choices option)))
                         (agent-shell--config-option-value-name option value)
                         (format "%s" value))))
          (emacsvox-agent-shell--notify-event
           (format "%s: %s." name label)
           (emacsvox-agent-shell--presentation-facts
            'agent-session 'agent-setting-changed nil
            (list :agent-setting-id (format "%s" id)
                  :agent-setting-value (format "%s" value)))
           'select-object 'state-change))))))

(defun emacsvox-agent-shell--steering-feedback (outcome &optional detail)
  "Announce the confirmed steering OUTCOME and optional error DETAIL."
  (let* ((result (pcase outcome
                   ("injected" 'accepted)
                   ("startedNewTurn" 'detached)
                   ("submitted" 'submitted)
                   (_ 'declined)))
         (text (pcase result
                 ('accepted "Steering accepted.")
                 ('detached "Steered prompt started a separate turn. Still in progress.")
                 ('submitted "Steered prompt submitted as a new turn.")
                 (_ (if (and (stringp detail) (not (string-empty-p detail)))
                        (format "Steering declined: %s. Stopping the running turn." detail)
                      "Steering declined. Stopping the running turn.")))))
    (emacsvox-agent-shell--notify-event
     text
     (emacsvox-agent-shell--presentation-facts
      'agent-session 'agent-steering-resolved nil
      (list :agent-steering-result result))
     (if (memq result '(declined detached)) 'warn-user 'select-object))))

(defun emacsvox-agent-shell--rename-callback (buffer callback success)
  "Run CALLBACK and report the confirmed rename or failure for BUFFER.
SUCCESS selects the accepted title after Agent Shell updates its state."
  (let ((generation (buffer-local-value 'emacsvox-agent-shell--callback-generation buffer)))
    (lambda (&rest response)
      (let ((ems--message-filter
             (concat "\\(?:" ems--message-filter
                     "\\|\\`\\(?:Renamed session\\|Could not rename session\\): \\)")))
        (prog1 (apply callback response)
          (when (emacsvox-agent-shell--callback-current-p buffer generation)
            (with-current-buffer buffer
              (emacsvox-agent-shell--notify-event
               (if success
                   (format "Session renamed to %s." (map-nested-elt agent-shell--state '(:session :title)))
                 (string-trim-right
                  (concat "Could not rename session. "
                          (emacsvox-agent-shell--nonempty-text (map-elt (car response) 'message)))))
               (emacsvox-agent-shell--presentation-facts
                'agent-session (if success 'state-changed 'operation-failed))
               (if success 'select-object 'warn-user) 'state-change))))))))

(defun emacsvox-agent-shell--send-request-around (original &rest arguments)
  "Present steering, rename and settings outcomes around ORIGINAL.
Only structured request methods establish authority.  Preserve the original
callbacks, arguments, return values, and transport behavior."
  (let* ((method (map-nested-elt (plist-get arguments :request) '(:method)))
         (steering (equal method "_session/steering"))
         (setting (equal method "session/set_config_option"))
         (buffer (map-elt (plist-get arguments :state) :buffer)))
    (when (and (equal method "session/set_title") (buffer-live-p buffer)
               (ems-interactive-p 'agent-shell-rename-session))
      (setq arguments (copy-sequence arguments))
      (dolist (key '(:on-success :on-failure))
        (when-let* ((callback (plist-get arguments key)))
          (setq arguments (plist-put arguments key
                                     (emacsvox-agent-shell--rename-callback
                                      buffer callback (eq key :on-success)))))))
    (if (not (and (or steering setting) (buffer-live-p buffer)))
        (apply original arguments)
      (let* ((generation (buffer-local-value 'emacsvox-agent-shell--callback-generation buffer))
             (success (plist-get arguments :on-success))
             (failure (plist-get arguments :on-failure))
             (setting-message-regexp
              (when (and setting (with-current-buffer buffer (agent-shell-initialized-p)))
                (concat "\\`"
                        (regexp-opt
                         (append '("Model" "Session mode" "Thought level")
                                 (with-current-buffer buffer
                                   (seq-keep (lambda (option)
                                               (let ((name (map-elt option :name)))
                                                 (and (stringp name) name)))
                                             (emacsvox-agent-shell--config-options)))))
                        ": "))))
        (when setting
          (with-current-buffer buffer
            (emacsvox-agent-shell--observe-config-options
             (emacsvox-agent-shell--config-options) nil)))
        (setq arguments (copy-sequence arguments))
        (setq arguments
              (plist-put
               arguments :on-success
               (lambda (&rest response)
                 (let* ((outcome (map-elt (car response) 'outcome))
                        (steering-outcome
                         (if (and steering (equal outcome "promptRequired")
                                  (buffer-live-p buffer)
                                  (not (with-current-buffer buffer (shell-maker-busy))))
                             "submitted" outcome))
                        (emacsvox-agent-shell--setting-callback-active setting)
                        (ems--message-filter
                         (if setting-message-regexp
                             (concat "\\(?:" ems--message-filter "\\|"
                                     setting-message-regexp "\\)")
                           ems--message-filter)))
                   (when success
                     (if (not steering)
                         (apply success response)
                       (condition-case nil
                           (apply success response)
                         (emacsvox-agent-shell--draft-conflict
                          (setq steering-outcome 'draft-conflict)))))
                   (when (and steering (emacsvox-agent-shell--callback-current-p buffer generation))
                     (with-current-buffer buffer
                       (if (eq steering-outcome 'draft-conflict)
                           (emacsvox-agent-shell--notify-event
                            "Steered prompt not sent. Send or clear the inline draft and try again."
                            '(:role agent-session :events (operation-failed)) 'warn-user)
                         (emacsvox-agent-shell--steering-feedback steering-outcome))))))))
        (when steering
          (setq arguments
                (plist-put
                 arguments :on-failure
                 (lambda (&rest response)
                   (when failure (apply failure response))
                   (when (emacsvox-agent-shell--callback-current-p buffer generation)
                     (with-current-buffer buffer
                       (emacsvox-agent-shell--steering-feedback
                        "failed" (map-elt (car response) 'message))))))))
        (apply original arguments)))))

(defun emacsvox-agent-shell--push-request-around (original &rest arguments)
  "Begin speech collection only after ORIGINAL accepts a server push."
  (let* ((state (plist-get arguments :state))
         (buffer (map-elt state :buffer))
         (id (map-elt (plist-get arguments :acp-request) 'id))
         (busy-before
          (seq-some (lambda (request)
                      (member (map-elt request :method) '("session/prompt" "session/push")))
                    (map-elt state :active-requests))))
    (prog1 (apply original arguments)
      (when (and (not busy-before) (buffer-live-p buffer)
                 (seq-some (lambda (request)
                             (and (equal (map-elt request :method) "session/push")
                                  (equal (map-elt request :id) id)))
                           (map-elt state :active-requests)))
        (with-current-buffer buffer
          (unless emacsvox-agent-shell--push-active-p
            (setq emacsvox-agent-shell--push-active-p t)
            (emacsvox-agent-shell--begin-response-turn)
            (when (and emacsvox-agent-shell-signal-processing
                       (emacsvox-agent-shell--speech-level-at-least-p 'full))
              (emacsvox-agent-shell--notify-event
               "Agent update started."
               (emacsvox-agent-shell-lifecycle-facts '((:event . input-submitted)))
               emacsvox-agent-shell-processing-start-icon))))))))

(defun emacsvox-agent-shell--push-end-around (original &rest arguments)
  "Finish pushed speech at ORIGINAL's completion callback, before queue drain."
  (let* ((state (plist-get arguments :state))
         (buffer (map-elt state :buffer))
         (finished (plist-get arguments :on-finished)))
    (setq arguments (copy-sequence arguments))
    (setq arguments
          (plist-put
           arguments :on-finished
           (lambda (&rest callback-arguments)
             (when (buffer-live-p buffer)
               (with-current-buffer buffer
                 (when emacsvox-agent-shell--push-active-p
                   (unwind-protect
                       (let ((emacsvox-aural-submission-lane 'notification))
                         ;; Collect the final batch before the next queued turn.
                         (agent-shell--flush-stream-render state)
                         (emacsvox-agent-shell--handle-lifecycle-event
                          '((:event . turn-complete)
                            (:data . ((:stop-reason . "end_turn"))))))
                     (setq emacsvox-agent-shell--push-active-p nil)))))
             (when finished (apply finished callback-arguments)))))
    (apply original arguments)))

(defun emacsvox-agent-shell--pending-prompt-count ()
  "Return the current queue length."
  (length (map-elt agent-shell--state :pending-prompts)))

(defun emacsvox-agent-shell--queue-feedback (state &optional reason)
  "Announce queue STATE, remaining prompt count and optional pause REASON."
  (let ((count (emacsvox-agent-shell--pending-prompt-count)))
    (emacsvox-agent-shell--notify-event
     (if (eq state 'started)
         (let ((submitted (- (or emacsvox-agent-shell--queue-start-count count)
                             count)))
           (if (> submitted 1)
               (format "%d queued prompts started together. %d remaining."
                       submitted count)
             (format "Queued prompt started. %d remaining." count)))
       (format "Queue paused. %d %s waiting. %sResume with M-x agent-shell-prompt-queue-resume."
               count (if (= count 1) "prompt" "prompts") (or reason "")))
     (emacsvox-agent-shell--presentation-facts
      'agent-session 'agent-queue-changed nil
      (list :agent-queue-state state :agent-queue-count count))
     (if (eq state 'started) 'progress 'warn-user))))

(declare-function emacsvox-agent-shell--input-write-around
                  "emacsvox-agent-shell-motion" (original args))

(defun emacsvox-agent-shell--queue-with-draft (original arguments pending start)
  "Run ORIGINAL on ARGUMENTS with the live draft from START set aside.
Restore PENDING only on a local failure before Agent Shell takes the input."
  (let ((prompt comint-last-prompt)
        (origin (point))
        (draft (buffer-substring start (point-max)))
        (group (prepare-change-group))
        completed)
    (unwind-protect
        (progn
          (activate-change-group group)
          ;; Agent Shell normally saves a trimmed copy and moves to the end.
          ;; Keep indentation, attachment properties and the editing position.
          (delete-region start (point-max))
          (prog1 (apply original arguments)
            (setq completed t)))
      (if (and (not completed) emacsvox-agent-shell--queue-start-count
               (eq prompt comint-last-prompt))
          (progn
            (cancel-change-group group)
            (map-put! agent-shell--state :pending-prompts pending)
            (goto-char origin))
        (accept-change-group group)
        ;; Never requeue accepted input, even if a later callback fails.
        (when-let* ((new-start (agent-shell--prompt-input-start))
                    ((= new-start (point-max))))
          (goto-char new-start)
          (insert draft)
          (when (>= origin start)
            (goto-char (+ new-start (- origin start)))))))))

(defun emacsvox-agent-shell--queue-process-around (original &rest arguments)
  "Protect an inline draft while ORIGINAL processes queued ARGUMENTS."
  (let* ((pending (map-elt agent-shell--state :pending-prompts))
         (start (and pending (agent-shell--prompt-input-start)))
         (emacsvox-agent-shell--queue-start-count (length pending)))
    (cond
     ((not (and start (< start (point-max))))
      (emacsvox-agent-shell--input-write-around original arguments))
     ((not agent-shell-persistent-prompt-enabled)
      ;; Without a persistent prompt there is nowhere to restore a draft.
      (emacsvox-agent-shell--queue-feedback 'paused "Send or clear the inline draft. "))
     (t
      (emacsvox-agent-shell--input-write-around
       #'emacsvox-agent-shell--queue-with-draft (list original arguments pending start))))))

(defun emacsvox-agent-shell--queue-display-after (&rest _)
  "Announce the pending queue that Agent Shell has paused."
  (when (and (> (emacsvox-agent-shell--pending-prompt-count) 0)
             emacsvox-agent-shell-signal-processing)
    (emacsvox-agent-shell--queue-feedback 'paused)))

(defconst emacsvox-agent-shell--speech-level-cycle
  '(full response notify quiet)
  "Order used by `emacsvox-agent-shell-cycle-speech-level'.")

(defconst emacsvox-agent-shell--speech-level-choices
  '(("automatic" . auto)
    ("full" . full)
    ("response" . response)
    ("notify" . notify)
    ("quiet" . quiet))
  "Completion candidates for interactive agent-shell speech levels.")

(defun emacsvox-agent-shell--next-speech-level (level)
  "Return the speech level following LEVEL in the interactive cycle."
  (or (cadr (memq level emacsvox-agent-shell--speech-level-cycle))
      (car emacsvox-agent-shell--speech-level-cycle)))

(defun emacsvox-agent-shell--read-speech-level
    (prompt current &optional include-auto)
  "Read a speech level with PROMPT, defaulting to CURRENT.
When INCLUDE-AUTO is non-nil, include the automatic focus-aware choice."
  (let* ((choices
          (if include-auto
              emacsvox-agent-shell--speech-level-choices
            (cdr emacsvox-agent-shell--speech-level-choices)))
         (default (or (car (rassq current choices)) (caar choices)))
         (selected
          (completing-read
           (format-prompt prompt default)
           (mapcar #'car choices)
           nil t nil nil default)))
    (alist-get selected choices nil nil #'string=)))

(defun emacsvox-agent-shell--set-session-speech-level
    (shell-buffer level)
  "Set SHELL-BUFFER's speech override to LEVEL and announce the result."
  (let ((label (emacsvox-agent-shell--session-label shell-buffer))
        announcement)
    (with-current-buffer shell-buffer
      (setq-local emacsvox-agent-shell-speech-level level)
      (when (memq level '(notify quiet))
        (emacsvox-agent-shell--cancel-pending-speech))
      (setq announcement
            (if (eq level 'auto)
                (format "Agent speech automatic: %s when focused, %s in background."
                        emacsvox-agent-shell-foreground-speech-level
                        emacsvox-agent-shell-background-speech-level)
              (format "Agent speech %s for %s." level label))))
    (emacsvox-agent-shell--submit-text-feedback
     announcement
     (emacsvox-agent-shell--presentation-facts
      'agent-session 'agent-setting-changed nil
      (list :agent-speech-level level))
     'state-change
     (if (eq level 'quiet) 'off 'select-object))
    level))

(defun emacsvox-agent-shell-select-speech-level ()
  "Select the automatic speech level for the current agent-shell session."
  (interactive)
  (let ((shell-buffer (emacsvox-agent-shell--session-buffer)))
    (emacsvox-agent-shell--set-session-speech-level
     shell-buffer
     (with-current-buffer shell-buffer
       (emacsvox-agent-shell--read-speech-level
        "Session speech level" emacsvox-agent-shell-speech-level t)))))

(defun emacsvox-agent-shell--cancel-background-pending-speech ()
  "Cancel queued speech affected by a non-content background default."
  (dolist (buffer (buffer-list))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (when (and (derived-mode-p 'agent-shell-mode)
                   (eq emacsvox-agent-shell-speech-level 'auto)
                   (not (emacsvox-agent-shell--session-focused-p buffer)))
          (emacsvox-agent-shell--cancel-pending-speech))))))

(defun emacsvox-agent-shell-select-background-speech-level ()
  "Select the automatic speech level shared by background sessions."
  (interactive)
  (let ((level
         (emacsvox-agent-shell--read-speech-level
          "Background speech level"
          emacsvox-agent-shell-background-speech-level)))
    (setq emacsvox-agent-shell-background-speech-level level)
    (when (memq level '(notify quiet))
      (emacsvox-agent-shell--cancel-background-pending-speech))
    (emacsvox-agent-shell--submit-text-feedback
     (format "Background agent speech %s." level)
     (emacsvox-agent-shell--presentation-facts
      'agent-session 'agent-setting-changed nil
      (list :agent-speech-level level))
     'state-change
     (if (eq level 'quiet) 'off 'select-object))))

(defun emacsvox-agent-shell-cycle-speech-level (&optional reset)
  "Cycle automatic speech for the current agent-shell session.
Cycle from the effective level toward less speech: full, response, notify,
quiet, then full again.  With prefix argument RESET, restore `auto' so focus
selects the configured foreground or background level."
  (interactive "P")
  (let ((shell-buffer (emacsvox-agent-shell--session-buffer)))
    (emacsvox-agent-shell--set-session-speech-level
     shell-buffer
     (if reset
         'auto
       (emacsvox-agent-shell--next-speech-level
        (emacsvox-agent-shell--effective-speech-level shell-buffer))))))

(defun emacsvox-agent-shell--session-setting-speech
    (property label fallback)
  "Describe session PROPERTY using LABEL, or return FALLBACK."
  (if-let* ((state (emacsvox-agent-shell--header-state))
            (value (plist-get state property)))
      (format "%s %s." label value)
    fallback))

(defun emacsvox-agent-shell--session-setting-around
    (original-function arguments command property label fallback)
  "Call ORIGINAL-FUNCTION with ARGUMENTS and announce a successful change.
COMMAND identifies the interactive command.  PROPERTY, LABEL, and FALLBACK
describe the resulting session setting.  Agent Shell changes settings
asynchronously, so interactive feedback is added to its success callback and
reads the state only after Agent Shell has updated it."
  (if (not (ems-interactive-p command))
      (apply original-function arguments)
    (let ((original-callback (car arguments))
          (shell-buffer (current-buffer))
          (generation emacsvox-agent-shell--callback-generation)
          (emacsvox-agent-shell--setting-command-active t))
      (apply
       original-function
       (cons
        (lambda (&rest callback-arguments)
          (when original-callback
            (apply original-callback callback-arguments))
          (when (and (not emacsvox-agent-shell--setting-callback-active)
                     (emacsvox-agent-shell--callback-current-p shell-buffer generation))
            (with-current-buffer shell-buffer
              (emacsvox-agent-shell--notify-event
               (emacsvox-agent-shell--session-setting-speech
                property label fallback)
               (emacsvox-agent-shell--presentation-facts
                'agent-session 'agent-setting-changed)
               'select-object 'state-change))))
        (cdr arguments))))))

(defun emacsvox-agent-shell--set-session-model-around
    (original-function &rest arguments)
  "Announce an interactive model change after it succeeds."
  (emacsvox-agent-shell--session-setting-around
   original-function arguments 'agent-shell-set-session-model
   :model "Model" "Model changed."))

(defun emacsvox-agent-shell--set-session-mode-around
    (original-function &rest arguments)
  "Announce an interactive session mode change after it succeeds."
  (emacsvox-agent-shell--session-setting-around
   original-function arguments 'agent-shell-set-session-mode
   :mode "Session mode" "Session mode changed."))

(defun emacsvox-agent-shell--cycle-session-mode-around
    (original-function &rest arguments)
  "Announce an interactive session mode cycle after it succeeds."
  (emacsvox-agent-shell--session-setting-around
   original-function arguments 'agent-shell-cycle-session-mode
   :mode "Session mode" "Session mode changed."))

(defun emacsvox-agent-shell--viewport-submit-disposition ()
  "Return how a viewport prompt will be handled, or nil when unknown.
The public session status is sampled before submission because a successful
direct submission immediately changes it to busy."
  (condition-case nil
      (when-let* ((shell-buffer (emacsvox-agent-shell--session-buffer)))
        (pcase (agent-shell-status :shell-buffer shell-buffer)
          ((or 'busy 'blocked)
           ;; Observe the actual custom busy route during submission.
           nil)
          ('ready 'submitted)))
    (error nil)))

(defun emacsvox-agent-shell--viewport-submit-announcement
    (disposition keep-composing dismiss)
  "Describe viewport submission DISPOSITION and its composition outcome.
KEEP-COMPOSING means the cleared editor remains ready for another prompt.
DISMISS means the compose window is dismissed."
  (concat
   (pcase disposition
     ('queued "Prompt queued.")
     ('steered "Steering sent.")
     ('submitted "Prompt submitted.")
     (_ "Prompt sent."))
   (cond
    (keep-composing " Continue composing.")
    (dismiss " Compose window dismissed.")
    (t ""))))

(defvar emacsvox-agent-shell--viewport-submission nil
  "Dynamically bound disposition cell for the owning viewport send command.
Nested send helpers share this cell and must not announce independently.")

(defun emacsvox-agent-shell--prompt-enqueued-after (&rest _)
  "Record actual queueing during an interactive viewport submission."
  (when emacsvox-agent-shell--viewport-submission
    (setcar emacsvox-agent-shell--viewport-submission 'queued)))

(defun emacsvox-agent-shell--steering-sent-after (&rest _)
  "Record steering dispatch without claiming that the agent accepted it."
  (when emacsvox-agent-shell--viewport-submission
    (setcar emacsvox-agent-shell--viewport-submission 'steered)))

(defun emacsvox-agent-shell--viewport-compose-send-around
    (original-function &rest arguments)
  "Announce a prompt's actual submission route and where focus remains."
  (let* ((interactive-p
          (and (not emacsvox-agent-shell--viewport-submission)
               (or (ems-interactive-p 'agent-shell-viewport-compose-send)
                   (ems-interactive-p
                    'agent-shell-viewport-compose-send-override))))
         (keep-composing
          (and interactive-p (car arguments)))
         (dismiss
          (and interactive-p
               (not keep-composing)
               (boundp 'agent-shell-viewport-dismiss-on-send)
               agent-shell-viewport-dismiss-on-send))
         (emacsvox-agent-shell--viewport-submission
          (if interactive-p
              (list (emacsvox-agent-shell--viewport-submit-disposition))
            emacsvox-agent-shell--viewport-submission)))
    (prog1
        (apply original-function arguments)
      (when interactive-p
        (emacsvox-agent-shell--submit-text-feedback
         (emacsvox-agent-shell--viewport-submit-announcement
          (car emacsvox-agent-shell--viewport-submission)
          keep-composing dismiss)
         (emacsvox-agent-shell--presentation-facts
          'agent-prompt-editor 'agent-prompt-submitted nil
          (list :agent-prompt-disposition
                (or (car emacsvox-agent-shell--viewport-submission) 'sent)))
         'state-change
         (if keep-composing 'task-done 'close-object))))))

(defun emacsvox-agent-shell--viewport-compose-cancel-around
    (original-function &rest arguments)
  "Announce an accepted prompt composition cancellation."
  (let ((interactive-p
         (ems-interactive-p 'agent-shell-viewport-compose-cancel))
        (viewport-buffer (current-buffer))
        (original-mode major-mode))
    (prog1
        (apply original-function arguments)
      (when (and interactive-p
                 (or (not (buffer-live-p viewport-buffer))
                     (not (eq (current-buffer) viewport-buffer))
                     (not
                      (eq
                       (buffer-local-value 'major-mode viewport-buffer)
                       original-mode))))
        (emacsvox-agent-shell--submit-text-feedback
         "Prompt composition cancelled."
         (emacsvox-agent-shell--presentation-facts
          'agent-prompt-editor 'agent-prompt-cancelled)
         'state-change 'close-object)))))

(provide 'emacsvox-agent-shell-interaction)

;;; emacsvox-agent-shell-interaction.el ends here

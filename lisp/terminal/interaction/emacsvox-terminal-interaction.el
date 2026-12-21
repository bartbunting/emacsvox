;;; emacsvox-terminal-interaction.el --- Coordinate terminal interactions  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, Audio Desktop, terminals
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

;; Keep one owner for delivered multiplexer input and profile changes.
;; Let the display readers propose controls before deciding which application
;; can interpret a change or the next key.

;;; Code:

(require 'emacsvox-terminal-mux)
(require 'emacsvox-terminal-activity)
(require 'emacsvox-terminal-completion)
(require 'emacsvox-terminal-deletion)
(eval-when-compile (require 'cl-lib))

(defvar-local emacsvox-terminal--profile-suspended nil
  "Wait for fresh profile evidence after the active terminal window changes.")

(defvar-local emacsvox-terminal--mux-prefix nil
  "Generation and path through the window receiving a multiplexer prefix.")

(defvar-local emacsvox-terminal--mux-request nil
  "Most recent delivered action in a recognised multiplexer window.")

(defvar-local emacsvox-terminal--profile-choice 'automatic
  "Follow the active display or temporarily select an input profile.")

(defvar-local emacsvox-terminal--profile-scope 0
  "Identity of the pane or application to which a menu choice applies.")

(defvar-local emacsvox-terminal--unzoomed-location nil
  "Last pane geometry before zoom, without terminal text or window titles.")

(defvar-local emacsvox-terminal--profile-caller nil
  "Detected profile and any known fingerprints of its calling shell.
Keep this through a Terminal override.  Omit the prompt and command.")

(defvar-local emacsvox-terminal--pending-profile-origin nil
  "Effective reader before the first profile change in this update burst.")

(defconst emacsvox-terminal--quiescence-maximum-delay 0.25
  "Maximum seconds a continuous terminal update burst may postpone classification.")

(defun emacsvox-terminal--mux-current-request ()
  "Return this terminal's most recent action while it can still explain a redraw."
  (when (and emacsvox-terminal--mux-request
             (<= (float-time) (plist-get emacsvox-terminal--mux-request :deadline)))
    emacsvox-terminal--mux-request))

(defun emacsvox-terminal--take-mux-request (&optional discard-prefix)
  "Consume the current request, dropping its prefix too on DISCARD-PREFIX."
  (prog1 (emacsvox-terminal--mux-current-request)
    (setq emacsvox-terminal--mux-request nil)
    (when discard-prefix (setq emacsvox-terminal--mux-prefix nil))))

(defun emacsvox-terminal--keep-opening-hint (request reason)
  "Keep the opening hint for REQUEST after acknowledging it with REASON."
  (when-let* ((hint (emacsvox-terminal--mux-opening-hint request reason)))
    (setq emacsvox-terminal--mux-request hint)))

(defun emacsvox-terminal--mux-input-ready-p (count)
  "Whether a single delivered multiplexer input of COUNT copies can be followed."
  (and (equal count 1)
       (or emacsvox-terminal--alternate-screen-output emacsvox-terminal--alternate-screen-editing)
       (not (or emacsvox-terminal--interpretation-paused emacsvox-terminal--secure-input-active-p
                emacsvox-terminal--paste-echo (emacsvox-terminal--protected-row-p)))
       (emacsvox-terminal--foreground-p) (emacsvox-terminal--following-live-p)))

(defun emacsvox-terminal--mux-deadline (wait)
  "Allow one final redraw after the optional Screen timer expires at WAIT."
  (max (+ (float-time) emacsvox-terminal--navigation-timeout) (+ (or wait 0) 0.2)))

(defun emacsvox-terminal--mux-control-key (control event action count)
  "Remember EVENT sent to CONTROL for a verified edit or navigation.
ACTION identifies a deletion or submission of COUNT keys.  Never
record a confirmation answer as field input."
  (when (emacsvox-terminal--mux-input-ready-p count)
    (let* ((tool (plist-get control :tool))
           (intent (emacsvox-terminal--mux-control-action control event))
           (wait (plist-get intent :wait-until))
           (label (plist-get intent :label))
           (next (plist-get intent :next))
           (field (and emacsvox-terminal--alternate-screen-editing (plist-get control :field)))
           (operation
            (when field
              (cond
               ((memq event '(left ?\C-b home ?\C-a)) 'left)
               ((memq event '(right ?\C-f end ?\C-e)) 'right)
               ((memq action emacsvox-terminal--deletion-actions) 'edit)
               ((and (not action) (characterp event) (>= event 32)
                     (emacsvox-terminal--record-input event)) 'edit)))))
      (unless (and (eq operation 'edit) (not action)) (emacsvox-terminal--take-input-echo))
      ;; A delivered key can change what the next key means without
      ;; changing a cell.  Preserve the original control for comparison.
      (unless (eq next control)
        (emacsvox-terminal--refine-view :mux-control next))
      (setq emacsvox-terminal--mux-request
            (list :tool tool :key event :control control :label label :operation operation
                  :parents (plist-get control :parents)
                  :edit action :count count :serial emacsvox-terminal--update-serial :partial nil :wait-until wait
                  :deadline (emacsvox-terminal--mux-deadline wait))))))

(defun emacsvox-terminal--notice-motion (event count)
  "Defer a single delivered movement EVENT while a notice holds the cursor.
Ignore repeated input of COUNT copies, text entry and prefix keys."
  (when-let* ((prior (plist-get emacsvox-terminal--screen-snapshot :mux-control))
              ((eq (plist-get prior :kind) 'notice)) ((plist-get prior :return-point))
              ((emacsvox-terminal--mux-input-ready-p count))
              ((or (memq event '(up down left right C-left C-right))
                   (memq event (if-let* ((profile (emacsvox-terminal--profile-reader)))
                                   (plist-get profile :motions)
                                 '(?\C-p ?\C-n))))))
    (setq emacsvox-terminal--mux-request
          (list :motion event :profile emacsvox-eat-application-profile
                :tool (plist-get prior :tool) :parents (plist-get prior :parents)
                :deadline (+ (float-time) emacsvox-terminal--navigation-timeout)))))

(defun emacsvox-terminal--resume-notice-motion (prior before new outer)
  "Read motion when NEW and OUTER restore PRIOR's window from BEFORE."
  (when-let* ((request (emacsvox-terminal--mux-current-request))
              (event (plist-get request :motion))
              ((eq (plist-get request :profile) emacsvox-eat-application-profile))
              ((emacsvox-terminal--mux-input-ready-p 1))
              (old (emacsvox-terminal--mux-resume-motion prior before new outer))
              ((or (not (emacsvox-terminal--profile-reader))
                   (and (emacsvox-terminal--profile-call :visible old) (emacsvox-terminal--profile-call :visible new)))))
    (setq emacsvox-terminal--mux-request nil)
    (if (emacsvox-terminal--profile-reader)
        (progn
          (setq emacsvox-terminal--profile-suspended nil)
          (emacsvox-terminal--profile-call :interpret event 1 old))
      (emacsvox-terminal--record-navigation-intent
       (emacsvox-terminal--navigation-direction event) (emacsvox-terminal--input-navigation-unit event 1) old))
    old))

(defun emacsvox-terminal--track-mux-command (request now)
  "Assign REQUEST to this update and allow time for a redraw from NOW."
  (let ((wait (plist-get request :wait-until)))
    ;; A new shell can take longer to start than a typical redraw.
    (when (eq (plist-get request :command) 'create)
      (setq wait (max (or wait 0) (+ now emacsvox-terminal--quiescence-maximum-delay))))
    (setq emacsvox-terminal--mux-request
          (append (plist-put request :wait-until wait)
                  (list :serial emacsvox-terminal--update-serial :deadline (emacsvox-terminal--mux-deadline wait))))))

(defun emacsvox-terminal--mux-pane-key (event count)
  "Track a delivered EVENT with COUNT copies without sending a second key."
  (let ((prefix emacsvox-terminal--mux-prefix))
    (setq emacsvox-terminal--mux-prefix nil)
    (when-let* (((or prefix (emacsvox-terminal--mux-prefix-tool event)))
                ((emacsvox-terminal--mux-input-ready-p count))
                (now (float-time))
                (route (emacsvox-terminal--mux-key
                        event prefix emacsvox-terminal--generation emacsvox-terminal--screen-snapshot
                        emacsvox-terminal--outer-screen now)))
      (setq emacsvox-terminal--mux-prefix (plist-get route :prefix))
      (when-let* ((key (plist-get route :forward)))
        (emacsvox-terminal--mux-control-key (plist-get route :control) key (emacsvox-terminal--raw-input-action key) count))
      (when-let* ((request (plist-get route :request)))
        (emacsvox-terminal--track-mux-command request now))
      t)))

(defun emacsvox-terminal--accept-profile-key (event count screen)
  "Give a delivered EVENT with COUNT to the profile that owned SCREEN."
  (unless emacsvox-terminal--profile-suspended
    (emacsvox-terminal--profile-call :interpret event count screen)))

(defun emacsvox-terminal--delivered-control-key (event action count)
  "Follow delivered EVENT and ACTION with COUNT through the visible levels.
Return the path to settle even if this control produces no redraw."
  (unless (emacsvox-terminal--mux-pane-key event count)
    (if-let* ((control (emacsvox-terminal--mux-input-control emacsvox-terminal--screen-snapshot)))
        (emacsvox-terminal--mux-control-key control event action count)
      ;; A confirmed prefix consumes its key without changing the display.
      ;; Only the level that received the key can claim its next redraw.
      (unless (emacsvox-terminal--notice-motion event count)
        (emacsvox-terminal--commit-input))))
  (cond
   ((plist-get emacsvox-terminal--mux-request :origin) (emacsvox-terminal--mux-path emacsvox-terminal--mux-request))
   ((plist-get emacsvox-terminal--mux-request :label) (emacsvox-terminal--mux-path (plist-get emacsvox-terminal--mux-request :control)))))

(defun emacsvox-terminal--speak-field-motion (before after direction)
  "Read the character reached from BEFORE to AFTER in DIRECTION."
  (when-let* ((field (plist-get after :field))
              ((equal field (plist-get before :field)))
              ((equal (plist-get before :heading) (plist-get after :heading)))
              (from (plist-get before :point)) (to (plist-get after :point))
              ((if (eq direction 'left) (< to from) (> to from))))
    (emacsvox-terminal--cancel-activity-action)
    (emacsvox-terminal--diagnose-output 'presentation-selected 'input-movement)
    (if (< to (length field))
        (emacsvox-speak-this-char (aref field to))
      (emacsvox-terminal--submit
       "End of field" (emacsvox-terminal--facts 'command-input 'focus-entered 'command-navigation
                                             '(:command-input-origin current))
       'navigation nil 'replaceable (emacsvox-terminal--delivery-key 'main-navigation)))))

(defun emacsvox-terminal--speak-field-change (old new)
  "Confirm an input echo between the active fields of OLD and NEW.
The surrounding list and preview may have changed independently."
  (let ((control (plist-get new :mux-control)))
    (when-let* ((action (if control (emacsvox-terminal--mux-current-request) emacsvox-terminal--activity-action))
                (operation (plist-get action :operation))
                ((memq operation '(left right edit)))
                ((< (float-time) (plist-get action :deadline)))
                (before (cond (control (plist-get action :control))
                              (emacsvox-terminal--recent-input (plist-get action :before))
                              (t (plist-get old :activity))))
                (after (or control (plist-get new :activity)))
                ((if control
                     (and emacsvox-terminal--alternate-screen-editing
                          (eq (plist-get before :kind) (plist-get after :kind)))
                   (or (plist-get after :direct) (emacsvox-terminal--alternate-editing-p))))
                ((emacsvox-terminal--foreground-p)) ((emacsvox-terminal--following-live-p))
                (a (plist-get before :field)) (b (plist-get after :field))
                (left (plist-get before :point)) (right (plist-get after :point)))
      (cond
       ((memq operation '(left right))
        (emacsvox-terminal--speak-field-motion before after operation))
       ((not (equal a b))
        ;; A field can start with its whole value selected. Verify the
        ;; replacement as an insertion at zero, including the usual
        ;; digest check for keys that arrived together.
        (if (and (plist-get before :replace-field) (plist-get after :replace-field)
                 (plist-get before :selection-id)
                 (equal (plist-get before :selection-id) (plist-get after :selection-id))
                 emacsvox-terminal--recent-input (not (plist-get action :edit))
                 (= left (length a)) (= right (length b))
                 (<= 1 right (nth 4 emacsvox-terminal--recent-input)))
            (emacsvox-terminal--verify-field-edit action after "" b 0 right)
          (emacsvox-terminal--verify-field-edit action after a b left right)))))))

(defun emacsvox-terminal--record-field-echo (action partial)
  "Retain a PARTIAL echo only for the application or control owning ACTION."
  (if (eq action emacsvox-terminal--mux-request)
      (setf (plist-get action :partial) partial)
    (emacsvox-terminal--record-action-evidence action (list :partial partial))))

(defun emacsvox-terminal--verify-field-edit (action after a b left right)
  "Check ACTION against field AFTER, from A at LEFT to B at RIGHT."
  (let* ((input emacsvox-terminal--recent-input)
         (edit (plist-get action :edit))
         (size (- (length a) (length b)))
         (added (- right left))
         (partial (and input (not edit) (< 0 added (nth 4 input)) (= added (- size))
                       (equal a (concat (substring b 0 left) (substring b right))))))
    ;; A split echo keeps the original fingerprint and deadline.
    (unless partial (emacsvox-terminal--take-input-echo))
    (emacsvox-terminal--record-field-echo action partial)
    (cond
     (partial nil)
     ((and input (not edit) (> added 0) (= added (- size))
           (= (car input) emacsvox-terminal--generation)
           (<= added emacsvox-terminal--maximum-echo-keys) (= added (nth 4 input))
           (equal a (concat (substring b 0 left) (substring b right)))
           (eq (aref b (1- right)) (cadr input))
           (equal (nth 3 input)
                  (seq-reduce #'emacsvox-terminal--extend-input-digest (substring b left (1- right)) nil)))
      (let ((feedback (emacsvox-terminal--typing-feedback (substring b 0 right) left)))
        (when (or (plist-get action :control) (emacsvox-terminal--reader-property after :field-feedback))
          (emacsvox-terminal--cancel-activity-action)
          (when (or feedback emacsvox-character-echo)
            (emacsvox-terminal--diagnose-output 'presentation-selected 'typing)))
        (if feedback
            (emacsvox-terminal--submit
             feedback (emacsvox-terminal--facts 'command-input 'object-changed nil '(:command-input-origin current))
             'edit nil 'replaceable (emacsvox-terminal--delivery-key 'word))
          (when emacsvox-character-echo (emacsvox-speak-this-char (cadr input))))))
     ((and (> size 0) (memq edit emacsvox-terminal--deletion-actions)
           (if (memq edit '(backspace backward-kill)) (= left (+ right size)) (= left right))
           (equal b (concat (substring a 0 right) (substring a (+ right size)))))
      (when (or (plist-get action :control) (emacsvox-terminal--reader-property after :field-feedback))
        (emacsvox-terminal--cancel-activity-action)
        (emacsvox-terminal--diagnose-output 'presentation-selected 'deletion))
      (emacsvox-terminal--present-removed-text
       (substring a right (+ right size)) (list :action edit :count (plist-get action :count)))))))

(defun emacsvox-terminal--input-response (&optional view after-input)
  "Classify the response expected from the active input or a change of VIEW.
AFTER-INPUT is the pending burst's marker for prior input."
  (emacsvox-terminal--pending-response
   emacsvox-terminal--activity-action emacsvox-terminal--alternate-submission
   (or view
       (cond
        ((emacsvox-terminal--completion-current-p) 'completion)
        (emacsvox-terminal--deletion-intent 'deletion)
        ((emacsvox-terminal--check-navigation
          (or emacsvox-terminal--recent-navigation-intent
              emacsvox-terminal--pending-navigation-intent)) 'navigation)
        (emacsvox-terminal--recent-input 'typing)
        ((plist-get (emacsvox-terminal--profile-evidence) :input) 'editor)))
   after-input))

(defun emacsvox-terminal--cancel-terminal-action ()
  "Forget local input awaiting a result, preserving independent output."
  (emacsvox-terminal--profile-call :cancel)
  (emacsvox-terminal--interrupt-activity-action)
  (emacsvox-terminal--cancel-submission)
  (emacsvox-terminal--cancel-completion)
  (emacsvox-terminal--cancel-deletion)
  (setq emacsvox-terminal--mux-prefix nil)
  (emacsvox-terminal--reset-editing))

(defun emacsvox-terminal--consume-motion-notice (mux)
  "Consume the movement answered by MUX, ignoring stale repeated notices."
  (when (and (plist-get mux :motion)
             (or (eq (plist-get mux :motion) 'new)
                 (and emacsvox-terminal--recent-input
                      (<= (float-time) (caddr emacsvox-terminal--recent-input)))
                 (plist-get (emacsvox-terminal--profile-evidence) :input)))
    (emacsvox-terminal--cancel-terminal-action)
    t))

(defun emacsvox-terminal--observe-pane-change (old before new outer)
  "Track zoom and report whether NEW in OUTER left the pane in OLD and BEFORE."
  (let ((change (emacsvox-terminal--mux-pane-change
                 old before new outer emacsvox-terminal--unzoomed-location (emacsvox-terminal--mux-current-request))))
    (setq emacsvox-terminal--unzoomed-location (plist-get change :unzoomed))
    (plist-get change :left)))

(defun emacsvox-terminal--position-text (change previous screen)
  "Add a reader change since PREVIOUS to the position in CHANGE on SCREEN.
Keep titles intact.  Avoid repeating a title that already names the reader."
  (let* ((text (cadr change))
         (label (when (and previous (not (eq previous emacsvox-eat-application-profile))
                           (emacsvox-terminal--mux-position-p (car change)))
                  (cond ((plist-get (emacsvox-terminal--profile-reader) :name))
                        ((plist-get (plist-get screen :reader-field) :label))
                        ((or (emacsvox-terminal--alternate-prompt screen)
                             (emacsvox-terminal--shell-editing-row-p screen)) "Shell")))))
    (if (and label (not (member (downcase label) (split-string (downcase text) ", "))))
        (concat text ", " label)
      text)))

(defun emacsvox-terminal--automatic-profile (screen)
  "Choose an input reader from a newly exposed application in SCREEN."
  (or (and (plist-get screen :alternate-screen)
           (not (or emacsvox-terminal--secure-input-active-p
                    (emacsvox-terminal--protected-row-p) emacsvox-terminal--paste-echo
                    (plist-get screen :mux-control) (plist-get screen :activity) (plist-get screen :reply-question)
                    (plist-get screen :reader-hint)
                    (memq (caar (plist-get screen :layout)) '(multiplexer uncertain))))
           (emacsvox-terminal--detect-profile screen))
      'terminal))

(defun emacsvox-terminal--profile-returned-p (screen prompt &optional override)
  "Check SCREEN and PROMPT for a return to the shell.
During a Terminal OVERRIDE ask the reader that detected the launch."
  (when-let* ((profile (if override (plist-get emacsvox-terminal--profile-caller :profile)
                         emacsvox-eat-application-profile))
              (check (plist-get (emacsvox-terminal--profile-reader profile) :return)))
    (funcall check screen prompt (float-time) emacsvox-terminal--profile-caller override)))

(defun emacsvox-terminal--follow-application (old new)
  "Follow a newly visible profile or a return to the shell from OLD to NEW."
  (let ((profile (emacsvox-terminal--automatic-profile new)))
    (cond
     ((not (eq profile 'terminal))
      (unless emacsvox-terminal--profile-caller
        (setq emacsvox-terminal--profile-caller
              (append
               (list :profile profile)
               (when-let* (((eq (plist-get emacsvox-terminal--activity-action :operation) 'launch))
                           (launch (plist-get emacsvox-terminal--activity-action :before))
                           ((not (plist-get launch :direct)))
                           (caller (plist-get launch :parent))
                           ((emacsvox-terminal--same-window-p (plist-get launch :area) (emacsvox-terminal--application-area new))))
                 (list :row (plist-get caller :row) :fingerprint (plist-get caller :fingerprint)
                       :prompt-hash (secure-hash 'sha256 (plist-get caller :prompt)))))))
      (when (eq emacsvox-terminal--profile-choice 'automatic) (emacsvox-terminal--activate-profile profile)))
     ((and (eq emacsvox-terminal--profile-choice 'terminal)
           (not (plist-get new :mux-control)) (emacsvox-terminal--alternate-prompt new)
           (or (plist-get new :activity-exit)
               (and (plist-get old :activity) (not (plist-get new :activity)))
               (emacsvox-terminal--profile-returned-p new nil 'override)))
      (emacsvox-terminal--leave-application)))))

(defun emacsvox-terminal--activate-profile (profile)
  "Give PROFILE the next input without carrying keys between readers."
  (unless (and (eq profile emacsvox-eat-application-profile) (not emacsvox-terminal--profile-suspended))
    (emacsvox-terminal--profile-call :reset)
    ;; Recognising the editor completes the launch.  Interrupting it
    ;; instead would suppress the first announcement.
    (when (eq (plist-get emacsvox-terminal--activity-action :operation) 'launch)
      (emacsvox-terminal--cancel-activity-action))
    (emacsvox-terminal--cancel-terminal-action)
    (emacsvox-terminal--reset-feedback 'profile)
    (setq emacsvox-terminal--profile-suspended nil
          emacsvox-eat-application-profile profile)))

(defun emacsvox-terminal--set-application-profile (choice)
  "Apply CHOICE here and return a visible prompt that needs an answer."
  (when (and (emacsvox-terminal--profile-reader) (not emacsvox-terminal--profile-caller))
    (setq emacsvox-terminal--profile-caller (list :profile emacsvox-eat-application-profile)))
  (unless (and (eq choice 'automatic) (eq emacsvox-terminal--profile-choice 'automatic))
    (setq emacsvox-terminal--profile-choice choice
          emacsvox-terminal--pending-profile-origin nil)
    (emacsvox-terminal--activate-profile
     (if (eq choice 'automatic) (emacsvox-terminal--automatic-profile emacsvox-terminal--screen-snapshot) choice)))
  (when (and (emacsvox-terminal--profile-reader) (not emacsvox-terminal--secure-input-active-p))
    (when-let* ((prompt (emacsvox-terminal--profile-call :entry emacsvox-terminal--screen-snapshot)))
      (emacsvox-terminal--retain-status prompt))))

(defun emacsvox-terminal--leave-application ()
  "End any override and forget the previous application's input."
  (setq emacsvox-terminal--profile-scope (1+ emacsvox-terminal--profile-scope)
        emacsvox-terminal--profile-choice 'automatic
        emacsvox-terminal--unzoomed-location nil
        emacsvox-terminal--profile-caller nil)
  (emacsvox-terminal--activate-profile 'terminal))

(defun emacsvox-terminal--leave-display (old before new outer prefix)
  "Reconsider input ownership moving from OLD in BEFORE to NEW in OUTER.
Restore PREFIX only if it still belongs to the exposed window."
  (let ((prior (plist-get old :mux-control)))
    ;; Screen can uncover a caption on the prefix itself.
    (when (and prefix (eq (plist-get prior :kind) 'notice)
               (emacsvox-terminal--mux-prefix-current-p prefix emacsvox-terminal--generation (emacsvox-terminal--window-locations new outer)))
      (setq emacsvox-terminal--mux-prefix prefix)))
  (cond
   ((and (not (plist-get new :mux-control)) (emacsvox-terminal--observe-pane-change old before new outer))
    (emacsvox-terminal--leave-application))
   ((emacsvox-terminal--profile-reader)
    (emacsvox-terminal--profile-call :reset)
    (setq emacsvox-terminal--profile-suspended t))))

(defun emacsvox-terminal--resume-profile (prior new outer)
  "Resume a suspended profile only when NEW and OUTER confirm its destination.
A control in PRIOR could have covered the ruler.  A manual choice
survives a zoom in its own pane."
  (when (and emacsvox-terminal--profile-suspended (not (plist-get new :mux-control))
             (or prior
                 (and (eq emacsvox-terminal--profile-choice emacsvox-eat-application-profile) (emacsvox-terminal--window-locations new outer))
                 (emacsvox-terminal--profile-call :visible new)))
    (setq emacsvox-terminal--profile-suspended nil)
    t))

(defun emacsvox-terminal--prepare-profile (old new navigation)
  "Release the old profile and its NAVIGATION on a return from OLD to NEW.
An editor can exit even when its terminal is in the background."
  (when (and (plist-get old :alternate-screen) (not (plist-get new :alternate-screen))
             (not (plist-get (emacsvox-terminal--profile-evidence) :temporary)))
    (emacsvox-terminal--leave-application)
    (setq navigation nil))
  (when (and (emacsvox-terminal--profile-reader)
             (not (and (emacsvox-terminal--foreground-p) (emacsvox-terminal--following-live-p))))
    (emacsvox-terminal--profile-call :reset))
  navigation)

(defun emacsvox-terminal--discard-obscured-input (old new prior navigation)
  "Cancel outstanding input when NEW loses the caption identified in OLD.
Keep resize recovery evidence.  A control in PRIOR or NEW can hide a
caption without covering the program permanently."
  (when (and (eq emacsvox-eat-application-profile 'terminal)
             (or emacsvox-terminal--alternate-submission emacsvox-terminal--completion-snapshot
                 emacsvox-terminal--activity-action
                 emacsvox-terminal--deletion-intent emacsvox-terminal--pending-navigation-intent
                 emacsvox-terminal--input-start-row emacsvox-terminal--recent-input navigation))
    ;; An initial clear can erase the caption before the application
    ;; appears.  Allow the next frame to identify the program independently.
    (when (and (eq (plist-get emacsvox-terminal--activity-action :operation) 'launch)
               (equal (plist-get old :size) (plist-get new :size))
               (not (or prior (plist-get new :mux-control)
                        (plist-get (emacsvox-terminal--application-area new) :window))))
      (emacsvox-terminal--cancel-activity-action))
    ;; A resize can hide the caption before the application sees its
    ;; new dimensions.  This alone does not establish a window switch.
    (let ((detail (unless (equal (plist-get old :size) (plist-get new :size))
                    (emacsvox-terminal--interruption-detail 'resize (emacsvox-terminal--input-response)))))
      (emacsvox-terminal--cancel-terminal-action)
      (if detail
          (emacsvox-terminal--diagnose-output 'discarded 'interrupted detail)
        (emacsvox-terminal--diagnose-output 'discarded 'layout-obscured)))
    (emacsvox-terminal--forget-input-row)
    t))

(defun emacsvox-terminal--reader-update (old new navigation boundary prior)
  "Return (VIEW . MOTION) after assigning NEW and NAVIGATION to a reader.
OLD is the comparison view after applying BOUNDARY.  PRIOR is the control
from the previous display, even when the comparison starts afresh."
  ;; The original shell cannot own a pane. A deferred announcement
  ;; also expires when its display closes before drawing a layout.
  (when (and (eq (plist-get emacsvox-terminal--activity-action :operation) 'launch)
             (or (eq boundary 'enter)
                 (and (plist-get emacsvox-terminal--activity-action :entry)
                      (not (plist-get new :alternate-screen)))))
    (emacsvox-terminal--cancel-activity-action))
  (setq new (emacsvox-terminal--track-activity old new))
  (when (and (eq boundary 'obscured)
             (emacsvox-terminal--discard-obscured-input old new prior navigation))
    (setq navigation nil))
  (setq navigation (emacsvox-terminal--navigation-for-update old new navigation))
  (when (eq emacsvox-eat-application-profile 'terminal)
    (setq new (emacsvox-terminal--observe-activity old new (emacsvox-terminal--automatic-eligible-p)))
    (when-let* ((question (emacsvox-terminal--continue-question
                           old new emacsvox-terminal--alternate-submission)))
      (setq new (plist-put new :reply-question question)))
    (when (or (emacsvox-terminal--capturing-activity new) (plist-get new :activity-exit))
      ;; A partial-height list or field can repaint the main grid.
      ;; Its content belongs to the application, including the last redraw.
      (emacsvox-terminal--clear-collected-output)
      (setq navigation nil)
      (emacsvox-terminal--take-navigation)
      (unless (plist-get old :activity)
        (emacsvox-terminal--cancel-completion)
        (emacsvox-terminal--cancel-deletion)
        (emacsvox-terminal--take-input-echo)))
    (emacsvox-terminal--follow-application old new)
    (when (emacsvox-terminal--profile-reader) (setq navigation nil)))
  (cons new navigation))

(defun emacsvox-terminal--remember-profile-change (previous origin)
  "Remember PREVIOUS for a change of reader or move from ORIGIN."
  (when (and (not (eq previous emacsvox-eat-application-profile))
             (or (emacsvox-terminal--profile-reader) origin)
             (emacsvox-terminal--automatic-eligible-p))
    (setq emacsvox-terminal--pending-profile-origin previous)))

(defun emacsvox-terminal--take-profile-origin ()
  "Consume any change of profile associated with the current burst."
  (prog1 emacsvox-terminal--pending-profile-origin (setq emacsvox-terminal--pending-profile-origin nil)))

(defun emacsvox-terminal--forget-interaction (reset)
  "Forget covered controls and caller evidence on protected input or RESET."
  (emacsvox-terminal--take-mux-request 'discard-prefix)
  (emacsvox-terminal--take-profile-origin)
  (setq emacsvox-terminal--unzoomed-location nil
        emacsvox-terminal--profile-caller nil)
  (when reset
    (setq emacsvox-eat-application-profile 'terminal
          emacsvox-terminal--profile-choice 'automatic
          emacsvox-terminal--profile-suspended nil)))

(provide 'emacsvox-terminal-interaction)
;;; emacsvox-terminal-interaction.el ends here

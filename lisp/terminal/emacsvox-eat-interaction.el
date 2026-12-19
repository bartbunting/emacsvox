;;; emacsvox-eat-interaction.el --- Coordinate terminal interactions  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop eat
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

(require 'emacsvox-eat-mux)
(require 'emacsvox-eat-activity)
(require 'emacsvox-eat-completion)
(require 'emacsvox-eat-deletion)
(eval-when-compile (require 'cl-lib))

(defvar-local emacsvox-eat--profile-suspended nil
  "Wait for fresh profile evidence after the active terminal window changes.")

(defvar-local emacsvox-eat--mux-prefix nil
  "Generation and path through the window receiving a multiplexer prefix.")

(defvar-local emacsvox-eat--mux-request nil
  "Most recent delivered action in a recognised multiplexer window.")

(defvar-local emacsvox-eat--profile-choice 'automatic
  "Follow the active display or temporarily select an input profile.")

(defvar-local emacsvox-eat--profile-scope 0
  "Identity of the pane or application to which a menu choice applies.")

(defvar-local emacsvox-eat--unzoomed-location nil
  "Last pane geometry before zoom, without terminal text or window titles.")

(defvar-local emacsvox-eat--profile-caller nil
  "Detected profile and any known fingerprints of its calling shell.
Keep this through a Terminal override.  Omit the prompt and command.")

(defvar-local emacsvox-eat--pending-profile-origin nil
  "Effective reader before the first profile change in this update burst.")

(defconst emacsvox-eat--quiescence-maximum-delay 0.25
  "Maximum seconds a continuous EAT update burst may postpone classification.")

(defun emacsvox-eat--mux-current-request ()
  "Return this terminal's most recent action while it can still explain a redraw."
  (when (and emacsvox-eat--mux-request
             (<= (float-time) (plist-get emacsvox-eat--mux-request :deadline)))
    emacsvox-eat--mux-request))

(defun emacsvox-eat--take-mux-request (&optional discard-prefix)
  "Consume the current request, dropping its prefix too on DISCARD-PREFIX."
  (prog1 (emacsvox-eat--mux-current-request)
    (setq emacsvox-eat--mux-request nil)
    (when discard-prefix (setq emacsvox-eat--mux-prefix nil))))

(defun emacsvox-eat--keep-opening-hint (request reason)
  "After acknowledging REQUEST with REASON, allow a delayed control to open."
  (pcase reason
    ('tmux-request
     (setq emacsvox-eat--mux-request
           (emacsvox-eat--tmux-opening-hint request (caar (plist-get request :origin)))))
    ('screen-request
     (setq emacsvox-eat--mux-request (emacsvox-eat--gnu-screen-opening-hint request)))))

(defun emacsvox-eat--mux-input-ready-p (count)
  "Whether a single delivered multiplexer input of COUNT copies can be followed."
  (and (equal count 1)
       (or emacsvox-eat--alternate-screen-output emacsvox-eat--alternate-screen-editing)
       (not (or emacsvox-eat--interpretation-paused emacsvox-eat--secure-input-active-p
                emacsvox-eat--paste-echo (eq emacsvox-eat--output-skip-row-p 'protected)))
       (emacsvox-eat--foreground-p) (emacsvox-eat--following-live-p)))

(defun emacsvox-eat--mux-deadline (wait)
  "Allow one final redraw after the optional Screen timer expires at WAIT."
  (max (+ (float-time) emacsvox-eat--navigation-timeout) (+ (or wait 0) 0.2)))

(defun emacsvox-eat--mux-control-key (control event action count)
  "Remember EVENT sent to CONTROL for a verified edit or navigation.
ACTION identifies a deletion or submission of COUNT keys.  Never
record a confirmation answer as field input."
  (when (emacsvox-eat--mux-input-ready-p count)
    (let* ((tool (plist-get control :tool))
           (intent (if (eq tool 'screen)
                       (emacsvox-eat--gnu-screen-control-action control event)
                     (emacsvox-eat--tmux-control-action control event)))
           (wait (plist-get intent :wait-until))
           (label (plist-get intent :label))
           (next (plist-get intent :next))
           (field (and emacsvox-eat--alternate-screen-editing (plist-get control :field)))
           (operation
            (when field
              (cond
               ((memq event '(left ?\C-b home ?\C-a)) 'left)
               ((memq event '(right ?\C-f end ?\C-e)) 'right)
               ((memq action emacsvox-eat--deletion-actions) 'edit)
               ((and (not action) (characterp event) (>= event 32)
                     (emacsvox-eat--record-input event)) 'edit)))))
      (unless (and (eq operation 'edit) (not action)) (emacsvox-eat--take-input-echo))
      ;; A delivered key can change what the next key means without
      ;; changing a cell.  Preserve the original control for comparison.
      (unless (eq next control)
        (emacsvox-eat--refine-view :mux-control next))
      (setq emacsvox-eat--mux-request
            (list :tool tool :key event :control control :label label :operation operation
                  :parents (plist-get control :parents)
                  :edit action :count count :serial emacsvox-eat--update-serial :partial nil :wait-until wait
                  :deadline (emacsvox-eat--mux-deadline wait))))))

(defun emacsvox-eat--mux-input-control ()
  "Return the visible control that consumes ordinary input, if any."
  (let ((control (plist-get emacsvox-eat--screen-snapshot :mux-control)))
    (unless (memq (plist-get control :kind) '(notice blank)) control)))

(defun emacsvox-eat--notice-motion (event count)
  "Defer a single delivered movement EVENT while a notice holds the cursor.
Ignore repeated input of COUNT copies, text entry and prefix keys."
  (when-let* ((prior (plist-get emacsvox-eat--screen-snapshot :mux-control))
              ((eq (plist-get prior :kind) 'notice)) ((plist-get prior :return-point))
              ((emacsvox-eat--mux-input-ready-p count))
              ((or (memq event '(up down left right C-left C-right))
                   (memq event (if-let* ((profile (emacsvox-eat--profile-reader)))
                                   (plist-get profile :motions)
                                 '(?\C-p ?\C-n))))))
    (setq emacsvox-eat--mux-request
          (list :motion event :profile emacsvox-eat-application-profile
                :tool (plist-get prior :tool) :parents (plist-get prior :parents)
                :deadline (+ (float-time) emacsvox-eat--navigation-timeout)))))

(defun emacsvox-eat--resume-notice-motion (prior before new outer)
  "Read motion when NEW and OUTER restore PRIOR's window from BEFORE."
  (when-let* ((request (emacsvox-eat--mux-current-request))
              (event (plist-get request :motion))
              ((eq (plist-get request :profile) emacsvox-eat-application-profile))
              ((emacsvox-eat--mux-input-ready-p 1))
              (old (emacsvox-eat--gnu-screen-resume prior before new outer))
              ((or (not (emacsvox-eat--profile-reader))
                   (and (emacsvox-eat--profile-call :visible old) (emacsvox-eat--profile-call :visible new)))))
    (setq emacsvox-eat--mux-request nil)
    (if (emacsvox-eat--profile-reader)
        (progn
          (setq emacsvox-eat--profile-suspended nil)
          (emacsvox-eat--profile-call :interpret event 1 old))
      (emacsvox-eat--record-navigation-intent
       (emacsvox-eat--navigation-direction event) (emacsvox-eat--input-navigation-unit event 1) old))
    old))

(defconst emacsvox-eat--mux-prefix-keys '((?\C-a . screen) (?\C-b . tmux))
  "Default prefix events and the programs that consume them.")

(defun emacsvox-eat--mux-claim-prefix (tool available start)
  "Track a prefix for the first TOOL in AVAILABLE at or below START."
  (when-let* (((< start (length available)))
              (level (cl-position tool available :key #'caar :start start)))
    (setq emacsvox-eat--mux-prefix
          (cons emacsvox-eat--generation (seq-take available (1+ level))))))

(defun emacsvox-eat--mux-prefix-command (binding event path parents)
  "Remember BINDING for EVENT on PATH below PARENTS until the display settles."
  (let* ((screen emacsvox-eat--screen-snapshot)
         (origin (nthcdr (length parents) path))
         (tool (caaar origin))
         (command (cadr binding))
         (wait (and (eq tool 'screen) (emacsvox-eat--gnu-screen-wait-until screen command event (float-time)))))
    ;; Starting a shell can outlast a normal redraw.  The first reply
    ;; replaces this wait with the ordinary settling interval.
    (when (eq command 'create)
      (setq wait (max (or wait 0) (+ (float-time) emacsvox-eat--quiescence-maximum-delay))))
    (setq emacsvox-eat--mux-request
          (list :tool tool :key event :command command :label (nth 2 binding)
                :parents parents :origin origin :serial emacsvox-eat--update-serial :wait-until wait
                :notice (and (plist-get screen :tmux-notice) t)
                :mark (when (eq command 'mark)
                        (emacsvox-eat--tmux-mark
                         (emacsvox-eat--mux-inside (or emacsvox-eat--outer-screen screen) parents)))
                :deadline (emacsvox-eat--mux-deadline wait)))))

(defun emacsvox-eat--mux-pane-key (event count)
  "Follow EVENT with COUNT copies through the visible window path.
An outer prefix can interrupt an inner control.  When the outer
program forwards its prefix, follow the key below that program.
Only observe the delivered input, never send a second key."
  (let ((prefix emacsvox-eat--mux-prefix)
        (owner (alist-get event emacsvox-eat--mux-prefix-keys))
        (screen emacsvox-eat--screen-snapshot))
    (setq emacsvox-eat--mux-prefix nil)
    (when-let* (((or prefix owner))
                ((emacsvox-eat--mux-input-ready-p count))
                (path (or (emacsvox-eat--mux-path (plist-get screen :mux-control))
                          (emacsvox-eat--window-locations screen emacsvox-eat--outer-screen))))
      (let* ((control (emacsvox-eat--mux-input-control))
             (available (if control (plist-get control :parents) path)))
        (if (not prefix)
            (emacsvox-eat--mux-claim-prefix owner available 0)
          (when-let* (((emacsvox-eat--mux-prefix-current-p prefix emacsvox-eat--generation available))
                      (tool (caaar (last prefix)))
                      (binding (if (eq tool 'screen) (emacsvox-eat--gnu-screen-binding event)
                                 (emacsvox-eat--tmux-binding event))))
            (let ((forward (and (eq (cadr binding) 'send-prefix)
                                (car (rassq tool emacsvox-eat--mux-prefix-keys)))))
              (cond
               ((and forward (emacsvox-eat--mux-claim-prefix tool available (length (cdr prefix)))))
               ((and forward control)
                (emacsvox-eat--mux-control-key control forward (emacsvox-eat--raw-input-action forward) count))
               (t (emacsvox-eat--mux-prefix-command binding event path (butlast (cdr prefix)))))))
          t)))))

(defun emacsvox-eat--accept-profile-key (event count screen)
  "Give a delivered EVENT with COUNT to the profile that owned SCREEN."
  (unless emacsvox-eat--profile-suspended
    (emacsvox-eat--profile-call :interpret event count screen)))

(defun emacsvox-eat--delivered-control-key (event action count)
  "Follow delivered EVENT and ACTION with COUNT through the visible levels.
Return the path to settle even if this control produces no redraw."
  (unless (emacsvox-eat--mux-pane-key event count)
    (if-let* ((control (emacsvox-eat--mux-input-control)))
        (emacsvox-eat--mux-control-key control event action count)
      ;; A confirmed prefix consumes its key without changing the display.
      ;; Only the level that received the key can claim its next redraw.
      (unless (emacsvox-eat--notice-motion event count)
        (emacsvox-eat--commit-input))))
  (cond
   ((plist-get emacsvox-eat--mux-request :origin) (emacsvox-eat--mux-path emacsvox-eat--mux-request))
   ((plist-get emacsvox-eat--mux-request :label) (emacsvox-eat--mux-path (plist-get emacsvox-eat--mux-request :control)))))

(defun emacsvox-eat--speak-field-motion (before after direction)
  "Read the character reached from BEFORE to AFTER in DIRECTION."
  (when-let* ((field (plist-get after :field))
              ((equal field (plist-get before :field)))
              ((equal (plist-get before :heading) (plist-get after :heading)))
              (from (plist-get before :point)) (to (plist-get after :point))
              ((if (eq direction 'left) (< to from) (> to from))))
    (emacsvox-eat--cancel-activity-action)
    (emacsvox-eat--diagnose-output 'presentation-selected 'input-movement)
    (if (< to (length field))
        (emacsvox-speak-this-char (aref field to))
      (emacsvox-eat--submit
       "End of field" (emacsvox-eat--facts 'command-input 'focus-entered 'command-navigation
                                             '(:command-input-origin current))
       'navigation nil 'replaceable (emacsvox-eat--terminal-delivery-key 'main-navigation)))))

(defun emacsvox-eat--speak-field-change (old new)
  "Confirm an input echo between the active fields of OLD and NEW.
The surrounding list and preview may have changed independently."
  (let ((control (plist-get new :mux-control)))
    (when-let* ((action (if control (emacsvox-eat--mux-current-request) emacsvox-eat--activity-action))
                (operation (plist-get action :operation))
                ((memq operation '(left right edit)))
                ((< (float-time) (plist-get action :deadline)))
                (before (cond (control (plist-get action :control))
                              (emacsvox-eat--recent-input (plist-get action :before))
                              (t (plist-get old :activity))))
                (after (or control (plist-get new :activity)))
                ((if control
                     (and emacsvox-eat--alternate-screen-editing
                          (eq (plist-get before :kind) (plist-get after :kind)))
                   (or (plist-get after :direct) (emacsvox-eat--alternate-editing-p))))
                ((emacsvox-eat--foreground-p)) ((emacsvox-eat--following-live-p))
                (a (plist-get before :field)) (b (plist-get after :field))
                (left (plist-get before :point)) (right (plist-get after :point)))
      (cond
       ((memq operation '(left right))
        (emacsvox-eat--speak-field-motion before after operation))
       ((not (equal a b))
        ;; A field can start with its whole value selected. Verify the
        ;; replacement as an insertion at zero, including the usual
        ;; digest check for keys that arrived together.
        (if (and (plist-get before :replace-field) (plist-get after :replace-field)
                 (plist-get before :selection-id)
                 (equal (plist-get before :selection-id) (plist-get after :selection-id))
                 emacsvox-eat--recent-input (not (plist-get action :edit))
                 (= left (length a)) (= right (length b))
                 (<= 1 right (nth 4 emacsvox-eat--recent-input)))
            (emacsvox-eat--verify-field-edit action after "" b 0 right)
          (emacsvox-eat--verify-field-edit action after a b left right)))))))

(defun emacsvox-eat--record-field-echo (action partial)
  "Retain a PARTIAL echo only for the application or control owning ACTION."
  (if (eq action emacsvox-eat--mux-request)
      (setf (plist-get action :partial) partial)
    (emacsvox-eat--record-action-evidence action (list :partial partial))))

(defun emacsvox-eat--verify-field-edit (action after a b left right)
  "Check ACTION against field AFTER, from A at LEFT to B at RIGHT."
  (let* ((input emacsvox-eat--recent-input)
         (edit (plist-get action :edit))
         (size (- (length a) (length b)))
         (added (- right left))
         (partial (and input (not edit) (< 0 added (nth 4 input)) (= added (- size))
                       (equal a (concat (substring b 0 left) (substring b right))))))
    ;; A split echo keeps the original fingerprint and deadline.
    (unless partial (emacsvox-eat--take-input-echo))
    (emacsvox-eat--record-field-echo action partial)
    (cond
     (partial nil)
     ((and input (not edit) (> added 0) (= added (- size))
           (= (car input) emacsvox-eat--generation)
           (<= added emacsvox-eat--maximum-echo-keys) (= added (nth 4 input))
           (equal a (concat (substring b 0 left) (substring b right)))
           (eq (aref b (1- right)) (cadr input))
           (equal (nth 3 input)
                  (seq-reduce #'emacsvox-eat--extend-input-digest (substring b left (1- right)) nil)))
      (let ((feedback (emacsvox-eat--typing-feedback (substring b 0 right) left)))
        (when (or (plist-get action :control) (emacsvox-eat--reader-property after :field-feedback))
          (emacsvox-eat--cancel-activity-action)
          (when (or feedback emacsvox-character-echo)
            (emacsvox-eat--diagnose-output 'presentation-selected 'typing)))
        (if feedback
            (emacsvox-eat--submit
             feedback (emacsvox-eat--facts 'command-input 'object-changed nil '(:command-input-origin current))
             'edit nil 'replaceable (emacsvox-eat--terminal-delivery-key 'word))
          (when emacsvox-character-echo (emacsvox-speak-this-char (cadr input))))))
     ((and (> size 0) (memq edit emacsvox-eat--deletion-actions)
           (if (memq edit '(backspace backward-kill)) (= left (+ right size)) (= left right))
           (equal b (concat (substring a 0 right) (substring a (+ right size)))))
      (when (or (plist-get action :control) (emacsvox-eat--reader-property after :field-feedback))
        (emacsvox-eat--cancel-activity-action)
        (emacsvox-eat--diagnose-output 'presentation-selected 'deletion))
      (emacsvox-eat--present-removed-text
       (substring a right (+ right size)) (list :action edit :count (plist-get action :count)))))))

(defun emacsvox-eat--cancel-terminal-action ()
  "Forget local input awaiting a result, preserving independent output."
  (emacsvox-eat--profile-call :cancel)
  (emacsvox-eat--interrupt-activity-action)
  (emacsvox-eat--cancel-submission)
  (emacsvox-eat--cancel-completion)
  (emacsvox-eat--cancel-deletion)
  (setq emacsvox-eat--mux-prefix nil)
  (emacsvox-eat--reset-editing))

(defun emacsvox-eat--observe-pane-change (old before new outer)
  "Track zoom and report whether NEW in OUTER left the pane in OLD and BEFORE.
A control can temporarily hide the application.  Compare its original
location with the destination once the control releases the display."
  (let* ((prior (plist-get old :mux-control))
         (from (or (emacsvox-eat--mux-path prior) (emacsvox-eat--window-locations old before)))
         (closing (and (eq (plist-get prior :tool) 'tmux)
                       (or (equal (plist-get prior :target) "pane") (eq (plist-get prior :kind) 'pane-menu))))
         (to (emacsvox-eat--window-locations new outer closing))
         (kind (car (emacsvox-eat--window-transition from to))))
    ;; A single command can both restore the split and select another
    ;; pane.  Compare the two unzoomed views before releasing an override.
    (pcase kind
      ('zoom (setq emacsvox-eat--unzoomed-location from))
      ('unzoom
       (setq kind (if emacsvox-eat--unzoomed-location
                      (car (emacsvox-eat--window-transition emacsvox-eat--unzoomed-location to))
                    (and (memq (plist-get (emacsvox-eat--mux-current-request) :command) '(cycle pane)) 'pane))
             emacsvox-eat--unzoomed-location nil)))
    (or (memq kind '(window pane split))
        (and closing (emacsvox-eat--tmux-pane-closed-p prior from (car to))))))

(defun emacsvox-eat--position-text (change previous screen)
  "Add a reader change since PREVIOUS to the position in CHANGE on SCREEN.
Keep titles intact.  Avoid repeating a title that already names the reader."
  (let* ((text (cadr change))
         (label (when (and previous (not (eq previous emacsvox-eat-application-profile))
                           (memq (car change) '(tmux-position screen-position)))
                  (cond ((plist-get (emacsvox-eat--profile-reader) :name))
                        ((plist-get (plist-get screen :reader-field) :label))
                        ((or (emacsvox-eat--alternate-prompt screen)
                             (emacsvox-eat--shell-editing-row-p screen)) "Shell")))))
    (if (and label (not (member (downcase label) (split-string (downcase text) ", "))))
        (concat text ", " label)
      text)))

(defun emacsvox-eat--automatic-profile (screen)
  "Choose an input reader from a newly exposed application in SCREEN."
  (or (and (plist-get screen :alternate-screen)
           (not (or emacsvox-eat--secure-input-active-p
                    (eq emacsvox-eat--output-skip-row-p 'protected) emacsvox-eat--paste-echo
                    (plist-get screen :mux-control) (plist-get screen :activity) (plist-get screen :reply-question)
                    (plist-get screen :reader-hint)
                    (memq (caar (plist-get screen :layout)) '(multiplexer uncertain))))
           (emacsvox-eat--detect-profile screen))
      'terminal))

(defun emacsvox-eat--profile-returned-p (screen prompt &optional override)
  "Check SCREEN and PROMPT for a return to the shell.
During a Terminal OVERRIDE ask the reader that detected the launch."
  (when-let* ((profile (if override (plist-get emacsvox-eat--profile-caller :profile)
                         emacsvox-eat-application-profile))
              (check (plist-get (emacsvox-eat--profile-reader profile) :return)))
    (funcall check screen prompt (float-time) emacsvox-eat--profile-caller override)))

(defun emacsvox-eat--follow-application (old new)
  "Follow a newly visible profile or a return to the shell from OLD to NEW."
  (let ((profile (emacsvox-eat--automatic-profile new)))
    (cond
     ((not (eq profile 'terminal))
      (unless emacsvox-eat--profile-caller
        (setq emacsvox-eat--profile-caller
              (append
               (list :profile profile)
               (when-let* (((eq (plist-get emacsvox-eat--activity-action :operation) 'launch))
                           (launch (plist-get emacsvox-eat--activity-action :before))
                           ((not (plist-get launch :direct)))
                           (caller (plist-get launch :parent))
                           ((emacsvox-eat--same-window-p (plist-get launch :area) (emacsvox-eat--application-area new))))
                 (list :row (plist-get caller :row) :fingerprint (plist-get caller :fingerprint)
                       :prompt-hash (secure-hash 'sha256 (plist-get caller :prompt)))))))
      (when (eq emacsvox-eat--profile-choice 'automatic) (emacsvox-eat--activate-profile profile)))
     ((and (eq emacsvox-eat--profile-choice 'terminal)
           (not (plist-get new :mux-control)) (emacsvox-eat--alternate-prompt new)
           (or (plist-get new :activity-exit)
               (and (plist-get old :activity) (not (plist-get new :activity)))
               (emacsvox-eat--profile-returned-p new nil 'override)))
      (emacsvox-eat--leave-application)))))

(defun emacsvox-eat--activate-profile (profile)
  "Give PROFILE the next input without carrying keys between readers."
  (unless (and (eq profile emacsvox-eat-application-profile) (not emacsvox-eat--profile-suspended))
    (emacsvox-eat--profile-call :reset)
    ;; Recognising the editor completes the launch.  Interrupting it
    ;; instead would suppress the first announcement.
    (when (eq (plist-get emacsvox-eat--activity-action :operation) 'launch)
      (emacsvox-eat--cancel-activity-action))
    (emacsvox-eat--cancel-terminal-action)
    (emacsvox-eat--reset-feedback 'profile)
    (setq emacsvox-eat--profile-suspended nil
          emacsvox-eat-application-profile profile)))

(defun emacsvox-eat--set-application-profile (choice)
  "Apply CHOICE here and return a visible prompt that needs an answer."
  (when (and (emacsvox-eat--profile-reader) (not emacsvox-eat--profile-caller))
    (setq emacsvox-eat--profile-caller (list :profile emacsvox-eat-application-profile)))
  (unless (and (eq choice 'automatic) (eq emacsvox-eat--profile-choice 'automatic))
    (setq emacsvox-eat--profile-choice choice
          emacsvox-eat--pending-profile-origin nil)
    (emacsvox-eat--activate-profile
     (if (eq choice 'automatic) (emacsvox-eat--automatic-profile emacsvox-eat--screen-snapshot) choice)))
  (when (and (emacsvox-eat--profile-reader) (not emacsvox-eat--secure-input-active-p))
    (when-let* ((prompt (emacsvox-eat--profile-call :entry emacsvox-eat--screen-snapshot)))
      (emacsvox-eat--retain-status prompt))))

(defun emacsvox-eat--leave-application ()
  "End any override and forget the previous application's input."
  (setq emacsvox-eat--profile-scope (1+ emacsvox-eat--profile-scope)
        emacsvox-eat--profile-choice 'automatic
        emacsvox-eat--unzoomed-location nil
        emacsvox-eat--profile-caller nil)
  (emacsvox-eat--activate-profile 'terminal))

(defun emacsvox-eat--leave-display (old before new outer)
  "Reconsider input ownership moving from OLD in BEFORE to NEW in OUTER."
  (let ((prefix emacsvox-eat--mux-prefix)
        (prior (plist-get old :mux-control)))
    (emacsvox-eat--cancel-terminal-action)
    ;; Screen can uncover a caption on the prefix itself.
    (when (and prefix (eq (plist-get prior :kind) 'notice)
               (emacsvox-eat--mux-prefix-current-p prefix emacsvox-eat--generation (emacsvox-eat--window-locations new outer)))
      (setq emacsvox-eat--mux-prefix prefix)))
  (cond
   ((and (not (plist-get new :mux-control)) (emacsvox-eat--observe-pane-change old before new outer))
    (emacsvox-eat--leave-application))
   ((emacsvox-eat--profile-reader)
    (emacsvox-eat--profile-call :reset)
    (setq emacsvox-eat--profile-suspended t))))

(defun emacsvox-eat--resume-profile (prior new outer)
  "Resume a suspended profile only when NEW and OUTER confirm its destination.
A control in PRIOR could have covered the ruler.  A manual choice
survives a zoom in its own pane."
  (when (and emacsvox-eat--profile-suspended (not (plist-get new :mux-control))
             (or prior
                 (and (eq emacsvox-eat--profile-choice emacsvox-eat-application-profile) (emacsvox-eat--window-locations new outer))
                 (emacsvox-eat--profile-call :visible new)))
    (setq emacsvox-eat--profile-suspended nil)
    t))

(defun emacsvox-eat--remember-profile-change (previous origin)
  "Remember PREVIOUS for a change of reader or move from ORIGIN."
  (when (and (not (eq previous emacsvox-eat-application-profile))
             (or (emacsvox-eat--profile-reader) origin)
             (emacsvox-eat--automatic-eligible-p))
    (setq emacsvox-eat--pending-profile-origin previous)))

(defun emacsvox-eat--take-profile-origin ()
  "Consume any change of profile associated with the current burst."
  (prog1 emacsvox-eat--pending-profile-origin (setq emacsvox-eat--pending-profile-origin nil)))

(defun emacsvox-eat--forget-interaction (reset)
  "Forget covered controls and caller evidence on protected input or RESET."
  (emacsvox-eat--take-mux-request 'discard-prefix)
  (emacsvox-eat--take-profile-origin)
  (setq emacsvox-eat--unzoomed-location nil
        emacsvox-eat--profile-caller nil)
  (when reset
    (setq emacsvox-eat-application-profile 'terminal
          emacsvox-eat--profile-choice 'automatic
          emacsvox-eat--profile-suspended nil)))

(provide 'emacsvox-eat-interaction)
;;; emacsvox-eat-interaction.el ends here

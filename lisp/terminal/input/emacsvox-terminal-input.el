;;; emacsvox-terminal-input.el --- Associate delivered keys with terminal feedback  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Bart Bunting
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Bart Bunting <bart@ursys.com.au>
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

;; Coordinate input with the active application only after a successful send.
;; The adapter handles physical keys, editing modes and access to draft text.

;;; Code:

(require 'emacsvox-terminal-commands)
(require 'emacsvox-terminal-keys)
(require 'emacsvox-terminal-deletion-feedback)
(require 'emacsvox-terminal-draft-completion)
(require 'emacsvox-terminal-completion)
(require 'emacsvox-terminal-editing)
(require 'emacsvox-terminal-motion)

(defun emacsvox-terminal--capture-completion (cursor)
  "Replace pending input with a Tab request when CURSOR has a visible screen."
  (emacsvox-terminal--cancel-completion)
  (emacsvox-terminal--cancel-navigation)
  (when-let* ((cursor)
              (screen (emacsvox-terminal--capture-view)))
    (emacsvox-terminal--begin-completion screen)))

(defun emacsvox-terminal--present-mode (mode)
  "Announce a common input MODE or the adapter's descriptive string."
  (emacsvox-terminal--submit
   (pcase-exhaustive mode
     ('char "Character input mode")
     ('semi-char "Semi-character input mode")
     ('line "Line input mode")
     ((pred stringp) mode))
   (emacsvox-terminal--facts 'command-interaction 'state-changed)
   'state-change 'button))

(defun emacsvox-terminal--present-history ()
  "Read the editable line selected by terminal history navigation."
  (when-let* (((not (emacsvox-terminal--protected-row-p)))
              ((not (eq (emacsvox-terminal--observation-hold) 'protected-input)))
              (draft (emacsvox-terminal--draft-bounds))
              (text (string-trim-right
                     (buffer-substring-no-properties (car draft) (cdr draft)))))
    (emacsvox-terminal--submit
     (if (string-empty-p text) "Empty terminal history input"
       (emacsvox-terminal--bounded-output (emacsvox-terminal--split-screen-rows text)))
     (emacsvox-terminal--facts
      'command-input 'focus-entered 'history-navigation
      '(:command-input-origin history))
     'navigation 'select-object 'replaceable
     (emacsvox-terminal--delivery-key 'history-navigation))))

(defun emacsvox-terminal--present-prompt-navigation ()
  "Present the line reached by explicit shell-prompt navigation."
  (let* ((line
          (car (emacsvox-terminal--display-content
                (line-beginning-position) (line-end-position) nil)))
         (content (emacsvox-terminal--bounded-output (list line))))
    (emacsvox-terminal--submit
     (if (and content (not (string-empty-p (string-trim content))))
         content
       "Blank terminal prompt line")
     (emacsvox-terminal--facts
      'command-prompt 'focus-entered 'prompt-navigation)
     'navigation 'item 'replaceable
     (emacsvox-terminal--delivery-key 'prompt-navigation))))

(defun emacsvox-terminal--resume-input ()
  "Restore the output boundary for a key or paste after a focus change.
A renderer that replaces whole rows may next show the complete reply.
Start at the current input row before sending anything to the program."
  (emacsvox-terminal--check-origin)
  (when-let* (((emacsvox-terminal--property :replaces-rows))
              ((not emacsvox-terminal--output-frontier))
              ((not (emacsvox-terminal--alternate-p)))
              (cursor (emacsvox-terminal--cursor)))
    (emacsvox-terminal--anchor-input-row cursor)))

(defun emacsvox-terminal--prepare-paste (text)
  "End pending edits and identify the expected echo of pasted TEXT."
  (emacsvox-terminal--resume-input)
  (emacsvox-terminal--finish-result t)
  (emacsvox-terminal--profile-call :cancel)
  (emacsvox-terminal--output-input-boundary nil t)
  (emacsvox-terminal--observe-paste text)
  (emacsvox-terminal--resolve-deletion-as-cue)
  (emacsvox-terminal--cancel-completion)
  (emacsvox-terminal--remember-input-row-offset)
  (emacsvox-terminal--reset-editing))

(defun emacsvox-terminal--present-paste (&optional label text)
  "Read bounded keyboard yank TEXT or announce LABEL for a paste."
  (emacsvox-terminal--submit
   (or (and (stringp text)
            (emacsvox-terminal--bounded-output
             (split-string (substring-no-properties text) "\n" nil)))
       label "Pasted terminal input")
   (emacsvox-terminal--facts
    'command-input 'object-changed nil '(:command-input-origin copied))
   'edit 'yank-object))

(defun emacsvox-terminal--interrupt-for-submit ()
  "Stop main speech before submitting foreground terminal input."
  (when (and (emacsvox-terminal--live-p)
             (not emacsvox-terminal--interpretation-paused) (emacsvox-terminal--foreground-p))
    ;; Output chunks remain ordered.  The input boundary, rather than every
    ;; arriving chunk, makes the preceding response obsolete.
    (tts-stop)))

(defun emacsvox-terminal--prepare-input (count event)
  "Prepare the active reader for COUNT copies of EVENT and return its action."
  (let* ((intent (emacsvox-terminal--key-intent event count))
         (action (car intent))
         (direction (nth 1 intent))
         (unit (nth 2 intent))
         (tab-p (nth 3 intent))
         (alternate-screen-p
          (plist-get emacsvox-terminal--screen-snapshot :alternate-screen))
         reply-key opening plan)
    (emacsvox-terminal--resume-input)
    (emacsvox-terminal--accept-pending-activity emacsvox-terminal--screen-snapshot)
    (setq reply-key (and (not (emacsvox-terminal--mux-prefix-pending-p))
                         (emacsvox-terminal--reply-key-p emacsvox-terminal--screen-snapshot event count)
                         (emacsvox-terminal--automatic-eligible-p)))
    (setq opening (emacsvox-terminal--take-mux-request))
    (unless reply-key
      (unless (emacsvox-terminal--capturing-activity emacsvox-terminal--screen-snapshot)
        (emacsvox-terminal--cancel-activity-action))
      (emacsvox-terminal--output-input-boundary
       (eq action 'submit)
       (and (not action) (not direction) (not tab-p) (characterp event) (>= event 32))))
    (unless (memq action emacsvox-terminal--deletion-actions)
      (emacsvox-terminal--resolve-deletion-as-cue))
    (cond
     (emacsvox-terminal--interpretation-paused
      (unless (or (emacsvox-terminal--mux-prefix-pending-p)
                  (plist-get emacsvox-terminal--screen-snapshot :mux-control))
        (emacsvox-terminal--paused-input event action count)))
     (reply-key)
     ;; A delayed paste can look like a completion list or a history row.
     ;; Send the key without interpreting a screen still showing input.
     ((or (emacsvox-terminal--protected-row-p)
          (emacsvox-terminal--matching-paste-p))
      (when (and (eq action 'submit) (> (or count 1) 0))
        (emacsvox-terminal--interrupt-for-submit)))
     ((plist-get emacsvox-terminal--screen-snapshot :mux-control)
      (when (eq action 'submit) (emacsvox-terminal--interrupt-for-submit)))
     ((setq plan (emacsvox-terminal--prepare-mux-field opening event action count))
      (when (eq action 'submit) (emacsvox-terminal--interrupt-for-submit))
      (emacsvox-terminal--when-delivered #'emacsvox-terminal--await-mux-field plan))
     ((emacsvox-terminal--profile-reader)
      (when (and (not emacsvox-terminal--secure-input-active-p) (not emacsvox-terminal--profile-suspended)
                 (emacsvox-terminal--foreground-p) (emacsvox-terminal--following-live-p))
        (when (eq action 'submit) (emacsvox-terminal--interrupt-for-submit))
        (emacsvox-terminal--when-delivered #'emacsvox-terminal--accept-profile-key event count emacsvox-terminal--screen-snapshot)))
     ((emacsvox-terminal--capturing-activity emacsvox-terminal--screen-snapshot)
      (emacsvox-terminal--cancel-completion)
      (emacsvox-terminal--cancel-deletion)
      (when (eq action 'submit) (emacsvox-terminal--interrupt-for-submit))
      (let ((activity (plist-get emacsvox-terminal--screen-snapshot :activity)))
        (unless (and (not emacsvox-terminal--secure-input-active-p) (emacsvox-terminal--foreground-p)
                     (eq (emacsvox-terminal--activity-key activity event action direction count) 'edit)
                     (or (plist-get activity :direct) (emacsvox-terminal--alternate-editing-p))
                     (not action) (characterp event) (>= event 32)
                     (emacsvox-terminal--record-input event))
          (emacsvox-terminal--take-input-echo))))
     ((and tab-p (emacsvox-terminal--live-p)
           (or (not alternate-screen-p)
               (and (emacsvox-terminal--alternate-editing-p)
                    (emacsvox-terminal--raw-input-feedback-eligible-p)
                    (emacsvox-terminal--alternate-shell-input emacsvox-terminal--screen-snapshot))))
      (emacsvox-terminal--take-input-echo)
      (emacsvox-terminal--remember-input-row-offset)
      (emacsvox-terminal--capture-completion (emacsvox-terminal--cursor)))
     ((and (or alternate-screen-p (plist-get emacsvox-terminal--screen-snapshot :reader-field))
           ;; A pending field echo still owns its submission.
           (not (and emacsvox-terminal--recent-input
                     (<= (float-time) (caddr emacsvox-terminal--recent-input))))
           (setq plan (emacsvox-terminal--navigation-plan
                       emacsvox-terminal--screen-snapshot event action direction count))
           (emacsvox-terminal--automatic-eligible-p))
      (emacsvox-terminal--cancel-completion)
      (emacsvox-terminal--reset-editing)
      (when (eq action 'submit) (emacsvox-terminal--interrupt-for-submit))
      (emacsvox-terminal--when-delivered #'emacsvox-terminal--start-reader-plan plan))
     (direction
      (emacsvox-terminal--cancel-completion)
      (when (and tab-p alternate-screen-p
                 (not (emacsvox-terminal--alternate-editing-p))
                 (emacsvox-terminal--alternate-shell-input emacsvox-terminal--screen-snapshot))
        (emacsvox-terminal--diagnose-output
         'retained (if (eq emacsvox-terminal--alternate-screen-editing 'automatic)
                       'editing-window-unconfirmed 'alternate-editing-off)))
      (when (and (memq direction '(up down))
                 (not alternate-screen-p))
        (emacsvox-terminal--remember-input-row-offset))
      (emacsvox-terminal--record-navigation-intent direction unit))
     (action
      (emacsvox-terminal--cancel-completion)
      (when (eq action 'submit)
        (when (> (or count 1) 0)
          (emacsvox-terminal--interrupt-for-submit)
          (when (= (or count 1) 1) (emacsvox-terminal--remember-alternate-submit))
          (emacsvox-terminal--call :before-submit))
        (emacsvox-terminal--forget-input-row))
      (emacsvox-terminal--reset-editing))
     (t
      (emacsvox-terminal--cancel-completion)
      (when (and (eq event ?\C-c) (= (or count 1) 1) (not (emacsvox-terminal--mux-prefix-pending-p)))
        (emacsvox-terminal--remember-draft-interrupt))
      (emacsvox-terminal--record-input event)))
    action))

(defun emacsvox-terminal--present-secure-input-result (completed-p)
  "Present a content-free secure input result for COMPLETED-P."
  (emacsvox-terminal--submit
   (if completed-p
       "Secure terminal input sent"
     "Secure terminal input cancelled")
   (emacsvox-terminal--facts
    'command-interaction
    (if completed-p 'operation-completed 'state-changed))
   'state-change
   (if completed-p 'task-done 'close-object)))

(defun emacsvox-terminal--protect-input (send feedback)
  "Protect the current terminal while SEND handles private input.
With FEEDBACK, confirm completion or cancellation without reading text."
  (let ((terminal (current-buffer))
        (generation emacsvox-terminal--generation)
        completed)
    (emacsvox-terminal--clear-sensitive-screen-state t)
    (unwind-protect
        (prog1 (funcall send) (setq completed t))
      (when (buffer-live-p terminal)
        (with-current-buffer terminal
          (when (= generation emacsvox-terminal--generation)
            (emacsvox-terminal--clear-sensitive-screen-state)
            ;; A delayed echo can cross soft wraps before the first hard break.
            (when completed (emacsvox-terminal--forget-input-echo 'protected))
            (when (and feedback (emacsvox-terminal--selected-buffer-p))
              ;; Feedback must never mask an error from the original send.
              (condition-case nil
                  (emacsvox-terminal--present-secure-input-result completed)
                (error nil)))))))))

(defun emacsvox-terminal--deliver-input (count event send)
  "Call SEND once and commit COUNT copies of EVENT only after delivery.
Keep the terminal's encoder, return value and error handling intact."
  (when emacsvox-terminal--recording
    (cond
     ((or (emacsvox-terminal--protected-row-p)
          (eq (emacsvox-terminal--observation-hold) 'protected-input))
      (emacsvox-terminal--take-recording))
     ((emacsvox-terminal--begin-recorded-input (emacsvox-terminal--mux-prefix-pending-p))
      (let ((forward send))
        (setq send (lambda () (emacsvox-terminal--record-send forward)))))))
  (prog1
      (if (plist-get emacsvox-terminal--screen-snapshot :review-only)
          (funcall send)
        (emacsvox-terminal--track-input count event send))
    (when (and emacsvox-terminal--recording (emacsvox-terminal--mux-prefix-pending-p))
      (emacsvox-terminal--record-prefix))))

(defun emacsvox-terminal--deliver-line (input send)
  "Observe a line that SEND submits with Return, without retaining INPUT."
  (let ((emacsvox-terminal--submitted-draft
         (cond ((string-match-p "[\n\r]" input) 'multiline)
               ((string-blank-p input) 'empty)
               ((equal input "clear") 'clear)
               (t 'command))))
    (emacsvox-terminal--deliver-input 1 ?\r send)))

(defun emacsvox-terminal--track-input (count event send)
  "Track COUNT copies of EVENT around SEND on an identified screen."
  (let (action emacsvox-terminal--prepared-input serial completed result)
    (unwind-protect
        (progn
          (let ((emacsvox-terminal--preparing-input t))
            (setq action (emacsvox-terminal--prepare-input count event)))
          (setq serial (emacsvox-terminal--begin-deletion action count (emacsvox-terminal--mux-prefix-pending-p))
                result (funcall send)
                completed t))
      (if (and completed (not (emacsvox-terminal--check-origin)))
          (progn
            (when (and emacsvox-terminal--result-pending (not (emacsvox-terminal--mux-prefix-pending-p))
                       (or (eq action 'submit)
                           (and (characterp event) (>= event 32))))
              (emacsvox-terminal--result-input))
            (emacsvox-terminal--commit-deletion serial #'emacsvox-terminal--present-deletion-cue)
            (when-let* ((path (emacsvox-terminal--delivered-control-key event action count)))
              (emacsvox-terminal--mux-await-result path)))
        (emacsvox-terminal--cancel-terminal-action)))
    result))

(provide 'emacsvox-terminal-input)
;;; emacsvox-terminal-input.el ends here

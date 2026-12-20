;;; emacsvox-terminal-editor.el --- Present ordered editor results  -*- lexical-binding: t; -*-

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

;; Resolve editor observations into standard character, edit, movement and
;; line feedback.  Connect the reader's deadlines to the terminal clock.

;;; Code:

(require 'emacsvox-terminal-presentation)
(require 'emacsvox-terminal-editor-text)
(require 'emacsvox-speak-presentation)
(eval-when-compile (require 'cl-lib))
(autoload 'emacsvox-speak--percentage-description "emacsvox-speak-status")
(defvar emacsvox-eat-verbosity)

(defun emacsvox-terminal--editor-text (content)
  "Apply character names and indentation to marked fragments of CONTENT.
Location prefixes can precede the row, and a replacement can name both
the old character and the new one.  Only the marked part gets the cue."
  (if (and (stringp content)
           (text-property-not-all 0 (length content) 'emacsvox-terminal--editor-part nil content))
      (let ((start 0) pieces)
        (while (< start (length content))
          (let* ((kind (get-text-property start 'emacsvox-terminal--editor-part content))
                 (end (next-single-property-change start 'emacsvox-terminal--editor-part content (length content)))
                 (text (substring-no-properties content start end)))
            (push (cond
                   ((eq kind 'character) (emacsvox-terminal--deleted-character-name (aref text 0)))
                   ((integerp kind)
                    (emacsvox-speak--annotate-indentation text (emacsvox-speak--indentation-facts kind))
                    text)
                   (t text))
                  pieces)
            (setq start end)))
        (apply #'concat (nreverse pieces)))
    content))

(defun emacsvox-terminal--editor-say (content kind &optional icon)
  "Present CONTENT for KIND using the usual edit tone or optional auditory ICON."
  (setq content (emacsvox-terminal--editor-text content))
  (emacsvox-terminal--diagnose-output 'presentation-selected 'editor)
  (pcase kind
    ((or 'navigation 'starts-offscreen 'continues-offscreen)
     (emacsvox-terminal--submit content (emacsvox-terminal--facts 'command-output 'focus-entered 'output-navigation
                                                                  (unless (eq kind 'navigation)
                                                                    (list :word-clipping kind)))
                                'navigation icon 'replaceable (emacsvox-terminal--delivery-key 'focus)))
    ('character (emacsvox-speak-this-char content))
    ('completion
     (emacsvox-terminal--submit content (emacsvox-terminal--facts 'command-output 'focus-entered 'completion)
                                'navigation nil 'replaceable (emacsvox-terminal--delivery-key 'focus)))
    ('deletion
     (if (characterp content)
         (emacsvox-terminal--speak-deleted-character content)
       (emacsvox-terminal--submit content (emacsvox-terminal--facts 'command-input 'object-changed nil
                                                                    '(:edit-operation deletion)) 'edit)))
    ((or 'uppercase 'lowercase 'line-created)
     (if content
         (emacsvox-terminal--submit content (emacsvox-terminal--facts 'command-input 'object-changed nil
                                                                      (list :edit-operation kind)) 'edit)
       (let ((emacsvox-aural-submission-module 'eat))
         (emacsvox-speak-edit-operation kind))))
    ('paste
     (emacsvox-terminal--submit content (emacsvox-terminal--facts 'command-input 'object-changed nil
                                                                  '(:command-input-origin copied)) 'edit 'yank-object))
    ('edit
     (emacsvox-terminal--submit content (emacsvox-terminal--facts 'command-input 'object-changed) 'edit icon))
    (_ (emacsvox-terminal--submit content (emacsvox-terminal--facts 'command-interaction 'state-changed)
                                  'state-change icon))))

(defvar emacsvox-line-echo)
(defvar emacsvox-character-echo)
(defvar emacsvox-word-echo)

(defun emacsvox-terminal--editor-present-echo (text after)
  "Apply typing echo preferences to verified TEXT ending at AFTER."
  (let* ((line (plist-get after :line)) (end (plist-get after :index))
         (start (max 0 (- end (length text))))
         (pos start) words)
    (when (and emacsvox-word-echo (string-match-p (rx blank) text))
      ;; Include the word already under construction when its space arrives.
      (while (and (> pos 0) (memq (char-syntax (aref line (1- pos))) '(?w ?_))) (cl-decf pos))
      ;; Existing spaces after the cursor are outside the verified insertion.
      (while (and (string-match (rx (group (+ (or word "_"))) blank) line pos)
                  (<= (match-end 0) end))
        (setq pos (match-end 0))
        (when (> pos start) (push (match-string 1 line) words))))
    (cond
     ((and words (or (not emacsvox-character-echo) (string-blank-p text)))
      (emacsvox-terminal--editor-say (string-join (nreverse words) " ") 'edit))
     ((not emacsvox-character-echo))
     ((length= text 1) (emacsvox-speak-this-char (aref text 0)))
     ((string-blank-p text) (emacsvox-terminal--editor-say (format "%d spaces" (length text)) 'edit))
     (t (emacsvox-terminal--editor-say text 'edit)))))

(defun emacsvox-terminal--editor-blank-row (&optional location inspection)
  "Present the configured empty-line cue, optionally speaking LOCATION.
INSPECTION marks an explicit review rather than cursor movement."
  (let ((facts (emacsvox-terminal--facts 'command-output 'focus-entered 'output-navigation
                                         '(:line-condition empty)))
        (key (emacsvox-terminal--delivery-key 'focus)))
    (if location
        (emacsvox-terminal--submit location facts (if inspection 'inspection 'navigation) nil
                                   (unless inspection 'replaceable) (unless inspection key))
      (emacsvox-aural-submit-actions :facts facts :module 'eat :occasion 'navigation :lane 'main
                                     :delivery-policy 'replaceable :replacement-key key))))

(defun emacsvox-terminal--editor-present-boundary (percent point)
  "Read the line at POINT and give the usual PERCENT position notification."
  (let ((emacsvox-aural-submission-module 'eat))
    (emacsvox-icon 'large-movement)
    (if (string-blank-p (plist-get point :line)) (emacsvox-terminal--editor-blank-row)
      (emacsvox-terminal--editor-say
       (emacsvox-terminal--editor-navigation-line point) 'navigation))
    (tts-notify (emacsvox-speak--percentage-description percent))))

(defun emacsvox-terminal--editor-present-row (content screen diff after file-row row-mode &optional repeat)
  "Retain CONTENT at AFTER in SCREEN, adding focus evidence to DIFF.
FILE-ROW identifies the reached line.  ROW-MODE can accompany a motion.
REPEAT permits an explicit return to the last spoken line."
  (let* ((row (plist-get after :row)) (text (emacsvox-terminal--editor-text content))
         (identity (list 'cursor-row (plist-get screen :generation) row
                         file-row (plist-get after :window) text))
         (focus (list :kind 'cursor-row :text text :row-start row :row-end row
                      :column-start (or (car (plist-get after :window)) 0) :confidence 'medium
                      :generation (plist-get screen :generation) :screen-serial emacsvox-terminal--update-serial
                      :identity identity)))
    (emacsvox-terminal--retain-focus diff focus)
    (when (emacsvox-terminal--claim-focus identity (or repeat row-mode))
      (if (string-blank-p (plist-get after :line)) (emacsvox-terminal--editor-blank-row row-mode)
        (emacsvox-terminal--editor-say (if row-mode (concat row-mode ". " text) text) 'navigation)))))

(defun emacsvox-terminal--present-editor-results (result screen diff)
  "Retain and present the editor's ordered RESULT for SCREEN and DIFF."
  (when-let* ((status (plist-get result :status)))
    (emacsvox-terminal--retain-status status))
  (pcase-dolist (`(,kind ,_reason ,value . ,details) (plist-get result :results))
    (pcase kind
      ('output
       (unless (eq emacsvox-eat-verbosity 'terse)
         (emacsvox-terminal--submit value (emacsvox-terminal--facts 'command-output 'command-output-received) 'continuous)))
      ('file-boundary (emacsvox-terminal--editor-present-boundary value (car details)))
      ('echo (emacsvox-terminal--editor-present-echo value (car details)))
      ('blank-location (emacsvox-terminal--editor-blank-row value))
      ('row (apply #'emacsvox-terminal--editor-present-row value screen diff details))
      ('removed (emacsvox-terminal--editor-say (string-trim-right (emacsvox-terminal--deleted-text-content value '(:action delete))) 'deletion))
      ('new-line (emacsvox-terminal--editor-say (and emacsvox-line-echo value) 'line-created))
      ('question (emacsvox-terminal--editor-say value 'status 'ask-short-question))
      ('recording (emacsvox-terminal--editor-say value 'status 'open-object))
      ('recording-ended (emacsvox-terminal--editor-say value 'status 'close-object))
      ('selection-start (emacsvox-terminal--editor-say value 'status 'mark-object))
      ('match-location (emacsvox-terminal--editor-say value 'navigation))
      ('copy (emacsvox-terminal--editor-say value 'edit 'mark-object))
      ('indent (emacsvox-terminal--editor-say value 'edit 'fill-object))
      ('fold-opened (emacsvox-terminal--editor-say value 'navigation 'open-object))
      ('fold-closed (emacsvox-terminal--editor-say value 'navigation 'close-object))
      ('mark (emacsvox-terminal--editor-say value 'navigation 'mark-object))
      ('jump (emacsvox-terminal--editor-say value 'navigation 'large-movement))
      (_ (emacsvox-terminal--editor-say value kind)))))

(defun emacsvox-terminal--cancel-editor-checks ()
  "Release both checks for a pending editor command."
  (emacsvox-terminal--disarm 'emacsvox-terminal--editor-expiry)
  (emacsvox-terminal--disarm 'emacsvox-terminal--editor-quiet-timer))

(defun emacsvox-terminal--editor-deadline (reader now)
  "Return the deadline for pending input in READER at NOW, if any."
  (plist-get (funcall (plist-get reader :evidence) now) :deadline))

(defun emacsvox-terminal--editor-expire (reader)
  "Release pending input if READER's deadline has passed without a redraw.
A later key can extend the original timer.  Only rearm it when it fires."
  (let* ((now (float-time)) (deadline (emacsvox-terminal--editor-deadline reader now)))
    (if (and deadline (> deadline now))
        (emacsvox-terminal--arm 'emacsvox-terminal--editor-expiry (- deadline now) nil
                                #'emacsvox-terminal--editor-expire reader)
      (emacsvox-terminal--cancel-editor-checks)
      (funcall (plist-get reader :cancel)))))

(defun emacsvox-terminal--editor-quiet-response (reader keys result)
  "Ask READER whether delivered KEYS prove RESULT without a redraw."
  (when (and (not emacsvox-terminal--secure-input-active-p)
             (emacsvox-terminal--foreground-p) (emacsvox-terminal--following-live-p))
    (when-let* ((screen emacsvox-terminal--screen-snapshot)
                (now (float-time))
                (answer (funcall (plist-get reader :quiet-result) keys result screen now)))
      (emacsvox-terminal--disarm 'emacsvox-terminal--editor-quiet-timer)
      (unless (emacsvox-terminal--editor-deadline reader now)
        (emacsvox-terminal--disarm 'emacsvox-terminal--editor-expiry))
      (funcall (plist-get reader :present) answer screen nil))))

(defun emacsvox-terminal--editor-after-send (reader)
  "Schedule a check if READER can confirm this command without a redraw."
  (when-let* ((plan-fn (plist-get reader :quiet-plan))
              (plan (funcall plan-fn))
              (profile emacsvox-eat-application-profile))
    (emacsvox-terminal--arm
     'emacsvox-terminal--editor-quiet-timer (plist-get plan :delay)
     (lambda ()
       (emacsvox-terminal--cancel-editor-checks)
       (funcall (plist-get reader :cancel)))
     (lambda ()
       (when (eq profile emacsvox-eat-application-profile)
         (emacsvox-terminal--editor-quiet-response reader (plist-get plan :keys) (plist-get plan :result)))))))

(defun emacsvox-terminal--editor-call (reader operation args)
  "Run READER's OPERATION on ARGS with the current time and bell evidence.
Only the adapter manages timers.  Readers own the input and its deadline."
  (let ((method (plist-get reader operation)) (now (float-time)))
    (pcase operation
      (:interpret
       (emacsvox-terminal--disarm 'emacsvox-terminal--editor-quiet-timer)
       (apply method (append args (list now)))
       (let ((deadline (emacsvox-terminal--editor-deadline reader now)))
         (cond
          ((not deadline) (emacsvox-terminal--disarm 'emacsvox-terminal--editor-expiry))
          ((not emacsvox-terminal--editor-expiry)
           (emacsvox-terminal--arm 'emacsvox-terminal--editor-expiry (- deadline now) nil
                                   #'emacsvox-terminal--editor-expire reader))))
       (emacsvox-terminal--editor-after-send reader))
      (:resolve
       (prog1 (apply method (append args (list now emacsvox-terminal--last-bell-at)))
         (unless (emacsvox-terminal--editor-deadline reader now) (emacsvox-terminal--cancel-editor-checks))))
      ((or :cancel :reset)
       (emacsvox-terminal--cancel-editor-checks)
       (funcall method)))))

(provide 'emacsvox-terminal-editor)
;;; emacsvox-terminal-editor.el ends here

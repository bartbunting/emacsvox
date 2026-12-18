;;; emacsvox-eat-editor.el --- Present ordered editor results  -*- lexical-binding: t; -*-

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

(require 'emacsvox-eat-deletion)
(require 'emacsvox-eat-vim)
(require 'emacsvox-speak-presentation)
(eval-when-compile (require 'cl-lib))
(autoload 'emacsvox-speak--percentage-description "emacsvox-speak-status")
(defvar emacsvox-eat-verbosity)
(defvar emacsvox-eat-application-profile)

(defun emacsvox-eat--editor-text (content)
  "Apply character names and indentation to marked fragments of CONTENT.
Location prefixes can precede the row, and a replacement can name both
the old character and the new one.  Only the marked part gets the cue."
  (if (and (stringp content)
           (text-property-not-all 0 (length content) 'emacsvox-eat--editor-part nil content))
      (let ((start 0) pieces)
        (while (< start (length content))
          (let* ((kind (get-text-property start 'emacsvox-eat--editor-part content))
                 (end (next-single-property-change start 'emacsvox-eat--editor-part content (length content)))
                 (text (substring-no-properties content start end)))
            (push (cond
                   ((eq kind 'character) (emacsvox-eat--deleted-character-name (aref text 0)))
                   ((integerp kind)
                    (emacsvox-speak--annotate-indentation text (emacsvox-speak--indentation-facts kind))
                    text)
                   (t text))
                  pieces)
            (setq start end)))
        (apply #'concat (nreverse pieces)))
    content))

(defun emacsvox-eat--editor-say (content kind &optional icon)
  "Present CONTENT for KIND using the usual edit tone or optional auditory ICON."
  (setq content (emacsvox-eat--editor-text content))
  (emacsvox-eat--diagnose-output 'presentation-selected 'editor)
  (pcase kind
    ((or 'navigation 'starts-offscreen 'continues-offscreen)
     (emacsvox-eat--submit content (emacsvox-eat--facts 'command-output 'focus-entered 'output-navigation
                                                        (unless (eq kind 'navigation)
                                                          (list :word-clipping kind)))
                           'navigation icon 'replaceable (emacsvox-eat--terminal-delivery-key 'focus)))
    ('character (emacsvox-speak-this-char content))
    ('completion
     (emacsvox-eat--submit content (emacsvox-eat--facts 'command-output 'focus-entered 'completion)
                           'navigation nil 'replaceable (emacsvox-eat--terminal-delivery-key 'focus)))
    ('deletion
     (if (characterp content)
         (emacsvox-eat--speak-deleted-character content)
       (emacsvox-eat--submit content (emacsvox-eat--facts 'command-input 'object-changed nil
                                                          '(:edit-operation deletion)) 'edit)))
    ((or 'uppercase 'lowercase 'line-created)
     (if content
         (emacsvox-eat--submit content (emacsvox-eat--facts 'command-input 'object-changed nil
                                                            (list :edit-operation kind)) 'edit)
       (let ((emacsvox-aural-submission-module 'eat))
         (emacsvox-speak-edit-operation kind))))
    ('paste
     (emacsvox-eat--submit content (emacsvox-eat--facts 'command-input 'object-changed nil
                                                        '(:command-input-origin copied)) 'edit 'yank-object))
    ('edit
     (emacsvox-eat--submit content (emacsvox-eat--facts 'command-input 'object-changed) 'edit icon))
    (_ (emacsvox-eat--submit content (emacsvox-eat--facts 'command-interaction 'state-changed)
                             'state-change icon))))

(defvar emacsvox-line-echo)
(defvar emacsvox-character-echo)
(defvar emacsvox-word-echo)

(defun emacsvox-eat--editor-present-echo (text after)
  "Apply typing echo preferences to verified TEXT ending at AFTER."
  (let* ((line (plist-get after :line)) (end (plist-get after :index))
         (start (max 0 (- end (length text))))
         (pos start) words)
    (when (and emacsvox-word-echo (string-match-p (rx blank) text))
      ;; Include the word already under construction when its space arrives.
      (while (and (> pos 0) (memq (char-syntax (aref line (1- pos))) '(?w ?_))) (cl-decf pos))
      (while (and (string-match (rx (group (+ (or word "_"))) (+ blank)) line pos)
                  (<= (match-end 0) end))
        (setq pos (match-end 0))
        (when (> pos start) (push (match-string 1 line) words))))
    (cond
     ((and words (or (not emacsvox-character-echo) (string-blank-p text)))
      (emacsvox-eat--editor-say (string-join (nreverse words) " ") 'edit))
     ((not emacsvox-character-echo))
     ((length= text 1) (emacsvox-speak-this-char (aref text 0)))
     ((string-blank-p text) (emacsvox-eat--editor-say (format "%d spaces" (length text)) 'edit))
     (t (emacsvox-eat--editor-say text 'edit)))))

(defun emacsvox-eat--editor-blank-row (&optional location inspection)
  "Present the configured empty-line cue, optionally speaking LOCATION.
INSPECTION marks an explicit review rather than cursor movement."
  (let ((facts (emacsvox-eat--facts 'command-output 'focus-entered 'output-navigation
                                    '(:line-condition empty)))
        (key (emacsvox-eat--terminal-delivery-key 'focus)))
    (if location
        (emacsvox-eat--submit location facts (if inspection 'inspection 'navigation) nil
                              (unless inspection 'replaceable) (unless inspection key))
      (emacsvox-aural-submit-actions :facts facts :module 'eat :occasion 'navigation :lane 'main
                                     :delivery-policy 'replaceable :replacement-key key))))

(defun emacsvox-eat--editor-present-boundary (percent screen)
  "Read the destination line and give the usual PERCENT position notification."
  (let ((point (emacsvox-eat--vim-point screen))
        (emacsvox-aural-submission-module 'eat))
    (emacsvox-icon 'large-movement)
    (if (string-blank-p (plist-get point :line)) (emacsvox-eat--editor-blank-row)
      (emacsvox-eat--editor-say
       (emacsvox-eat--vim-navigation-line point) 'navigation))
    (tts-notify (emacsvox-speak--percentage-description percent))))

(defun emacsvox-eat--editor-present-row (content screen diff after file-row row-mode)
  "Retain CONTENT at AFTER in SCREEN, adding focus evidence to DIFF.
FILE-ROW identifies the reached line.  ROW-MODE can accompany a motion."
  (let* ((row (plist-get after :row)) (text (emacsvox-eat--editor-text content))
         (identity (list 'cursor-row (plist-get screen :generation) row
                         file-row (plist-get after :window) text))
         (focus (list :kind 'cursor-row :text text :row-start row :row-end row
                      :column-start (or (car (plist-get after :window)) 0) :confidence 'medium
                      :generation (plist-get screen :generation) :screen-serial emacsvox-eat--update-serial
                      :identity identity)))
    (emacsvox-eat--retain-focus diff focus)
    (when (emacsvox-eat--claim-focus identity row-mode)
      (if (string-blank-p (plist-get after :line)) (emacsvox-eat--editor-blank-row row-mode)
        (emacsvox-eat--editor-say (if row-mode (concat row-mode ". " text) text) 'navigation)))))

(defun emacsvox-eat--present-editor-results (result screen diff)
  "Retain and present the editor's ordered RESULT for SCREEN and DIFF."
  (when-let* ((status (plist-get result :status)))
    (emacsvox-eat--retain-status status))
  (pcase-dolist (`(,kind ,_reason ,value . ,details) (plist-get result :results))
    (pcase kind
      ('output
       (unless (eq emacsvox-eat-verbosity 'terse)
         (emacsvox-eat--submit value (emacsvox-eat--facts 'command-output 'command-output-received) 'continuous)))
      ('file-boundary (emacsvox-eat--editor-present-boundary value screen))
      ('echo (emacsvox-eat--editor-present-echo value (car details)))
      ('blank-location (emacsvox-eat--editor-blank-row value))
      ('row (apply #'emacsvox-eat--editor-present-row value screen diff details))
      ('removed (emacsvox-eat--editor-say (string-trim-right (emacsvox-eat--deleted-text-content value '(:action delete))) 'deletion))
      ('new-line (emacsvox-eat--editor-say (and emacsvox-line-echo value) 'line-created))
      ('recording (emacsvox-eat--editor-say value 'status 'open-object))
      ('recording-ended (emacsvox-eat--editor-say value 'status 'close-object))
      ('selection-start (emacsvox-eat--editor-say value 'status 'mark-object))
      ('match-location (emacsvox-eat--editor-say value 'navigation))
      ('copy (emacsvox-eat--editor-say value 'edit 'mark-object))
      ('indent (emacsvox-eat--editor-say value 'edit 'fill-object))
      ('fold-opened (emacsvox-eat--editor-say value 'navigation 'open-object))
      ('fold-closed (emacsvox-eat--editor-say value 'navigation 'close-object))
      ('mark (emacsvox-eat--editor-say value 'navigation 'mark-object))
      ('jump (emacsvox-eat--editor-say value 'navigation 'large-movement))
      (_ (emacsvox-eat--editor-say value kind)))))

(defun emacsvox-eat--cancel-editor-checks ()
  "Release both checks for a pending editor command."
  (emacsvox-eat--disarm 'emacsvox-eat--vim-expiry)
  (emacsvox-eat--disarm 'emacsvox-eat--vim-quiet-timer))

(defun emacsvox-eat--vim-forget-input ()
  "End feedback for the previous editor command."
  (emacsvox-eat--cancel-editor-checks)
  (emacsvox-eat--vim-clear-input))

(defun emacsvox-eat--vim-reset ()
  "Release the editor's pending work and all evidence about its document."
  (emacsvox-eat--cancel-editor-checks)
  (emacsvox-eat--vim-clear-state))

(defun emacsvox-eat--vim-expire (buffer)
  "Release pending input in BUFFER even if the peer never redraws."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let ((remaining (- emacsvox-eat--vim-deadline (float-time))))
        (if (<= remaining 0) (emacsvox-eat--vim-forget-input)
          (emacsvox-eat--arm 'emacsvox-eat--vim-expiry remaining nil #'emacsvox-eat--vim-expire buffer))))))

(defun emacsvox-eat--vim-record-key (event count screen)
  "Associate delivered EVENT with COUNT and SCREEN until the reader deadline."
  (let ((now (float-time)))
    (emacsvox-eat--disarm 'emacsvox-eat--vim-quiet-timer)
    (emacsvox-eat--vim-interpret event count screen now)
    (cond
     ((not emacsvox-eat--vim-keys) (emacsvox-eat--disarm 'emacsvox-eat--vim-expiry))
     ((not emacsvox-eat--vim-expiry)
      (emacsvox-eat--arm 'emacsvox-eat--vim-expiry (- emacsvox-eat--vim-deadline now) nil
            #'emacsvox-eat--vim-expire (current-buffer))))))

(defun emacsvox-eat--vim-quiet-response (buffer keys result)
  "Check whether delivered KEYS in BUFFER prove the proposed RESULT."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (and (eq emacsvox-eat-application-profile 'vim)
                 (not emacsvox-eat--secure-input-active-p) (emacsvox-eat--foreground-p)
                 (emacsvox-eat--following-live-p))
        (when-let* ((screen emacsvox-eat--screen-snapshot)
                    (answer (emacsvox-eat--vim-quiet-result keys result screen (float-time))))
          (emacsvox-eat--disarm 'emacsvox-eat--vim-quiet-timer)
          (unless emacsvox-eat--vim-keys (emacsvox-eat--disarm 'emacsvox-eat--vim-expiry))
          (emacsvox-eat--present-editor-results answer screen nil))))))

(defun emacsvox-eat--vim-after-send ()
  "Schedule one response if the delivered editor command can leave no redraw."
  (when-let* ((plan (emacsvox-eat--vim-quiet-plan)))
    (emacsvox-eat--arm 'emacsvox-eat--vim-quiet-timer (plist-get plan :delay) #'emacsvox-eat--vim-forget-input
          #'emacsvox-eat--vim-quiet-response (current-buffer) (plist-get plan :keys)
          (plist-get plan :result))))

(defun emacsvox-eat--vim-settled (baseline screen diff automatic)
  "Resolve a settled DIFF from BASELINE to SCREEN using AUTOMATIC eligibility."
  (let ((result (emacsvox-eat--vim-resolve baseline screen diff automatic
                              (float-time) emacsvox-eat--last-bell-at)))
    (unless emacsvox-eat--vim-keys (emacsvox-eat--cancel-editor-checks))
    (emacsvox-eat--present-editor-results result screen diff)))

(provide 'emacsvox-eat-editor)
;;; emacsvox-eat-editor.el ends here

;;; emacsvox-terminal-input.el --- Associate delivered keys with terminal feedback  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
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

(defun emacsvox-terminal--present-history (content)
  "Read the bounded editable CONTENT selected by terminal history navigation."
  (emacsvox-eat--submit
   (or content "Empty terminal history input")
   (emacsvox-eat--facts
    'command-input 'focus-entered 'history-navigation
    '(:command-input-origin history))
   'navigation 'select-object 'replaceable
   (emacsvox-eat--terminal-delivery-key 'history-navigation)))

(defun emacsvox-eat--present-prompt-navigation ()
  "Present the line reached by explicit shell-prompt navigation."
  (let* ((line
          (car (emacsvox-eat--display-content
                (line-beginning-position) (line-end-position) nil)))
         (content (emacsvox-eat--bounded-output (list line))))
    (emacsvox-eat--submit
     (if (and content (not (string-empty-p (string-trim content))))
         content
       "Blank terminal prompt line")
     (emacsvox-eat--facts
      'command-prompt 'focus-entered 'prompt-navigation)
     'navigation 'item 'replaceable
     (emacsvox-eat--terminal-delivery-key 'prompt-navigation))))

(defun emacsvox-terminal--prepare-paste (text)
  "End pending edits and identify the expected echo of pasted TEXT."
  (emacsvox-eat--profile-call :cancel)
  (emacsvox-eat--output-input-boundary nil t)
  (emacsvox-terminal--observe-paste text)
  (emacsvox-eat--resolve-deletion-as-cue)
  (emacsvox-eat--cancel-completion)
  (emacsvox-eat--remember-input-row-offset)
  (emacsvox-eat--reset-editing))

(defun emacsvox-terminal--present-paste (&optional label text)
  "Read bounded keyboard yank TEXT or announce LABEL for a paste."
  (emacsvox-eat--submit
   (or (and (stringp text)
            (emacsvox-eat--bounded-output
             (split-string (substring-no-properties text) "\n" nil)))
       label "Pasted terminal input")
   (emacsvox-eat--facts
    'command-input 'object-changed nil '(:command-input-origin copied))
   'edit 'yank-object))

(defun emacsvox-eat--interrupt-for-submit ()
  "Stop main speech before submitting foreground terminal input."
  (when (and (emacsvox-terminal--live-p)
             (not emacsvox-eat--interpretation-paused) (emacsvox-eat--foreground-p))
    ;; Output chunks remain ordered.  The input boundary, rather than every
    ;; arriving chunk, makes the preceding response obsolete.
    (tts-stop)))

(defun emacsvox-terminal--prepare-input (count event)
  "Prepare the active reader for COUNT copies of terminal EVENT."
  (let* ((tab-p (emacsvox-eat--tab-event-p event))
         (direction (emacsvox-eat--navigation-direction event))
         (unit (emacsvox-eat--input-navigation-unit event count))
         (action (emacsvox-eat--raw-input-action event))
         (alternate-screen-p
          (plist-get emacsvox-eat--screen-snapshot :alternate-screen))
         reply-key plan)
    (emacsvox-eat--check-origin)
    (emacsvox-eat--accept-pending-activity emacsvox-eat--screen-snapshot)
    (setq reply-key (and (not emacsvox-eat--mux-prefix)
                         (emacsvox-eat--reply-key-p emacsvox-eat--screen-snapshot event count)
                         (emacsvox-eat--automatic-eligible-p)))
    (emacsvox-eat--take-mux-request)
    (unless reply-key
      (unless (emacsvox-eat--capturing-activity emacsvox-eat--screen-snapshot)
        (emacsvox-eat--cancel-activity-action))
      (emacsvox-eat--output-input-boundary
       (eq action 'submit)
       (and (not action) (not direction) (not tab-p) (characterp event) (>= event 32))))
    (unless (memq action emacsvox-eat--deletion-actions)
      (emacsvox-eat--resolve-deletion-as-cue))
    (cond
     ((or emacsvox-eat--interpretation-paused reply-key))
     ;; A delayed paste can look like a completion list or a history row.
     ;; Send the key without interpreting a screen still showing input.
     ((or (eq emacsvox-eat--output-skip-row-p 'protected)
          (emacsvox-eat--matching-paste-p))
      (when (and (eq action 'submit) (> (or count 1) 0))
        (emacsvox-eat--interrupt-for-submit)))
     ((plist-get emacsvox-eat--screen-snapshot :mux-control)
      (when (eq action 'submit) (emacsvox-eat--interrupt-for-submit)))
     ((emacsvox-eat--profile-reader)
      (when (and (not emacsvox-eat--secure-input-active-p) (not emacsvox-eat--profile-suspended)
                 (emacsvox-eat--foreground-p) (emacsvox-eat--following-live-p))
        (when (eq action 'submit) (emacsvox-eat--interrupt-for-submit))
        (emacsvox-eat--when-delivered #'emacsvox-eat--accept-profile-key event count emacsvox-eat--screen-snapshot)))
     ((emacsvox-eat--capturing-activity emacsvox-eat--screen-snapshot)
      (emacsvox-eat--cancel-completion)
      (emacsvox-eat--cancel-deletion)
      (when (eq action 'submit) (emacsvox-eat--interrupt-for-submit))
      (let ((activity (plist-get emacsvox-eat--screen-snapshot :activity)))
        (unless (and (not emacsvox-eat--secure-input-active-p) (emacsvox-eat--foreground-p)
                     (eq (emacsvox-eat--activity-key activity event action direction count) 'edit)
                     (or (plist-get activity :direct) (emacsvox-eat--alternate-editing-p))
                     (not action) (characterp event) (>= event 32)
                     (emacsvox-eat--record-input event))
          (emacsvox-eat--take-input-echo))))
     ((and tab-p (emacsvox-terminal--live-p)
           (or (not alternate-screen-p)
               (and (emacsvox-eat--alternate-editing-p)
                    (emacsvox-eat--raw-input-feedback-eligible-p)
                    (emacsvox-eat--alternate-shell-input emacsvox-eat--screen-snapshot))))
      (emacsvox-eat--take-input-echo)
      (emacsvox-eat--remember-input-row-offset)
      (emacsvox-eat--capture-completion (emacsvox-terminal--cursor)))
     ((and (or alternate-screen-p (plist-get emacsvox-eat--screen-snapshot :reader-field))
           ;; A pending field echo still owns its submission.
           (not (and emacsvox-eat--recent-input
                     (<= (float-time) (caddr emacsvox-eat--recent-input))))
           (setq plan (emacsvox-eat--navigation-plan
                       emacsvox-eat--screen-snapshot event action direction count))
           (emacsvox-eat--automatic-eligible-p))
      (emacsvox-eat--cancel-completion)
      (emacsvox-eat--reset-editing)
      (when (eq action 'submit) (emacsvox-eat--interrupt-for-submit))
      (emacsvox-eat--when-delivered #'emacsvox-eat--start-reader-plan plan))
     (direction
      (emacsvox-eat--cancel-completion)
      (when (and tab-p alternate-screen-p
                 (not (emacsvox-eat--alternate-editing-p))
                 (emacsvox-eat--alternate-shell-input emacsvox-eat--screen-snapshot))
        (emacsvox-eat--diagnose-output
         'retained (if (eq emacsvox-eat--alternate-screen-editing 'automatic)
                       'editing-window-unconfirmed 'alternate-editing-off)))
      (when (and (memq direction '(up down))
                 (not alternate-screen-p))
        (emacsvox-eat--remember-input-row-offset))
      (emacsvox-eat--record-navigation-intent direction unit))
     (action
      (emacsvox-eat--cancel-completion)
      (when (eq action 'submit)
        (when (> (or count 1) 0)
          (emacsvox-eat--interrupt-for-submit)
          (when (= (or count 1) 1) (emacsvox-eat--remember-alternate-submit))
          (emacsvox-terminal--call :before-submit))
        (emacsvox-eat--forget-input-row))
      (emacsvox-eat--reset-editing))
     (t
      (emacsvox-eat--cancel-completion)
      (emacsvox-eat--record-input event)))))

(defun emacsvox-terminal--deliver-input (count event send)
  "Call SEND once and commit COUNT copies of EVENT only after delivery.
Keep the terminal's encoder, return value and error handling intact."
  (let* ((action (emacsvox-eat--raw-input-action event))
         emacsvox-eat--prepared-input serial completed result)
    (unwind-protect
        (progn
          (let ((emacsvox-eat--preparing-input t))
            (emacsvox-terminal--prepare-input count event))
          (setq serial (emacsvox-eat--begin-deletion action count emacsvox-eat--mux-prefix)
                result (funcall send)
                completed t))
      (if (and completed (not (emacsvox-eat--check-origin)))
          (progn
            (emacsvox-eat--commit-deletion serial)
            (when-let* ((path (emacsvox-eat--delivered-control-key event action count)))
              (emacsvox-eat--mux-await-result path)))
        (emacsvox-eat--cancel-terminal-action)))
    result))

(provide 'emacsvox-terminal-input)
;;; emacsvox-terminal-input.el ends here

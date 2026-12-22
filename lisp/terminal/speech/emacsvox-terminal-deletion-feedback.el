;;; emacsvox-terminal-deletion-feedback.el --- Feedback for terminal deletions  -*- lexical-binding: t; -*-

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

;; Shells, editable fields and editors report verified removals here.
;; A cue for an ambiguous edit carries no screen text.

;;; Code:

(require 'emacsvox-terminal-submission)
(require 'emacsvox-terminal-output)

(defconst emacsvox-terminal--maximum-deletion-characters 32
  "Maximum characters spoken from one observed deletion burst.")

(defun emacsvox-terminal--deleted-character-name (character)
  "Return a nonempty spoken name for deleted CHARACTER."
  (let ((name (and character (tts-char-to-speech character))))
    (if (and name (not (string-empty-p (string-trim name))))
        (string-trim name)
      (char-to-string character))))

(defun emacsvox-terminal--deleted-text-content (text action count)
  "Bound and name TEXT removed by ACTION repeated COUNT times."
  (let* ((length (length text))
         (limit (min length emacsvox-terminal--maximum-deletion-characters))
         (additional (- length limit))
         (bounded
          (if (eq action 'backspace)
              (substring text (- length limit))
            (substring text 0 limit)))
         (content
          (cond
           ((and (> (or count 1) 1) (memq action '(backspace delete)))
            (let ((characters (string-to-list bounded)))
              (when (eq action 'backspace)
                (setq characters (nreverse characters)))
              (mapconcat
               (lambda (char)
                 (if (emacsvox-is-alpha-p char)
                     (char-to-string char)
                   (emacsvox-terminal--deleted-character-name char)))
               characters " ")))
           (t
            (let ((sanitized
                   (emacsvox-terminal--sanitize-output-row bounded)))
              (if (string-empty-p (string-trim sanitized))
                  (mapconcat
                   #'emacsvox-terminal--deleted-character-name
                   (string-to-list sanitized) " ")
                sanitized))))))
    (when (> additional 0)
      (setq content
            (format "%s, %d additional characters deleted"
                    content additional)))
    content))

(defun emacsvox-terminal--deletion-facts (current)
  "Describe an edit and identify CURRENT command input when applicable."
  (emacsvox-terminal--facts
   'command-input 'object-changed nil
   (if current '(:command-input-origin current :edit-operation deletion)
     '(:edit-operation deletion))))

(defun emacsvox-terminal--present-deletion-cue ()
  "Present an action-only cue for an ambiguous terminal deletion."
  (emacsvox-aural-submit-actions
   :facts (emacsvox-terminal--deletion-facts t)
   :module 'eat :occasion 'edit
   :delivery-policy 'replaceable
   :replacement-key (emacsvox-terminal--delivery-key 'deletion)))

(defun emacsvox-terminal--present-deletion (content &optional current)
  "Present a deleted character or a prepared description in CONTENT.
Only edits to CURRENT command input replace earlier deletion feedback."
  (cond
   ((characterp content)
    (let ((emacsvox-aural-submission-module 'eat)
          (emacsvox-aural-submission-occasion 'edit))
      (emacsvox-speak-edit-operation 'deletion)
      (emacsvox-speak-this-char content)))
   (current
    (emacsvox-terminal--submit content (emacsvox-terminal--deletion-facts t)
                               'edit nil 'replaceable (emacsvox-terminal--delivery-key 'deletion)))
   (t (emacsvox-terminal--submit content (emacsvox-terminal--deletion-facts nil) 'edit))))

(defun emacsvox-terminal--present-removed-text (text &optional action count)
  "Present verified TEXT removed by a command input ACTION repeated COUNT times.
Editors supply the removed text alone and omit trailing padding."
  (emacsvox-terminal--present-deletion
   (if (length= text 1)
       (aref text 0)
     (let ((description (emacsvox-terminal--deleted-text-content text action count)))
       (if action description (string-trim-right description))))
   action))

(provide 'emacsvox-terminal-deletion-feedback)
;;; emacsvox-terminal-deletion-feedback.el ends here

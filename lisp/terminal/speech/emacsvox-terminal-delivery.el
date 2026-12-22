;;; emacsvox-terminal-delivery.el --- Deliver terminal speech decisions  -*- lexical-binding: t; -*-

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

;; Each settled response has a kind, a fixed reason and an optional value.
;; Only the reason crosses into review history and diagnostic records. A
;; response with no reason accompanies another result or delegates to an
;; editor that records its own decision. Never queue a screen or payload.

;;; Code:

(require 'emacsvox-terminal-interaction)
(require 'emacsvox-terminal-presentation)
(require 'emacsvox-terminal-completion-feedback)
(require 'emacsvox-terminal-deletion-feedback)

(defun emacsvox-terminal--deliver-position (value)
  "Present the destination or character and optional cue in VALUE."
  (let ((target (car value))
        (cue (cadr value)))
    (if (characterp target)
        (progn
          (when cue (emacsvox-icon cue))
          (emacsvox-speak-this-char target))
      (emacsvox-terminal--submit
       target (emacsvox-terminal--facts 'command-output 'focus-entered 'output-navigation)
       'navigation cue 'replaceable (emacsvox-terminal--delivery-key 'focus)))))

(defun emacsvox-terminal--deliver-response (response &optional diff snapshot)
  "Deliver one selected RESPONSE for DIFF at SNAPSHOT, preserving its reason.
Leave timing limits, replacement keys and the configured cues to presenters."
  (let ((kind (car response))
        (reason (cadr response))
        (value (nth 2 response))
        (after (memq (car response) '(removed deletion-cue scroll))))
    ;; Report direct edits and exposed rows after the edit or line cue.
    (when (and reason (not after))
      (emacsvox-terminal--diagnose-output
       (if (eq kind 'retained) 'retained 'presentation-selected) reason (nth 3 response)))
    (pcase kind
      ((or 'nil 'silent 'retained) nil)
      ('status (emacsvox-terminal--present-status value))
      ('command (emacsvox-terminal--present-command-output (car value) (cdr value)))
      ('screen (emacsvox-terminal--present-output-rows value))
      ('transition (emacsvox-terminal--present-alternate-screen-transitions value))
      ('exit (emacsvox-terminal--submit
              (car value) (emacsvox-terminal--facts 'command-interaction 'operation-completed)
              'state-change (cadr value)))
      ('removed (apply #'emacsvox-terminal--present-removed-text value))
      ('deletion-cue (emacsvox-terminal--present-deletion-cue))
      ('inline (emacsvox-terminal--present-inline-completion value))
      ('candidates (emacsvox-terminal--present-completion-output value))
      ('question (emacsvox-terminal--present-question value diff snapshot))
      ('focus (emacsvox-terminal--present-likely-focus value))
      ((or 'line 'scroll) (emacsvox-terminal--present-scroll-line value))
      ('movement (emacsvox-terminal--present-main-screen-navigation value))
      ((or 'rows 'selection) (emacsvox-terminal--present-reader-focus kind (car value) (cdr value)))
      ('prompt (emacsvox-terminal--present-ready-prompt value))
      ('reply (emacsvox-terminal--submit
               value (emacsvox-terminal--facts 'command-output 'command-output-received) 'continuous))
      ('metadata
       (emacsvox-terminal--present-metadata-change diff snapshot)
       (emacsvox-terminal--present-prompt-status diff))
      ('position (emacsvox-terminal--deliver-position value))
      ('profile (emacsvox-terminal--submit
                 (car value) (emacsvox-terminal--facts 'command-interaction 'state-changed)
                 'state-change (cadr value)))
      ('editor (emacsvox-terminal--profile-call :present value snapshot diff))
      (_ (error "Unknown terminal response kind %S" kind)))
    (when after
      (emacsvox-terminal--diagnose-output 'presentation-selected reason)
      (emacsvox-terminal--retain-screen-change diff snapshot))))

(provide 'emacsvox-terminal-delivery)
;;; emacsvox-terminal-delivery.el ends here

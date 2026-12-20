;;; emacsvox-deadgrep.el --- Speech-enable DEADGREP -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2007, 2011, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop deadgrep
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
;; DEADGREP ==  Front-end to ripgrep.

;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-aural-submission)

(declare-function emacsvox-speak--present-physical-line "emacsvox-speak")

;;;  Map Faces:

(voice-setup-add-map
 '(
   (deadgrep-filename-face voice-smoothen)
   (deadgrep-match-face voice-animate)
   (deadgrep-meta-face voice-annotate)
   (deadgrep-regexp-metachar-face voice-lighten)
   (deadgrep-search-term-face voice-bolden)))

;;;  Interactive Commands:

(defun emacsvox-deadgrep--present-heading (visible)
  "Read the file heading with the new VISIBLE state of its matches."
  (let ((facts (append '(:role heading :events (visibility-changed))
                       (if visible '(:visibility expanded)
                         '(:visibility folded :states (folded)))))
        (actions (list (emacsvox-aural-compatibility-icon (if visible 'on 'off)))))
    (if tts-quiet
        (emacsvox-aural-submit-actions
         :module 'deadgrep :occasion 'state-change :facts facts
         :compatibility-actions actions)
      (emacsvox-aural-call-with-submission
       #'emacsvox-speak--present-physical-line
       :module 'deadgrep :occasion 'state-change :facts facts
       :delivery-policy 'replaceable :interruption-policy 'lane
       :arguments (list nil actions (list 'deadgrep-heading (pos-bol)))))))

(defun emacsvox--advice-deadgrep-toggle-file-results-around (original &rest args)
  "Report a change only when ORIGINAL hides or shows the first result."
  (if (not (ems-interactive-p 'deadgrep-toggle-file-results))
      (apply original args)
    (let* ((start (pos-bol 2))
           (before (not (invisible-p start))))
      (prog1 (apply original args)
        (let ((visible (not (invisible-p start))))
          (if (eq before visible)
              (emacsvox-speak-line)
            (emacsvox-deadgrep--present-heading visible)))))))

(defun emacsvox--advice-deadgrep-after (&rest _)
  "Speak after opening a Deadgrep results buffer."
  (when (ems-interactive-p 'deadgrep)
    (emacsvox-speak-mode-line)))

(defconst emacsvox-deadgrep--visit-targets
  '(deadgrep-visit-result-other-window deadgrep-visit-result)
  "Deadgrep commands that visit a result.")

(cl-loop
 for target in emacsvox-deadgrep--visit-targets
 for advice-function =
 (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(defun ,advice-function (&rest _)
     "Speak after visiting a Deadgrep result."
     (when (ems-interactive-p ',target)
       (emacsvox-icon 'select-object)
       (emacsvox-speak-line)
       (emacsvox-icon 'open-object)))))

(defconst emacsvox-deadgrep--movement-targets
  '(deadgrep-forward-match
    deadgrep-forward
    deadgrep-backward-match
    deadgrep-backward
    deadgrep-forward-filename
    deadgrep-backward-filename)
  "Deadgrep result navigation commands.")

(cl-loop
 for target in emacsvox-deadgrep--movement-targets
 for advice-function =
 (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(defun ,advice-function (&rest _)
     "Speak after moving through Deadgrep results."
     (when (ems-interactive-p ',target)
       (let ((emacsvox-show-point t))
         (emacsvox-icon 'large-movement)
         (emacsvox-speak-line))))))

(defconst emacsvox-deadgrep--advice-targets
  (append '(deadgrep)
          emacsvox-deadgrep--visit-targets
          emacsvox-deadgrep--movement-targets)
  "Current Deadgrep targets that receive native after advice.")

(defun emacsvox-deadgrep--install-advice ()
  "Install advice after the optional Deadgrep package loads."
  (when (fboundp 'deadgrep-toggle-file-results)
    (advice-add 'deadgrep-toggle-file-results :around
                #'emacsvox--advice-deadgrep-toggle-file-results-around
                '((name . emacsvox))))
  (dolist (target emacsvox-deadgrep--advice-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target :after function '((name . emacsvox)))))))

(with-eval-after-load 'deadgrep
  (emacsvox-deadgrep--install-advice))

(provide 'emacsvox-deadgrep)

;;; emacsvox-deadgrep.el ends here

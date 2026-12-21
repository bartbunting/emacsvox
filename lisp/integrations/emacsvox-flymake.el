;;; emacsvox-flymake.el --- Speech-enable FLYMAKE  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2007, 2019, T. V. Raman
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop flymake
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
;; Speech-enable flymake

;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-aural-submission)
(require 'flymake)

;;;  Map Faces:

(voice-setup-add-map 
 '(
   (flymake-error voice-monotone)
   (flymake-note voice-smoothen)
   (flymake-warning voice-animate)))

;;;  Interactive Commands:

(defvar emacsvox--message-presenter)
(defvar emacsvox-last-message)
(defvar ems--message-filter)
(declare-function emacsvox-speak--present-physical-line "emacsvox-speak")

(defun emacsvox-flymake--present (diagnostic)
  "Read DIAGNOSTIC and the destination line on the same speech connection."
  (let ((cue (list (emacsvox-aural-compatibility-icon 'large-movement))))
    ;; Keep the diagnostic even when the destination uses only a line tone.
    (when diagnostic
      (setq emacsvox-last-message (emacsvox-aural--replay-copy diagnostic))
      (tts-with-punctuations 'all
        (emacsvox-aural-submit
         diagnostic :module 'flymake :occasion 'navigation
         :compatibility-actions cue))
      (setq cue nil))
    (emacsvox-aural-call-with-submission
     #'emacsvox-speak--present-physical-line
     :arguments (list nil cue) :module 'flymake :occasion 'navigation
     :facts '(:events (focus-entered))
     :delivery-policy (when diagnostic 'ordered)
     :interruption-policy (when diagnostic 'none))))

(defun emacsvox-flymake--navigate (command original &rest arguments)
  "Read the diagnostic displayed by COMMAND running ORIGINAL with ARGUMENTS."
  (if (not (ems-interactive-p command))
      (apply original arguments)
    (let* ((outer (bound-and-true-p emacsvox--message-presenter))
           diagnostic
           (presenter
            (lambda (args result)
              (or (and outer (funcall outer args result))
                  ;; The two source commands display the diagnostic overlay's
                  ;; help text.  Keep unrelated messages on their usual path.
                  (when (and (not (eq command 'flymake-goto-diagnostic))
                             (equal (car args) "%s")
                             (get-char-property (point) 'flymake-diagnostic)
                             (stringp result))
                    (when (and emacsvox-speak-messages (not inhibit-message)
                               (not (and (bound-and-true-p ems--message-filter)
                                         (string-match-p ems--message-filter result))))
                      (let ((text (emacsvox-aural--feedback-copy result t)))
                        (unless (string-blank-p text) (setq diagnostic text))))
                    t)))))
      (prog1 (let ((emacsvox--message-presenter presenter))
               (apply original arguments))
        (emacsvox-flymake--present diagnostic)))))

(dolist (command '(flymake-goto-diagnostic flymake-goto-next-error flymake-goto-prev-error))
  (advice-add command :around (apply-partially #'emacsvox-flymake--navigate command)
              '((name . emacsvox))))

;; `flymake-proc-compile' calls `compile' interactively.  Its return
;; only means that compilation started.  The compilation hooks report
;; the launch and the eventual outcome.

(provide 'emacsvox-flymake)

;;; emacsvox-flymake.el ends here

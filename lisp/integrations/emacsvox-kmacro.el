;;; emacsvox-kmacro.el --- Speech-enable KMacros -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, kmacro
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
;;;   Introduction
;; speech-enables kmacro --- a kbd macro interface

;;  required modules

;;; Code:
(require 'emacsvox-preamble)
(require 'emacsvox-aural-submission)
(require 'kmacro)

;;;  bind keys 

(global-set-key [f13] 'kmacro-start-macro-or-insert-counter)
(global-set-key [f14] 'kmacro-end-or-call-macro)

;;;  Advice interactive commands

(defun emacsvox-kmacro--recording (cue text)
  "Give CUE for the recording change and speak TEXT when messages are on."
  (let ((options (list :module 'kmacro :occasion 'state-change
                       :facts '(:events (state-changed))
                       :compatibility-actions
                       (list (emacsvox-aural-compatibility-icon cue)))))
    (if (and emacsvox-speak-messages (not inhibit-message))
        (apply #'emacsvox-aural-submit text options)
      (apply #'emacsvox-aural-submit-actions options))))

(defun emacsvox-kmacro--start (command original args)
  "Report recording only if COMMAND's ORIGINAL starts it with ARGS."
  (let ((starting (and (ems-interactive-p command)
                       (not defining-kbd-macro) (not executing-kbd-macro))))
    (prog1 (apply original args)
      (when (and starting defining-kbd-macro)
        (let ((text (if (eq defining-kbd-macro 'append)
                        "Appending to keyboard macro"
                      "Recording keyboard macro")))
          (let ((emacsvox-speak-messages nil)) (message "%s" text))
          (emacsvox-kmacro--recording 'open-object text))))))

(defun emacsvox--advice-kmacro-start-macro-around (original &rest args)
  "Announce a successful start by ORIGINAL with ARGS."
  (emacsvox-kmacro--start 'kmacro-start-macro original args))

(advice-add 'kmacro-start-macro :around
            #'emacsvox--advice-kmacro-start-macro-around)

(defun emacsvox--advice-kmacro-start-macro-or-insert-counter-around (original &rest args)
  "Distinguish recording from inserting the counter with ORIGINAL and ARGS."
  (emacsvox-kmacro--start
   'kmacro-start-macro-or-insert-counter original args))

(advice-add 'kmacro-start-macro-or-insert-counter :around
            #'emacsvox--advice-kmacro-start-macro-or-insert-counter-around)

(defun emacsvox-kmacro--second-p ()
  "Check for a second macro without popping the ring as Kmacro does."
  (and kmacro-ring (or last-kbd-macro (cdr kmacro-ring))))

(defvar emacsvox-kmacro--repeating nil
  "Non-nil while the repeat command delegates to the ordinary end or call.")

(defvar emacsvox--message-presenter)

(defun emacsvox-kmacro--finish (original args)
  "Let ORIGINAL finish recording with ARGS before giving the result."
  (let* ((outer (bound-and-true-p emacsvox--message-presenter))
         (empty nil)
         (emacsvox--message-presenter
          (lambda (arguments result)
            ;; An empty recording can restore a previous macro.  Looking
            ;; at last-kbd-macro afterwards would report a false success.
            (if (equal (car arguments) "Ignore empty macro")
                (setq empty t)
              (and outer (funcall outer arguments result))))))
    (prog1 (apply original args)
      (unless defining-kbd-macro
        (emacsvox-kmacro--recording
         'close-object (if empty "Empty macro ignored" "Finished defining kbd macro."))))))

(defun emacsvox--advice-kmacro-end-macro-around (original &rest args)
  "Follow the direct end command through ORIGINAL with ARGS."
  (if (and defining-kbd-macro (ems-interactive-p 'kmacro-end-macro))
      (emacsvox-kmacro--finish original args)
    (apply original args)))

(advice-add 'kmacro-end-macro :around #'emacsvox--advice-kmacro-end-macro-around)

(defun emacsvox--advice-kmacro-end-or-call-macro-around (original &rest args)
  "Distinguish finishing from playback when ORIGINAL runs with ARGS."
  (cond
   ((not (ems-interactive-p (if emacsvox-kmacro--repeating
                                'kmacro-end-or-call-macro-repeat
                              'kmacro-end-or-call-macro)))
    (apply original args))
   (defining-kbd-macro (emacsvox-kmacro--finish original args))
   (t
    (when (or (and (eq this-command 'kmacro-view-macro) kmacro-view-last-item)
              (if (consp (car args)) (emacsvox-kmacro--second-p) last-kbd-macro))
      (emacsvox-icon (if emacsvox-kmacro--repeating 'select-object 'open-object))
      (message "Calling macro."))
    (apply original args))))

(advice-add 'kmacro-end-or-call-macro :around
            #'emacsvox--advice-kmacro-end-or-call-macro-around)

(defun emacsvox--advice-kmacro-end-or-call-macro-repeat-around (original &rest args)
  "Use the repeat cue when ORIGINAL delegates the operation with ARGS."
  (let ((emacsvox-kmacro--repeating t))
    (apply original args)))

(advice-add 'kmacro-end-or-call-macro-repeat :around
            #'emacsvox--advice-kmacro-end-or-call-macro-repeat-around)

(defun emacsvox--advice-kmacro-edit-macro-repeat-after (&rest _)
  "speak."
  (when (ems-interactive-p 'kmacro-edit-macro-repeat)
    (emacsvox-icon 'open-object) (emacsvox-speak-mode-line)))

(advice-add 'kmacro-edit-macro-repeat :after
            #'emacsvox--advice-kmacro-edit-macro-repeat-after)

(defun emacsvox--advice-kmacro-call-ring-2nd-repeat-before (&rest _)
  "Announce the second macro only if the ring has one."
  (when (and (ems-interactive-p 'kmacro-call-ring-2nd-repeat)
             (emacsvox-kmacro--second-p))
    (message "Calling second macro from ring.")))

(advice-add 'kmacro-call-ring-2nd-repeat :before
            #'emacsvox--advice-kmacro-call-ring-2nd-repeat-before)

(defun emacsvox--advice-kmacro-call-macro-around (orig-fun &rest args)
  "Speech-enabled by emacsvox."
  (let ((emacsvox-speak-messages nil))
    (apply orig-fun args)))

(advice-add 'kmacro-call-macro :around
            #'emacsvox--advice-kmacro-call-macro-around)

(defun emacsvox--advice-kmacro-call-last-kbd-macro-around
    (orig-fun &rest args)
  "Speech-enabled by emacsvox."
  (let ((emacsvox-speak-messages t))
    (apply orig-fun args)))

(advice-add 'call-last-kbd-macro :around
            #'emacsvox--advice-kmacro-call-last-kbd-macro-around)

(provide 'emacsvox-kmacro)

;;; emacsvox-kmacro.el ends here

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

(autoload 'emacsvox--point-adjustment-pending-p "emacsvox-advice")
(autoload 'emacsvox--after-point-adjustment "emacsvox-advice")
(declare-function emacsvox-speak--present-physical-line "emacsvox-speak")
(declare-function emacsvox-speak--visible-text-p "emacsvox-speak")

;;;  Map Faces:

(voice-setup-add-map
 '(
   (deadgrep-filename-face voice-smoothen)
   (deadgrep-match-face voice-animate)
   (deadgrep-meta-face voice-annotate)
   (deadgrep-regexp-metachar-face voice-lighten)
   (deadgrep-search-term-face voice-bolden)))

;;;  Interactive Commands:

(defun emacsvox-deadgrep--heading-facts (visible event)
  "Describe EVENT at a heading with VISIBLE or folded results."
  (append (list :role 'heading :events (list event))
          (if visible '(:visibility expanded)
            '(:visibility folded :states (folded)))))

(defun emacsvox-deadgrep--present-heading (visible)
  "Read the file heading with the new VISIBLE state of its matches."
  (let ((facts (emacsvox-deadgrep--heading-facts visible 'visibility-changed))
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
 (intern (format "emacsvox--advice-%s-around" target))
 do
 (eval
  `(defun ,advice-function (original &rest args)
     "Speak when ORIGINAL with ARGS leaves the results for a file."
     (if (not (ems-interactive-p ',target))
         (apply original args)
       (let ((source (current-buffer)))
         (prog1 (apply original args)
           (if (eq source (current-buffer))
               (emacsvox-aural-submit
                "No result here" :module 'deadgrep :occasion 'navigation
                :facts '(:events (operation-failed)))
             (let ((emacsvox-aural-submission-module 'deadgrep)
                   (emacsvox-aural-submission-facts '(:events (focus-entered))))
               (emacsvox-speak--present-physical-line
                nil (list (emacsvox-aural-compatibility-icon 'open-object))
                (list 'deadgrep-visit (point)))))))))))

(defconst emacsvox-deadgrep--movement-targets
  '(deadgrep-forward-match
    deadgrep-forward
    deadgrep-backward-match
    deadgrep-backward
    deadgrep-forward-filename
    deadgrep-backward-filename)
  "Deadgrep result navigation commands.")

(defun emacsvox-deadgrep--present-step ()
  "Read the item reached, distinguishing matches on the same row."
  (let* ((emacsvox-show-point t)
         (heading (and (get-text-property (pos-bol) 'deadgrep-filename)
                       (not (get-text-property (pos-bol) 'deadgrep-line-number))))
         (emacsvox-aural-submission-module 'deadgrep)
         (emacsvox-aural-submission-facts
          (if heading
              (emacsvox-deadgrep--heading-facts
               (not (invisible-p (pos-bol 2))) 'focus-entered)
            '(:events (focus-entered)))))
    ;; A programmatic step can leave point inside a folded range.
    (let ((actions (list (emacsvox-aural-compatibility-icon 'large-movement))))
      (if (or tts-quiet (and (invisible-p (point))
                             (not (save-match-data
                                    (emacsvox-speak--visible-text-p (pos-bol) (pos-eol))))))
          (emacsvox-aural-submit-actions
           :module 'deadgrep :occasion 'navigation :compatibility-actions actions)
        (emacsvox-speak--present-physical-line
         nil actions
         (cond (heading (list 'deadgrep-heading (pos-bol)))
               ((button-at (point)) (list 'deadgrep-button (point)))
               (t (list 'deadgrep-result (point)))))))))

(cl-loop
 for target in emacsvox-deadgrep--movement-targets
 for advice-function =
 (intern (format "emacsvox--advice-%s-around" target))
 do
 (eval
  `(defun ,advice-function (original &rest args)
     "Speak after ORIGINAL with ARGS moves through Deadgrep results."
     (if (not (ems-interactive-p ',target))
         (apply original args)
       (let ((start (point)))
         (prog1 (apply original args)
           (unless (= start (point))
             (if (emacsvox--point-adjustment-pending-p)
                 (emacsvox--after-point-adjustment #'emacsvox-deadgrep--present-step)
               (emacsvox-deadgrep--present-step)))))))))

(defconst emacsvox-deadgrep--advice-targets
  (append '(deadgrep)
          emacsvox-deadgrep--visit-targets
          emacsvox-deadgrep--movement-targets)
  "Current Deadgrep targets that receive native advice.")

(defun emacsvox-deadgrep--install-advice ()
  "Install advice after the optional Deadgrep package loads."
  (when (fboundp 'deadgrep-toggle-file-results)
    (advice-add 'deadgrep-toggle-file-results :around
                #'emacsvox--advice-deadgrep-toggle-file-results-around
                '((name . emacsvox))))
  (dolist (target emacsvox-deadgrep--advice-targets)
    (let* ((around (not (eq target 'deadgrep)))
           (function (intern (format "emacsvox--advice-%s-%s" target
                                     (if around "around" "after")))))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target (if around :around :after) function '((name . emacsvox)))))))

(with-eval-after-load 'deadgrep
  (emacsvox-deadgrep--install-advice))

(provide 'emacsvox-deadgrep)

;;; emacsvox-deadgrep.el ends here

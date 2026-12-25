;;; emacsvox-folding.el --- Speech enable Folding -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: emacsvox, audio interface to emacs Folding editor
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
;; Folding mode turns emacs into a folding editor.
;; Folding mode is what I use:
;; emacs 19 comes with similar packages, e.g. allout.el
;; This module defines some advice forms for  folding mode 
;; Think of a fold as a container.
;; 
;;; Code:

;;;  requires
(require 'cl-lib)
(require 'emacsvox-preamble)
(require 'emacsvox-aural-submission)

(defvar emacsvox--message-presenter)
(defvar folding-mode)
(declare-function emacsvox-aural--selective-ranges "emacsvox-aural-source")
(declare-function emacsvox-speak--destination "emacsvox-speak-status")
(declare-function emacsvox-speak--echo-result "emacsvox-speak-status")
(declare-function emacsvox-speak--folded-ranges "emacsvox-speak")
(declare-function emacsvox-speak--present-physical-line "emacsvox-speak")

;;;  Advice

(defconst emacsvox-folding--character-targets
  '(folding-backward-char folding-forward-char)
  "Folding commands that announce the destination character.")

(cl-loop
 for target in emacsvox-folding--character-targets
 for advice-function = (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(defun ,advice-function (&rest _)
     "Speak the destination character."
     (when (ems-interactive-p ',target)
       (emacsvox-speak-char t)))))

(defun emacsvox--advice-folding-goto-line-after (&rest _)
  "Speak the line."
  (when (ems-interactive-p 'folding-goto-line)
    (emacsvox-speak-line)))

(defconst emacsvox-folding--toggle-targets
  '(folding-context-next-action
    folding-toggle-show-hide
    folding-toggle-enter-exit
    folding-region-open-close)
  "Folding commands that toggle the current fold.")

(defconst emacsvox-folding--close-targets
  '(folding-hide-current-subtree
    folding-hide-current-entry
    folding-shift-out
    folding-whole-buffer)
  "Folding commands that close folds.")

(defconst emacsvox-folding--open-targets
  '(folding-show-all
    folding-show-current-entry
    folding-show-current-subtree
    folding-shift-in
    folding-open-buffer)
  "Folding commands that open folds.")

(defun emacsvox--advice-folding-fold-region-after (&rest _)
  "Keep the opening cue with the new fold's naming hint."
  (when (ems-interactive-p 'folding-fold-region)
    (emacsvox-speak--echo-result
     'folding "Specify a meaningful name for the new fold "
     nil 'state-change 'open-object)))

(defconst emacsvox-folding--heading-targets
  '(folding-previous-visible-heading folding-next-visible-heading)
  "Folding commands that move between visible headings.")

(defconst emacsvox-folding--view-targets
  (append emacsvox-folding--toggle-targets
          emacsvox-folding--close-targets
          emacsvox-folding--open-targets)
  "Commands that can open, close or enter folds.")

(defconst emacsvox-folding--around-targets
  (append '(folding-mode folding-pick-move)
          emacsvox-folding--heading-targets emacsvox-folding--view-targets)
  "Folding commands whose feedback depends on the result.")

(defconst emacsvox-folding--advice-targets
  (append emacsvox-folding--character-targets
          '(folding-goto-line folding-fold-region)
          emacsvox-folding--around-targets)
  "Current Folding commands that receive native advice.")

(defun emacsvox-folding--view ()
  "Describe the accessible part of the buffer and its closed folds."
  (list (point-min) (point-max)
        (cond
         ((eq selective-display t)
          (emacsvox-aural--selective-ranges (point-min) (point-max)))
         ((bound-and-true-p folding-allow-overlays)
          (emacsvox-speak--folded-ranges
           (cl-remove-if-not
            (lambda (ov) (eq (overlay-get ov 'owner) 'folding))
            (overlays-in (point-min) (point-max))))))))

(defun emacsvox-folding--apply (original args)
  "Call ORIGINAL with ARGS, keeping Folding's progress messages on screen."
  (let* ((outer (bound-and-true-p emacsvox--message-presenter))
         (emacsvox--message-presenter
          (lambda (arguments result)
            (or (member result '("Folding buffer..." "Folding buffer... done"
                                 "Unfolding buffer..." "Unfolding buffer... done"))
                (and outer (funcall outer arguments result))))))
    ;; Folding checks for an interactive call before moving on startup
    ;; and before explaining why a subtree command cannot run.
    (apply #'funcall-interactively original args)))

(defun emacsvox-folding--line (icon occasion)
  "Read the resulting line with ICON for OCCASION."
  (emacsvox-aural-call-with-submission
   #'emacsvox-speak--present-physical-line
   :module 'folding :occasion occasion
   :delivery-policy 'replaceable :interruption-policy 'lane
   :arguments (list nil (list (emacsvox-aural-compatibility-icon icon)))))

(defun emacsvox-folding--command (target original args)
  "Report the result of interactive TARGET after ORIGINAL runs with ARGS."
  (cond
   ((not (ems-interactive-p target)) (apply original args))
   ;; Folding can call itself while setting up the buffer.  Only the
   ;; outer call sees the final mode and the updated mode line.
   ((eq target 'folding-mode)
    (let ((before (bound-and-true-p folding-mode)))
      (prog1 (emacsvox-folding--apply original args)
        (unless (eq before (bound-and-true-p folding-mode))
          (let ((emacsvox-aural-submission-module 'folding))
            (emacsvox-speak--destination 'button))))))
   ((memq target emacsvox-folding--view-targets)
    (let ((before (emacsvox-folding--view)))
      (prog1 (emacsvox-folding--apply original args)
        (unless (equal before (emacsvox-folding--view))
          (emacsvox-folding--line
           (cond ((memq target emacsvox-folding--toggle-targets) 'button)
                 ((or (memq target emacsvox-folding--close-targets)
                      (and (eq target 'folding-show-current-subtree) (car args)))
                  'close-object)
                 (t 'open-object))
           'state-change)))))
   (t
    (let* ((start (point))
           (found (apply original args)))
      ;; A failed backward search can still move to the start of the line.
      (when (and found (/= start (point)))
        (emacsvox-folding--line
         (if (eq target 'folding-pick-move) 'button 'large-movement)
         'navigation))
      found))))

(dolist (target emacsvox-folding--around-targets)
  (let ((function (intern (format "emacsvox--advice-%s-around" target))))
    (eval
     `(defun ,function (original &rest args)
        ,(format "Report the result of `%s'." target)
        (emacsvox-folding--command ',target original args)))))

(defun emacsvox-folding--install-advice ()
  "Install advice after the optional Folding package loads."
  (dolist (target emacsvox-folding--advice-targets)
    (let* ((around (memq target emacsvox-folding--around-targets))
           (function
            (intern (format "emacsvox--advice-%s-%s" target
                            (if around "around" "after")))))
      (when (and (fboundp target) (not (advice-member-p function target)))
        (advice-add target (if around :around :after) function '((name . emacsvox)))))))

(with-eval-after-load 'folding
  (emacsvox-folding--install-advice))

;;;  Fix keymap:
(add-hook
 'folding-mode-hook
 #'(lambda ()
     
     (when (boundp 'folding-mode-map)
       (define-key
        folding-mode-map (kbd "C-e") 'emacsvox-keymap))))

;;; Diminish:

(declare-function diminish "ext:diminish" (mode &optional to-what))

(when (featurep 'diminish)
  (diminish 'folding-mode ""))

(provide  'emacsvox-folding)

;;; emacsvox-folding.el ends here

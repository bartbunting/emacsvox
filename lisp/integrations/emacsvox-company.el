;;; emacsvox-company.el --- Speech-enable COMPANY -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop company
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
;; COMPANY -mode: Complete Anything Support for emacs.
;; 
;; This module provides an Emacsvox Company Front-end, And advises
;; the needed interactive commands in Company. It adds an
;; emacsvox-specific front-end @code{emacsvox-company-frontend} to
;; the value of company-frontends. Note that @var{company-frontends}
;; is a user-customizable option and ends up getting saved by emacs
;; along with other custom settings. Function
;; @code{emacsvox-company-frontend} handles providing spoken
;; feedback, and leaves it to other frontends on
;; @var{company-frontends}   to generate their own feedback.
;;; Code:

;;; Forward variable declarations:

(defvar company-candidates)
(defvar company-prefix)
(defvar company-selection)
(defvar emacsvox-last-message)

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-aural-provider-workflows)
(require 'emacsvox-aural-submission)
(require 'emacsvox-speak-messages)
(declare-function company-fetch-metadata "company" nil)
(declare-function emacsvox-advice-completion--abbreviation "emacsvox-advice-completion")
(declare-function emacsvox-advice-completion--protect-prefix "emacsvox-advice-completion")
(declare-function emacsvox-advice-completion--restore-typed-voices "emacsvox-advice-completion")
(declare-function emacsvox-advice-completion--restore-input "emacsvox-advice-completion")
(declare-function emacsvox--restore-inserted-voices "emacsvox-advice-editing")
(declare-function emacsvox--insertion-invisible-p "emacsvox-advice-editing")
(declare-function emacsvox-speak--present-physical-line "emacsvox-speak"
                  (&optional arg compatibility-actions))

;;;  map faces:
(voice-setup-add-map
 '(
   (company-echo voice-bolden)
   (company-echo-common voice-bolden-medium)
   (company-preview voice-lighten)
   (company-preview-common voice-lighten-medium)
   (company-preview-search voice-brighten)
   (company-template-field voice-smoothen)))

;;;  Helpers:
(defvar-local emacsvox-company--last-selection 'closed
  "Last presented (INDEX . CANDIDATE), nil for no selection, or `closed'.")

(defvar-local emacsvox-company--preview-key nil
  "Replacement key for pending previews in this buffer.")

(defun emacsvox-company--cancel-preview ()
  "Discard a pending selection when its list or selected row disappears."
  (when emacsvox-company--preview-key
    (emacsvox-aural-cancel-pending-deliveries
     tts-speaker-process emacsvox-company--preview-key)
    (setq emacsvox-company--preview-key nil)))

(defun ems-company-current ()
  "Return the selected Company candidate, if any."
  (when company-selection (nth company-selection company-candidates)))

(defun emacsvox-company--prefix-start ()
  "Return the start of the live Company prefix when available."
  (when (and (stringp company-prefix) (<= (length company-prefix) (- (point) (point-min))))
    (- (point) (length company-prefix))))

(defun emacsvox-company--protected-p ()
  "Check the input before presenting a choice or its documentation."
  (emacsvox-aural--masked-completion-p (emacsvox-company--prefix-start) (point)))

(defun emacsvox-company--candidate-facts (event index)
  "Describe a Company candidate at INDEX for EVENT."
  (append (list :role 'candidate :events (list event))
          (when (natnump index)
            (list :states '(selected) :completion-index index))))

(defun emacsvox-company-speak-this ()
  "Echo the Company selection and speak it when message speech is enabled."
  (when-let* (((not (emacsvox-company--protected-p)))
              (candidate (ems-company-current)))
    (let* ((metadata (company-fetch-metadata))
           (text (if (and metadata (not (string-empty-p metadata)))
                     (concat candidate " "
                             (propertize metadata 'personality 'voice-annotate))
                   candidate)))
      (let ((emacsvox-speak-messages nil))
        (message "%s" text))
      (when (and emacsvox-speak-messages (not inhibit-message)
                 (not (string-empty-p text))
                 (not (and ems--message-filter
                           (string-match-p ems--message-filter text))))
        (tts-with-punctuations 'all
          (unless emacsvox-company--preview-key
            (setq emacsvox-company--preview-key (make-symbol "company-preview")))
          (emacsvox-aural-submit
           text :module 'company :occasion 'navigation
           :replacement-key emacsvox-company--preview-key
           :facts (emacsvox-company--candidate-facts 'focus-entered company-selection)))
        (setq emacsvox-last-message text)))))

;;;  Emacsvox Front-End For Company:

(defun emacsvox-company-frontend (command)
  "Present the first visible Company list and changes to its selection."
  (cl-case command
    ((show hide)
     (emacsvox-company--cancel-preview)
     (setq emacsvox-company--last-selection 'closed))
    (post-command
     (if (emacsvox-company--protected-p)
         (progn
           (emacsvox-company--cancel-preview)
           (setq emacsvox-company--last-selection 'closed))
       (when company-candidates
         (let* ((candidate (ems-company-current))
                (selection (and candidate (cons company-selection candidate))))
           (unless (equal selection emacsvox-company--last-selection)
             (when (eq emacsvox-company--last-selection 'closed)
               (emacsvox-icon 'open-object))
             (setq emacsvox-company--last-selection selection)
             (if candidate (emacsvox-company-speak-this)
               (emacsvox-company--cancel-preview)))))))))

(defvar emacsvox-company--common-input nil
  "Original input when Company is about to replace a shared prefix.")

(defun emacsvox--advice-company--expand-common-before (prefix _suffix &optional refetch)
  "Remember PREFIX after Company starts completion and before it edits.
Ignore separate REFETCH calls for the individual backends of a group."
  (when (and (eq emacsvox-company--common-input 'pending)
             (not refetch) (stringp prefix)
             (<= (length prefix) (- (point) (point-min))))
    (let ((start (- (point) (length prefix))))
      (setq emacsvox-company--common-input
            (list (current-buffer) start
                  (emacsvox-advice-completion--abbreviation
                   (buffer-substring-no-properties start (point))))))))

(defun emacsvox--advice-company-complete-common-around (original)
  "Restore the typed prefix when ORIGINAL expands it without finishing."
  (let ((emacsvox-company--common-input 'pending)
        (tick (buffer-chars-modified-tick)))
    (prog1 (funcall original)
      (pcase emacsvox-company--common-input
        (`(,buffer ,start ,input)
         (when (and (eq buffer (current-buffer))
                    (/= tick (buffer-chars-modified-tick))
                    (<= (point-min) start (point)))
           (emacsvox-advice-completion--restore-input input start (point))))))))

(defvar emacsvox-company--accepted-index nil
  "Index of the candidate being inserted during this completion.")

(defvar emacsvox-company--private-completion nil
  "Non-nil when Company started inserting in a protected field.")

(defvar emacsvox-company--input nil
  "Typed prefix before Company deletes and reinserts it.")

(defun emacsvox--advice-company-finish-around (original candidate)
  "Remember CANDIDATE's index while ORIGINAL clears the list and runs hooks."
  (let* ((start (emacsvox-company--prefix-start))
         (emacsvox-company--private-completion
          (emacsvox-aural--masked-completion-p start (point)))
         (emacsvox-company--input
          (when (and start (< start (point)))
            (emacsvox-advice-completion--abbreviation (buffer-substring start (point)))))
         (emacsvox-company--accepted-index
          (if (eq candidate (ems-company-current))
              company-selection
            ;; A numbered choice can differ from the highlighted row.
            (cl-position candidate company-candidates :test #'eq))))
    (funcall original candidate)))

(defun emacsvox-company--finished (candidate)
  "Confirm insertion of CANDIDATE after Company accepts it."
  (let* ((start (- (point) (length candidate)))
         (prefix emacsvox-company--input)
         (private (or emacsvox-company--private-completion
                      (emacsvox-aural--masked-input-p))))
    ;; Company inserts plain text.  Its finished hook runs before the backend
    ;; can change the result, including when a numbered choice was accepted.
    (if (and (<= (point-min) start) (< start (point))
             (string-equal-ignore-case candidate (buffer-substring-no-properties start (point))))
        (progn
          (emacsvox-advice-completion--protect-prefix candidate start (point))
          (emacsvox--restore-inserted-voices start (point) candidate)
          (when prefix
            (emacsvox-advice-completion--protect-prefix prefix start (point))
            (when (string-prefix-p prefix candidate t)
              (emacsvox-advice-completion--restore-typed-voices prefix start (point))))
          (unless (or private (emacsvox--insertion-invisible-p start (point)))
            (emacsvox-company--present-acceptance
             (emacsvox-aural-source-substring start (point)))))
      (unless (or private (emacsvox-aural--protected-input-p))
        (emacsvox-company--present-acceptance candidate)))))

(defun emacsvox-company--present-acceptance (candidate)
  "Present the accepted CANDIDATE or the line updated by a numbered choice."
  (let ((facts (emacsvox-company--candidate-facts 'accepted emacsvox-company--accepted-index))
        (actions (list (emacsvox-aural-compatibility-icon 'close-object))))
    (cond
     ((and (ems-interactive-p 'company-complete-selection)
           (not (string-empty-p candidate)))
      (emacsvox-aural-submit
       candidate :module 'company :occasion 'state-change :facts facts
       :interruption-policy 'lane :compatibility-actions actions))
     ((ems-interactive-p 'company-complete-tooltip-row)
      (let ((emacsvox-aural-submission-module 'company)
            (emacsvox-aural-submission-occasion 'state-change)
            (emacsvox-aural-submission-interruption-policy 'lane)
            (emacsvox-aural-submission-facts facts))
        (emacsvox-speak--present-physical-line nil actions)))
     (t (emacsvox-icon 'close-object)))))

;;;  Advice Interactive Commands:

(defun emacsvox--advice-company-show-doc-buffer-around (original &rest args)
  "Read the documentation displayed by ORIGINAL with ARGS."
  (if (or (not company-candidates) (emacsvox-company--protected-p))
      (apply original args)
    (let* ((index (or company-selection 0))
           doc
           ;; Observe the display request without changing its window rules.
           ;; Asking the backend again can produce different documentation.
           (display-buffer-alist
            (cons (list (lambda (name _action) (setq doc (get-buffer name)) nil))
                  display-buffer-alist))
           (result (apply original args)))
      (when (and (buffer-live-p doc) (get-buffer-window doc t))
        (with-current-buffer doc
          (emacsvox-aural-submit
           (emacsvox-aural-source-substring (point-min) (point-max))
           :module 'company :occasion 'inspection
           :facts (list :completion-index index))))
      result)))

(defconst emacsvox-company--advice
  '((company-complete-common :around emacsvox--advice-company-complete-common-around)
    (company--expand-common :before emacsvox--advice-company--expand-common-before)
    (company-finish :around emacsvox--advice-company-finish-around)
    (company-show-doc-buffer :around
     emacsvox--advice-company-show-doc-buffer-around))
  "Current Company targets and their native advice functions.")

(defun emacsvox-company--install-advice ()
  "Install advice for the current Company API."
  (dolist (entry emacsvox-company--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target where function '((name . emacsvox)))))))

;;;  Company Setup For Emacsvox:

(defun emacsvox-company-setup ()
  "Set front-end to our  front-end action."
  
  (when (boundp 'company-frontends)
    (cl-pushnew 'emacsvox-company-frontend company-frontends))
  (add-hook 'company-completion-finished-hook #'emacsvox-company--finished))

(with-eval-after-load 'company
  (emacsvox-company--install-advice)
  (emacsvox-company-setup))
(provide 'emacsvox-company)

;;; emacsvox-company.el ends here

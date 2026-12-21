;;; emacsvox-bbdb.el --- Speech enable BBDB -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: emacsvox, audio interface to emacs bbdb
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
;; Speech-enables BBDB.
;; I have used BBDB to manage email address and contact information since 1991.
;;; Code:

;;; Dependencies and declarations:

(require 'emacsvox-preamble)
(defvar bbdb-buffer)
(declare-function emacsvox--open-mail-draft "emacsvox-advice")

;;;  personalities 

(voice-setup-add-map
 '(
   (bbdb-field-name voice-monotone-extra)
   (bbdb-name voice-bolden)
   (bbdb-organization voice-lighten)))

;;;   Variable settings:

;; Emacsvox will not work if bbdb is in electric mode
(cl-declaim (special bbdb-electric-p))
(setq bbdb-electric-p nil)
(cl-declaim (special bbdb-mode-map))

(add-hook
 'bbdb-mode-hook
 #'(lambda ()
     (define-key  bbdb-mode-map "b" 'bbdb)
     (define-key bbdb-mode-map "N" 'bbdb-name)
     (define-key bbdb-mode-map "c" 'bbdb-create)
     ))

;;;  Advice:

(defun emacsvox-bbdb--record-change (buffer icon original arguments)
  "Read the destination with ICON only if ORIGINAL changes BUFFER.
Deletion changes the database.  Omitting records changes only the list.
Pass ARGUMENTS and the command result through unchanged."
  (let ((list-buffer (current-buffer))
        (tick (and (buffer-live-p buffer) (buffer-chars-modified-tick buffer))))
    (prog1 (apply original arguments)
      (when (and tick (buffer-live-p buffer)
                 (/= tick (buffer-chars-modified-tick buffer))
                 (eq list-buffer (current-buffer)))
        (emacsvox-icon icon)
        (unless (= (point-min) (point-max))
          (save-excursion
            (when (looking-at "\\?") (forward-line 1))
            (emacsvox-speak-line)))))))

(defun emacsvox--advice-bbdb-delete-field-or-record-around (original &rest arguments)
  "Confirm a deletion by ORIGINAL with ARGUMENTS only after a change."
  (if (ems-interactive-p 'bbdb-delete-field-or-record)
      (emacsvox-bbdb--record-change bbdb-buffer 'delete-object original arguments)
    (apply original arguments)))

(defun emacsvox--advice-bbdb-edit-field-before (&rest _)
  "Provide an auditory icon before editing a BBDB field."
  (when (ems-interactive-p 'bbdb-edit-field)
    (emacsvox-icon 'open-object)))

(defun emacsvox--advice-bbdb-compose-mail-around (original &rest arguments)
  "Let the composer open the draft, then confirm BBDB's selected addresses.
ORIGINAL receives ARGUMENTS after BBDB has handled the address prefix."
  (if (not (ems-interactive-p 'bbdb-mail))
      (apply original arguments)
    (let ((speak emacsvox-speak-messages)
          (to (car arguments))
          (source (current-buffer)))
      (prog1 (emacsvox--open-mail-draft original arguments)
        (when (and speak (not (eq source (current-buffer)))
                   (stringp to) (not (string-empty-p to)))
          (emacsvox-aural-submit
           (concat "Starting an email message to " to)
           :module 'bbdb :occasion 'state-change
           :facts '(:role message-part :message-part-kind header)
           :delivery-policy 'ordered :interruption-policy 'none))))))

(defun emacsvox--advice-bbdb-next-record-after (&rest _)
  "Speak after moving to the next BBDB record."
  (when (ems-interactive-p 'bbdb-next-record)
    (emacsvox-icon 'large-movement)
    (save-excursion
      (when (looking-at "\\?") (forward-line 1))
      (emacsvox-speak-line))))

(defun emacsvox--advice-bbdb-prev-record-after (&rest _)
  "Speak after moving to the previous BBDB record."
  (when (ems-interactive-p 'bbdb-prev-record)
    (emacsvox-icon 'large-movement)
    (save-excursion
      (when (looking-at "\\?") (forward-line 1))
      (emacsvox-speak-line))))

(defun emacsvox--advice-bbdb-omit-record-around (original &rest arguments)
  "Confirm an omission by ORIGINAL with ARGUMENTS only after the list changes."
  (if (ems-interactive-p 'bbdb-omit-record)
      (emacsvox-bbdb--record-change (current-buffer) 'close-object original arguments)
    (apply original arguments)))

(defun emacsvox--advice-bbdb-toggle-records-layout-after (&rest _)
  "Confirm a change to the BBDB record layout."
  (when (ems-interactive-p 'bbdb-toggle-records-layout)
    (message "Toggled record display")))

(defun emacsvox--advice-bbdb-transpose-fields-after (&rest _)
  "Speak after transposing BBDB fields."
  (when (ems-interactive-p 'bbdb-transpose-fields)
    (emacsvox-icon 'large-movement)
    (emacsvox-speak-line)))

(declare-function emacsvox-advice-completion--typed-text "emacsvox-advice-completion")
(declare-function emacsvox-advice-completion--restore-input "emacsvox-advice-completion")
(declare-function emacsvox--protect-yanked-range "emacsvox-advice-editing")

(defun emacsvox-bbdb--input (beg end)
  "Keep the marks and voices of the address BBDB is completing."
  (when (and (emacsvox-aural--completion-range-p beg end) (< beg end))
    (let ((text (emacsvox-advice-completion--typed-text
                 (buffer-substring-no-properties beg end) beg end)))
      (when (or (emacsvox-aural--marked-string-p text)
                (text-property-not-all 0 (length text) 'personality nil text))
        text))))

(defun emacsvox-bbdb--restore-input (input beg end)
  "Keep marked INPUT where BBDB reuses it in the address from BEG to END."
  (when input
    (save-match-data
      (let* ((case-fold-search t)
             (address (buffer-substring-no-properties beg end))
             (offset (string-match (regexp-quote input) address)))
        ;; An address can gain a display name.  Cycling can replace
        ;; the mail address while keeping the same display name.
        (if offset
            (emacsvox-advice-completion--restore-input
             (copy-sequence input) (+ beg offset) end)
          (let ((shared (1- (abs (compare-strings input nil nil address nil nil t)))))
            (when (> shared 0)
              (emacsvox-advice-completion--restore-input
               (substring input 0 shared) beg (+ beg shared)))
            (when (emacsvox-aural--marked-string-p (substring input shared))
              (emacsvox--protect-yanked-range beg end 'completion))))))))

(defun emacsvox-bbdb--prepare-choices ()
  "Preserve the typed name on BBDB's separate list of replacements."
  (when-let* ((buffer (and (bufferp standard-output) standard-output))
              (bounds (bound-and-true-p completion-base-position))
              ((consp bounds))
              (input (emacsvox-bbdb--input (car bounds) (cadr bounds))))
    (with-current-buffer buffer
      (let ((pos (point-min)) from)
        (while (setq from (text-property-not-all pos (point-max) 'completion--string nil))
          (setq pos (next-single-property-change from 'completion--string nil (point-max)))
          (emacsvox-bbdb--restore-input input from pos))))))

(defun emacsvox--advice-bbdb-complete-mail-around (original &rest arguments)
  "Read the address replaced by ORIGINAL with ARGUMENTS."
  (let ((completion-ignore-case t))
    (if (not (ems-interactive-p 'bbdb-complete-mail))
        (apply original arguments)
      ;; The input is removed before the new address is inserted.
      ;; Follow both ends even if BBDB wraps a long header afterwards.
      (let* ((buffer (current-buffer))
             (start (point-marker))
             (finish (copy-marker (point) t))
             (private (emacsvox-aural--concealed-input-p))
             input result)
        (unwind-protect
            (progn
              (let ((before-change-functions
                     (cons (lambda (beg end)
                             (when (and (eq (current-buffer) buffer)
                                        (= end start finish) (< beg end))
                               (setq input (emacsvox-bbdb--input beg end))))
                           before-change-functions))
                    (completion-setup-hook
                     (cons #'emacsvox-bbdb--prepare-choices completion-setup-hook)))
                (setq result (apply original arguments)))
              (cond
               ((and (memq result '(choose cycle-choose))
                     (get-buffer-window "*Completions*"))
                (switch-to-completions)
                (setq completion-reference-buffer buffer)
                (unless private
                  (when-let* ((choice (emacsvox-get-current-completion)))
                    (tts-speak choice))))
               ((and (eq buffer (current-buffer))
                     (emacsvox-aural--completion-range-p start finish)
                     (< start finish))
                (emacsvox-bbdb--restore-input input start finish)
                (unless (or private (emacsvox-aural--concealed-input-p start finish))
                  (tts-speak (emacsvox-aural-source-substring start finish)))))
              result)
          (set-marker start nil)
          (set-marker finish nil))))))

;;;   Advice mail-ua specific hooks

(defun emacsvox--advice-bbdb-mua-display-sender-after (&rest _)
  "Speak the BBDB record displayed for the message sender."
  (when (ems-interactive-p 'bbdb-mua-display-sender)
    (emacsvox-speak-other-window)))

;;;  Silence messages

(defun emacsvox--advice-bbdb-update-records-around (original &rest arguments)
  "Call ORIGINAL with ARGUMENTS while silencing messages."
  (ems-with-messages-silenced
   (apply original arguments)))

(defconst emacsvox-bbdb--advice
  '((bbdb-delete-field-or-record :around
     emacsvox--advice-bbdb-delete-field-or-record-around)
    (bbdb-edit-field :before emacsvox--advice-bbdb-edit-field-before)
    (bbdb-compose-mail :around emacsvox--advice-bbdb-compose-mail-around)
    (bbdb-next-record :after emacsvox--advice-bbdb-next-record-after)
    (bbdb-prev-record :after emacsvox--advice-bbdb-prev-record-after)
    (bbdb-omit-record :around emacsvox--advice-bbdb-omit-record-around)
    (bbdb-toggle-records-layout :after
     emacsvox--advice-bbdb-toggle-records-layout-after)
    (bbdb-transpose-fields :after
     emacsvox--advice-bbdb-transpose-fields-after)
    (bbdb-complete-mail :around
     emacsvox--advice-bbdb-complete-mail-around)
    (bbdb-mua-display-sender :after
     emacsvox--advice-bbdb-mua-display-sender-after)
    (bbdb-update-records :around
     emacsvox--advice-bbdb-update-records-around))
  "Current BBDB targets and their native advice functions.")

(defun emacsvox-bbdb--install-advice ()
  "Install advice for functions present in current BBDB."
  (dolist (entry emacsvox-bbdb--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target where function '((name . emacsvox)))))))

(dolist (feature '(bbdb bbdb-com bbdb-mua))
  (eval-after-load feature #'emacsvox-bbdb--install-advice))

(provide  'emacsvox-bbdb)

;;; emacsvox-bbdb.el ends here

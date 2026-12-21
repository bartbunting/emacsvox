;;; emacsvox-eudc.el --- Speech enable  LDAP -*- lexical-binding: t; -*- 

;; Copyright (C) 1995 -- 2024, T. V. Raman<tv.raman.tv@gmail.com>
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, Audio Desktop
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

;; EUDC --Emacs Universal Directory Client 
;; provides a unified interface to directory servers
;; e.g. ldap servers
;; this module speech enables eudc 

;;; Code:

;;; Dependencies and declarations:

(require 'emacsvox-preamble)
(require 'widget)
(require 'emacsvox-widget)
(require 'eudc)
(declare-function widget-at "wid-edit" (&optional pos))
(declare-function widget-type "wid-edit" (widget))

;;;  speech enable interactive commands 

(declare-function emacsvox-speak--present-physical-line "emacsvox-speak")

(defun emacsvox-eudc--read-destination ()
  "Read the current line and reserve the selection cue for a record."
  (let ((emacsvox-aural-submission-module 'eudc))
    (emacsvox-speak--present-physical-line
     nil (when (get-char-property (point) 'eudc-record)
           (list (emacsvox-aural-compatibility-icon 'select-object))))))

(defun emacsvox--advice-eudc-move-to-next-record-after (&rest _)
  "Read the line reached by moving to the next directory record."
  (when (ems-interactive-p 'eudc-move-to-next-record)
    (emacsvox-eudc--read-destination)))

(advice-add 'eudc-move-to-next-record :after
            #'emacsvox--advice-eudc-move-to-next-record-after)

(defun emacsvox--advice-eudc-move-to-previous-record-after (&rest _)
  "Read the line reached by moving to the previous directory record."
  (when (ems-interactive-p 'eudc-move-to-previous-record)
    (emacsvox-eudc--read-destination)))

(advice-add 'eudc-move-to-previous-record :after
            #'emacsvox--advice-eudc-move-to-previous-record-after)

;;;  speech enable  eudc widgets 

(defun emacsvox-eudc-widget-help (widget)
  "Provides emacsvox help for eudc widgets. "
  (cond
   ((eq (widget-type widget) 'editable-field)
    (concat (emacsvox-widget-label widget)
            (emacsvox-widget--field-value widget) " Edit "))
   ((eq (widget-type widget) 'push-button)
    (concat "Push button "
            (widget-value widget)))
   (t (emacsvox-widget-default-summarize widget))))

(defun emacsvox-eudc-widgets-add-emacsvox-help ()
  "Adds emacsvox widget help to all EUDC widgets. "
  (save-excursion
    (goto-char (point-min))
    (while (not (eobp))
      (goto-char (next-overlay-change (point)))
      (when-let* ((widget (widget-at (point))))
        (widget-put widget :emacsvox-help 'emacsvox-eudc-widget-help)
        ;; EUDC prints the label just outside the editable field.  Keep
        ;; it available to the shared reader, including on marked values.
        (when (and (eq (widget-type widget) 'editable-field)
                   (not (widget-get widget :tag)))
          (let ((inhibit-field-text-motion t))
            (widget-put widget :tag
                        (string-trim
                         (emacsvox-aural-source-substring
                          (line-beginning-position) (widget-field-start widget))
                         nil ":[ \t]*"))))))))

(defun emacsvox--advice-eudc-query-form-after (&rest _)
  "Read the directory server and initial field together."
  (emacsvox-eudc-widgets-add-emacsvox-help)
  (emacsvox-widget--present
   (widget-at (point)) 'open-object
   (concat (propertize "Server " 'personality 'voice-smoothen) eudc-server " ")))

(advice-add 'eudc-query-form :after
            #'emacsvox--advice-eudc-query-form-after)

;;;  additional interactive commands 

(defun emacsvox-eudc-send-mail ()
  "Send email to the address given by the current record. "
  (interactive)
  (unless (eq major-mode  'eudc-mode)
    (error "This command should be called in EUDC buffers. "))
  (let ((record
         (overlay-get (car (overlays-at (point))) 'eudc-record))
        (mail nil))
    (unless record (error "Not on a record. "))
    (setq mail
          (cdr (assq 'mail record)))
    (if mail
        (sendmail-user-agent-compose mail)
      (error "Cannot determine email address from record %s"
             (cdr (assq 'mail record))))))

;;;  bind additional commands 

(cl-declaim (special eudc-mode-map))
(when (boundp 'eudc-mode-map)
  (define-key eudc-mode-map "m" 'emacsvox-eudc-send-mail)
  )

;;;  voiceify values in results 

(defvar emacsvox-eudc-attribute-value-personality
  'voice-animate
  "Personality t use for voiceifying attribute values. ")

(defun emacsvox--advice-eudc-print-attribute-value-around
    (orig-fun &rest args)
  "Give ordinary parts of the inserted attribute their directory voice."
  (if (not emacsvox-eudc-attribute-value-personality)
      (apply orig-fun args)
    (let ((start (point)))
      (prog1 (apply orig-fun args)
        (with-silent-modifications
          (while (< start (point))
            (let ((next (next-single-property-change start 'personality nil (point))))
              (unless (get-text-property start 'personality)
                (put-text-property start next 'personality
                                   emacsvox-eudc-attribute-value-personality))
              (setq start next))))))))

(advice-add 'eudc-print-attribute-value :around
            #'emacsvox--advice-eudc-print-attribute-value-around)

(provide 'emacsvox-eudc)

;;; emacsvox-eudc.el ends here

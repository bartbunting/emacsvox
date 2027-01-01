;;; emacsvox-gptel.el --- Speech-enable GPTEL  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop gptel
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
;; GPTEL ==  A simple LLM client for Emacs.
;; gptel supports ChatGPT, Claude, Gemini, and local models via
;; streaming responses in buffers. It provides a transient menu for
;; model/backend selection and works in dedicated chat buffers or
;; inline in any buffer.
;; This module speech-enables gptel.

;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'gptel nil 'noerror)

;;;  Forward Declarations:

(defvar gptel-backend)
(defvar gptel-model)
(defvar gptel--num-messages-to-send)
(defvar gptel-post-response-functions)
(defvar gptel-post-stream-hook)

(declare-function gptel-send "gptel" (&optional arg))
(declare-function gptel-abort "gptel" (&optional buffer))
(declare-function gptel-menu "gptel-transient" nil)
(declare-function gptel--update-status "gptel" (&optional msg face))
(declare-function gptel-backend-name "gptel" (backend))
(declare-function tts--audible-preview-text "tts-voice-api" (text))

;;; Map Faces:

(voice-setup-add-map
 '(
   (gptel-context-highlight-face voice-brighten)
   (gptel-context-deletion-face voice-monotone-extra)
   (gptel-pre-response-face voice-smoothen)
   (gptel-post-response-face voice-animate)))

;;;  Track Last Response:

(defvar emacsvox-gptel--last-response-start nil
  "Start position of the last gptel response.")

(defvar emacsvox-gptel--last-response-end nil
  "End position of the last gptel response.")

(defvar emacsvox-gptel--last-response-buffer nil
  "Buffer containing the last gptel response.")

;;;  Advice Interactive Commands:

(defvar emacsvox--message-presenter)
(defvar emacsvox-gptel--sending nil
  "Non-nil while an interactive GPTel send command prepares a request.")
(defvar emacsvox-gptel--pending-sends (make-hash-table :test #'eq :weakness 'key)
  "Interactive requests awaiting their first dispatch.")

(declare-function gptel-fsm-info "gptel-request" (fsm))
(declare-function emacsvox-frame-speech--origin "emacsvox-frame-speech" ())
(declare-function emacsvox-frame-speech-endpoint "emacsvox-frame-speech" (&optional frame))
(declare-function emacsvox-frame-speech-call "emacsvox-frame-speech" (endpoint function &rest args))

(defun emacsvox-gptel--send (original &rest arguments)
  "Track requests started by interactive calls to ORIGINAL with ARGUMENTS."
  (if (not (or (ems-interactive-p 'gptel-send)
               (ems-interactive-p 'gptel--suffix-send)))
      (apply original arguments)
    (let* ((emacsvox-gptel--sending t)
           (outer (bound-and-true-p emacsvox--message-presenter))
           (emacsvox--message-presenter
            (lambda (args text)
              ;; GPTel can say this before prompt preparation finishes.
              (or (equal (car args) "Querying %s...")
                  (and outer (funcall outer args text))))))
      (apply original arguments))))

(defun emacsvox-gptel--remember-send (&optional _prompt &rest options)
  "Remember the interactive request in OPTIONS across prompt transforms."
  (when-let* ((emacsvox-gptel--sending)
              ((not (plist-get options :dry-run)))
              (fsm (plist-get options :fsm)))
    (puthash fsm (or (and (featurep 'emacsvox-frame-speech)
                          (or (emacsvox-frame-speech--origin)
                              (emacsvox-frame-speech-endpoint)))
                     'desktop)
             emacsvox-gptel--pending-sends)))

(defun emacsvox-gptel--sent (fsm)
  "Announce the first successful dispatch for request FSM."
  (when-let* ((origin (gethash fsm emacsvox-gptel--pending-sends)))
    (remhash fsm emacsvox-gptel--pending-sends)
    (let* ((backend (plist-get (gptel-fsm-info fsm) :backend))
           (announce (lambda ()
                       (emacsvox-icon 'select-object)
                       (tts-speak
                        (format "Sending prompt to %s"
                                (if backend (gptel-backend-name backend) "LLM"))))))
      (if (featurep 'emacsvox-frame-speech)
          (emacsvox-frame-speech-call origin announce)
        (funcall announce)))))

(defvar emacsvox-gptel--incomplete nil
  "Non-nil while GPTel runs response hooks for an interrupted request.")

(defun emacsvox-gptel--interrupt (original &rest arguments)
  "Let ORIGINAL finish with ARGUMENTS without announcing a partial reply."
  (let ((emacsvox-gptel--incomplete t))
    (apply original arguments)))

(defun emacsvox--advice-gptel-abort-around (original &rest arguments)
  "Confirm an interactive abort when ORIGINAL stops a request with ARGUMENTS."
  (if (not (ems-interactive-p 'gptel-abort))
      (apply original arguments)
    (let* ((outer (bound-and-true-p emacsvox--message-presenter))
           (emacsvox--message-presenter
            (lambda (args text)
              (or (equal (car args) "Stopped gptel request in buffer %S")
                  (and outer (funcall outer args text)))))
           (result (apply original arguments)))
      (when result
        (tts-stop 'all)
        (emacsvox-icon 'close-object)
        (tts-speak "Aborted LLM request"))
      result)))

(defun emacsvox--advice-gptel-menu-after (&rest _)
  "Announce gptel menu and current model."
  (when (ems-interactive-p 'gptel-menu)
    (emacsvox-icon 'open-object)
    (tts-speak
     (format "gptel menu, model %s"
             (if (bound-and-true-p gptel-model)
                 gptel-model
               "default")))))

(defconst emacsvox-gptel--advice
  '((gptel-send :around emacsvox-gptel--send)
    (gptel--suffix-send :around emacsvox-gptel--send)
    (gptel-request :before emacsvox-gptel--remember-send)
    (gptel--handle-wait :after emacsvox-gptel--sent)
    (gptel-abort :around emacsvox--advice-gptel-abort-around)
    (gptel--handle-error :around emacsvox-gptel--interrupt)
    (gptel--handle-abort :around emacsvox-gptel--interrupt)
    (gptel-menu :after emacsvox--advice-gptel-menu-after))
  "Current GPTel targets and their native advice functions.")

(defun emacsvox-gptel--install-advice ()
  "Install native advice for loaded GPTel commands."
  (dolist (entry emacsvox-gptel--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target where function '((name . emacsvox-gptel)))))))

(with-eval-after-load 'gptel
  (emacsvox-gptel--install-advice))

(with-eval-after-load 'gptel-transient
  (emacsvox-gptel--install-advice))

(emacsvox-gptel--install-advice)

;;;  Hook Functions:

(defun emacsvox-gptel-stream-hook ()
  "Provide streaming tick feedback during response generation."
  (emacsvox-icon 'tick-tick))

(defun emacsvox-gptel--position (position)
  "Return POSITION only when it belongs to the current buffer."
  (cond
   ((integerp position) position)
   ((and (markerp position) (eq (marker-buffer position) (current-buffer)))
    (marker-position position))))

(defun emacsvox-gptel--response-text (start end)
  "Read the accessible portion of a response from START to END."
  (when-let* ((beg (emacsvox-gptel--position start))
              (limit (emacsvox-gptel--position end))
              ((<= 1 beg limit (1+ (buffer-size))))
              (from (max (point-min) beg))
              (to (min (point-max) limit))
              ((< from to)))
    (emacsvox-aural-source-substring from to)))

(defun emacsvox-gptel-post-response (start end)
  "Announce completion and speak response between START and END."
  (when-let* (((not emacsvox-gptel--incomplete))
              (text (emacsvox-gptel--response-text start end)))
    ;; Insertions at either boundary belong to the surrounding conversation.
    (setq emacsvox-gptel--last-response-start (copy-marker start t)
          emacsvox-gptel--last-response-end (copy-marker end nil)
          emacsvox-gptel--last-response-buffer (current-buffer))
    (emacsvox-icon 'task-done)
    ;; Piper receives plain text, so apply folds and mutes before dispatch.
    (emacsvox-pip (if (featurep 'pip) (tts--audible-preview-text text) text))))

;;;  Interactive Commands:

;;;###autoload
(defun emacsvox-gptel-speak-response ()
  "Re-read the last gptel response."
  (interactive)
  (if-let* ((buffer emacsvox-gptel--last-response-buffer)
            ((buffer-live-p buffer))
            (text (with-current-buffer buffer
                    (emacsvox-gptel--response-text
                     emacsvox-gptel--last-response-start
                     emacsvox-gptel--last-response-end))))
      (with-current-buffer buffer (tts-speak text))
    (message "No gptel response to speak")))

;;;  Setup:

(defun emacsvox-gptel-setup ()
  "Set up Emacsvox hooks for gptel."
  (add-hook 'gptel-post-stream-hook #'emacsvox-gptel-stream-hook)
  (cl-pushnew #'emacsvox-gptel-post-response gptel-post-response-functions))

(with-eval-after-load 'gptel
  (emacsvox-gptel-setup))

(provide 'emacsvox-gptel)

;;; emacsvox-gptel.el ends here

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

(defvar emacsvox-gptel--responses (make-hash-table :test #'eq :weakness 'key)
  "Last completed response markers for each speech connection.")

;;;  Advice Interactive Commands:

(defvar emacsvox--message-presenter)
(defvar emacsvox-gptel--sending nil
  "Speech connection and interactive flag during a GPTel send.")
(defvar emacsvox-gptel--pending-sends (make-hash-table :test #'eq :weakness 'key)
  "GPTel requests awaiting their first dispatch.")

(declare-function gptel-fsm-info "gptel-request" (fsm))
(declare-function emacsvox-frame-speech--origin "emacsvox-frame-speech" ())
(declare-function emacsvox-frame-speech-endpoint "emacsvox-frame-speech" (&optional frame))
(declare-function emacsvox-frame-speech-call "emacsvox-frame-speech" (endpoint function &rest args))

(defvar emacsvox-gptel--request-origins (make-hash-table :test #'eq :weakness 'key)
  "Speech destination for each dispatched GPTel request's information list.")

(declare-function emacsvox-frame-speech--with-origin "emacsvox-frame-speech" (owner function &rest args))
(declare-function emacsvox-frame-speech--valid-p "emacsvox-frame-speech" (endpoint))

(defun emacsvox-gptel--origin ()
  "Return this command's speech connection or the desktop."
  (or (and (featurep 'emacsvox-frame-speech)
           (or (emacsvox-frame-speech--origin)
               (and (eq (current-buffer) (window-buffer))
                    (emacsvox-frame-speech-endpoint))))
      'desktop))

(defun emacsvox-gptel--with-request (info original &rest arguments)
  "Run ORIGINAL with ARGUMENTS on the speech connection recorded for INFO.
GPTel still needs to insert text and finish its hooks after a disconnect."
  (if-let* ((origin (gethash info emacsvox-gptel--request-origins))
            ((featurep 'emacsvox-frame-speech)))
      (apply #'emacsvox-frame-speech--with-origin origin original arguments)
    (apply original arguments)))

(defun emacsvox-gptel--stream (original response info &rest arguments)
  "Pass RESPONSE, INFO and ARGUMENTS to ORIGINAL on the starting connection."
  (apply #'emacsvox-gptel--with-request info original response info arguments))

(defun emacsvox-gptel--finish (original fsm)
  "Run the final handler ORIGINAL on the starting connection for FSM."
  (emacsvox-gptel--with-request (gptel-fsm-info fsm) original fsm))

(defun emacsvox-gptel--send (original &rest arguments)
  "Track requests from ORIGINAL with ARGUMENTS, cueing interactive sends."
  (let* ((called (or (ems-interactive-p 'gptel-send)
                     (ems-interactive-p 'gptel--suffix-send)))
         (emacsvox-gptel--sending (cons (emacsvox-gptel--origin) called))
         (outer (bound-and-true-p emacsvox--message-presenter))
         (emacsvox--message-presenter
          (lambda (args text)
            ;; GPTel can say this before prompt preparation finishes.
            (or (and called (equal (car args) "Querying %s..."))
                (and outer (funcall outer args text))))))
    (apply original arguments)))

(defun emacsvox-gptel--remember-send (&optional _prompt &rest options)
  "Remember the request in OPTIONS across prompt transforms."
  (when-let* ((emacsvox-gptel--sending)
              ((not (plist-get options :dry-run)))
              (fsm (plist-get options :fsm)))
    (puthash fsm emacsvox-gptel--sending emacsvox-gptel--pending-sends)))

(defun emacsvox-gptel--announce-send (backend)
  "Confirm submission to BACKEND."
  (emacsvox-icon 'select-object)
  (tts-speak (format "Sending prompt to %s" (if backend (gptel-backend-name backend) "LLM"))))

(defun emacsvox-gptel--sent (fsm)
  "Record the first successful dispatch for request FSM."
  (when-let* ((request (gethash fsm emacsvox-gptel--pending-sends))
              (origin (car request))
              (info (gptel-fsm-info fsm)))
    (remhash fsm emacsvox-gptel--pending-sends)
    (puthash info origin emacsvox-gptel--request-origins)
    (when (cdr request)
      (let ((backend (plist-get info :backend)))
        (if (featurep 'emacsvox-frame-speech)
            (emacsvox-frame-speech-call origin #'emacsvox-gptel--announce-send backend)
          (emacsvox-gptel--announce-send backend))))))

(defvar emacsvox-gptel--incomplete nil
  "Non-nil while GPTel runs response hooks for an interrupted request.")

(defun emacsvox-gptel--interrupt (original fsm)
  "Let ORIGINAL finish request FSM without announcing a partial reply."
  (let ((emacsvox-gptel--incomplete t))
    (emacsvox-gptel--finish original fsm)))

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
    (gptel-curl--stream-insert-response :around emacsvox-gptel--stream)
    (gptel--handle-post-insert :around emacsvox-gptel--finish)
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
  (let ((origin (emacsvox-gptel--origin)))
    (when (or (eq origin 'desktop) (emacsvox-frame-speech--valid-p origin))
      (emacsvox-icon 'tick-tick))))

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
              (origin (emacsvox-gptel--origin))
              ((or (eq origin 'desktop) (emacsvox-frame-speech--valid-p origin)))
              (text (emacsvox-gptel--response-text start end)))
    ;; Insertions at either boundary belong to the surrounding conversation.
    (puthash origin (cons (copy-marker start t) (copy-marker end nil))
             emacsvox-gptel--responses)
    (emacsvox-icon 'task-done)
    ;; Piper is local to the desktop.  It cannot address a frame's worker.
    (if (eq origin 'desktop)
        (emacsvox-pip (if (featurep 'pip) (tts--audible-preview-text text) text))
      (tts-notify text))))

;;;  Interactive Commands:

;;;###autoload
(defun emacsvox-gptel-speak-response ()
  "Re-read the last gptel response."
  (interactive)
  (if-let* ((bounds (gethash (emacsvox-gptel--origin) emacsvox-gptel--responses))
            (buffer (marker-buffer (car bounds)))
            (text (with-current-buffer buffer
                    (emacsvox-gptel--response-text (car bounds) (cdr bounds)))))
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

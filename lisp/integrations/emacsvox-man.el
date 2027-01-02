;;; emacsvox-man.el --- Speech enable Man -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1995 by T. V. Raman
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: emacsvox, audio interface to emacs man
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
;; Provide additional advice to man-mode 
;;; Code:
;;; Code:

;;  Required modules: 

;;; Code:
(require 'emacsvox-preamble)
(require 'voice-setup)
(require 'man)

;;;   Configure man

(cl-declaim (special Man-switches system-type))

(when (eq system-type 'gnu/linux)
  (setq Man-switches "-a"))

;;;  Map Faces:

(voice-setup-add-map
 '(
   (Man-overstrike  voice-bolden-medium)
   (Man-reverse voice-animate)
   (Man-underline voice-lighten)))

;;;   advice interactive commands 

(defvar emacsvox-man--opening nil
  "Non-nil when the command will present the result after formatting.")

(defun emacsvox--advice-Man-mode-after (&rest _)
  "Set up a manual page and cue direct mode entry."
  (setq paragraph-start "^[     \n\f]*$" paragraph-separate
        "^[     \n\f]*$")
  (modify-syntax-entry 10 " ")
  (setq imenu-generic-expression
        '((nil "\n\\([A-Z].*\\)" 1)
          ("*Subsections*" "^   \\([A-Z].*\\)" 1)))
  (tts-apply-punctuation-mode-policy)
  (emacsvox-pronounce-refresh-pronunciations)
  (unless emacsvox-man--opening (emacsvox-icon 'help)))

(advice-add 'Man-mode :after #'emacsvox--advice-Man-mode-after)

(declare-function emacsvox--code-movement-around "emacsvox-advice-editing")
(declare-function emacsvox--quit-window "emacsvox-advice-windows")
(declare-function emacsvox-speak--destination "emacsvox-speak-status")

(dolist (group '((section Man-goto-section Man-next-section Man-previous-section)
                 (large-movement Man-goto-page Man-next-manpage
                                 Man-previous-manpage Man-goto-see-also-section)))
  (dolist (target (cdr group))
    (advice-add target :around
                (apply-partially #'emacsvox--code-movement-around
                                 'man target (car group) 'before)
                '((name . emacsvox)))))

(defun emacsvox-man--quit (original &rest args)
  "Report a manual window actually dismissed by ORIGINAL with ARGS."
  (if (ems-interactive-p 'Man-kill)
      (emacsvox--quit-window original args)
    (apply original args)))

(advice-add 'Man-kill :around #'emacsvox-man--quit '((name . emacsvox)))

(defvar-local emacsvox-man--failed-tick nil
  "Revision containing an error left by the manual formatter.")

(defun emacsvox-man--displayed (buffer window)
  "Read BUFFER's status if WINDOW still displays the formatted page."
  (when (and (window-live-p window) (eq buffer (window-buffer window)))
    (with-selected-window window
      (when (and Man-page-list
                 (not (equal emacsvox-man--failed-tick (buffer-chars-modified-tick))))
        (emacsvox-speak--destination 'help)))))

(defvar emacsvox--message-presenter)
(declare-function emacsvox--announce-new-message "emacsvox-advice-messages")

(defun emacsvox-man--ready (original process &rest args)
  "Check PROCESS after ORIGINAL handles its output and ARGS.
Man can keep a failed formatter's output as a page.  Synchronous
calls pass a buffer name and message in Emacs 30, or a buffer
and exit status in Emacs 31."
  (let* ((buffer (cond ((processp process) (process-buffer process))
                       ((stringp process) (get-buffer process))
                       (t (car process))))
         (success (cond ((processp process)
                         (and (eq (process-status process) 'exit)
                              (zerop (process-exit-status process))))
                        ((stringp process) (equal (car args) ""))
                        (t (equal (cdr process) 0))))
         (outer emacsvox--message-presenter)
         ;; Man can replace the process error with its formatting message.
         (emacsvox--message-presenter
          (if success outer
            (lambda (arguments text)
              (or (and outer (funcall outer arguments text))
                  (when (and (equal (car arguments) "%s") (stringp text)
                             (string-match (rx " man page " (or "formatted" "cleaned up")
                                               string-end) text))
                    (when (and emacsvox-speak-messages (not inhibit-message))
                      (emacsvox--announce-new-message
                       (concat (substring text 0 (match-beginning 0))
                               " process " (string-trim (car args)))))
                    t))))))
    (prog1 (apply original process args)
      (when (buffer-live-p buffer)
        (unless success
          (with-current-buffer buffer
            (setq emacsvox-man--failed-tick (buffer-chars-modified-tick))))
        (when (and success (processp process))
          (emacsvox-man--displayed buffer (process-get process 'emacsvox-man-window)))))))

(advice-add 'Man-bgproc-sentinel :around #'emacsvox-man--ready '((name . emacsvox)))

(defun emacsvox-man--visit (original &rest args)
  "Read the page returned by ORIGINAL without taking focus from its caller.
Pass ARGS through.  Man can display an empty buffer while formatting,
reuse a page, or leave a result undisplayed."
  (let* ((emacsvox-man--opening t)
         (visit (seq-some #'ems-interactive-p
                          '(man manual-entry man-follow Man-follow-manual-reference Man-at-mouse)))
         (buffer (apply original args)))
    (when-let* ((visit)
                ((memq Man-notify-method '(newframe pushy bully aggressive friendly thrifty)))
                ((buffer-live-p buffer))
                (window (get-buffer-window buffer 'visible)))
      (if-let* ((process (get-buffer-process buffer))
                ((null (buffer-local-value 'Man-page-list buffer))))
          (process-put process 'emacsvox-man-window window)
        (emacsvox-man--displayed buffer window)))
    buffer))

(advice-add 'Man-getpage-in-background :around #'emacsvox-man--visit '((name . emacsvox)))

;;;   Additional commands

(defvar emacsvox-speak--passage-icon)

(defun emacsvox-man-speak-this-section ()
  "Speak current section"
  (interactive)
  (save-excursion
    (let ((start (point))
          (end nil))
      (condition-case nil
          (progn
            (Man-next-section 1)
            (setq end (point)))
        (error (setq end (point-max))))
      (let ((emacsvox-speak--passage-icon 'section))
        (emacsvox-speak-region start end)))))

(defun emacsvox-man-browse-man-page ()
  "Browse the man page --read it a paragraph at a time"
  (interactive)
  (emacsvox-execute-repeatedly 'forward-paragraph))

(autoload 'emacsvox-view-line-to-top 
  "emacsvox-view" "Move current line to top of window"  t)

(cl-declaim (special  Man-mode-map))
(define-key Man-mode-map ";"
            'emacsvox-speak-current-window)
(define-key Man-mode-map "\M-j" 'imenu)
(define-key Man-mode-map "\M- " 'emacsvox-man-speak-this-section)
(define-key Man-mode-map "." 'emacsvox-man-browse-man-page)
(define-key Man-mode-map "t" 'emacsvox-view-line-to-top)
(define-key Man-mode-map "'" 'emacsvox-speak-rest-of-buffer)
(define-key Man-mode-map "N" 'emacsvox-speak-face-forward)
(define-key Man-mode-map "P" 'emacsvox-speak-face-backward)
(define-key Man-mode-map "[" 'backward-paragraph)
(define-key Man-mode-map "]" 'forward-paragraph)

(provide  'emacsvox-man)

;;; emacsvox-man.el ends here

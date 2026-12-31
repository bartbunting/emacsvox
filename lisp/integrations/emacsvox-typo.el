;;; emacsvox-typo.el --- Speech-enable TYPO  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2007, 2011, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop typo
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
;; TYPO == Typographical Editing This module speech-enables typo-mode.
;; Typo-mode's magic insertion commands are speech-enabled to speak
;; the inserted char.

;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)

;;;  Interactive Commands:

(defconst emacsvox-typo--advice-targets
  '(typo-insert-quotation-mark typo-cycle-dashes typo-cycle-ellipsis
    typo-cycle-left-angle-brackets typo-cycle-left-single-quotation-mark
    typo-cycle-multiplication-signs typo-cycle-right-angle-brackets
    typo-cycle-right-single-quotation-mark typo-cycle-spaces
    typo-cycle-question-mark typo-cycle-exclamation-mark typo-change-language)
  "Current Typo commands that receive native advice.")

(defvar emacsvox--message-presenter)
(defvar emacsvox-last-message)
(declare-function emacsvox--protect-logged-message "emacsvox-advice-messages")
(declare-function emacsvox--announce-new-message "emacsvox-advice-messages")
(defvar emacsvox-speak-messages)

(defun emacsvox-typo--cycle-around (original &rest args)
  "Keep redaction marks on Typo's cycling hint during ORIGINAL."
  (let* ((outer (bound-and-true-p emacsvox--message-presenter))
         (emacsvox--message-presenter
          (lambda (arguments result)
            (cond
             ((and (stringp result)
                   (equal (car arguments) "(Inserted %s; type %s for other options)")
                   (or (emacsvox-speak--muted-character-p (1- (point)))
                       (emacsvox-aural--marked-at-p (1- (point)))
                       (emacsvox-aural--concealed-at-p (1- (point)) (point))))
              ;; Both the character name and the repeat key identify the input.
              (let* ((hidden (emacsvox-aural--concealed-at-p (1- (point)) (point)))
                     (muted (emacsvox-speak--muted-character-p (1- (point))))
                     (hint (cond
                            (hidden
                             (propertize result 'emacsvox-aural--password-source 'concealed-text))
                            ((emacsvox-aural--marked-at-p (1- (point)))
                             (format-message (car arguments)
                                             (propertize (nth 1 arguments) 'secret t)
                                             (propertize (nth 2 arguments) 'secret t)))
                            (t result))))
                (when muted (setq hint (propertize hint 'personality 'inaudible)))
                (when message-log-max (emacsvox--protect-logged-message hint))
                (when (and (not hidden) (not muted) emacsvox-speak-messages (not inhibit-message))
                  (emacsvox--announce-new-message hint)))
              t)
             (outer (funcall outer arguments result))))))
    (apply original args)))

(declare-function emacsvox--correction-voice "emacsvox-advice-editing")
(declare-function emacsvox--apply-correction-voice "emacsvox-advice-editing")
(declare-function emacsvox--protect-yanked-range "emacsvox-input-protection")

(defun emacsvox-typo--replace (target original args)
  "Keep speech marks if TARGET replaces punctuation with ARGS.
An ellipsis replaces two dots.  A repeated quote can replace the last
quote several times.  Apply the mark before ORIGINAL displays each hint."
  (let* ((source (current-buffer)) (limit (point))
         (start (pcase target
                  ('typo-cycle-ellipsis (- limit 2))
                  ('typo-insert-quotation-mark (and (eq last-command target) (1- limit))))))
    (if (or (car args) (not start) (< start (point-min)))
        (apply original args)
      (let* ((mask (emacsvox-aural--word-protection start limit))
             (voice (or (emacsvox--correction-voice start limit)
                        (cl-loop for pos from start below limit
                                 when (emacsvox-aural-voice-inaudible-p
                                       (get-text-property pos 'personality))
                                 return 'inaudible)))
             (restore
              (lambda (beg end _)
                (when (and (eq source (current-buffer)) (= beg start) (< beg end))
                  (when mask (emacsvox--protect-yanked-range beg end mask t))
                  (emacsvox--apply-correction-voice beg end voice)))))
        (if (not (or mask voice)) (apply original args)
          (unwind-protect
              (progn
                (add-hook 'after-change-functions restore nil t)
                (apply original args))
            (when (buffer-live-p source)
              (with-current-buffer source (remove-hook 'after-change-functions restore t)))))))))

(defvar typo-language)

(defun emacsvox-typo--around (target original args)
  "Report the change from TARGET once when ORIGINAL succeeds with ARGS."
  (cond
   ((not (ems-interactive-p target)) (apply original args))
   ((eq target 'typo-change-language)
    (let ((before typo-language))
      (prog1 (apply original args)
        (unless (equal before typo-language) (emacsvox-icon 'modified-object)))))
   (t
    (let* ((tick (buffer-chars-modified-tick))
           (previous (bound-and-true-p emacsvox-last-message))
           delegated
           (post-self-insert-hook
            (cons (lambda () (setq delegated t)) post-self-insert-hook)))
      (prog1 (emacsvox-typo--replace target original args)
        (unless (or delegated (= tick (buffer-chars-modified-tick))
                    ;; The spoken hint already named the final choice.
                    (and (not (eq previous (bound-and-true-p emacsvox-last-message)))
                         (stringp emacsvox-last-message)
                         (string-prefix-p "(Inserted " emacsvox-last-message)))
          (let ((last-command-event (preceding-char)))
            (emacsvox-post-self-insert-hook))))))))

(dolist (target emacsvox-typo--advice-targets)
  (let ((advice-function
         (intern (format "emacsvox--advice-%s-around" target))))
    (eval
     `(defun ,advice-function (original &rest args)
        ,(format "Echo the edit made by `%s'." target)
        (emacsvox-typo--around ',target original args)))))

(defun emacsvox-typo--install-advice ()
  "Install native advice after Typo loads."
  (when (and (fboundp 'typo-insert-cycle)
             (not (advice-member-p #'emacsvox-typo--cycle-around 'typo-insert-cycle)))
    (advice-add 'typo-insert-cycle :around #'emacsvox-typo--cycle-around))
  (dolist (target emacsvox-typo--advice-targets)
    (let ((function (intern (format "emacsvox--advice-%s-around" target))))
      (when (and (fboundp target) (not (advice-member-p function target)))
        (advice-add target :around function '((name . emacsvox)))))))

(with-eval-after-load 'typo
  (emacsvox-typo--install-advice))

(provide 'emacsvox-typo)

;;; emacsvox-typo.el ends here

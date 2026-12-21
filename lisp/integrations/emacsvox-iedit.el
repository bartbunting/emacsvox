;;; emacsvox-iedit.el --- Speech-enable IEDIT  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2007, 2011, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop iedit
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
;; IEDIT ==  Edit multiple regions
;; This module speech-enables iedit.

;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-aural-source)

;;;  Map Faces:

(voice-setup-add-map
 '(
   (iedit-occurrence voice-overlay-1)
   (iedit-read-only-occurrence voice-monotone-extra)))

;;;  Interactive Commands:

'(
  iedit-apply-global-modification
  iedit-execute-last-modification
  iedit-expand-down-a-line
  iedit-expand-down-to-occurrence
  iedit-expand-up-a-line
  iedit-expand-up-to-occurrence
  iedit-number-occurrences
  iedit-replace-occurrences
  iedit-restrict-current-line
  iedit-restrict-function

  )

(defvar emacsvox-iedit--advice nil
  "Current Iedit targets and their native advice functions.")
(setq emacsvox-iedit--advice nil)

(declare-function emacsvox-advice-completion--typed-text "emacsvox-advice-completion")
(declare-function emacsvox--text-for-insertion "emacsvox-advice-editing")
(declare-function iedit-find-current-occurrence-overlay "iedit-lib")
(declare-function iedit-region-active "iedit-lib")
(declare-function iedit-printable "iedit-lib")
(declare-function emacsvox--announce-new-message "emacsvox-advice-messages")
(declare-function emacsvox-speak--present-physical-line "emacsvox-speak")
(defvar emacsvox--message-presenter)
(defvar iedit-occurrence-type-local)
(defvar iedit-initial-string-local)
(defvar iedit-last-occurrence-local)
(defvar iedit-last-initial-string-global)
(defvar iedit-occurrences-overlays)
(defvar iedit-mode)

(defvar emacsvox-iedit--selection nil
  "Bounds of the selection supplying the initial literal match.")

(defun emacsvox-iedit--copy (text start end)
  "Keep explicit masks and voices when Iedit copies TEXT from START to END."
  (if (and (stringp text) (<= (point-min) start end (point-max))
           (equal text (buffer-substring-no-properties start end)))
      (emacsvox--text-for-insertion
       (emacsvox-advice-completion--typed-text text start end))
    text))

(defun emacsvox-iedit--current (text)
  "Recover properties from the occurrence Iedit used for TEXT."
  (if-let* ((text)
            (match (or (iedit-find-current-occurrence-overlay)
                       (car iedit-occurrences-overlays)))
            (start (overlay-start match)))
      (emacsvox-iedit--copy text start (overlay-end match))
    text))

(defvar emacsvox-iedit--literal nil
  "While Iedit counts matches, pair its generated pattern with the literal.")

(defun emacsvox-iedit--quote (original text)
  "Keep speech properties when ORIGINAL quotes literal TEXT for a search."
  (when (and emacsvox-iedit--selection (eq text iedit-initial-string-local))
    (setq text (emacsvox-iedit--copy text (car emacsvox-iedit--selection)
                                     (cdr emacsvox-iedit--selection))
          iedit-initial-string-local text))
  (let* ((regexp (funcall original text))
         (quoted (regexp-quote text)))
    ;; Quoting a special character strips all properties.  Iedit may
    ;; also add word boundaries.  Map each span to its escaped length.
    (when-let* (((not (equal quoted text)))
                (offset (string-search quoted regexp)))
      (pcase-dolist (`(,from ,to ,props)
                     (object-intervals (emacsvox-aural--mask-passwords text)))
        (let ((end (+ offset (length (regexp-quote (substring text from to))))))
          (when-let* ((mask (plist-get props 'emacsvox-aural--masked-password)))
            (put-text-property offset end 'emacsvox-aural--password-source mask regexp))
          (when-let* ((voice (plist-get props 'personality)))
            (put-text-property offset end 'personality voice regexp))
          (setq offset end))))
    (when (and emacsvox-iedit--literal
               (not (memq iedit-occurrence-type-local '(regexp markup-tag))))
      (setq emacsvox-iedit--literal (cons regexp text)))
    regexp))

(defun emacsvox-iedit--count (original &rest args)
  "Read the literal in ORIGINAL's match count without changing its search or log.
Pass ARGS through.  Only substitute the pattern Iedit just generated."
  (let* ((emacsvox-iedit--literal 'pending)
         (outer (bound-and-true-p emacsvox--message-presenter))
         (emacsvox--message-presenter
          (lambda (arguments result)
            (cond
             ((and outer (funcall outer arguments result)))
             ((and (consp emacsvox-iedit--literal)
                   (member (car arguments) '("%d matches for \"%s\""
                                             "iedit %s. %d matches for \"%s\""))
                   (equal (car (last arguments))
                          (iedit-printable (car emacsvox-iedit--literal))))
              (when (and emacsvox-speak-messages (not inhibit-message))
                (emacsvox--announce-new-message
                 (concat (when (nth 3 arguments)
                           (format "Iedit %s. " (nth 1 arguments)))
                         (let ((n (car (last arguments 2))))
                           (format (if (= n 1) "%d match for " "%d matches for ") n))
                         (iedit-printable (cdr emacsvox-iedit--literal)))))
              t)))))
    (apply original args)))

(dolist (target '(iedit-toggle-case-sensitive iedit-toggle-search-invisible))
  (push (list target :around 'emacsvox-iedit--count) emacsvox-iedit--advice))

(defun emacsvox--advice-iedit-mode-around (original &optional arg)
  "Keep the selection bounds until ORIGINAL starts Iedit with ARG."
  (let ((emacsvox-iedit--selection
         (and (not iedit-mode) (iedit-region-active)
              (not (pcase (prefix-numeric-value arg)
                     (4 iedit-last-occurrence-local)
                     (16 iedit-last-initial-string-global)))
              (cons (region-beginning) (region-end)))))
    (prog1 (emacsvox-iedit--count original arg)
      (when (ems-interactive-p 'iedit-mode)
        (emacsvox-icon (if iedit-mode 'on 'off))))))

(push '(iedit-mode :around emacsvox--advice-iedit-mode-around)
      emacsvox-iedit--advice)
(push '(iedit-current-occurrence-string :filter-return emacsvox-iedit--current)
      emacsvox-iedit--advice)
(push '(iedit-regexp-quote :around emacsvox-iedit--quote)
      emacsvox-iedit--advice)

(defun emacsvox--advice-iedit-done-after (&rest _)
  "speak." (emacsvox-icon 'close-object) (message "IEdit done"))

(push '(iedit-done :after emacsvox--advice-iedit-done-after)
      emacsvox-iedit--advice)

(defun emacsvox-iedit--register-after-group (targets feedback)
  "Define and register after advice for TARGETS using FEEDBACK."
  (dolist (target targets)
    (let ((advice-function
           (intern (format "emacsvox--advice-%s-after" target))))
      (eval
       `(defun ,advice-function (&rest _)
          ,(format "Provide speech feedback after `%s'." target)
          (when (ems-interactive-p ',target)
            (,feedback ',target))))
      (push (list target :after advice-function)
            emacsvox-iedit--advice))))

(defconst emacsvox-iedit--movement-commands
  '(iedit-prev-occurrence iedit-next-occurrence
    iedit-goto-last-occurrence iedit-goto-first-occurrence))

(defun emacsvox-iedit--move (original &rest args)
  "Report the boundary or destination of ORIGINAL with ARGS once.
Iedit stops before wrapping.  A negative count calls the opposite
command, so only the outer call should read the result."
  (let ((command ems--interactive-fn-name))
    (if (not (and (memq command emacsvox-iedit--movement-commands)
                  (ems-interactive-p command)))
        (apply original args)
      (let* ((start (point))
             (step (memq command '(iedit-next-occurrence iedit-prev-occurrence)))
             (outer (bound-and-true-p emacsvox--message-presenter))
             boundary wrap
             (emacsvox--message-presenter
              (lambda (arguments result)
                (pcase (car arguments)
                  ((or "This is the first occurrence." "This is the last occurrence.")
                   (setq boundary (car arguments)))
                  ((or "Located the first occurrence." "Located the last occurrence.")
                   (when step (setq wrap "Wrapped."))
                   (setq boundary nil)
                   t)
                  (_ (and outer (funcall outer arguments result)))))))
        (prog1 (apply original args)
          (cond
           ((and boundary (= start (point)))
            (emacsvox-aural-submit
             boundary :module 'iedit :occasion 'navigation
             :facts '(:events (operation-failed))))
           ((or wrap (not step) (/= start (point)))
            (let ((emacsvox-aural-submission-module 'iedit))
              (emacsvox-speak--present-physical-line
               nil (when (/= start (point))
                     (list (emacsvox-aural-compatibility-icon 'large-movement)))
               nil nil (or boundary wrap))))))))))

(dolist (target emacsvox-iedit--movement-commands)
  (push (list target :around 'emacsvox-iedit--move) emacsvox-iedit--advice))

(defun emacsvox-iedit--help-feedback (_target)
  "Play the help icon after an Iedit help command."
  (emacsvox-icon 'help))

(emacsvox-iedit--register-after-group
 '(iedit-describe-bindings iedit-describe-key iedit-describe-mode)
 #'emacsvox-iedit--help-feedback)

(defun emacsvox-iedit--task-feedback (target)
  "Announce completion of Iedit command TARGET."
  (emacsvox-icon 'task-done)
  (message "%s" target))

(emacsvox-iedit--register-after-group
 '(iedit-upcase-occurrences iedit-downcase-occurrences
   iedit-blank-occurrences iedit-delete-occurrences)
 #'emacsvox-iedit--task-feedback)

(defun emacsvox--advice-iedit-show/hide-lines-after (&rest _)
  "speak."
  (when (memq ems--interactive-fn-name
              '(iedit-show/hide-context-lines
                iedit-show/hide-occurrence-lines))
    (emacsvox-speak-line)
    (emacsvox-icon (if iedit-hiding 'on 'off))))

(dolist (target '(iedit-show/hide-context-lines
                  iedit-show/hide-occurrence-lines))
  (push (list target :after
              'emacsvox--advice-iedit-show/hide-lines-after)
        emacsvox-iedit--advice))

(defun emacsvox-iedit--install-advice ()
  "Install native advice after Iedit loads."
  (dolist (entry emacsvox-iedit--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target where function '((name . emacsvox)))))))

(with-eval-after-load 'iedit
  (emacsvox-iedit--install-advice))

(provide 'emacsvox-iedit)

;;; emacsvox-iedit.el ends here

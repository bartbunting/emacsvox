;;; emacsvox-tempo.el --- Speech enable tempo  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, Spoken Feedback, Template filling, html editing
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
;; tempo.el provides the
;; infrastructure  for building up templates.
;; This is used by html-helper-mode to allow for easy writing of HTML
;; This module extends Emacsvox to provide fluent spoken feedback
;;; Code:

;;;  requires
(require 'emacsvox-preamble)
(require 'emacsvox-advice-completion)
(require 'emacsvox-advice-editing)
(require 'emacsvox-advice-search)
(require 'tempo)

;;;   First setup tempo variables:

;; Prompting in the minibuffer is useful:

(cl-declaim  (special tempo-interactive))
(setq tempo-interactive t)
(add-hook
 'tempo-insert-string-hook
 #'(lambda (string)
     (tts-speak string)
     string))

;;;   Advice: 

(defun emacsvox-tempo--prompt (original &rest args)
  "Keep speech marks when ORIGINAL reads a value for a template."
  (let ((emacsvox-replace--value-depth (1+ (minibuffer-depth))))
    (apply original args)))

(advice-add 'tempo-insert-prompt :around #'emacsvox-tempo--prompt)

(defvar emacsvox-tempo--tag nil
  "The start and typed prefix found during a tag command, or `waiting'.")

(defun emacsvox-tempo--tag-input (match)
  "Record the actual MATCH before Tempo replaces the tag.
Use the configured match finder only once, even when it is a function."
  (when (and (eq emacsvox-tempo--tag 'waiting) (consp match)
             (stringp (car match)) (integer-or-marker-p (cdr match))
             (<= (point-min) (cdr match)) (< (cdr match) (point))
             (equal (car match) (buffer-substring-no-properties (cdr match) (point))))
    (let* ((start (- (point) (length (car match))))
           (text (emacsvox--protect-typed-text (car match) start (point))))
      (setq emacsvox-tempo--tag (cons start (emacsvox--plain-yank-choice text)))))
  match)

(advice-add 'tempo-find-match-string :filter-return #'emacsvox-tempo--tag-input)

(defun emacsvox-tempo--restore-tag (limit)
  "Keep speech marks on the prefix retained in the replacement up to LIMIT."
  (when (consp emacsvox-tempo--tag)
    (let* ((start (car emacsvox-tempo--tag)) (input (cdr emacsvox-tempo--tag))
           (end (+ start (length input))))
      (when (and (object-intervals input) (<= (point-min) start end limit (point-max))
                 (string-equal-ignore-case input (buffer-substring-no-properties start end)))
        (emacsvox-advice-completion--restore-input input start end)))))

(defvar emacsvox-tempo--report nil
  "Feedback due for an interactive tag command, either `tag' or `template'.")

(defun emacsvox-tempo--destination ()
  "Read the line reached after inserting a template."
  (let ((emacsvox-show-point t)
        (emacsvox-aural-submission-module 'tempo)
        (emacsvox-aural-submission-occasion 'edit)
        (emacsvox-aural-submission-facts '(:events (object-changed))))
    (emacsvox-speak--present-physical-line
     nil (list (emacsvox-aural-compatibility-icon 'select-object))
     (list 'tempo 'position (point)))))

(defun emacsvox-tempo--insert (original template region)
  "Read the result of inserting TEMPLATE on REGION through ORIGINAL.
For a tag, wait for the command to restore marks on any reused input."
  (let ((direct (and template (ems-interactive-p template)))
        (source (current-buffer)) (tick (buffer-chars-modified-tick)))
    (prog1 (funcall original template region)
      (let ((changed (and (eq source (current-buffer)) (/= tick (buffer-chars-modified-tick)))))
        (cond
         (direct (when changed (emacsvox-tempo--destination)))
         ((eq emacsvox-tempo--report 'tag)
          (setq emacsvox-tempo--report (and changed 'template))))))))

(advice-add 'tempo-insert-template :around #'emacsvox-tempo--insert)

(defun emacsvox-tempo--finish-tag (limit)
  "Protect and present the result up to LIMIT before showing any choices."
  (emacsvox-tempo--restore-tag limit)
  (pcase emacsvox-tempo--report
    ('template (emacsvox-tempo--destination))
    ('tag
     (when (and (consp emacsvox-tempo--tag)
                (< (+ (car emacsvox-tempo--tag) (length (cdr emacsvox-tempo--tag))) limit))
       (emacsvox-advice-completion--report-expansion
        (emacsvox-aural-source-substring (car emacsvox-tempo--tag) limit)
        'tempo 'completion-input-updated 'complete))))
  (setq emacsvox-tempo--report nil emacsvox-tempo--tag nil))

(defun emacsvox-tempo--complete (original &rest args)
  "Preserve the prefix replaced by ORIGINAL in this buffer."
  (let ((emacsvox-tempo--report
         (and (memq ems--interactive-fn-name '(tempo-complete-tag tempo-expand-if-complete))
              (ems-interactive-p ems--interactive-fn-name) 'tag))
        (emacsvox-tempo--tag 'waiting) (limit (copy-marker (point) t))
        (tick (buffer-chars-modified-tick)))
    (unwind-protect
        (prog1 (apply original args)
          (when (and (eq (marker-buffer limit) (current-buffer))
                     (/= tick (buffer-chars-modified-tick)))
            (emacsvox-tempo--finish-tag limit)))
      (set-marker limit nil))))

(dolist (command '(tempo-complete-tag tempo-expand-if-complete))
  (advice-add command :around #'emacsvox-tempo--complete))

(defun emacsvox-tempo--choices (original string tags)
  "Restore the marks on STRING in the TAGS displayed by ORIGINAL."
  (let ((prefix (cdr-safe emacsvox-tempo--tag)))
    ;; Tempo may wait in the list with the partial result already visible.
    (when (and prefix (equal prefix string))
      (emacsvox-tempo--finish-tag (point)))
    (if (not (and prefix (equal prefix string) (object-intervals prefix)))
        (funcall original string tags)
      (funcall original string
               (mapcar
                (lambda (tag)
                  (if (not (and (stringp (car-safe tag))
                                (string-prefix-p prefix (car tag) completion-ignore-case))) tag
                    (let ((name (copy-sequence (car tag))))
                      (pcase-dolist (`(,start ,end ,props) (object-intervals prefix))
                        (when props (add-text-properties start end props name)))
                      (cons name (cdr tag)))))
                tags)))))

(advice-add 'tempo-display-completions :around #'emacsvox-tempo--choices)

(defun emacsvox-tempo--move (command original &rest args)
  "Read the line only when COMMAND reaches another mark."
  (let ((emacsvox-show-point t))
    (apply #'emacsvox--code-movement-around 'tempo command 'select-object nil original args)))

(dolist (command '(tempo-forward-mark tempo-backward-mark))
  (advice-add command :around (apply-partially #'emacsvox-tempo--move command)
              '((name . emacsvox))))

(defun emacsvox--advice-html-helper-smart-insert-item-after (&rest _)
  "Speak the line."
  (when (ems-interactive-p 'html-helper-smart-insert-item)
    (emacsvox-speak-line)))

(with-eval-after-load 'html-helper-mode
  (advice-add 'html-helper-smart-insert-item :after
              #'emacsvox--advice-html-helper-smart-insert-item-after))

(emacsvox-pronounce-add-super 'sgml-mode 'html-helper-mode)

(provide 'emacsvox-tempo)

;;; emacsvox-tempo.el ends here

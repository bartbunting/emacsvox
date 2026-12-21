;;; emacsvox-speak-messages.el --- Message history and replay -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Spoken Output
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

;; Message history and replay.
;; The core speech facade retains activation in its established order.

;;; Code:

(require 'cl-lib)
(require 'tts-speak)

(defvar emacsvox-notifications-buffer)
(defvar emacsvox-last-message)
(declare-function emacsvox-speak-line "emacsvox-speak" (&optional arg))
(declare-function ems--this-line "emacsvox-speak" ())
(declare-function emacsvox-icon "emacsvox-sounds" (icon))
(declare-function pip-speak "pip" (text))

;;; Helper: Log Message Quietly

(defun ems--log-message (m)
  "Log the spoken copy of M without echoing it."
  ;; Apply masks and visibility rules in the source buffer.
  (let ((inhibit-read-only t)
        (text (emacsvox-aural--feedback-copy (format "%s" m))))
    (with-current-buffer (messages-buffer)
      (goto-char (point-max))
      (insert text "\n"))))

(defvar-local emacsvox-speak-messages t
  "Option indicating if messages are spoken.  If nil,
emacsvox will not speak messages as they are echoed to the
message area.  You can use command
`emacsvox-toggle-speak-messages' bound to
\\[emacsvox-toggle-speak-messages].")

(defun emacsvox--notifications-init ()
  "Init Notifications buffer."
  (let ((buffer (get-buffer-create " *Notifications*")))
    (with-current-buffer buffer
      (special-mode)
      buffer)))

(defun emacsvox-view-notifications ()
  "Display notifications."
  (interactive)

  (unless (buffer-live-p emacsvox-notifications-buffer)
    (setq emacsvox-notifications-buffer (emacsvox--notifications-init)))
  (emacsvox-icon 'open-object)
  (funcall-interactively #'pop-to-buffer emacsvox-notifications-buffer))

(defconst emacsvox-notifications-max 128
  " notifications cache-size")

(defun emacsvox-notifications-truncate ()
  "Trim notifications cache."
  (when (buffer-live-p emacsvox-notifications-buffer)
    (with-current-buffer emacsvox-notifications-buffer
      (save-excursion
        (save-restriction
          (widen)
          (let ((lines (count-lines (point-min) (point-max)))
                (inhibit-read-only t))
            (when (> lines emacsvox-notifications-max)
              (goto-char (point-min))
              (forward-line (- lines emacsvox-notifications-max))
              (delete-region (point-min) (point)))))))))

(defun emacsvox-log-notification (text)
  "Log a notification in our notifications buffer."

  (unless (buffer-live-p emacsvox-notifications-buffer)
    (setq emacsvox-notifications-buffer (emacsvox--notifications-init)))
  (let ((copy (emacsvox-aural--replay-copy text))
        (inhibit-read-only t))
    (with-current-buffer emacsvox-notifications-buffer
      (save-restriction
        (widen)
        ;; Follow new arrivals only when already at the end of the log.
        (let ((following (eobp)))
          (save-excursion
            (goto-char (point-max))
            (insert (format "%s\n" copy)))
          (when following (goto-char (point-max))))))))

;;;    quieten messages

(ems-generate-switcher 'emacsvox-toggle-speak-messages
                       'emacsvox-speak-messages
                       "Toggle  state of whether emacsvox echoes messages.")

;;;   Speak the last message again:

(defvar ems--message-filter nil
  "Internal variable holding  pattern used to filter spoken messages.")

(declare-function emacsvox--choice-text "emacsvox-advice-input")
(declare-function emacsvox--speak-choice "emacsvox-advice-input" (text &optional initial))

(defun emacsvox-speak-message-again (&optional from-message-cache)
  "Repeat the pending question, or the last message from Emacs.
During a multiple-choice question, include its full explanation and
choices.  Otherwise read the last Messages line, or the cached message
with prefix FROM-MESSAGE-CACHE.  Interactive use also copies the text
to the kill ring.  A visible Messages line keeps its redaction marks
on copy.  A cached repeat copies only what was retained."
  (interactive "P")
  (let* ((choice (and (fboundp 'emacsvox--choice-text) (emacsvox--choice-text)))
         (text (or choice (and from-message-cache emacsvox-last-message))))
    (cond
     (choice
      (emacsvox--speak-choice (emacsvox-aural--replay-copy text t))
      (setq text (emacsvox-aural--replay-copy text)))
     (text
      (setq text (emacsvox-aural--replay-copy text))
      (tts-speak text))
     ((not from-message-cache)
      (with-current-buffer (messages-buffer)
        (save-excursion
          (goto-char (point-max))
          (skip-syntax-backward " >")
          (setq text (emacsvox-aural--replay-copy (ems--this-line) t))
          (emacsvox-speak-line)))))
    (when (and text (called-interactively-p 'interactive))
      (kill-new text))))

;;; Lisp results in the echo area

(defun emacsvox--eval-public-abbreviation (value &optional princ printed)
  "Return a verifiable public abbreviation of VALUE, or nil.
Use the current limits and PRINC syntax.  If supplied, PRINTED is the
actual representation.  Require an exact match after replacing private
members, with no replacement visible.
For example, a quoted argument can print even at length one."
  (when (and (or (natnump print-length) (natnump print-level))
             (or (consp value) (vectorp value)))
    (let ((seen (make-hash-table :test #'eq))
          (omitted 'emacsvox--omitted))
      (cl-labels
          ((preview
            (item depth)
            (cond
             ;; Never separate a sensitive option from its edit data.
             ((and (symbolp item) (get item 'emacsvox-sensitive)) omitted)
             ((gethash item seen) omitted)
             ((or (consp item) (vectorp item))
              (puthash item t seen)
              (let ((short (and print-length (length> item print-length))))
                (cond
                 ((and print-level (>= depth print-level))
                  (if (vectorp item) (vector omitted) (list omitted)))
                 ((and (consp item) (not short) (not (proper-list-p item))) omitted)
                 (t
                  (let* ((prefix (if short (seq-take item print-length) item))
                         (copy (mapcar (lambda (part) (preview part (1+ depth))) prefix)))
                    (when short (setq copy (nconc copy (list omitted))))
                    (if (vectorp item) (vconcat copy) copy))))))
             ((emacsvox-aural--private-printed-value-p item princ) omitted)
             (t item))))
        (let ((text (prin1-to-string (preview value 0) princ)))
          (and (string-search "..." text)
               (not (string-search (symbol-name omitted) text))
               (equal text (or printed (prin1-to-string value princ)))
               text))))))

(defun emacsvox--eval-result-text (result)
  "Describe RESULT using the print limits for this evaluation."
  (cond
   ((and (stringp result) (string-empty-p result)) "Empty string")
   ((stringp result)
    (let ((text (emacsvox-aural--replay-copy result t)))
      ;; Only count visible, audible whitespace.  A fold can leave
      ;; an empty string or a few spaces around the omitted text.
      (if (and (equal text result)
               (string-match-p "\\`[[:blank:]\n\r\f\v]+\\'" text)
               (cl-loop for pos = 0 then (next-property-change pos text)
                        while pos
                        never (emacsvox-aural-voice-inaudible-p
                               (emacsvox-aural--string-style text pos))))
          (let ((count (format "Whitespace, %d character%s"
                               (length text) (if (= 1 (length text)) "" "s"))))
            (if (emacsvox-aural--marked-string-p text)
                (propertize count 'emacsvox-aural--password-source 'hidden)
              count))
        text)))
   (t
    (pcase-let* ((`(,_ ,full ,limit) (eval-expression-get-print-arguments current-prefix-arg))
                 (print-length (unless full eval-expression-print-length))
                 (print-level (unless full eval-expression-print-level))
                 (eval-expression-print-maximum-character limit))
      ;; Formatting a collection strips protection from its members.
      (if (emacsvox-aural--private-printed-value-p result t)
          (or (emacsvox--eval-public-abbreviation result t)
              (propertize (format "%s" result) 'emacsvox-aural--password-source
                          (emacsvox-aural--printed-mask result t)))
        (concat (format "%s" result)
                ;; Keep ordinary numbers brief.  A prefix can request the
                ;; extra representations and raise the character limit.
                (and current-prefix-arg limit (eval-expression-print-format result))))))))

;;; Pip: Use Piper if available.
;; Uses pip if piper loaded, otherwise falls back to notifications

(defun emacsvox-pip (text)
  "Speak text, either using piper or regular notification stream."
  (cond
   ((featurep 'pip) (pip-speak text))
   (t (tts-notify text))))

(provide 'emacsvox-speak-messages)

;;; emacsvox-speak-messages.el ends here

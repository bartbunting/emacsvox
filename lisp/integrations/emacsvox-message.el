;;; emacsvox-message.el --- Speech enable Message   -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1995 by T. V. Raman
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: emacsvox, audio interface to emacs posting messages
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
;; advice for posting message commands
;;; Code:

;;;  requires
(require 'emacsvox-preamble)
(require 'emacsvox-advice-editing)
(require 'emacsvox-input-protection)
(require 'emacsvox-advice-search)
(require 'emacsvox-mail-quotes)
(require 'emacsvox-aural-provider-workflows)
(require 'emacsvox-aural-submission)
(require 'message)
(eval-when-compile (require 'nnheader))
(require 'mml)
(require 'subr-x)
(declare-function emacsvox--protect-symbol-copies "emacsvox-advice-completion")
(declare-function emacsvox-speak--present-physical-line "emacsvox-speak")

;;;  customize
(defgroup emacsvox-message nil
  "Emacsvox customizations for message mode"
  :group 'emacsvox
  :group 'message
  :prefix "emacsvox-message-")

;;;  voice mapping

(voice-setup-add-map
 '(
   (message-cited-text voice-smoothen)
   (message-header-cc voice-bolden)
   (message-header-name voice-animate)
   (message-header-newsgroups voice-bolden)
   (message-header-other voice-monotone)
   (message-header-subject voice-animate)
   (message-header-to voice-brighten)
   (message-header-xheader voice-monotone)
   (message-mml voice-brighten)
   (message-separator voice-bolden-extra)))

;;;   advice interactive commands

(defmacro emacsvox-message--define-advice (target where &rest body)
  "Define direct WHERE advice for interactive Message TARGET using BODY."
  (declare (indent 2))
  (let ((function
         (intern (format "emacsvox--advice-%s-%s"
                         target
                         (substring (symbol-name where) 1)))))
    `(progn
       (defun ,function (&rest _)
         ,(format "Provide spoken feedback %s `%s'." where target)
         (when (ems-interactive-p ',target)
           ,@body))
       (advice-add
        ',target ,where #',function '((name . emacsvox))))))

(defvar emacsvox--message-presenter)
(defvar emacsvox-speak-messages)

(defvar-local emacsvox-message--send-active nil
  "Non-nil while Emacsvox is reporting a Message send operation.")

(defun emacsvox-message--present (text facts icon &optional occasion)
  "Present FACTS with ICON before TEXT for OCCASION, normally a state change."
  (let ((options
         (list :module 'message :occasion (or occasion 'state-change) :facts facts
               :interruption-policy
               (if (or (eq occasion 'navigation)
                       (and tts-stop-immediately (not tts-quiet)))
                   'lane 'none)
               :compatibility-actions
               (list (emacsvox-aural-compatibility-icon icon)))))
    (if tts-quiet
        (apply #'emacsvox-aural-submit-actions options)
      (apply #'emacsvox-aural-submit text options))))

(defun emacsvox-message--send-feedback (event icon text &optional data action)
  "Report EVENT with ICON and TEXT, optional error DATA and mail ACTION."
  (condition-case err
      (emacsvox-message--present
       (if data
           (format "%s: %s" text (emacsvox-aural--feedback-error-text data))
         text)
       (append (list :role 'message :events (list event))
               (when action (list :mail-action-kind action)))
       icon)
    (error
     (emacsvox-aural-diagnostic-log-event
      'message-feedback-error :operation 'message-send :condition (car err)))))

(defun emacsvox-message--copy-outcome (draft previous)
  "Classify a successful send with a copy header but no new delivery record.
The built-in methods push a new entry onto PREVIOUS even on a resend.
Return `filed' for a copy alone or `unknown' if a custom method could
have sent DRAFT without recording delivery.  Otherwise return nil."
  (when (buffer-live-p draft)
    (with-current-buffer draft
      (when (and (derived-mode-p 'message-mode)
                 (eq previous message-sent-message-via)
                 (save-match-data
                   (or (message-field-value "fcc" t)
                       (message-field-value "gcc" t))))
        (if (cl-every
             (lambda (method)
               (pcase method
                 (`(,_ ,_ message-send-via-mail) t)
                 (`(,_ ,_ message-send-via-news)
                  (eq message-send-news-function #'message-send-news))))
             message-send-method-alist)
            'filed
          'unknown)))))

(defvar emacsvox-message--pending-reply nil
  "Non-nil while Notmuch, mu4e or Resend prepares a draft out of view.")

(defun emacsvox--advice-message-send-around (original &rest arguments)
  "Call ORIGINAL with ARGUMENTS and report the complete send outcome."
  (if emacsvox-message--send-active
      (apply original arguments)
    (let* ((emacsvox-message--send-active t)
           (draft (current-buffer))
           (previous message-sent-message-via)
           (outer (bound-and-true-p emacsvox--message-presenter))
           (emacsvox--message-presenter
            (lambda (args value)
              (or (and (eq draft (current-buffer))
                       (member args '(("Sending...") ("Sending...done"))))
                  ;; Resend kills its temporary draft before the final echo.
                  (and (eq emacsvox-message--pending-reply 'resend)
                       (equal (cdr args) arguments)
                       (member (car args) '("Resending message to %s..."
                                            "Resending message to %s...done")))
                  (and outer (funcall outer args value)))))
           result)
      (emacsvox-message--send-feedback 'operation-started 'progress "Sending message")
      (condition-case error-data
          (setq result (apply original arguments))
        (quit
         (emacsvox-message--send-feedback
          'operation-failed 'warn-user "Send interrupted. Delivery status unknown")
         (signal (car error-data) (cdr error-data)))
        (error
         (emacsvox-message--send-feedback
          'operation-failed 'warn-user "Send failed or incomplete" error-data)
         (signal (car error-data) (cdr error-data))))
      (if result
          (pcase (unless (eq emacsvox-message--pending-reply 'resend)
                   (ignore-errors (emacsvox-message--copy-outcome draft previous)))
            ('filed
             (emacsvox-message--send-feedback
              'operation-completed 'task-done "Copy only. No message sent" nil 'save))
            ('unknown
             (emacsvox-message--send-feedback
              'operation-completed 'task-done "Processing complete"))
            (_ (emacsvox-message--send-feedback 'operation-completed 'task-done "Message sent")))
        (emacsvox-message--send-feedback
         'operation-failed 'warn-user "Send failed or incomplete"))
      result)))

(advice-add
 'message-send :around #'emacsvox--advice-message-send-around
 '((name . emacsvox)))

(defvar emacsvox--mail-composition)

(defun emacsvox-message--resend (original &rest args)
  "Use send feedback for an interactive resend through ORIGINAL with ARGS.
Message prepares a temporary buffer and reports the address twice."
  (if (or (ems-interactive-p 'message-resend) (ems-interactive-p 'mu4e-compose-resend))
      (let ((emacsvox-message--pending-reply 'resend))
        (apply #'emacsvox--advice-message-send-around original args))
    (apply original args)))

(advice-add 'message-resend :around #'emacsvox-message--resend)

(defun emacsvox-message--announce-draft (&optional label)
  "Announce the draft with LABEL and the line where you can start editing."
  (emacsvox-message--present
   (or label "Compose message")
   '(:role mail-view :mail-view-kind compose :mail-action-kind compose
     :events (mail-view-opened))
   'open-object)
  (emacsvox-aural-call-with-submission
   #'emacsvox-speak-line
   :module 'message :occasion 'navigation
   :facts (list :role 'message-part :events '(focus-entered)
                :message-part-kind (if (message-point-in-header-p) 'header 'body))
   :delivery-policy 'ordered :interruption-policy 'none)
  (when (bound-and-true-p emacsvox--mail-composition)
    (setq emacsvox--mail-composition (current-buffer))))

(defun emacsvox--advice-message-setup-1-after (&rest _)
  "Announce a draft when ready, allowing Notmuch and mu4e to finish setup."
  (cond ((memq emacsvox-message--pending-reply '(mu4e resend)) nil)
        ((and (eq emacsvox-message--pending-reply t)
              (derived-mode-p 'notmuch-message-mode))
         (setq emacsvox-message--pending-reply (current-buffer)))
        (t (emacsvox-message--announce-draft))))

(defun emacsvox--advice-notmuch-mua-reply-around (original &rest arguments)
  "Read the reply after ORIGINAL inserts the citation and positions point."
  (let ((emacsvox-message--pending-reply t))
    (prog1 (apply original arguments)
      (when (eq emacsvox-message--pending-reply (current-buffer))
        (emacsvox-message--announce-draft)))))

(with-eval-after-load 'notmuch-mua
  (advice-add 'notmuch-mua-reply :around #'emacsvox--advice-notmuch-mua-reply-around
              '((name . emacsvox))))

(advice-add
 'message-setup-1 :after #'emacsvox--advice-message-setup-1-after
 '((name . emacsvox)))

(defun emacsvox-message--compose-fields (headers &optional editing)
  "Read HEADERS with the speech marks and voices on each value.
For EDITING use the current header restriction and keep the actual
characters, even when the source display folds or masks a value."
  ;; Message's mail-fetch-field strips all properties before it joins
  ;; repeated headers.  Unfold each value while its source is available.
  (save-excursion
    (save-restriction
      (unless editing (message-narrow-to-headers-or-head))
      (let ((case-fold-search t))
        (cl-loop
         for header in headers collect
         (let ((pattern (concat "^" (regexp-quote header) "[ \t]*:[ \t]*"))
               values)
           (goto-char (point-min))
           (while (re-search-forward pattern nil t)
             (let ((start (point)))
               (while (and (= (forward-line 1) 0) (looking-at "[ \t]")))
               (let* ((end (if (eq (char-before) ?\n) (1- (point)) (point)))
                      (source (emacsvox-aural-source-substring start end))
                      (value (if editing (emacsvox--plain-yank-choice source)
                               (emacsvox-aural--feedback-copy source t)))
                      (unfolded (string-trim
                                 (replace-regexp-in-string "\n[ \t]+" " " value t t))))
                 (unless (string-empty-p unfolded)
                   (push unfolded values)))))
           (when values (string-join (nreverse values) ", "))))))))

(defvar emacsvox-message--field-source nil
  "Buffer supplying headers for an interactive draft edit.")

(defun emacsvox-message--fetch-field (original header &optional first)
  "Keep marks when ORIGINAL reads HEADER for a draft edit.
Leave FIRST and any transformed field values to Message."
  (let ((value (funcall original header first)))
    (if (not (and value (not first) (eq emacsvox-message--field-source (current-buffer))))
        value
      (let ((source (save-match-data
                      (car (emacsvox-message--compose-fields (list header) t)))))
        (if (equal value source) source value)))))

(advice-add 'message-fetch-field :around #'emacsvox-message--fetch-field)

(defun emacsvox-message--field-prefix (header)
  "Return the part of the first HEADER before its last physical line."
  (save-match-data
    (save-excursion
      (save-restriction
        (message-narrow-to-headers)
        (let ((case-fold-search t))
          (when (re-search-forward (concat "^" (regexp-quote header) ":") nil t)
            (let ((start (pos-bol)) (end (pos-bol)))
              (while (and (zerop (forward-line)) (looking-at-p "[ \t]"))
                (setq end (point)))
              (when (> end start)
                (buffer-substring-no-properties start end)))))))))

(defun emacsvox-message--finish-field (header prefix)
  "Remove PREFIX only when Message replaced just the last line of HEADER."
  (when prefix
    (save-match-data
      (save-excursion
        (save-restriction
          (message-narrow-to-headers)
          ;; Removing Cc or Bcc can move the start of To.
          (let ((case-fold-search t))
            (when (re-search-forward (concat "^" (regexp-quote header) ":") nil t)
              (beginning-of-line)
              (when (looking-at-p (regexp-quote (concat prefix header ": ")))
                (delete-region (point) (+ (point) (length prefix)))))))))))

(defun emacsvox-message--read-subject (spec)
  "Retain marks when Message prompts for the subject in interactive SPEC."
  (let ((emacsvox-replace--value-depth (1+ (minibuffer-depth))))
    (advice-eval-interactive-spec spec)))

(defun emacsvox-message--change-subject (original &rest args)
  "Retain both subjects and announce the change made by ORIGINAL with ARGS."
  ;; Emacs 30 prompts in the interactive form and 31 in the function body.
  (interactive #'emacsvox-message--read-subject)
  (if (not (ems-interactive-p 'message-change-subject))
      (apply original args)
    (let* ((prefix (emacsvox-message--field-prefix "Subject"))
           (before (buffer-chars-modified-tick))
           (emacsvox-replace--value-depth (1+ (minibuffer-depth)))
           (emacsvox-message--field-source (current-buffer))
           (result (atomic-change-group
                     (prog1 (apply original args)
                       (unless (= before (buffer-chars-modified-tick))
                         (emacsvox-message--finish-field "Subject" prefix))))))
      (unless (= before (buffer-chars-modified-tick))
        (when-let* ((subject (car (emacsvox-message--compose-fields '("Subject")))))
          (emacsvox-message--present
           (concat "Subject " subject)
           '(:role field :field-kind subject :mail-action-kind modify
             :events (operation-completed))
           'modified-object)))
      result)))

(advice-add 'message-change-subject :around #'emacsvox-message--change-subject)

(defun emacsvox-message--reduce-recipients (original &rest args)
  "Keep a folded To field intact when ORIGINAL moves copy addresses with ARGS."
  (if (not (ems-interactive-p 'message-reduce-to-to-cc))
      (apply original args)
    (let* ((emacsvox-message--field-source (current-buffer))
           (prefix (emacsvox-message--field-prefix "To"))
           (cc (message-field-value "Cc"))
           (before (buffer-chars-modified-tick)))
      (prog1
          (atomic-change-group
            (prog1 (apply original args)
              (unless (= before (buffer-chars-modified-tick))
                (emacsvox-message--finish-field "To" prefix))))
        (unless (= before (buffer-chars-modified-tick))
          (emacsvox-message--present
           (if cc "To now contains the C C addresses" "To now contains the B C C addresses")
           '(:role field :field-kind to :mail-action-kind modify :events (operation-completed))
           'modified-object))))))

(advice-add 'message-reduce-to-to-cc :around #'emacsvox-message--reduce-recipients)

(defconst emacsvox-message--header-commands
  '((message-to-list-only "To" "Cc")
    (message-insert-to "To")
    (message-insert-newsgroups "Newsgroups")
    (message-insert-expires "Expires")
    (message-insert-wide-reply "To" "Cc")
    (message-widen-reply "To" "Cc")
    (message-generate-unsubscribed-mail-followup-to "Mail-Followup-To")
    (message-insert-disposition-notification-to "Disposition-Notification-To")
    (message-insert-importance-high "Importance")
    (message-insert-importance-low "Importance")
    (message-insert-or-toggle-importance "Importance")))

(defun emacsvox-message--header-changes (fields before)
  "Read the values of FIELDS that changed from BEFORE."
  (let ((changed
         (cl-loop for field in fields for old in before
                  for value in (emacsvox-message--compose-fields fields)
                  unless (equal value old)
                  collect (concat (if (equal field "Cc") "C C" field)
                                  (if value (concat " " value) " cleared")))))
    (when changed
      (emacsvox-message--present
       (string-join changed ". ")
       '(:role message-part :message-part-kind header :mail-action-kind modify
         :events (operation-completed))
       'modified-object))))

(defun emacsvox-message--headers-only (original args)
  "Run ORIGINAL with ARGS on the headers and keep the field separator."
  (let ((before (buffer-chars-modified-tick)) destination)
    (prog1
        (save-excursion
          (save-restriction
            (widen)
            (goto-char (point-min))
            (re-search-forward (concat "^" (regexp-quote mail-header-separator) "$"))
            (narrow-to-region (point-min) (point))
            (prog1 (apply original args)
              (unless (= before (buffer-chars-modified-tick))
                (setq destination (point))))))
      ;; A skipped insertion must not move point to the separator.
      (when destination (goto-char destination)))))

(defun emacsvox-message--edit-headers (original &rest args)
  "Protect header copies and report changes made by ORIGINAL with ARGS."
  (let* ((command ems--interactive-fn-name)
         (fields (cdr (assq command emacsvox-message--header-commands))))
    (if (not (and fields (ems-interactive-p command)))
        (apply original args)
      (let* ((before (emacsvox-message--compose-fields fields))
             (emacsvox-message--field-source
              (if (memq command '(message-insert-to message-insert-newsgroups
                                  message-insert-wide-reply message-widen-reply))
                  message-reply-buffer
                (current-buffer))))
        (prog1
            (atomic-change-group
              (pcase command
                ;; A forwarded note can also have To and Cc lines.  Exclude
                ;; them from both list selection and address removal.
                ('message-to-list-only
                 (save-excursion (emacsvox-message--headers-only original args)))
                ((or 'message-insert-to 'message-insert-newsgroups 'message-insert-wide-reply)
                 (emacsvox-message--headers-only original args))
                (_ (apply original args))))
          (emacsvox-message--header-changes fields before))))))

(dolist (entry emacsvox-message--header-commands)
  (advice-add (car entry) :around #'emacsvox-message--edit-headers))

(defun emacsvox-message--archive (original &rest args)
  "Report the archive header set by ORIGINAL with ARGS and protect the note."
  (if (not (ems-interactive-p 'message-add-archive-header))
      (apply original args)
    (let* ((field (car (split-string message-archive-header ":")))
           (before (car (emacsvox-message--compose-fields (list field))))
           (size (- (point-max) (save-excursion (message-goto-body))))
           (prompt current-prefix-arg)
           (emacsvox-replace--value-depth (and prompt (1+ (minibuffer-depth))))
           note)
      (prog1
          ;; Message saves the prompt answer as the default for future
          ;; drafts.  Only keep a successful, unmarked answer there.
          (let ((message-archive-note message-archive-note))
            (prog1 (atomic-change-group (apply original args))
              (setq note message-archive-note)))
        (when (and prompt (not (emacsvox-aural--private-printed-value-p note t)))
          (setq message-archive-note note))
        (let ((after (car (emacsvox-message--compose-fields (list field))))
              (inserted (> (- (point-max) (save-excursion (message-goto-body))) size)))
          (when (or inserted (not (equal before after)))
            (emacsvox-message--present
             (string-join (delq nil (list (and inserted "Inserted archive note")
                                          (and after (concat field " " after))))
                          ". ")
             '(:role message-part :message-part-kind header :mail-action-kind modify
               :events (operation-completed))
             'modified-object)))))))

(advice-add 'message-add-archive-header :around #'emacsvox-message--archive)

(declare-function emacsvox-speak--destination "emacsvox-speak-status")
(defvar emacsvox--batch-save-observer)

(defun emacsvox-message--rename (original &rest args)
  "Keep recipient and input marks on the name set by ORIGINAL with ARGS."
  (if (not (ems-interactive-p 'message-rename-buffer))
      (apply original args)
    (let ((emacsvox-message--field-source (current-buffer))
          (emacsvox-replace--value-depth (1+ (minibuffer-depth)))
          (before (buffer-name)))
      (prog1 (apply original args)
        (unless (equal before (buffer-name))
          (emacsvox-speak-mode-line))))))

(defun emacsvox-message--postpone (original &rest args)
  "Report where ORIGINAL with ARGS left the user after saving the draft."
  (if (not (ems-interactive-p 'message-dont-send))
      (apply original args)
    (let* ((draft (current-buffer))
           saved
           (emacsvox--batch-save-observer
            (lambda () (when (eq draft (current-buffer)) (setq saved t)))))
      (prog1 (apply original args)
        (cond
         (saved (emacsvox-speak--destination 'save-object))
         ((not (eq draft (window-buffer))) (emacsvox-speak--destination 'select-object)))))))

(defun emacsvox-message--close (original &rest args)
  "Report the destination only if ORIGINAL with ARGS closes the draft."
  (if (not (ems-interactive-p 'message-kill-buffer))
      (apply original args)
    (let* ((draft (current-buffer))
           (file buffer-file-name)
           (queries kill-buffer-query-functions)
           ;; Message clears the file name before asking the buffer's
           ;; queries, then runs its cleanup even when they refuse.
           (kill-buffer-query-functions
            (when queries
              (list (lambda ()
                      (let ((kill-buffer-query-functions queries))
                        (or (run-hook-with-args-until-failure 'kill-buffer-query-functions)
                            (when (eq draft (current-buffer))
                              (throw 'emacsvox-message-keep-draft nil)))))))))
      (unwind-protect
          (prog1 (catch 'emacsvox-message-keep-draft (apply original args))
            (unless (buffer-live-p draft)
              (emacsvox-speak--destination 'close-object 'all)))
        (when (and file (buffer-live-p draft))
          (with-current-buffer draft
            (unless buffer-file-name (setq buffer-file-name file))))))))

(advice-add 'message-rename-buffer :around #'emacsvox-message--rename)
(advice-add 'message-dont-send :around #'emacsvox-message--postpone)
(advice-add 'message-kill-buffer :around #'emacsvox-message--close)

(defun emacsvox-message--attachment-count ()
  "Count attachments in the draft without expanding MML or reading files."
  (save-excursion
    (save-restriction
      (widen)
      (message-goto-body)
      (with-syntax-table mml-syntax-table
        (let ((count 0))
          (while (re-search-forward "^<#\\(?:part\\|external\\)[ \t\n]" nil t)
            ;; Skip incomplete tags while the user is composing a message.
            (when-let* ((tag (save-excursion
                               (goto-char (match-beginning 0))
                               (ignore-errors
                                 (and (scan-sexps (point) 1) (mml-read-tag))))))
              (let ((disposition (alist-get 'disposition (cdr tag))))
                (when (if disposition
                          (equal (downcase disposition) "attachment")
                        (or (assq 'filename tag) (assq 'buffer tag)))
                  (cl-incf count)))))
          count)))))

(defun emacsvox-message--field (kind text &optional empty)
  "Mark TEXT as a compose field of KIND, optionally EMPTY."
  (propertize text emacsvox-aural-facts-property
              (append (list :role 'field :field-kind kind)
                      (when empty '(:states (empty))))))

(defun emacsvox-message-speak-compose-status ()
  "Speak sender, recipients, subject, attachments, and point location."
  (interactive)
  (pcase-let* ((`(,from ,to ,cc ,bcc ,groups ,subject)
                (emacsvox-message--compose-fields
                 '("From" "To" "Cc" "Bcc" "Newsgroups" "Subject")))
              (blind-copy (not (string-empty-p (or bcc ""))))
              (news (not (string-empty-p (or groups ""))))
              (attachments (emacsvox-message--attachment-count))
              (parts
               (list
                "Compose message"
                (if (string-empty-p (or from ""))
                    (emacsvox-message--field 'from "From address unspecified" t)
                  (emacsvox-message--field 'from (format "From %s" from)))
                (cond
                 ((not (string-empty-p (or to "")))
                  (emacsvox-message--field 'to (format "To %s" to)))
                 ((not (or blind-copy news))
                  (emacsvox-message--field 'to "No primary recipients" t)))
                (when news
                  (emacsvox-message--field 'newsgroups (format "Newsgroups %s" groups)))
                (if (string-empty-p (or subject ""))
                    (emacsvox-message--field 'subject "No subject" t)
                  (emacsvox-message--field 'subject (format "Subject %s" subject)))
                (unless (string-empty-p (or cc ""))
                  (emacsvox-message--field 'cc (format "C C %s" cc)))
                ;; The summary can be replayed.  Keep blind copies anonymous.
                (when blind-copy
                  (emacsvox-message--field 'bcc "B C C present"))
                (if (zerop attachments)
                    (emacsvox-message--field 'attachments "No attachments" t)
                  (emacsvox-message--field
                   'attachments
                   (format "%d %s" attachments
                           (if (= attachments 1) "attachment" "attachments"))))
                (if (message-point-in-header-p)
                    "Point is in the headers"
                  "Point is in the message body"))))
    (emacsvox-aural-submit
     (string-join (delq nil parts) ". ")
     :module 'message :occasion 'inspection
     :facts (append '(:role message)
                    (when (> attachments 0) '(:states (has-attachments)))))))

(define-key
 message-mode-map (kbd "C-c C-f C-p")
 #'emacsvox-message-speak-compose-status)

(defun emacsvox-message--mark-attribute (value start end)
  "Restore VALUE's markings in the new MML attribute at START through END."
  (let ((case-fold-search nil))
    (save-excursion
      (goto-char start)
      (cond
       ((emacsvox-aural--private-printed-value-p value t t)
        (put-text-property start end 'emacsvox-aural--password-source 'concealed-text))
       ((and (stringp value) (search-forward value end t))
        (let ((from (- (point) (length value))))
          (emacsvox--restore-inserted-masks from (emacsvox-aural--mask-passwords value))
          (emacsvox--restore-inserted-voices from (point) value)))
       ;; Quoting can change the spelling of a filename.
       ((emacsvox-aural--private-printed-value-p value)
        (put-text-property start end 'emacsvox-aural--password-source 'hidden))))))

(defun emacsvox-message--protect-attributes (fields start end)
  "Restore marked FIELDS in the inserted MML tag between START and END.
Skip each quoted value as a unit so it cannot masquerade as another key."
  (save-excursion
    (save-match-data
      (with-syntax-table mml-syntax-table
        (with-silent-modifications
          (goto-char start)
          (while (and fields (re-search-forward " \\([a-z]+\\)=" end t))
            (let ((key (match-string-no-properties 1))
                  (value (point)))
              (goto-char (min end (or (ignore-errors (scan-sexps value 1)) end)))
              (when-let* ((item (assoc key fields)))
                (emacsvox-message--mark-attribute (cdr item) value (point))
                (setq fields (delq item fields)))))
          ;; If a tag did not parse, protect only the new insertion.
          (when-let* ((unmatched (mapcar #'cdr fields))
                      ((emacsvox-aural--private-printed-value-p unmatched)))
            (put-text-property start end 'emacsvox-aural--password-source
                               (emacsvox-aural--printed-mask unmatched))))))))

(defun emacsvox-message--attachment-label (name from-buffer)
  "Return NAME or its basename, preserving marks on the spoken part."
  (if (bufferp name)
      (emacsvox-aural--spoken-buffer-name name)
    (let* ((short (if from-buffer name (file-name-nondirectory name)))
           (suffix (substring name (- (length name) (length short)))))
      (emacsvox-aural--describe-passwords suffix t))))

(defun emacsvox-message--attach (original arguments from-buffer)
  "Call ORIGINAL with ARGUMENTS and confirm a file or, for FROM-BUFFER, a buffer."
  (if (not (derived-mode-p 'message-mode))
      (apply original arguments)
    (let* ((fields (if from-buffer
                       '("buffer" "type" "description" "disposition" "filename")
                     '("filename" "type" "description" "disposition")))
           (attributes (cl-loop for key in fields for value in arguments
                                when (and (stringp value)
                                          (or (emacsvox-aural--private-printed-value-p value)
                                              (text-property-not-all
                                               0 (length value) 'personality nil value)))
                                collect (cons key value)))
           (name (car arguments))
           (hidden (emacsvox-aural--private-printed-value-p name))
           (label (emacsvox-message--attachment-label name from-buffer))
           (origin (point))
           (size (buffer-size))
           (outer (bound-and-true-p emacsvox--message-presenter))
           notice result)
      ;; The offscreen notice uses a basename without text properties.
      ;; Preserve the original marks when announcing that location.
      (let ((inhibit-message (or hidden inhibit-message))
            (message-log-max (unless hidden message-log-max))
            (emacsvox--message-presenter
             (lambda (args value)
               (if (member (car args)
                           '("The file \"%s\" has been attached at the end of the message"
                             "The buffer \"%s\" has been attached at the end of the message"))
                   (setq notice (car args))
                 (and outer (funcall outer args value))))))
        ;; Otherwise MML may print properties as part of a quoted name.
        (setq result
              (apply original
                     (if attributes
                         (mapcar (lambda (arg)
                                   (if (stringp arg) (substring-no-properties arg) arg))
                                 arguments)
                       arguments))))
      (when (and attributes (> (buffer-size) size))
        ;; MML leaves point after the tag or restores it when appending.
        (let ((end (if (= origin (point)) (point-max) (point))))
          (emacsvox-message--protect-attributes
           attributes (- end (- (buffer-size) size)) end)))
      (when (and notice hidden)
        (let ((emacsvox-speak-messages nil)) (message notice label)))
      (let ((inline (equal (downcase (or (nth 3 arguments) "")) "inline")))
        (emacsvox-message--present
         (concat (if inline "Inserted " "Attached ")
                 (when from-buffer "buffer ") label
                 (when inline " inline")
                 (when notice " at the end of the message"))
         (list :role 'message-part
               :message-part-kind (if inline 'mime-part 'attachment)
               :mail-action-kind 'modify :events '(operation-completed))
         'save-object))
      result)))

(defun emacsvox--advice-mml-attach-file-around (original &rest arguments)
  "Confirm a file attachment made by ORIGINAL with ARGUMENTS."
  (emacsvox-message--attach original arguments nil))

(defun emacsvox--advice-mml-attach-buffer-around (original &rest arguments)
  "Confirm a buffer attachment made by ORIGINAL with ARGUMENTS."
  (emacsvox-message--attach original arguments t))

(advice-add 'mml-attach-file :around #'emacsvox--advice-mml-attach-file-around
            '((name . emacsvox)))
(advice-add 'mml-attach-buffer :around #'emacsvox--advice-mml-attach-buffer-around
            '((name . emacsvox)))

(defvar emacsvox-speak--reading-transform-function)

(defun emacsvox-message--field-line-reader (field)
  "Include the name of FIELD when point is on a continuation line."
  (let ((reader (bound-and-true-p emacsvox-speak--reading-transform-function))
        (label
         (and field
              (save-match-data
                (save-excursion
                  (beginning-of-line)
                  (when (and (looking-at-p "[ \t]")
                             (re-search-backward "^[^ \t\n:]+:" nil t))
                    (emacsvox-aural-source-substring (point) (match-end 0))))))))
    (if (not label) reader
      (lambda (text start end unit)
        (concat label " " (if reader (funcall reader text start end unit) text))))))

(defun emacsvox-message--speak-destination (field)
  "Read the destination of a jump to FIELD or another part of the draft."
  (let ((facts
         (append
          (if field
              (list :role 'field :field-kind field)
            (list :role 'message-part
                  :message-part-kind (if (message-point-in-header-p) 'header 'body)))
          '(:events (focus-entered) :mail-action-kind select)
          (when (and field (save-excursion
                             (beginning-of-line)
                             (looking-at-p "[^ \t\n:]+:[ \t]*$")))
            '(:states (empty))))))
    (if tts-quiet
        (emacsvox-message--present nil facts 'large-movement 'navigation)
      (let ((emacsvox-speak--reading-transform-function
             (emacsvox-message--field-line-reader field)))
        (emacsvox-aural-call-with-submission
         #'emacsvox-speak--present-physical-line
         :module 'message :occasion 'navigation :facts facts
         :arguments (list nil (list (emacsvox-aural-compatibility-icon
                                     'large-movement))))))))

(pcase-dolist
    (`(,target . ,field)
     '((message-goto-to . to)
       (message-goto-summary . summary)
       (message-goto-subject . subject)
       (message-goto-cc . cc)
       (message-goto-bcc . bcc)
       (message-goto-fcc . fcc)
       (message-goto-keywords . keywords)
       (message-goto-newsgroups . newsgroups)
       (message-goto-followup-to . followup-to)
       (message-goto-reply-to . reply-to)
       (message-goto-distribution . distribution)
       (message-insert-citation-line)
       (message-insert-courtesy-copy)
       (message-goto-from . from)
       (message-goto-mail-followup-to . mail-followup-to)))
  (eval
   `(emacsvox-message--define-advice ,target :after
      (emacsvox-message--speak-destination ',field))))

(defun emacsvox--advice-message-goto-signature-filter-return (result)
  "Describe where the signature command landed and preserve RESULT."
  (when (ems-interactive-p 'message-goto-signature)
    (if result
        (emacsvox-message--speak-destination nil)
      (emacsvox-message--present
       "No signature. End of message"
       '(:role message-part :message-part-kind body :mail-action-kind select
         :events (focus-entered))
       'large-movement 'navigation)))
  result)

(advice-add 'message-goto-signature :filter-return
            #'emacsvox--advice-message-goto-signature-filter-return
            '((name . emacsvox)))

(defun emacsvox-message--echo (text facts occasion &optional icon)
  "Report TEXT with FACTS for OCCASION, keeping ICON on the main speaker."
  (emacsvox-speak--echo-result 'message text facts occasion icon))

(emacsvox-message--define-advice message-goto-body :after
  (emacsvox-message--echo
   "Beginning of message body"
   '(:role message-part :message-part-kind body :mail-action-kind select
     :events (focus-entered))
   'navigation 'large-movement))

(emacsvox-message--define-advice message-goto-eoh :after
  (emacsvox-message--echo
   "End of message headers"
   '(:role message-part :message-part-kind header :mail-action-kind select
     :events (focus-entered))
   'navigation 'large-movement))

(emacsvox-message--define-advice message-widen-and-recenter :after
  (emacsvox-message--speak-destination nil))

(defconst emacsvox-message--format-commands
  '((message-sort-headers task-done "Sorted headers")
    (message-fill-paragraph fill-object "Filled current paragraph")
    (message-fill-yanked-message fill-object "Filled quoted text")
    (message-mark-inserted-region modified-object "Marked inserted text")
    (message-mark-insert-file yank-object "Inserted file with markers")
    (message-elide-region delete-object "Elided selection")))

(defun emacsvox-message--format (original &rest args)
  "Report text changes made by an interactive call to ORIGINAL with ARGS."
  (let ((entry (assq ems--interactive-fn-name emacsvox-message--format-commands)))
    (if entry
        (emacsvox--format-around (car entry) original args (cadr entry) (caddr entry))
      (apply original args))))

(dolist (entry emacsvox-message--format-commands)
  (advice-add (car entry) :around #'emacsvox-message--format))

(emacsvox-message--define-advice message-split-line :after
  (emacsvox--speak-region-result "Inserted a line break" 'edit 'line-created 'open-object))

(defun emacsvox-message--kill (original &rest args)
  "Let the underlying region kill report the range removed by ORIGINAL with ARGS."
  (let ((command ems--interactive-fn-name))
    (if (and (memq command '(message-kill-address message-kill-to-signature))
             (ems-interactive-p command))
        (let ((ems--interactive-fn-name 'kill-region)) (apply original args))
      (apply original args))))

(advice-add 'message-kill-address :around #'emacsvox-message--kill)
(advice-add 'message-kill-to-signature :around #'emacsvox-message--kill)

(defun emacsvox-message--delete-outside (original beg end)
  "Protect headers and text from BEG to END while ORIGINAL trims the body."
  (if (not (ems-interactive-p 'message-delete-not-region))
      (funcall original beg end)
    (let* ((body (save-excursion (save-restriction (widen) (message-goto-body))))
           (boundary (copy-marker body))
           ;; Exclude the citation prefix and newline Message may insert
           ;; on either side of the text to keep.
           (left (copy-marker beg t))
           (right (copy-marker end))
           (start (point)) (original-mark (mark t)) (active mark-active)
           (ring mark-ring) (deactivate deactivate-mark)
           (before (buffer-hash))
           done)
      (unwind-protect
          (prog1
              (atomic-change-group
                ;; A backwards cut can make the next position invalid.
                ;; Check both limits even if Message stops with an error.
                (unwind-protect (funcall original beg end)
                  (cond
                   ((< boundary body)
                    (user-error "Cancelled. This would delete a message header"))
                   ((and (< beg end) (< (- right left) (- end beg)))
                    (user-error "Cancelled. This would delete selected text")))))
            (setq done t)
            (unless (equal before (buffer-hash))
              (emacsvox--speak-region-result
               "Deleted text outside the selection" 'edit 'deletion 'delete-object)))
        (dolist (marker (list left right boundary)) (set-marker marker nil))
        (unless done
          (goto-char start)
          (set-marker (mark-marker) original-mark)
          (setq mark-active active mark-ring ring deactivate-mark deactivate))))))

(advice-add 'message-delete-not-region :around #'emacsvox-message--delete-outside)

(defun emacsvox-message--copy-headers (original &rest args)
  "Keep source markings while ORIGINAL reads headers for a draft with ARGS."
  (let ((emacsvox-message--field-source (current-buffer)))
    (apply original args)))

(dolist (command '(message-cite-original-1 message-reply message-followup
                   message-make-forward-subject))
  (advice-add command :around #'emacsvox-message--copy-headers))

(defun emacsvox-message--protect-attribution (from date start end)
  "Protect an attribution made from FROM and DATE between START and END."
  ;; Extraction can decode names, rearrange them, and change the date.
  ;; Protect the result as a unit and restore voices on matching names.
  (let ((fields (list from date)))
    (when (emacsvox-aural--private-printed-value-p fields t)
      (emacsvox--protect-yanked-range
       start end (emacsvox-aural--printed-mask fields t) t)))
  (when (and (stringp from)
             (text-property-not-all 0 (length from) 'personality nil from))
    (dolist (part (split-string from "[ \t\n<>,\"]+" t))
      (emacsvox--protect-symbol-copies part start end))))

(defun emacsvox-message--formatted-citation (original &rest args)
  "Keep the source markings when ORIGINAL formats a citation with ARGS."
  (let ((from (or (car args) (and message-reply-headers
                                  (mail-header-from message-reply-headers))))
        (date (or (cadr args) (and message-reply-headers
                                   (mail-header-date message-reply-headers))))
        (start (point)))
    (prog1 (apply original args)
      (when (< start (point))
        (emacsvox-message--protect-attribution from date start (point))))))

(advice-add 'message-insert-formatted-citation-line
            :around #'emacsvox-message--formatted-citation)

(defun emacsvox-message--buffer-name (original type &optional to group)
  "Keep TO's speech marks when ORIGINAL creates a name for TYPE and GROUP."
  (let ((name (funcall original type to group)))
    (if (not (and (stringp to) (stringp name)
                  (or (emacsvox-aural--marked-string-p to)
                      (text-property-not-all 0 (length to) 'personality nil to))))
        name
      (save-match-data
        (with-temp-buffer
          (insert name)
          (goto-char (point-min))
          ;; The standard name does not include a recipient.
          (when (search-forward " to " nil t)
            (save-restriction
              (let ((start (point)))
                (narrow-to-region
                 start (if (re-search-forward "\\*\\(?:<[0-9]+>\\)?\\'" nil t)
                           (match-beginning 0) (point-max)))
                (emacsvox-message--protect-attribution to nil start (point-max)))))
          (buffer-string))))))

(advice-add 'message-buffer-name :around #'emacsvox-message--buffer-name)

(defun emacsvox-message--draft-title (name &rest _)
  "Restore speech marks lost when creating a draft with NAME."
  ;; Emacs copies the name without any text properties at buffer
  ;; creation.  Keep only the masks and explicit voices on that copy.
  (let ((title (buffer-name)))
    (when (and (equal name title) (not (eq name title)))
      (pcase-dolist (`(,start ,end ,props) (object-intervals (emacsvox--plain-yank-choice name)))
        (dolist (key '(emacsvox-aural--password-source personality))
          (when-let* ((value (plist-get props key)))
            (put-text-property start end key value title)))))))

(advice-add 'message-pop-to-buffer :after #'emacsvox-message--draft-title)

(defun emacsvox-message--yank (original &rest args)
  "Report a reply quoted by ORIGINAL with ARGS and roll back a failed citation."
  (let ((command ems--interactive-fn-name))
    ;; Both commands go through this function.  With replies above the
    ;; citation, Message temporarily removes the whole draft body.
    (if (not (and (memq command '(message-yank-original message-yank-buffer))
                  (ems-interactive-p command)))
        (apply original args)
      (let ((group (and (eq message-cite-reply-position 'above)
                        (not (eq buffer-undo-list t))
                        (prepare-change-group)))
            (draft (current-buffer))
            (size (buffer-size))
            (start (point))
            (end (mark t))
            (active mark-active)
            done)
        (unwind-protect
            (prog1 (atomic-change-group (apply original args))
              (setq done t)
              ;; The signature stripper leaves an undo boundary while
              ;; the reply is missing.  Skip that intermediate state.
              (when group (undo-amalgamate-change-group group))
              (when (> (buffer-size) size)
                (emacsvox-message--present
                 (if (car args) "Inserted original message" "Inserted quotation")
                 '(:role message-part :message-part-kind body :mail-action-kind modify
                   :events (operation-completed))
                 'yank-object)))
          (when (and (not done) (buffer-live-p draft))
            (with-current-buffer draft
              (goto-char start)
              (set-marker (mark-marker) end)
              (setq mark-active active))))))))

(advice-add 'message--yank-original-internal :around #'emacsvox-message--yank)

(defun emacsvox--advice-message-insert-signature-around (original &rest arguments)
  "Report whether ORIGINAL inserted a signature with ARGUMENTS."
  (if (not (ems-interactive-p 'message-insert-signature))
      (apply original arguments)
    (let ((size (buffer-size)))
      (prog1 (apply original arguments)
        (let ((inserted (> (buffer-size) size)))
          (emacsvox-message--echo
           (if inserted "Signature inserted" "No signature inserted")
           (append '(:role message-part :message-part-kind body :mail-action-kind modify)
                   (when inserted '(:events (operation-completed))))
           'state-change))))))

(advice-add 'message-insert-signature :around
            #'emacsvox--advice-message-insert-signature-around
            '((name . emacsvox)))

(emacsvox-message--define-advice message-beginning-of-line :after
  ;; Navigation interrupts the main lane.  Keep the command's existing
  ;; interruption of a separate notification stream as well.
  (when (and (process-live-p tts-notify-process)
             (not (eq tts-notify-process tts-speaker-process)))
    (tts-notify-stop))
  (let ((header (message-point-in-header-p)))
    (emacsvox-message--present
     (cond
      ((bolp) "Beginning of line")
      ((and header message-beginning-of-line)
       (if (memq (char-after (line-beginning-position)) '(?\s ?\t))
           "Beginning of continuation"
         "Beginning of field value"))
      (t "Beginning of screen line"))
     (list :role 'message-part :message-part-kind (if header 'header 'body)
           :mail-action-kind 'select :events '(focus-entered))
     'select-object 'navigation)))

(emacsvox-message--define-advice message-newline-and-reformat :after
  (emacsvox-message--echo
   "newline and reformat"
   '(:role message-part :message-part-kind body :mail-action-kind modify
     :events (operation-completed))
   'state-change 'fill-object))

(defun emacsvox-message--aural-context ()
  "Identify a draft when reading or editing its contents."
  (setq-local emacsvox-aural-module 'message))

(add-hook 'message-mode-hook #'emacsvox-message--aural-context)
(add-hook 'message-mode-hook
          #'emacsvox-pronounce-refresh-pronunciations)

(provide  'emacsvox-message)

;;; emacsvox-message.el ends here

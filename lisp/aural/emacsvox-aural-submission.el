;;; emacsvox-aural-submission.el --- Aural presentation transactions -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Emacsvox contributors
;; Maintainer: Emacsvox contributors
;; Keywords: accessibility, multimedia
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

;; Combine semantic content and explicitly ordered compatibility actions at
;; one frozen source boundary.  Legacy entry points remain independent
;; adapters until their callers migrate to this service.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'emacsvox-aural-concrete)
(require 'emacsvox-aural-history)
(require 'emacsvox-aural-planner)
(require 'emacsvox-aural-source)

(declare-function tts-speak "tts-speak" (text))
(declare-function tts--delete-invisible-text "tts-speak" ())
(declare-function tts-notify-apply "tts-speak" (func text))
(declare-function emacsvox-log-notification "emacsvox-speak" (text))
(autoload 'emacsvox-aural-present "emacsvox-aural-transport")

(declare-function emacsvox-aural-present-legacy-icon
                  "emacsvox-aural-transport" (icon &optional context))
(defvar tts-quiet)
(defvar tts-stop-immediately)
(defvar tts-speaker-process)
(defvar emacsvox-last-message)

(define-error
  'emacsvox-aural-submission-error
  "Cannot submit an Emacsvox aural presentation transaction")

(cl-defstruct
    (emacsvox-aural-compatibility-action
     (:constructor emacsvox-aural--make-compatibility-action))
  "One ordered compatibility action within a native submission."
  phase kind value)

(cl-defstruct
    (emacsvox-aural-submission
     (:constructor emacsvox-aural--make-submission))
  "One frozen native aural presentation transaction."
  id lane interruption-policy delivery-policy replacement-key
  facts context content
  compatibility-actions prepared-content plans)

(defvar emacsvox-aural--submission-sequence 0
  "Sequence used to identify native aural submissions.")

(defvar emacsvox-aural--current-submission-id nil
  "Native submission ID dynamically owning the current speech dispatch.")

(defvar emacsvox-aural--source-passage nil
  "Source string whose object boundaries the planner should infer.
Match the string itself so nested submissions keep their own identity.")

(defcustom emacsvox-aural-diagnostic-log-file nil
  "File receiving opt-in aural submission diagnostics.

When non-nil, Emacsvox appends one Lisp plist per line with command,
submission, dispatch-send, mixer-source observation, and terminal timing.
The log masks words marked as secret.  Other speech text can include
private information.  Dispatch records include submission and Omnivox
dispatch IDs when available.  Logging is off by default.  Emacsvox
restricts file permissions to the owner before writing."
  :type '(choice (const :tag "Disabled" nil) file)
  :group 'emacsvox-aural)

(defcustom emacsvox-aural-diagnostic-log-max-bytes (* 16 1024 1024)
  "Soft size limit for one aural diagnostic log file.

Before appending a record that would cross this limit, Emacsvox renames the
current log to a session-tagged archive.  A single oversized record remains
intact and may exceed the limit.  Set this to nil to disable rotation."
  :type '(choice (const :tag "Do not rotate" nil) integer)
  :group 'emacsvox-aural)

(defcustom emacsvox-aural-diagnostic-log-retained-files 4
  "Number of rotated aural diagnostic log files to retain.

The active log is additional to this number."
  :type 'integer
  :group 'emacsvox-aural)

(defvar emacsvox-aural--diagnostic-session-id
  (format
   "%s-%d"
   (format-time-string "%Y%m%dT%H%M%SZ" nil t)
   (emacs-pid))
  "Stable identifier for this Emacs diagnostic logging session.")

(defvar emacsvox-aural--diagnostic-rotation-sequence 0
  "Sequence making diagnostic archive names unique within this Emacs.")

(defvar-local emacsvox-aural-command-start-time nil
  "Floating-point time when a diagnosed interactive command started.")

(defvar emacsvox-aural-last-diagnostic-log-error nil
  "Most recent error encountered while writing aural diagnostics.")

(defvar emacsvox-aural--diagnostic-log-toggle-file nil
  "Diagnostic log file most recently used by the interactive toggle.")

(defun emacsvox-aural--default-diagnostic-log-file ()
  "Return the default file used by the diagnostic logging toggle."
  (expand-file-name "~/.emacsvox-aural-diagnostics.log"))

(defun emacsvox-aural-toggle-diagnostic-logging (&optional choose-file)
  "Toggle sensitive aural diagnostic logging for this Emacs session.

When enabling logging, reuse the last configured file or default to
~/.emacsvox-aural-diagnostics.log.  With prefix argument CHOOSE-FILE, prompt
for the log file.  The log masks marked secrets but can include private text."
  (interactive "P")
  (if emacsvox-aural-diagnostic-log-file
      (let ((file (expand-file-name emacsvox-aural-diagnostic-log-file)))
        (setq emacsvox-aural--diagnostic-log-toggle-file file
              emacsvox-aural-diagnostic-log-file nil)
        (message "Aural diagnostic logging disabled; log: %s" file))
    (let* ((default
            (or emacsvox-aural--diagnostic-log-toggle-file
                (emacsvox-aural--default-diagnostic-log-file)))
           (file
            (expand-file-name
             (if choose-file
                 (read-file-name
                  "Aural diagnostic log file: "
                  (file-name-directory default) default)
               default))))
      (setq emacsvox-aural--diagnostic-log-toggle-file file
            emacsvox-aural-diagnostic-log-file file
            emacsvox-aural-last-diagnostic-log-error nil)
      (emacsvox-aural-diagnostic-log-event 'diagnostics-enabled)
      (when emacsvox-aural-last-diagnostic-log-error
        (setq emacsvox-aural-diagnostic-log-file nil)
        (user-error
         "Could not enable aural diagnostic logging: %s"
         (error-message-string emacsvox-aural-last-diagnostic-log-error)))
      (message
       "Aural diagnostic logging enabled. Saving unmarked speech text to %s"
       file))))

(defun emacsvox-aural--diagnostic-elapsed-ms (start &optional end)
  "Return milliseconds elapsed from numeric START through END."
  (when (numberp start)
    (* 1000.0 (- (or end (float-time)) start))))

(defun emacsvox-aural--secure-diagnostic-log-file (file)
  "Ensure diagnostic log FILE exists and is readable only by its owner."
  (unless (file-exists-p file)
    (let ((previous-modes (default-file-modes)))
      (unwind-protect
          (progn
            (set-default-file-modes #o600)
            (write-region "" nil file 'append 'silent))
        (set-default-file-modes previous-modes))))
  (set-file-modes file #o600))

(defun emacsvox-aural--diagnostic-readable-command (command)
  "Identify COMMAND without logging recorded keys or a closure's environment."
  (cond
   ((symbolp command) command)
   ((subrp command) (subr-name command))
   ((or (stringp command) (vectorp command)) "keyboard macro")
   (t "anonymous command")))

(defun emacsvox-aural--diagnostic-fields (fields)
  "Return a readable copy of diagnostic FIELDS."
  (let ((result (copy-sequence fields)))
    (when (equal (plist-get result :buffer) (buffer-name))
      (setq result (plist-put result :buffer (emacsvox-aural--feedback-buffer-name))))
    (when (plist-member result :command)
      (setq result
            (plist-put
             result :command
             (emacsvox-aural--diagnostic-readable-command
              (plist-get result :command)))))
    result))

(defun emacsvox-aural--diagnostic-archive-files (file)
  "Return session-tagged archives belonging to diagnostic log FILE."
  (let* ((directory (file-name-directory file))
         (prefix
          (concat (file-name-nondirectory file) ".archive-")))
    (directory-files
     directory t
     (concat "\\`" (regexp-quote prefix) ".+\\'")
     t)))

(defun emacsvox-aural--prune-diagnostic-archives (file)
  "Remove excess session-tagged archives belonging to FILE."
  (let* ((retained
          (if (and
               (integerp emacsvox-aural-diagnostic-log-retained-files)
               (> emacsvox-aural-diagnostic-log-retained-files 0))
              emacsvox-aural-diagnostic-log-retained-files
            0))
         (archives
          (sort
           (emacsvox-aural--diagnostic-archive-files file)
           (lambda (first second)
             (time-less-p
              (file-attribute-modification-time (file-attributes second))
              (file-attribute-modification-time
               (file-attributes first)))))))
    (dolist (archive (nthcdr retained archives))
      (condition-case nil
          (delete-file archive)
        (file-missing nil)))))

(defun emacsvox-aural--rotate-diagnostic-log-if-needed
    (file incoming-bytes)
  "Rotate FILE before appending INCOMING-BYTES when it would cross its limit.

Return non-nil when this call rotated the active file."
  (when
      (and
       (integerp emacsvox-aural-diagnostic-log-max-bytes)
       (> emacsvox-aural-diagnostic-log-max-bytes 0)
       (file-exists-p file)
       (when-let* ((attributes (file-attributes file)))
         (let ((size (file-attribute-size attributes)))
           (and
            (> size 0)
            (> (+ size incoming-bytes)
               emacsvox-aural-diagnostic-log-max-bytes)))))
    (let ((archive
           (format
            "%s.archive-%s-%06d"
            file emacsvox-aural--diagnostic-session-id
            (cl-incf emacsvox-aural--diagnostic-rotation-sequence))))
      (condition-case nil
          (progn
            (rename-file file archive nil)
            (set-file-modes archive #o600)
            t)
        ;; Another Emacs may have rotated the shared path after our size check.
        (file-missing nil)))))

(defun emacsvox-aural-diagnostic-log-event (event &rest fields)
  "Append opt-in diagnostic EVENT and FIELDS to the configured log.

Logging never prevents presentation; a write failure is retained in
`emacsvox-aural-last-diagnostic-log-error'."
  (when emacsvox-aural-diagnostic-log-file
    (condition-case error-data
        (let* ((now (current-time))
               (file (expand-file-name emacsvox-aural-diagnostic-log-file))
               (directory (file-name-directory file))
               (record
                (append
                 (list
                  :time (float-time now)
                  :utc (format-time-string
                        "%Y-%m-%dT%H:%M:%S.%3NZ" now t)
                  :session-id emacsvox-aural--diagnostic-session-id
                  :emacs-pid (emacs-pid)
                  :event event)
                 (emacsvox-aural--diagnostic-fields fields)))
               (coding-system-for-write 'utf-8-unix)
               ;; Concurrent diagnostic appends must not ask about another
               ;; Emacs's editing lock.  Leave normal buffer locking intact.
               (create-lockfiles nil))
          (when directory (make-directory directory t))
          (emacsvox-aural--secure-diagnostic-log-file file)
          (with-temp-buffer
            (let ((print-circle t)
                  (print-escape-newlines t)
                  (print-length nil)
                  (print-level nil))
              (prin1 record (current-buffer)))
            (insert "\n")
            (let* ((encoded
                    (encode-coding-string
                     (buffer-string) coding-system-for-write t))
                   (rotated
                    (emacsvox-aural--rotate-diagnostic-log-if-needed
                     file (string-bytes encoded))))
              (when rotated
                (emacsvox-aural--secure-diagnostic-log-file file))
              (write-region
               (point-min) (point-max) file 'append 'silent)
              (when rotated
                (emacsvox-aural--prune-diagnostic-archives file))))
          (emacsvox-aural--secure-diagnostic-log-file file)
          (setq emacsvox-aural-last-diagnostic-log-error nil)
          record)
      (error
       (setq emacsvox-aural-last-diagnostic-log-error error-data)
       nil))))

(defun emacsvox-aural--submission-error (format-string &rest arguments)
  "Signal a submission error described by FORMAT-STRING and ARGUMENTS."
  (signal
   'emacsvox-aural-submission-error
   (list (apply #'format format-string arguments))))

(defun emacsvox-aural-compatibility-icon (icon &optional phase)
  "Return a compatibility action presenting legacy ICON during PHASE.

PHASE is `before' by default and may alternatively be `after'."
  (unless (symbolp icon)
    (emacsvox-aural--submission-error
     "Compatibility icon must be a symbol: %S" icon))
  (let ((phase (or phase 'before)))
    (unless (memq phase '(before after))
      (emacsvox-aural--submission-error
       "Compatibility action phase must be before or after: %S" phase))
    (emacsvox-aural--make-compatibility-action
     :phase phase :kind 'legacy-icon :value icon)))

(defun emacsvox-aural--normalized-compatibility-actions (actions)
  "Return validated private copies of compatibility ACTIONS."
  (mapcar
   (lambda (action)
     (unless (emacsvox-aural-compatibility-action-p action)
       (emacsvox-aural--submission-error
        "Invalid compatibility action: %S" action))
     (unless
         (memq
          (emacsvox-aural-compatibility-action-phase action)
          '(before after))
       (emacsvox-aural--submission-error
        "Compatibility action phase must be before or after: %S"
        (emacsvox-aural-compatibility-action-phase action)))
     (unless
         (eq
          (emacsvox-aural-compatibility-action-kind action)
          'legacy-icon)
       (emacsvox-aural--submission-error
        "Unsupported compatibility action kind: %S"
        (emacsvox-aural-compatibility-action-kind action)))
     (unless
         (symbolp
          (emacsvox-aural-compatibility-action-value action))
       (emacsvox-aural--submission-error
        "Compatibility icon must be a symbol: %S"
        (emacsvox-aural-compatibility-action-value action)))
     (copy-emacsvox-aural-compatibility-action action))
   actions))

(defun emacsvox-aural--submission-facts-with-compatibility
    (facts actions)
  "Return FACTS enriched by known semantics from compatibility ACTIONS."
  (let* ((facts (copy-tree facts))
         (events
          (append
           (when-let* ((event (plist-get facts :event))) (list event))
           (copy-sequence (plist-get facts :events)))))
    (dolist (action actions)
      (when-let* ((semantic
                   (plist-get
                    (emacsvox-aural-legacy-icon-input
                     (emacsvox-aural-compatibility-action-value action))
                    :semantic)))
        (setq events (append events (list semantic)))))
    (if events
        (plist-put facts :events (delete-dups events))
      facts)))

(defun emacsvox-aural--source-compatibility-actions (actions)
  "Return data-only source records for compatibility ACTIONS."
  (mapcar
   (lambda (action)
     (list
      :phase (emacsvox-aural-compatibility-action-phase action)
      :kind (emacsvox-aural-compatibility-action-kind action)
      :value (emacsvox-aural-compatibility-action-value action)))
   actions))

(defun emacsvox-aural--submission-plans-in (prepared)
  "Return consecutive concrete plans carried by PREPARED text."
  (let ((position 0)
        plans)
    (while (< position (length prepared))
      (let ((plan (emacsvox-aural-concrete-plan-at position prepared)))
        (unless plan
          (emacsvox-aural--submission-error
           "Prepared submission has no concrete plan at %d" position))
        (push plan plans))
      (setq
       position
       (next-single-property-change
        position emacsvox-aural-concrete-plan-property
        prepared (length prepared))))
    (nreverse plans)))

(defun emacsvox-aural--call-on-submission-lane (function &rest arguments)
  "Call FUNCTION with ARGUMENTS on the current submission's speech lane."
  (if (eq emacsvox-aural-submission-lane 'notification)
      ;; Preserve the real main owner and the physical-output fallback policy.
      ;; Binding a missing notifier as main lets ordinary speech recovery start
      ;; a replacement whose reference disappears when this call returns.
      (tts-notify-apply (lambda (_) (apply function arguments)) nil)
    (apply function arguments)))

(defun emacsvox-aural--submit-content
    (content compatibility-actions)
  "Submit CONTENT with normalized COMPATIBILITY-ACTIONS."
  (unless (and (stringp content) (> (length content) 0))
    (emacsvox-aural--submission-error
     "Native aural submission content must be a nonempty string: %S"
     content))
  (let* ((passage (eq content emacsvox-aural--source-passage))
         (content (emacsvox-aural-transform-source-text content))
         (id (if (string-empty-p content)
                 (emacsvox-aural--submission-error
                  "Aural source transformation returned empty content")
               (cl-incf emacsvox-aural--submission-sequence)))
         (actions
          (emacsvox-aural--normalized-compatibility-actions
           compatibility-actions))
         (facts
          (emacsvox-aural--submission-facts-with-compatibility
           emacsvox-aural-submission-facts actions))
         (context (copy-tree emacsvox-aural-submission-context))
         (source (copy-sequence content))
         (object-id (list 'submission id)))
    ;; A passage may contain several objects, such as Org headings and
    ;; their bodies.  Keep the usual single object for other native callers.
    (unless (or passage
                (text-property-not-all
                 0 (length source) emacsvox-aural-object-property nil source))
      (add-text-properties
       0 (length source)
       (list emacsvox-aural-object-property object-id)
       source))
    (let* ((prepared
            (emacsvox-aural-prepare-text
             source facts context
             (emacsvox-aural--source-compatibility-actions actions)))
           (plans (emacsvox-aural--submission-plans-in prepared))
           (submission
            (emacsvox-aural--make-submission
             :id id
             :lane emacsvox-aural-submission-lane
             :interruption-policy
             emacsvox-aural-submission-interruption-policy
             :delivery-policy emacsvox-aural-submission-delivery-policy
             :replacement-key emacsvox-aural-submission-replacement-key
             :facts (copy-tree facts)
             :context (copy-tree context)
             :content (copy-sequence content)
             :compatibility-actions
             (mapcar #'copy-emacsvox-aural-compatibility-action actions)
             :prepared-content prepared
             :plans plans)))
      (dolist (plan plans)
        (setf
         (emacsvox-aural-concrete-plan-context plan)
         (plist-put
          (emacsvox-aural-concrete-plan-context plan)
          :presentation-transaction-id id)))
      (let* ((presented-plans nil)
             (emacsvox-aural--presented-plan-collector
              (lambda (presented-plan)
                (push presented-plan presented-plans))))
        (let ((emacsvox-aural--current-submission-id id))
          (emacsvox-aural--call-on-submission-lane
           #'emacsvox-aural-call-with-presentation-transaction
           id #'tts-speak prepared))
        (when presented-plans
          (setf
           (emacsvox-aural-submission-plans submission)
           (nreverse presented-plans))))
      submission)))

(defun emacsvox-aural--submit-actions (compatibility-actions)
  "Submit frozen semantic facts and COMPATIBILITY-ACTIONS without content."
  (let* ((id (cl-incf emacsvox-aural--submission-sequence))
         (actions
          (emacsvox-aural--normalized-compatibility-actions
           compatibility-actions))
         (facts
          (emacsvox-aural--submission-facts-with-compatibility
           emacsvox-aural-submission-facts actions))
         (context (copy-tree emacsvox-aural-submission-context))
         (plan-context
          (plist-put
           (copy-tree context)
           :presentation-transaction-id id))
         (presented-plans nil)
         (emacsvox-aural--presented-plan-collector
          (lambda (presented-plan)
            (push presented-plan presented-plans)))
         (plan
          (let ((emacsvox-aural--current-submission-id id))
            (emacsvox-aural--call-on-submission-lane
             #'emacsvox-aural-call-with-presentation-transaction
             id #'emacsvox-aural-present facts plan-context
             (emacsvox-aural--source-compatibility-actions actions)))))
    (emacsvox-aural--make-submission
     :id id
     :lane emacsvox-aural-submission-lane
     :interruption-policy emacsvox-aural-submission-interruption-policy
     :delivery-policy emacsvox-aural-submission-delivery-policy
     :replacement-key emacsvox-aural-submission-replacement-key
     :facts facts
     :context context
     :content nil
     :compatibility-actions
     (mapcar #'copy-emacsvox-aural-compatibility-action actions)
     :prepared-content nil
     :plans (or (nreverse presented-plans) (list plan)))))

(cl-defun emacsvox-aural-submit-actions
    (&key
     facts context module occasion lane delivery-policy replacement-key
     interruption-policy compatibility-actions)
  "Present semantic FACTS as one action-only native transaction.

FACTS describe one user-visible event or object but supply no spoken object
content.  Matching rules may still produce ordered speech, cue, pause, or tone
actions.  Frozen CONTEXT controls policy; MODULE, OCCASION, and LANE are used
when it must be captured.  DELIVERY-POLICY, REPLACEMENT-KEY, and
INTERRUPTION-POLICY control whole-transaction delivery.  COMPATIBILITY-ACTIONS
is an ordered list produced by
`emacsvox-aural-compatibility-icon'.  Before actions precede semantic
before-actions; after actions follow semantic after-actions.  A resolution
with no enabled output does not start the speech server, dispatch, or create a
presentation-history record."
  (when (plist-member facts :content)
    (emacsvox-aural--submission-error
     "Action-only aural facts cannot contain spoken content: %S"
     (plist-get facts :content)))
  (let ((emacsvox-aural-submission-controls-interruption t))
    (emacsvox-aural-call-with-submission
     #'emacsvox-aural--submit-actions
     :facts facts
     :context context
     :module (or module (plist-get context :module))
     :occasion
     (or occasion (plist-get context :occasion) 'notification)
     :lane lane
     :delivery-policy delivery-policy
     :replacement-key replacement-key
     :interruption-policy interruption-policy
     :arguments (list compatibility-actions))))

(defun emacsvox-aural--feedback-copy (text &optional live)
  "Return TEXT fit for replay or logging, keeping visible text properties.
For LIVE reading, retain marked values while omitting concealed text.
Use the same visibility rules as speech before losing the source buffer.
Leave the original input intact for voice and object resolution."
  (when (stringp text)
    (setq text (emacsvox-aural--describe-passwords text live))
    (when (or (text-property-not-all 0 (length text) 'invisible nil text)
              (text-property-not-all
               0 (length text) emacsvox-aural-source-invisible-property nil text))
      (let ((spec buffer-invisibility-spec)
            (aliases char-property-alias-alist)
            (inhibit-read-only t)
            (inhibit-modification-hooks t))
        (with-temp-buffer
          (setq buffer-invisibility-spec spec
                char-property-alias-alist aliases)
          (insert text)
          (tts--delete-invisible-text)
          (setq text (buffer-string))))))
  text)

(defun emacsvox-aural--private-printed-value-p (value &optional princ concealed-only)
  "Return non-nil if printing VALUE would expose protected strings.
With PRINC, ignore string properties that %s omits from its output.
With CONCEALED-ONLY, check only for actual masks on password fields.
Check shared or circular containers once without copying their contents."
  (let ((pending (list value)) seen hidden)
    (while (and pending (not hidden))
      (let ((item (pop pending)))
        (when (or (stringp item) (consp item) (vectorp item) (recordp item)
                  (hash-table-p item) (closurep item))
          (unless seen (setq seen (make-hash-table :test #'eq)))
          (unless (gethash item seen)
            (puthash item t seen)
            (cond
             ((stringp item)
              (setq hidden
                    (if concealed-only
                        (let ((copy (emacsvox-aural--mask-passwords item nil t)))
                          (text-property-not-all
                           0 (length copy) 'emacsvox-aural--masked-password nil copy))
                      (not (equal-including-properties
                            item (emacsvox-aural--feedback-copy item)))))
              ;; %S can print help text or a button's closure as plain text.
              (unless (or hidden princ)
                (let ((pos 0) (end (length item)))
                  (while (< pos end)
                    (when-let* ((props (text-properties-at pos item)))
                      (push props pending))
                    (setq pos (next-property-change pos item end))))))
             ;; An optional Help edit link keeps the real setting even if
             ;; the printed value is abbreviated or masked.
             ((and (not concealed-only) (consp item) (symbolp (car item))
                   (get (car item) 'emacsvox-sensitive)
                   (pcase item (`(,_ ,_ ,(pred bufferp) ,(pred bufferp)) t)))
              (setq hidden t))
             ((consp item) (push (cdr item) pending) (push (car item) pending))
             ((hash-table-p item)
              (maphash (lambda (key val) (push key pending) (push val pending)) item))
             (t (dotimes (i (length item)) (push (aref item i) pending))))))))
    hidden))

(defun emacsvox-aural--printed-mask (value &optional princ)
  "Choose the recording mark for a protected VALUE printed with PRINC.
An actual password can occur inside a form property or button action.
Leave it concealed even when a printer turns the property into text."
  (if (emacsvox-aural--private-printed-value-p value princ t) 'concealed-text 'hidden))

(defun emacsvox-aural--replay-copy (text &optional live)
  "Return visible TEXT without carrying private data in its properties.
For LIVE speech, keep visible marked words with their original voices.
A help string or button action can contain its own protected text."
  (let* ((visible (emacsvox-aural--feedback-copy text live))
         (length (length visible)) (start 0) copy)
    (while (< start length)
      (let ((end (next-property-change start visible length))
            (props (text-properties-at start visible)))
        (while props
          (let ((key (pop props)) (value (pop props)))
            (when (emacsvox-aural--private-printed-value-p value)
              (unless copy (setq copy (copy-sequence visible)))
              (remove-list-of-text-properties start end (list key) copy))))
        (setq start end)))
    (or copy visible)))

(defun emacsvox-aural--feedback-argument (value)
  "Apply visibility rules before a formatter can print VALUE's properties."
  (cond
   ((stringp value) (substring-no-properties (emacsvox-aural--feedback-copy value)))
   ((emacsvox-aural--private-printed-value-p value) "hidden text")
   (t value)))

(defun emacsvox-aural--format-error-text (data)
  "Apply source masks to DATA before the error printer can drop them."
  (let* ((arguments (mapcar #'emacsvox-aural--feedback-argument (cdr data)))
         (text (error-message-string (cons (car data) arguments))))
    (if (string-empty-p text) "Command failed" text)))

(defun emacsvox-aural--feedback-error-text (data &optional hidden)
  "Return safe error text for DATA before displaying, logging or caching it.
Use HIDDEN for errors that might quote unmarked fragments of private
input.  Keep fixed messages such as quit and buffer boundaries."
  (if (and (cdr-safe data) (emacsvox-aural--protected-input-p))
      (or hidden "Error details hidden")
    (emacsvox-aural--format-error-text data)))

(cl-defun emacsvox-aural-submit
    (content
     &key facts context module occasion lane delivery-policy replacement-key
     interruption-policy compatibility-actions)
  "Present CONTENT as one native aural transaction.

FACTS and frozen CONTEXT describe one user-visible object.  MODULE, OCCASION,
and LANE are used when CONTEXT must be captured.  DELIVERY-POLICY,
REPLACEMENT-KEY, and INTERRUPTION-POLICY control whole-transaction delivery.
COMPATIBILITY-ACTIONS is an ordered list produced by
`emacsvox-aural-compatibility-icon'.  Before actions precede semantic
before-actions; after actions follow semantic after-actions.  Semantic rules
are resolved once for the object, while legacy icons resolve only their
cue-specific adapter policy."
  (let* ((command-start emacsvox-aural-command-start-time)
         (submit-observed-at (float-time))
         (plain-content
          (and emacsvox-aural-diagnostic-log-file (stringp content)
               (substring-no-properties (emacsvox-aural--feedback-copy content))))
         submission
         completed)
    (emacsvox-aural-diagnostic-log-event
     'submission-start
     :command this-command
     :buffer (buffer-name)
     :mode major-mode
     :point (point)
     :command-elapsed-ms
     (emacsvox-aural--diagnostic-elapsed-ms
      command-start submit-observed-at)
     :content-characters (and plain-content (length plain-content))
     :content plain-content)
    (let ((work-start (float-time)))
      (unwind-protect
          (progn
            (setq
             submission
             (let ((emacsvox-aural-submission-controls-interruption t))
               (emacsvox-aural-call-with-submission
                #'emacsvox-aural--submit-content
                :facts facts
                :context context
                :module (or module (plist-get context :module))
                :occasion
                (or occasion (plist-get context :occasion) 'continuous)
                :lane lane
                :delivery-policy delivery-policy
                :replacement-key replacement-key
                :interruption-policy interruption-policy
                :arguments (list content compatibility-actions))))
            (setq completed t))
        (let ((finished-at (float-time)))
          (emacsvox-aural-diagnostic-log-event
           'submission-complete
           :command this-command
           :buffer (buffer-name)
           :mode major-mode
           :status (if completed 'completed 'failed)
           :submission-id
           (and submission (emacsvox-aural-submission-id submission))
           :command-elapsed-ms
           (emacsvox-aural--diagnostic-elapsed-ms
            command-start finished-at)
           :submission-elapsed-ms
           (emacsvox-aural--diagnostic-elapsed-ms work-start finished-at))))
      submission)))

(defun emacsvox-aural--submit-button-movement (start end module facts)
  "Read the button at START through END with MODULE and FACTS."
  (let ((label (emacsvox-aural--feedback-copy
                (emacsvox-aural-source-substring start end) t))
        (cues (list (emacsvox-aural-compatibility-icon 'large-movement))))
    (if (string-empty-p label)
        (emacsvox-aural-submit-actions
         :module module :occasion 'navigation :facts facts :compatibility-actions cues)
      ;; The movement cue identifies the button across changes of voice.
      (remove-text-properties 0 (length label) '(auditory-icon nil) label)
      (put-text-property 0 (length label) emacsvox-aural-object-property
                         (list 'button start end) label)
      (emacsvox-aural-submit
       label :module module :occasion 'navigation
       :facts facts :compatibility-actions cues))))

(defun emacsvox-aural--submit-passage (text &optional icon)
  "Read source TEXT with optional ICON as one continuous presentation.
ICON may also be a list of cues to play in order before the text.
Preserve the source objects and voices within that reading."
  ;; A cue attaches to the first run.  Omit a folded prefix before
  ;; binding it so subsequent visibility filtering cannot drop the cue.
  (when icon
    (setq text (emacsvox-aural--feedback-copy text t)
          icon (ensure-list icon)))
  (if (or tts-quiet (string-empty-p text))
      (mapc #'emacsvox-aural-present-legacy-icon icon)
    (let ((emacsvox-aural--source-passage text))
      (emacsvox-aural-submit
       text :module (or emacsvox-aural-module 'core) :occasion 'continuous
       :interruption-policy (if tts-stop-immediately 'lane 'none)
       :compatibility-actions
       (mapcar #'emacsvox-aural-compatibility-icon icon)))))

(cl-defun emacsvox-aural-submit-notification
    (content
     &key facts context module occasion delivery-policy replacement-key
     compatibility-actions dont-log)
  "Submit CONTENT and COMPATIBILITY-ACTIONS atomically on the notification lane.

CONTENT may be nil for an action-only notification.  FACTS, CONTEXT, MODULE,
OCCASION, DELIVERY-POLICY, and REPLACEMENT-KEY have the meanings documented by
`emacsvox-aural-submit'.  Unless DONT-LOG is non-nil, nonempty CONTENT is also
recorded in the notification log."
  (let* ((effective-occasion
          (or occasion (plist-get context :occasion) 'notification))
         (effective-module (or module (plist-get context :module)))
         ;; Freeze the caller before logging can visit another buffer.
         (effective-context
          (copy-tree
           (or
            context
            (emacsvox-aural-capture-context
             effective-module effective-occasion))))
         (arguments
          (list
           :facts facts
           :context effective-context
           :module effective-module
           :occasion effective-occasion
           :lane 'notification
           :delivery-policy delivery-policy
           :replacement-key replacement-key
           :compatibility-actions compatibility-actions)))
    (when (and (stringp content) (not (string-empty-p content)))
      (unless dont-log (emacsvox-log-notification content))
      (setq emacsvox-last-message (emacsvox-aural--replay-copy content)))
    (if (and (stringp content) (not (string-empty-p content)))
        (apply #'emacsvox-aural-submit content arguments)
      (apply #'emacsvox-aural-submit-actions arguments))))

(provide 'emacsvox-aural-submission)

;;; emacsvox-aural-submission.el ends here

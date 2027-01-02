;;; emacsvox-notmuch.el --- Speech-enable NOTMUCH  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2007, 2019, T. V. Raman
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop notmuch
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
;;
;; Speech access for Notmuch Hello, Search, Show and Tree workflows.  The
;; integration presents saved searches, asynchronous completion, semantic
;; result rows and messages, MIME parts, tag and archive outcomes, and message
;; visibility while leaving database and mail operations to Notmuch.
;;
;; Customize `emacsvox-notmuch' for fields, status cues, automatic content
;; limits, and search-completion policy.  See the
;; @ref{Notmuch Mail,,,emacsvox,Emacsvox User Manual} chapter for setup, keys,
;; privacy, inspection, support boundaries, and troubleshooting; the generated
;; emacsvox-notmuch section is the exhaustive command and option reference.
;; Tree navigation describes the selected message and its reply relationship.
;; Message composition is speech-enabled separately by `emacsvox-message'.
;; See https://notmuchmail.org/doc/latest/notmuch-emacs.html for Notmuch itself.

;;; Code:

;;   Required modules:

(require 'cl-lib)
(require 'button)
(require 'emacsvox-preamble)
(require 'emacsvox-aural-submission)
(require 'emacsvox-aural-transport)
(require 'emacsvox-aural-provider-notmuch)
(require 'emacsvox-text-tree)
(require 'subr-x)
(require 'wid-edit)
(require 'emacsvox-widget)

(declare-function notmuch-sanitize "notmuch-lib" (str))
(declare-function notmuch-interactive-region "notmuch-lib" ())
(declare-function notmuch-search-foreach-result "notmuch" (beg end fn))
(declare-function notmuch-search-get-result "notmuch" (&optional pos))
(declare-function notmuch-search-find-thread-id "notmuch" (&optional bare))
(declare-function notmuch-search-result-beginning "notmuch" (&optional pos))
(declare-function emacsvox--protect-yanked-range "emacsvox-input-protection" (start end kind &optional incoming))
(declare-function notmuch-show-strip-re "notmuch-show" (string))
(declare-function notmuch-search-next-thread "notmuch" ())
(declare-function notmuch-search-previous-thread "notmuch" ())
(declare-function notmuch-search-first-thread "notmuch" ())
(declare-function notmuch-search-last-thread "notmuch" ())
(declare-function notmuch-show-clean-address "notmuch-show" (address))
(declare-function notmuch-show-get-message-id "notmuch-show" (&optional bare))
(declare-function notmuch-show-get-message-properties "notmuch-show" ())
(declare-function notmuch-show-get-part-properties "notmuch-show" ())
(declare-function notmuch-show-next-button "notmuch-show" ())
(declare-function notmuch-show-previous-button "notmuch-show" ())
(declare-function notmuch-show-toggle-message "notmuch-show" ())
(declare-function notmuch-show-mapc "notmuch-show" (function))
(declare-function notmuch-show-message-extent "notmuch-show" ())
(declare-function notmuch-show-message-visible-p "notmuch-show" ())
(declare-function notmuch-show-move-to-message-top "notmuch-show" ())
(declare-function emacsvox-speak--destination-text "emacsvox-speak-status" ())
(declare-function notmuch-tree-clean-address "notmuch-tree" (address))
(declare-function notmuch-tree-get-message-properties "notmuch-tree" ())
(declare-function notmuch-tree-outline--message-open-p "notmuch-tree" ())
(declare-function emacsvox-speak--copy-path-masks "emacsvox-speak-status" (target source offset))
(declare-function emacsvox-speak--remember-name "emacsvox-speak-status" (source))
(defvar notmuch-tree-message-buffer)
(defvar notmuch-tree-message-window)
(defvar notmuch-tree-unthreaded)
(defvar notmuch-tree-previous-subject)
(defvar notmuch-tree-outline-mode)
(defvar notmuch-hello-thousands-separator)
(defvar outline--cycle-buffer-state)
(defvar emacsvox-speak-messages)
(defvar emacsvox--message-presenter)
(declare-function outline--cycle-state "outline" ())
(declare-function notmuch-tag-format-tags "notmuch-tag"
                  (tags orig-tags &optional face))
(defvar notmuch-archive-tags)
(defvar notmuch-search-mode-map)
(defvar notmuch-show-mode-map)
(defvar notmuch-show-part-button-default-action)

;;; Semantic module context:

(defun emacsvox-notmuch-enable-aural-context ()
  "Identify the current Notmuch buffer to Aural Presentation."
  (setq-local emacsvox-aural-module 'notmuch))

(dolist
    (hook
     '(notmuch-hello-mode-hook notmuch-search-mode-hook
       notmuch-show-mode-hook notmuch-tree-mode-hook))
  (add-hook hook #'emacsvox-notmuch-enable-aural-context))

;;;  Customization:

(defgroup emacsvox-notmuch nil
  "Speech feedback for the Notmuch mail interface."
  :group 'emacsvox)

(defcustom emacsvox-notmuch-search-result-fields
  '(authors subject date count tags)
  "Ordered fields spoken for the current Notmuch search result.

The built-in fields are `authors', `subject', `date', `count',
and `tags'.  A function may also be used as a field; it receives
the Notmuch result plist and should return the string to speak.
Remove a field to silence it, or reorder the list to change when
it is spoken."
  :type '(repeat
          (choice
           (const :tag "Authors" authors)
           (const :tag "Subject" subject)
           (const :tag "Date" date)
           (const :tag "Matched and total count" count)
           (const :tag "Tags" tags)
           (function :tag "Custom formatter")))
  :group 'emacsvox-notmuch)

(defcustom emacsvox-notmuch-search-completion-style 'adaptive
  "Control successful asynchronous Notmuch search completion feedback.

With `adaptive', a user-owned search that remains selected and untouched
speaks the result at point as soon as it is available, while results are
still arriving.  Completion then sends only the final count to the notification
stream.  If no row was announced early, an untouched focused search speaks
its count and selected result together at completion.
After the user issues another command or leaves the search buffer, search
completion contains only a generic result count on the notification stream.
A user-owned refresh queues its generic count on the primary stream even after
leaving its buffer; navigation can interrupt it without competing speech.
`summary' sends only the generic count, `cue' sends only a task-completion cue,
and `silent' suppresses successful completion feedback.  These styles use the
same refresh stream selection.

Failures remain audible for every style.  Notification feedback contains no
query or message metadata and may be retained in the notifications log.  A
separate notification process is controlled globally by
`tts-notification-device'; when none is available, notification speech falls
back to the primary process."
  :type '(choice
          (const :tag "Adapt to focus and interaction" adaptive)
          (const :tag "Result count only" summary)
          (const :tag "Completion cue only" cue)
          (const :tag "No successful completion feedback" silent))
  :group 'emacsvox-notmuch)

(defcustom emacsvox-notmuch-automatic-field-character-limit 256
  "Maximum characters spoken from one automatic Notmuch field.

This limit applies to mail-controlled fields before automatic navigation,
opening, action, and widget feedback is submitted.  A truncation notice uses
part of the limit.  Set this to nil to disable the per-field character limit;
the total automatic-presentation limits still apply."
  :type '(choice
          (const :tag "No per-field character limit" nil)
          (integer :tag "Characters"))
  :group 'emacsvox-notmuch)

(defcustom emacsvox-notmuch-automatic-field-byte-limit 1024
  "Maximum UTF-8 bytes spoken from one automatic Notmuch field.

This is a preparation bound as well as a speech bound.  A truncation notice
uses part of the limit.  Set this to nil to disable the per-field byte limit;
the total automatic-presentation limits still apply."
  :type '(choice
          (const :tag "No per-field byte limit" nil)
          (integer :tag "UTF-8 bytes"))
  :group 'emacsvox-notmuch)

(defcustom emacsvox-notmuch-automatic-total-character-limit 1000
  "Maximum characters in one automatic Notmuch presentation.

The limit includes the explicit truncation notice.  Set this to nil to disable
the total character limit; the total byte limit still applies."
  :type '(choice
          (const :tag "No total character limit" nil)
          (integer :tag "Characters"))
  :group 'emacsvox-notmuch)

(defcustom emacsvox-notmuch-automatic-total-byte-limit 4096
  "Maximum UTF-8 bytes in one automatic Notmuch presentation.

The limit includes the explicit truncation notice.  Set this to nil to disable
the total byte limit; the total character limit still applies."
  :type '(choice
          (const :tag "No total byte limit" nil)
          (integer :tag "UTF-8 bytes"))
  :group 'emacsvox-notmuch)

(defcustom emacsvox-notmuch-mime-node-limit 4096
  "Maximum cons nodes inspected while scanning a Notmuch MIME body."
  :type 'integer
  :group 'emacsvox-notmuch)

(defcustom emacsvox-notmuch-mime-depth-limit 64
  "Maximum nesting depth inspected while scanning a Notmuch MIME body."
  :type 'integer
  :group 'emacsvox-notmuch)

(defcustom emacsvox-notmuch-search-field-separator ", "
  "String placed between spoken Notmuch search-result fields."
  :type 'string
  :group 'emacsvox-notmuch)

(defcustom emacsvox-notmuch-search-status-icons
  '(("unread" . mail-unread)
    ("replied" . mail-replied)
    ("forwarded" . mail-forwarded)
    ("flagged" . mark-object))
  "Map Notmuch status tags to auditory icons.

Entries are checked in order and every matching non-nil icon is
played.  Tags present in this alist are omitted from the spoken
`tags' field.  Remove an entry to speak that status as an ordinary
tag, or give it a nil icon to keep the status silent.  When the
`mail-message-status-cues' presentation option is enabled, its semantic
rules own unread, replied, forwarded, and flagged cues while these entries
still suppress words."
  :type '(alist
          :key-type (string :tag "Status tag")
          :value-type
          (choice
           (const :tag "No sound" nil)
           (symbol :tag "Auditory icon")))
  :group 'emacsvox-notmuch)

(defcustom emacsvox-notmuch-show-message-fields
  '(from date to cc tags attachments)
  "Ordered fields spoken for the current Notmuch message.

The built-in fields are `from', `subject', `date', `to', `cc',
`tags', and `attachments'.  A function may also be used as a
field; it receives the Notmuch message plist and should return the
string to speak.  Remove a field to silence it, or reorder the
list to change when it is spoken."
  :type '(repeat
          (choice
           (const :tag "Sender" from)
           (const :tag "Subject" subject)
           (const :tag "Date" date)
           (const :tag "To recipients" to)
           (const :tag "Cc recipients" cc)
           (const :tag "Tags" tags)
           (const :tag "Attachment count" attachments)
           (function :tag "Custom formatter")))
  :group 'emacsvox-notmuch)

(defcustom emacsvox-notmuch-show-field-separator ", "
  "String placed between spoken fields for a Notmuch message."
  :type 'string
  :group 'emacsvox-notmuch)

(defcustom emacsvox-notmuch-show-status-icons
  '(("unread" . mail-unread)
    ("replied" . mail-replied)
    ("forwarded" . mail-forwarded)
    ("flagged" . mark-object))
  "Map Notmuch message status tags to auditory icons.

Entries are checked in order and every matching non-nil icon is
played.  Tags present in this alist are omitted from the spoken
`tags' field.  Remove an entry to speak that status as an ordinary
tag, or give it a nil icon to keep the status silent.  When the
`mail-message-status-cues' presentation option is enabled, its semantic
rules own unread, replied, forwarded, and flagged cues while these entries
still suppress words."
  :type '(alist
          :key-type (string :tag "Status tag")
          :value-type
          (choice
           (const :tag "No sound" nil)
           (symbol :tag "Auditory icon")))
  :group 'emacsvox-notmuch)

;;;  Message Faces:

(defface emacsvox-notmuch-message-from
  '((t :inherit message-header-other))
  "Face used to voice the sender of a Notmuch message."
  :group 'emacsvox-notmuch)

(defface emacsvox-notmuch-message-subject
  '((t :inherit message-header-subject))
  "Face used to voice the subject of a Notmuch message."
  :group 'emacsvox-notmuch)

(defface emacsvox-notmuch-message-date
  '((t :inherit message-header-other))
  "Face used to voice the date of a Notmuch message."
  :group 'emacsvox-notmuch)

(defface emacsvox-notmuch-message-to
  '((t :inherit message-header-to))
  "Face used to voice the To recipients of a Notmuch message."
  :group 'emacsvox-notmuch)

(defface emacsvox-notmuch-message-cc
  '((t :inherit message-header-cc))
  "Face used to voice the Cc recipients of a Notmuch message."
  :group 'emacsvox-notmuch)

(defface emacsvox-notmuch-message-attachments
  '((t :inherit message-mml))
  "Face used to voice the attachment count of a Notmuch message."
  :group 'emacsvox-notmuch)

;;;  Map Faces:

(voice-setup-add-map 
 '(
   (emacsvox-notmuch-message-attachments voice-annotate)
   (emacsvox-notmuch-message-cc voice-smoothen)
   (emacsvox-notmuch-message-date voice-monotone)
   (emacsvox-notmuch-message-from voice-lighten)
   (emacsvox-notmuch-message-subject voice-bolden)
   (emacsvox-notmuch-message-to voice-brighten)
   (notmuch-crypto-decryption voice-smoothen)
   (notmuch-crypto-part-header voice-smoothen-extra)
   (notmuch-crypto-signature-bad voice-smoothen-medium)
   (notmuch-crypto-signature-good voice-animate)
   (notmuch-crypto-signature-good-key voice-animate-extra)
   (notmuch-crypto-signature-unknown voice-animate-medium)
   (notmuch-jump-key voice-lighten)
   (notmuch-message-summary-face voice-annotate)
   (notmuch-search-count voice-bolden)
   (notmuch-search-date voice-bolden )
   (notmuch-search-flagged-face voice-lighten)
   (notmuch-search-matching-authors voice-lighten)
   (notmuch-search-non-matching-authors voice-monotone)
   (notmuch-search-subject voice-bolden)
   (notmuch-search-unread-face voice-animate)
   (notmuch-tag-face voice-bolden)
   (notmuch-wash-cited-text voice-smoothen)))

;;;  Semantic aural presentation:

(defvar emacsvox-notmuch--automatic-presentation-p t
  "Non-nil while Notmuch content must obey automatic speech budgets.")

(defun emacsvox-notmuch--positive-limit (value)
  "Normalize optional budget VALUE without turning invalid input unlimited."
  (cond
   ((null value) nil)
   ((integerp value) (max 1 value))
   (t 1)))

(defun emacsvox-notmuch--utf8-byte-length (text)
  "Return the number of UTF-8 bytes needed to encode TEXT."
  (string-bytes
   (encode-coding-string (substring-no-properties text) 'utf-8 t)))

(defun emacsvox-notmuch--text-within-limits-p
    (text character-limit byte-limit)
  "Return non-nil when TEXT fits CHARACTER-LIMIT and BYTE-LIMIT.
Nil limits are unbounded.  Avoid encoding text already too long to fit."
  (let ((characters (length text)))
    (and
     (or (null character-limit) (<= characters character-limit))
     (or
      (null byte-limit)
      (and
       (<= characters byte-limit)
       (<= (emacsvox-notmuch--utf8-byte-length text) byte-limit))))))

(defun emacsvox-notmuch--truncation-hint ()
  "Return the concise full-detail hint appropriate to the current view."
  (pcase major-mode
    ((or 'notmuch-search-mode 'notmuch-show-mode)
     "C-c C-p gives full details")
    ('notmuch-hello-mode "RET opens full details")
    (_ "full details are available on demand")))

(defun emacsvox-notmuch--truncation-notice (label omitted)
  "Return a trusted truncation notice for LABEL and OMITTED characters."
  (format
   " … [%s shortened: %d characters omitted; %s]"
   label omitted (emacsvox-notmuch--truncation-hint)))

(defun emacsvox-notmuch--safe-prefix-end (text end)
  "Move END backward when it splits a non-whitespace token in TEXT."
  (if
      (or
       (zerop end)
       (= end (length text))
       (memq (aref text (1- end)) '(?\s ?\t ?\n ?\r))
       (memq (aref text end) '(?\s ?\t ?\n ?\r)))
      end
    (let ((position end))
      (while
          (and
           (> position 0)
           (not
            (memq
             (aref text (1- position))
             '(?\s ?\t ?\n ?\r))))
        (cl-decf position))
      (while
          (and
           (> position 0)
           (memq
            (aref text (1- position))
            '(?\s ?\t ?\n ?\r)))
        (cl-decf position))
      position)))

(defun emacsvox-notmuch--bounded-text-components
    (text character-limit byte-limit label &optional total-characters)
  "Return bounded TEXT components under character and UTF-8 byte limits.

The result is (PREFIX NOTICE OMITTED).  LABEL identifies the shortened field.
TOTAL-CHARACTERS may exceed the supplied TEXT length when TEXT is an early,
bounded copy of a larger source buffer."
  (let* ((character-limit
          (emacsvox-notmuch--positive-limit character-limit))
         (byte-limit (emacsvox-notmuch--positive-limit byte-limit))
         (available (length text))
         (total (or total-characters available)))
    (if
        (or
         (not emacsvox-notmuch--automatic-presentation-p)
         (and
          (= available total)
          (emacsvox-notmuch--text-within-limits-p
           text character-limit byte-limit)))
        (list text nil 0)
      (let ((low 0)
            (high
             (min
              available
              (or character-limit available)
              ;; Every character occupies at least one UTF-8 byte.
              (or byte-limit available)))
            (best 0))
        (while (<= low high)
          (let* ((middle (/ (+ low high) 2))
                 (notice
                  (emacsvox-notmuch--truncation-notice
                   label (- total middle)))
                 (candidate (concat (substring text 0 middle) notice)))
            (if
                (emacsvox-notmuch--text-within-limits-p
                 candidate character-limit byte-limit)
                (setq best middle
                      low (1+ middle))
              (setq high (1- middle)))))
        (setq best (emacsvox-notmuch--safe-prefix-end text best))
        (let ((notice
               (emacsvox-notmuch--truncation-notice
                label (- total best))))
          ;; Extremely small custom limits may not fit the full trusted notice.
          ;; Preserve a visible marker while respecting those limits.
          (unless
              (emacsvox-notmuch--text-within-limits-p
               (concat (substring text 0 best) notice)
               character-limit byte-limit)
            (setq best 0
                  notice "… [shortened]"))
          (while
              (and
               (> (length notice) 0)
               (not
                (emacsvox-notmuch--text-within-limits-p
                 notice character-limit byte-limit)))
            (setq notice (substring notice 0 -1)))
          (list (substring text 0 best) notice (- total best)))))))

(defun emacsvox-notmuch--bounded-text
    (text character-limit byte-limit label &optional total-characters)
  "Return TEXT bounded for LABEL, including an explicit omission notice."
  (when text
    (pcase-let
        ((`(,prefix ,notice ,_omitted)
          (emacsvox-notmuch--bounded-text-components
           text character-limit byte-limit label total-characters)))
      (concat prefix notice))))

(defun emacsvox-notmuch--prepare-field-text
    (value label &optional transform)
  "Bound VALUE as mail field LABEL, then apply optional TRANSFORM to its prefix."
  (when value
    (let ((raw (if (stringp value) value (format "%s" value))))
      (pcase-let
          ((`(,prefix ,notice ,_omitted)
            (emacsvox-notmuch--bounded-text-components
             raw
             emacsvox-notmuch-automatic-field-character-limit
             emacsvox-notmuch-automatic-field-byte-limit
             label)))
        (let* ((prepared (if transform (funcall transform prefix) prefix))
               (trimmed (string-trim prepared))
               (text
                (cond
                 ((and (string-empty-p trimmed) notice)
                  (string-trim-left notice))
                 (notice (concat trimmed notice))
                 (t trimmed))))
          (unless (string-empty-p text)
            (emacsvox-notmuch--bounded-text
             text
             emacsvox-notmuch-automatic-field-character-limit
             emacsvox-notmuch-automatic-field-byte-limit
             label)))))))

(defun emacsvox-notmuch--bounded-source-range
    (start end label character-limit byte-limit)
  "Copy visible source from START to END, bounded for LABEL under given limits."
  (let* ((size (- end start))
         (remaining
          (if emacsvox-notmuch--automatic-presentation-p
              (min size (or (emacsvox-notmuch--positive-limit character-limit) size)
                   (or (emacsvox-notmuch--positive-limit byte-limit) size))
            size))
         (visible 0)
         chunks)
    (while (< start end)
      (let ((next (next-single-char-property-change start 'invisible nil end)))
        (unless (invisible-p start)
          (cl-incf visible (- next start))
          (when (> remaining 0)
            (let ((count (min remaining (- next start))))
              (push (emacsvox-aural-source-substring start (+ start count)) chunks)
              (cl-decf remaining count))))
        (setq start next)))
    (pcase-let ((`(,prefix ,notice ,_)
                 (emacsvox-notmuch--bounded-text-components
                  (apply #'concat (nreverse chunks))
                  character-limit byte-limit label visible)))
      (if (and notice (string-empty-p prefix))
          (string-trim-left notice)
        (concat prefix notice)))))

(defun emacsvox-notmuch--bounded-source-substring (start end label)
  "Copy source START through END early-bounded as field LABEL."
  (emacsvox-notmuch--bounded-source-range
   start end label
   emacsvox-notmuch-automatic-field-character-limit
   emacsvox-notmuch-automatic-field-byte-limit))

(defun emacsvox-notmuch--limit-automatic-presentation (text)
  "Apply the total automatic Notmuch presentation budget to TEXT."
  (emacsvox-notmuch--bounded-text
   text
   emacsvox-notmuch-automatic-total-character-limit
   emacsvox-notmuch-automatic-total-byte-limit
   "automatic Notmuch speech"))

(defvar emacsvox-notmuch--preview-view nil
  "List presenting the message while Notmuch works in its preview buffer.")

(defun emacsvox-notmuch--submit-content
    (text facts occasion compatibility-actions
          &optional delivery-policy interruption-policy)
  "Submit TEXT and COMPATIBILITY-ACTIONS under FACTS and OCCASION.
DELIVERY-POLICY and INTERRUPTION-POLICY, when non-nil, control delivery."
  (let* ((view (pcase major-mode
                 ('notmuch-tree-mode (emacsvox-notmuch--view-kind))
                 ('notmuch-show-mode emacsvox-notmuch--preview-view)))
         (facts (if (and view (not (plist-member facts :mail-view-kind)))
                    (append (list :mail-view-kind view) facts)
                  facts))
         (text (and text (emacsvox-notmuch--limit-automatic-presentation text)))
         (arguments
          (append
           (list :facts facts :module 'notmuch :occasion occasion
                 :compatibility-actions compatibility-actions)
           (when delivery-policy
             (list :delivery-policy delivery-policy))
           (when interruption-policy
             (list :interruption-policy interruption-policy)))))
    (if (and (stringp text) (not (string-empty-p text)))
        (apply #'emacsvox-aural-submit text arguments)
      (apply #'emacsvox-aural-submit-actions arguments))))

(defun emacsvox-notmuch--submit-text-feedback
    (facts occasion icon text &optional delivery-policy interruption-policy)
  "Submit explicit TEXT with FACTS, OCCASION, and leading ICON.
DELIVERY-POLICY and INTERRUPTION-POLICY, when non-nil, control delivery."
  (emacsvox-notmuch--submit-content
   text facts occasion
   (emacsvox-notmuch--leading-compatibility-actions icon)
   delivery-policy interruption-policy))

(defun emacsvox-notmuch--leading-compatibility-actions (icon)
  "Return a leading compatibility action for ICON, when non-nil."
  (when icon
    (list (emacsvox-aural-compatibility-icon icon))))

(defun emacsvox-notmuch-view-facts (kind action event)
  "Return semantic facts for Notmuch view KIND, ACTION, and EVENT."
  (append
   (list :role 'mail-view :mail-view-kind kind)
   (when action (list :mail-action-kind action))
   (when event (list :events (list event)))))

(defun emacsvox-notmuch--view-summary ()
  "Return a concise voiced summary of the current buffer and mode."
  (let ((name
         (propertize
          (buffer-name) 'personality 'voice-lighten-medium))
        (mode
         (string-trim
          (downcase (format-mode-line mode-name)))))
    (if (string-empty-p mode)
        name
      (concat
       name ", "
       (propertize mode 'personality 'voice-animate)))))

(defun emacsvox-notmuch--current-line-content ()
  "Return the current source-aware line without its newline."
  (emacsvox-notmuch--bounded-source-substring
   (line-beginning-position) (line-end-position) "line"))

(defun emacsvox-notmuch-thread-facts (action event)
  "Return semantic facts for a Notmuch thread ACTION and EVENT."
  (append
   '(:role message-thread)
   (when action (list :mail-action-kind action))
   (when event (list :events (list event)))))

(defun emacsvox-notmuch-part-facts (part action event)
  "Return semantic facts for Notmuch PART, ACTION, and EVENT."
  (append
   (list
    :role 'message-part
    :message-part-kind
    (if (plist-get part :filename) 'attachment 'mime-part))
   (when action (list :mail-action-kind action))
   (when event (list :events (list event)))
   (when (and (eq action 'save) (eq event 'operation-completed)
              (plist-get part :filename))
     '(:mail-attachments-saved 1))))

(defun emacsvox-notmuch--display-marks (start end)
  "Return protection and explicit mutes between START and END.
Keep the positions, without copying message data or display properties."
  (let (marks)
    (while (< start end)
      (let* ((next (next-char-property-change start end))
             (mask (cond ((emacsvox-aural--concealed-at-p start) 'concealed-text)
                         ((emacsvox-aural--marked-at-p start) t)))
             (mute (or (emacsvox-aural-voice-inaudible-p
                        (get-text-property start 'personality))
                       (emacsvox-aural-voice-inaudible-p
                        (get-char-property start 'personality)))))
        (when (or mask mute)
          (push (list start next mask mute) marks))
        (setq start next)))
    (nreverse marks)))

(defun emacsvox-notmuch--mark-label (text beg end mask mute)
  "Keep MASK and MUTE on the range from BEG to END of a speech copy TEXT."
  (when mute (put-text-property beg end 'personality 'inaudible text))
  (when mask
    (while (< beg end)
      (let ((next (next-single-property-change beg 'emacsvox-aural--password-source text end)))
        (unless (memq (get-text-property beg 'emacsvox-aural--password-source text)
                      '(concealed concealed-text))
          (put-text-property beg next 'emacsvox-aural--password-source mask text))
        (setq beg next)))))

(defun emacsvox-notmuch--marked-lines (beg end)
  "Find lines with marks or mutes between BEG and END in display order.
Skip ordinary faces and mail properties on long results and quoted text."
  (save-excursion
    (let ((lines (make-hash-table :test #'eql)))
      (cl-labels ((record (from to)
                    (goto-char from)
                    (while (< (point) to)
                      (puthash (max beg (pos-bol)) t lines)
                      (forward-line 1))))
        (dolist (prop '(secret emacsvox--overlay-secret emacsvox-aural--password-source personality))
          (let ((pos beg) from)
            (while (setq from (text-property-not-all pos end prop nil))
              (setq pos (next-single-property-change from prop nil end))
              (when (or (not (eq prop 'personality))
                        (emacsvox-aural-voice-inaudible-p (get-text-property from prop)))
                (record from pos)))))
        (dolist (overlay (overlays-in beg end))
          (when (or (overlay-get overlay 'secret)
                    (emacsvox-aural-voice-inaudible-p (overlay-get overlay 'personality)))
            (record (max beg (overlay-start overlay)) (min end (overlay-end overlay))))))
      (sort (hash-table-keys lines) #'<))))

(defun emacsvox-notmuch--marked-copy (beg end)
  "Copy BEG through END only if a mark or mute needs to follow the text."
  (when-let* ((marks (emacsvox-notmuch--display-marks beg end)))
    (let ((text (buffer-substring-no-properties beg end)))
      (pcase-dolist (`(,from ,to ,mask ,mute) marks)
        (emacsvox-notmuch--mark-label text (- from beg) (- to beg) mask mute))
      text)))

(defun emacsvox-notmuch--restore-copy (text beg end)
  "Restore marks and mutes from TEXT on a matching field between BEG and END."
  (when (and text (= (- end beg) (length text))
             (equal text (buffer-substring-no-properties beg end)))
    (pcase-dolist (`(,from ,to ,props) (object-intervals text))
      (when-let* ((mask (plist-get props 'emacsvox-aural--password-source)))
        (emacsvox--protect-yanked-range (+ beg from) (+ beg to) mask t))
      (when (emacsvox-aural-voice-inaudible-p (plist-get props 'personality))
        (with-silent-modifications
          (put-text-property (+ beg from) (+ beg to) 'personality 'inaudible))))
    t))

(defun emacsvox-notmuch--protect-field (text start end)
  "Keep marks from the field between START and END on matching parts of TEXT."
  (save-match-data
    (save-excursion
      (goto-char start)
      (let ((case-fold-search nil) (search-spaces-regexp nil) copy)
        (cl-labels
            ((transfer (from to)
               (when (search-forward (substring text from to) end t)
                 (let ((offset (- to (point))))
                   (pcase-dolist (`(,beg ,limit ,mask ,mute)
                                  (emacsvox-notmuch--display-marks
                                   (match-beginning 0) (point)))
                     (unless copy (setq copy (copy-sequence text)))
                     (emacsvox-notmuch--mark-label
                      copy (+ beg offset) (+ limit offset) mask mute)))
                 t)))
          (unless (transfer 0 (length text))
            ;; Author separators, omitted tags and truncation notices can
            ;; change offsets.  Match words in order, including repeats.
            (let ((pos 0))
              (while (string-match "[^ \t\n,]+" text pos)
                (let ((from (match-beginning 0)))
                  (setq pos (match-end 0))
                  (transfer from pos))))))
        (or copy text)))))

(defun emacsvox-notmuch--annotate-field (text field)
  "Return TEXT annotated as semantic Notmuch FIELD content."
  (when text
    (let ((annotated (copy-sequence text)))
      (add-text-properties
       0 (length annotated)
       (list
        emacsvox-aural-facts-property
        (list :role 'field :field-kind field)
        emacsvox-aural-module-property
        'notmuch)
       annotated)
      annotated)))

(defun emacsvox-notmuch-message-facts (message &optional event)
  "Return semantic facts for Notmuch MESSAGE and optional EVENT."
  (let ((tags (plist-get message :tags))
        (attachment-scan
         (and
          (plist-member message :body)
          (emacsvox-notmuch--attachment-scan
           (plist-get message :body))))
        states)
    (when (member "unread" tags) (push 'unread states))
    (when (member "replied" tags) (push 'replied states))
    (when (member "forwarded" tags) (push 'forwarded states))
    (when (member "flagged" tags) (push 'flagged states))
    (when (> (or (plist-get attachment-scan :count) 0) 0)
      (push 'has-attachments states))
    (append
     (list :role 'message)
     (when event (list :events (list event)))
     (when states (list :states (nreverse states))))))

;;;  Search Results:

(require 'emacsvox-notmuch-search)

(defun emacsvox-notmuch--status-compatibility-actions
    (result status-icons occasion &optional include-attachments)
  "Return ordered status adapters present in Notmuch RESULT.

STATUS-ICONS maps tags to compatibility cues.  OCCASION identifies the
presentation being prepared.  When INCLUDE-ATTACHMENTS is non-nil and RESULT
contains a named MIME attachment, add an attachment cue alongside speech."
  (let* ((tags (plist-get result :tags))
         (semantic-navigation
          (and
           (eq occasion 'navigation)
           (emacsvox-aural-feature-fragment-enabled-p
            'mail-message-status-cues)))
         (actions
          (cl-loop
           for (tag . icon) in status-icons
           when
           (and
            icon
            (member tag tags)
            (not
             (and
              semantic-navigation
              (member tag '("unread" "replied" "forwarded" "flagged")))))
           collect (emacsvox-aural-compatibility-icon icon))))
    (when
        (and
         include-attachments
         (not semantic-navigation)
         (> (plist-get
             (emacsvox-notmuch--attachment-scan
              (plist-get result :body))
             :count)
            0))
      (setq
       actions
       (append
        actions
        (list
         (emacsvox-aural-compatibility-icon
          'mail-has-attachment)))))
    actions))

;;;  Show Messages:

(require 'emacsvox-notmuch-show)

(defun emacsvox-notmuch--search-fields (&optional fields)
  "Return the displayed ranges of FIELDS on the current Search or Tree row."
  (let (result)
    (dolist (field (or fields '(authors subject date count tags)) result)
      (when-let* ((range (emacsvox-notmuch--search-column field)))
        (save-excursion
          (goto-char (car range))
          (skip-chars-forward " \t" (cdr range))
          (let ((start (point)))
            (goto-char (cdr range))
            (skip-chars-backward " \t" start)
            (push (list field start (point)) result)))))))

(defun emacsvox-notmuch--marked-fields (ranges)
  "Copy just the marked or muted fields in RANGES."
  (let (fields)
    (pcase-dolist (`(,key ,beg ,end) ranges)
      (when-let* ((text (emacsvox-notmuch--marked-copy beg end)))
        (push (cons key text) fields)))
    fields))

(defun emacsvox-notmuch--marked-items (text separator)
  "Return the marked or muted parts of TEXT separated by SEPARATOR."
  (when text
    (seq-filter
     (lambda (item)
       (or (emacsvox-aural--marked-string-p item)
           (text-property-not-all 0 (length item) 'personality nil item)))
     (split-string text separator t))))

(defun emacsvox-notmuch--keep-tags (tags start end)
  "Restore matching TAGS in a freshly displayed list between START and END."
  (save-excursion
    (let ((case-fold-search nil)
          (search-spaces-regexp nil))
      (dolist (tag tags)
        (goto-char start)
        (while (search-forward tag end t)
          (let ((beg (- (point) (length tag))))
            (when (and (or (= beg start) (eq (char-before beg) ?\s))
                       (or (= (point) end) (memq (char-after) '(?\s ?\)))))
              (emacsvox-notmuch--restore-copy tag beg (point)))))))))

(defun emacsvox-notmuch--restore-fields (fields ranges)
  "Restore matching FIELDS in the newly rendered RANGES."
  (save-match-data
    (pcase-dolist (`(,key ,beg ,end) ranges)
      (dolist (entry fields)
        (when (eq key (car entry))
          (let ((text (cdr entry)))
            (unless (emacsvox-notmuch--restore-copy text beg end)
              (when (eq key 'tags)
                (emacsvox-notmuch--keep-tags
                 (emacsvox-notmuch--marked-items text " +") beg end)))))))))

(defvar-local emacsvox-notmuch--pending-search-marks nil
  "Marked fields still waiting for a matching thread during one search.")

(defun emacsvox-notmuch--remember-search-marks ()
  "Capture marked rows before Notmuch clears the buffer on re-entering Search."
  (setq emacsvox-notmuch--pending-search-marks nil)
  (save-excursion
    (dolist (pos (emacsvox-notmuch--marked-lines (point-min) (point-max)))
      (goto-char pos)
      (when-let* ((id (plist-get (notmuch-search-get-result) :thread))
                  (fields (emacsvox-notmuch--marked-fields (emacsvox-notmuch--search-fields))))
        (unless emacsvox-notmuch--pending-search-marks
          (setq emacsvox-notmuch--pending-search-marks (make-hash-table :test #'equal)))
        (puthash id fields emacsvox-notmuch--pending-search-marks)))))

(defun emacsvox-notmuch--restore-search-marks (result pos)
  "Restore RESULT's matching fields at POS before any new row feedback."
  (when-let* ((table emacsvox-notmuch--pending-search-marks)
              (id (plist-get result :thread))
              (fields (gethash id table))
              ((equal id (plist-get (notmuch-search-get-result pos) :thread))))
    (remhash id table)
    (when (zerop (hash-table-count table))
      (setq emacsvox-notmuch--pending-search-marks nil))
    (save-excursion
      (goto-char pos)
      (emacsvox-notmuch--restore-fields fields (emacsvox-notmuch--search-fields)))))

(defun emacsvox-notmuch--redraw-search-result (original result &optional pos)
  "Keep field marks when ORIGINAL replaces the same thread with RESULT at POS."
  (let* ((start (and (eq major-mode 'notmuch-search-mode)
                     (notmuch-search-result-beginning pos)))
         (id (and start (plist-get (notmuch-search-get-result start) :thread)))
         (fields (and id (equal id (plist-get result :thread))
                      (save-excursion
                        (goto-char start)
                        (emacsvox-notmuch--marked-fields (emacsvox-notmuch--search-fields))))))
    (prog1 (funcall original result pos)
      (when (and fields (equal id (plist-get (notmuch-search-get-result start) :thread)))
        (save-excursion
          (goto-char start)
          (emacsvox-notmuch--restore-fields fields (emacsvox-notmuch--search-fields)))))))

(defun emacsvox-notmuch--redraw-show-tags (original tags)
  "Keep marks on the summary when ORIGINAL replaces the displayed TAGS."
  (let ((fields (and (eq major-mode 'notmuch-show-mode)
                     (save-restriction
                       (widen)
                       (emacsvox-notmuch--marked-fields (emacsvox-notmuch--show-fields nil t))))))
    (prog1 (funcall original tags)
      (when fields
        (save-restriction
          (widen)
          (emacsvox-notmuch--restore-fields fields (emacsvox-notmuch--show-fields nil t)))))))

(defun emacsvox-notmuch--map-show-messages (function)
  "Call FUNCTION with each message and its ID and duplicate number."
  (when (and (eq major-mode 'notmuch-show-mode)
             (get-text-property (point-min) :notmuch-message-extent))
    (notmuch-show-mapc
     (lambda ()
       (when-let* ((message (notmuch-show-get-message-properties))
                   (id (plist-get message :id)))
         (funcall function message (cons id (or (plist-get message :duplicate) 1))))))))

(defun emacsvox-notmuch--refresh-show (original &rest arguments)
  "Keep marks on matching messages across ORIGINAL's refresh with ARGUMENTS."
  (let ((buffer (current-buffer))
        (marks (make-hash-table :test #'equal)))
    (save-restriction
      (widen)
      (emacsvox-notmuch--map-show-messages
       (lambda (message key)
         (let ((fields (emacsvox-notmuch--marked-fields (emacsvox-notmuch--show-fields message)))
               (body (emacsvox-notmuch--marked-body-lines message)))
           (when (or fields body)
             (puthash key (cons fields body) marks))))))
    (prog1 (apply original arguments)
      (when (and (> (hash-table-count marks) 0) (buffer-live-p buffer))
        (with-current-buffer buffer
          (save-restriction
            (widen)
            (emacsvox-notmuch--map-show-messages
             (lambda (message key)
               (when-let* ((entry (gethash key marks)))
                 (emacsvox-notmuch--restore-fields
                  (car entry) (emacsvox-notmuch--show-fields message))
                 (emacsvox-notmuch--restore-body-lines message (cdr entry)))))))))))

(defun emacsvox-notmuch--keep-show-fields (fields)
  "Carry matching list FIELDS to the current message, leaving its body alone."
  (save-excursion
    (let ((case-fold-search nil))
      (pcase-dolist (`(,key ,start ,end) (emacsvox-notmuch--show-fields nil))
        (goto-char start)
        (pcase key
          ('tags (emacsvox-notmuch--keep-tags (alist-get 'tags fields) start end))
          ('date (emacsvox-notmuch--restore-copy (alist-get 'date fields) start end))
          ('subject
           (when-let* ((subject (alist-get 'subject fields)))
             (unless (emacsvox-notmuch--restore-copy subject start end)
               (when (looking-at "\\(?:[Rr]e: *\\)+")
                 (goto-char (match-end 0)))
               (emacsvox-notmuch--restore-copy
                (notmuch-show-strip-re subject) (point) end))))
          ('from
           (when-let* ((names (alist-get 'authors fields)))
             (dolist (name names)
               (let ((limit (+ (point) (length name))))
                 (when (or (= limit end)
                           (and (< (1+ limit) end)
                                (eq (char-after limit) ?\s) (eq (char-after (1+ limit)) ?<)))
                   (emacsvox-notmuch--restore-copy name (point) limit)))))))))))

(defun emacsvox-notmuch--opening-search-fields (parent thread)
  "Return marked Search fields if PARENT is on the result for THREAD."
  (when (and thread (buffer-live-p parent))
    (with-current-buffer parent
      (when-let* (((eq major-mode 'notmuch-search-mode))
                  ((equal thread (notmuch-search-find-thread-id)))
                  (fields (emacsvox-notmuch--marked-fields
                           (emacsvox-notmuch--search-fields '(authors subject date tags)))))
        (setf (alist-get 'authors fields)
              (emacsvox-notmuch--marked-items (alist-get 'authors fields) ", *")
              (alist-get 'tags fields)
              (emacsvox-notmuch--marked-items (alist-get 'tags fields) " +"))
        fields))))

(defun emacsvox-notmuch--inherit-search-marks ()
  "Transfer marks only from the Search result that opened this thread."
  (save-match-data
    (when-let* ((fields (emacsvox-notmuch--opening-search-fields
                         (bound-and-true-p notmuch-show-parent-buffer)
                         (bound-and-true-p notmuch-show-thread-id))))
      (emacsvox-notmuch--keep-subject-title (buffer-name) (alist-get 'subject fields))
      (notmuch-show-mapc (lambda () (emacsvox-notmuch--keep-show-fields fields))))))

;;;  Interactive Commands:

(defvar emacsvox-notmuch--advice nil
  "Current Notmuch targets and their native advice functions.")
(setq emacsvox-notmuch--advice nil)

(add-hook 'notmuch-search-mode-hook #'emacsvox-notmuch--remember-search-marks)
(push '(notmuch-search-show-result :after emacsvox-notmuch--restore-search-marks)
      emacsvox-notmuch--advice)
(push '(notmuch-search-update-result :around emacsvox-notmuch--redraw-search-result)
      emacsvox-notmuch--advice)
(push '(notmuch-show-update-tags :around emacsvox-notmuch--redraw-show-tags)
      emacsvox-notmuch--advice)
(push '(notmuch-show-refresh-view :around emacsvox-notmuch--refresh-show)
      emacsvox-notmuch--advice)

(push
 '(notmuch-show-get-part-properties
   :around emacsvox--advice-notmuch-show-get-part-properties-around)
 emacsvox-notmuch--advice)

(defun emacsvox-notmuch--register-after-group (targets feedback)
  "Define and register after advice for TARGETS using FEEDBACK."
  (dolist (target targets)
    (let ((advice-function
           (intern (format "emacsvox--advice-%s-after" target))))
      (eval
       `(defun ,advice-function (&rest _)
          ,(format "Provide speech feedback after `%s'." target)
          (when (ems-interactive-p ',target)
            (,feedback))))
      (push (list target :after advice-function) emacsvox-notmuch--advice))))

(defvar emacsvox-notmuch--tree-marks nil
  "Tree buffer and marks keyed by message ID or by `search' for a new thread.
The `heading' marker tracks the subject shared by consecutive replies.")

(defun emacsvox-notmuch--keep-tree-title (name subject)
  "Protect the matching SUBJECT in the Tree buffer NAME."
  (when (and subject (emacsvox-aural--marked-string-p subject)
             (fboundp 'emacsvox-speak--remember-name))
    (let* ((saved (car emacsvox-aural--protected-source-name))
           (title (if (equal name saved) saved name))
           (bare (notmuch-show-strip-re title))
           (offset (cond ((string-prefix-p subject title) 0)
                         ((string-prefix-p subject bare) (- (length title) (length bare))))))
      (when offset
        (let ((marked (emacsvox-speak--copy-path-masks title subject offset)))
          (unless (equal-including-properties title marked)
            (emacsvox-speak--remember-name marked)))))))

(defun emacsvox-notmuch--prepare-tree-title (name)
  "Check the first subject in a single thread before recording NAME."
  (when (string-prefix-p "thread:" (or (bound-and-true-p notmuch-tree-basic-query) ""))
    (save-match-data
      (save-excursion
        (save-restriction
          (widen)
          (goto-char (point-min))
          (when-let* ((range (car (emacsvox-notmuch--search-fields '(subject))))
                      (text (emacsvox-notmuch--marked-copy (nth 1 range) (nth 2 range))))
            (emacsvox-notmuch--keep-tree-title name text)))))))

(defun emacsvox-notmuch--watch-tree-title ()
  "Check new marks on a Tree subject before recording feedback."
  (add-function :after (local 'emacsvox-aural--prepare-source-name-function)
                #'emacsvox-notmuch--prepare-tree-title))

(add-hook 'notmuch-tree-mode-hook #'emacsvox-notmuch--watch-tree-title)

(defun emacsvox-notmuch--remember-repeated-subject (table subject)
  "Record SUBJECT in TABLE for consecutive replies that abbreviate it."
  (save-excursion
    (let (row)
      (while (and (zerop (forward-line 1))
                  (setq row (notmuch-tree-get-message-properties))
                  (not (plist-get row :first))
                  (equal subject (plist-get row :previous-subject))
                  (equal subject (notmuch-sanitize
                                  (notmuch-show-strip-re
                                   (or (plist-get (plist-get row :headers) :Subject) "")))))
        (puthash (plist-get row :id) (list (cons 'subject subject)) table)))))

(defun emacsvox-notmuch--collect-tree-marks (&optional single)
  "Keep marked Tree columns by message ID for a redraw of one or more rows.
With SINGLE, inspect only the current row."
  (save-excursion
    (let (table)
      (dolist (pos (if single (list (pos-bol))
                     (emacsvox-notmuch--marked-lines (point-min) (point-max))))
        (goto-char pos)
        (when-let* ((id (plist-get (notmuch-tree-get-message-properties) :id))
                    (fields (emacsvox-notmuch--marked-fields (emacsvox-notmuch--search-fields))))
          (unless table (setq table (make-hash-table :test #'equal)))
          (puthash id (append fields (gethash id table)) table)
          (when-let* ((subject (alist-get 'subject fields))
                      ((not (or single notmuch-tree-unthreaded))))
            (emacsvox-notmuch--remember-repeated-subject table subject))))
      (and table (cons (current-buffer) table)))))

(defun emacsvox-notmuch--keep-tree-fields (fields message)
  "Transfer matching Search FIELDS to the Tree row for MESSAGE."
  (pcase-dolist (`(,key ,beg ,end) (emacsvox-notmuch--search-fields))
    (pcase key
      ('tags (emacsvox-notmuch--keep-tags (alist-get key fields) beg end))
      ('date (emacsvox-notmuch--restore-copy (alist-get key fields) beg end))
      ('subject
       (when-let* ((subject (alist-get key fields)))
         (emacsvox-notmuch--restore-copy (notmuch-show-strip-re subject) beg end)))
      ('authors
       (when-let* ((names (alist-get key fields))
                   (from (plist-get (plist-get message :headers) :From))
                   (sender (notmuch-tree-clean-address from))
                   (match (car (member sender names)))
                   ((<= (- end beg) (length match))))
         (emacsvox-notmuch--restore-copy (substring match 0 (- end beg)) beg end))))))

(defun emacsvox-notmuch--restore-tree-row (message)
  "Restore marks on the row just inserted for MESSAGE before any preview."
  (when-let* (((eq (current-buffer) (car emacsvox-notmuch--tree-marks)))
              (table (cdr emacsvox-notmuch--tree-marks))
              (id (plist-get message :id)))
    (save-excursion
      (forward-line -1)
      (when-let* ((row (notmuch-tree-get-message-properties))
                  ((equal id (plist-get row :id))))
        (if-let* ((search (gethash 'search table)))
            (emacsvox-notmuch--keep-tree-fields search message)
          ;; Many flat rows can become a single printed subject.
          ;; Remember its position once instead of walking back for each reply.
          (when (and (not notmuch-tree-unthreaded)
                     (or (plist-get row :first)
                         (not (equal (plist-get row :previous-subject)
                                     notmuch-tree-previous-subject))))
            (puthash 'heading (set-marker (or (gethash 'heading table) (make-marker))
                                           (point)) table))
          (when-let* ((fields (gethash id table)))
            (remhash id table)
            (emacsvox-notmuch--restore-fields fields (emacsvox-notmuch--search-fields))
            (when-let* ((subject (alist-get 'subject fields))
                        (heading (gethash 'heading table))
                        ((< heading (point)))
                        ((equal subject (plist-get row :previous-subject))))
              (goto-char heading)
              (emacsvox-notmuch--restore-fields
               (list (cons 'subject subject)) (emacsvox-notmuch--search-fields '(subject))))))))))

(defun emacsvox-notmuch--redraw-tree-result (original &rest args)
  "Keep marks when ORIGINAL redraws one row with ARGS after a tag change."
  (let ((emacsvox-notmuch--tree-marks (emacsvox-notmuch--collect-tree-marks t)))
    (apply original args)))

(push '(notmuch-tree-insert-msg :after emacsvox-notmuch--restore-tree-row)
      emacsvox-notmuch--advice)
(push '(notmuch-tree-refresh-result :around emacsvox-notmuch--redraw-tree-result)
      emacsvox-notmuch--advice)

(defvar emacsvox-notmuch--tree-filters nil
  "Active Tree processes with pending output and an optional exit callback.")

(defun emacsvox-notmuch--tree-filter-around (original process string)
  "Let ORIGINAL finish the current thread before parsing more of STRING.
Showing the first message can reenter the filter, inserting another
thread before its replies.  The exit sentinel can even kill the parser
while the filter is using it.  Keep callbacks in order for this PROCESS."
  (if-let* ((active (alist-get process emacsvox-notmuch--tree-filters)))
      (push string (plist-get active :chunks))
    (let ((pending (list :chunks nil :finish nil))
          (emacsvox-notmuch--tree-marks
           (and (processp process) (process-get process 'emacsvox-notmuch--tree-marks))))
      (unwind-protect
          (let ((emacsvox-notmuch--tree-filters
                 (cons (cons process pending) emacsvox-notmuch--tree-filters)))
            (prog1 (funcall original process string)
              (while (plist-get pending :chunks)
                (let ((chunks (nreverse (plist-get pending :chunks))))
                  (plist-put pending :chunks nil)
                  (dolist (chunk chunks)
                    (funcall original process chunk))))))
        (when-let* ((finish (plist-get pending :finish)))
          (funcall finish))))))

(defun emacsvox-notmuch--tree-sentinel-around (original process event)
  "Defer ORIGINAL for a terminal EVENT while PROCESS is inserting rows.
Only defer Tree cleanup.  Notmuch still needs to read standard error
before its separate error process closes the diagnostics buffer."
  ;; The active filter still owns its local copy until the final row.
  (when (and (processp process) (memq (process-status process) '(exit signal)))
    (process-put process 'emacsvox-notmuch--tree-marks nil))
  (if-let* ((active (alist-get process emacsvox-notmuch--tree-filters))
            ((memq (process-status process) '(exit signal))))
      (plist-put active :finish (lambda () (funcall original process event)))
    (funcall original process event)))

(push '(notmuch-tree-process-filter :around emacsvox-notmuch--tree-filter-around)
      emacsvox-notmuch--advice)
(push '(notmuch-tree-process-sentinel :around emacsvox-notmuch--tree-sentinel-around)
      emacsvox-notmuch--advice)

(defvar emacsvox-notmuch--tree-parent-sender nil
  "Sender of the parent while Notmuch renders its immediate replies.")

(defvar emacsvox-notmuch--tree-root-id nil
  "Identity shared by the root and its replies while Notmuch renders them.")

(defvar-local emacsvox-notmuch--tree-speech-context nil
  "Root and depth of the last Tree row presented in this buffer.")

(defun emacsvox-notmuch--tree-insert-around (original tree depth status first last)
  "Keep the reply relationship supplied by Notmuch when ORIGINAL renders TREE."
  (if notmuch-tree-unthreaded
      (funcall original tree depth status first last)
    ;; Outline level alone is ambiguous when a thread has multiple roots.
    ;; Carry the parent's From field through the renderer's recursive call.
    (let* ((message (car tree))
           (emacsvox-notmuch--tree-root-id
            (if (zerop depth) (make-symbol "notmuch-tree") emacsvox-notmuch--tree-root-id))
           (row (append (list :emacsvox-root emacsvox-notmuch--tree-root-id)
                        (unless (zerop depth)
                          (list :emacsvox-reply-to emacsvox-notmuch--tree-parent-sender
                                :emacsvox-reply-kind (if first 'first 'sibling)))
                        message))
           (emacsvox-notmuch--tree-parent-sender
            (plist-get (plist-get message :headers) :From)))
      (funcall original (cons row (cdr tree)) depth status first last))))

(push '(notmuch-tree-insert-tree :around emacsvox-notmuch--tree-insert-around)
      emacsvox-notmuch--advice)

(defun emacsvox-notmuch--tree-field (text field)
  "Keep marks on FIELD in the current Tree row when speaking TEXT."
  (if-let* (text (bounds (car (emacsvox-notmuch--search-fields (list field)))))
      (let* ((beg (nth 1 bounds)) (end (nth 2 bounds)) (width (- end beg)))
        ;; Tree clips the author to the column width, even inside a word.
        (if (and (< width (length text))
                 (string-prefix-p (buffer-substring-no-properties beg end) text))
            (concat (emacsvox-notmuch--protect-field (substring text 0 width) beg end)
                    (substring text width))
          (emacsvox-notmuch--protect-field text beg end)))
    text))

(defun emacsvox-notmuch--tree-sender (from)
  "Return the spoken name from FROM when authors are enabled in list summaries."
  (when (memq 'authors emacsvox-notmuch-search-result-fields)
    (emacsvox-notmuch--annotate-field
     (emacsvox-notmuch--field-string
      from 'emacsvox-notmuch-message-from "author"
      (lambda (text) (notmuch-sanitize (or (notmuch-tree-clean-address text) ""))))
     'from)))

(defun emacsvox-notmuch--tree-depth (message)
  "Return MESSAGE's reply depth from its branch path."
  ;; The final two elements draw the node itself, even on an independent root.
  (when-let* ((path (plist-get message :tree-status)))
    (- (length path) 2)))

(defun emacsvox-notmuch--tree-parent (message)
  "Read the parent author of MESSAGE using that row's marks."
  (when-let* ((from (plist-get message :emacsvox-reply-to))
              (name (emacsvox-notmuch--tree-sender from)))
    (save-excursion
      (save-restriction
        (widen)
        (let ((depth (emacsvox-notmuch--tree-depth message)) (row message))
          (while (and depth (>= (or (emacsvox-notmuch--tree-depth row) -1) depth)
                      (zerop (forward-line -1)))
            (setq row (notmuch-tree-get-message-properties)))
          (if (and depth (equal (1- depth) (emacsvox-notmuch--tree-depth row))
                   (eq (plist-get row :emacsvox-root) (plist-get message :emacsvox-root))
                   (equal (plist-get (plist-get row :headers) :From) from))
              (emacsvox-notmuch--tree-field name 'authors)
            name))))))

(defun emacsvox-notmuch--tree-describe (text message)
  "Add tree entry and depth cues to TEXT for MESSAGE and remember this row."
  (if-let* ((depth (emacsvox-notmuch--tree-depth message))
            ;; A root is a reply tree only when the following row is its child.
            ;; Notmuch can group independent roots at different outline levels.
            ((or (> depth 0)
                 (save-excursion
                   (forward-line 1)
                   (> (or (emacsvox-notmuch--tree-depth
                           (notmuch-tree-get-message-properties)) 0) 0))))
            (root (or (plist-get message :emacsvox-root)
                      ;; Trees already open when speech support was loaded.
                      (save-excursion
                        (let ((row message))
                          (while (and (> (or (emacsvox-notmuch--tree-depth row) 0) 0)
                                      (zerop (forward-line -1)))
                            (setq row (notmuch-tree-get-message-properties)))
                          (and row (line-beginning-position)))))))
      (let* ((previous (and (equal root (car emacsvox-notmuch--tree-speech-context))
                            emacsvox-notmuch--tree-speech-context))
             (row (propertize text 'emacsvox-text-tree-id root 'emacsvox-text-tree-depth depth))
             (description (emacsvox-text-tree--describe row previous)))
        (setq emacsvox-notmuch--tree-speech-context (cdr description))
        (car description))
    (setq emacsvox-notmuch--tree-speech-context nil)
    text))

(defun emacsvox-notmuch--tree-branch-state (message)
  "Return the visible fold state of MESSAGE, or nil for a leaf."
  (save-excursion
    (when (zerop (forward-line 1))
      (when-let* ((next (notmuch-tree-get-message-properties)))
        (if (bound-and-true-p notmuch-tree-outline-mode)
            ;; Use the same headings as TAB, including Notmuch's grouping of
            ;; multiple roots in one thread.  Global folds can span headings.
            (when (> (plist-get next :level) (plist-get message :level))
              (if (invisible-p (point)) "collapsed"
                (forward-line -1)
                (if (eq (outline--cycle-state) 'headings-only)
                    "partially expanded"
                  "expanded")))
          (when (> (emacsvox-notmuch--tree-depth next) (emacsvox-notmuch--tree-depth message))
            "expanded"))))))

(defun emacsvox-notmuch--tree-fold-icon (state)
  "Return the leading hidden-content cue for folded branch STATE."
  (when (member state '("collapsed" "partially expanded")) 'ellipses))

(defun emacsvox-notmuch--tree-summary (message &optional state)
  "Describe the displayed MESSAGE with optional fold STATE."
  (let* ((headers (plist-get message :headers))
         (sender (emacsvox-notmuch--tree-field
                  (emacsvox-notmuch--tree-sender (plist-get headers :From)) 'authors))
         (kind (plist-get message :emacsvox-reply-kind))
         (parent (emacsvox-notmuch--tree-parent message))
         (context
          (cond
           (parent
            (concat (if (eq kind 'sibling) "another reply to " "replying to ") parent))
           ((eq kind 'sibling) (if sender "another reply" "Another reply"))
           (kind (if sender "reply" "Reply"))
           ((memq 'subject emacsvox-notmuch-search-result-fields)
            (emacsvox-notmuch--tree-field
             (emacsvox-notmuch--format-show-field 'subject message) 'subject)))))
    (string-join (delq nil (list (or sender (unless context "Message")) context state))
                 emacsvox-notmuch-search-field-separator)))

(defun emacsvox-notmuch--tree-feedback (&optional closed-preview)
  "Speak the selected row, with the close cue after a CLOSED-PREVIEW."
  (when (eq major-mode 'notmuch-tree-mode)
    (if-let* ((message (notmuch-tree-get-message-properties)))
        (let* ((state (unless notmuch-tree-unthreaded
                        (emacsvox-notmuch--tree-branch-state message)))
               (row (emacsvox-notmuch--tree-summary message state)))
          (emacsvox-notmuch--submit-content
           (if notmuch-tree-unthreaded row (emacsvox-notmuch--tree-describe row message))
           (append (emacsvox-notmuch-message-facts
                    message (if closed-preview 'mail-view-closed 'focus-entered))
                   (when closed-preview '(:mail-action-kind close)))
           'navigation
           (append (emacsvox-notmuch--leading-compatibility-actions
                    (if closed-preview 'close-object (emacsvox-notmuch--tree-fold-icon state)))
                   (emacsvox-notmuch--status-compatibility-actions
                    message emacsvox-notmuch-search-status-icons 'navigation))
           (when closed-preview 'urgent)))
      (setq emacsvox-notmuch--tree-speech-context nil)
      (let ((line (string-trim (emacsvox-notmuch--current-line-content))))
        (unless (string-empty-p line)
          (emacsvox-notmuch--submit-text-feedback
           (emacsvox-notmuch-thread-facts 'select 'focus-entered) 'navigation nil line))))))

(defun emacsvox-notmuch--tree-cycle-around (target original &rest args)
  "Announce the visibility change made by interactive TARGET via ORIGINAL and ARGS."
  (if (and (eq major-mode 'notmuch-tree-mode) (not notmuch-tree-unthreaded)
           (bound-and-true-p notmuch-tree-outline-mode) (ems-interactive-p target))
      (prog1 (let ((emacsvox-speak-messages nil)) (apply original args))
        (when-let* ((state
                     (if (eq target 'outline-cycle-buffer)
                         (cond ((car args) (format "Showing outline levels through %d" (car args)))
                               ((eq outline--cycle-buffer-state 'top-level) "Threads collapsed")
                               (t "All threads expanded"))
                       (when-let* ((message (notmuch-tree-get-message-properties)))
                         (or (emacsvox-notmuch--tree-branch-state message) "Nothing to fold here")))))
          (emacsvox-notmuch--submit-text-feedback
           (emacsvox-notmuch-thread-facts 'select 'visibility-changed)
           'state-change (emacsvox-notmuch--tree-fold-icon state) state 'replaceable 'lane)))
    (apply original args)))

(defun emacsvox-notmuch--tree-cycle-branch (original &rest args)
  "Speak the branch state after ORIGINAL cycles visibility with ARGS."
  (apply #'emacsvox-notmuch--tree-cycle-around 'outline-cycle original args))

(defun emacsvox-notmuch--tree-cycle-buffer (original &rest args)
  "Speak the forest visibility after ORIGINAL cycles it with ARGS."
  (apply #'emacsvox-notmuch--tree-cycle-around 'outline-cycle-buffer original args))

(push '(outline-cycle :around emacsvox-notmuch--tree-cycle-branch) emacsvox-notmuch--advice)
(push '(outline-cycle-buffer :around emacsvox-notmuch--tree-cycle-buffer) emacsvox-notmuch--advice)

(defun emacsvox-notmuch--tree-end-feedback ()
  "Report the end marker or its trailing newline once the list is complete."
  (when (and (eq major-mode 'notmuch-tree-mode)
             (not (notmuch-tree-get-message-properties))
             (save-excursion
               (goto-char (point-max))
               (forward-line -1)
               (looking-at-p "End of search results\\.\n\\'")))
    (setq emacsvox-notmuch--tree-speech-context nil)
    (emacsvox-notmuch--search-boundary-feedback 'forward)
    t))

(defconst emacsvox-notmuch--tree-message-commands
  '(notmuch-tree-next-message notmuch-tree-prev-message
    notmuch-tree-next-matching-message notmuch-tree-prev-matching-message
    notmuch-tree-outline-next notmuch-tree-outline-previous)
  "Commands for moving by message in Tree and the unthreaded list.")

(defconst emacsvox-notmuch--tree-thread-commands
  '(notmuch-tree-next-thread notmuch-tree-prev-thread
    notmuch-tree-outline-next-thread notmuch-tree-outline-previous-thread)
  "Commands that can move within Tree, open a new tree or leave the list.")

(defvar emacsvox-notmuch--previous-tree nil
  "Standalone Tree searching for a previous thread from below the first row.")

(defun emacsvox-notmuch--previous-thread-result (found)
  "Keep FOUND or count a successful move to the first thread.
Notmuch can return nil at the start of the buffer even after moving.
That would close the list before the first thread could be read."
  (or found
      (and (eq emacsvox-notmuch--previous-tree (current-buffer))
           (bobp) (plist-get (notmuch-tree-get-message-properties) :first))))

(push '(notmuch-tree-prev-thread-in-tree :filter-return emacsvox-notmuch--previous-thread-result)
      emacsvox-notmuch--advice)

(defun emacsvox--advice-notmuch-tree-move-around (original &rest arguments)
  "Report the row reached by ORIGINAL or the boundary that stopped it."
  (let ((command ems--interactive-fn-name))
    (if (not (and (or (memq command emacsvox-notmuch--tree-message-commands)
                      (memq command emacsvox-notmuch--tree-thread-commands))
                  (ems-interactive-p command)))
        (apply original arguments)
      (let ((tree (current-buffer))
            (emacsvox-notmuch--previous-tree
             (and (memq command '(notmuch-tree-prev-thread notmuch-tree-outline-previous-thread))
                  (> (line-beginning-position) (point-min))
                  (not (buffer-live-p (bound-and-true-p notmuch-tree-parent-buffer)))
                  (current-buffer)))
            (kind (emacsvox-notmuch--view-kind))
            (row (line-beginning-position))
            (can-open (and (memq command '(notmuch-tree-outline-next
                                          notmuch-tree-outline-previous))
                           (fboundp 'notmuch-tree-outline--message-open-p)
                           (not (notmuch-tree-outline--message-open-p)))))
        (prog1 (apply original arguments)
          ;; A prefix can quit Tree.  Outline navigation can open the
          ;; current message without moving to another line.
          (cond
           ((and (memq command emacsvox-notmuch--tree-thread-commands)
                 (eq major-mode 'notmuch-tree-mode))
            (emacsvox-notmuch--tree-entry))
           ((not (eq tree (current-buffer)))
            (emacsvox-notmuch--close-feedback kind))
           ((not (notmuch-tree-get-message-properties))
            (emacsvox-notmuch--tree-end-feedback))
           ((and (= row (line-beginning-position))
                 (not (and can-open (notmuch-tree-outline--message-open-p))))
            (emacsvox-notmuch--search-boundary-feedback
             (if (memq command '(notmuch-tree-prev-message
                                 notmuch-tree-prev-matching-message
                                 notmuch-tree-outline-previous))
                 'backward 'forward)))
           (t (emacsvox-notmuch--tree-feedback))))))))

(dolist (command (append emacsvox-notmuch--tree-message-commands
                         emacsvox-notmuch--tree-thread-commands))
  (push (list command :around #'emacsvox--advice-notmuch-tree-move-around)
        emacsvox-notmuch--advice))

(emacsvox-notmuch--register-after-group
 '(notmuch-tree-show-message)
 #'emacsvox-notmuch--tree-end-feedback)

(defun emacsvox-notmuch--tree-entry-feedback ()
  "Read the selected row or explain that the new list is empty."
  (if (notmuch-tree-get-message-properties)
      (emacsvox-notmuch--tree-feedback)
    (emacsvox-notmuch--tree-end-feedback)))

(defvar-local emacsvox-notmuch--tree-entry-process nil
  "Notmuch process rendering the Tree view opened interactively.")

(defvar-local emacsvox-notmuch--tree-entry-function nil
  "Optional feedback for the command that opened the pending Tree view.")

(defun emacsvox-notmuch--cancel-tree-entry ()
  "Stop waiting to announce the initially selected Tree row."
  (setq emacsvox-notmuch--tree-entry-process nil
        emacsvox-notmuch--tree-entry-function nil)
  (remove-hook 'pre-command-hook #'emacsvox-notmuch--cancel-tree-entry t)
  (remove-hook 'notmuch-tree-process-exit-functions #'emacsvox-notmuch--finish-tree-entry t))

(defun emacsvox-notmuch--finish-tree-entry (process)
  "Speak the initial Tree row after PROCESS renders the selected view."
  (when (eq process emacsvox-notmuch--tree-entry-process)
    (let ((feedback emacsvox-notmuch--tree-entry-function))
      (emacsvox-notmuch--cancel-tree-entry)
      (when (and (eq (process-status process) 'exit) (zerop (process-exit-status process))
                 (eq (current-buffer) (window-buffer (selected-window)))
                 (not (input-pending-p)))
        (funcall (or feedback #'emacsvox-notmuch--tree-entry-feedback))))))

(defun emacsvox-notmuch--tree-entry (&optional feedback)
  "Read the selected message once the new thread or list is ready.
Use FEEDBACK to combine an archive result with the selected message."
  (when (eq major-mode 'notmuch-tree-mode)
    (if-let* ((process (get-buffer-process (current-buffer))))
        (progn
          (setq emacsvox-notmuch--tree-entry-process process
                emacsvox-notmuch--tree-entry-function feedback)
          (add-hook 'notmuch-tree-process-exit-functions
                    #'emacsvox-notmuch--finish-tree-entry 90 t)
          (add-hook 'pre-command-hook #'emacsvox-notmuch--cancel-tree-entry nil t))
      (funcall (or feedback #'emacsvox-notmuch--tree-entry-feedback)))))

(defun emacsvox-notmuch--tree-from-search (&rest _)
  "Keep the opening Search fields with this process through the last reply."
  (save-match-data
    (when-let* ((fields (emacsvox-notmuch--opening-search-fields
                         (bound-and-true-p notmuch-tree-parent-buffer)
                         (bound-and-true-p notmuch-tree-basic-query))))
      (emacsvox-notmuch--keep-tree-title (buffer-name) (alist-get 'subject fields))
      (when-let* ((process (get-buffer-process (current-buffer)))
                  ((processp process))
                  (table (make-hash-table :test #'equal)))
        (puthash 'search fields table)
        (process-put process 'emacsvox-notmuch--tree-marks (cons (current-buffer) table)))))
  (when (ems-interactive-p 'notmuch-tree-from-search-thread)
    (emacsvox-notmuch--tree-entry)))

(push '(notmuch-tree-from-search-thread :after emacsvox-notmuch--tree-from-search)
      emacsvox-notmuch--advice)

(emacsvox-notmuch--register-after-group
 '(notmuch-tree notmuch-tree-from-search-current-query
   notmuch-tree-from-show-current-query
   notmuch-unthreaded notmuch-unthreaded-from-search-current-query
   notmuch-unthreaded-from-show-current-query)
 #'emacsvox-notmuch--tree-entry)

(defun emacsvox-notmuch--refresh-tree (original &rest args)
  "Keep marks while ORIGINAL refreshes the list or changes layout with ARGS."
  (let ((emacsvox-notmuch--tree-marks (emacsvox-notmuch--collect-tree-marks))
        (title (emacsvox-aural--spoken-buffer-name)))
    (prog1 (apply original args)
      ;; Re-entering Tree mode clears buffer-local protection before
      ;; Notmuch has any rows from which to recover the title.
      (when (and (equal title (buffer-name)) (emacsvox-aural--marked-string-p title)
                 (fboundp 'emacsvox-speak--remember-name))
        (emacsvox-speak--remember-name title))
      (when-let* (emacsvox-notmuch--tree-marks
                  (process (get-buffer-process (current-buffer)))
                  ((processp process)))
        (process-put process 'emacsvox-notmuch--tree-marks emacsvox-notmuch--tree-marks))
      ;; Global refresh and tag undo also call the current view's
      ;; refresh function interactively.  They own their feedback.
      (when (and (or (memq ems--interactive-fn-name
                           '(notmuch-tree-from-unthreaded-current-query
                             notmuch-unthreaded-from-tree-current-query
                             notmuch-tree-toggle-order notmuch-tree-toggle-hide-excluded))
                     (and (eq ems--interactive-fn-name 'notmuch-tree-refresh-view)
                          (memq this-command
                                '(notmuch-tree-refresh-view notmuch-refresh-this-buffer
                                  notmuch-poll-and-refresh-this-buffer))))
                 (ems-interactive-p ems--interactive-fn-name))
        (emacsvox-notmuch--tree-entry)))))

(push '(notmuch-tree-refresh-view :around emacsvox-notmuch--refresh-tree)
      emacsvox-notmuch--advice)

(defun emacsvox-notmuch--tree-line-navigation-p ()
  "Return non-nil during line movement in either Notmuch message list."
  (and (eq major-mode 'notmuch-tree-mode)
       (eq emacsvox-aural-submission-occasion 'navigation)))

(defun emacsvox-notmuch--tree-line-feedback ()
  "Use the selected message's facts for ordinary arrow navigation."
  ;; Line movement supplies a generic focus event.  Let the list identify
  ;; the message and its states or report that we reached a boundary.
  (let ((emacsvox-aural-submission-facts
         (unless (equal emacsvox-aural-submission-facts '(:events (focus-entered)))
           emacsvox-aural-submission-facts)))
    (unless (emacsvox-notmuch--tree-end-feedback)
      (emacsvox-notmuch--tree-feedback))))

(defun emacsvox-notmuch--view-kind ()
  "Return the presentation kind of the current Notmuch view."
  (pcase major-mode
    ('notmuch-hello-mode 'group)
    ('notmuch-search-mode 'search)
    ('notmuch-show-mode 'thread)
    ('notmuch-tree-mode (if (bound-and-true-p notmuch-tree-unthreaded) 'unthreaded 'tree))
    (_ 'other)))

(defun emacsvox-notmuch--open-feedback ()
  "Speak a newly opened Notmuch view."
  (emacsvox-notmuch--submit-text-feedback
   (emacsvox-notmuch-view-facts
    (emacsvox-notmuch--view-kind) 'open 'mail-view-opened)
   'state-change 'open-object
   (emacsvox-notmuch--view-summary)
   'replaceable 'lane))

(defun emacsvox-notmuch--hello-widget-count (widget)
  "Return the displayed result count preceding saved-search WIDGET."
  (when-let* ((start (widget-get widget :from)))
    (save-excursion
      (goto-char start)
      (skip-chars-backward " \t")
      (let* ((end (point))
             (separator notmuch-hello-thousands-separator)
             (number (concat "[0-9]+\\(?:" (regexp-quote separator) "[0-9]\\{3\\}\\)*"))
             (begin (previous-single-char-property-change
                     end 'button nil (line-beginning-position))))
        ;; Each column starts after the preceding widget. Its label may
        ;; itself end in digits.
        (save-restriction
          (narrow-to-region begin end)
          (goto-char (point-min))
          (when (re-search-forward (concat number "\\'") nil t)
            (let ((text (emacsvox-notmuch--bounded-source-substring
                         (match-beginning 0) end "message count")))
              (if (and (not (string-empty-p separator))
                       (string-match-p (concat "\\`" number "\\'") text))
                  (string-replace separator "" text)
                text))))))))

(defun emacsvox-notmuch--hello-label (widget)
  "Read the displayed label of WIDGET under the automatic field limits."
  (let* ((chars emacsvox-notmuch-automatic-field-character-limit)
         (bytes emacsvox-notmuch-automatic-field-byte-limit)
         (limit (when emacsvox-notmuch--automatic-presentation-p
                  (min (or (emacsvox-notmuch--positive-limit chars) most-positive-fixnum)
                       (or (emacsvox-notmuch--positive-limit bytes) most-positive-fixnum)))))
    (if-let* (((widget-get widget :button-overlay))
              ((not (emacsvox-widget--masked-p widget)))
              (button (emacsvox-widget--button-text widget limit)))
        (emacsvox-notmuch--bounded-text (car button) chars bytes "widget label" (cdr button))
      (emacsvox-widget--field-value widget))))

(defun emacsvox-notmuch--hello-widget-summary ()
  "Speak the Notmuch Hello widget at point."
  (when-let* ((widget (widget-at (point))))
    (let* ((label (emacsvox-notmuch--prepare-field-text
                   (emacsvox-notmuch--hello-label widget) "widget label"))
           (search-field (and (eq (widget-type widget) 'editable-field)
                              (eq (widget-get widget :action) 'notmuch-hello-search)))
           (count
            (and
             (widget-get widget :notmuch-search-terms)
             (emacsvox-notmuch--hello-widget-count widget)))
           (summary
            (cond
             (search-field (if label (concat "Search field, " label) "Search field"))
             ((null label) nil)
             (count
              (format
               "%s, %s %s"
               label count
               (if (string= count "1") "message" "messages")))
             ((eq (widget-type widget) 'push-button)
              (format "%s button" label))
             ((eq (widget-type widget) 'link)
              (format "%s link" label))
             (t label))))
      (when summary
        (emacsvox-notmuch--submit-text-feedback
         (append (if search-field '(:role field)
                   (list :role 'message-part :message-part-kind
                         (if (eq (widget-type widget) 'link) 'link 'button)))
                 '(:mail-action-kind select :events (focus-entered)))
         'navigation 'item summary)))))

(defun emacsvox-notmuch--hello-widget-navigation-around
    (target original arguments)
  "Speak Notmuch Hello widgets reached by TARGET.
Call ORIGINAL once with ARGUMENTS and preserve its result."
  (if (and
       (eq major-mode 'notmuch-hello-mode)
       (ems-interactive-p target))
      (let ((result (apply original arguments)))
        (emacsvox-notmuch--hello-widget-summary)
        result)
    (apply original arguments)))

(defun emacsvox--advice-widget-forward-notmuch-around (original &rest arguments)
  "Speak the Notmuch Hello widget reached by `widget-forward'."
  (emacsvox-notmuch--hello-widget-navigation-around
   'widget-forward original arguments))

(defun emacsvox--advice-widget-backward-notmuch-around (original &rest arguments)
  "Speak the Notmuch Hello widget reached by `widget-backward'."
  (emacsvox-notmuch--hello-widget-navigation-around
   'widget-backward original arguments))

(push
 '(widget-forward :around emacsvox--advice-widget-forward-notmuch-around)
 emacsvox-notmuch--advice)

(push
 '(widget-backward :around emacsvox--advice-widget-backward-notmuch-around)
 emacsvox-notmuch--advice)

(emacsvox-notmuch--register-after-group
 '(notmuch notmuch-hello notmuch-hello-update)
 #'emacsvox-notmuch--open-feedback)

(defun emacsvox-notmuch--close-feedback (kind &optional text)
  "Announce where closing KIND left focus, using TEXT for a list boundary."
  (emacsvox-notmuch--submit-text-feedback
   (emacsvox-notmuch-view-facts kind 'close 'mail-view-closed)
   'state-change 'close-object (or text (emacsvox-speak--destination-text)) 'urgent))

(defun emacsvox--advice-notmuch-quit-around (original &rest arguments)
  "Announce the view or preview that ORIGINAL actually closed."
  (let ((command ems--interactive-fn-name))
    (if (not (and (memq command '(notmuch-bury-or-kill-this-buffer notmuch-tree-quit))
                  (ems-interactive-p command)))
        (apply original arguments)
      (let ((source (current-buffer))
            (kind (emacsvox-notmuch--view-kind))
            (preview (and (eq major-mode 'notmuch-tree-mode)
                          (window-live-p notmuch-tree-message-window)
                          notmuch-tree-message-window)))
        (prog1 (apply original arguments)
          (cond
           ((not (eq source (current-buffer)))
            (emacsvox-notmuch--close-feedback kind))
           ((and preview (not (window-live-p preview)))
            (if (notmuch-tree-get-message-properties)
                (emacsvox-notmuch--tree-feedback 'closed-preview)
              (emacsvox-notmuch--close-feedback kind "End of search results")))
           (t
            (emacsvox-notmuch--submit-text-feedback
             (emacsvox-notmuch-view-facts kind 'close 'operation-failed)
             'state-change nil "Buffer still open" 'urgent))))))))

(dolist (command '(notmuch-bury-or-kill-this-buffer notmuch-tree-quit))
  (push (list command :around #'emacsvox--advice-notmuch-quit-around)
        emacsvox-notmuch--advice))

(defun emacsvox-notmuch--prefer-unread-message ()
  "Select the first open, matching unread message in thread order.
Keep Notmuch's initial position when no such message exists.  Inspecting
messages does not change their read state."
  (when (eq major-mode 'notmuch-show-mode)
    (when-let* ((position
                 (catch 'unread
                   (notmuch-show-mapc
                    (lambda ()
                      (let ((message (notmuch-show-get-message-properties)))
                        (when (and (plist-get message :match)
                                   (plist-get message :message-visible)
                                   (member "unread" (plist-get message :tags)))
                          (throw 'unread (point))))))
                   nil)))
      (goto-char position))))

;; This landing point also runs when another Show command opens a thread.
;; Refreshes that restore a saved position take a separate Notmuch path.
(push '(notmuch-show-goto-first-wanted-message :after emacsvox-notmuch--prefer-unread-message)
      emacsvox-notmuch--advice)

(defun emacsvox-notmuch--show-feedback ()
  "Speak the selected message in a newly opened thread."
  (when (eq major-mode 'notmuch-show-mode)
    (let* ((part (emacsvox-notmuch--move-to-message-body))
           (message (notmuch-show-get-message-properties)))
      (emacsvox-notmuch--submit-show-message
       message (emacsvox-notmuch--landing-description part)
       (emacsvox-notmuch-message-facts message 'message-opened)
       'state-change 'open-object 'replaceable 'lane))))

(defun emacsvox--advice-emacsvox-speak-line-notmuch-around
    (original &rest arguments)
  "Read the selected Tree message or the visible Show row in folded text.
Physical line motion can leave point at the start of an invisible quote
whose final newline precedes the next message's sender.  Preserve point
and folding while presenting the visible row through the core path."
  (cond
   ((and (not (car arguments)) (emacsvox-notmuch--tree-line-navigation-p))
    (emacsvox-notmuch--tree-line-feedback))
   ((and (eq major-mode 'notmuch-show-mode) (invisible-p (point)))
    (save-excursion
      (let ((origin (point)))
        (while (and (< (point) (point-max)) (invisible-p (point)))
          (goto-char (next-char-property-change (point))))
        (when (eobp) (goto-char origin))
        (apply original arguments))))
   (t (apply original arguments))))

(push
 '(emacsvox-speak-line
   :around emacsvox--advice-emacsvox-speak-line-notmuch-around)
 emacsvox-notmuch--advice)

(defun emacsvox--advice-emacsvox-speak-visual-line-notmuch-around
    (original &rest arguments)
  "Speak the selected Tree message during visual-line navigation."
  (if (emacsvox-notmuch--tree-line-navigation-p)
      (emacsvox-notmuch--tree-line-feedback)
    (apply original arguments)))

(push
 '(emacsvox-speak-visual-line
   :around emacsvox--advice-emacsvox-speak-visual-line-notmuch-around)
 emacsvox-notmuch--advice)

(defun emacsvox-notmuch--tree-marked-fields (&optional keys)
  "Collect marked KEYS before the current Tree row opens a message or reply."
  (save-excursion
    (save-restriction
      (widen)
      (let* ((row (notmuch-tree-get-message-properties))
             (ranges (emacsvox-notmuch--search-fields keys))
             (fields (emacsvox-notmuch--marked-fields ranges))
             (repeated (plist-get row :previous-subject)))
        ;; Keep the exact sender when the printed column clips the name.
        (when-let* ((short (alist-get 'authors fields))
                    (from (plist-get (plist-get row :headers) :From))
                    (name (notmuch-tree-clean-address from))
                    ((string-prefix-p short name)))
          (setf (alist-get 'authors fields) (concat short (substring name (length short)))))
        ;; A subject printed as "..." refers to the preceding subject
        ;; within this thread.  Notmuch resets it at each new thread.
        (when-let* (repeated
                    (range (assq 'subject ranges))
                    ((equal "..." (buffer-substring-no-properties (nth 1 range) (nth 2 range)))))
          (while (and (not (plist-get row :first))
                      (equal repeated (plist-get row :previous-subject))
                      (zerop (forward-line -1)))
            (setq row (notmuch-tree-get-message-properties)))
          (when-let* ((subject (alist-get 'subject
                                         (emacsvox-notmuch--marked-fields
                                          (emacsvox-notmuch--search-fields '(subject)))))
                      ((equal repeated subject)))
            (setf (alist-get 'subject fields) subject)))
        fields))))

(defvar notmuch-show-hook)

(defun emacsvox-notmuch--open-tree-message (original &rest arguments)
  "Keep matching fields when ORIGINAL opens one Tree message with ARGUMENTS."
  (if-let* (((eq major-mode 'notmuch-tree-mode))
            (id (plist-get (notmuch-tree-get-message-properties) :id))
            (fields (emacsvox-notmuch--tree-marked-fields)))
      (let ((notmuch-show-hook
             (cons (lambda ()
                     (when (equal id (notmuch-show-get-message-id t))
                       (emacsvox-notmuch--keep-show-fields fields)))
                   notmuch-show-hook)))
        (when-let* ((name (alist-get 'authors fields)))
          (setf (alist-get 'authors fields) (list name)))
        (setf (alist-get 'tags fields)
              (emacsvox-notmuch--marked-items (alist-get 'tags fields) " +"))
        (apply original arguments))
    (apply original arguments)))

(defun emacsvox--advice-notmuch-tree-open-around (original &rest arguments)
  "Open the selected message in a full window with ORIGINAL and ARGUMENTS."
  (prog1 (apply #'emacsvox-notmuch--open-tree-message original arguments)
    (when (ems-interactive-p 'notmuch-tree-show-message-out)
      (emacsvox-notmuch--tree-end-feedback))))

(push '(notmuch-tree-show-message-out :around emacsvox--advice-notmuch-tree-open-around)
      emacsvox-notmuch--advice)

(defun emacsvox--advice-notmuch-tree-preview-around (original &rest arguments)
  "Keep the list view while ORIGINAL opens a message in a separate pane."
  (let ((emacsvox-notmuch--preview-view (emacsvox-notmuch--view-kind)))
    (prog1 (apply #'emacsvox-notmuch--open-tree-message original arguments)
      (when (ems-interactive-p 'notmuch-tree-show-message-in)
        (emacsvox-notmuch--tree-end-feedback)))))

(push '(notmuch-tree-show-message-in :around emacsvox--advice-notmuch-tree-preview-around)
      emacsvox-notmuch--advice)

(defun emacsvox--advice-notmuch-show-result (buffer)
  "Announce BUFFER when Show or an explicit Tree command opens it."
  (when (and (buffer-live-p buffer)
             (memq ems--interactive-fn-name
                   '(notmuch-show notmuch-tree-show-message
                     notmuch-tree-show-message-in notmuch-tree-show-message-out))
             (ems-interactive-p ems--interactive-fn-name))
    ;; In split view this runs in the message pane before Tree regains focus.
    (with-current-buffer buffer (emacsvox-notmuch--show-feedback)))
  buffer)

(push '(notmuch-show :filter-return emacsvox--advice-notmuch-show-result)
      emacsvox-notmuch--advice)

(defun emacsvox-notmuch--empty-search-p ()
  "Return non-nil for a completed search containing only the end marker."
  ;; An empty buffer can still be waiting for the first batch.
  (save-excursion
    (goto-char (point-min))
    (and (not (notmuch-search-get-result))
         (looking-at-p "End of search results\\.\n\\'"))))

(defun emacsvox-notmuch--current-search-thread-id ()
  "Return the thread ID of the Notmuch search result at point."
  (plist-get (notmuch-search-get-result) :thread))

(defun emacsvox-notmuch--search-boundary-feedback (direction)
  "Announce the Notmuch search boundary reached in DIRECTION."
  (emacsvox-notmuch--submit-text-feedback
   (emacsvox-notmuch-view-facts
    (if (eq major-mode 'notmuch-tree-mode) (emacsvox-notmuch--view-kind) 'search)
    'select 'operation-failed)
   'navigation 'warn-user
   (cond
    ((emacsvox-notmuch--empty-search-p) "No search results")
    ((eq direction 'forward) "End of search results")
    (t "Beginning of search results"))))

(defun emacsvox-notmuch--navigation-feedback ()
  "Speak the first or last result, or report an empty search."
  (if (emacsvox-notmuch--empty-search-p)
      (emacsvox-notmuch--search-boundary-feedback 'forward)
    (emacsvox-notmuch-speak-search-result)))

(emacsvox-notmuch--register-after-group
 '(notmuch-search-first-thread
   notmuch-search-last-thread)
 #'emacsvox-notmuch--navigation-feedback)

(defun emacsvox--advice-notmuch-search-show-thread-around (original &rest arguments)
  "Read the thread opened by ORIGINAL or report the boundary on every attempt."
  (cond
   ((not (ems-interactive-p 'notmuch-search-show-thread))
    (apply original arguments))
   ((notmuch-search-get-result)
    (prog1 (apply original arguments)
      (emacsvox-notmuch--show-feedback)))
   (t
    (let* ((search (current-buffer))
           (outer (bound-and-true-p emacsvox--message-presenter))
           (emacsvox--message-presenter
            (lambda (args value)
              (or (and (eq search (current-buffer))
                       (equal args '("End of search results.")))
                  (and outer (funcall outer args value))))))
      (prog1 (apply original arguments)
        (emacsvox-notmuch--search-boundary-feedback 'forward))))))

(push '(notmuch-search-show-thread
        :around emacsvox--advice-notmuch-search-show-thread-around)
      emacsvox-notmuch--advice)

(defun emacsvox--advice-notmuch-show-next-thread-around (original &rest arguments)
  "Report the thread or search destination reached by ORIGINAL with ARGUMENTS."
  (if (not (and (eq major-mode 'notmuch-show-mode)
                (or (bound-and-true-p emacsvox-notmuch--archive-context)
                    (and (memq ems--interactive-fn-name
                               '(notmuch-show-next-thread notmuch-show-next-thread-show
                                 notmuch-show-previous-thread-show))
                         (ems-interactive-p ems--interactive-fn-name)))))
      (apply original arguments)
    (let* ((parent (bound-and-true-p notmuch-show-parent-buffer))
           (backward (cadr arguments))
           (before (and (buffer-live-p parent)
                        (with-current-buffer parent
                          (emacsvox-notmuch--current-search-thread-id))))
           (outer (bound-and-true-p emacsvox--message-presenter))
           (emacsvox--message-presenter
            (lambda (args value)
              (or (and (eq parent (current-buffer))
                       (equal args '("End of search results.")))
                  (and outer (funcall outer args value)))))
           (result (apply original arguments)))
      (cond
       ;; An archive command includes the destination in its own confirmation.
       ((bound-and-true-p emacsvox-notmuch--archive-context) nil)
       ((and result (eq major-mode 'notmuch-show-mode))
        (emacsvox-notmuch--show-feedback))
       ((and (eq parent (current-buffer)) (eq major-mode 'notmuch-search-mode))
        (let ((after (emacsvox-notmuch--current-search-thread-id)))
          (cond
           ((or (not after) (equal before after))
            (emacsvox-notmuch--search-boundary-feedback
             (if backward 'backward 'forward)))
           ;; When opening a thread fails, keep Notmuch's explanation.
           ((not (car arguments)) (emacsvox-notmuch-speak-search-result))))))
      result)))

(push
 '(notmuch-show-next-thread
   :around emacsvox--advice-notmuch-show-next-thread-around)
 emacsvox-notmuch--advice)

(defun emacsvox-notmuch--search-navigation-around
    (target direction original arguments)
  "Provide boundary-aware search navigation feedback for TARGET.
DIRECTION is `forward' or `backward'.  Call ORIGINAL once with
ARGUMENTS.  Read the selected thread when the selection or page
changes and announce the boundary otherwise."
  (if (and
       (eq major-mode 'notmuch-search-mode)
       (ems-interactive-p target))
      (let ((before-thread
             (emacsvox-notmuch--current-search-thread-id))
            (start (window-start))
            (result (apply original arguments)))
        (when (eq major-mode 'notmuch-search-mode)
          (let ((after-thread
                 (emacsvox-notmuch--current-search-thread-id)))
            (if (and after-thread
                     (or (not (equal before-thread after-thread))
                         (/= start (window-start))))
                (emacsvox-notmuch-speak-search-result)
              (emacsvox-notmuch--search-boundary-feedback direction))))
        result)
    (apply original arguments)))

(defun emacsvox--advice-notmuch-search-next-thread-around
    (original &rest arguments)
  "Provide boundary-aware feedback for `notmuch-search-next-thread'."
  (emacsvox-notmuch--search-navigation-around
   'notmuch-search-next-thread 'forward original arguments))

(defun emacsvox--advice-notmuch-search-previous-thread-around
    (original &rest arguments)
  "Provide boundary-aware feedback for `notmuch-search-previous-thread'."
  (emacsvox-notmuch--search-navigation-around
   'notmuch-search-previous-thread 'backward original arguments))

(defun emacsvox--advice-notmuch-search-page-around (original &rest arguments)
  "Read the destination of a Notmuch search page command."
  (let ((command ems--interactive-fn-name))
    (if (memq command '(notmuch-search-scroll-up notmuch-search-scroll-down))
        (emacsvox-notmuch--search-navigation-around
         command (if (eq command 'notmuch-search-scroll-up) 'forward 'backward)
         original arguments)
      (apply original arguments))))

(dolist (command '(notmuch-search-scroll-up notmuch-search-scroll-down))
  (push (list command :around #'emacsvox--advice-notmuch-search-page-around)
        emacsvox-notmuch--advice))

(push
 '(notmuch-search-next-thread
   :around emacsvox--advice-notmuch-search-next-thread-around)
 emacsvox-notmuch--advice)

(push
 '(notmuch-search-previous-thread
   :around emacsvox--advice-notmuch-search-previous-thread-around)
 emacsvox-notmuch--advice)

(defun emacsvox-notmuch--show-navigation-feedback ()
  "Select and speak the Notmuch message body reached by navigation."
  (emacsvox-notmuch--speak-landed-message nil (emacsvox-notmuch--move-to-message-body)))

(defun emacsvox-notmuch--end-of-thread-feedback ()
  "Announce the end of the current thread."
  (emacsvox-notmuch--submit-text-feedback
   (emacsvox-notmuch-thread-facts 'select 'focus-entered)
   'navigation 'select-object "End of thread"))

(defun emacsvox-notmuch--beginning-of-thread-feedback ()
  "Announce the beginning of the current thread."
  (emacsvox-notmuch--submit-text-feedback
   (emacsvox-notmuch-thread-facts 'select 'focus-entered)
   'navigation 'select-object "Beginning of thread"))

(defun emacsvox-notmuch--show-navigation-around (target original arguments backward)
  "Run ORIGINAL with ARGUMENTS and speak the message reached by TARGET.
BACKWARD means to start from the top of the current message."
  (if (not (and (eq major-mode 'notmuch-show-mode) (ems-interactive-p target)))
      (apply original arguments)
    (let* ((origin (point-marker))
           (buffer (current-buffer))
           (window (and (eq buffer (window-buffer)) (selected-window)))
           (start (and window (copy-marker (window-start window))))
           (vscroll (and window (window-vscroll window t)))
           (parent (and (car arguments) (bound-and-true-p notmuch-show-parent-buffer)))
           (before-id (emacsvox-notmuch--current-show-message-id)))
      (when backward (notmuch-show-move-to-message-top))
      (let ((result (apply original arguments)))
        ;; With a prefix, n and N can close Show and advance in the parent.
        (when (and (eq (current-buffer) parent) (eq major-mode 'notmuch-search-mode))
          (if-let* ((result-at-point (notmuch-search-get-result)))
              (emacsvox-notmuch-speak-search-result result-at-point)
            (emacsvox-notmuch--search-boundary-feedback 'forward)))
        (when (eq major-mode 'notmuch-show-mode)
          ;; Open-message commands can finish at the physical buffer boundary
          ;; on a closed message when there is no further open one.
          (if (and (eq buffer (current-buffer))
                   (or (equal before-id (emacsvox-notmuch--current-show-message-id))
                       (and (eq target 'notmuch-show-next-open-message) (null result))
                       (and (eq target 'notmuch-show-previous-open-message)
                            (not (notmuch-show-message-visible-p)))))
              (progn
                (goto-char origin)
                (when (and (window-live-p window) (eq buffer (window-buffer window)))
                  (set-window-start window start t)
                  (set-window-vscroll window vscroll t))
                (if backward
                    (emacsvox-notmuch--beginning-of-thread-feedback)
                  (emacsvox-notmuch--end-of-thread-feedback)))
            (emacsvox-notmuch--show-navigation-feedback)))
        result))))

(defun emacsvox--advice-notmuch-show-next-message-around
    (original &rest arguments)
  "Provide state-aware feedback for `notmuch-show-next-message'."
  (emacsvox-notmuch--show-navigation-around
   'notmuch-show-next-message original arguments nil))

(defun emacsvox--advice-notmuch-show-next-open-message-around
    (original &rest arguments)
  "Provide state-aware feedback for `notmuch-show-next-open-message'."
  (emacsvox-notmuch--show-navigation-around
   'notmuch-show-next-open-message original arguments nil))

(defun emacsvox--advice-notmuch-show-next-matching-message-around
    (original &rest arguments)
  "Provide state-aware feedback for `notmuch-show-next-matching-message'."
  (emacsvox-notmuch--show-navigation-around
   'notmuch-show-next-matching-message original arguments nil))

(push
 '(notmuch-show-next-message
   :around emacsvox--advice-notmuch-show-next-message-around)
 emacsvox-notmuch--advice)

(push
 '(notmuch-show-next-open-message
   :around emacsvox--advice-notmuch-show-next-open-message-around)
 emacsvox-notmuch--advice)

(push
 '(notmuch-show-next-matching-message
   :around emacsvox--advice-notmuch-show-next-matching-message-around)
 emacsvox-notmuch--advice)

(defun emacsvox--advice-notmuch-show-previous-message-around
    (original &rest arguments)
  "Navigate backward from a body with `notmuch-show-previous-message'."
  (emacsvox-notmuch--show-navigation-around
   'notmuch-show-previous-message original arguments t))

(defun emacsvox--advice-notmuch-show-previous-open-message-around
    (original &rest arguments)
  "Navigate backward from a body with `notmuch-show-previous-open-message'."
  (emacsvox-notmuch--show-navigation-around
   'notmuch-show-previous-open-message original arguments t))

(push
 '(notmuch-show-previous-message
   :around emacsvox--advice-notmuch-show-previous-message-around)
 emacsvox-notmuch--advice)

(push
 '(notmuch-show-previous-open-message
   :around emacsvox--advice-notmuch-show-previous-open-message-around)
 emacsvox-notmuch--advice)

(emacsvox-notmuch--register-after-group
 '(notmuch-show-next-button
   notmuch-show-previous-button)
 #'emacsvox-notmuch--speak-show-button)

(defvar emacsvox-notmuch--observe-part-save nil
  "Function receiving a boolean for each MIME save during a Notmuch command.")

(defun emacsvox--advice-notmuch-part-save-result (file)
  "Report whether the MIME save wrote FILE and return its original result."
  (when emacsvox-notmuch--observe-part-save
    (funcall emacsvox-notmuch--observe-part-save (and file t)))
  file)

(push '(mm-save-part :filter-return emacsvox--advice-notmuch-part-save-result)
      emacsvox-notmuch--advice)

(defun emacsvox-notmuch--marked-part-name (button)
  "Return the full filename on BUTTON if it has a mark or mute."
  (when (and button (eq (button-type button) 'notmuch-show-part-button-type))
    (save-match-data
      (save-excursion
        (save-restriction
          (widen)
          (goto-char (button-start button))
          (let ((case-fold-search nil) (search-spaces-regexp nil))
            (when-let* ((name (plist-get (get-text-property (point) :notmuch-part) :filename))
                        ((not (string-empty-p name)))
                        ((search-forward name (button-end button) t)))
              (emacsvox-notmuch--marked-copy (match-beginning 0) (point)))))))))

(defun emacsvox-notmuch--marked-attachments (message)
  "Collect marked names in the displayed MESSAGE before Notmuch rereads it."
  (save-restriction
    (widen)
    (when-let* ((bounds (emacsvox-notmuch--show-body-bounds message)))
      (save-excursion
        (let (names)
          (dolist (start (emacsvox-notmuch--marked-lines (car bounds) (cdr bounds)))
            (goto-char start)
            (skip-chars-forward " \t" (line-end-position))
            (when-let* ((name (emacsvox-notmuch--marked-part-name (button-at (point)))))
              (push name names)))
          names)))))

(defun emacsvox-notmuch--part-question (prompt names)
  "Keep marks and mutes on copies of NAMES in a MIME question PROMPT."
  (let (copy)
    (dolist (name names)
      (when (and name (not (string-empty-p name)))
        (let ((pos 0))
          (while (setq pos (string-search name prompt pos))
            (unless copy (setq copy (copy-sequence prompt)))
            (pcase-dolist (`(,start ,end ,props) (object-intervals name))
              (emacsvox-notmuch--mark-label
               copy (+ pos start) (+ pos end)
               (plist-get props 'emacsvox-aural--password-source)
               (emacsvox-aural-voice-inaudible-p (plist-get props 'personality))))
            (cl-incf pos (length name))))))
    (or copy prompt)))

(defvar mm-file-name-rewrite-functions)

(defun emacsvox-notmuch--part-prompts (original arguments names)
  "Call ORIGINAL with ARGUMENTS, respecting marked attachment NAMES in prompts."
  (if (not names)
      (apply original arguments)
    (let* ((short (symbol-function 'y-or-n-p))
           (long (symbol-function 'yes-or-no-p))
           (files (mapcar (lambda (name)
                            (substring name (- (length (file-name-nondirectory name)))))
                          names))
           matching
           ;; MIME first strips the directory and then rewrites the name.
           ;; Keep the normal rewrite functions and their order.  Expanding
           ;; the path before the overwrite question drops properties again.
           (mm-file-name-rewrite-functions
            (append (list (lambda (name)
                            (setq matching (seq-filter (lambda (file) (equal file name)) files))
                            (emacsvox-notmuch--part-question name matching)))
                    mm-file-name-rewrite-functions
                    (list (lambda (name)
                            (when matching (push name names))
                            name)))))
      (cl-letf (((symbol-function 'y-or-n-p)
                 (lambda (prompt)
                   (funcall short (emacsvox-notmuch--part-question prompt names))))
                ((symbol-function 'yes-or-no-p)
                 (lambda (prompt)
                   (funcall long (emacsvox-notmuch--part-question prompt names)))))
        (apply original arguments)))))

(defun emacsvox-notmuch--part-action-around
    (target action original arguments &optional button)
  "Confirm what TARGET did to the current part or BUTTON.
Call ORIGINAL once with ARGUMENTS.  When viewing falls back to saving,
use the save result instead of the requested ACTION."
  (if (or emacsvox-notmuch--observe-part-save
          (not (eq ems--interactive-fn-name target)))
      (apply original arguments)
    (let* ((raw (if button (get-text-property (button-start button) :notmuch-part)
                  (ignore-errors (notmuch-show-get-part-properties))))
           (control (or button (and raw (emacsvox-notmuch--part-control raw))))
           (part (emacsvox-notmuch--part-for-feedback raw control))
           (name (emacsvox-notmuch--marked-part-name control))
           (before (and button (button-get button :notmuch-part-hidden)))
           (save-result nil)
           ;; A button may call the view or save command interactively.
           ;; Keep the outer command responsible for one confirmation.
           (emacsvox-notmuch--observe-part-save
            (lambda (written) (setq save-result (if written 'save 'declined))))
           (result (emacsvox-notmuch--part-prompts original arguments (and name (list name))))
           (after (and button (button-get button :notmuch-part-hidden))))
      ;; On the button, consume the generic activation only when the
      ;; part supplies its own result.  A lazy part can lose its hidden
      ;; label and still fall back to a save or a declined overwrite.
      (when (and part (or save-result action (not (eq before after)))
                 (ems-interactive-p target))
        (cond
         (save-result
          (when (eq save-result 'save)
            (emacsvox-notmuch--part-action-feedback 'save part)))
         ;; An inline fallback went into the temporary part buffer,
         ;; which Notmuch discarded before returning from the viewer.
         ((and (eq action 'view) (eq result 'inline))
          (emacsvox-notmuch--submit-text-feedback
           (emacsvox-notmuch-part-facts part 'show 'operation-failed)
           'state-change 'warn-user "No viewer opened. Press dot then s to save"))
         ((not (eq before after))
          (emacsvox-notmuch--part-visibility-feedback after part))
         ((and action (or (eq action 'view) result))
          (emacsvox-notmuch--part-action-feedback action part))))
      result)))

(defun emacsvox--advice-notmuch-show-save-part-around
    (original &rest arguments)
  "Confirm saving the current Notmuch MIME part."
  (emacsvox-notmuch--part-action-around
   'notmuch-show-save-part 'save original arguments))

(defun emacsvox--advice-notmuch-show-view-part-around
    (original &rest arguments)
  "Confirm viewing the current Notmuch MIME part."
  (emacsvox-notmuch--part-action-around
   'notmuch-show-view-part 'view original arguments))

(defun emacsvox--advice-notmuch-show-interactively-view-part-around
    (original &rest arguments)
  "Confirm interactively viewing the current Notmuch MIME part."
  (emacsvox-notmuch--part-action-around
   'notmuch-show-interactively-view-part 'view original arguments))

(defun emacsvox--advice-notmuch-show-choose-mime-of-part-around
    (original &rest arguments)
  "Confirm viewing the current Notmuch part with a chosen MIME type."
  (emacsvox-notmuch--part-action-around
   'notmuch-show-choose-mime-of-part 'view original arguments))

(push
 '(notmuch-show-save-part
   :around emacsvox--advice-notmuch-show-save-part-around)
 emacsvox-notmuch--advice)

(push
 '(notmuch-show-view-part
   :around emacsvox--advice-notmuch-show-view-part-around)
 emacsvox-notmuch--advice)

(push
 '(notmuch-show-interactively-view-part
   :around emacsvox--advice-notmuch-show-interactively-view-part-around)
 emacsvox-notmuch--advice)

(push
 '(notmuch-show-choose-mime-of-part
   :around emacsvox--advice-notmuch-show-choose-mime-of-part-around)
 emacsvox-notmuch--advice)

(defun emacsvox-notmuch--part-visibility-feedback (hidden part)
  "Report whether Notmuch MIME PART is HIDDEN."
  (emacsvox-notmuch--submit-text-feedback
   (append
    (emacsvox-notmuch-part-facts
     part (if hidden 'hide 'show) 'visibility-changed)
    (list :visibility (if hidden 'folded 'expanded)))
   'state-change
   (if hidden 'close-object 'open-object)
   (format "%s %s"
           (emacsvox-notmuch--part-action-object part)
           (if hidden "hidden" "shown"))))

(defun emacsvox-notmuch--toggle-part (original &rest arguments)
  "Keep the marked part label when ORIGINAL redraws it with ARGUMENTS."
  (if-let* ((button (or (car arguments) (button-at (point))))
            ((eq (button-type button) 'notmuch-show-part-button-type))
            (start (button-start button))
            ;; During initial rendering Notmuch has no part here yet.
            ((get-text-property start :notmuch-part))
            (label (button-get button :base-label))
            (offset (string-search label (button-label button))))
      (let* ((before (button-get button :notmuch-part-hidden))
             (beg (+ start offset))
             (end (+ beg (length label)))
             (marked (emacsvox-notmuch--marked-copy beg end))
             (result (unwind-protect (apply original arguments)
                       ;; Rendering a lazy part can fail after the redraw.
                       (when (and marked (<= end (point-max)))
                         (emacsvox-notmuch--restore-copy marked beg end))))
             (hidden (button-get button :notmuch-part-hidden)))
        ;; Return and the configured button action have their own feedback.
        (when (and result (not (eq before hidden))
                   (ems-interactive-p 'notmuch-show-toggle-part-invisibility))
          (emacsvox-notmuch--part-visibility-feedback
           hidden (emacsvox-notmuch--part-at-point button)))
        result)
    (apply original arguments)))

(push '(notmuch-show-toggle-part-invisibility :around emacsvox-notmuch--toggle-part)
      emacsvox-notmuch--advice)

(defun emacsvox--advice-notmuch-show-part-button-default-around
    (original &rest arguments)
  "Confirm the default action on a Notmuch MIME-part button."
  (emacsvox-notmuch--part-action-around
   (if (eq ems--interactive-fn-name 'push-button)
       'push-button 'notmuch-show-part-button-default)
   (pcase notmuch-show-part-button-default-action
     ('notmuch-show-save-part 'save)
     ((or 'notmuch-show-view-part 'notmuch-show-interactively-view-part) 'view))
   original arguments (or (car arguments) (button-at (point)))))

(push
 '(notmuch-show-part-button-default
   :around emacsvox--advice-notmuch-show-part-button-default-around)
 emacsvox-notmuch--advice)

(defvar emacsvox-notmuch--saving-attachments nil
  "During a save, the count from Notmuch's MIME reader or `unknown'.")

(defun emacsvox--advice-notmuch-attachment-count (count)
  "Remember COUNT from the message Notmuch is saving and return it."
  (when (eq emacsvox-notmuch--saving-attachments 'unknown)
    (setq emacsvox-notmuch--saving-attachments count))
  count)

(push '(notmuch-count-attachments :filter-return emacsvox--advice-notmuch-attachment-count)
      emacsvox-notmuch--advice)

(defun emacsvox-notmuch--saved-count (saved)
  "Describe the number of attachments SAVED in this command."
  (format "%d attachment%s saved" saved (if (= saved 1) "" "s")))

(defun emacsvox-notmuch--save-interrupted (err saved)
  "Keep ERR and include any attachments already SAVED."
  (let ((data (cdr err))
        (progress (and (> saved 0) (emacsvox-notmuch--saved-count saved))))
    (signal (car err)
            (cond
             ((not progress) data)
             ((and (null data) (memq 'quit (get (car err) 'error-conditions)))
              (list progress))
             ((and (memq (car err) '(error user-error)) (stringp (car data)))
              (cons (concat (car data) ", " progress) (cdr data)))
             ((memq 'file-error (get (car err) 'error-conditions))
              (append data (list progress)))
             (t data)))))

(defun emacsvox--advice-notmuch-show-save-attachments-around
    (original &rest arguments)
  "Report how many attachments ORIGINAL wrote with ARGUMENTS."
  (if (not (ems-interactive-p 'notmuch-show-save-attachments))
      (apply original arguments)
    ;; Notmuch parses the raw message again.  Count successful MIME
    ;; saves, including those before a refusal or an interrupted prompt.
    (let* ((source (current-buffer))
           (message (ignore-errors (notmuch-show-get-message-properties)))
           (emacsvox-notmuch--saving-attachments 'unknown)
           (saved 0)
           (emacsvox-notmuch--observe-part-save
            (lambda (written) (when written (cl-incf saved))))
           (outer (bound-and-true-p emacsvox--message-presenter))
           (emacsvox--message-presenter
            (lambda (args value)
              (or (and (eq source (current-buffer))
                       (equal args '("Done"))
                       (or (> saved 0) (integerp emacsvox-notmuch--saving-attachments)))
                  (and outer (funcall outer args value)))))
           (result (condition-case err
                       (emacsvox-notmuch--part-prompts
                        original arguments (emacsvox-notmuch--marked-attachments message))
                     ((quit error) (emacsvox-notmuch--save-interrupted err saved)))))
      (when (or (> saved 0) (integerp emacsvox-notmuch--saving-attachments))
        (let* ((empty (and (zerop saved) (eq emacsvox-notmuch--saving-attachments 0)))
               (facts (emacsvox-notmuch-message-facts
                       (list :tags (plist-get message :tags))
                       (when (> saved 0) 'operation-completed))))
          (unless empty
            (setq facts (plist-put facts :states
                                   (append (plist-get facts :states) '(has-attachments)))))
          (emacsvox-notmuch--submit-text-feedback
           (append facts (list :mail-action-kind 'save :mail-attachments-saved saved))
           'state-change
           (cond ((> saved 0) 'save-object) (empty 'select-object))
           (cond ((> saved 0) (emacsvox-notmuch--saved-count saved))
                 (empty "No attachments to save")
                 (t "No attachments saved")))))
      result)))

(push
 '(notmuch-show-save-attachments
   :around emacsvox--advice-notmuch-show-save-attachments-around)
 emacsvox-notmuch--advice)

(defun emacsvox-notmuch--read-page (start end)
  "Speak visible text between START and END.  Return t when a page was read."
  (when (< start end)
    (let* ((emacsvox-notmuch--automatic-presentation-p nil)
           (text (emacsvox-notmuch--bounded-source-range
                  start end "visible page" nil nil)))
      (when (string-match-p "[^[:space:]]" text)
        (emacsvox-notmuch--submit-content
         text '(:role message-part :message-part-kind page
                :mail-action-kind scroll :events (focus-entered))
         'navigation (emacsvox-notmuch--leading-compatibility-actions 'scroll))
        t))))

(defun emacsvox-notmuch--tree-preview-page ()
  "Return the message buffer and visible range when Tree owns the preview."
  (let ((window notmuch-tree-message-window))
    (when (and (window-live-p window)
               (eq (window-buffer window) notmuch-tree-message-buffer))
      (with-current-buffer notmuch-tree-message-buffer
        (list (current-buffer) (window-start window) (window-end window t))))))

(defun emacsvox--advice-notmuch-tree-scroll-around (original &rest arguments)
  "Read the part of the preview exposed by ORIGINAL or the row reached."
  (let ((command ems--interactive-fn-name))
    (if (not (and (memq command '(notmuch-tree-scroll-or-next
                                  notmuch-tree-scroll-message-window-back))
                  (ems-interactive-p command)))
        (apply original arguments)
      (let ((before (emacsvox-notmuch--tree-preview-page))
            (row (line-beginning-position)))
        (prog1 (apply original arguments)
          (let ((after (emacsvox-notmuch--tree-preview-page))
                (emacsvox-notmuch--preview-view (emacsvox-notmuch--view-kind)))
            (cond
             ((/= row (line-beginning-position))
              (emacsvox-notmuch--tree-entry-feedback))
             ((not before)
              (emacsvox-notmuch--submit-text-feedback
               (emacsvox-notmuch-view-facts
                (emacsvox-notmuch--view-kind) 'scroll 'operation-failed)
               'navigation nil "No message window"))
             ((eq (car before) (car after))
              (pcase-let ((`(,buffer ,start ,end) after))
                (cond
                 ((< start (cadr before))
                  (with-current-buffer buffer
                    (emacsvox-notmuch--read-page start (min end (cadr before)))))
                 ((> end (caddr before))
                  (with-current-buffer buffer
                    (emacsvox-notmuch--read-page (max start (caddr before)) end)))
                 ((eq command 'notmuch-tree-scroll-message-window-back)
                  (emacsvox-notmuch--submit-text-feedback
                   '(:role message-part :message-part-kind page
                     :mail-action-kind scroll :events (operation-failed))
                   'navigation nil "Beginning of message"))
                 (t (emacsvox-notmuch--tree-end-feedback))))))))))))

(dolist (command '(notmuch-tree-scroll-or-next notmuch-tree-scroll-message-window-back))
  (push (list command :around #'emacsvox--advice-notmuch-tree-scroll-around)
        emacsvox-notmuch--advice))

(defun emacsvox-notmuch--read-opening-page ()
  "Read the remainder of a newly selected message's first screen once."
  (pcase (prog1 emacsvox-notmuch--opening-page
           (setq emacsvox-notmuch--opening-page nil))
    (`(,landing . ,start)
     (when (and (= landing (point)) (< landing start))
       (emacsvox-notmuch--read-page
        (max start (window-start))
        (min (cdr (notmuch-show-message-extent)) (window-end nil t)))))))

(defun emacsvox-notmuch--show-reading-around (target original arguments)
  "Read the opening screen or report where ORIGINAL takes interactive TARGET."
  (cond
   ((not (eq target ems--interactive-fn-name)) (apply original arguments))
   ((and (not (eq target 'notmuch-show-rewind)) (emacsvox-notmuch--read-opening-page))
    (ems-interactive-p target)
    nil)
   (t
    (setq emacsvox-notmuch--opening-page nil)
    (let ((before-message (emacsvox-notmuch--current-show-message-id))
          (result (apply original arguments)))
      (when (and (ems-interactive-p target) (eq major-mode 'notmuch-show-mode))
        (cond
         ((not (equal before-message (emacsvox-notmuch--current-show-message-id)))
          (emacsvox-notmuch--show-navigation-feedback))
         ((and (eq target 'notmuch-show-advance) (eobp))
          (emacsvox-notmuch--submit-text-feedback
           (emacsvox-notmuch-thread-facts 'select 'focus-entered)
           'navigation 'select-object "End of thread"))
         (t (emacsvox-notmuch--read-page (window-start) (window-end nil t)))))
      result))))

(defun emacsvox--advice-notmuch-show-advance-around
    (original &rest arguments)
  "Provide state-aware reading feedback around Show advance."
  (emacsvox-notmuch--show-reading-around
   'notmuch-show-advance original arguments))

(defun emacsvox--advice-notmuch-show-rewind-around
    (original &rest arguments)
  "Provide state-aware reading feedback around Show rewind."
  (emacsvox-notmuch--show-reading-around
   'notmuch-show-rewind original arguments))

(push
 '(notmuch-show-advance
   :around emacsvox--advice-notmuch-show-advance-around)
 emacsvox-notmuch--advice)

(push
 '(notmuch-show-rewind
   :around emacsvox--advice-notmuch-show-rewind-around)
 emacsvox-notmuch--advice)

(defun emacsvox--advice-notmuch-show-advance-and-archive-around
    (original &rest arguments)
  "Provide reading or archive feedback for the Space-bound command."
  (let ((at-thread-end
         (and (eq major-mode 'notmuch-show-mode) (eobp))))
    (if at-thread-end
        (emacsvox-notmuch--archive-state-around
         'notmuch-show-advance-and-archive
         'thread original arguments t nil)
      (emacsvox-notmuch--show-reading-around
       'notmuch-show-advance-and-archive original arguments))))

(push
 '(notmuch-show-advance-and-archive
   :around emacsvox--advice-notmuch-show-advance-and-archive-around)
 emacsvox-notmuch--advice)

(defun emacsvox-notmuch--header-visibility-feedback ()
  "Report visible headers or the setting for the next message opening."
  (let* ((message (notmuch-show-get-message-properties))
         (open (plist-get message :message-visible))
         (enabled (plist-get message :headers-visible))
         (headers (plist-get message :headers-overlay)))
    (when (and (overlayp headers) (overlay-buffer headers))
      ;; Notmuch can leave the only header outside the folding overlay.
      (if (= (overlay-start headers) (overlay-end headers))
          (emacsvox-notmuch--submit-text-feedback
           '(:role message-part :message-part-kind header
             :mail-action-kind modify :events (state-changed))
           'state-change nil "No additional headers")
        (emacsvox-notmuch--submit-text-feedback
         (list :role 'message-part :message-part-kind 'header
               :mail-action-kind (if enabled 'show 'hide)
               :events (if open '(visibility-changed) '(state-changed))
               :visibility (if (and open enabled) 'expanded 'folded))
         'state-change
         (if open
             (if enabled 'open-object 'close-object)
           (if enabled 'on 'off))
         (if open
             (if enabled "Headers shown" "Headers hidden")
           (if enabled "Headers on when opened" "Headers off when opened")))))))

(emacsvox-notmuch--register-after-group
 '(notmuch-show-toggle-visibility-headers)
 #'emacsvox-notmuch--header-visibility-feedback)

(defun emacsvox-notmuch--show-visibility-feedback ()
  "Indicate whether the current Notmuch message body is visible."
  (let* ((message (notmuch-show-get-message-properties))
         (visible (plist-get message :message-visible))
         (facts
          (append
           (emacsvox-notmuch-message-facts message 'visibility-changed)
           (list
            :mail-action-kind (if visible 'show 'hide)
            :visibility (if visible 'expanded 'folded)))))
    (if visible
        (emacsvox-notmuch--submit-show-message
         message nil facts 'state-change 'open-object)
      (emacsvox-notmuch--submit-text-feedback
       facts 'state-change 'close-object nil))))

(emacsvox-notmuch--register-after-group
 '(notmuch-show-toggle-message)
 #'emacsvox-notmuch--show-visibility-feedback)

(defun emacsvox-notmuch--show-thread-visibility-state ()
  "Return the current Show thread's total and visible message counts."
  (let ((count 0)
        (visible 0))
    (notmuch-show-mapc
     (lambda ()
       (cl-incf count)
       (when
           (plist-get
            (notmuch-show-get-message-properties) :message-visible)
         (cl-incf visible))))
    (list :count count :visible visible)))

(defun emacsvox-notmuch--show-all-visibility-feedback (open-p)
  "Report whether all Show messages reached requested visibility OPEN-P."
  (let* ((state (emacsvox-notmuch--show-thread-visibility-state))
         (count (plist-get state :count))
         (visible (plist-get state :visible))
         (expected-visible (if open-p count 0))
         (complete (and (> count 0) (= visible expected-visible))))
    (if complete
        (emacsvox-notmuch--submit-text-feedback
         (append
          (emacsvox-notmuch-thread-facts
           (if open-p 'show 'hide) nil)
          (list :visibility (if open-p 'expanded 'folded)))
         'state-change
         (if open-p 'open-object 'close-object)
         (format
          "%s all %d %s"
          (if open-p "Opened" "Closed")
          count
          (if (= count 1) "message" "messages")))
      (emacsvox-notmuch--submit-text-feedback
       (emacsvox-notmuch-thread-facts
        (if open-p 'show 'hide) 'operation-failed)
       'state-change 'warn-user
       (if (zerop count)
           "No messages in thread"
         (format
          "Message visibility incomplete: %d of %d messages open"
          visible count))))))

(defun emacsvox--advice-notmuch-show-open-or-close-all-after (&rest _)
  "Report thread-scoped visibility after opening or closing all messages."
  (when (ems-interactive-p 'notmuch-show-open-or-close-all)
    (emacsvox-notmuch--show-all-visibility-feedback
     (not current-prefix-arg))))

(push
 '(notmuch-show-open-or-close-all
   :after emacsvox--advice-notmuch-show-open-or-close-all-after)
 emacsvox-notmuch--advice)

(require 'emacsvox-notmuch-operations)

(push '(notmuch-mua-reply :around emacsvox-notmuch--reply)
      emacsvox-notmuch--advice)

(defun emacsvox-notmuch--register-direct-tag-group (targets)
  "Register actual-state tag feedback around direct TARGETS."
  (dolist (target targets)
    (let ((advice-function
           (intern (format "emacsvox--advice-%s-around" target))))
      (eval
       `(defun ,advice-function (original &rest arguments)
          ,(format "Report actual tag changes made by `%s'." target)
          (emacsvox-notmuch--direct-tag-state-around
           ',target original arguments)))
      (push (list target :around advice-function) emacsvox-notmuch--advice))))

(emacsvox-notmuch--register-direct-tag-group
 '(notmuch-search-tag
   notmuch-search-add-tag
   notmuch-search-remove-tag
   notmuch-search-tag-all))

(emacsvox-notmuch--register-direct-tag-group
 '(notmuch-tree-tag notmuch-tree-add-tag notmuch-tree-remove-tag notmuch-tree-tag-thread))

(emacsvox-notmuch--register-direct-tag-group
 '(notmuch-show-tag
   notmuch-show-add-tag
   notmuch-show-remove-tag
   notmuch-show-tag-all))

(push
 '(notmuch-tag-undo :around emacsvox--advice-notmuch-tag-undo-around)
 emacsvox-notmuch--advice)

(push
 '(notmuch-show-mark-read
   :around emacsvox--advice-notmuch-show-mark-read-around)
 emacsvox-notmuch--advice)

(defun emacsvox-notmuch--register-archive-group
    (targets object observe-state)
  "Register archive feedback for TARGETS operating on OBJECT.
When OBSERVE-STATE is non-nil, each target directly changes tags."
  (dolist (target targets)
    (let ((advice-function
           (intern (format "emacsvox--advice-%s-around" target))))
      (eval
       `(defun ,advice-function (original &rest arguments)
          ,(format "Report actual archive state around `%s'." target)
          (emacsvox-notmuch--archive-state-around
           ',target ',object original arguments ,(eq object 'thread)
           ,observe-state)))
      (push (list target :around advice-function) emacsvox-notmuch--advice))))

(emacsvox-notmuch--register-archive-group
 '(notmuch-show-archive-message notmuch-tree-archive-message)
 'message t)

(emacsvox-notmuch--register-archive-group
 '(notmuch-show-archive-message-then-next-or-exit
   notmuch-show-archive-message-then-next-or-next-thread
   notmuch-tree-archive-message-then-next
   notmuch-tree-archive-message-then-next-or-exit)
 'message nil)

(emacsvox-notmuch--register-archive-group
 '(notmuch-show-archive-thread notmuch-tree-archive-thread)
 'thread t)

(emacsvox-notmuch--register-archive-group
 '(notmuch-show-archive-thread-then-next
   notmuch-show-archive-thread-then-exit
   notmuch-tree-archive-thread-then-next
   notmuch-tree-archive-thread-then-exit)
 'thread nil)

(push
 '(notmuch-search-archive-thread
   :around emacsvox--advice-notmuch-search-archive-thread-around)
 emacsvox-notmuch--advice)

(require 'emacsvox-notmuch-events)

(push '(notmuch-show--insert-part-text/html-shr
        :around emacsvox-notmuch--render-html-quotations)
      emacsvox-notmuch--advice)

(push
 '(notmuch-poll
   :around emacsvox--advice-notmuch-poll-around)
 emacsvox-notmuch--advice)

(push
 '(notmuch-search
   :around emacsvox--advice-notmuch-search-around)
 emacsvox-notmuch--advice)

(push
 '(notmuch-search-process-filter
   :after emacsvox--advice-notmuch-search-process-filter-after)
 emacsvox-notmuch--advice)

(push
 '(notmuch-start-notmuch-sentinel
   :around emacsvox--advice-notmuch-start-notmuch-sentinel-around)
 emacsvox-notmuch--advice)

(push
 '(notmuch-search-process-sentinel
   :after emacsvox--advice-notmuch-search-process-sentinel-after)
 emacsvox-notmuch--advice)

(defun emacsvox-notmuch--install-advice ()
  "Install advice for Notmuch features loaded so far."
  (dolist (entry emacsvox-notmuch--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target where function
                    '((name . emacsvox-notmuch)))))))

(dolist (feature
         '(notmuch notmuch-hello notmuch-lib notmuch-mua notmuch-search notmuch-show
           notmuch-tag notmuch-tree outline))
  (eval `(with-eval-after-load ',feature
           (emacsvox-notmuch--install-advice))))

(with-eval-after-load 'notmuch
  (define-key
   notmuch-search-mode-map (kbd "<down>") #'notmuch-search-next-thread)
  (define-key
   notmuch-search-mode-map (kbd "<up>") #'notmuch-search-previous-thread)
  (define-key
   notmuch-search-mode-map (kbd "M-<") #'notmuch-search-first-thread)
  (define-key
   notmuch-search-mode-map (kbd "M->") #'notmuch-search-last-thread)
  (define-key
   notmuch-search-mode-map (kbd "C-c C-p")
   #'emacsvox-notmuch-speak-search-details))

(with-eval-after-load 'notmuch-show
  (add-hook 'notmuch-show-mode-hook #'emacsvox-notmuch--watch-show-title)
  (add-hook 'notmuch-show-hook #'emacsvox-notmuch--inherit-search-marks)
  (define-key notmuch-show-mode-map (kbd "J") #'emacsvox-notmuch-toggle-quotation)
  (define-key notmuch-show-mode-map (kbd "C-c C-q")
              #'emacsvox-notmuch-toggle-quotations)
  (define-key notmuch-show-mode-map [remap notmuch-show-toggle-message]
              #'emacsvox-notmuch--activate-part-row-or-toggle-message)
  ;; SHR's text keymap otherwise overrides only forward Tab navigation.
  (define-key notmuch-show-mode-map [remap shr-next-link]
              #'notmuch-show-next-button)
  (define-key notmuch-show-mode-map [remap shr-previous-link]
              #'notmuch-show-previous-button)
  (define-key notmuch-show-mode-map [remap forward-button]
              #'notmuch-show-next-button)
  (define-key notmuch-show-mode-map [remap backward-button]
              #'notmuch-show-previous-button)
  (define-key
   notmuch-show-mode-map (kbd "C-c C-p")
   #'emacsvox-notmuch-speak-show-position))

(provide 'emacsvox-notmuch)
;;;  end of file

                                        ; 
                                        ; 
                                        ;

;;; emacsvox-notmuch.el ends here

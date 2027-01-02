;;; emacsvox-notmuch-operations.el --- Notmuch tag and archive outcomes -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Bart Bunting
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Bart Bunting <bart@ursys.com.au>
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

;; Notmuch tag and archive outcomes.
;; Load through `emacsvox-notmuch'.  The facade owns activation.

;;; Code:

(require 'cl-lib)

;; Cross-module declarations.
(declare-function emacsvox-notmuch--leading-compatibility-actions "emacsvox-notmuch" (icon))
(declare-function emacsvox-notmuch--move-to-message-body "emacsvox-notmuch-show" ())
(declare-function emacsvox-notmuch--prepare-field-text "emacsvox-notmuch" (value label &optional transform))
(declare-function emacsvox-notmuch--status-compatibility-actions "emacsvox-notmuch" (result status-icons occasion &optional include-attachments))
(declare-function emacsvox-notmuch--submit-content "emacsvox-notmuch" (text facts occasion compatibility-actions &optional delivery-policy interruption-policy))
(declare-function emacsvox-notmuch--submit-text-feedback "emacsvox-notmuch" (facts occasion icon text &optional delivery-policy interruption-policy))
(declare-function emacsvox-notmuch--view-summary "emacsvox-notmuch" nil)
(declare-function emacsvox-notmuch-format-search-result "emacsvox-notmuch-search" (result))
(declare-function emacsvox-notmuch-format-part "emacsvox-notmuch-show" (part))
(declare-function emacsvox-notmuch-format-show-message "emacsvox-notmuch-show" (message))
(declare-function emacsvox-notmuch-message-facts "emacsvox-notmuch" (message &optional event))
(defvar emacsvox-notmuch-search-status-icons)
(defvar emacsvox-notmuch-show-status-icons)
(declare-function emacsvox-notmuch--view-kind "emacsvox-notmuch" ())
(declare-function emacsvox-notmuch-view-facts "emacsvox-notmuch" (kind action event))
(defvar notmuch-archive-tags)
(defvar notmuch-tag-history)
(declare-function notmuch-interactive-region "notmuch-lib" ())
(declare-function notmuch-search-foreach-result "notmuch" (beg end fn))
(declare-function notmuch-search-get-result "notmuch" (&optional pos))
(declare-function notmuch-tag-change-list "notmuch-tag" (tags &optional reverse))
(declare-function notmuch-show-get-message-properties "notmuch-show" ())
(declare-function notmuch-show-mapc "notmuch-show" (function))
(declare-function notmuch-show-move-to-message-top "notmuch-show" ())
(declare-function notmuch-show-get-message-id "notmuch-show" (&optional bare))
(declare-function notmuch-tree-get-message-id "notmuch-tree" (&optional bare))
(declare-function notmuch-tree-get-message-properties "notmuch-tree" ())
(declare-function notmuch-tree-thread-mapcar "notmuch-tree" (function))
(declare-function emacsvox-notmuch--tree-summary "emacsvox-notmuch" (message &optional state))
(declare-function emacsvox-notmuch--tree-entry "emacsvox-notmuch" (&optional feedback))
(declare-function emacsvox-speak--destination-text "emacsvox-speak-status" ())
(declare-function notmuch-search-find-thread-id "notmuch" (&optional bare))
(declare-function message-narrow-to-headers-or-head "message" ())
(declare-function message-tokenize-header "message" (header &optional separator))
(declare-function emacsvox-notmuch--marked-fields "emacsvox-notmuch" (ranges))
(declare-function emacsvox-notmuch--marked-items "emacsvox-notmuch" (text separator))
(declare-function emacsvox-notmuch--show-fields "emacsvox-notmuch-show" (message &optional summary-only))
(declare-function emacsvox-notmuch--marked-body-lines "emacsvox-notmuch-show" (message))
(declare-function emacsvox-notmuch--show-body-bounds "emacsvox-notmuch-show" (message))
(declare-function emacsvox-notmuch--search-fields "emacsvox-notmuch" (&optional fields))
(declare-function emacsvox-notmuch--tree-marked-fields "emacsvox-notmuch" (&optional keys))
(declare-function emacsvox-notmuch--protect-field "emacsvox-notmuch" (text start end))
(declare-function emacsvox-notmuch--marked-copy "emacsvox-notmuch" (beg end))
(declare-function emacsvox-notmuch--mark-label "emacsvox-notmuch" (text beg end mask mute))
(declare-function emacsvox-notmuch--restore-copy "emacsvox-notmuch" (text beg end))
(declare-function emacsvox-speak--remember-name "emacsvox-speak-status" (source))
(declare-function emacsvox-speak--copy-path-masks "emacsvox-speak-status" (target source offset))
;; End cross-module declarations.
(require 'subr-x)
(require 'emacsvox-preamble)
(require 'emacsvox-aural-submission)

(defvar notmuch-mua-cite-function)

(defun emacsvox-notmuch--reply-lines (message)
  "Match marked lines of MESSAGE by their occurrence in the quotation.
Notmuch renders the body again without the part headings shown in Show.
Keep earlier unmarked copies in order until the last marked line."
  (when-let* ((lines (emacsvox-notmuch--marked-body-lines message))
              (bounds (emacsvox-notmuch--show-body-bounds message)))
    (save-excursion
      (let ((copies (make-hash-table :test #'equal)) (number 0))
        (dolist (line lines) (puthash (nth 2 line) nil copies))
        (goto-char (car bounds))
        (while (and lines (< (point) (cdr bounds)))
          (skip-chars-forward " \t" (line-end-position))
          (let* ((text (buffer-substring-no-properties (point) (line-end-position)))
                 (marked (and (= (caar lines) number) (nth 2 (pop lines)))))
            (unless (eq (gethash text copies 'absent) 'absent)
              (push marked (gethash text copies))))
          (cl-incf number)
          (forward-line 1))
        (maphash (lambda (text matches) (puthash text (nreverse matches) copies)) copies)
        copies))))

(defun emacsvox-notmuch--restore-reply-lines (copies)
  "Restore COPIES in the raw body from point before Message adds quote prefixes."
  (while (and (< (point) (point-max)) (> (hash-table-count copies) 0))
    (skip-chars-forward " \t" (line-end-position))
    (let* ((end (line-end-position))
           (text (buffer-substring-no-properties (point) end)))
      (when-let* ((matches (gethash text copies)))
        (emacsvox-notmuch--restore-copy (car matches) (point) end)
        (if (cdr matches) (puthash text (cdr matches) copies)
          (remhash text copies))))
    (forward-line 1)))

(defun emacsvox-notmuch--reply-fields (query duplicate)
  "Get marked text from the message or thread selected by QUERY and DUPLICATE."
  (save-restriction
    (widen)
    (pcase major-mode
      ('notmuch-show-mode
       (when (and (or (get-text-property (point) :notmuch-message-extent)
                      (and (eobp) (not (bobp))
                           (get-text-property (1- (point)) :notmuch-message-extent)))
                  (equal query (notmuch-show-get-message-id))
                  (equal (or duplicate 1)
                         (or (plist-get (notmuch-show-get-message-properties) :duplicate) 1)))
         (let* ((message (notmuch-show-get-message-properties))
                (fields (emacsvox-notmuch--marked-fields (emacsvox-notmuch--show-fields message)))
                (lines (emacsvox-notmuch--reply-lines message)))
           (when lines (push (cons 'body lines) fields))
           fields)))
      ('notmuch-tree-mode
       (when (equal query (notmuch-tree-get-message-id))
         (let ((fields (emacsvox-notmuch--tree-marked-fields '(authors subject))))
           (when-let* ((name (assq 'authors fields))) (setcar name 'from))
           fields)))
      ('notmuch-search-mode
       (when (equal query (notmuch-search-find-thread-id))
         (let* ((fields (emacsvox-notmuch--marked-fields
                         (emacsvox-notmuch--search-fields '(authors subject))))
                (names (emacsvox-notmuch--marked-items (alist-get 'authors fields) ", *")))
           (dolist (name names fields) (push (cons 'from name) fields))))))))

(defun emacsvox-notmuch--reply-title (beg end)
  "Protect the recipient in the draft title using the To field from BEG to END."
  (when (fboundp 'emacsvox-speak--remember-name)
    (let ((name (emacsvox-aural--source-name nil t)))
      (when (string-match " to \\(.+\\)\\*\\(?:<[0-9]+>\\)?\\'" name)
        (let* ((offset (match-beginning 1))
               (label (emacsvox-notmuch--protect-field (match-string 1 name) beg end)))
          (when (emacsvox-aural--marked-string-p label)
            (emacsvox-speak--remember-name
             (emacsvox-speak--copy-path-masks name label offset))))))))

(defun emacsvox-notmuch--copy-reply-field (field start end)
  "Keep FIELD on matching copies between START and END.
Reply All can omit the reader or move a recipient between To and Cc."
  (dolist (text (if (memq (car field) '(to cc))
                    (mapcar #'string-trim (message-tokenize-header (cdr field)))
                  (list (cdr field))))
    (unless (string-empty-p text)
      (save-excursion
        (goto-char start)
        (while (search-forward text end t)
          (emacsvox-notmuch--restore-copy text (match-beginning 0) (point)))))))

(defun emacsvox-notmuch--mark-reply-headers (fields attribution)
  "Restore FIELDS in matching draft headers or the temporary ATTRIBUTION headers."
  (goto-char (point-min))
  (let ((case-fold-search t) (search-spaces-regexp nil))
    (while (re-search-forward "^[ \t]*\\(From\\|To\\|Cc\\|Subject\\|Date\\):[ \t]*" nil t)
      (let* ((key (intern (downcase (match-string-no-properties 1))))
             (start (point))
             (allowed (cond (attribution (list key))
                            ((memq key '(to cc)) '(from to cc))
                            ((eq key 'subject) '(subject))))
             (case-fold-search nil))
        (end-of-line)
        (while (looking-at "\n[ \t]") (end-of-line 2))
        (let ((end (point)))
          (dolist (field fields)
            (when (memq (car field) allowed)
              (emacsvox-notmuch--copy-reply-field field start end)))
          (when (eq key 'to)
            (emacsvox-notmuch--reply-title start end)))))))

(defun emacsvox-notmuch--prepare-citation (fields)
  "Keep FIELDS on the reply and the raw headers Notmuch gives to Message."
  (save-match-data
    (save-excursion
      (save-excursion
        (save-restriction
          (widen)
          (message-narrow-to-headers-or-head)
          (emacsvox-notmuch--mark-reply-headers fields nil)))
      (save-restriction
        (narrow-to-region (point) (mark))
        (when (re-search-forward "^$" nil t)
          (save-excursion
            (save-restriction
              (narrow-to-region (point-min) (point))
              (emacsvox-notmuch--mark-reply-headers fields t)))
          (when-let* ((lines (alist-get 'body fields)))
            (forward-line 1)
            (emacsvox-notmuch--restore-reply-lines lines)))))))

(defun emacsvox-notmuch--reply (original query &rest arguments)
  "Keep speech marks when ORIGINAL rereads QUERY from disk with ARGUMENTS."
  (let ((fields (emacsvox-notmuch--reply-fields query (nth 2 arguments)))
        (cite notmuch-mua-cite-function))
    (if (not fields)
        (apply original query arguments)
      (let ((notmuch-mua-cite-function
             (lambda (&rest args)
               (when (and (derived-mode-p 'notmuch-message-mode)
                          (mark t) (<= (point) (mark)))
                 (emacsvox-notmuch--prepare-citation fields))
               (let ((notmuch-mua-cite-function cite))
                 (apply cite args)))))
        (apply original query arguments)))))

(defvar emacsvox-notmuch--tag-undo-buffer nil
  "Buffer whose undo confirmation covers the accompanying refresh.")

(defun emacsvox--advice-notmuch-tag-undo-around (original &rest arguments)
  "Name the reverse operations after ORIGINAL succeeds with ARGUMENTS.
Notmuch reverses tag changes across the whole query.  A message that
already had the tag can lose it, so avoid claiming its tags were restored."
  (if (not (ems-interactive-p 'notmuch-tag-undo))
      (apply original arguments)
    (let ((changes (plist-get (car notmuch-tag-history) :tag-changes))
          (kind (emacsvox-notmuch--view-kind))
          (emacsvox-notmuch--tag-undo-buffer (current-buffer)))
      (prog1 (apply original arguments)
        (when changes
          (emacsvox-notmuch--submit-content
           (concat
            "Undo. "
            (mapconcat
             (lambda (operation)
               (concat (if (string-prefix-p "+" operation) "Add " "Remove ")
                       (emacsvox-notmuch--prepare-field-text
                        (substring operation 1) "tag")))
             (save-match-data (notmuch-tag-change-list changes t)) ". "))
           (emacsvox-notmuch-view-facts kind 'tag-undo nil)
           'state-change nil))))))

(defun emacsvox-notmuch--tag-change-summary (tag-changes)
  "Return a concise description of Notmuch TAG-CHANGES."
  (let (added removed changed)
    (dolist (change tag-changes)
      (cond
       ((string-prefix-p "+" change)
        (push (substring change 1) added))
       ((string-prefix-p "-" change)
        (push (substring change 1) removed))
       (t (push change changed))))
    (string-join
     (delq
      nil
      (list
       (when added
         (format
          "Added %s"
          (string-join
           (mapcar
            (lambda (tag)
              (emacsvox-notmuch--prepare-field-text tag "tag"))
            (nreverse added))
           ", ")))
       (when removed
         (format
          "Removed %s"
          (string-join
           (mapcar
            (lambda (tag)
              (emacsvox-notmuch--prepare-field-text tag "tag"))
            (nreverse removed))
           ", ")))
       (when changed
         (format
          "Changed %s"
          (string-join
           (mapcar
            (lambda (tag)
              (emacsvox-notmuch--prepare-field-text tag "tag"))
            (nreverse changed))
           ", ")))))
     "; ")))

(defun emacsvox-notmuch--tag-change-name (tag-change)
  "Return the bare tag name from TAG-CHANGE."
  (if (string-match-p "\\`[+-]" tag-change)
      (substring tag-change 1)
    tag-change))

(defun emacsvox-notmuch--ordinary-tag-changes (tag-changes status-icons)
  "Return TAG-CHANGES not represented by STATUS-ICONS."
  (cl-remove-if
   (lambda (change)
     (assoc
      (emacsvox-notmuch--tag-change-name change)
      status-icons))
   tag-changes))

(defun emacsvox-notmuch--removed-status-p (tag-changes status-icons)
  "Return non-nil when TAG-CHANGES removes a status with a cue in STATUS-ICONS."
  (cl-some (lambda (entry)
             (and (cdr entry) (member (concat "-" (car entry)) tag-changes)))
           status-icons))

(defun emacsvox-notmuch--tag-targets (show count)
  "Describe COUNT targeted messages in SHOW or threads in Search."
  (list (if show :mail-messages-targeted :mail-threads-targeted) count))

(defun emacsvox-notmuch--tag-actions (changes ordinary icons item show)
  "Return cues for CHANGES and ITEM using ICONS, with attachments in SHOW.
ORDINARY contains the changes without status mappings.
For a group, ITEM is nil.  Only changes to the group supply status cues."
  (append
   (when ordinary
     (list (emacsvox-aural-compatibility-icon 'task-done)))
   (when (emacsvox-notmuch--removed-status-p changes icons)
     (list (emacsvox-aural-compatibility-icon 'deselect-object)))
   (emacsvox-notmuch--status-compatibility-actions
    (or item (list :tags (cl-loop for change in changes
                                  when (string-prefix-p "+" change)
                                  collect (substring change 1))))
    icons 'state-change (and item show))))

(defun emacsvox-notmuch--tag-operation-feedback
    (tag-changes status-icons item &optional show-message-p)
  "Submit TAG-CHANGES and updated Notmuch ITEM as one transaction.

STATUS-ICONS keeps represented statuses nonverbal.  SHOW-MESSAGE-P
selects a Show message with attachments.  In a list use the selected
Tree message or Search result."
  (when tag-changes
    (let* ((tree (eq major-mode 'notmuch-tree-mode))
           (ordinary (emacsvox-notmuch--ordinary-tag-changes tag-changes status-icons))
           (change-summary (and ordinary (emacsvox-notmuch--tag-change-summary ordinary)))
           (item-summary
            (and item
                 (cond (tree (emacsvox-notmuch--tree-summary item))
                       (show-message-p (emacsvox-notmuch-format-show-message item))
                       (t (emacsvox-notmuch-format-search-result item)))))
           (facts
            (append
             (emacsvox-notmuch-message-facts item 'message-marked)
             '(:mail-action-kind tag)
             (emacsvox-notmuch--tag-targets (or tree show-message-p) 1))))
      (emacsvox-notmuch--submit-content
       (string-join (delq nil (list change-summary item-summary)) "\n")
       facts 'state-change
       (emacsvox-notmuch--tag-actions tag-changes ordinary status-icons item show-message-p)))))

(defun emacsvox-notmuch--tag-feedback (tag-changes)
  "Confirm TAG-CHANGES and speak the updated Notmuch result."
  (emacsvox-notmuch--tag-operation-feedback
   tag-changes
   emacsvox-notmuch-search-status-icons
   (if (eq major-mode 'notmuch-tree-mode)
       (notmuch-tree-get-message-properties)
     (notmuch-search-get-result))))

(defun emacsvox-notmuch--show-tag-feedback (tag-changes)
  "Confirm TAG-CHANGES and speak the updated Notmuch message."
  (emacsvox-notmuch--tag-operation-feedback
   tag-changes
   emacsvox-notmuch-show-status-icons
   (and
    (eq major-mode 'notmuch-show-mode)
    (notmuch-show-get-message-properties))
   t))

(defun emacsvox-notmuch--current-tags ()
  "Return a copy of the tags at point in a Notmuch search or Show buffer."
  (let ((tags
         (pcase major-mode
           ('notmuch-search-mode
            (plist-get (notmuch-search-get-result) :tags))
           ('notmuch-show-mode
            (plist-get
             (notmuch-show-get-message-properties)
             :tags)))))
    (and tags (copy-sequence tags))))

(defun emacsvox-notmuch--tag-differences (before after)
  "Return Notmuch tag operations that transform BEFORE into AFTER."
  (append
   (mapcar
    (lambda (tag) (concat "+" tag))
    (cl-remove-if (lambda (tag) (member tag before)) after))
   (mapcar
    (lambda (tag) (concat "-" tag))
    (cl-remove-if (lambda (tag) (member tag after)) before))))

(defun emacsvox-notmuch--search-tag-bounds (target arguments)
  "Return the Search bounds targeted by TARGET with ARGUMENTS."
  (if (eq target 'notmuch-search-tag-all)
      (cons (point-min) (point-max))
    (let ((beginning (nth 1 arguments))
          (end (nth 2 arguments)))
      (if (and beginning end)
          (cons beginning end)
        (pcase-let ((`(,region-beginning ,region-end)
                      (notmuch-interactive-region)))
          (cons region-beginning region-end))))))

(defun emacsvox-notmuch--tags-before-edit (tags)
  "Capture marks on TAGS before a removal can erase their display."
  (save-restriction
    (widen)
    (if-let* (tags
              (range (assq 'tags (if (eq major-mode 'notmuch-show-mode)
                                     (emacsvox-notmuch--show-fields nil t)
                                   (emacsvox-notmuch--search-fields '(tags)))))
              (labels (emacsvox-notmuch--marked-copy (nth 1 range) (nth 2 range))))
        ;; A longer tag can end in the complete name of a shorter one.
        (let ((column (concat " " labels " ")))
          (mapcar (lambda (tag)
                    (if-let* ((offset (string-search (concat " " tag " ") column)))
                        (substring column (1+ offset) (+ 1 offset (length tag)))
                      tag))
                  tags))
      (copy-sequence tags))))

(defun emacsvox-notmuch--search-tag-snapshot-entry (position operations only-matched)
  "Capture tag evidence at POSITION for OPERATIONS, respecting ONLY-MATCHED."
  (when-let* ((result (notmuch-search-get-result position)))
    (let* ((tags (plist-get result :tags))
           (total (plist-get result :total))
           (partial (and only-matched
                         (not (and total (equal total (plist-get result :matched)))))))
      ;; Search displays the union across the thread.  A displayed tag can
      ;; belong to any message, including one outside a matched-only change.
      (list :id (plist-get result :thread)
            :tags (save-excursion (goto-char position) (emacsvox-notmuch--tags-before-edit tags))
            :partial partial
            :uncertain
            (and (not (equal total 1))
                 (cl-some (lambda (op)
                            (and (or partial (string-prefix-p "+" op))
                                 (member (substring op 1) tags)))
                          operations))))))

(defun emacsvox-notmuch--show-tag-snapshot-entry ()
  "Capture the current Show message for tag-state comparison."
  (save-excursion
    (notmuch-show-move-to-message-top)
    (when-let* ((message (notmuch-show-get-message-properties)))
      (list
       :id (plist-get message :id)
       :tags (emacsvox-notmuch--tags-before-edit (plist-get message :tags))))))

(defun emacsvox-notmuch--tree-tag-entries (thread)
  "Return tag evidence for this Tree message or the displayed THREAD."
  (when (notmuch-tree-get-message-properties)
    (let ((collect
           (lambda ()
             (let ((message (notmuch-tree-get-message-properties)))
               (list :id (plist-get message :id)
                     :tags (emacsvox-notmuch--tags-before-edit (plist-get message :tags)))))))
      (if thread (notmuch-tree-thread-mapcar collect)
        (list (funcall collect))))))

(defun emacsvox-notmuch--capture-tag-snapshot
    (target arguments &optional all-messages)
  "Capture the items whose tags TARGET will change using ARGUMENTS.
ALL-MESSAGES selects the whole displayed thread in Tree or Show."
  (pcase major-mode
    ('notmuch-tree-mode
     (let* ((thread (or all-messages (eq target 'notmuch-tree-tag-thread)))
            (entries (emacsvox-notmuch--tree-tag-entries thread)))
       (when entries
         (list :buffer (current-buffer) :kind 'tree :group thread :entries entries
               :identifiable (cl-every (lambda (entry) (plist-get entry :id)) entries)))))
    ('notmuch-search-mode
     (pcase-let ((`(,beginning . ,end)
                   (emacsvox-notmuch--search-tag-bounds target arguments))
                  (operations (if (eq target 'notmuch-search-archive-thread)
                                  (notmuch-tag-change-list notmuch-archive-tags (car arguments))
                                (car arguments)))
                  (only-matched (or (eq target 'notmuch-search-tag-all) (nth 3 arguments)))
                  (entries nil))
       (notmuch-search-foreach-result beginning end
         (lambda (position)
           (when-let* ((entry
                        (emacsvox-notmuch--search-tag-snapshot-entry
                         position operations only-matched)))
             (push entry entries))))
       (setq entries (nreverse entries))
       (list
        :buffer (current-buffer)
        :kind 'search
        :group (or (eq target 'notmuch-search-tag-all) (/= beginning end))
        :begin (copy-marker beginning)
        :end (copy-marker end t)
        :identifiable
        (cl-every (lambda (entry) (plist-get entry :id)) entries)
        :entries entries)))
    ('notmuch-show-mode
     (let (entries)
       (if (or all-messages
               (eq target 'notmuch-show-tag-all))
           (notmuch-show-mapc
            (lambda ()
              (when-let* ((entry
                           (emacsvox-notmuch--show-tag-snapshot-entry)))
                (push entry entries))))
         (when-let* ((entry (emacsvox-notmuch--show-tag-snapshot-entry)))
           (push entry entries)))
       (setq entries (nreverse entries))
       (list
        :buffer (current-buffer)
        :kind 'show
        :group (eq target 'notmuch-show-tag-all)
        :identifiable
        (cl-every (lambda (entry) (plist-get entry :id)) entries)
        :entries entries)))))

(defun emacsvox-notmuch--current-tag-state (snapshot)
  "Return an ID-to-tags table for the buffer in SNAPSHOT."
  (when-let* ((buffer (plist-get snapshot :buffer))
              ((buffer-live-p buffer)))
    (with-current-buffer buffer
      (let ((state (make-hash-table :test #'equal)))
        (pcase (plist-get snapshot :kind)
          ('tree
           (dolist (entry (emacsvox-notmuch--tree-tag-entries (plist-get snapshot :group)))
             (puthash (plist-get entry :id) (plist-get entry :tags) state)))
          ('search
           (let ((collect (lambda (position)
                            (when-let* ((result (notmuch-search-get-result position))
                                        (id (plist-get result :thread)))
                              (puthash id (plist-get result :tags) state)))))
             (notmuch-search-foreach-result
              (plist-get snapshot :begin) (plist-get snapshot :end) collect)
             ;; A refresh may have reordered the rows during the command.
             (when (cl-some (lambda (entry)
                              (eq 'missing (gethash (plist-get entry :id) state 'missing)))
                            (plist-get snapshot :entries))
               (notmuch-search-foreach-result (point-min) (point-max) collect))))
          ('show
           (notmuch-show-mapc
            (lambda ()
              (when-let* ((message (notmuch-show-get-message-properties))
                          (id (plist-get message :id)))
                (puthash
                 id (copy-sequence (plist-get message :tags)) state))))))
        state))))

(defun emacsvox-notmuch--tag-snapshot-result (snapshot)
  "Return authoritative tag differences and availability for SNAPSHOT."
  (let ((state
         (and
          (plist-get snapshot :identifiable)
          (emacsvox-notmuch--current-tag-state snapshot)))
        (missing (make-symbol "missing-tag-target"))
        (seen (make-hash-table :test #'equal))
        (available t)
        changes)
    (if (not state)
        (setq available nil)
      (dolist (entry (plist-get snapshot :entries))
        (let ((current (gethash (plist-get entry :id) state missing)))
          (if (eq current missing)
              (setq available nil)
            (let ((delta (emacsvox-notmuch--tag-differences (plist-get entry :tags) current)))
              ;; Notmuch redraws the row as if all messages were changed.
              ;; Removing a tag from only the matches can leave the union intact.
              (when (plist-get entry :partial)
                (setq delta (cl-remove-if (lambda (op) (string-prefix-p "-" op)) delta)))
              (dolist (op delta)
                (if-let* ((earlier (gethash op seen)))
                    ;; A later target can mark another part of the same tag.
                    (pcase-dolist (`(,beg ,end ,props) (object-intervals op))
                      (emacsvox-notmuch--mark-label
                       (car earlier) beg end (plist-get props 'emacsvox-aural--password-source)
                       (emacsvox-aural-voice-inaudible-p (plist-get props 'personality))))
                  (push op changes)
                  (puthash op changes seen))))))))
    (list :available available :changes (nreverse changes)
          :uncertain (cl-some (lambda (entry) (plist-get entry :uncertain))
                              (plist-get snapshot :entries)))))

(defun emacsvox-notmuch--tag-result-feedback (snapshot)
  "Report the change to the threads or messages in SNAPSHOT.
A region can end on the row after its last target.  Neither that row
nor its status cues describe the result of a group operation."
  (let* ((outcome (emacsvox-notmuch--tag-snapshot-result snapshot))
         (changes (plist-get outcome :changes))
         (uncertain (plist-get outcome :uncertain))
         (show (eq (plist-get snapshot :kind) 'show))
         (messages (memq (plist-get snapshot :kind) '(show tree)))
         (count (length (plist-get snapshot :entries)))
         (group (or (plist-get snapshot :group) (> count 1))))
    (when (and (plist-get outcome :available) (> count 0))
      (if (and changes (not group))
          (if show
              (emacsvox-notmuch--show-tag-feedback changes)
            (emacsvox-notmuch--tag-feedback changes))
        (let* ((icons (if show emacsvox-notmuch-show-status-icons
                        emacsvox-notmuch-search-status-icons))
               (ordinary (emacsvox-notmuch--ordinary-tag-changes changes icons))
               (summary (cond (ordinary (emacsvox-notmuch--tag-change-summary ordinary))
                              ((or changes uncertain) "Tag changes applied")
                              (t "Tags unchanged"))))
          (emacsvox-notmuch--submit-content
           (if group
               (format "%s. %d %s%s targeted" summary count
                       (if messages "message" "thread") (if (= count 1) "" "s"))
             summary)
           (append (list :role (if (or group uncertain) 'message-thread 'message)
                         :mail-action-kind 'tag)
                   (emacsvox-notmuch--tag-targets messages count)
                   (when changes '(:events (message-marked))))
           'state-change
           (when changes
             (emacsvox-notmuch--tag-actions changes ordinary icons nil show))))))))

(defun emacsvox-notmuch--direct-tag-state-around
    (target original arguments)
  "Report a direct or menu tag operation using the arguments passed to TARGET.
Call ORIGINAL once with ARGUMENTS and preserve its result."
  ;; The menu calls the mode's tag function after choosing an action.
  ;; Only then are the operations and the targeted region known.
  (let ((owner ems--interactive-fn-name))
    (if (or (eq owner target)
            (and (eq owner 'notmuch-tag-jump)
                 (memq target '(notmuch-search-tag notmuch-show-tag notmuch-tree-tag))))
        (let ((snapshot (emacsvox-notmuch--capture-tag-snapshot target arguments)))
          (prog1 (apply original arguments)
            (when (and (ems-interactive-p owner) snapshot)
              (emacsvox-notmuch--tag-result-feedback snapshot))))
      (apply original arguments))))

(defun emacsvox-notmuch--tag-state-around (target original arguments)
  "Report structured tag changes made by TARGET.
Call ORIGINAL once with ARGUMENTS and preserve its result."
  (let ((mode major-mode)
        (before (emacsvox-notmuch--tags-before-edit (emacsvox-notmuch--current-tags)))
        (result (apply original arguments)))
    (when (ems-interactive-p target)
      (let ((changes
             (emacsvox-notmuch--tag-differences
              before
              (emacsvox-notmuch--current-tags))))
        (when changes
          (pcase mode
            ('notmuch-search-mode
             (emacsvox-notmuch--tag-feedback changes))
            ('notmuch-show-mode
             (emacsvox-notmuch--show-tag-feedback changes))))))
    result))

(defun emacsvox--advice-notmuch-show-mark-read-around
    (original &rest arguments)
  "Report an interactive Notmuch read-state change."
  (emacsvox-notmuch--tag-state-around
   'notmuch-show-mark-read original arguments))

(defvar emacsvox-notmuch--archive-context nil
  "Dynamically bound state for one user-owned archive operation.")

(defun emacsvox-notmuch--archive-location ()
  "Return the current Notmuch location for movement comparison."
  (let ((mode major-mode))
    (list
     :buffer (current-buffer)
     :mode mode
     :id
     (ignore-errors
       (pcase mode
         ('notmuch-tree-mode (notmuch-tree-get-message-id t))
         ('notmuch-show-mode
          (plist-get (notmuch-show-get-message-properties) :id))
         ('notmuch-search-mode
          (plist-get (notmuch-search-get-result) :thread))))
     :point (point))))

(defun emacsvox-notmuch--archive-location-changed-p (before after)
  "Return non-nil when archive locations BEFORE and AFTER differ."
  (or
   (not (eq (plist-get before :buffer) (plist-get after :buffer)))
   (not (eq (plist-get before :mode) (plist-get after :mode)))
   (let ((before-id (plist-get before :id))
         (after-id (plist-get after :id)))
     (if (or before-id after-id)
         (not (equal before-id after-id))
       (/= (plist-get before :point) (plist-get after :point))))))

(defun emacsvox-notmuch--record-archive-snapshot (snapshot)
  "Record the actual result of SNAPSHOT in the active archive context."
  (when (and emacsvox-notmuch--archive-context snapshot)
    (let ((outcome (emacsvox-notmuch--tag-snapshot-result snapshot)))
      (setf (alist-get 'observed emacsvox-notmuch--archive-context) t)
      (unless (plist-get outcome :available)
        (setf (alist-get 'complete emacsvox-notmuch--archive-context) nil))
      (when (plist-get outcome :uncertain)
        (setf (alist-get 'uncertain emacsvox-notmuch--archive-context) t))
      (when (plist-get outcome :changes)
        (setf (alist-get 'changed emacsvox-notmuch--archive-context) t)))))

(defun emacsvox-notmuch--archive-outcome (context)
  "Return the truthful archive outcome represented by CONTEXT."
  (cond
   ((not (alist-get 'configured context)) 'not-configured)
   ((alist-get 'changed context) 'changed)
   ((alist-get 'uncertain context) 'applied)
   ((and (alist-get 'observed context)
         (alist-get 'complete context))
    'unchanged)))

(defun emacsvox-notmuch--archive-feedback
    (object unarchive outcome moved &optional tree-kind)
  "Report OUTCOME for archiving OBJECT and any destination MOVED to.
When UNARCHIVE is non-nil, report the reverse operation.
TREE-KIND identifies a source Tree or unthreaded list, even after exit."
  (let* ((show-message-p (eq major-mode 'notmuch-show-mode))
         (part (and moved show-message-p (emacsvox-notmuch--move-to-message-body)))
         (item
          (and
           (or (eq outcome 'changed) moved)
           (pcase major-mode
             ('notmuch-tree-mode (notmuch-tree-get-message-properties))
             ('notmuch-show-mode
              (notmuch-show-get-message-properties))
             ('notmuch-search-mode
              (notmuch-search-get-result)))))
         (confirmation
          (pcase outcome
            ('changed
             (format
              "%s %s"
              (if unarchive "Unarchived" "Archived")
              (symbol-name object)))
            ('applied "Archive tags applied")
            ('unchanged "Archive tags unchanged")
            ('not-configured "Archive tags are not configured")))
         (item-summary
          (and
           item
           (pcase major-mode
             ('notmuch-tree-mode (emacsvox-notmuch--tree-summary item))
             ('notmuch-show-mode (emacsvox-notmuch-format-show-message item))
             (_ (emacsvox-notmuch-format-search-result item)))))
         (destination-summary
          (or
           item-summary
           (and moved
                (cond ((memq major-mode '(notmuch-search-mode notmuch-tree-mode))
                       "End of search results")
                      (tree-kind (emacsvox-speak--destination-text))
                      (t (emacsvox-notmuch--view-summary))))))
         (facts
          (append
           (if (eq object 'thread)
               '(:role message-thread)
             '(:role message))
           '(:mail-action-kind archive)
           (when tree-kind (list :mail-view-kind tree-kind))
           (and (eq outcome 'changed)
                '(:events (operation-completed)))))
         (actions
          (append
           (and
            (eq outcome 'changed)
            (emacsvox-notmuch--leading-compatibility-actions
             (if unarchive 'open-object 'close-object)))
           (and
            item
            (emacsvox-notmuch--status-compatibility-actions
             item
             (if show-message-p
                 emacsvox-notmuch-show-status-icons
               emacsvox-notmuch-search-status-icons)
             'state-change
             show-message-p)))))
    (when (or confirmation destination-summary)
      (emacsvox-notmuch--submit-content
       (string-join
             (delq nil (list confirmation destination-summary
                             (and part (emacsvox-notmuch-format-part part))))
        "\n")
       facts 'state-change actions))))

(defun emacsvox-notmuch--archive-state-around
    (target object original arguments all-messages observe-state)
  "Report the actual archive state change made by TARGET on OBJECT.
Call ORIGINAL once with ARGUMENTS.  ALL-MESSAGES selects the displayed
thread in Show or Tree.  When OBSERVE-STATE is non-nil, compare the tags.
Nested archive commands contribute state to the outer interactive owner
instead of producing their own feedback."
  (let* ((owner
          (and
           (null emacsvox-notmuch--archive-context)
           (eq ems--interactive-fn-name target)))
         (context
          (or
           emacsvox-notmuch--archive-context
           (and
            owner
            (list
             (cons 'configured (and notmuch-archive-tags t))
             (cons 'observed nil)
             (cons 'uncertain nil)
             (cons 'complete t)
             (cons 'changed nil))))))
    (if (not context)
        (apply original arguments)
      (let* ((configured (alist-get 'configured context))
             (snapshot
              (and
               configured observe-state
               (emacsvox-notmuch--capture-tag-snapshot
                target arguments all-messages)))
             (tree-kind (and owner (eq major-mode 'notmuch-tree-mode)
                             (emacsvox-notmuch--view-kind)))
             (before-location
              (and owner (emacsvox-notmuch--archive-location)))
             (emacsvox-notmuch--archive-context context)
             (result (apply original arguments)))
        (when
            (and
             configured snapshot
             (or
              (not owner)
              (not (alist-get 'observed context))))
          (emacsvox-notmuch--record-archive-snapshot snapshot))
        (when (and owner (ems-interactive-p target))
          (let* ((moved (emacsvox-notmuch--archive-location-changed-p
                         before-location (emacsvox-notmuch--archive-location)))
                 (feedback (apply-partially #'emacsvox-notmuch--archive-feedback
                                            object (car arguments)
                                            (emacsvox-notmuch--archive-outcome context)
                                            moved tree-kind)))
            (if (and tree-kind (eq major-mode 'notmuch-tree-mode)
                     (not (eq (current-buffer) (plist-get before-location :buffer))))
                (emacsvox-notmuch--tree-entry feedback)
              (funcall feedback))))
        result))))

(defun emacsvox--advice-notmuch-search-archive-thread-around
    (original &rest arguments)
  "Report actual Search archive state around ORIGINAL with ARGUMENTS."
  (emacsvox-notmuch--archive-state-around
   'notmuch-search-archive-thread 'thread original arguments nil t))

(provide 'emacsvox-notmuch-operations)
;;; emacsvox-notmuch-operations.el ends here

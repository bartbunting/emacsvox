;;; emacsvox-org-srs.el --- Speech-enable Org-srs reviews -*- lexical-binding: t; -*-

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

;; Speak the question, revealed answer, rating result, and session lifecycle
;; of Org-srs.  Confirmation is command based by default so screen-reader
;; navigation does not accidentally reveal an answer.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'emacsvox-preamble)
(require 'emacsvox-aural-submission)
(require 'emacsvox-aural-source)
(require 'emacsvox-aural-provider-org-srs)

(declare-function org-srs-item-card-regions "org-srs-item-card" ())
(declare-function org-srs-item-cloze-collect "org-srs-item-cloze"
                  (&optional start end))
(declare-function org-srs-item-cloze-collect-1 "org-srs-item-cloze"
                  (&optional start end))
(declare-function org-srs-item-cloze-visibility
                  "org-srs-item-cloze" () t)
(declare-function org-srs-item-confirm-command "org-srs-item" (&rest args))
(declare-function org-srs-item-confirm-pending-p "org-srs-item" (&optional command))
(declare-function org-srs-item-due-time "org-srs-item" (&rest args))
(declare-function org-srs-review-add-hook-once "org-srs-review"
                  (hook function &optional depth local))
(declare-function org-srs-review-upcoming-items "org-srs-review"
                  (&optional source))
(declare-function org-srs-review-message-review-done "org-srs-review" ())
(declare-function org-srs-review-postpone "org-srs-review"
                  (&optional time &rest args))
(declare-function org-srs-review-quit "org-srs-review" ())
(declare-function org-srs-review-rate-again "org-srs-review-rate" () t)
(declare-function org-srs-review-rate-easy "org-srs-review-rate" () t)
(declare-function org-srs-review-rate-good "org-srs-review-rate" () t)
(declare-function org-srs-review-rate-hard "org-srs-review-rate" () t)
(declare-function org-srs-review-suspend "org-srs-review" ())
(declare-function org-srs-review-undo "org-srs-review-undo" (&optional history))
(declare-function org-srs-review-undo-redo "org-srs-review-undo"
                  (&optional history))
(declare-function org-srs-time-difference "org-srs-time" (time-a time-b))
(declare-function org-srs-time-now "org-srs-time" () t)

(defvar emacsvox--newline-echo-count)
(defvar emacsvox--message-presenter)
(defvar emacsvox-speak--reading-transform-function)
(defvar emacsvox-speak-last-spoken-word-position)
(defvar emacsvox-org-table-after-movement-function)
(defvar org-srs-item-before-confirm-hook)
(defvar org-srs-item-after-confirm-hook)
(defvar org-srs-item-confirm)
(defvar org-srs-item-cloze-function)
(defvar org-srs-item-uncloze-function)
(defvar org-srs-review-after-rate-hook)
(defvar org-srs-review-continue-hook)
(defvar org-srs-review-finish-hook)
(defvar org-srs-review-item)
(defvar org-srs-review-rating)
(defvar org-srs-review-start-hook)

(defgroup emacsvox-org-srs nil
  "Speech feedback for Org-srs spaced-repetition reviews."
  :group 'emacsvox)

(defcustom emacsvox-org-srs-use-command-confirmation t
  "Use an explicit command to reveal each Org-srs answer.

This prevents ordinary screen-reader navigation keys from being consumed by
`read-key' and revealing the answer.  During a review, use `C-c C-c' to reveal
the answer."
  :type 'boolean
  :group 'emacsvox-org-srs)

(defcustom emacsvox-org-srs-announce-pending-count t
  "Whether the first question announces the number of pending items."
  :type 'boolean
  :group 'emacsvox-org-srs)

(defvar emacsvox-org-srs--session-active-p nil
  "Non-nil while Emacsvox is presenting an Org-srs review session.")

(defvar emacsvox-org-srs--pending-result nil
  "Rating or operation result to combine with the next review announcement.")

(defvar emacsvox-org-srs--suppress-answer nil
  "Dynamically non-nil while abandoning rather than revealing an item.")

(defvar-local emacsvox-org-srs--current-type nil)
(defvar-local emacsvox-org-srs--current-args nil)
(defvar-local emacsvox-org-srs--phase nil)
(defvar emacsvox-org-srs--reading-fields nil
  "Non-nil when obtaining the visible parts of the review item itself.")
(defvar-local emacsvox-org-srs--item-bounds nil
  "Markers delimiting the entry narrowed by Org SRS for this review.")
(defvar-local emacsvox-org-srs--previous-module nil
  "Local module in a list before review, or nil for an inherited module.")

(defun emacsvox-org-srs--rating-ready-p ()
  "Return non-nil when the current answer has been revealed."
  ;; The before-confirm hook runs before Org SRS installs its pending
  ;; confirmation.  If the question fails, the answer is still hidden.
  (and (not (eq emacsvox-org-srs--phase 'question))
       (not (and (fboundp 'org-srs-item-confirm-pending-p)
                 (org-srs-item-confirm-pending-p)))))

(defun emacsvox-org-srs--call-rating (command)
  "Call Org-srs rating COMMAND after checking that the answer is visible."
  (unless (emacsvox-org-srs--rating-ready-p)
    (user-error "Reveal the answer with C-c C-c before rating it"))
  (call-interactively command))

(defun emacsvox-org-srs-rate-again ()
  "Rate the current Org-srs item as again."
  (interactive)
  (emacsvox-org-srs--call-rating #'org-srs-review-rate-again))

(defun emacsvox-org-srs-rate-hard ()
  "Rate the current Org-srs item as hard."
  (interactive)
  (emacsvox-org-srs--call-rating #'org-srs-review-rate-hard))

(defun emacsvox-org-srs-rate-good ()
  "Rate the current Org-srs item as good."
  (interactive)
  (emacsvox-org-srs--call-rating #'org-srs-review-rate-good))

(defun emacsvox-org-srs-rate-easy ()
  "Rate the current Org-srs item as easy."
  (interactive)
  (emacsvox-org-srs--call-rating #'org-srs-review-rate-easy))

(defvar-keymap emacsvox-org-srs-review-mode-map
  :doc "Accessible keys active only while reviewing an Org-srs item."
  "C-c C-c" #'org-srs-item-confirm-command
  "1" #'emacsvox-org-srs-rate-again
  "2" #'emacsvox-org-srs-rate-hard
  "3" #'emacsvox-org-srs-rate-good
  "4" #'emacsvox-org-srs-rate-easy
  "C-c C-l" #'emacsvox-org-srs-speak-current
  "C-c C-p" #'org-srs-review-postpone
  "C-c C-s" #'org-srs-review-suspend
  "C-c C-q" #'org-srs-review-quit
  "C-c C-u" #'org-srs-review-undo
  "C-c C-r" #'org-srs-review-undo-redo)

(defun emacsvox-org-srs--description (overlay)
  "Return the review words for OVERLAY, or nil for ordinary text."
  (pcase (overlay-get overlay 'category)
    ('org-srs-item-cloze (or (overlay-get overlay 'emacsvox-org-srs--description)
                             "[hidden]"))
    ('org-srs-item-card "Hidden text")))

(defun emacsvox-org-srs--displayed (text)
  "Replace captured study fields in TEXT after source offsets have been used."
  (emacsvox-aural--replace-property-runs
   text 'emacsvox-org-srs--field (lambda (field _length) (cdr field)) t))

(defun emacsvox-org-srs--transform (original text &rest args)
  "Read the displayed study fields in TEXT after ORIGINAL handles ARGS."
  (emacsvox-org-srs--displayed (if original (apply original text args) text)))

(define-minor-mode emacsvox-org-srs-review-mode
  "Provide accessible keys while an Org-srs item is being reviewed."
  :init-value nil
  :lighter " Vox-SRS"
  :keymap emacsvox-org-srs-review-mode-map
  (if emacsvox-org-srs-review-mode
      (unless (local-variable-p 'emacsvox-org-srs--previous-module)
        (setq-local emacsvox-org-srs--previous-module
                    (and (local-variable-p 'emacsvox-aural-module)
                         (list emacsvox-aural-module))
                    emacsvox-aural-module 'org-srs)
        ;; Both transforms are optional.  Keep any Org heading reader
        ;; and restore it when review ends.
        (setq-local emacsvox-speak--reading-transform-function
                    emacsvox-speak--reading-transform-function
                    emacsvox-aural-source-transform-function
                    emacsvox-aural-source-transform-function)
        (add-function :around (local 'emacsvox-speak--reading-transform-function)
                      #'emacsvox-org-srs--transform)
        (add-function :around (local 'emacsvox-aural-source-transform-function)
                      #'emacsvox-org-srs--transform))
    (remove-function (local 'emacsvox-speak--reading-transform-function)
                     #'emacsvox-org-srs--transform)
    (remove-function (local 'emacsvox-aural-source-transform-function)
                     #'emacsvox-org-srs--transform)
    (when (and (local-variable-p 'emacsvox-org-srs--previous-module)
               (eq emacsvox-aural-module 'org-srs))
      (if emacsvox-org-srs--previous-module
          (setq-local emacsvox-aural-module (car emacsvox-org-srs--previous-module))
        (kill-local-variable 'emacsvox-aural-module)))
    (kill-local-variable 'emacsvox-org-srs--previous-module)
    (setq-local emacsvox-speak-last-spoken-word-position nil)
    (kill-local-variable 'emacsvox-org-srs--current-type)
    (kill-local-variable 'emacsvox-org-srs--current-args)
    (kill-local-variable 'emacsvox-org-srs--item-bounds)
    (kill-local-variable 'emacsvox-org-srs--phase)))

(defun emacsvox-org-srs--capture (original start end &optional buffer)
  "Capture START to END with ORIGINAL using the review display in BUFFER."
  (let ((text (funcall original start end buffer)))
    (with-current-buffer (or buffer (current-buffer))
      (when (and emacsvox-org-srs-review-mode (not emacsvox-org-srs--reading-fields))
        (when (> start end) (cl-rotatef start end))
        (dolist (overlay (overlays-in start end))
          (when-let* ((label (emacsvox-org-srs--description overlay))
                      (from (- (max start (overlay-start overlay)) start))
                      (to (- (min end (overlay-end overlay)) start))
                      ((< from to)))
            ;; Point, paragraph and column calculations still need the
            ;; original offsets.  Keep only the displayed words in the copy.
            (let* ((width (- to from))
                   (part (substring label 0 (min width (length label))))
                   (field (cons (overlay-start overlay) label)))
              (store-substring text from (string-pad part width))
              (set-text-properties from to (list 'emacsvox-org-srs--field field) text)
              ;; Passage diagnostics run before the final transformation.
              (when (emacsvox-aural--marked-string-p label)
                (put-text-property from to 'emacsvox-aural--password-source t text)))))))
    text))

(defun emacsvox-org-srs--review-character (position)
  "Read the displayed study field when reviewing a character at POSITION."
  (when (and emacsvox-org-srs-review-mode (<= (point-min) position) (< position (point-max))
             (not (emacsvox-aural--concealed-at-p position)))
    (cl-some #'emacsvox-org-srs--description (overlays-at position))))

(defun emacsvox-org-srs--spell (original word)
  "Spell WORD with ORIGINAL unless the answer is still hidden."
  (if (and emacsvox-org-srs-review-mode word
           (text-property-not-all 0 (length word) 'emacsvox-org-srs--field nil word))
      (let ((displayed (emacsvox-org-srs--displayed word)))
        (if (eq emacsvox-org-srs--phase 'question) (tts-speak displayed)
          (funcall original displayed)))
    (funcall original word)))

(defun emacsvox-org-srs--clean-content (content)
  "Remove Org-srs metadata and visual markup from CONTENT."
  (let ((case-fold-search t))
    (setq content
          (replace-regexp-in-string
           "^[ \t]*:\\(?:PROPERTIES\\|SRSITEMS\\):[ \t]*\n\\(?:.*\n\\)*?:END:[ \t]*\n?"
           "" content))
    (setq content
          (replace-regexp-in-string
           "^[ \t]*#\\+NAME:[ \t]+srsitem:.*\n?" "" content))
    (setq content
          (replace-regexp-in-string "^\\*+[ \t]+" "" content))
    (string-trim content)))

(defun emacsvox-org-srs--region-content (bounds)
  "Return cleaned, voice-preserving text from BOUNDS."
  (when (and (consp bounds) (car bounds) (cdr bounds))
    (emacsvox-org-srs--clean-content
     (emacsvox-aural-source-substring (car bounds) (cdr bounds)))))

(defun emacsvox-org-srs--card-content (side answer-p)
  "Return the card content for SIDE, selecting the answer when ANSWER-P."
  (cl-multiple-value-bind (front back) (org-srs-item-card-regions)
    (let ((content
           (emacsvox-org-srs--region-content
            (if (eq side 'front)
                (if answer-p front back)
              (if answer-p back front)))))
      (replace-regexp-in-string
       "\\`\\(?:Front\\|Back\\)[ \t]*\n" "" content t t))))

(defun emacsvox-org-srs--cloze-target-p (id ids)
  "Return non-nil when cloze ID is one of IDS.

An empty IDS list means every cloze in the entry is a target."
  (or (null ids) (member id ids)))

(defun emacsvox-org-srs--clozes ()
  "Read the current blanks with the speech marks on their answers and hints."
  (let* ((emacsvox-org-srs--reading-fields t)
         (items (org-srs-item-cloze-collect (point-min) (point-max)))
         (bounds (and (fboundp 'org-srs-item-cloze-collect-1)
                      (org-srs-item-cloze-collect-1 (point-min) (point-max)))))
    ;; Org SRS returns strings without the marks on source overlays.
    (dolist (item items)
      (when-let* ((fields (pop bounds))
                  ((equal (car fields) (cons (nth 1 item) (nth 2 item))))
                  (answer (nth 2 fields)))
        (setf (nth 3 item) (emacsvox-aural-source-substring (car answer) (cdr answer)))
        (when-let* ((hint (nth 3 fields)))
          (setf (nth 4 item) (emacsvox-aural-source-substring (car hint) (cdr hint))))))
    items))

(defun emacsvox-org-srs--show-cloze (start end text)
  "Associate TEXT with the current display of the blank at START through END."
  (when emacsvox-org-srs-review-mode
    (dolist (overlay (overlays-at start))
      (when (and (eq (overlay-get overlay 'category) 'org-srs-item-cloze)
                 (= start (overlay-start overlay)) (= end (overlay-end overlay)))
        (overlay-put overlay 'emacsvox-org-srs--description text))))
  text)

(defun emacsvox-org-srs--cloze-question (ids)
  "Return the current entry with clozes in IDS rendered as blanks."
  (let ((cursor (point-min))
        (visibility (org-srs-item-cloze-visibility))
        pieces)
    (dolist (cloze (emacsvox-org-srs--clozes))
      (cl-destructuring-bind (id start end text &optional hint) cloze
        (push (emacsvox-aural-source-substring cursor start) pieces)
        (push
         (emacsvox-org-srs--show-cloze
          start end
          (cond
           ((emacsvox-org-srs--cloze-target-p id ids)
            (if (and hint (not (string-empty-p hint)))
                (format "[blank, hint: %s]" hint)
              "[blank]"))
           (visibility text)
           (t "[hidden]")))
         pieces)
        (setq cursor end)))
    (push (emacsvox-aural-source-substring cursor (point-max)) pieces)
    (emacsvox-org-srs--clean-content (apply #'concat (nreverse pieces)))))

(defun emacsvox-org-srs--cloze-answer (ids)
  "Return the answer text for clozes in IDS."
  (let (answers)
    (dolist (cloze (emacsvox-org-srs--clozes))
      (cl-destructuring-bind (id start end text &optional _hint) cloze
        (when (emacsvox-org-srs--cloze-target-p id ids)
          (push (emacsvox-org-srs--show-cloze start end text) answers))))
    (string-join (nreverse answers) "; ")))

(defun emacsvox-org-srs--item-content (type args answer-p)
  "Return question or answer content for Org-srs TYPE and ARGS.

When ANSWER-P is non-nil, return the revealed answer."
  (pcase type
    ('card
     (emacsvox-org-srs--card-content (or (car args) 'back) answer-p))
    ('cloze
     (if answer-p
         (emacsvox-org-srs--cloze-answer args)
       (emacsvox-org-srs--cloze-question args)))
    (_
     (emacsvox-org-srs--clean-content
      (emacsvox-aural-source-substring (point-min) (point-max))))))

(defun emacsvox-org-srs--item-kind (type)
  "Return the semantic Org-srs item kind for TYPE."
  (if (eq type 'cloze) 'cloze 'card))

(defun emacsvox-org-srs--submit (content facts occasion &optional icon)
  "Present CONTENT with semantic FACTS for OCCASION and optional ICON."
  (when (and (stringp content) (not (string-empty-p content)))
    ;; A title can serve as either side of a card.  Its heading level
    ;; and fold state apply only when reading the Org document.
    (setq content (copy-sequence content))
    (remove-list-of-text-properties
     0 (length content) (list emacsvox-aural-facts-property emacsvox-aural-module-property)
     content)
    (emacsvox-aural-submit
     content
     :facts facts
     :module 'org-srs
     :occasion occasion
     :compatibility-actions (and icon (list (emacsvox-aural-compatibility-icon icon)))
     :delivery-policy 'ordered)))

(defun emacsvox-org-srs--pending-count ()
  "Return the current number of upcoming review items, or nil."
  (when emacsvox-org-srs-announce-pending-count
    (ignore-errors (length (org-srs-review-upcoming-items)))))

(defun emacsvox-org-srs--consume-pending-result ()
  "Return and clear the pending rating or operation result."
  (prog1 emacsvox-org-srs--pending-result
    (setq emacsvox-org-srs--pending-result nil)))

(defun emacsvox-org-srs--question-facts (type count started-p pending)
  "Build question facts for TYPE, COUNT, STARTED-P, and PENDING result."
  (let ((events '(learning-question-presented)))
    (when started-p
      (setq events (append events '(learning-session-started))))
    (let ((event (plist-get pending :event)))
      (when event
        (setq events (append events (list event)))))
    (append
     (list :role 'learning-item
           :events events
           :learning-phase 'question
           :learning-item-kind (emacsvox-org-srs--item-kind type))
     (when (integerp count) (list :learning-pending-count count))
     (let ((rating (plist-get pending :rating)))
       (when rating (list :learning-rating rating)))
     (let ((interval (plist-get pending :interval)))
       (when interval (list :learning-next-interval interval))))))

(defvar emacsvox-org-srs--confirm-hint nil
  "Non-nil during command confirmation, then the hint shown for this item.")

(defun emacsvox-org-srs--before-confirm (type &rest args)
  "Speak the question before Org-srs confirms TYPE with ARGS."
  (setq-local emacsvox-org-srs--current-type type
              emacsvox-speak-last-spoken-word-position nil
              emacsvox-org-srs--current-args args
              emacsvox-org-srs--phase 'question
              emacsvox-org-srs--item-bounds
              (cons (copy-marker (point-min)) (copy-marker (point-max))))
  (emacsvox-org-srs-review-mode 1)
  (when emacsvox-org-srs--confirm-hint
    ;; Resolve the key after activating the review map.
    (setq emacsvox-org-srs--confirm-hint
          (substitute-command-keys "Continue with \\[org-srs-item-confirm-command]")))
  (org-srs-review-add-hook-once
   'org-srs-review-continue-hook
   (lambda () (emacsvox-org-srs-review-mode -1))
   40)
  (let* ((started-p (not emacsvox-org-srs--session-active-p))
         (pending (emacsvox-org-srs--consume-pending-result))
         (count (and started-p (emacsvox-org-srs--pending-count)))
         (question (emacsvox-org-srs--item-content type args nil))
         (parts
          (delq
           nil
           (list
            (plist-get pending :text)
            (when started-p
              (if (integerp count)
                  (format "Review started. %d item%s pending."
                          count (if (= count 1) "" "s"))
                "Review started."))
            (concat "Question: " question)
            (and started-p emacsvox-speak-messages (not inhibit-message)
                 emacsvox-org-srs--confirm-hint)))))
    (setq emacsvox-org-srs--session-active-p t)
    (emacsvox-org-srs--submit
     (string-join parts " ")
     (emacsvox-org-srs--question-facts type count started-p pending)
     'state-change)))

(defun emacsvox-org-srs--at-item (function &rest args)
  "Run FUNCTION with ARGS at the start of the original review entry.
Org SRS finds card sides relative to point and blanks throughout the
accessible text.  Keep both reveal and review within the current item."
  (save-excursion
    (save-restriction
      (when-let* ((bounds emacsvox-org-srs--item-bounds))
        (unless (< (car bounds) (cdr bounds))
          (user-error "There is no current Org-srs review item"))
        (narrow-to-region (car bounds) (cdr bounds))
        (goto-char (point-min)))
      (apply function args))))

(defun emacsvox-org-srs--around-confirm (original &rest args)
  "Reveal the current item with ORIGINAL, or repeat an answer already shown.
Org SRS also calls ORIGINAL with ARGS to prepare the question and
without arguments to probe or clean up pending confirmations."
  (cond
   (args
    ;; Leave the package's echo visible.  The first question includes
    ;; this hint so a second submission cannot cut off the question.
    (let* ((emacsvox-org-srs--confirm-hint t)
           (presenter emacsvox--message-presenter)
           (emacsvox--message-presenter
            (lambda (arguments text)
              (or (equal text emacsvox-org-srs--confirm-hint)
                  (and presenter (funcall presenter arguments text))))))
      (apply original args)))
   ((or (not emacsvox-org-srs-review-mode)
        (not (ems-interactive-p 'org-srs-item-confirm-command)))
    (apply original args))
   ((eq emacsvox-org-srs--phase 'answer)
    (emacsvox-org-srs-speak-current))
   (t (emacsvox-org-srs--at-item #'funcall-interactively original))))

(defun emacsvox-org-srs--after-review (type &rest args)
  "Speak the answer after Org-srs reveals TYPE with ARGS."
  (unless emacsvox-org-srs--suppress-answer
    ;; The same position now holds a different word for speech.
    (setq-local emacsvox-org-srs--phase 'answer
                emacsvox-speak-last-spoken-word-position nil)
    (let ((answer (emacsvox-org-srs--at-item #'emacsvox-org-srs--item-content type args t)))
      (emacsvox-org-srs--submit
       (concat "Answer: " answer)
       (list :role 'learning-item
             :events '(learning-answer-revealed)
             :learning-phase 'answer
             :learning-item-kind (emacsvox-org-srs--item-kind type))
       'state-change))))

(defun emacsvox-org-srs--rating-symbol (rating)
  "Return plain semantic symbol for Org-srs RATING keyword."
  (when rating
    (intern (string-remove-prefix ":" (symbol-name rating)))))

(defun emacsvox-org-srs--format-interval (seconds)
  "Return a concise spoken description of SECONDS."
  (let* ((seconds (max 0 (round seconds)))
         (units '((86400 . "day") (3600 . "hour")
                  (60 . "minute") (1 . "second")))
         (remaining seconds)
         parts)
    (dolist (unit units)
      (when (and (> remaining 0) (< (length parts) 2))
        (let* ((size (car unit))
               (amount (/ remaining size)))
          (when (> amount 0)
            (push (format "%d %s%s" amount (cdr unit)
                          (if (= amount 1) "" "s"))
                  parts)
            (setq remaining (% remaining size))))))
    (if parts (string-join (nreverse parts) " and ") "now")))

(defun emacsvox-org-srs--after-rate ()
  "Capture the rating and next due interval for the next announcement."
  (let* ((rating (emacsvox-org-srs--rating-symbol org-srs-review-rating))
         (due (ignore-errors (apply #'org-srs-item-due-time org-srs-review-item)))
         (interval
          (and due
               (max 0 (round (org-srs-time-difference
                              due (org-srs-time-now))))))
         (label (if rating (capitalize (symbol-name rating)) "Rated")))
    (setq emacsvox-org-srs--pending-result
          (list
           :event 'learning-item-rated
           :rating rating
           :interval interval
           :text
           (if interval
               (format "%s. Next review in %s."
                       label (emacsvox-org-srs--format-interval interval))
             (concat label "."))))))

(defun emacsvox-org-srs--finish ()
  "Speak completion of the current Org-srs review session."
  (let* ((pending (emacsvox-org-srs--consume-pending-result))
         (content
          (string-join
           (delq nil (list (plist-get pending :text) "Review complete."))
           " "))
         (facts
          (append
           (list :role 'learning-session
                 :events (delq nil (list 'learning-session-finished
                                         (plist-get pending :event)))
                 :learning-phase 'result)
           (let ((rating (plist-get pending :rating)))
             (when rating (list :learning-rating rating)))
           (let ((interval (plist-get pending :interval)))
             (when interval (list :learning-next-interval interval))))))
    (setq emacsvox-org-srs--session-active-p nil)
    (let ((emacsvox-speak-messages nil))
      (message "Review complete"))
    (emacsvox-org-srs--submit content facts 'notification)))

(defun emacsvox-org-srs-speak-current ()
  "Repeat the current Org-srs question or revealed answer."
  (interactive)
  (unless emacsvox-org-srs--current-type
    (user-error "There is no current Org-srs review item"))
  (let* ((answer-p (eq emacsvox-org-srs--phase 'answer))
         (label (if answer-p "Answer: " "Question: "))
         (event (if answer-p
                    'learning-answer-revealed
                  'learning-question-presented)))
    (emacsvox-org-srs--submit
     (concat label
             (emacsvox-org-srs--at-item
              #'emacsvox-org-srs--item-content
              emacsvox-org-srs--current-type
              emacsvox-org-srs--current-args
              answer-p))
     (list :role 'learning-item
           :events (list event)
           :learning-phase (if answer-p 'answer 'question)
           :learning-item-kind
           (emacsvox-org-srs--item-kind emacsvox-org-srs--current-type))
     'notification)))

(defun emacsvox-org-srs--call-operation (interactive-p event text original args)
  "Run ORIGINAL with ARGS and present EVENT and TEXT during its continuation.

Only a direct command owns the result.  Org SRS advances synchronously,
so an error or a command outside a review cannot leave a confirmation for
a later question.  Postpone needs an interactive call to advance at all."
  (if (not interactive-p)
      (apply original args)
    (let ((emacsvox-org-srs--pending-result (list :event event :text text)))
      (apply #'funcall-interactively original args))))

(defun emacsvox-org-srs--around-postpone (original &rest args)
  "Announce an interactive postpone around ORIGINAL with ARGS."
  (emacsvox-org-srs--call-operation
   (ems-interactive-p 'org-srs-review-postpone)
   'learning-item-postponed "Item postponed." original args))

(defun emacsvox-org-srs--around-quit (original &rest args)
  "Suppress answer reveal while quitting via ORIGINAL with ARGS."
  (let ((interactive-p (ems-interactive-p 'org-srs-review-quit))
        (emacsvox-org-srs--suppress-answer t))
    (prog1 (apply original args)
      (when interactive-p
        (setq emacsvox-org-srs--session-active-p nil
              emacsvox-org-srs--pending-result nil)
        (emacsvox-org-srs--submit
         "Review stopped."
         '(:role learning-session :events (learning-session-stopped)
           :learning-phase result)
         'notification)))))

(defun emacsvox-org-srs--around-suspend (original &rest args)
  "Announce an interactive suspension around ORIGINAL with ARGS."
  (emacsvox-org-srs--call-operation
   (ems-interactive-p 'org-srs-review-suspend)
   'learning-item-suspended "Item suspended." original args))

(defun emacsvox-org-srs--around-undo (original &rest args)
  "Announce an interactive rating undo around ORIGINAL with ARGS."
  (emacsvox-org-srs--call-operation
   (ems-interactive-p 'org-srs-review-undo)
   'learning-rating-undone "Rating undone." original args))

(defun emacsvox-org-srs--around-redo (original &rest args)
  "Announce an interactive rating redo around ORIGINAL with ARGS."
  (emacsvox-org-srs--call-operation
   (ems-interactive-p 'org-srs-review-undo-redo)
   'learning-rating-redone "Rating restored." original args))

(defun emacsvox-org-srs--around-log-edit (original &rest args)
  "Skip typing and cell feedback while ORIGINAL edits a study table with ARGS."
  (let ((emacsvox--newline-echo-count 0)
        (emacsvox-org-table-after-movement-function #'ignore))
    (apply original args)))

(defun emacsvox-org-srs--edit-blanks (original &rest args)
  "Report the blanks changed by ORIGINAL with ARGS as a single edit."
  (if (not (or (ems-interactive-p 'org-srs-item-cloze-dwim)
               (ems-interactive-p 'org-srs-item-uncloze-dwim)))
      (apply original args)
    ;; The package calls these functions for each nonempty selection.
    ;; A table first removes the previous blanks, then makes new ones.
    (let* ((create org-srs-item-cloze-function)
           (remove-blanks org-srs-item-uncloze-function)
           (created 0) (removed 0)
           (org-srs-item-cloze-function
            (lambda (&rest fields)
              (let ((tick (buffer-chars-modified-tick)))
                (prog1 (apply create fields)
                  (unless (= tick (buffer-chars-modified-tick))
                    (cl-incf created))))))
           (org-srs-item-uncloze-function
            (lambda (start end)
              (let ((count (length (if (fboundp 'org-srs-item-cloze-collect-1)
                                       (org-srs-item-cloze-collect-1 start end)
                                     (org-srs-item-cloze-collect start end))))
                    (tick (buffer-chars-modified-tick)))
                (prog1 (funcall remove-blanks start end)
                  (unless (= tick (buffer-chars-modified-tick))
                    (cl-incf removed count)))))))
      (prog1 (apply original args)
        (when (or (> created 0) (> removed 0))
          (emacsvox-org-srs--submit
           (string-join
            (delq nil
                  (list (when (> removed 0)
                          (format "%d blank%s removed." removed (if (= 1 removed) "" "s")))
                        (when (> created 0)
                          (format "%d blank%s created." created (if (= 1 created) "" "s")))))
            " ")
           '(:role learning-item :events (learning-cloze-updated)
             :learning-phase result :learning-item-kind cloze)
           'edit 'modified-object))))))

(defun emacsvox-org-srs--after-create (&rest _)
  "Announce interactive creation of an Org-srs item."
  (when (ems-interactive-p 'org-srs-item-create)
    (emacsvox-org-srs--submit
     "Spaced-repetition item created."
     '(:role learning-item :events (learning-item-created)
       :learning-phase result)
     'edit)))

(defun emacsvox-org-srs--after-cloze-update (&rest _)
  "Announce an interactive update of Org-srs cloze items."
  (when (ems-interactive-p 'org-srs-item-cloze-update)
    (emacsvox-org-srs--submit
     "Cloze items updated."
     '(:role learning-item :events (learning-cloze-updated)
       :learning-phase result :learning-item-kind cloze)
     'edit)))

(defun emacsvox-org-srs--install ()
  "Install Emacsvox support for the loaded Org-srs package."
  (when emacsvox-org-srs-use-command-confirmation
    (setq org-srs-item-confirm #'org-srs-item-confirm-command))
  (remove-hook 'org-srs-review-finish-hook
               #'org-srs-review-message-review-done)
  (add-hook 'org-srs-item-before-confirm-hook
            #'emacsvox-org-srs--before-confirm)
  ;; With command confirmation, the after-review hook can run before
  ;; the card is unfolded.  Read the answer after the item's own hooks.
  (add-hook 'org-srs-item-after-confirm-hook
            #'emacsvox-org-srs--after-review 80)
  (add-hook 'org-srs-review-after-rate-hook
            #'emacsvox-org-srs--after-rate)
  (add-hook 'org-srs-review-finish-hook #'emacsvox-org-srs--finish)
  (dolist (advice
           '((emacsvox-aural-source-substring . emacsvox-org-srs--capture)
             (emacsvox-speak-spell-word . emacsvox-org-srs--spell)
             (org-srs-review-postpone . emacsvox-org-srs--around-postpone)
             (org-srs-item-confirm-command . emacsvox-org-srs--around-confirm)
             (org-srs-item-new . emacsvox-org-srs--around-log-edit)
             (org-srs-item-cloze-table-fields . emacsvox-org-srs--around-log-edit)
             (org-srs-item-cloze-dwim . emacsvox-org-srs--edit-blanks)
             (org-srs-item-uncloze-dwim . emacsvox-org-srs--edit-blanks)
             (org-srs-table-forward-star . emacsvox-org-srs--around-log-edit)
             (org-srs-review-quit . emacsvox-org-srs--around-quit)
             (org-srs-review-suspend . emacsvox-org-srs--around-suspend)
             (org-srs-review-undo . emacsvox-org-srs--around-undo)
             (org-srs-review-undo-redo . emacsvox-org-srs--around-redo)))
    (unless (advice-member-p (cdr advice) (car advice))
      (advice-add (car advice) :around (cdr advice))))
  (unless (advice-member-p #'emacsvox-org-srs--review-character
                           'emacsvox-speak--character-placeholder)
    (advice-add 'emacsvox-speak--character-placeholder
                :before-until #'emacsvox-org-srs--review-character))
  (dolist (advice
           '((org-srs-item-create . emacsvox-org-srs--after-create)
             (org-srs-item-cloze-update . emacsvox-org-srs--after-cloze-update)))
    (unless (advice-member-p (cdr advice) (car advice))
      (advice-add (car advice) :after (cdr advice)))))

(emacsvox-org-srs--install)

(provide 'emacsvox-org-srs)

;;; emacsvox-org-srs.el ends here

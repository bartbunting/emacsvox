;;; emacsvox-eat-completion.el --- Track terminal completions  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, Audio Desktop, eat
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

;; Use the prompt that owned Tab to distinguish an inline extension from
;; a list.  Keep the deadline and repeated candidate list in the same place.

;;; Code:

(require 'emacsvox-eat-editing)
(eval-when-compile (require 'cl-lib))

(defvar-local emacsvox-eat--completion-snapshot nil
  "Generation-scoped public screen state captured before terminal Tab input.")

(defvar-local emacsvox-eat--completion-timer nil
  "Timer that expires `emacsvox-eat--completion-snapshot'.")

(defvar-local emacsvox-eat--completion-serial 0
  "Monotonic identity for terminal completion transactions in this buffer.")

(defvar-local emacsvox-eat--last-completion-output nil
  "Latest quiesced terminal candidate/help-row presentation.")

(defconst emacsvox-eat--maximum-spoken-candidates 8
  "Maximum inferred terminal candidates spoken automatically at once.")

(defun emacsvox-eat--capture-completion (cursor)
  "Start a terminal completion transaction at EAT terminal CURSOR."
  (emacsvox-eat--cancel-completion)
  (emacsvox-eat--cancel-navigation)
  (setq emacsvox-eat--completion-serial
        (1+ emacsvox-eat--completion-serial))
  (when-let* ((cursor)
              (screen (emacsvox-eat--capture-view)))
    (let* ((started-at (float-time))
           (deadline (+ started-at emacsvox-eat--completion-timeout)))
      (setq emacsvox-eat--completion-snapshot
            (list
             :generation emacsvox-eat--generation
             :serial emacsvox-eat--completion-serial
             :started-at started-at
             :deadline deadline
             :screen screen)
            emacsvox-eat--completion-timer
            (run-at-time
             emacsvox-eat--completion-timeout nil
             #'emacsvox-eat--expire-completion
             (current-buffer) emacsvox-eat--generation
             emacsvox-eat--completion-serial)))))

(defun emacsvox-eat--cancel-completion (&optional reset)
  "Cancel pending completion and on RESET forget earlier candidate lists."
  (when reset (setq emacsvox-eat--last-completion-output nil))
  (when (timerp emacsvox-eat--completion-timer)
    (cancel-timer emacsvox-eat--completion-timer))
  (setq emacsvox-eat--completion-snapshot nil
        emacsvox-eat--completion-timer nil))

(defun emacsvox-eat--expire-completion (buffer generation serial)
  "Expire BUFFER's terminal completion identified by GENERATION and SERIAL."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (and emacsvox-eat--completion-snapshot
                 (= generation emacsvox-eat--generation)
                 (= serial emacsvox-eat--completion-serial)
                 (= serial
                    (plist-get emacsvox-eat--completion-snapshot :serial)))
        (setq emacsvox-eat--completion-snapshot nil
              emacsvox-eat--completion-timer nil)))))

(defun emacsvox-eat--completion-current-p ()
  "Return non-nil when the terminal completion transaction is current."
  (let ((snapshot emacsvox-eat--completion-snapshot))
    (if (and snapshot
             (= (plist-get snapshot :generation)
                emacsvox-eat--generation)
             (<= (float-time) (plist-get snapshot :deadline)))
        t
      (emacsvox-eat--cancel-completion)
      nil)))

(defun emacsvox-eat--screen-cursor-input (snapshot)
  "Return SNAPSHOT's wrapped visual input facts through the terminal cursor.
Full-width rows immediately before the cursor row are treated as visual wraps.
This is a conservative public-screen inference; no EAT wrap property is read."
  (when-let* ((text (plist-get snapshot :text))
              (offset (emacsvox-eat--navigation-coordinate snapshot :cursor-offset))
              (cursor-row (plist-get snapshot :cursor-row))
              (size (plist-get snapshot :size))
              (width (car size))
              ((integerp offset))
              ((<= 0 offset (length text)))
              ((integerp cursor-row))
              ((> width 0)))
    (let* ((rows (plist-get snapshot :rows))
           (prefix-rows
            (emacsvox-eat--split-screen-rows (substring text 0 offset)))
           (start cursor-row))
      (when (and (< cursor-row (length rows))
                 (= (length prefix-rows) (1+ cursor-row)))
        (while (and (> start 0)
                    (>= (string-width (nth (1- start) rows)) width))
          (setq start (1- start)))
        (list :text (mapconcat #'identity (nthcdr start prefix-rows) "")
              :start-row start)))))

(defun emacsvox-eat--screen-cursor-prefix (snapshot)
  "Return SNAPSHOT's wrapped visual input through the terminal cursor."
  (plist-get (emacsvox-eat--screen-cursor-input snapshot) :text))

(defun emacsvox-eat--completion-leading-rows-compatible-p
    (old old-input new new-input)
  "Return non-nil when OLD and NEW added no rows before their cursor inputs."
  (let* ((old-leading
          (emacsvox-eat--list-slice
           (plist-get old :rows) 0 (plist-get old-input :start-row)))
         (new-leading
          (emacsvox-eat--list-slice
           (plist-get new :rows) 0 (plist-get new-input :start-row)))
         (overlap
          (emacsvox-eat--suffix-prefix-row-overlap old-leading new-leading)))
    (or (equal old-leading new-leading)
        (and (> overlap 0) (<= (length new-leading) overlap)))))

(defun emacsvox-eat--escaped-character-p (text index)
  "Return non-nil when the character at TEXT INDEX is backslash-escaped."
  (let ((backslashes 0)
        (position (1- index)))
    (while (and (>= position 0) (= (aref text position) ?\\))
      (setq backslashes (1+ backslashes)
            position (1- position)))
    (= (% backslashes 2) 1)))

(defun emacsvox-eat--completion-display-field (prefix)
  "Return a conservative final displayed field from cursor PREFIX.
Backslash-escaped whitespace remains part of the field.  Quote-bearing input
returns nil because recognizing its logical word would require shell grammar."
  (unless (string-match-p "['\"]" prefix)
    (let* ((end (string-match-p "[[:space:]]*\\'" prefix))
           (start end))
      (while
          (and (> start 0)
               (let* ((index (1- start))
                      (character (aref prefix index)))
                 (or (not (memq character '(?\s ?\t ?\n ?\r)))
                     (emacsvox-eat--escaped-character-p prefix index))))
        (setq start (1- start)))
      (and (< start end) (substring prefix start end)))))

(defun emacsvox-eat--completion-label (displayed-field)
  "Return a concise path-aware label for DISPLAYED-FIELD."
  (let* ((length (length displayed-field))
         (directory-p
          (and (> length 0) (= (aref displayed-field (1- length)) ?/)))
         (trimmed
          (if directory-p (substring displayed-field 0 -1) displayed-field))
         (component (file-name-nondirectory trimmed)))
    (concat (if (zerop (length component)) trimmed component)
            (if directory-p "/" ""))))

(defun emacsvox-eat--inline-completion-change (old new)
  "Return conservative inline completion facts between OLD and NEW screens."
  (when (and old new
             (equal (plist-get old :generation)
                    (plist-get new :generation))
             (not (plist-get old :alternate-screen))
             (not (plist-get new :alternate-screen)))
    (let* ((diff (emacsvox-eat--screen-diff old new))
           (old-input (emacsvox-eat--screen-cursor-input old))
           (new-input (emacsvox-eat--screen-cursor-input new))
           (old-prefix (plist-get old-input :text))
           (new-prefix (plist-get new-input :text))
           (change
            (and old-prefix new-prefix
                 (emacsvox-eat--sequence-change old-prefix new-prefix))))
      (when (and change
                 (> (plist-get change :start) 0)
                 (>= (length new-prefix) (length old-prefix))
                 (emacsvox-eat--completion-leading-rows-compatible-p
                  old old-input new new-input)
                 (not (emacsvox-eat--complete-output-rows diff new)))
        (let* ((trimmed (string-trim-right new-prefix))
               (field (emacsvox-eat--completion-display-field new-prefix))
               (text
                (if field
                    (emacsvox-eat--completion-label field)
                  trimmed)))
          (when (and (stringp text) (not (string-empty-p text)))
            (list :text text :old old-prefix :new new-prefix
                  :change change :diff (plist-put diff :user-input t))))))))

(defun emacsvox-eat--pending-inline-completion (snapshot)
  "Return inline completion facts for pending transaction at SNAPSHOT."
  (when (emacsvox-eat--completion-current-p)
    (let ((old (plist-get emacsvox-eat--completion-snapshot :screen)))
      (if (not (plist-get old :alternate-screen))
          (emacsvox-eat--inline-completion-change old snapshot)
        ;; A redraw elsewhere in tmux is not a completion.  Only speak
        ;; an extension at the end of the same visible command row.
        (when-let* (((emacsvox-eat--alternate-editing-p))
                    ((plist-get snapshot :alternate-screen))
                    ((equal (plist-get old :size) (plist-get snapshot :size)))
                    (row (plist-get old :cursor-row))
                    ((eql row (plist-get snapshot :cursor-row)))
                    (before (nth row (plist-get old :rows)))
                    (after (nth row (plist-get snapshot :rows)))
                    ((and (string-prefix-p before after)
                          (not (string-blank-p (substring after (length before))))))
                    (input (emacsvox-eat--alternate-shell-input snapshot))
                    (field (emacsvox-eat--completion-display-field input)))
          (list :text (emacsvox-eat--completion-label field)
                :diff (plist-put (emacsvox-eat--screen-diff old snapshot)
                                 :user-input t)))))))

(defun emacsvox-eat--completion-input-compatible-p (old-input new-input)
  "Return non-nil when NEW-INPUT can be a redraw of OLD-INPUT."
  (or (equal old-input new-input)
      (when-let* ((change
                   (and old-input new-input
                        (emacsvox-eat--sequence-change old-input new-input))))
        (and (> (plist-get change :start) 0)
             (>= (length new-input) (length old-input))))))

(defun emacsvox-eat--completion-row-items (row)
  "Return conservatively inferred candidate items from terminal ROW.
Two or more spaces may separate columns.  A resulting cell containing any
whitespace is treated as descriptive or ambiguous, so the row is not split."
  (let* ((trimmed (string-trim row))
         (items (and (not (string-empty-p trimmed))
                     (split-string trimmed "[ \t]\\{2,\\}" t))))
    (when (and items
               (cl-every
                (lambda (item) (not (string-match-p "[[:space:]]" item)))
                items))
      items)))

(defun emacsvox-eat--completion-items (rows)
  "Return inferred candidate items from ROWS, or nil for row-oriented output."
  (let ((nonempty
         (cl-remove-if
          (lambda (row) (string-empty-p (string-trim row))) rows))
        items
        valid-p)
    (setq valid-p (not (null nonempty)))
    (dolist (row nonempty)
      (if-let* ((row-items (emacsvox-eat--completion-row-items row)))
          (setq items (append items row-items))
        (setq valid-p nil)))
    (and valid-p items)))

(defun emacsvox-eat--completion-signature (layout rows &optional items)
  "Return a stable normalized signature for completion LAYOUT, ROWS, and ITEMS."
  (list
   layout
   (mapcar
    (lambda (text)
      (string-trim-right (emacsvox-eat--sanitize-output-row text)))
    (if (eq layout 'items) items rows))))

(defun emacsvox-eat--completion-repeated-p (completion)
  "Return non-nil when COMPLETION repeats the retained completion output."
  (and emacsvox-eat--last-completion-output
       (equal (plist-get completion :signature)
              (plist-get emacsvox-eat--last-completion-output :signature))))

(defun emacsvox-eat--completion-output-change (old new)
  "Return candidate/help-row facts between OLD and NEW terminal screens.
Rows are preserved exactly.  `:confidence' is `anchored' when the old screen
through its input row remains as a prefix after scroll alignment, and
`unanchored' when only the redrawn cursor input provides an association."
  (when (and old new
             (equal (plist-get old :generation)
                    (plist-get new :generation))
             (not (plist-get old :alternate-screen))
             (not (plist-get new :alternate-screen)))
    (when-let* ((old-input (emacsvox-eat--screen-cursor-input old))
                (new-input (emacsvox-eat--screen-cursor-input new))
                ((emacsvox-eat--completion-input-compatible-p
                  (plist-get old-input :text) (plist-get new-input :text)))
                (old-cursor-row (plist-get old :cursor-row))
                (new-start-row (plist-get new-input :start-row))
                ((integerp old-cursor-row))
                ((integerp new-start-row)))
      (let* ((old-leading
              (emacsvox-eat--list-slice
               (plist-get old :rows) 0
               (plist-get old-input :start-row)))
             (old-through-input
              (emacsvox-eat--list-slice
               (plist-get old :rows) 0
               (min (length (plist-get old :rows))
                    (1+ old-cursor-row))))
             (new-leading
              (emacsvox-eat--list-slice
               (plist-get new :rows) 0
               (min (length (plist-get new :rows)) new-start-row)))
             (overlap
              (emacsvox-eat--suffix-prefix-row-overlap
               old-through-input new-leading))
             (rows
              (cond
               ((> overlap 0) (nthcdr overlap new-leading))
               ;; Inline completion can repaint in multiple chunks.  If its
               ;; input redraw is observed before the inline classifier can
               ;; settle, unchanged history above the prompt is not candidate
               ;; output and must not consume the completion transaction.
               ((equal old-leading new-leading) nil)
               (t new-leading))))
        (when (cl-some
               (lambda (row) (not (string-empty-p (string-trim row))))
               rows)
          (let* ((diff (emacsvox-eat--screen-diff old new))
                 (retained-rows (copy-sequence rows))
                 (content-rows
                  (cl-remove-if
                   (lambda (row) (string-empty-p (string-trim row)))
                   retained-rows))
                 (items (emacsvox-eat--completion-items retained-rows))
                 (layout (if items 'items 'rows)))
            (list
             :rows retained-rows
             :row-count (length content-rows)
             :items items
             :item-count (and items (length items))
             :layout layout
             :signature
             (emacsvox-eat--completion-signature
              layout retained-rows items)
             :confidence (if (> overlap 0) 'anchored 'unanchored)
             :old-input (plist-get old-input :text)
             :new-input (plist-get new-input :text)
             :diff (plist-put diff :user-input t))))))))

(defun emacsvox-eat--pending-completion-output (snapshot)
  "Return candidate/help rows for the pending transaction at SNAPSHOT."
  (when (emacsvox-eat--completion-current-p)
    (emacsvox-eat--completion-output-change
     (plist-get emacsvox-eat--completion-snapshot :screen) snapshot)))

(defun emacsvox-eat--present-inline-completion (text)
  "Present inline terminal completion TEXT as one semantic transaction."
  (when-let* ((content (emacsvox-eat--bounded-output (list text))))
    (emacsvox-eat--submit
     content '(:role candidate :events (completion-input-updated))
     'state-change)))

(defun emacsvox-eat--completion-count-text (completion)
  "Return an accurate count announcement for terminal COMPLETION."
  (let* ((item-count (plist-get completion :item-count))
         (row-count (plist-get completion :row-count))
         (items-p (integerp item-count))
         (count (if items-p item-count row-count))
         (noun (if items-p "candidate" "completion row"))
         (unanchored-p
          (eq (plist-get completion :confidence) 'unanchored)))
    (concat
     (cond
      ((plist-get completion :repeated) "Same ")
      (unanchored-p "At least ")
      (t ""))
     (number-to-string count)
     (if unanchored-p " visible " " ")
     noun
     (if (= count 1) "" "s"))))

(defun emacsvox-eat--bounded-completion-items (items)
  "Return bounded automatic speech for inferred candidate ITEMS."
  (let* ((total (length items))
         (shown-count (min total emacsvox-eat--maximum-spoken-candidates))
         (text
          (emacsvox-eat--bounded-output
           (emacsvox-eat--list-slice items 0 shown-count))))
    (when (> total shown-count)
      (setq text
            (concat
             text "\n"
             (format "%d additional candidates not spoken"
                     (- total shown-count)))))
    text))

(defun emacsvox-eat--present-completion-output (completion)
  "Present terminal candidate/help-row COMPLETION as one transaction."
  (let* ((count (emacsvox-eat--completion-count-text completion))
         (body
          (unless (plist-get completion :repeated)
            (if (eq (plist-get completion :layout) 'items)
                (emacsvox-eat--bounded-completion-items
                 (plist-get completion :items))
              (emacsvox-eat--bounded-output
               (plist-get completion :rows)))))
         (content (if body (concat count "\n" body) count)))
    (unless (string-empty-p content)
      (emacsvox-eat--submit content '(:role candidate :events (operation-completed))
               'state-change))))

(defun emacsvox-eat--finish-completion (snapshot)
  "Resolve an inline extension or candidate list shown in SNAPSHOT.
Keep a candidate list for a second Tab at this prompt."
  (let* ((inline (emacsvox-eat--pending-inline-completion snapshot))
         (completion (or inline (emacsvox-eat--pending-completion-output snapshot))))
    (when completion
      (emacsvox-eat--retain-screen-change (plist-get completion :diff) snapshot)
      (emacsvox-eat--cancel-completion)
      (emacsvox-eat--diagnose-output 'presentation-selected 'completion)
      (if inline
          (progn
            (setq emacsvox-eat--last-completion-output nil)
            (emacsvox-eat--present-inline-completion (plist-get inline :text)))
        (setq emacsvox-eat--last-completion-output
              (plist-put completion :repeated (emacsvox-eat--completion-repeated-p completion)))
        (emacsvox-eat--present-completion-output emacsvox-eat--last-completion-output))
      t)))

(provide 'emacsvox-eat-completion)
;;; emacsvox-eat-completion.el ends here

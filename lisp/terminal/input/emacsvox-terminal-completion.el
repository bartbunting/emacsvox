;;; emacsvox-terminal-completion.el --- Track terminal completions  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, Audio Desktop, terminals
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

(require 'emacsvox-terminal-editing)
(require 'emacsvox-terminal-motion)
(require 'emacsvox-terminal-focus)
(require 'emacsvox-terminal-presentation)
(eval-when-compile (require 'cl-lib))

(defvar-local emacsvox-terminal--completion-snapshot nil
  "Generation-scoped public screen state captured before terminal Tab input.")

(defvar-local emacsvox-terminal--completion-serial 0
  "Monotonic identity for terminal completion transactions in this buffer.")

(defvar-local emacsvox-terminal--last-completion-output nil
  "Latest quiesced terminal candidate/help-row presentation.")

(defconst emacsvox-terminal--maximum-spoken-candidates 8
  "Maximum inferred terminal candidates spoken automatically at once.")

(defun emacsvox-terminal--capture-completion (cursor)
  "Start a terminal completion transaction at terminal CURSOR."
  (emacsvox-terminal--cancel-completion)
  (emacsvox-terminal--cancel-navigation)
  (setq emacsvox-terminal--completion-serial
        (1+ emacsvox-terminal--completion-serial))
  (when-let* ((cursor)
              (screen (emacsvox-terminal--capture-view)))
    (let* ((started-at (float-time))
           (deadline (+ started-at emacsvox-terminal--completion-timeout)))
      (setq emacsvox-terminal--completion-snapshot
            (list
             :generation emacsvox-terminal--generation
             :serial emacsvox-terminal--completion-serial
             :started-at started-at
             :deadline deadline
             :screen screen))
      (emacsvox-terminal--arm 'emacsvox-terminal--completion-timer emacsvox-terminal--completion-timeout nil
            #'emacsvox-terminal--expire-completion (current-buffer) emacsvox-terminal--generation emacsvox-terminal--completion-serial))))

(defun emacsvox-terminal--cancel-completion (&optional reset)
  "Cancel pending completion and on RESET forget earlier candidate lists."
  (when reset (setq emacsvox-terminal--last-completion-output nil))
  (emacsvox-terminal--disarm 'emacsvox-terminal--completion-timer)
  (setq emacsvox-terminal--completion-snapshot nil))

(defun emacsvox-terminal--completion-deadline ()
  "Retire the unanswered Tab without replacing a newer decision."
  (emacsvox-terminal--cancel-completion)
  (when (memq (emacsvox-terminal--decision-reason) '(nil completion-pending))
    (emacsvox-terminal--diagnose-output 'retained 'completion-unconfirmed)))

(defun emacsvox-terminal--expire-completion (buffer generation serial)
  "Expire BUFFER's terminal completion identified by GENERATION and SERIAL."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (and emacsvox-terminal--completion-snapshot
                 (= generation emacsvox-terminal--generation)
                 (= serial emacsvox-terminal--completion-serial)
                 (= serial
                    (plist-get emacsvox-terminal--completion-snapshot :serial)))
        (emacsvox-terminal--completion-deadline)))))

(defun emacsvox-terminal--completion-current-p ()
  "Return non-nil when the terminal completion transaction is current."
  (when-let* ((snapshot emacsvox-terminal--completion-snapshot))
    (cond
     ((/= (plist-get snapshot :generation) emacsvox-terminal--generation)
      (emacsvox-terminal--cancel-completion) nil)
     ((<= (float-time) (plist-get snapshot :deadline)) t)
     (t (emacsvox-terminal--completion-deadline) nil))))

(defun emacsvox-terminal--screen-cursor-input (snapshot)
  "Return SNAPSHOT's wrapped visual input facts through the terminal cursor.
Full-width rows immediately before the cursor row are treated as visual wraps.
Infer wrapping only from the public screen."
  (when-let* ((text (plist-get snapshot :text))
              (offset (emacsvox-terminal--navigation-coordinate snapshot :cursor-offset))
              (cursor-row (plist-get snapshot :cursor-row))
              (size (plist-get snapshot :size))
              (width (car size))
              ((integerp offset))
              ((<= 0 offset (length text)))
              ((integerp cursor-row))
              ((> width 0)))
    (let* ((rows (plist-get snapshot :rows))
           (prefix-rows
            (emacsvox-terminal--split-screen-rows (substring text 0 offset)))
           (start cursor-row))
      (when (and (< cursor-row (length rows))
                 (= (length prefix-rows) (1+ cursor-row)))
        (while (and (> start 0)
                    (>= (string-width (nth (1- start) rows)) width))
          (setq start (1- start)))
        (list :text (mapconcat #'identity (nthcdr start prefix-rows) "")
              :start-row start)))))

(defun emacsvox-terminal--screen-cursor-prefix (snapshot)
  "Return SNAPSHOT's wrapped visual input through the terminal cursor."
  (plist-get (emacsvox-terminal--screen-cursor-input snapshot) :text))

(defun emacsvox-terminal--completion-leading-rows-compatible-p
    (old old-input new new-input)
  "Return non-nil when OLD and NEW added no rows before their cursor inputs."
  (let* ((old-leading
          (emacsvox-terminal--list-slice
           (plist-get old :rows) 0 (plist-get old-input :start-row)))
         (new-leading
          (emacsvox-terminal--list-slice
           (plist-get new :rows) 0 (plist-get new-input :start-row)))
         (overlap
          (emacsvox-terminal--suffix-prefix-row-overlap old-leading new-leading)))
    (or (equal old-leading new-leading)
        (and (> overlap 0) (<= (length new-leading) overlap)))))

(defun emacsvox-terminal--escaped-character-p (text index)
  "Return non-nil when the character at TEXT INDEX is backslash-escaped."
  (let ((backslashes 0)
        (position (1- index)))
    (while (and (>= position 0) (= (aref text position) ?\\))
      (setq backslashes (1+ backslashes)
            position (1- position)))
    (= (% backslashes 2) 1)))

(defun emacsvox-terminal--completion-display-field (prefix)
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
                     (emacsvox-terminal--escaped-character-p prefix index))))
        (setq start (1- start)))
      (and (< start end) (substring prefix start end)))))

(defun emacsvox-terminal--completion-label (displayed-field)
  "Return a concise path-aware label for DISPLAYED-FIELD."
  (let* ((length (length displayed-field))
         (directory-p
          (and (> length 0) (= (aref displayed-field (1- length)) ?/)))
         (trimmed
          (if directory-p (substring displayed-field 0 -1) displayed-field))
         (component (file-name-nondirectory trimmed)))
    (concat (if (zerop (length component)) trimmed component)
            (if directory-p "/" ""))))

(defun emacsvox-terminal--inline-completion-change (old new)
  "Return conservative inline completion facts between OLD and NEW screens."
  (when (and old new
             (equal (plist-get old :generation)
                    (plist-get new :generation))
             (not (plist-get old :alternate-screen))
             (not (plist-get new :alternate-screen)))
    (let* ((diff (emacsvox-terminal--screen-diff old new))
           (old-input (emacsvox-terminal--screen-cursor-input old))
           (new-input (emacsvox-terminal--screen-cursor-input new))
           (old-prefix (plist-get old-input :text))
           (new-prefix (plist-get new-input :text))
           (change
            (and old-prefix new-prefix
                 (emacsvox-terminal--sequence-change old-prefix new-prefix))))
      (when (and change
                 (> (plist-get change :start) 0)
                 (>= (length new-prefix) (length old-prefix))
                 (emacsvox-terminal--completion-leading-rows-compatible-p
                  old old-input new new-input)
                 (not (emacsvox-terminal--complete-output-rows diff new)))
        (let* ((trimmed (string-trim-right new-prefix))
               (field (emacsvox-terminal--completion-display-field new-prefix))
               (text
                (if field
                    (emacsvox-terminal--completion-label field)
                  trimmed)))
          (when (and (stringp text) (not (string-empty-p text)))
            (list :text text :old old-prefix :new new-prefix
                  :change change :diff (plist-put diff :user-input t))))))))

(defun emacsvox-terminal--pending-inline-completion (snapshot)
  "Return inline completion facts for pending transaction at SNAPSHOT."
  (when (emacsvox-terminal--completion-current-p)
    (let ((old (plist-get emacsvox-terminal--completion-snapshot :screen)))
      (if (not (plist-get old :alternate-screen))
          (emacsvox-terminal--inline-completion-change old snapshot)
        ;; A redraw elsewhere in tmux is not a completion.  Only speak
        ;; an extension at the end of the same visible command row.
        (when-let* (((emacsvox-terminal--alternate-editing-p))
                    ((plist-get snapshot :alternate-screen))
                    ((equal (plist-get old :size) (plist-get snapshot :size)))
                    (row (plist-get old :cursor-row))
                    ((eql row (plist-get snapshot :cursor-row)))
                    (before (emacsvox-terminal--shell-command-line old row))
                    (after (emacsvox-terminal--shell-command-line snapshot row))
                    ((and (string-prefix-p before after)
                          (not (string-blank-p (substring after (length before))))))
                    (input (emacsvox-terminal--alternate-shell-input snapshot))
                    (field (emacsvox-terminal--completion-display-field input)))
          (list :text (emacsvox-terminal--completion-label field)
                :diff (plist-put (emacsvox-terminal--screen-diff old snapshot)
                                 :user-input t)))))))

(defun emacsvox-terminal--completion-input-compatible-p (old-input new-input)
  "Return non-nil when NEW-INPUT can be a redraw of OLD-INPUT."
  (or (equal old-input new-input)
      (when-let* ((change
                   (and old-input new-input
                        (emacsvox-terminal--sequence-change old-input new-input))))
        (and (> (plist-get change :start) 0)
             (>= (length new-input) (length old-input))))))

(defun emacsvox-terminal--completion-row-items (row)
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

(defun emacsvox-terminal--completion-items (rows)
  "Return inferred candidate items from ROWS, or nil for row-oriented output."
  (let ((nonempty
         (cl-remove-if
          (lambda (row) (string-empty-p (string-trim row))) rows))
        items
        valid-p)
    (setq valid-p (not (null nonempty)))
    (dolist (row nonempty)
      (if-let* ((row-items (emacsvox-terminal--completion-row-items row)))
          (setq items (append items row-items))
        (setq valid-p nil)))
    (and valid-p items)))

(defun emacsvox-terminal--completion-signature (layout rows &optional items)
  "Return a stable normalized signature for completion LAYOUT, ROWS, and ITEMS."
  (list
   layout
   (mapcar
    (lambda (text)
      (string-trim-right (emacsvox-terminal--sanitize-output-row text)))
    (if (eq layout 'items) items rows))))

(defun emacsvox-terminal--completion-repeated-p (completion)
  "Return non-nil when COMPLETION repeats the retained completion output."
  (and emacsvox-terminal--last-completion-output
       (equal (plist-get completion :signature)
              (plist-get emacsvox-terminal--last-completion-output :signature))))

(defun emacsvox-terminal--completion-output-change (old new)
  "Return candidate/help-row facts between OLD and NEW terminal screens.
Rows are preserved exactly.  `:confidence' is `anchored' when the old screen
through its input row remains as a prefix after scroll alignment, and
`unanchored' when only the redrawn cursor input provides an association."
  (when (and old new
             (equal (plist-get old :generation)
                    (plist-get new :generation))
             (not (plist-get old :alternate-screen))
             (not (plist-get new :alternate-screen)))
    (when-let* ((old-input (emacsvox-terminal--screen-cursor-input old))
                (new-input (emacsvox-terminal--screen-cursor-input new))
                ((emacsvox-terminal--completion-input-compatible-p
                  (plist-get old-input :text) (plist-get new-input :text)))
                (old-cursor-row (plist-get old :cursor-row))
                (new-start-row (plist-get new-input :start-row))
                ((integerp old-cursor-row))
                ((integerp new-start-row)))
      (let* ((old-leading
              (emacsvox-terminal--list-slice
               (plist-get old :rows) 0
               (plist-get old-input :start-row)))
             (old-through-input
              (emacsvox-terminal--list-slice
               (plist-get old :rows) 0
               (min (length (plist-get old :rows))
                    (1+ old-cursor-row))))
             (new-leading
              (emacsvox-terminal--list-slice
               (plist-get new :rows) 0
               (min (length (plist-get new :rows)) new-start-row)))
             (overlap
              (emacsvox-terminal--suffix-prefix-row-overlap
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
          (let* ((diff (emacsvox-terminal--screen-diff old new))
                 (retained-rows (copy-sequence rows))
                 (content-rows
                  (cl-remove-if
                   (lambda (row) (string-empty-p (string-trim row)))
                   retained-rows))
                 (items (emacsvox-terminal--completion-items retained-rows))
                 (layout (if items 'items 'rows)))
            (list
             :rows retained-rows
             :row-count (length content-rows)
             :items items
             :item-count (and items (length items))
             :layout layout
             :signature
             (emacsvox-terminal--completion-signature
              layout retained-rows items)
             :confidence (if (> overlap 0) 'anchored 'unanchored)
             :old-input (plist-get old-input :text)
             :new-input (plist-get new-input :text)
             :diff (plist-put diff :user-input t))))))))

(defun emacsvox-terminal--pending-completion-output (snapshot)
  "Return candidate/help rows for the pending transaction at SNAPSHOT."
  (when (emacsvox-terminal--completion-current-p)
    (emacsvox-terminal--completion-output-change
     (plist-get emacsvox-terminal--completion-snapshot :screen) snapshot)))

(defun emacsvox-terminal--present-inline-completion (text)
  "Present inline terminal completion TEXT as one semantic transaction."
  (when-let* ((content (emacsvox-terminal--bounded-output (list text))))
    (emacsvox-terminal--submit
     content '(:role candidate :events (completion-input-updated))
     'state-change)))

(defun emacsvox-terminal--completion-count-text (completion)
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

(defun emacsvox-terminal--bounded-completion-items (items)
  "Return bounded automatic speech for inferred candidate ITEMS."
  (let* ((total (length items))
         (shown-count (min total emacsvox-terminal--maximum-spoken-candidates))
         (text
          (emacsvox-terminal--bounded-output
           (emacsvox-terminal--list-slice items 0 shown-count))))
    (when (> total shown-count)
      (setq text
            (concat
             text "\n"
             (format "%d additional candidates not spoken"
                     (- total shown-count)))))
    text))

(defun emacsvox-terminal--present-completion-output (completion)
  "Present terminal candidate/help-row COMPLETION as one transaction."
  (let* ((count (emacsvox-terminal--completion-count-text completion))
         (body
          (unless (plist-get completion :repeated)
            (if (eq (plist-get completion :layout) 'items)
                (emacsvox-terminal--bounded-completion-items
                 (plist-get completion :items))
              (emacsvox-terminal--bounded-output
               (plist-get completion :rows)))))
         (content (if body (concat count "\n" body) count)))
    (unless (string-empty-p content)
      (emacsvox-terminal--submit content '(:role candidate :events (operation-completed))
               'state-change))))

(defun emacsvox-terminal--completion-response (snapshot)
  "Resolve an inline extension or candidate list shown in SNAPSHOT.
Keep a candidate list for a second Tab at this prompt."
  (let* ((inline (emacsvox-terminal--pending-inline-completion snapshot))
         (completion (or inline (emacsvox-terminal--pending-completion-output snapshot))))
    (when completion
      (emacsvox-terminal--retain-screen-change (plist-get completion :diff) snapshot)
      (emacsvox-terminal--cancel-completion)
      (if inline
          (progn
            (setq emacsvox-terminal--last-completion-output nil)
            (list 'inline 'completion (plist-get inline :text)))
        (setq emacsvox-terminal--last-completion-output
              (plist-put completion :repeated (emacsvox-terminal--completion-repeated-p completion)))
        (list 'candidates 'completion emacsvox-terminal--last-completion-output)))))

(provide 'emacsvox-terminal-completion)
;;; emacsvox-terminal-completion.el ends here

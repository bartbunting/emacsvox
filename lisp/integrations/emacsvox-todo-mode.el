;;; emacsvox-todo-mode.el --- speech-enable todo -*- lexical-binding: t; -*-

;; Copyright (c) 1995 -- 2024, T. V. Raman
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, todo-mode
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
;; todo-mode (part of Emacs 21) provides todo-lists that can be
;; integrated with the Emacs calendar.
;; This module speech-enables todo-mode
;;; Code:

;;; Dependencies and declarations:

(require 'emacsvox-preamble)
(require 'emacsvox-input-protection)
(require 'todo-mode)

;;;   Advice interactive commands:

(defvar emacsvox-todo--moving-from nil
  "Source buffer while Todo relocates items using their plain text.")

(defun emacsvox-todo--item-text (text start)
  "Keep the speech marks on a copy of TEXT taken at START."
  (let* ((end (+ start (length text)))
         (copy (emacsvox--protect-choice-text text start end)))
    ;; Preserve an explicit mute without copying search highlights,
    ;; dates hidden for display or the priority prefix.
    (dolist (overlay (overlays-in start end))
      (when (emacsvox-aural-voice-inaudible-p (overlay-get overlay 'personality))
        (let ((from (- (max start (overlay-start overlay)) start))
              (to (- (min end (overlay-end overlay)) start)))
          (when (< from to)
            (when (eq copy text) (setq copy (copy-sequence text)))
            (put-text-property from to 'personality 'inaudible copy)
            (emacsvox--overlay-nonsticky from to '(personality) copy)))))
    copy))

(defun emacsvox-todo--moving-item (text)
  "Restore the original speech marks on an item returned as plain TEXT."
  (if (not (and text (eq emacsvox-todo--moving-from (current-buffer))))
      text
    (save-match-data
      (save-excursion
        (emacsvox-todo--item-text text (todo-item-start))))))

(defvar emacsvox-todo--restoring nil
  "Original position while Todo converts completed items back to tasks.")

(defun emacsvox-todo--restore (original &rest args)
  "Remember which items ORIGINAL is restoring with ARGS."
  (let ((emacsvox-todo--restoring (point-marker)))
    (unwind-protect (apply original args)
      (set-marker emacsvox-todo--restoring nil))))

(advice-add 'todo-item-undone :around #'emacsvox-todo--restore)

(defun emacsvox-todo--restored-text (text)
  "Keep marks when Todo strips completion dates and optional comments from TEXT.
Todo builds one string for all marked tasks in their original order."
  (save-excursion
    (save-match-data
      (let ((marked (assoc (todo-current-category) todo-categories-with-marks))
            (from 0)
            parts)
        (goto-char (if marked (point-min) emacsvox-todo--restoring))
        (unless marked (todo-item-start))
        (while (and (< from (length text))
                    (re-search-forward todo-done-string-start nil t))
          (when (or (not marked) (todo-marked-item-p))
            (let* ((start (search-forward "] " (line-end-position)))
                   (next (string-match todo-item-start text (1+ from)))
                   (part (substring text from (and next (1- next)))))
              (push (emacsvox-todo--item-text part start) parts)
              (setq from (or next (length text))))))
        (if (= from (length text)) (string-join (nreverse parts) "\n") text)))))

(defun emacsvox-todo--relocate (original &rest args)
  "Keep marks when ORIGINAL copies items before deleting them with ARGS."
  (let ((emacsvox-todo--moving-from (current-buffer)))
    (when (and emacsvox-todo--restoring
               (eq (marker-buffer emacsvox-todo--restoring) (current-buffer))
               (stringp (car args)) (nth 2 args))
      (setq args (cons (emacsvox-todo--restored-text (car args)) (cdr args))))
    ;; Todo distinguishes a move within the category from inserting an
    ;; item by testing whether the priority command was interactive.
    (if (ems-interactive-p 'todo-set-item-priority)
        (apply #'funcall-interactively original args)
      (apply original args))))

(advice-add 'todo-item-string :filter-return #'emacsvox-todo--moving-item)
(dolist (command '(todo-set-item-priority todo-item-done todo-move-item))
  (advice-add command :around #'emacsvox-todo--relocate))

(defvar emacsvox-todo--editing nil
  "Non-nil while Todo reads or copies an item for insertion.")

(defun emacsvox-todo--indented-copy (start end)
  "Keep speech marks on START to END when Todo indents continuation lines."
  (replace-regexp-in-string
   "\\(\n\\)[^[:blank:]]" "\n\t"
   (emacsvox-todo--item-text (buffer-substring-no-properties start end) start)
   nil nil 1))

(defvar emacsvox-todo--region nil
  "Selected text as it will appear after the date on a new task.")

(defun emacsvox-todo--edit-text (original &rest args)
  "Preserve speech marks through the initial value and edits by ORIGINAL with ARGS."
  (let ((emacsvox-todo--moving-from (current-buffer))
        (emacsvox-todo--editing t)
        (emacsvox-todo--region
         (when (and (eq (nth 4 args) 'region) (use-region-p))
           (emacsvox-todo--indented-copy (region-beginning) (region-end))))
        (minibuffer-allow-text-properties t))
    (apply original args)))

(dolist (command '(todo-edit-item--text todo-insert-item--basic))
  (advice-add command :around #'emacsvox-todo--edit-text))

(defun emacsvox-todo--plain-item (args)
  "Keep speech marks in ARGS without importing minibuffer formatting or actions."
  (if (not (and emacsvox-todo--editing (stringp (car args))))
      args
    (let ((item (car args)))
      (when (and emacsvox-todo--region (not (string-empty-p emacsvox-todo--region))
                 (string-suffix-p emacsvox-todo--region item))
        (setq item (concat (substring item 0 (- (length emacsvox-todo--region)))
                           emacsvox-todo--region)))
      (cons (emacsvox--plain-yank-choice item) (cdr args)))))

(advice-add 'todo-insert-with-overlays :filter-args #'emacsvox-todo--plain-item)

(defun emacsvox-todo--indirect-mutes ()
  "Keep explicit mutes in the indirect task editor, which has its own overlays."
  (when-let* ((source (buffer-base-buffer))
              (start (point-min)) (end (point-max)))
    (dolist (overlay (with-current-buffer source (overlays-in start end)))
      (when (emacsvox-aural-voice-inaudible-p (overlay-get overlay 'personality))
        (overlay-put (make-overlay (max start (overlay-start overlay))
                                   (min end (overlay-end overlay)))
                     'personality 'inaudible)))))

(add-hook 'todo-edit-mode-hook #'emacsvox-todo--indirect-mutes)

(defun emacsvox-todo--restore-copy (start text)
  "Reapply marks on an exact copy of TEXT at START."
  (let ((end (+ start (length text))))
    (when (and text (<= (point-min) start end (point-max))
               (equal text (buffer-substring-no-properties start end)))
      (emacsvox--restore-inserted-masks start (emacsvox-aural--mask-passwords text))
      (emacsvox--restore-inserted-voices start end text))))

(defun emacsvox-todo--filter-read (operation file &rest args)
  "Keep speech marks on a copy of FILE read by OPERATION with ARGS.
Todo reads files into a temporary buffer, then removes headings,
adds labels and discards unmatched tasks.  Match before those edits."
  (let* ((inhibit-file-name-handlers
          (cons #'emacsvox-todo--filter-read
                (and (eq inhibit-file-name-operation operation)
                     inhibit-file-name-handlers)))
         (inhibit-file-name-operation operation)
         (start (point))
         (result (apply operation file args)))
    (when-let* (((eq operation 'insert-file-contents))
                ((not (car args)))
                (source (get-file-buffer file))
                ((not (eq source (current-buffer))))
                ((= (buffer-size source) (cadr result))))
      (save-match-data
        (emacsvox-todo--restore-copy
         start
         (with-current-buffer source
           (save-restriction
             (widen)
             (emacsvox-todo--item-text
              (buffer-substring-no-properties (point-min) (point-max)) (point-min)))))))
    result))

(put 'emacsvox-todo--filter-read 'operations '(insert-file-contents))

(defun emacsvox-todo--filter-items (original filter files)
  "Keep marks from the open FILES while ORIGINAL builds FILTER results."
  (let (sources)
    (dolist (file files)
      (when (get-file-buffer file) (push file sources))
      (when (and (eq filter 'regexp) todo-filter-done-items)
        (let ((archive (concat (file-name-sans-extension file) ".toda")))
          (when (get-file-buffer archive) (push archive sources)))))
    (let ((file-name-handler-alist
           (if (not sources) file-name-handler-alist
             (cons (cons (concat "\\`" (regexp-opt sources) "\\'")
                         #'emacsvox-todo--filter-read)
                   file-name-handler-alist))))
      (funcall original filter files))))

(advice-add 'todo-filter-items-1 :around #'emacsvox-todo--filter-items)

(defun emacsvox-todo--finish-edit (original &rest args)
  "Preserve marks when ORIGINAL with ARGS rewrites a whole item to indent it."
  (let* ((source (buffer-base-buffer))
         (start (point-min))
         (copy (when (and source (save-excursion
                                   (goto-char start)
                                   (re-search-forward "\n[^[:blank:]]" nil t)))
                 (emacsvox-todo--indented-copy start (point-max)))))
    (prog1 (apply original args)
      (when (and copy (eq source (current-buffer)))
        (emacsvox-todo--restore-copy start copy)))))

(advice-add 'todo-edit-quit :around #'emacsvox-todo--finish-edit)

(defvar emacsvox-todo--archive-source nil
  "Source buffer while Todo archives a complete category's done section.")

(defun emacsvox-todo--archive (original &rest args)
  "Keep speech marks during individual and bulk archiving by ORIGINAL with ARGS."
  (let ((emacsvox-todo--archive-source (and (car args) (current-buffer))))
    (apply #'emacsvox-todo--relocate original args)))

(advice-add 'todo-archive-done-item :around #'emacsvox-todo--archive)

(defun emacsvox-todo--done-section ()
  "Return the current category's completed items, including hidden items."
  (save-excursion
    (save-restriction
      (save-match-data
        (goto-char (point-min))
        (widen)
        (when (re-search-forward todo-done-string-start nil t)
          (let* ((start (match-beginning 0))
                 (end (if (re-search-forward
                           (concat "^" (regexp-quote todo-category-beg)) nil t)
                          (match-beginning 0)
                        (point-max))))
            (emacsvox-todo--item-text
             (buffer-substring-no-properties start end) start)))))))

(defun emacsvox-todo--archived-section (type count &optional _category)
  "Restore marks on a whole section before Todo updates its TYPE and COUNT.
Archive All inserts plain text in one piece.  At this point both copies
still exist and point is just after the newly inserted section."
  (when (and emacsvox-todo--archive-source (eq major-mode 'todo-archive-mode)
             (eq type 'done) (> count 0))
    (let* ((text (with-current-buffer emacsvox-todo--archive-source
                   (emacsvox-todo--done-section)))
           (start (- (point) (length text))))
      (emacsvox-todo--restore-copy start text))))

(advice-add 'todo-update-count :before #'emacsvox-todo--archived-section)

(defun emacsvox-todo--archive-marks ()
  "Keep archive marks local to the file, as in an ordinary Todo buffer."
  (setq-local todo-categories-with-marks nil))

(add-hook 'todo-archive-mode-hook #'emacsvox-todo--archive-marks)

(defun emacsvox-todo--unarchive (original &rest args)
  "Retire the category's marks when ORIGINAL restores its items with ARGS."
  (if (not (eq major-mode 'todo-archive-mode))
      (apply original args)
    (let* ((archive (current-buffer))
           (category (todo-current-category))
           (before (todo-get-count 'done)))
      (prog1 (apply #'emacsvox-todo--relocate original args)
        (when (buffer-live-p archive)
          (with-current-buffer archive
            (when (or (not (assoc category todo-categories))
                      (< (todo-get-count 'done category) before))
              (setq todo-categories-with-marks
                    (assoc-delete-all category todo-categories-with-marks)))))))))

(advice-add 'todo-unarchive-items :around #'emacsvox-todo--unarchive)

(defun emacsvox-todo--check-categories (&rest _)
  "Stop before Todo cycles through an entire file of archived categories."
  (when (and todo-skip-archived-categories
             (seq-every-p
              (lambda (entry)
                (let ((name (car entry)))
                  (and (zerop (todo-get-count 'todo name))
                       (zerop (todo-get-count 'done name))
                       (> (todo-get-count 'archived name) 0))))
              todo-categories))
    (user-error "No category to visit while skipping archived items")))

;; The previous-category command also calls this function.
(advice-add 'todo-forward-category :before #'emacsvox-todo--check-categories)

(defun emacsvox-todo--check-numbering (&rest _)
  "Reject an empty view before Todo looks up its first item number."
  (unless (save-excursion
            (goto-char (point-min))
            (todo-get-overlay 'prefix))
    (user-error "No items to number in this view")))

(advice-add 'todo-toggle-prefix-numbers :before #'emacsvox-todo--check-numbering)

(declare-function emacsvox-speak--present-physical-line "emacsvox-speak")
(defvar emacsvox-speak--reading-transform-function)

(defun emacsvox-todo--hidden-header (position)
  "Find the date hidden by Todo at POSITION."
  (when (bound-and-true-p todo--item-headers-hidden)
    (seq-find (lambda (overlay)
                (and (eq 'header (overlay-get overlay 'todo))
                     (equal "" (overlay-get overlay 'display))))
              (overlays-at position))))

(defun emacsvox-todo--visible-text (text start end unit)
  "Skip a hidden date when reading a line of TEXT from START to END as UNIT."
  (if-let* (((memq unit '(line partial-line)))
            ((= (- end start) (length text)))
            (header (emacsvox-todo--hidden-header start)))
      (substring text (- (min end (overlay-end header)) start))
    text))

(defun emacsvox-todo--setup-reading ()
  "Respect the visibility of date headers in this Todo buffer."
  (unless (bound-and-true-p emacsvox-speak--reading-transform-function)
    (setq-local emacsvox-speak--reading-transform-function
                #'emacsvox-todo--visible-text)))

(dolist (hook '(todo-mode-hook todo-archive-mode-hook todo-filtered-items-mode-hook))
  (add-hook hook #'emacsvox-todo--setup-reading))

(defun emacsvox-todo--category-label ()
  "Return the category name with speech marks from its heading."
  (when (memq major-mode '(todo-mode todo-archive-mode))
    (save-excursion
      (save-restriction
        (save-match-data
          (goto-char (point-min))
          (widen)
          (when (re-search-backward
                 (concat "^" (regexp-quote todo-category-beg) "\\(.*\\)$") nil t)
            (emacsvox-todo--item-text
             (match-string-no-properties 1) (match-beginning 1))))))))

(defvar emacsvox-todo--table-labels nil
  "Names with speech marks while Todo builds a table of categories.")

(defun emacsvox-todo--table (original &rest args)
  "Collect labels once per table drawn by ORIGINAL with ARGS.
Read the category headings in the source file.  The index only contains
plain names and may list the categories in a different order."
  (let ((emacsvox-todo--table-labels (make-hash-table :test #'equal)))
    (when-let* ((file todo-current-todo-file)
                (source (get-file-buffer file)))
      (with-current-buffer source
        (save-restriction
          (widen)
          (save-excursion
            (save-match-data
              (goto-char (point-min))
              (let ((regexp (concat "^" (regexp-quote todo-category-beg) "\\(.*\\)$")))
                (while (re-search-forward regexp nil t)
                  (let* ((name (match-string-no-properties 1))
                         (label (emacsvox-todo--item-text name (match-beginning 1))))
                    (unless (eq label name)
                      (puthash name label emacsvox-todo--table-labels))))))))))
    (apply original args)))

(defun emacsvox-todo--table-label (args)
  "Use the marked name in ARGS when drawing this category's button."
  (if-let* ((label (and emacsvox-todo--table-labels
                        (gethash (car args) emacsvox-todo--table-labels))))
      (cons label (cdr args))
    args))

(advice-add 'todo-update-categories-display :around #'emacsvox-todo--table)
(advice-add 'todo-insert-category-line :filter-args #'emacsvox-todo--table-label)

(defun emacsvox-todo--row (icon &optional category lead-in)
  "Read the destination row with ICON and optionally its CATEGORY or LEAD-IN."
  (let ((emacsvox-aural-submission-module 'todo-mode))
    (save-excursion
      ;; The command loop skips the hidden date after advice returns.
      (when-let* ((header (emacsvox-todo--hidden-header (point))))
        (goto-char (overlay-end header)))
      (emacsvox-speak--present-physical-line
       nil (list (emacsvox-aural-compatibility-icon icon))
       nil nil (or lead-in (when category (emacsvox-todo--category-label)))))))

(defconst emacsvox-todo--moves
  '(todo-next-item todo-previous-item todo-forward-category
    todo-backward-category todo-jump-to-category todo-jump-to-archive-category
    todo-find-archive todo-go-to-source-item todo-show todo-show-categories-table
    todo-filter-top-priorities todo-filter-top-priorities-multifile
    todo-filter-diary-items todo-filter-diary-items-multifile
    todo-filter-regexp-items todo-filter-regexp-items-multifile
    todo-find-filtered-items-file
    todo-next-button todo-previous-button todo-lower-category todo-raise-category
    todo-set-category-number todo-sort-categories-alphabetically-or-numerically
    todo-sort-categories-by-todo todo-sort-categories-by-diary
    todo-sort-categories-by-done todo-sort-categories-by-archived))

(defun emacsvox-todo--table-focus ()
  "Read the selected sort button or category with its counts."
  (when-let* ((button (button-at (point))))
    (emacsvox-aural--submit-button-movement
     (button-start button) (button-end button) 'todo-mode
     '(:role button :events (focus-entered)))))

(defun emacsvox-todo--navigate (original &rest args)
  "Read the destination when ORIGINAL with ARGS moves to a task or category."
  (let ((command ems--interactive-fn-name))
    (if (not (or (memq command emacsvox-todo--moves)
                 (and (eq command 'push-button) (eq major-mode 'todo-categories-mode))))
        (apply original args)
      (ems-interactive-p command)
      (let ((buffer (current-buffer)) (start (point))
            (tick (buffer-chars-modified-tick)))
        (prog1 (apply original args)
          ;; A jump to another file can leave the calling buffer current.
          (with-current-buffer (window-buffer)
            (let ((moved (or (/= start (point)) (not (eq buffer (current-buffer))))))
              (cond
               ((eq major-mode 'todo-categories-mode)
                (when (or moved (/= tick (buffer-chars-modified-tick)))
                  (emacsvox-todo--table-focus)))
               ((and moved (memq major-mode
                                 '(todo-mode todo-archive-mode todo-filtered-items-mode)))
                (emacsvox-todo--row
                 'select-object
                 (not (memq command '(todo-next-item todo-previous-item)))))))))))))

(dolist (command (cons 'todo-display-sorted emacsvox-todo--moves))
  (advice-add command :around #'emacsvox-todo--navigate))

(defconst emacsvox-todo--mark-commands
  '(todo-toggle-mark-item todo-mark-category todo-unmark-category))

(defun emacsvox-todo--marks (count)
  "Return item positions and marks for COUNT tasks or the whole view if nil."
  (save-excursion
    (save-match-data
      (let (marks)
        (if count (unless (todo-item-start) (goto-char (point-max)))
          (goto-char (point-min)))
        (while (and (or (null count) (> count 0))
                    (re-search-forward todo-item-start nil t))
          (push (cons (match-beginning 0) (and (todo-marked-item-p) t)) marks)
          (when count (cl-decf count)))
        marks))))

(defun emacsvox-todo--report-marks (before start)
  "Compare marks with BEFORE and read the item reached from START."
  (let ((marked 0) (unmarked 0))
    (save-excursion
      (pcase-dolist (`(,position . ,old) before)
        (goto-char position)
        (if (todo-marked-item-p)
            (unless old (cl-incf marked))
          (when old (cl-incf unmarked)))))
    (when (> (+ marked unmarked) 0)
      (let* ((mixed (and (> marked 0) (> unmarked 0)))
             (icon (cond (mixed 'modified-object) ((> marked 0) 'mark-object)
                         (t 'deselect-object)))
             (label (cond (mixed (format "%d marked, %d unmarked" marked unmarked))
                          ((> marked 0) (format "%d marked" marked))
                          (t (format "%d unmarked" unmarked))))
             (emacsvox-aural-submission-occasion 'state-change))
        (if (/= start (point))
            (emacsvox-todo--row icon nil label)
          (emacsvox-aural-submit
           label :module 'todo-mode :occasion 'state-change
           :compatibility-actions (list (emacsvox-aural-compatibility-icon icon))))))))

(defun emacsvox-todo--mark (original &rest args)
  "Report actual changes to marks by ORIGINAL with ARGS."
  (let ((command ems--interactive-fn-name))
    (if (not (memq command emacsvox-todo--mark-commands))
        (apply original args)
      (ems-interactive-p command)
      (let* ((start (point))
             (count (and (eq command 'todo-toggle-mark-item) (max 1 (or (car args) 1))))
             (before (emacsvox-todo--marks count)))
        (prog1 (apply original args)
          (emacsvox-todo--report-marks before start))))))

(dolist (command emacsvox-todo--mark-commands)
  (advice-add command :around #'emacsvox-todo--mark))

(defconst emacsvox-todo--toggles
  '(todo-toggle-item-header todo-toggle-prefix-numbers todo-toggle-item-highlighting
    todo-toggle-view-done-items todo-toggle-view-done-only))

(defun emacsvox-todo--visible-p (command)
  "Check the actual display state controlled by COMMAND."
  (save-excursion
    (save-match-data
      (goto-char (point-min))
      (pcase command
        ('todo-toggle-item-header (not todo--item-headers-hidden))
        ('todo-toggle-prefix-numbers
         (when-let* ((overlay (todo-get-overlay 'prefix))
                     (prefix (overlay-get overlay 'before-string)))
           (equal "1 " (string-remove-prefix todo-item-mark prefix))))
        ('todo-toggle-item-highlighting (bound-and-true-p hl-line-mode))
        ('todo-toggle-view-done-items (and (re-search-forward todo-done-string-start nil t) t))
        ('todo-toggle-view-done-only todo-show-done-only)))))

(defun emacsvox-todo--toggle (original &rest args)
  "Cue a changed view after ORIGINAL runs with ARGS."
  (let ((command ems--interactive-fn-name))
    (if (not (memq command emacsvox-todo--toggles))
        (apply original args)
      (ems-interactive-p command)
      (let ((before (emacsvox-todo--visible-p command)))
        (prog1 (apply original args)
          (let ((after (emacsvox-todo--visible-p command)))
            (unless (eq before after) (emacsvox-icon (if after 'on 'off)))))))))

(dolist (command emacsvox-todo--toggles)
  (advice-add command :around #'emacsvox-todo--toggle))

(defconst emacsvox-todo--edits
  '(todo-raise-item-priority todo-lower-item-priority todo-set-item-priority
    todo-move-item todo-item-done todo-item-undone todo-delete-item
    todo-archive-done-item todo-unarchive-items todo-insert-item todo-edit-item))

(defun emacsvox-todo--edit (original &rest args)
  "Confirm one completed task edit by ORIGINAL with ARGS."
  (let ((command ems--interactive-fn-name))
    (if (not (memq command emacsvox-todo--edits))
        (apply original args)
      ;; The priority advice needs the marker to preserve interactive moves.
      (unless (eq command 'todo-set-item-priority) (ems-interactive-p command))
      (let ((source (current-buffer))
            (tick (buffer-chars-modified-tick))
            (item (when (eq command 'todo-edit-item) (todo-item-string))))
        (prog1 (apply original args)
          (when (or (and (eq command 'todo-unarchive-items) (not (buffer-live-p source)))
                    (and (buffer-live-p source)
                         (with-current-buffer source
                           (and (/= tick (buffer-chars-modified-tick))
                                (not (and item (equal item (todo-item-string))))))))
            (cond
             ((eq command 'todo-delete-item) (emacsvox-icon 'delete-object))
             ((and (eq command 'todo-move-item) (eq major-mode 'todo-mode))
              (emacsvox-todo--row 'modified-object t))
             (t (emacsvox-icon 'modified-object)))))))))

(dolist (command emacsvox-todo--edits)
  (advice-add command :around #'emacsvox-todo--edit '((depth . -10))))

(defvar emacsvox--batch-save-observer)
(declare-function emacsvox--present-save "emacsvox-advice-windows")
(declare-function emacsvox--quit-window "emacsvox-advice-windows")

(defun emacsvox-todo--save (original &rest args)
  "Confirm a write of this Todo buffer by ORIGINAL with ARGS."
  (if (not (ems-interactive-p 'todo-save))
      (apply original args)
    (let* ((source (current-buffer))
           saved
           (emacsvox--batch-save-observer
            (lambda () (when (eq source (current-buffer)) (setq saved t)))))
      (prog1 (apply original args)
        (when saved (emacsvox--present-save))))))

(advice-add 'todo-save :around #'emacsvox-todo--save)

(defun emacsvox-todo--quit (original &rest args)
  "Confirm dismissal when ORIGINAL with ARGS leaves the Todo view."
  (if (ems-interactive-p 'todo-quit)
      (emacsvox--quit-window original args)
    (apply original args)))

(advice-add 'todo-quit :around #'emacsvox-todo--quit)

(provide 'emacsvox-todo-mode)

;;; emacsvox-todo-mode.el ends here

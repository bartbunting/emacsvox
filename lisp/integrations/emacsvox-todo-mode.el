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
    (if (eq ems--interactive-fn-name 'todo-set-item-priority)
        (apply #'funcall-interactively original args)
      (apply original args))))

(advice-add 'todo-item-string :filter-return #'emacsvox-todo--moving-item)
(dolist (command '(todo-set-item-priority todo-item-done todo-move-item))
  (advice-add command :around #'emacsvox-todo--relocate))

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
      (when (and text (>= start (point-min))
                 (equal text (buffer-substring-no-properties start (point))))
        (emacsvox--restore-inserted-masks start (emacsvox-aural--mask-passwords text))
        (emacsvox--restore-inserted-voices start (point) text)))))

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

(cl-loop
 for target in
 '(todo-forward-item
   todo-backward-item
   todo-next-item
   todo-previous-item
   todo-forward-category
   todo-backward-category
   todo-jump-to-category)
 for function = (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(progn
     (defun ,function (&rest _)
       "Speak after an interactive Todo navigation operation."
       (when (ems-interactive-p ',target)
         (emacsvox-icon 'select-object)
         (emacsvox-speak-line)))
     (advice-add ',target :after #',function))))

(defun emacsvox--advice-todo-save-after (&rest _)
  "speak."
  (when (ems-interactive-p 'todo-save)
    (emacsvox-icon 'save-object)))

(advice-add 'todo-save :after #'emacsvox--advice-todo-save-after)

(defun emacsvox--advice-todo-quit-after (&rest _)
  "speak."
  (when (ems-interactive-p 'todo-quit)
    (emacsvox-icon 'close-object) (emacsvox-speak-mode-line)))

(advice-add 'todo-quit :after #'emacsvox--advice-todo-quit-after)

(provide 'emacsvox-todo-mode)

;;; emacsvox-todo-mode.el ends here

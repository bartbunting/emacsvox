;;; emacsvox-terminal-review-mode.el --- Browse a frozen terminal snapshot  -*- lexical-binding: t; -*-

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

;; Copy a snapshot and its review data into a separate read-only buffer.
;; Movement in this buffer never sends input to the terminal.

;;; Code:

(require 'emacsvox-terminal-review)

(defvar-local emacsvox-eat-review--view 'screen
  "Kind of frozen content currently rendered in this review buffer.")

(defvar-local emacsvox-eat-review--navigation-delivery-key nil
  "Replacement key used to interrupt stale frozen-row announcements.")

(defun emacsvox-eat-review--forget-source ()
  "Clear the source terminal's reference when this review buffer is killed."
  (let ((source emacsvox-eat-review--source-buffer)
        (review (current-buffer)))
    (setq emacsvox-eat-review--source-buffer nil)
    (when (buffer-live-p source)
      (with-current-buffer source
        (emacsvox-eat--kill-review-buffer review)))))

(defun emacsvox-eat-review--copy-data (value)
  "Return a deep mutable-container and string copy of data-only VALUE."
  (cond
   ((stringp value) (copy-sequence value))
   ((consp value)
    ;; Style lists can contain one entry per cell.  Recurse only into
    ;; nested data and preserve dotted tails such as the screen size.
    (let (items)
      (while (consp value)
        (push (emacsvox-eat-review--copy-data (car value)) items)
        (setq value (cdr value)))
      (nconc (nreverse items) (emacsvox-eat-review--copy-data value))))
   ((vectorp value)
    (apply
     #'vector
     (mapcar #'emacsvox-eat-review--copy-data (append value nil))))
   (t value)))

(defun emacsvox-eat-review--normalized-face-property (normalized)
  "Return an Emacs face property reconstructed from NORMALIZED face data."
  (when normalized
    (let ((faces (copy-sequence (plist-get normalized :faces)))
          attributes)
      (dolist (entry (plist-get normalized :attributes))
        (setq attributes
              (append attributes (list (car entry) (cdr entry)))))
      (cond
       ((and faces attributes) (append faces (list attributes)))
       ((cdr faces) faces)
       ((car faces) (car faces))
       (attributes attributes)))))

(defun emacsvox-eat-review--apply-styles ()
  "Apply normalized frozen screen styles to the current review buffer."
  (let* ((snapshot emacsvox-eat-review--snapshot)
         (text-length (length (or (plist-get snapshot :text) "")))
         (origin (point-min)))
    (dolist (run (plist-get snapshot :styles))
      (let* ((start (+ origin (max 0 (car run))))
             (end (+ origin (min text-length (cadr run))))
             (style (caddr run))
             (face
              (emacsvox-eat-review--normalized-face-property
               (plist-get style :face)))
             (mouse-face
              (emacsvox-eat-review--normalized-face-property
               (plist-get style :mouse-face)))
             properties)
        (when face (setq properties (append properties (list 'face face))))
        (when mouse-face
          (setq properties
                (append properties (list 'mouse-face mouse-face))))
        (when-let* ((traits (plist-get style :traits)))
          (setq properties
                (append
                 properties
                 (list 'emacsvox-eat-style-traits
                       (copy-sequence traits)))))
        (when (and properties (< start end))
          (add-text-properties start end properties))))))

(defun emacsvox-eat-review--rows (&optional view)
  "Return frozen rows for VIEW, defaulting to the current review view."
  (pcase (or view emacsvox-eat-review--view)
    ('completion (plist-get emacsvox-eat-review--completion :rows))
    (_ (plist-get emacsvox-eat-review--snapshot :rows))))

(defun emacsvox-eat-review--render (view)
  "Render immutable terminal VIEW in the current read-only review buffer."
  (let ((rows (emacsvox-eat-review--rows view))
        (cursor-row
         (and (eq view 'screen)
              (plist-get emacsvox-eat-review--snapshot :cursor-row)))
        (focus-start
         (and (eq view 'screen)
              (plist-get emacsvox-eat-review--focus :row-start)))
        (focus-end
         (and (eq view 'screen)
              (plist-get emacsvox-eat-review--focus :row-end)))
        (inhibit-read-only t)
        (inhibit-modification-hooks t))
    (setq emacsvox-eat-review--view view)
    (erase-buffer)
    (cl-loop
     for row in rows
     for index from 0
     do
     (let ((start (point)))
       (insert (emacsvox-eat--sanitize-output-row row) "\n")
       (add-text-properties
        start (point)
        (append
         (list 'emacsvox-eat-review-row index
               'emacsvox-eat-review-view view
               'rear-nonsticky t)
         (when (and (integerp cursor-row) (= index cursor-row))
           '(emacsvox-eat-review-cursor t))
         (when (and (integerp focus-start) (integerp focus-end)
                    (<= focus-start index focus-end))
           (list 'emacsvox-eat-review-focus
                 emacsvox-eat-review--focus))))))
    (when (eq view 'screen) (emacsvox-eat-review--apply-styles))
    (goto-char (point-min))
    (set-buffer-modified-p nil)))

(defun emacsvox-eat-review--row-position ()
  "Keep the end of the buffer on the last retained row's newline."
  (if (and (eobp) (not (bobp))) (1- (point)) (point)))

(defun emacsvox-eat-review--row-at-point ()
  "Return the zero-based frozen row represented at point, or nil."
  (get-text-property (emacsvox-eat-review--row-position) 'emacsvox-eat-review-row))

(defun emacsvox-eat-review--goto-row (row)
  "Move point to frozen zero-based ROW in the current rendered view."
  (let ((count (length (emacsvox-eat-review--rows))))
    (when (> count 0)
      (goto-char (point-min))
      (forward-line (max 0 (min row (1- count))))
      (emacsvox-eat-review--row-at-point))))

(defun emacsvox-eat-review--row-label (row)
  "Describe the position of zero-based ROW at point in the frozen view."
  (let ((count (length (emacsvox-eat-review--rows)))
        (start (line-beginning-position)))
    (if (eq emacsvox-eat-review--view 'completion)
        (format "Completion row %d of %d" (1+ row) count)
      (concat
       (format "Terminal row %d of %d" (1+ row) count)
       (when (get-text-property start 'emacsvox-eat-review-cursor)
         ", captured cursor")
       (when-let* ((focus (get-text-property start 'emacsvox-eat-review-focus)))
         (format ", likely focus, %s confidence"
                 (or (plist-get focus :confidence) 'unknown)))))))

(defun emacsvox-eat-review--current-line-description (&optional text-only)
  "Return the styled frozen row at point, omitting its position for TEXT-ONLY."
  (save-excursion
    (goto-char (emacsvox-eat-review--row-position))
    (when-let* ((row (emacsvox-eat-review--row-at-point)))
      (let ((text (buffer-substring (line-beginning-position) (line-end-position)))
            (label (unless text-only (emacsvox-eat-review--row-label row))))
        (if (string-blank-p text)
            (if label (concat label " is blank")
              (propertize "Blank" 'emacsvox-aural-facts
                          (list :line-condition (if (string-empty-p text) 'empty 'whitespace-only))))
          (concat (when label (concat label ": ")) (emacsvox-eat--speech-row text)))))))

(defun emacsvox-eat-review-speak-current-line
    (&optional introduction replaceable-p)
  "Speak the current frozen terminal row after optional INTRODUCTION.
When REPLACEABLE-P is non-nil, interrupt an older row announcement from this
review because only the newly reached row remains useful."
  (interactive)
  (unless (derived-mode-p 'emacsvox-eat-review-mode)
    (user-error "Open a frozen terminal review first"))
  (if-let* ((description
             (emacsvox-eat-review--current-line-description replaceable-p)))
      (let ((content (concat (or introduction "") description))
            (operation
             (if (eq emacsvox-eat-review--view 'completion)
                 'completion
               'output-navigation)))
        (if replaceable-p
            (emacsvox-eat--submit
             content (emacsvox-eat--review-facts operation) 'inspection
             nil 'replaceable emacsvox-eat-review--navigation-delivery-key)
          (emacsvox-eat--submit-review content operation)))
    (emacsvox-eat--submit-review
     "This frozen review view contains no rows" 'output-navigation)))

(defun emacsvox-eat-review--move (delta)
  "Move by DELTA frozen rows and speak the destination."
  (let* ((rows (emacsvox-eat-review--rows))
         (count (length rows))
         (current (or (emacsvox-eat-review--row-at-point) 0))
         (requested (+ current delta))
         (target (max 0 (min requested (1- count))))
         introduction)
    (unless (> count 0) (user-error "This frozen view contains no rows"))
    (when (< requested 0) (setq introduction "First retained row. "))
    (when (>= requested count) (setq introduction "Last retained row. "))
    (emacsvox-eat-review--goto-row target)
    (emacsvox-eat-review-speak-current-line introduction t)))

(defun emacsvox-eat-review-next-line (&optional count)
  "Move forward COUNT frozen terminal rows and speak the destination."
  (interactive "p")
  (emacsvox-eat-review--move (or count 1)))

(defun emacsvox-eat-review-previous-line (&optional count)
  "Move backward COUNT frozen terminal rows and speak the destination."
  (interactive "p")
  (emacsvox-eat-review--move (- (or count 1))))

(defun emacsvox-eat-review-show-screen ()
  "Render the frozen terminal screen and move to its captured cursor row."
  (interactive)
  (unless (derived-mode-p 'emacsvox-eat-review-mode)
    (user-error "Open a frozen terminal review first"))
  (emacsvox-eat-review--render 'screen)
  (emacsvox-eat-review--goto-row
   (or (plist-get emacsvox-eat-review--snapshot :cursor-row) 0))
  (emacsvox-eat-review-speak-current-line "Frozen screen view. "))

(defun emacsvox-eat-review--completion-heading ()
  "Return a count description for the frozen completion presentation."
  (let* ((completion emacsvox-eat-review--completion)
         (items-p (eq (plist-get completion :layout) 'items))
         (count
          (or (and items-p (plist-get completion :item-count))
              (plist-get completion :row-count)
              (length (plist-get completion :rows))))
         (visible-p (eq (plist-get completion :confidence) 'unanchored)))
    (format "%s%d%s retained %s%s. "
            (if visible-p "At least " "")
            count
            (if visible-p " visible" "")
            (if items-p "candidate" "completion row")
            (if (= count 1) "" "s"))))

(defun emacsvox-eat-review-show-completion ()
  "Render and speak the frozen terminal candidate or help-row presentation."
  (interactive)
  (unless (derived-mode-p 'emacsvox-eat-review-mode)
    (user-error "Open a frozen terminal review first"))
  (if (emacsvox-eat-review--rows 'completion)
      (progn
        (emacsvox-eat-review--render 'completion)
        (emacsvox-eat-review--goto-row 0)
        (emacsvox-eat-review-speak-current-line
         (emacsvox-eat-review--completion-heading)))
    (emacsvox-eat--submit-review
     "No terminal completion output was frozen for this review"
     'completion)))

(defun emacsvox-eat-review-goto-cursor ()
  "Return to the frozen screen's captured terminal cursor row."
  (interactive)
  (unless (derived-mode-p 'emacsvox-eat-review-mode)
    (user-error "Open a frozen terminal review first"))
  (if-let* ((row (plist-get emacsvox-eat-review--snapshot :cursor-row))
            ((integerp row)))
      (progn
        (unless (eq emacsvox-eat-review--view 'screen)
          (emacsvox-eat-review--render 'screen))
        (emacsvox-eat-review--goto-row row)
        (emacsvox-eat-review-speak-current-line "Captured cursor. "))
    (emacsvox-eat--submit-review
     "The frozen terminal screen has no cursor row" 'output-navigation)))

(defun emacsvox-eat-review-goto-focus ()
  "Move to the frozen conservative focus row and speak it."
  (interactive)
  (unless (derived-mode-p 'emacsvox-eat-review-mode)
    (user-error "Open a frozen terminal review first"))
  (if-let* ((focus emacsvox-eat-review--focus)
            (row (plist-get focus :row-start))
            ((integerp row))
            ((< -1 row (length (emacsvox-eat-review--rows 'screen)))))
      (progn
        (unless (eq emacsvox-eat-review--view 'screen)
          (emacsvox-eat-review--render 'screen))
        (emacsvox-eat-review--goto-row row)
        (emacsvox-eat-review-speak-current-line "Likely focus. "))
    (emacsvox-eat--submit-review
     "No likely terminal focus was frozen for this review"
     'output-navigation)))

(defun emacsvox-eat-review--styled-regions ()
  "Return nonblank selection-like regions from the frozen screen."
  (seq-filter
   (lambda (region)
     (emacsvox-eat--bounded-focus-text (plist-get region :text)))
   (emacsvox-eat--highlight-regions emacsvox-eat-review--snapshot)))

(defun emacsvox-eat-review--styled-region-at-offset (regions offset)
  "Return the member of REGIONS containing frozen screen OFFSET."
  (seq-find
   (lambda (region)
     (<= (plist-get region :start) offset
         (1- (plist-get region :end))))
   regions))

(defun emacsvox-eat-review--speak-styled-region (region regions)
  "Speak selection-like REGION and its position among REGIONS."
  (let* ((origin (point-min))
         (start (+ origin (plist-get region :start)))
         (end (+ origin (plist-get region :end)))
         (text (string-trim (buffer-substring start end)))
         (bounded
          (if (> (length text) emacsvox-eat--maximum-focus-characters)
              (concat
               (substring text 0 emacsvox-eat--maximum-focus-characters)
               "…")
            text))
         (index (cl-position region regions :test #'eq))
         (row-start (plist-get region :row-start))
         (row-end (plist-get region :row-end)))
    (emacsvox-eat--submit-review
     (concat
      (format "Selection-like styled region %d of %d, %s: "
              (1+ index) (length regions)
              (emacsvox-eat--row-range-label row-start row-end))
      bounded)
     'output-navigation)))

(defun emacsvox-eat-review--move-styled-region (direction)
  "Move to and speak a frozen selection-like region in DIRECTION."
  (unless (derived-mode-p 'emacsvox-eat-review-mode)
    (user-error "Open a frozen terminal review first"))
  (unless (eq emacsvox-eat-review--view 'screen)
    (emacsvox-eat-review--render 'screen))
  (let* ((regions (emacsvox-eat-review--styled-regions))
         (offset (- (point) (point-min)))
         (current
          (emacsvox-eat-review--styled-region-at-offset regions offset))
         (anchor (if current (plist-get current :start) offset))
         (region
          (if (eq direction 'next)
              (seq-find
               (lambda (candidate)
                 (if current
                     (> (plist-get candidate :start) anchor)
                   (>= (plist-get candidate :start) anchor)))
               regions)
            (seq-find
             (lambda (candidate)
               (< (plist-get candidate :start) anchor))
             (reverse regions)))))
    (if region
        (progn
          (goto-char (+ (point-min) (plist-get region :start)))
          (emacsvox-eat-review--speak-styled-region region regions))
      (emacsvox-eat--submit-review
       (if (eq direction 'next)
           "No later selection-like styled region is frozen"
         "No earlier selection-like styled region is frozen")
       'output-navigation))))

(defun emacsvox-eat-review-next-styled-region ()
  "Move to and speak the next frozen selection-like styled region."
  (interactive)
  (emacsvox-eat-review--move-styled-region 'next))

(defun emacsvox-eat-review-previous-styled-region ()
  "Move to and speak the previous frozen selection-like styled region."
  (interactive)
  (emacsvox-eat-review--move-styled-region 'previous))

(defun emacsvox-eat-review-speak-view ()
  "Speak a bounded overview of the current immutable review view."
  (interactive)
  (unless (derived-mode-p 'emacsvox-eat-review-mode)
    (user-error "Open a frozen terminal review first"))
  (if-let* ((content
             (emacsvox-eat--bounded-review-output
              (emacsvox-eat-review--rows))))
      (emacsvox-eat--submit-review
       (concat
        (if (eq emacsvox-eat-review--view 'completion)
            (emacsvox-eat-review--completion-heading)
          "Frozen terminal screen. ")
        content)
       (if (eq emacsvox-eat-review--view 'completion)
           'completion
         'output-navigation))
    (emacsvox-eat--submit-review
     "This frozen review view is blank" 'output-navigation)))

(defun emacsvox-eat-review-quit ()
  "Kill the content-bearing frozen terminal review and restore its prior window."
  (interactive)
  (unless (derived-mode-p 'emacsvox-eat-review-mode)
    (user-error "Open a frozen terminal review first"))
  (emacsvox-eat--submit
   "Frozen screen review closed"
   (emacsvox-eat--facts 'command-interaction 'operation-completed)
   'state-change 'close-object 'urgent)
  (quit-window t))

(defvar emacsvox-eat-review-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map special-mode-map)
    (dolist
        (binding
         '(("n" . emacsvox-eat-review-next-line)
           ("p" . emacsvox-eat-review-previous-line)
           ("C-n" . emacsvox-eat-review-next-line)
           ("C-p" . emacsvox-eat-review-previous-line)
           ("<down>" . emacsvox-eat-review-next-line)
           ("<up>" . emacsvox-eat-review-previous-line)
           ("SPC" . emacsvox-eat-review-speak-current-line)
           ("RET" . emacsvox-eat-review-speak-current-line)
           ("." . emacsvox-eat-review-speak-current-line)
           ("a" . emacsvox-eat-review-speak-view)
           ("s" . emacsvox-eat-review-show-screen)
           ("c" . emacsvox-eat-review-show-completion)
           ("C" . emacsvox-eat-review-goto-cursor)
           ("h" . emacsvox-eat-review-goto-focus)
           ("]" . emacsvox-eat-review-next-styled-region)
           ("[" . emacsvox-eat-review-previous-styled-region)
           ("t" . emacsvox-eat-speak-retained-status)
           ("x" . emacsvox-eat-speak-vim-selection)
           ("i" . emacsvox-eat-speak-retained-metadata)
           ("v" . emacsvox-eat-cycle-verbosity)
           ("m" . emacsvox-eat-toggle-background-monitoring)
           ("?" . describe-mode)
           ("q" . emacsvox-eat-review-quit)))
      (define-key map (kbd (car binding)) (cdr binding)))
    map)
  "Keymap for immutable terminal screen review buffers.")

(define-derived-mode emacsvox-eat-review-mode special-mode "EAT-Review"
  "Review a frozen screen without sending input to EAT or Ghostel.

The buffer is an explicit immutable copy.  n and p move by terminal row; SPC,
RET, or period speaks the current row; C returns to the captured cursor; h
moves to a retained likely focus; [ and ] move among selection-like styled
regions without treating them as focus; x reads the captured Vim selection.
c shows retained completion/help output; s returns to screen rows;
a speaks the bounded current view; t and i
speak frozen status and metadata; v and m control source-terminal feedback
without sending terminal input; and q kills the content-bearing review buffer."
  (setq-local emacsvox-aural-module 'eat
              emacsvox-aural-source-transform-function #'emacsvox-eat--speech-text)
  (setq-local truncate-lines t)
  (buffer-disable-undo)
  (add-hook 'kill-buffer-hook #'emacsvox-eat-review--forget-source nil t))

(defun emacsvox-eat--freeze-focus (screen focus)
  "Translate the copied FOCUS in SCREEN into full terminal coordinates."
  (let ((copy (emacsvox-eat-review--copy-data focus)))
    (when copy
      (dolist (layer (plist-get screen :layout))
        (dolist (key '(:row-start :row-end :column-start :column-end))
          (when (integerp (plist-get copy key))
            (cl-incf (plist-get copy key)
                     (nth (if (memq key '(:row-start :row-end)) 2 3) layer))))))
    copy))

(defun emacsvox-eat-review-screen ()
  "Open a read-only review copied from the retained terminal screen.
The command never captures mutable live terminal-buffer text."
  (interactive)
  (let ((context (emacsvox-eat--ensure-review-context
                  (lambda () (cons (emacsvox-eat--active-review-text) (emacsvox-eat--explain-view))))))
    (emacsvox-eat--open-frozen-review (car context) (cdr context))))

(defun emacsvox-eat--open-frozen-review (active explanation)
  "Open a snapshot with its ACTIVE area and decision EXPLANATION."
  (if (null emacsvox-eat--screen-snapshot)
      (progn
        (emacsvox-eat--submit-review
         "No terminal screen snapshot is available" 'output-navigation)
        nil)
    (let* ((source (current-buffer))
           (name (emacsvox-terminal--name))
           (control (plist-get emacsvox-eat--screen-snapshot :mux-control))
           (placement (emacsvox-eat--mux-review-placement control))
           (snapshot
            (emacsvox-eat-review--copy-data
                 (or emacsvox-eat--outer-screen emacsvox-eat--screen-snapshot)))
           (completion
            (emacsvox-eat-review--copy-data
             emacsvox-eat--last-completion-output))
           (focus (emacsvox-eat--freeze-focus emacsvox-eat--screen-snapshot emacsvox-eat--last-likely-focus))
           (status (emacsvox-eat-review--copy-data (emacsvox-eat--review-status)))
           (selection (emacsvox-eat--profile-selection))
           (metadata
            (emacsvox-eat-review--copy-data
             emacsvox-eat--last-metadata-change))
           (navigation-delivery-key
            (emacsvox-eat--terminal-delivery-key 'review-navigation))
           (buffer (emacsvox-eat--review-buffer-for-source)))
      (with-current-buffer buffer
        (emacsvox-eat-review-mode)
        (setq-local emacsvox-eat-review--source-buffer source
                    emacsvox-eat-review--terminal-name name
                    mode-name (concat name "-Review")
                    emacsvox-eat-review--snapshot snapshot
                    emacsvox-eat-review--active-area active
                    emacsvox-eat-review--explanation explanation
                    emacsvox-eat-review--completion completion
                    emacsvox-eat-review--focus focus
                    emacsvox-eat-review--status status
                    emacsvox-eat-review--selection selection
                    emacsvox-eat-review--metadata metadata
                    emacsvox-eat-review--navigation-delivery-key
                    navigation-delivery-key)
        (emacsvox-eat-review--render 'screen)
        (emacsvox-eat-review--goto-row
         (or (plist-get placement :row) (plist-get snapshot :cursor-row) 0)))
      (if (plist-get placement :same-window) (pop-to-buffer-same-window buffer) (pop-to-buffer buffer))
      (emacsvox-eat--submit
       (concat
        "Frozen screen review opened. "
        (or (emacsvox-eat-review--current-line-description)
            "The frozen review contains no rows"))
       (emacsvox-eat--facts 'command-interaction 'operation-started)
       'state-change 'open-object 'urgent)
      buffer)))

(provide 'emacsvox-terminal-review-mode)
;;; emacsvox-terminal-review-mode.el ends here

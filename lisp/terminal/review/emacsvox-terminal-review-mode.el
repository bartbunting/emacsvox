;;; emacsvox-terminal-review-mode.el --- Browse a frozen terminal snapshot  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Bart Bunting
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Bart Bunting <bart@ursys.com.au>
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
(require 'emacsvox-terminal-completion)

(defun emacsvox-terminal-review--row-label (row)
  "Describe the position of ROW in the frozen view."
  (let ((number (1+ (plist-get row :index)))
        (count (plist-get row :count)))
    (if (eq (plist-get row :view) 'completion)
        (format "Completion row %d of %d" number count)
      (concat
       (format "Terminal row %d of %d" number count)
       (when (plist-get row :cursor) ", captured cursor")
       (when-let* ((focus (plist-get row :focus)))
         (format ", likely focus, %s confidence"
                 (or (plist-get focus :confidence) 'unknown)))))))

(defun emacsvox-terminal-review--current-line-description (&optional text-only)
  "Describe the styled frozen row, omitting its position for TEXT-ONLY."
  (when-let* ((row (emacsvox-terminal-review--current-row)))
    (let ((text (plist-get row :text))
          (label (unless text-only (emacsvox-terminal-review--row-label row))))
      (if (string-blank-p text)
          (if label (concat label " is blank")
            (propertize "Blank" 'emacsvox-aural-facts
                        (list :line-condition (if (string-empty-p text) 'empty 'whitespace-only))))
        (concat (when label (concat label ": ")) (emacsvox-terminal--speech-row text))))))

(defun emacsvox-eat-review-speak-current-line
    (&optional introduction replaceable-p)
  "Speak the current frozen terminal row after optional INTRODUCTION.
When REPLACEABLE-P is non-nil, interrupt an older row announcement from this
review because only the newly reached row remains useful."
  (interactive)
  (unless (derived-mode-p 'emacsvox-eat-review-mode)
    (user-error "Open a frozen terminal review first"))
  (if-let* ((description
             (emacsvox-terminal-review--current-line-description replaceable-p)))
      (let ((content (concat (or introduction "") description))
            (operation
             (if (eq emacsvox-terminal-review--view 'completion)
                 'completion
               'output-navigation)))
        (if replaceable-p
            (emacsvox-terminal--submit
             content (emacsvox-terminal--review-facts operation) 'inspection
             nil 'replaceable emacsvox-terminal-review--navigation-delivery-key)
          (emacsvox-terminal--submit-review content operation)))
    (emacsvox-terminal--submit-review
     "This frozen review view contains no rows" 'output-navigation)))

(defun emacsvox-terminal-review--move (delta)
  "Move by DELTA frozen rows and speak the destination."
  (let* ((current (or (emacsvox-terminal-review--row-at-point) 0))
         (destination (emacsvox-terminal-review--goto-row (+ current delta))))
    (unless destination (user-error "This frozen view contains no rows"))
    (emacsvox-eat-review-speak-current-line
     (pcase (cdr destination)
       (:first "First retained row. ")
       (:last "Last retained row. "))
     t)))

(defun emacsvox-eat-review-next-line (&optional count)
  "Move forward COUNT frozen terminal rows and speak the destination."
  (interactive "p")
  (emacsvox-terminal-review--move (or count 1)))

(defun emacsvox-eat-review-previous-line (&optional count)
  "Move backward COUNT frozen terminal rows and speak the destination."
  (interactive "p")
  (emacsvox-terminal-review--move (- (or count 1))))

(defun emacsvox-eat-review-show-screen ()
  "Render the frozen terminal screen and move to its captured cursor row."
  (interactive)
  (unless (derived-mode-p 'emacsvox-eat-review-mode)
    (user-error "Open a frozen terminal review first"))
  (emacsvox-terminal-review--render 'screen)
  (emacsvox-terminal-review--goto-row
   (or (plist-get emacsvox-terminal-review--snapshot :cursor-row) 0))
  (emacsvox-eat-review-speak-current-line "Frozen screen view. "))

(defun emacsvox-terminal-review--completion-heading ()
  "Return a count description for the frozen completion presentation."
  (emacsvox-terminal--completion-count-text emacsvox-terminal-review--completion 'frozen))

(defun emacsvox-eat-review-show-completion ()
  "Render and speak the frozen terminal candidate or help-row presentation."
  (interactive)
  (unless (derived-mode-p 'emacsvox-eat-review-mode)
    (user-error "Open a frozen terminal review first"))
  (if (emacsvox-terminal-review--rows 'completion)
      (progn
        (emacsvox-terminal-review--render 'completion)
        (emacsvox-terminal-review--goto-row 0)
        (emacsvox-eat-review-speak-current-line
         (emacsvox-terminal-review--completion-heading)))
    (emacsvox-terminal--submit-review
     "No terminal completion output was frozen for this review"
     'completion)))

(defun emacsvox-eat-review-goto-cursor ()
  "Return to the frozen screen's captured terminal cursor row."
  (interactive)
  (unless (derived-mode-p 'emacsvox-eat-review-mode)
    (user-error "Open a frozen terminal review first"))
  (if-let* ((row (plist-get emacsvox-terminal-review--snapshot :cursor-row))
            ((integerp row)))
      (progn
        (unless (eq emacsvox-terminal-review--view 'screen)
          (emacsvox-terminal-review--render 'screen))
        (emacsvox-terminal-review--goto-row row)
        (emacsvox-eat-review-speak-current-line "Captured cursor. "))
    (emacsvox-terminal--submit-review
     "The frozen terminal screen has no cursor row" 'output-navigation)))

(defun emacsvox-eat-review-goto-focus ()
  "Move to the frozen conservative focus row and speak it."
  (interactive)
  (unless (derived-mode-p 'emacsvox-eat-review-mode)
    (user-error "Open a frozen terminal review first"))
  (if-let* ((focus emacsvox-terminal-review--focus)
            (row (plist-get focus :row-start))
            ((integerp row))
            ((< -1 row (length (emacsvox-terminal-review--rows 'screen)))))
      (progn
        (unless (eq emacsvox-terminal-review--view 'screen)
          (emacsvox-terminal-review--render 'screen))
        (emacsvox-terminal-review--goto-row row)
        (emacsvox-eat-review-speak-current-line "Likely focus. "))
    (emacsvox-terminal--submit-review
     "No likely terminal focus was frozen for this review"
     'output-navigation)))

(defun emacsvox-terminal-review--speak-styled-region (region regions)
  "Speak selection-like REGION and its position among REGIONS."
  (let* ((origin (point-min))
         (start (+ origin (plist-get region :start)))
         (end (+ origin (plist-get region :end)))
         (text (string-trim (buffer-substring start end)))
         (bounded
          (if (> (length text) emacsvox-terminal--maximum-focus-characters)
              (concat
               (substring text 0 emacsvox-terminal--maximum-focus-characters)
               "…")
            text))
         (index (cl-position region regions :test #'eq))
         (row-start (plist-get region :row-start))
         (row-end (plist-get region :row-end)))
    (emacsvox-terminal--submit-review
     (concat
      (format "Selection-like styled region %d of %d, %s: "
              (1+ index) (length regions)
              (emacsvox-terminal--row-range-label row-start row-end))
      bounded)
     'output-navigation)))

(defun emacsvox-terminal-review--move-styled-region (direction)
  "Move to and speak a frozen selection-like region in DIRECTION."
  (unless (derived-mode-p 'emacsvox-eat-review-mode)
    (user-error "Open a frozen terminal review first"))
  (if-let* ((selection (emacsvox-terminal-review--select-styled-region direction)))
      (emacsvox-terminal-review--speak-styled-region (car selection) (cdr selection))
    (emacsvox-terminal--submit-review
     (if (eq direction 'next)
         "No later selection-like styled region is frozen"
       "No earlier selection-like styled region is frozen")
     'output-navigation)))

(defun emacsvox-eat-review-next-styled-region ()
  "Move to and speak the next frozen selection-like styled region."
  (interactive)
  (emacsvox-terminal-review--move-styled-region 'next))

(defun emacsvox-eat-review-previous-styled-region ()
  "Move to and speak the previous frozen selection-like styled region."
  (interactive)
  (emacsvox-terminal-review--move-styled-region 'previous))

(defun emacsvox-eat-review-speak-view ()
  "Speak a bounded overview of the current immutable review view."
  (interactive)
  (unless (derived-mode-p 'emacsvox-eat-review-mode)
    (user-error "Open a frozen terminal review first"))
  (if-let* ((content
             (emacsvox-terminal--bounded-review-output
              (emacsvox-terminal-review--rows))))
      (emacsvox-terminal--submit-review
       (concat
        (if (eq emacsvox-terminal-review--view 'completion)
            (emacsvox-terminal-review--completion-heading)
          "Frozen terminal screen. ")
        content)
       (if (eq emacsvox-terminal-review--view 'completion)
           'completion
         'output-navigation))
    (emacsvox-terminal--submit-review
     "This frozen review view is blank" 'output-navigation)))

(defun emacsvox-eat-review-quit ()
  "Kill the content-bearing frozen terminal review and restore its prior window."
  (interactive)
  (unless (derived-mode-p 'emacsvox-eat-review-mode)
    (user-error "Open a frozen terminal review first"))
  (emacsvox-terminal--submit
   "Frozen screen review closed"
   (emacsvox-terminal--facts 'command-interaction 'operation-completed)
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
  "Review a frozen screen without sending input to Term, EAT or Ghostel.

The buffer is an explicit immutable copy.  n and p move by terminal row; SPC,
RET, or period speaks the current row; C returns to the captured cursor; h
moves to a retained likely focus; [ and ] move among selection-like styled
regions without treating them as focus; x reads the captured Vim selection.
c shows retained completion/help output; s returns to screen rows;
a speaks the bounded current view; t and i
speak frozen status and metadata; v and m control source-terminal feedback
without sending terminal input; and q kills the content-bearing review buffer."
  (setq-local emacsvox-aural-module 'eat
              emacsvox-aural-source-transform-function #'emacsvox-terminal--speech-text)
  (setq-local truncate-lines t)
  (buffer-disable-undo)
  (add-hook 'kill-buffer-hook #'emacsvox-terminal-review--forget-source nil t))

(defun emacsvox-eat-review-screen ()
  "Open a read-only review copied from the retained terminal screen.
The command never captures mutable live terminal-buffer text."
  (interactive)
  (let ((active (emacsvox-terminal--ensure-review-context #'emacsvox-terminal--active-review-text)))
    (emacsvox-terminal--open-frozen-review active (emacsvox-terminal--explain-view))))

(defun emacsvox-terminal--open-frozen-review (active explanation)
  "Open a snapshot with its ACTIVE area and decision EXPLANATION."
  (if (null (emacsvox-terminal--retained-display))
      (progn
        (emacsvox-terminal--submit-review
         "No terminal screen snapshot is available" 'output-navigation)
        nil)
    (let* ((source (current-buffer))
           (name (emacsvox-terminal--name))
           (control (plist-get emacsvox-terminal--screen-snapshot :mux-control))
           (placement (emacsvox-terminal--mux-review-placement control))
           (snapshot (emacsvox-terminal-review--copy-data (emacsvox-terminal--retained-display)))
           (completion (emacsvox-terminal-review--copy-data (emacsvox-terminal--retained-completion)))
           (focus (emacsvox-terminal--freeze-focus
                   emacsvox-terminal--screen-snapshot (emacsvox-terminal--retained-focus)))
           (status (emacsvox-terminal-review--copy-data (emacsvox-terminal--review-status)))
           (results (emacsvox-terminal--result-views))
           (selection (emacsvox-terminal--profile-selection))
           (metadata
            (emacsvox-terminal-review--copy-data
             emacsvox-terminal--last-metadata-change))
           (navigation-delivery-key
            (emacsvox-terminal--delivery-key 'review-navigation))
           (buffer (emacsvox-terminal--review-buffer-for-source)))
      (with-current-buffer buffer
        (emacsvox-eat-review-mode)
        (emacsvox-terminal-review--attach source navigation-delivery-key)
        (setq-local emacsvox-terminal-review--terminal-name name
                    mode-name (concat name "-Review")
                    emacsvox-terminal-review--snapshot snapshot
                    emacsvox-terminal-review--active-area active
                    emacsvox-terminal-review--explanation explanation
                    emacsvox-terminal-review--completion completion
                    emacsvox-terminal-review--focus focus
                    emacsvox-terminal-review--status status
                    emacsvox-terminal-review--results results
                    emacsvox-terminal-review--selection selection
                    emacsvox-terminal-review--metadata metadata)
        (emacsvox-terminal-review--render 'screen)
        (emacsvox-terminal-review--goto-row
         (or (plist-get placement :row) (plist-get snapshot :cursor-row) 0)))
      (if (plist-get placement :same-window) (pop-to-buffer-same-window buffer) (pop-to-buffer buffer))
      (emacsvox-terminal--submit
       (concat
        "Frozen screen review opened. "
        (or (emacsvox-terminal-review--current-line-description)
            "The frozen review contains no rows"))
       (emacsvox-terminal--facts 'command-interaction 'operation-started)
       'state-change 'open-object 'urgent)
      buffer)))

(provide 'emacsvox-terminal-review-mode)
;;; emacsvox-terminal-review-mode.el ends here

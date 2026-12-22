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

(defun emacsvox-terminal-review-speak-current-line
    (&optional introduction replaceable-p)
  "Speak the current frozen terminal row after optional INTRODUCTION.
When REPLACEABLE-P is non-nil, interrupt an older row announcement from this
review because only the newly reached row remains useful."
  (interactive)
  (unless (derived-mode-p 'emacsvox-terminal-review-mode)
    (user-error "Open a frozen terminal review first"))
  (if-let* ((row (emacsvox-terminal-review--current-row)))
      (emacsvox-terminal--submit-review
       (concat (or introduction "") (emacsvox-terminal-review--row-description row replaceable-p))
       (if (eq (plist-get row :view) 'completion) 'completion 'output-navigation)
       replaceable-p)
    (emacsvox-terminal--submit-review
     "This frozen review view contains no rows" 'output-navigation)))

(defun emacsvox-terminal-review--move (delta)
  "Move by DELTA frozen rows and speak the destination."
  (let* ((current (or (emacsvox-terminal-review--row-at-point) 0))
         (destination (emacsvox-terminal-review--goto-row (+ current delta))))
    (unless destination (user-error "This frozen view contains no rows"))
    (emacsvox-terminal-review-speak-current-line
     (pcase (cdr destination)
       (:first "First retained row. ")
       (:last "Last retained row. "))
     t)))

(defun emacsvox-terminal-review-next-line (&optional count)
  "Move forward COUNT frozen terminal rows and speak the destination."
  (interactive "p")
  (emacsvox-terminal-review--move (or count 1)))

(defun emacsvox-terminal-review-previous-line (&optional count)
  "Move backward COUNT frozen terminal rows and speak the destination."
  (interactive "p")
  (emacsvox-terminal-review--move (- (or count 1))))

(defun emacsvox-terminal-review-show-screen ()
  "Render the frozen terminal screen and move to its captured cursor row."
  (interactive)
  (unless (derived-mode-p 'emacsvox-terminal-review-mode)
    (user-error "Open a frozen terminal review first"))
  (emacsvox-terminal-review--render 'screen)
  (emacsvox-terminal-review--goto-row
   (or (plist-get emacsvox-terminal-review--snapshot :cursor-row) 0))
  (emacsvox-terminal-review-speak-current-line "Frozen screen view. "))

(defun emacsvox-terminal-review--completion-heading ()
  "Return a count description for the frozen completion presentation."
  (emacsvox-terminal--completion-count-text emacsvox-terminal-review--completion 'frozen))

(defun emacsvox-terminal-review-show-completion ()
  "Render and speak the frozen terminal candidate or help-row presentation."
  (interactive)
  (unless (derived-mode-p 'emacsvox-terminal-review-mode)
    (user-error "Open a frozen terminal review first"))
  (if (emacsvox-terminal-review--rows 'completion)
      (progn
        (emacsvox-terminal-review--render 'completion)
        (emacsvox-terminal-review--goto-row 0)
        (emacsvox-terminal-review-speak-current-line
         (emacsvox-terminal-review--completion-heading)))
    (emacsvox-terminal--submit-review
     "No terminal completion output was frozen for this review"
     'completion)))

(defun emacsvox-terminal-review-goto-cursor ()
  "Return to the frozen screen's captured terminal cursor row."
  (interactive)
  (unless (derived-mode-p 'emacsvox-terminal-review-mode)
    (user-error "Open a frozen terminal review first"))
  (if-let* ((row (plist-get emacsvox-terminal-review--snapshot :cursor-row))
            ((integerp row)))
      (progn
        (unless (eq emacsvox-terminal-review--view 'screen)
          (emacsvox-terminal-review--render 'screen))
        (emacsvox-terminal-review--goto-row row)
        (emacsvox-terminal-review-speak-current-line "Captured cursor. "))
    (emacsvox-terminal--submit-review
     "The frozen terminal screen has no cursor row" 'output-navigation)))

(defun emacsvox-terminal-review-goto-focus ()
  "Move to the frozen conservative focus row and speak it."
  (interactive)
  (unless (derived-mode-p 'emacsvox-terminal-review-mode)
    (user-error "Open a frozen terminal review first"))
  (if-let* ((focus emacsvox-terminal-review--focus)
            (row (plist-get focus :row-start))
            ((integerp row))
            ((< -1 row (length (emacsvox-terminal-review--rows 'screen)))))
      (progn
        (unless (eq emacsvox-terminal-review--view 'screen)
          (emacsvox-terminal-review--render 'screen))
        (emacsvox-terminal-review--goto-row row)
        (emacsvox-terminal-review-speak-current-line "Likely focus. "))
    (emacsvox-terminal--submit-review
     "No likely terminal focus was frozen for this review"
     'output-navigation)))

(defun emacsvox-terminal-review--speak-styled-region (region regions)
  "Read selection-like REGION among REGIONS with its rendered styling."
  (emacsvox-terminal--submit-review
   (emacsvox-terminal-review--styled-description
    (buffer-substring (+ (point-min) (plist-get region :start))
                      (+ (point-min) (plist-get region :end)))
    (cl-position region regions :test #'eq) (length regions)
    (plist-get region :row-start) (plist-get region :row-end))
   'output-navigation))

(defun emacsvox-terminal-review--move-styled-region (direction)
  "Move to and speak a frozen selection-like region in DIRECTION."
  (unless (derived-mode-p 'emacsvox-terminal-review-mode)
    (user-error "Open a frozen terminal review first"))
  (if-let* ((selection (emacsvox-terminal-review--select-styled-region direction)))
      (emacsvox-terminal-review--speak-styled-region (car selection) (cdr selection))
    (emacsvox-terminal--submit-review
     (if (eq direction 'next)
         "No later selection-like styled region is frozen"
       "No earlier selection-like styled region is frozen")
     'output-navigation)))

(defun emacsvox-terminal-review-next-styled-region ()
  "Move to and speak the next frozen selection-like styled region."
  (interactive)
  (emacsvox-terminal-review--move-styled-region 'next))

(defun emacsvox-terminal-review-previous-styled-region ()
  "Move to and speak the previous frozen selection-like styled region."
  (interactive)
  (emacsvox-terminal-review--move-styled-region 'previous))

(defun emacsvox-terminal-review-speak-view ()
  "Speak a bounded overview of the current immutable review view."
  (interactive)
  (unless (derived-mode-p 'emacsvox-terminal-review-mode)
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

(defun emacsvox-terminal-review-quit ()
  "Kill the content-bearing frozen terminal review and restore its prior window."
  (interactive)
  (unless (derived-mode-p 'emacsvox-terminal-review-mode)
    (user-error "Open a frozen terminal review first"))
  (emacsvox-terminal--submit
   "Frozen screen review closed"
   (emacsvox-terminal--facts 'command-interaction 'operation-completed)
   'state-change 'close-object 'urgent)
  (quit-window t))

;; Keep hooks installed before the review mode loads.  Both names
;; use the same keymap, so existing overrides apply in every adapter.
(defvaralias 'emacsvox-eat-review-mode-hook 'emacsvox-terminal-review-mode-hook)
(defvaralias 'emacsvox-eat-review-mode-map 'emacsvox-terminal-review-mode-map)
(defvaralias 'emacsvox-eat-review-mode-abbrev-table 'emacsvox-terminal-review-mode-abbrev-table)
(defvaralias 'emacsvox-eat-review-mode-syntax-table 'emacsvox-terminal-review-mode-syntax-table)

(defvar emacsvox-terminal-review-mode-map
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

(define-derived-mode emacsvox-terminal-review-mode special-mode "Terminal Review"
  "Review a frozen screen without sending input to Term, EAT or Ghostel.

Use n and p to move by row.  Press SPC, RET or period to read the row.
C returns to the captured cursor and h moves to the likely focus.
Use [ and ] to visit styled regions and x to read a Vim selection.

Press c for completion or help output and s for the screen.  Press a
to read the current view within the speech limit.  Use t for status
and i for metadata.  Press v to change the source terminal's detail
level or m to toggle background monitoring.  Press q to kill the copy."
  (setq-local emacsvox-aural-module 'eat
              emacsvox-aural-source-transform-function #'emacsvox-terminal--speech-text)
  (setq-local truncate-lines t)
  (buffer-disable-undo)
  (add-hook 'kill-buffer-hook #'emacsvox-terminal-review--forget-source nil t))

(defalias 'emacsvox-eat-review-mode #'emacsvox-terminal-review-mode)
;; Give the old name an explicit parent so checking either name with
;; derived-mode-p does not follow the alias back to the new mode.
(derived-mode-set-parent 'emacsvox-eat-review-mode 'special-mode)
(derived-mode-add-parents 'emacsvox-terminal-review-mode '(emacsvox-eat-review-mode))

(defun emacsvox-terminal-review-screen ()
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
        (emacsvox-terminal-review-mode)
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
        (if-let* ((row (emacsvox-terminal-review--current-row)))
            (emacsvox-terminal-review--row-description row)
          "The frozen review contains no rows"))
       (emacsvox-terminal--facts 'command-interaction 'operation-started)
       'state-change 'open-object 'urgent)
      buffer)))

;; Keep existing bindings and command remappings working in every terminal.
(defalias 'emacsvox-eat-review-speak-current-line #'emacsvox-terminal-review-speak-current-line)
(defalias 'emacsvox-eat-review-next-line #'emacsvox-terminal-review-next-line)
(defalias 'emacsvox-eat-review-previous-line #'emacsvox-terminal-review-previous-line)
(defalias 'emacsvox-eat-review-show-screen #'emacsvox-terminal-review-show-screen)
(defalias 'emacsvox-eat-review-show-completion #'emacsvox-terminal-review-show-completion)
(defalias 'emacsvox-eat-review-goto-cursor #'emacsvox-terminal-review-goto-cursor)
(defalias 'emacsvox-eat-review-goto-focus #'emacsvox-terminal-review-goto-focus)
(defalias 'emacsvox-eat-review-next-styled-region #'emacsvox-terminal-review-next-styled-region)
(defalias 'emacsvox-eat-review-previous-styled-region #'emacsvox-terminal-review-previous-styled-region)
(defalias 'emacsvox-eat-review-speak-view #'emacsvox-terminal-review-speak-view)
(defalias 'emacsvox-eat-review-quit #'emacsvox-terminal-review-quit)
(defalias 'emacsvox-eat-review-screen #'emacsvox-terminal-review-screen)

(provide 'emacsvox-terminal-review-mode)
;;; emacsvox-terminal-review-mode.el ends here

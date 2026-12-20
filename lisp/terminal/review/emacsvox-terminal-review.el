;;; emacsvox-terminal-review.el --- Inspect a terminal view  -*- lexical-binding: t; -*-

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

;; Read the current display or the retained view in a review buffer.
;; The review mode supplies the frozen values when it creates a buffer.

;;; Code:

(require 'emacsvox-terminal-commands)
(require 'emacsvox-terminal-explanation)

(defvar-local emacsvox-eat-review--terminal-name nil
  "Name of the terminal at the time the review was opened.")

(defvar-local emacsvox-eat-review--source-buffer nil
  "Live terminal buffer from which this frozen review was explicitly copied.")

(defvar-local emacsvox-eat-review--snapshot nil
  "Immutable terminal screen copied for this review buffer.")

(defvar-local emacsvox-eat-review--active-area nil
  "Bounded active area speech copied when this review was opened.")

(defvar-local emacsvox-eat-review--explanation nil
  "Content-free decision explanation captured with this frozen review.")

(defvar-local emacsvox-eat-review--completion nil
  "Immutable completion/help presentation copied for this review buffer.")

(defvar-local emacsvox-eat-review--focus nil
  "Immutable conservative focus inference copied for this review buffer.")

(defvar-local emacsvox-eat-review--status nil
  "Immutable terminal status copied for this review buffer.")

(defvar-local emacsvox-eat-review--selection nil
  "Visible Vim selection rows copied when opening this review.")

(defvar-local emacsvox-eat-review--metadata nil
  "Immutable sanitized terminal metadata change copied for this review buffer.")

(defun emacsvox-eat--ensure-review-context (&optional inspect keep-stream)
  "Check for a reviewable terminal and give inspection priority.
Call INSPECT before cancelling pending results.  With KEEP-STREAM,
withdraw just the pending report so later output can still follow."
  (unless (emacsvox-eat--terminal-buffer-p)
    (user-error "Open an EAT or Ghostel terminal first"))
  (when emacsvox-eat--secure-input-active-p
    (user-error "Terminal review is unavailable during secure input"))
  (prog1 (when inspect (funcall inspect))
    (if keep-stream
        (emacsvox-terminal--cancel-program)
      (emacsvox-eat--interrupt-interaction))))

(defun emacsvox-eat--review-facts (&optional operation)
  "Return semantic facts for explicit terminal review of OPERATION."
  (append
   '(:role command-output :command-interaction-kind shell)
   (when operation (list :command-operation operation))))

(defun emacsvox-eat--submit-review (content &optional operation)
  "Submit retained terminal CONTENT for explicit OPERATION review."
  (emacsvox-eat--submit
   content (emacsvox-eat--review-facts operation) 'inspection))

(defun emacsvox-eat--review-state-value (terminal-variable review-variable)
  "Return retained TERMINAL-VARIABLE or frozen REVIEW-VARIABLE for review."
  (cond
   ((derived-mode-p 'emacsvox-eat-review-mode)
    (symbol-value review-variable))
   ((emacsvox-eat--terminal-buffer-p)
    (emacsvox-eat--ensure-review-context)
    (symbol-value terminal-variable))
   (t (user-error "Open an EAT or Ghostel terminal or a frozen review"))))

(defun emacsvox-eat-speak-prompt ()
  "Read the most recently identified shell prompt.
This explicit command works regardless of autospeak or prompt preference."
  (interactive)
  (emacsvox-eat--ensure-review-context)
  (if emacsvox-eat--last-prompt
      (emacsvox-eat--submit
       emacsvox-eat--last-prompt
       (emacsvox-eat--facts 'command-prompt 'focus-entered 'command-navigation)
       'navigation)
    (emacsvox-eat--submit-review "No identified terminal prompt is available")))

(defun emacsvox-eat--review-status ()
  "Describe the current task or the last status on the live display."
  (or (emacsvox-terminal--program-review) emacsvox-eat--last-status-text))

(defun emacsvox-eat-speak-retained-status ()
  "Read the current program report or the last retained terminal status.
In Ghostel this includes any message the program sent with its report.
In frozen review read the status captured with that screen."
  (interactive)
  (if-let* ((status (if (derived-mode-p 'emacsvox-eat-review-mode)
                        emacsvox-eat-review--status
                      (emacsvox-eat--ensure-review-context
                       #'emacsvox-eat--review-status
                       (eq (plist-get emacsvox-terminal--program :state) 'working))))
            (content (emacsvox-eat--bounded-review-output (list status))))
      (emacsvox-eat--submit-review
       (concat "Retained terminal status: " content) 'output-navigation)
    (emacsvox-eat--submit-review
     "No terminal status is retained" 'output-navigation)))

(defun emacsvox-eat--profile-selection ()
  "Capture the active reader's selection while its own context is current."
  (when-let* ((emacsvox-eat--screen-snapshot) ((not emacsvox-eat--profile-suspended))
              (rows (emacsvox-eat--profile-call :selection emacsvox-eat--screen-snapshot)))
    (mapcar (or (plist-get (emacsvox-eat--profile-reader) :selection-row) #'identity) rows)))

(defun emacsvox-eat-speak-vim-selection ()
  "Read the visible Vim selection in this terminal or frozen review."
  (interactive)
  (let* ((rows (if (derived-mode-p 'emacsvox-eat-review-mode) emacsvox-eat-review--selection
                 (emacsvox-eat--ensure-review-context)
                 (emacsvox-eat--profile-selection)))
         (text (and rows (emacsvox-eat--bounded-review-output rows))))
    (emacsvox-eat--submit-review
     (if text (concat "Visible selection, " text) "No visible Vim selection") 'output-navigation)))

(defun emacsvox-eat--retained-metadata-lines (metadata)
  "Return explicit-review lines for sanitized retained METADATA."
  (let (lines)
    (when (plist-get metadata :title-changed)
      (push
       (if-let* ((title (plist-get metadata :title))
                 ((not (string-empty-p title))))
           (format "Terminal title: %s"
                   (emacsvox-eat--sanitize-output-row title))
         "Terminal title cleared")
       lines))
    (when (plist-get metadata :cwd-changed)
      (push
       (if-let* ((cwd (plist-get metadata :cwd))
                 ((not (string-empty-p cwd))))
           (format "Working directory: %s"
                   (emacsvox-eat--sanitize-output-row cwd))
         "Working directory unavailable")
       lines))
    (nreverse lines)))

(defun emacsvox-eat-speak-retained-metadata ()
  "Speak the latest retained or explicitly frozen title/directory change."
  (interactive)
  (let* ((metadata
          (emacsvox-eat--review-state-value
           'emacsvox-eat--last-metadata-change
           'emacsvox-eat-review--metadata))
         (lines (and metadata (emacsvox-eat--retained-metadata-lines metadata)))
         (content (and lines (emacsvox-eat--bounded-review-output lines))))
    (if content
        (emacsvox-eat--submit-review content 'output-navigation)
      (emacsvox-eat--submit-review
       "No terminal metadata change is retained" 'output-navigation))))

(defun emacsvox-eat--review-question (screen area)
  "Review a pending question in the active AREA of SCREEN.
For explicit review we can start at the latest visible shell command
even when focus changed before the question arrived.  This evidence
alone never triggers automatic speech or authorises input."
  (when-let* (((plist-get screen :alternate-screen))
              ((or (plist-get area :window) (plist-get area :layout)))
              (rows (plist-get screen :rows))
              (cursor (plist-get screen :cursor-row))
              ((<= (plist-get area :top) cursor (1- (plist-get area :bottom))))
              (question
               (or (plist-get screen :reply-question)
                   (when-let* ((end (emacsvox-eat--question-at-cursor screen))
                               (start (cl-loop for i downfrom (1- cursor) to (plist-get area :top)
                                               when (string-match-p emacsvox-eat--shell-history-prefix
                                                                    (nth i rows))
                                               return (1+ i))))
                     (list :start start :row cursor :end end))))
              ((not (emacsvox-eat--divided-area-p
                     screen area (emacsvox-eat--list-slice rows (plist-get area :top) (1+ cursor))))))
    (emacsvox-eat--question-text screen question #'emacsvox-eat--bounded-review-output)))

(defun emacsvox-eat--active-review-text ()
  "Describe the active part of the retained redacted terminal display.
An unresolved split must never widen the request to a whole terminal."
  (let* ((screen emacsvox-eat--screen-snapshot)
         (layout (plist-get screen :layout))
         (size (plist-get screen :size))
         (activity (emacsvox-eat--reader-context screen))
         (area (or (plist-get activity :area) (and size (emacsvox-eat--application-area screen))))
         (uncertain "Active area uncertain. Use row or frozen screen review"))
    (cond
     ((null screen) "No terminal screen snapshot is available")
     ((plist-get screen :mux-control)
      (emacsvox-eat--render-description (emacsvox-eat--mux-describe (plist-get screen :mux-control))
                                       #'emacsvox-eat--bounded-review-output))
     ((or (null size) (memq (caar layout) '(uncertain multiplexer)) emacsvox-eat--profile-suspended
          (plist-get activity :incomplete) (plist-get screen :activity-exit)) uncertain)
     ((emacsvox-eat--tracked-action) uncertain)
     ((and (not activity)
           (emacsvox-eat--review-question screen area)))
     (t
      (if-let* ((description
                 (if-let* ((describe (emacsvox-eat--reader-property activity :describe)))
                     (funcall describe activity screen)
                   (emacsvox-eat--pane-description screen area))))
          (or (emacsvox-eat--render-description description #'emacsvox-eat--bounded-review-output)
              "Active area is blank")
        uncertain)))))

(defun emacsvox-eat-speak-active-area ()
  "Read the current terminal pane, document, editor window or selected control.
Exclude recognised status bars and previews.  If the bounds are uncertain,
use row or frozen screen review.  In frozen review read the captured area."
  (interactive)
  (let ((text (if (derived-mode-p 'emacsvox-eat-review-mode)
                  emacsvox-eat-review--active-area
                (emacsvox-eat--ensure-review-context #'emacsvox-eat--active-review-text))))
    (emacsvox-eat--submit-review (or text "No active area was captured") 'output-navigation)))

(defun emacsvox-eat-explain-speech ()
  "Explain this terminal profile, active layout, interaction and last decision.
Include recognised window numbers and positions.  Omit window names
and application text.  A result selected for speech can still be
interrupted before playback.  In frozen review use the captured decision."
  (interactive)
  (emacsvox-eat--submit-review
   (if (derived-mode-p 'emacsvox-eat-review-mode)
       (or emacsvox-eat-review--explanation "No terminal decision was captured")
     (emacsvox-eat--ensure-review-context #'emacsvox-eat--explain-view))
   'output-navigation))

(defun emacsvox-eat-describe-layout (&optional details)
  "Describe visible tmux panes or GNU Screen regions in EAT or Ghostel.
Identify the selected region, visible window numbers and names, and
tmux zoom.  With prefix argument DETAILS, include one-based terminal
rows and columns.  In frozen review describe the captured screen."
  (interactive "P")
  (let ((screen (if (derived-mode-p 'emacsvox-eat-review-mode)
                    emacsvox-eat-review--snapshot
                  (emacsvox-eat--ensure-review-context)
                  (or emacsvox-eat--outer-screen emacsvox-eat--screen-snapshot))))
    (emacsvox-eat--submit-review
     (emacsvox-eat--bounded-review-output
      (list (emacsvox-eat--layout-description
             screen details (or emacsvox-eat-review--terminal-name (emacsvox-terminal--name)))))
     'output-navigation)))

(defun emacsvox-eat-speak-current-row ()
  "Speak the terminal cursor row from the latest retained screen snapshot."
  (interactive)
  (emacsvox-eat--ensure-review-context)
  (let* ((snapshot emacsvox-eat--screen-snapshot)
         (rows (plist-get snapshot :rows))
         (row (plist-get snapshot :cursor-row)))
    (cond
     ((null snapshot)
      (emacsvox-eat--submit-review
       "No terminal screen snapshot is available" 'output-navigation))
     ((not (and (integerp row) (< -1 row (length rows))))
      (emacsvox-eat--submit-review
       "The retained terminal screen has no cursor row"
       'output-navigation))
     (t
      (let* ((reader (plist-get (emacsvox-eat--profile-reader) :cursor))
             (text (emacsvox-eat--sanitize-output-row
                    (if reader (funcall reader snapshot) (nth row rows)))))
        (if (and reader (string-blank-p text))
            (emacsvox-eat--profile-call :blank (format "Current terminal row %d of %d" (1+ row) (length rows)) t)
          (emacsvox-eat--submit-review
           (if (string-empty-p (string-trim text))
               (format "Current terminal row %d of %d is blank" (1+ row) (length rows))
             (format "Current terminal row %d of %d: %s"
                     (1+ row) (length rows) (emacsvox-eat--speech-row text)))
           'output-navigation)))))))

(defun emacsvox-eat--style-change-row-label (diff snapshot)
  "Return the retained row label for a style-only DIFF at SNAPSHOT."
  (when-let* ((change (plist-get diff :style-change))
              (text (plist-get snapshot :text))
              ((stringp text))
              (start (plist-get change :start))
              (new-end (plist-get change :new-end))
              ((integerp start))
              ((integerp new-end)))
    (let* ((starts (emacsvox-eat--row-start-offsets text))
           (first (emacsvox-eat--row-for-offset starts start))
           (last
            (emacsvox-eat--row-for-offset
             starts (max start (1- new-end)))))
      (emacsvox-eat--row-range-label first last))))

(defun emacsvox-eat--last-change-description (diff snapshot)
  "Return an explicit-review description of retained DIFF at SNAPSHOT."
  (cond
   ((plist-get diff :alternate-screen-changed)
    (if (plist-get snapshot :alternate-screen)
        "The last terminal change entered an application screen"
      "The last terminal change returned to the main screen"))
   ((plist-get diff :generation-changed)
    "The last terminal change started a new display generation")
   ((plist-get diff :prompt-status-changed)
    (if-let* ((status
               (emacsvox-eat--prompt-status-text
                (plist-get diff :new-prompt-status))))
        (format "The terminal prompt reports: %s" status)
      "The terminal prompt status is no longer available"))
   ((plist-get diff :text-changed)
    (let* ((change (plist-get diff :row-change))
           (start (or (plist-get change :start) 0))
           (rows (plist-get change :new-rows))
           (end (max start (+ start (length rows) -1)))
           (label (emacsvox-eat--row-range-label start end))
           (content (emacsvox-eat--bounded-review-output rows)))
      (cond
       (content
        (format "Last terminal text change, %s:\n%s" label content))
       (rows
        (format "The last terminal text change left %s blank" label))
       (t
        (format "The last terminal text change removed content at %s"
                label)))))
   ((plist-get diff :style-changed)
    (if-let* ((label
               (emacsvox-eat--style-change-row-label diff snapshot)))
        (format "The last terminal change affected styling on %s" label)
      "The last terminal change affected terminal styling"))
   ((plist-get diff :cursor-moved)
    (let ((row (plist-get snapshot :cursor-row))
          (column (plist-get snapshot :cursor-column)))
      (if (and (integerp row) (integerp column))
          (format "The terminal cursor last moved to row %d, column %d"
                  (1+ row) (1+ column))
        "The last terminal change moved the cursor")))
   ((plist-get diff :size-changed)
    (if-let* ((size (plist-get snapshot :size)))
        (format "The terminal was resized to %d columns by %d rows"
                (car size) (cdr size))
      "The terminal size changed"))
   ((or (plist-get diff :title-changed) (plist-get diff :cwd-changed))
    (cond
     ((and (plist-get diff :title-changed) (plist-get diff :cwd-changed))
      "The terminal title and working directory changed")
     ((plist-get diff :title-changed) "The terminal title changed")
     (t "The terminal working directory changed")))
   ((plist-get diff :cursor-type-changed)
    "The terminal cursor style changed")
   (t "No classified terminal screen change is retained")))

(defun emacsvox-eat-speak-last-change ()
  "Speak the most recent quiesced terminal change from retained state."
  (interactive)
  (emacsvox-eat--ensure-review-context)
  (if (and emacsvox-eat--last-screen-diff
           emacsvox-eat--last-changed-screen)
      (emacsvox-eat--submit-review
       (concat (plist-get (plist-get emacsvox-eat--last-screen-diff :reader) :note)
               (emacsvox-eat--last-change-description
                emacsvox-eat--last-screen-diff
                emacsvox-eat--last-changed-screen))
       'output-navigation)
    (emacsvox-eat--submit-review
     "No terminal screen change is retained" 'output-navigation)))

(defun emacsvox-eat-speak-likely-focus ()
  "Speak the latest conservative terminal focus inference for review."
  (interactive)
  (emacsvox-eat--ensure-review-context)
  (if-let* ((focus emacsvox-eat--last-likely-focus)
            (text
             (emacsvox-eat--bounded-focus-text
              (or (plist-get focus :text) ""))))
      (let* ((kind (plist-get focus :kind))
             (confidence (or (plist-get focus :confidence) 'unknown))
             (row (plist-get focus :row-start))
             (label
              (if (eq kind 'highlight)
                  "Likely terminal highlight"
                "Likely terminal cursor row")))
        (emacsvox-eat--submit-review
         (format "%s, %s confidence%s: %s"
                 label confidence
                 (if (integerp row)
                     (format ", row %d" (1+ row))
                   "")
                 text)
         'output-navigation))
    (emacsvox-eat--submit-review
     "No likely terminal focus is retained" 'output-navigation)))

(defun emacsvox-eat-speak-completion-output ()
  "Speak the latest retained terminal candidate or help-row presentation."
  (interactive)
  (emacsvox-eat--ensure-review-context)
  (if-let* ((completion emacsvox-eat--last-completion-output))
      (let* ((items-p (eq (plist-get completion :layout) 'items))
             (count
              (or (and items-p (plist-get completion :item-count))
                  (plist-get completion :row-count)
                  (length (plist-get completion :rows))))
             (noun (if items-p "candidate" "completion row"))
             (visible-p
              (eq (plist-get completion :confidence) 'unanchored))
             (heading
              (format "%s%d%s %s%s retained"
                      (if visible-p "At least " "")
                      count
                      (if visible-p " visible" "")
                      noun
                      (if (= count 1) "" "s")))
             (content
              (emacsvox-eat--bounded-review-output
               (plist-get completion :rows))))
        (emacsvox-eat--submit-review
         (if content (concat heading ":\n" content) heading)
         'completion))
    (emacsvox-eat--submit-review
     "No terminal completion output is retained" 'completion)))

(defun emacsvox-eat-speak-visible-screen ()
  "Speak a bounded frozen copy of the latest retained terminal screen."
  (interactive)
  (emacsvox-eat--ensure-review-context)
  (if-let* ((snapshot (or emacsvox-eat--outer-screen emacsvox-eat--screen-snapshot)))
      (let* ((rows (plist-get snapshot :rows))
             (count (length rows))
             (cursor-row (plist-get snapshot :cursor-row))
             (heading
              (format "Frozen %s terminal screen, %d row%s%s"
                      (if (plist-get snapshot :alternate-screen)
                          "application"
                        "main")
                      count (if (= count 1) "" "s")
                      (if (integerp cursor-row)
                          (format ", cursor row %d" (1+ cursor-row))
                        ", no cursor row")))
             (content (emacsvox-eat--bounded-review-output rows)))
        (emacsvox-eat--submit-review
         (if content
             (concat heading ":\n" content)
           (concat heading "; screen is blank"))
         'output-navigation))
    (emacsvox-eat--submit-review
     "No terminal screen snapshot is available" 'output-navigation)))

(provide 'emacsvox-terminal-review)
;;; emacsvox-terminal-review.el ends here

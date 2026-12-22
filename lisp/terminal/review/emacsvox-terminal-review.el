;;; emacsvox-terminal-review.el --- Inspect a terminal view  -*- lexical-binding: t; -*-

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

;; Read the current display or the retained view in a review buffer.
;; The review mode supplies the frozen values when it creates a buffer.

;;; Code:

(require 'emacsvox-terminal-commands)
(require 'emacsvox-terminal-completion)
(require 'emacsvox-terminal-completion-feedback)
(require 'emacsvox-terminal-explanation)
(require 'emacsvox-terminal-review-display)
(require 'emacsvox-terminal-review-feedback)
(require 'emacsvox-terminal-layout-review)

(defvar-local emacsvox-terminal-review--terminal-name nil
  "Name of the terminal at the time the review was opened.")

(defvar-local emacsvox-terminal-review--source-buffer nil
  "Live terminal buffer from which this frozen review was explicitly copied.")

(defvar-local emacsvox-terminal-review--active-area nil
  "Bounded active area speech copied when this review was opened.")

(defvar-local emacsvox-terminal-review--explanation nil
  "Content-free decision explanation captured with this frozen review.")

(defvar-local emacsvox-terminal-review--status nil
  "Immutable terminal status copied for this review buffer.")

(defvar-local emacsvox-terminal-review--results nil
  "Command results retained in the active shell when the screen was frozen.")

(defvar-local emacsvox-terminal-review--selection nil
  "Visible Vim selection rows copied when opening this review.")

(defvar-local emacsvox-terminal-review--metadata nil
  "Immutable sanitized terminal metadata change copied for this review buffer.")

(defvar-local emacsvox-terminal-review--navigation-delivery-key nil
  "Replacement key used to interrupt stale frozen-row announcements.")

(defun emacsvox-terminal-review--attach (source key)
  "Connect the review to SOURCE and use KEY for its movement announcements."
  (setq-local emacsvox-terminal-review--source-buffer source
              emacsvox-terminal-review--navigation-delivery-key key))

(defun emacsvox-terminal-review--forget-source ()
  "Clear the source terminal's reference when this review buffer is killed."
  (let ((source emacsvox-terminal-review--source-buffer)
        (review (current-buffer)))
    (setq emacsvox-terminal-review--source-buffer nil)
    (when (buffer-live-p source)
      (with-current-buffer source
        (emacsvox-terminal--kill-review-buffer review)))))

(defun emacsvox-terminal--ensure-review-context (&optional inspect keep-stream)
  "Check for a reviewable terminal and give inspection priority.
Call INSPECT before cancelling pending results.  With KEEP-STREAM,
withdraw just the pending report so later output can still follow."
  (unless (emacsvox-terminal--buffer-p)
    (user-error "Open Term, EAT or Ghostel first"))
  (when emacsvox-terminal--secure-input-active-p
    (user-error "Terminal review is unavailable during secure input"))
  (prog1 (when inspect (funcall inspect))
    (emacsvox-terminal--interrupt-interaction (if keep-stream 'status 'review))))

(defun emacsvox-terminal--review-facts (&optional operation)
  "Return semantic facts for explicit terminal review of OPERATION."
  (append
   '(:role command-output :command-interaction-kind shell)
   (when operation (list :command-operation operation))))

(defun emacsvox-terminal--submit-review (content &optional operation movement)
  "Read CONTENT for review OPERATION, replacing stale MOVEMENT in this view."
  (let ((facts (emacsvox-terminal--review-facts operation)))
    (if movement
        (emacsvox-terminal--submit content facts 'inspection nil 'replaceable
                                   emacsvox-terminal-review--navigation-delivery-key)
      (emacsvox-terminal--submit content facts 'inspection))))

(defun emacsvox-terminal--review-state-value (terminal-variable review-variable)
  "Return retained TERMINAL-VARIABLE or frozen REVIEW-VARIABLE for review."
  (cond
   ((derived-mode-p 'emacsvox-terminal-review-mode)
    (symbol-value review-variable))
   ((emacsvox-terminal--buffer-p)
    (emacsvox-terminal--ensure-review-context)
    (symbol-value terminal-variable))
   (t (user-error "Open a supported terminal or its frozen review"))))

(defun emacsvox-terminal-speak-prompt ()
  "Read the most recently identified shell prompt.
This explicit command works regardless of autospeak or prompt preference."
  (interactive)
  (emacsvox-terminal--ensure-review-context)
  (if emacsvox-terminal--last-prompt
      (emacsvox-terminal--submit
       emacsvox-terminal--last-prompt
       (emacsvox-terminal--facts 'command-prompt 'focus-entered 'command-navigation)
       'navigation)
    (emacsvox-terminal--submit-review "No identified terminal prompt is available")))

(defun emacsvox-terminal--review-status ()
  "Describe the current task or the last status on the live display."
  (or (emacsvox-terminal--program-review) emacsvox-terminal--last-status-text))

(defun emacsvox-terminal-speak-retained-status ()
  "Read the current program report or the last retained terminal status.
In Ghostel this includes any message the program sent with its report.
In frozen review read the status captured with that screen."
  (interactive)
  (if-let* ((status (if (derived-mode-p 'emacsvox-terminal-review-mode)
                        emacsvox-terminal-review--status
                      (emacsvox-terminal--ensure-review-context
                       #'emacsvox-terminal--review-status
                       (eq (plist-get emacsvox-terminal--program :state) 'working))))
            (content (emacsvox-terminal--bounded-review-output (list status))))
      (emacsvox-terminal--submit-review
       (concat "Retained terminal status: " content) 'output-navigation)
    (emacsvox-terminal--submit-review
     "No terminal status is retained" 'output-navigation)))

(defun emacsvox-terminal--profile-selection ()
  "Capture the active reader's selection while its own context is current."
  (when-let* ((view (emacsvox-terminal--retained-view))
              ((not (plist-get view :review-only)))
              ((not emacsvox-terminal--profile-suspended))
              (rows (emacsvox-terminal--profile-call :selection view)))
    (mapcar (or (plist-get (emacsvox-terminal--profile-reader) :selection-row) #'identity) rows)))

(defun emacsvox-terminal-speak-vim-selection ()
  "Read the visible Vim selection in this terminal or frozen review."
  (interactive)
  (let* ((rows (if (derived-mode-p 'emacsvox-terminal-review-mode) emacsvox-terminal-review--selection
                 (emacsvox-terminal--ensure-review-context)
                 (emacsvox-terminal--profile-selection)))
         (text (and rows (emacsvox-terminal--bounded-review-output rows))))
    (emacsvox-terminal--submit-review
     (if text (concat "Visible selection, " text) "No visible Vim selection") 'output-navigation)))

(defun emacsvox-terminal--retained-metadata-lines (metadata)
  "Return explicit-review lines for sanitized retained METADATA."
  (let (lines)
    (when (plist-get metadata :title-changed)
      (push
       (if-let* ((title (plist-get metadata :title))
                 ((not (string-empty-p title))))
           (format "Terminal title: %s"
                   (emacsvox-terminal--sanitize-output-row title))
         "Terminal title cleared")
       lines))
    (when (plist-get metadata :cwd-changed)
      (push
       (if-let* ((cwd (plist-get metadata :cwd))
                 ((not (string-empty-p cwd))))
           (format "Working directory: %s"
                   (emacsvox-terminal--sanitize-output-row cwd))
         "Working directory unavailable")
       lines))
    (nreverse lines)))

(defun emacsvox-terminal-speak-retained-metadata ()
  "Speak the latest retained or explicitly frozen title/directory change."
  (interactive)
  (let* ((metadata
          (emacsvox-terminal--review-state-value
           'emacsvox-terminal--last-metadata-change
           'emacsvox-terminal-review--metadata))
         (lines (and metadata (emacsvox-terminal--retained-metadata-lines metadata)))
         (content (and lines (emacsvox-terminal--bounded-review-output lines))))
    (if content
        (emacsvox-terminal--submit-review content 'output-navigation)
      (emacsvox-terminal--submit-review
       "No terminal metadata change is retained" 'output-navigation))))

(defun emacsvox-terminal--review-question (screen area)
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
                   (when-let* ((end (emacsvox-terminal--question-at-cursor screen))
                               (start (cl-loop for i downfrom (1- cursor) to (plist-get area :top)
                                               when (string-match-p emacsvox-terminal--shell-history-prefix
                                                                    (nth i rows))
                                               return (1+ i))))
                     (list :start start :row cursor :end end))))
              ((not (emacsvox-terminal--divided-area-p
                     screen area (emacsvox-terminal--list-slice rows (plist-get area :top) (1+ cursor))))))
    (emacsvox-terminal--question-text screen question #'emacsvox-terminal--bounded-review-output)))

(defun emacsvox-terminal--active-review-text ()
  "Describe the active part of the retained redacted terminal display.
An unresolved split must never widen the request to a whole terminal."
  (let* ((screen (emacsvox-terminal--retained-view))
         (size (unless (plist-get screen :review-only) (plist-get screen :size)))
         (activity (and size (emacsvox-terminal--reader-context screen)))
         (area (or (plist-get activity :area) (and size (emacsvox-terminal--application-area screen))))
         (uncertain "Active area uncertain. Use row or frozen screen review"))
    (cond
     ((null screen) "No terminal screen snapshot is available")
     ((plist-get screen :mux-control)
      (emacsvox-terminal--render-description (emacsvox-terminal--mux-describe (plist-get screen :mux-control))
                                       #'emacsvox-terminal--bounded-review-output))
     ((or (null size) (emacsvox-terminal--unresolved-view-p screen) emacsvox-terminal--profile-suspended
          (plist-get activity :incomplete) (plist-get screen :activity-exit)) uncertain)
     ((emacsvox-terminal--tracked-action) uncertain)
     ((and (not activity)
           (emacsvox-terminal--review-question screen area)))
     (t
      (if-let* ((description
                 (if-let* ((describe (emacsvox-terminal--reader-property activity :describe)))
                     (funcall describe activity screen)
                   (emacsvox-terminal--pane-description screen area))))
          (or (emacsvox-terminal--render-description description #'emacsvox-terminal--bounded-review-output)
              "Active area is blank")
        uncertain)))))

(defun emacsvox-terminal-speak-active-area ()
  "Read the current terminal pane, document, editor window or selected control.
Exclude recognised status bars and previews.  If the bounds are uncertain,
use row or frozen screen review.  In frozen review read the captured area."
  (interactive)
  (let ((text (if (derived-mode-p 'emacsvox-terminal-review-mode)
                  emacsvox-terminal-review--active-area
                (emacsvox-terminal--ensure-review-context #'emacsvox-terminal--active-review-text))))
    (emacsvox-terminal--submit-review (or text "No active area was captured") 'output-navigation)))

(defun emacsvox-terminal--review-recording (&optional formatter)
  "Start or inspect the next interaction in this live terminal.
When starting, FORMATTER can supply the review text on inspection."
  (unless (and (emacsvox-terminal--buffer-p) (emacsvox-terminal--live-p)
               (emacsvox-terminal--following-live-p))
    (user-error "Follow the live cursor in a terminal to record an interaction"))
  (when (or (emacsvox-terminal--protected-row-p)
            (eq (emacsvox-terminal--observation-hold) 'protected-input))
    (emacsvox-terminal--take-recording)
    (user-error "Recording is unavailable during protected input"))
  (if emacsvox-terminal--recording
      (let ((explain (or emacsvox-terminal--recording-formatter
                         #'emacsvox-terminal--explain-recording)))
        (funcall explain (emacsvox-terminal--inspect-recording #'emacsvox-terminal--ensure-review-context)))
    (emacsvox-terminal--ensure-review-context)
    (emacsvox-terminal--arm-recording formatter)
    "Recording one terminal interaction. Repeat with prefix to inspect"))

(defun emacsvox-terminal-explain-speech (&optional record)
  "Explain this terminal profile, active layout, interaction and last decision.
Include recognised window numbers and positions.  Omit window names
and application text.  A result selected for speech can still be
interrupted before playback.  In frozen review use the captured decision.

With prefix argument RECORD, arm one interaction in a live terminal.
Repeat with a prefix within a minute to hear the timing and replay the
priority checks.  Keep only timing and decision categories in memory.
Inspection forgets the record and sends no input to the terminal."
  (interactive "P")
  (emacsvox-terminal--submit-review
   (cond
    (record (emacsvox-terminal--review-recording))
    ((derived-mode-p 'emacsvox-terminal-review-mode)
     (or emacsvox-terminal-review--explanation "No terminal decision was captured"))
    (t
     (emacsvox-terminal--ensure-review-context)
     (emacsvox-terminal--explain-view)))
   'output-navigation))

(defun emacsvox-terminal-describe-layout (&optional details)
  "Describe visible tmux panes or GNU Screen regions in Term, EAT or Ghostel.
Identify the selected region, visible window numbers and names, and
tmux zoom.  With prefix argument DETAILS, include one-based terminal
rows and columns.  In frozen review describe the captured screen."
  (interactive "P")
  (let ((screen (if (derived-mode-p 'emacsvox-terminal-review-mode)
                    emacsvox-terminal-review--snapshot
                  (emacsvox-terminal--ensure-review-context)
                  (emacsvox-terminal--retained-display))))
    (emacsvox-terminal--submit-review
     (emacsvox-terminal--bounded-review-output
      (list (emacsvox-terminal--layout-description
             screen details (or emacsvox-terminal-review--terminal-name (emacsvox-terminal--name)))))
     'output-navigation)))

(defun emacsvox-terminal-speak-current-row ()
  "Speak the terminal cursor row from the latest retained screen snapshot."
  (interactive)
  (emacsvox-terminal--ensure-review-context)
  (let* ((active (emacsvox-terminal--retained-view))
         (unresolved (emacsvox-terminal--unresolved-view-p active))
         (snapshot (if unresolved (emacsvox-terminal--retained-display) active))
         (rows (plist-get snapshot :rows))
         (row (plist-get snapshot :cursor-row)))
    (cond
     ((null snapshot)
      (emacsvox-terminal--submit-review
       "No terminal screen snapshot is available" 'output-navigation))
     ((not (and (integerp row) (< -1 row (length rows))))
      (emacsvox-terminal--submit-review
       "The retained terminal screen has no cursor row"
       'output-navigation))
     (t
      (let* ((reader (unless (or unresolved (plist-get snapshot :review-only))
                       (plist-get (emacsvox-terminal--profile-reader) :cursor)))
             (text (emacsvox-terminal--sanitize-output-row
                    (if reader (funcall reader snapshot) (nth row rows))))
             (data (list :view 'live :index row :count (length rows) :text text)))
        (if (and reader (string-blank-p text))
            (emacsvox-terminal--profile-call :blank (emacsvox-terminal-review--row-label data) t)
          (emacsvox-terminal--submit-review
           (emacsvox-terminal-review--row-description data) 'output-navigation)))))))

(defun emacsvox-terminal-speak-last-change ()
  "Speak the most recent quiesced terminal change from retained state."
  (interactive)
  (emacsvox-terminal--ensure-review-context)
  (if (and emacsvox-terminal--last-screen-diff
           emacsvox-terminal--last-changed-screen)
      (emacsvox-terminal--submit-review
       (concat (plist-get (plist-get emacsvox-terminal--last-screen-diff :reader) :note)
               (emacsvox-terminal--last-change-description
                emacsvox-terminal--last-screen-diff
                emacsvox-terminal--last-changed-screen))
       'output-navigation)
    (emacsvox-terminal--submit-review
     "No terminal screen change is retained" 'output-navigation)))

(defun emacsvox-terminal-speak-likely-focus ()
  "Speak the latest conservative terminal focus inference for review."
  (interactive)
  (emacsvox-terminal--ensure-review-context)
  (if-let* ((focus (emacsvox-terminal--retained-focus))
            (text
             (emacsvox-terminal--bounded-focus-text
              (or (plist-get focus :text) ""))))
      (let* ((kind (plist-get focus :kind))
             (confidence (or (plist-get focus :confidence) 'unknown))
             (row (plist-get focus :row-start))
             (label
              (if (eq kind 'highlight)
                  "Likely terminal highlight"
                "Likely terminal cursor row")))
        (emacsvox-terminal--submit-review
         (format "%s, %s confidence%s: %s"
                 label confidence
                 (if (integerp row)
                     (format ", row %d" (1+ row))
                   "")
                 text)
         'output-navigation))
    (emacsvox-terminal--submit-review
     "No likely terminal focus is retained" 'output-navigation)))

(defun emacsvox-terminal-speak-completion-output ()
  "Speak the latest retained terminal candidate or help-row presentation."
  (interactive)
  (emacsvox-terminal--ensure-review-context)
  (if-let* ((completion (emacsvox-terminal--retained-completion)))
      (let ((heading (emacsvox-terminal--completion-count-text completion 'review))
            (content (emacsvox-terminal--bounded-review-output (plist-get completion :rows))))
        (emacsvox-terminal--submit-review
         (if content (concat heading ":\n" content) heading)
         'completion))
    (emacsvox-terminal--submit-review
     "No terminal completion output is retained" 'completion)))

(defun emacsvox-terminal-speak-visible-screen ()
  "Speak a bounded frozen copy of the latest retained terminal screen."
  (interactive)
  (emacsvox-terminal--ensure-review-context)
  (if-let* ((snapshot (emacsvox-terminal--retained-display)))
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
             (content (emacsvox-terminal--bounded-review-output rows)))
        (emacsvox-terminal--submit-review
         (if content
             (concat heading ":\n" content)
           (concat heading "; screen is blank"))
         'output-navigation))
    (emacsvox-terminal--submit-review
     "No terminal screen snapshot is available" 'output-navigation)))

;; Keep existing bindings and command remappings working in every terminal.
(defalias 'emacsvox-eat-speak-prompt #'emacsvox-terminal-speak-prompt)
(defalias 'emacsvox-eat-speak-retained-status #'emacsvox-terminal-speak-retained-status)
(defalias 'emacsvox-eat-speak-vim-selection #'emacsvox-terminal-speak-vim-selection)
(defalias 'emacsvox-eat-speak-retained-metadata #'emacsvox-terminal-speak-retained-metadata)
(defalias 'emacsvox-eat-speak-active-area #'emacsvox-terminal-speak-active-area)
(defalias 'emacsvox-eat-explain-speech #'emacsvox-terminal-explain-speech)
(defalias 'emacsvox-eat-describe-layout #'emacsvox-terminal-describe-layout)
(defalias 'emacsvox-eat-speak-current-row #'emacsvox-terminal-speak-current-row)
(defalias 'emacsvox-eat-speak-last-change #'emacsvox-terminal-speak-last-change)
(defalias 'emacsvox-eat-speak-likely-focus #'emacsvox-terminal-speak-likely-focus)
(defalias 'emacsvox-eat-speak-completion-output #'emacsvox-terminal-speak-completion-output)
(defalias 'emacsvox-eat-speak-visible-screen #'emacsvox-terminal-speak-visible-screen)

(provide 'emacsvox-terminal-review)
;;; emacsvox-terminal-review.el ends here

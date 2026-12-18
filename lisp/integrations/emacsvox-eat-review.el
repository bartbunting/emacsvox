;;; emacsvox-eat-review.el --- Frozen EAT screen review  -*- lexical-binding: t; -*-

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
;; Frozen, read-only review and explicit inspection for EAT screen state.
;; Load `emacsvox-eat' rather than requiring this module directly.

;;; Code:

(require 'emacsvox-eat-input)
(defvar emacsvox-eat-review-map)
(declare-function emacsvox-settings-integrations--eat-choose
                  "emacsvox-settings-integrations" (kind &optional context))

;;;  Snapshot Review:

(defvar-local emacsvox-eat-review--source-buffer nil
  "Live EAT buffer from which this frozen review was explicitly copied.")

(defvar-local emacsvox-eat-review--snapshot nil
  "Immutable concealed-redacted EAT screen copied for this review buffer.")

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

(autoload 'emacsvox-eat--vim-selected-rows "emacsvox-eat-vim")
(autoload 'emacsvox-eat--vim-review-rows "emacsvox-eat-vim")
(autoload 'emacsvox-eat--vim-selection-row-text "emacsvox-eat-vim")
(autoload 'emacsvox-eat--vim-blank-row "emacsvox-eat-vim")

(defvar-local emacsvox-eat-review--metadata nil
  "Immutable sanitized terminal metadata change copied for this review buffer.")

(defvar-local emacsvox-eat-review--view 'screen
  "Kind of frozen content currently rendered in this review buffer.")

(defvar-local emacsvox-eat-review--navigation-delivery-key nil
  "Replacement key used to interrupt stale frozen-row announcements.")

(defun emacsvox-eat--kill-review-buffer ()
  "Kill and forget the current EAT terminal's content-bearing review buffer."
  (when (buffer-live-p emacsvox-eat--review-buffer)
    (let ((review emacsvox-eat--review-buffer))
      (setq emacsvox-eat--review-buffer nil)
      (kill-buffer review)))
  (setq emacsvox-eat--review-buffer nil))

(defun emacsvox-eat-review--forget-source ()
  "Clear the source terminal's reference when this review buffer is killed."
  (let ((source emacsvox-eat-review--source-buffer)
        (review (current-buffer)))
    (setq emacsvox-eat-review--source-buffer nil)
    (when (buffer-live-p source)
      (with-current-buffer source
        (when (eq emacsvox-eat--review-buffer review)
          (setq emacsvox-eat--review-buffer nil))))))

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

(defun emacsvox-eat--ensure-review-context (&optional inspect)
  "Check for a reviewable terminal and give inspection priority.
When supplied, call INSPECT before cancelling pending results."
  (unless (emacsvox-eat--terminal-buffer-p)
    (user-error "This is not an EAT terminal buffer"))
  (when emacsvox-eat--secure-input-active-p
    (user-error "Terminal review is unavailable during secure input"))
  (prog1 (when inspect (funcall inspect))
    (emacsvox-eat--interrupt-interaction)))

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
   (t (user-error "This is not an EAT terminal or frozen review buffer"))))

(defun emacsvox-eat-speak-prompt ()
  "Read the most recently identified EAT shell prompt.
This explicit command works regardless of autospeak or prompt preference."
  (interactive)
  (emacsvox-eat--ensure-review-context)
  (if emacsvox-eat--last-prompt
      (emacsvox-eat--submit
       emacsvox-eat--last-prompt
       (emacsvox-eat--facts 'command-prompt 'focus-entered 'command-navigation)
       'navigation)
    (emacsvox-eat--submit-review "No identified terminal prompt is available")))

(defun emacsvox-eat-speak-retained-status ()
  "Speak the latest retained or explicitly frozen terminal status row."
  (interactive)
  (if-let* ((status
             (emacsvox-eat--review-state-value
              'emacsvox-eat--last-status-text
              'emacsvox-eat-review--status))
            (content (emacsvox-eat--bounded-review-output (list status))))
      (emacsvox-eat--submit-review
       (concat "Retained terminal status: " content) 'output-navigation)
    (emacsvox-eat--submit-review
     "No terminal status is retained" 'output-navigation)))

(defun emacsvox-eat-speak-vim-selection ()
  "Read the visible Vim selection in this EAT terminal or frozen review."
  (interactive)
  (let* ((rows (if (derived-mode-p 'emacsvox-eat-review-mode) emacsvox-eat-review--selection
                 (emacsvox-eat--ensure-review-context)
                 (when (and (eq emacsvox-eat-application-profile 'vim) emacsvox-eat--screen-snapshot)
                   (emacsvox-eat--vim-selected-rows emacsvox-eat--screen-snapshot))))
         (text (and rows (emacsvox-eat--bounded-review-output
                          (mapcar #'emacsvox-eat--vim-selection-row-text rows)))))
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

(defun emacsvox-eat--bounded-review-output (rows)
  "Return a bounded explicit-review representation of retained ROWS."
  (let* ((total-lines (length rows))
         (shown-count (min total-lines emacsvox-eat--maximum-review-lines))
         (shown-rows
          (mapcar
           (lambda (row)
             (emacsvox-eat--speech-row
              (emacsvox-eat--sanitize-output-row row)))
           (emacsvox-eat--list-slice rows 0 shown-count)))
         (text (string-join shown-rows "\n"))
         (characters-truncated
          (> (length text) emacsvox-eat--maximum-review-characters)))
    (when characters-truncated
      (setq text
            (concat
             (substring text 0 emacsvox-eat--maximum-review-characters)
             " … review truncated")))
    (when (> total-lines shown-count)
      (setq text
            (concat
             text "\n"
             (format "%d additional retained rows not spoken"
                     (- total-lines shown-count)))))
    (unless (string-empty-p (string-trim text)) text)))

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
         (rows (plist-get screen :rows))
         (layout (plist-get screen :layout))
         (activity (plist-get screen :activity))
         (vim (eq emacsvox-eat-application-profile 'vim))
         (size (plist-get screen :size))
         (pager (and (not vim) (not activity) size
                     (or (plist-get screen :pager) (emacsvox-eat--pager-at-prompt screen))))
         (area (or pager (and size (emacsvox-eat--application-area screen))))
         (uncertain "Active area uncertain. Use row or frozen screen review"))
    (cond
     ((null screen) "No terminal screen snapshot is available")
     ((plist-get screen :mux-control)
      (let ((control (plist-get screen :mux-control)))
        (if-let* ((rows (plist-get control :rows))
                  ((eq (plist-get control :tool) 'screen)))
            (emacsvox-eat--bounded-review-output
             (if (eq (plist-get control :kind) 'help)
                 (cons "After control a" (mapcar #'emacsvox-eat--gnu-screen-binding-row rows))
               rows))
          (plist-get control :text))))
     ((or (null size) (memq (caar layout) '(uncertain multiplexer)) emacsvox-eat--vim-suspended
          (plist-get activity :incomplete) (plist-get screen :activity-exit)) uncertain)
     ((and (not vim) (eq (plist-get activity :kind) 'mixer))
      (emacsvox-eat--bounded-review-output (list (emacsvox-eat--mixer-control-text activity))))
     ((and (not vim) (eq (plist-get activity :kind) 'patch))
      (emacsvox-eat--patch-description activity #'emacsvox-eat--bounded-review-output))
     ((and (not vim) (eq (plist-get activity :kind) 'dialogue))
      (emacsvox-eat--dialogue-result nil activity 'review))
     ((and (not vim) (eq (plist-get activity :kind) 'finder))
      (emacsvox-eat--bounded-review-output
       (delq nil (list (unless (string-empty-p (plist-get activity :field))
                         (concat "Filter " (plist-get activity :field)))
                       (emacsvox-eat--finder-result nil activity 'open)))))
     ((and (not (or vim activity pager (plist-get emacsvox-eat--alternate-submission :pager-action)))
           (emacsvox-eat--review-question screen area)))
     (t
      (let ((body
             (cond
              (vim (emacsvox-eat--vim-review-rows screen))
              ((plist-get emacsvox-eat--alternate-submission :pager-action) nil)
              (pager
               (emacsvox-eat--less-page-rows
                area (emacsvox-eat--pager-document screen area) (emacsvox-eat--pager-prompt screen)))
              (t
               (let ((lines (emacsvox-eat--list-slice rows (plist-get area :top)
                                                  (min (length rows) (plist-get area :bottom)))))
                 (when (or (not (plist-get screen :alternate-screen))
                           (and (or (plist-get area :window) layout)
                                (not (emacsvox-eat--divided-area-p screen area lines))))
                   lines))))))
        (if (null body) uncertain
          (or (emacsvox-eat--bounded-review-output
               (reverse (seq-drop-while #'string-blank-p (reverse body))))
              "Active area is blank")))))))

(defun emacsvox-eat-speak-active-area ()
  "Read the current EAT pane, document, editor window or selected control.
Exclude recognised status bars and previews.  If the bounds are uncertain,
use row or frozen screen review.  In frozen review read the captured area."
  (interactive)
  (let ((text (if (derived-mode-p 'emacsvox-eat-review-mode)
                  emacsvox-eat-review--active-area
                (emacsvox-eat--ensure-review-context #'emacsvox-eat--active-review-text))))
    (emacsvox-eat--submit-review (or text "No active area was captured") 'output-navigation)))

(defun emacsvox-eat--decision-description (reason)
  "Describe a fixed REASON without including terminal text."
  (pcase reason
    ('pager-page "Page selected for speech")
    ('pager-line "New line selected for speech")
    ('scroll "Scroll selected for speech")
    ('page-incomplete "Page incomplete at the deadline")
    ('scroll-unconfirmed "One-line scroll unconfirmed at the deadline")
    ('finder-choice "Current match selected for speech")
    ('staging-question "Staging question selected for speech")
    ('dialogue-control "Dialogue control selected for speech")
    ('mixer-control "Control selected for speech")
    ('editor "Editor feedback selected for speech")
    ('activity-unconfirmed "Change unconfirmed at the deadline")
    ('completion "Completion selected for speech")
    ('editing-window-unconfirmed "Automatic editing needs a recognised window")
    ('alternate-editing-off "Alternate editing is off")
    ('typing "Typing echo selected")
    ('input-movement "Input movement selected for speech")
    ('focus "Focus change selected for speech")
    ('prompt-text "Prompt text selected for speech")
    ('prompt-cue "Ready cue selected")
    ('prompt-silent "Prompt feedback is silent")
    ('deletion "Deletion feedback selected")
    ('question "Question or choice selected for speech")
    ('status "Status selected for speech")
    ('screen-transition "Screen change selected for speech")
    ('tmux-position "tmux position selected for speech")
    ('tmux-question "tmux question selected for speech")
    ('tmux-cancelled "tmux cancellation selected for speech")
    ('tmux-control "tmux control selected for speech")
    ('tmux-request "tmux request sent, result unconfirmed")
    ('tmux-window-notice "tmux window notice selected for speech")
    ('screen-position "GNU Screen position selected for speech")
    ('screen-question "GNU Screen question selected for speech")
    ('screen-cancelled "GNU Screen cancellation selected for speech")
    ('screen-control "GNU Screen control selected for speech")
    ('screen-request "GNU Screen request sent, result unconfirmed")
    ((or 'collected-output 'screen-output) "Output selected for speech")
    ('running-output-throttled "Latest line mode is spacing out updates")
    ('continuity-unproven "Could not separate new output from existing text")
    ('window-changed "Window changed. Previous actions discarded")
    ('reviewing-scrollback "Reviewing scrollback")
    ('interrupted "Pending feedback interrupted")
    ('resumed "Resumed without replaying earlier updates")
    ((or 'burst-ineligible 'automatic-feedback-boundary) "Earlier output held for review")
    (_ "No confirmed result to report")))

(defun emacsvox-eat--explain-view ()
  "Describe the retained profile, layout, activity and speech decision.
Use fixed descriptions and visible window numbers.  Omit titles,
session names and application text."
  (let* ((screen emacsvox-eat--screen-snapshot)
         (vim (eq emacsvox-eat-application-profile 'vim))
         (control (plist-get screen :mux-control))
         (alternate (plist-get screen :alternate-screen))
         (layout (plist-get screen :layout))
         (area (and (plist-get screen :size) (emacsvox-eat--application-area screen)))
         (activity (plist-get screen :activity))
         (pending (plist-get emacsvox-eat--alternate-submission :pager-action))
         (pager (or (plist-get screen :pager) (plist-get pending :area)))
         (direct (or (plist-get pager :direct) (plist-get activity :direct)))
         (locations (or (and (eq (plist-get control :kind) 'blank) (emacsvox-eat--mux-path control))
                        (and area (not direct)
                             (emacsvox-eat--window-locations screen emacsvox-eat--outer-screen))))
         (place
          (cond
           ((null screen) "No retained screen")
           (direct "Direct EAT")
           (locations (mapconcat #'emacsvox-eat--location-description (reverse locations) " inside "))
           (control (if (eq (plist-get control :tool) 'screen) "GNU Screen controls" "tmux controls"))
           ((eq (caar layout) 'multiplexer) "Multiplexer controls")
           ((eq (caar layout) 'uncertain) "Layout uncertain")
           ((eq (or (caar layout) (car (plist-get area :window))) 'tmux) "tmux")
           ((eq (or (caar layout) (car (plist-get area :window))) 'screen) "GNU Screen")
           (alternate "Unidentified alternate screen")
           (t "Main screen")))
         (kind
          (cond
           (control (or (plist-get control :title) (plist-get control :heading)
                        (pcase (plist-get control :kind)
                          ('confirm "Question") ('numbers "Pane numbers") ('clock "Clock")
                          ('blank "Empty region") ('notice "Message")
                          (_ "Control"))))
           (vim (if emacsvox-eat--vim-suspended "Waiting for editor evidence" "Editor"))
           ((eq (plist-get activity :kind) 'finder) "Finder")
           ((eq (plist-get activity :kind) 'patch) "Git staging")
           ((eq (plist-get activity :kind) 'dialogue) "Dialogue")
           ((eq (plist-get activity :kind) 'mixer) "Mixer")
           ((plist-get pager :search) "Pager search")
           (pager "Pager")
           ((plist-get screen :reply-question) "Question")
           ((and area (or (emacsvox-eat--alternate-prompt screen)
                          (emacsvox-eat--shell-editing-row-p screen))) "Shell")
           ((eq emacsvox-eat--last-decision 'question) "Question")
           ((not alternate) "Terminal output")
           (t "Interaction uncertain")))
         (why
          (cond
           (emacsvox-eat--interpretation-paused "Terminal speech is paused")
           ((and (not control) (memq (caar layout) '(uncertain multiplexer)))
            "Active area unavailable")
           ;; Input and requested navigation can speak independently of
           ;; foreground output, verbosity and the alternate output choice.
           ((memq emacsvox-eat--last-decision
                  '(typing input-movement deletion completion focus scroll
                    editing-window-unconfirmed alternate-editing-off))
            (emacsvox-eat--decision-description emacsvox-eat--last-decision))
           ((not emacsvox-eat-autospeak) "Foreground output is off")
           (pending (if (plist-get pending :direction)
                        "Review interrupted a pending scroll" "Review interrupted a pending page"))
           (emacsvox-eat--completion-snapshot "Review interrupted a pending completion")
           ((and emacsvox-eat--activity-action (not (eq (plist-get emacsvox-eat--activity-action :operation) 'launch)))
            "Review interrupted a pending change")
           ;; A failed opening can leave no application identity. Explain
           ;; the expired action before considering the fallback policy.
           ((memq emacsvox-eat--last-decision '(page-incomplete scroll-unconfirmed activity-unconfirmed))
            (emacsvox-eat--decision-description emacsvox-eat--last-decision))
           (control
            (if emacsvox-eat--alternate-screen-output
                (emacsvox-eat--decision-description emacsvox-eat--last-decision)
              "Alternate output is off"))
           ((and alternate (not vim) (not direct)
                 (not (emacsvox-eat--alternate-feedback-p emacsvox-eat--alternate-screen-output area)))
            (if (eq emacsvox-eat--alternate-screen-output 'automatic)
                "Automatic output needs a recognised window" "Alternate output is off"))
           ((and (eq emacsvox-eat-verbosity 'terse) (not vim)
                 (not (memq emacsvox-eat--last-decision
                            '(prompt-cue prompt-text prompt-silent tmux-position tmux-window-notice screen-position))))
            "Terse output")
           ((plist-get activity :incomplete) "Incomplete display held for review")
           (t (emacsvox-eat--decision-description emacsvox-eat--last-decision)))))
    (string-join (list (if vim "Vim profile" "Terminal profile") place kind why) ". ")))

(defun emacsvox-eat-explain-speech ()
  "Explain this EAT profile, active layout, interaction and last decision.
Include recognised window numbers and positions.  Omit window names
and application text.  A result selected for speech can still be
interrupted before playback.  In frozen review use the captured decision."
  (interactive)
  (emacsvox-eat--submit-review
   (if (derived-mode-p 'emacsvox-eat-review-mode)
       (or emacsvox-eat-review--explanation "No terminal decision was captured")
     (emacsvox-eat--ensure-review-context #'emacsvox-eat--explain-view))
   'output-navigation))

(defun emacsvox-eat--row-range-label (start end)
  "Return a human one-based row label for zero-based START through END."
  (if (= start end)
      (format "row %d" (1+ start))
    (format "rows %d through %d" (1+ start) (1+ end))))

(defun emacsvox-eat--layout-coordinates (bounds row column)
  "Describe BOUNDS relative to terminal offsets ROW and COLUMN."
  (pcase-let ((`(,top ,left ,bottom ,right) bounds))
    (concat ", " (emacsvox-eat--row-range-label (+ row top) (+ row bottom -1))
            (if (= (1+ left) right)
                (format ", column %d" (+ column right))
              (format ", columns %d through %d" (+ column left 1) (+ column right))))))

(defun emacsvox-eat--layout-window (location details row column)
  "Describe one LOCATION at ROW and COLUMN with optional coordinate DETAILS."
  (pcase-let* ((`(,id ,window ,focus ,dividers ,title ,regions) location)
               (tmux (eq (car id) 'tmux))
               (single (equal window focus)))
    (concat
     (if tmux "tmux" "GNU Screen")
     (when (and (or tmux single) (emacsvox-eat--identified-window-p id))
       (concat " window " (car (last id)) (when title (concat ", " title))))
     ". "
     (cond
      ((or single (eq dividers 'zoomed))
       (concat (cond ((eq dividers 'zoomed) "Zoomed pane")
                     ((equal id '(screen nil)) "One region, empty")
                     (tmux "One pane") (t "One region"))
               (when details (emacsvox-eat--layout-coordinates window row column)) "."))
      ((not regions) "Region boundaries uncertain.")
      (t
       (concat
        (format "%d %s. " (length regions) (if tmux "panes" "regions"))
        (mapconcat
         (lambda (region)
           (pcase-let ((`(,bounds ,label ,region-id ,name) region))
             (concat (upcase (substring label 0 1)) (substring label 1)
                     (unless tmux
                       (if (cadr region-id)
                           (concat ", window " (cadr region-id) (when name (concat ", " name)))
                         ", empty"))
                     (when (equal bounds focus) ", selected")
                     (when details (emacsvox-eat--layout-coordinates bounds row column))
                     ".")))
         regions " ")))))))

(defun emacsvox-eat--blank-location (screen control)
  "Return the location of a confirmed empty region in SCREEN for CONTROL."
  (pcase-let* ((`(,id ,window ,bounds) (car (plist-get control :origin)))
               (area (list :window id :top (car window) :bottom (nth 2 window)))
               (regions (unless (equal bounds window)
                          (emacsvox-eat--visible-regions screen area id window bounds))))
    (list id window bounds nil nil regions)))

(defun emacsvox-eat--layout-description (screen details)
  "Describe visible windows in retained SCREEN with optional DETAILS.
Only the selected path can expose a nested multiplexer."
  (let* ((size (plist-get screen :size))
         (control (plist-get screen :mux-control))
         (parents (plist-get control :parents))
         (local (and parents (emacsvox-eat--mux-inside screen parents)))
         (direct (or (plist-get (plist-get screen :pager) :direct)
                     (plist-get (plist-get screen :activity) :direct)))
         (view (and size (not direct) (or (not control) local)
                    (emacsvox-eat--active-screen screen (and local t))))
         (locations (and view (emacsvox-eat--window-locations view screen 'layout)))
         (blank (and (eq (plist-get control :kind) 'blank)
                     (or (not parents) local)
                     (emacsvox-eat--blank-location (or local screen) (or (plist-get control :local) control))))
         (covered (when (and control (not blank))
                    (if (eq (plist-get control :tool) 'screen)
                        "GNU Screen controls cover the layout."
                      "tmux controls cover the layout."))))
    (when parents (setq locations (seq-take locations (length parents))))
    (when blank (setq locations (append locations (list blank))))
    (cond
     ((not size) "No terminal screen snapshot is available")
     ((or locations covered)
      (let ((row 0) (column 0))
        (string-join
         (append (mapcar
                  (lambda (location)
                    (prog1 (emacsvox-eat--layout-window location details row column)
                      (cl-incf row (car (nth 2 location)))
                      (cl-incf column (cadr (nth 2 location)))))
                  locations)
                 (when covered (list covered)))
         " Inside, ")))
     (t
      (concat (cond ((not (plist-get screen :alternate-screen)) "EAT main screen")
                    (direct "Direct EAT application")
                    ((eq (caar (plist-get view :layout)) 'multiplexer) "Multiplexer controls")
                    ((plist-get view :layout) "Layout uncertain")
                    (t "Unidentified alternate screen"))
              (when details (emacsvox-eat--layout-coordinates (list 0 0 (cdr size) (car size)) 0 0))
              ".")))))

(defun emacsvox-eat-describe-layout (&optional details)
  "Describe visible tmux panes or GNU Screen regions in EAT.
Identify the selected region, visible window numbers and names, and
tmux zoom.  With prefix argument DETAILS, include one-based terminal
rows and columns.  In frozen review describe the captured screen."
  (interactive "P")
  (let ((screen (if (derived-mode-p 'emacsvox-eat-review-mode)
                    emacsvox-eat-review--snapshot
                  (emacsvox-eat--ensure-review-context)
                  (or emacsvox-eat--outer-screen emacsvox-eat--screen-snapshot))))
    (emacsvox-eat--submit-review
     (emacsvox-eat--bounded-review-output (list (emacsvox-eat--layout-description screen details)))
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
      (let ((text (emacsvox-eat--sanitize-output-row
                   (if (eq emacsvox-eat-application-profile 'vim)
                       (emacsvox-eat--vim-cursor-line snapshot)
                     (nth row rows)))))
        (if (and (eq emacsvox-eat-application-profile 'vim) (string-blank-p text))
            (emacsvox-eat--vim-blank-row (format "Current terminal row %d of %d" (1+ row) (length rows)) t)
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
       (concat (when (plist-get emacsvox-eat--last-screen-diff :page-incomplete)
                 "No complete page was confirmed. ")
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
  "Speak a bounded frozen copy of the latest retained visible EAT screen."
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
    (user-error "This is not a frozen EAT review buffer"))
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
    (user-error "This is not a frozen EAT review buffer"))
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
    (user-error "This is not a frozen EAT review buffer"))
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
    (user-error "This is not a frozen EAT review buffer"))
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
    (user-error "This is not a frozen EAT review buffer"))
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
    (user-error "This is not a frozen EAT review buffer"))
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
    (user-error "This is not a frozen EAT review buffer"))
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
  "Kill the content-bearing frozen EAT review and restore its prior window."
  (interactive)
  (unless (derived-mode-p 'emacsvox-eat-review-mode)
    (user-error "This is not a frozen EAT review buffer"))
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
  "Keymap for immutable EAT screen review buffers.")

(define-derived-mode emacsvox-eat-review-mode special-mode "EAT-Review"
  "Review a frozen concealed-redacted EAT screen without touching its terminal.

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
  "Open a read-only review copied from retained EAT screen state.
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
           (control (plist-get emacsvox-eat--screen-snapshot :mux-control))
           (gnu (eq (plist-get control :tool) 'screen))
           (page-start (when (and gnu (memq (plist-get control :kind) '(help license)))
                         (+ (car (nth 2 (car (plist-get control :origin))))
                            (cl-loop for parent in (plist-get control :parents) sum (car (nth 2 parent))))))
           (snapshot
            (emacsvox-eat-review--copy-data
                 (or emacsvox-eat--outer-screen emacsvox-eat--screen-snapshot)))
           (completion
            (emacsvox-eat-review--copy-data
             emacsvox-eat--last-completion-output))
           (focus (emacsvox-eat--freeze-focus emacsvox-eat--screen-snapshot emacsvox-eat--last-likely-focus))
           (status
            (emacsvox-eat-review--copy-data
             emacsvox-eat--last-status-text))
           (selection (when (and (eq emacsvox-eat-application-profile 'vim) (not emacsvox-eat--vim-suspended))
                        (emacsvox-eat--vim-selected-rows emacsvox-eat--screen-snapshot)))
           (metadata
            (emacsvox-eat-review--copy-data
             emacsvox-eat--last-metadata-change))
           (navigation-delivery-key
            (emacsvox-eat--terminal-delivery-key 'review-navigation))
           (buffer
            (if (buffer-live-p emacsvox-eat--review-buffer)
                emacsvox-eat--review-buffer
              (generate-new-buffer
               (format "*EAT Review: %s*" (buffer-name source))))))
      (setq emacsvox-eat--review-buffer buffer)
      (with-current-buffer buffer
        (emacsvox-eat-review-mode)
        (setq-local emacsvox-eat-review--source-buffer source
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
         (or page-start (plist-get snapshot :cursor-row) 0)))
      ;; Splitting the EAT window resizes the terminal.  Screen can
      ;; dismiss its help or chooser as soon as that happens.
      (if gnu (pop-to-buffer-same-window buffer) (pop-to-buffer buffer))
      (emacsvox-eat--submit
       (concat
        "Frozen screen review opened. "
        (or (emacsvox-eat-review--current-line-description)
            "The frozen review contains no rows"))
       (emacsvox-eat--facts 'command-interaction 'operation-started)
       'state-change 'open-object 'urgent)
      buffer)))

(defun emacsvox-eat-select-application-profile ()
  "Choose Automatic, Terminal or Vim speech for this EAT buffer.
Automatic follows the active pane.  Vim reads visible modes, motion,
edits and command results in local or remote Vim sessions.  A manual
choice lasts until you leave the pane or application.  Browse with
the arrows and press Return to apply."
  (interactive)
  (let ((terminal (emacsvox-eat--control-buffer)))
    (require 'emacsvox-settings-integrations)
    (emacsvox-settings-integrations--eat-choose 'profile (list :source terminal))))

(define-prefix-command 'emacsvox-eat-review-map)
(define-key emacsvox-eat-review-map (kbd "a") #'emacsvox-eat-select-application-profile)
(define-key emacsvox-eat-review-map (kbd "b") #'emacsvox-eat-speak-active-area)
(define-key emacsvox-eat-review-map (kbd "e") #'emacsvox-eat-explain-speech)
(define-key emacsvox-eat-review-map (kbd "w") #'emacsvox-eat-describe-layout)
(define-key emacsvox-eat-review-map (kbd "z") #'emacsvox-eat-toggle-interpretation-pause)
(define-key emacsvox-eat-review-map (kbd "x") #'emacsvox-eat-speak-vim-selection)
(define-key emacsvox-eat-review-map (kbd "l")
            #'emacsvox-eat-speak-current-row)
(define-key emacsvox-eat-review-map (kbd "d")
            #'emacsvox-eat-speak-last-change)
(define-key emacsvox-eat-review-map (kbd "h")
            #'emacsvox-eat-speak-likely-focus)
(define-key emacsvox-eat-review-map (kbd "c")
            #'emacsvox-eat-speak-completion-output)
(define-key emacsvox-eat-review-map (kbd "s")
            #'emacsvox-eat-speak-visible-screen)
(define-key emacsvox-eat-review-map (kbd "r")
            #'emacsvox-eat-review-screen)
(define-key emacsvox-eat-review-map (kbd "t")
            #'emacsvox-eat-speak-retained-status)
(define-key emacsvox-eat-review-map (kbd "i")
            #'emacsvox-eat-speak-retained-metadata)
(define-key emacsvox-eat-review-map (kbd "v")
            #'emacsvox-eat-cycle-verbosity)
(define-key emacsvox-eat-review-map (kbd "p")
            #'emacsvox-eat-speak-prompt)
(define-key emacsvox-eat-review-map (kbd "m")
            #'emacsvox-eat-toggle-background-monitoring)
(define-key emacsvox-keymap (kbd "q") 'emacsvox-eat-review-map)
(provide 'emacsvox-eat-review)

;;; emacsvox-eat-review.el ends here

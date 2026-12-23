;;; emacsvox-terminal-explanation.el --- Explain a terminal speech decision  -*- lexical-binding: t; -*-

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

;; Describe the evidence and the speech decision stored in a view.
;; A frozen review can use the same explanation as the live buffer.

;;; Code:

(require 'emacsvox-terminal-interaction)
(require 'emacsvox-terminal-settings)
(require 'emacsvox-terminal-reasons)
(require 'emacsvox-terminal-layout-review)

(defun emacsvox-terminal--explain-interruption (detail reason)
  "Explain what happened to the pending work in DETAIL alongside REASON."
  (let ((cause (car detail)))
    (if (eq cause 'question)
        (concat (emacsvox-terminal--decision-description reason) ". Pending progress cancelled")
      (concat
       (when (and (eq cause 'pane) (not (eq reason 'window-changed)))
         (concat (emacsvox-terminal--decision-description reason) ". "))
       (when (eq (cdr detail) 'completion) "Tab went to the program. ")
       (pcase-exhaustive cause
         ('stop "Stop") ('review "Review") ('status "Status review") ('resize "Resize")
         ('origin "A change of speech destination") ('focus "Focus loss")
         ('pane "The switch"))
       " cancelled "
       (pcase (cdr detail)
         ('progress "pending progress")
         ('report "a pending report")
         ('output "pending output")
         ('page "a pending page")
         ('scroll "a pending scroll")
         ('application "pending application feedback")
         ('completion "a pending completion")
         ('navigation "pending movement feedback")
         ('deletion "pending deletion feedback")
         ('window "a pending position announcement")
         ('entry "a pending screen announcement")
         ('editor "pending editor feedback")
         ('prompt "a pending prompt")
         ((or 'launch 'reply) "a pending command response")
         (_ "pending input feedback"))))))

(defun emacsvox-terminal--recorded-redraw (events)
  "Time the first redraw in EVENTS relative to input delivery."
  (let ((sending nil))
    (catch 'redraw
      (dolist (event events)
        (pcase (cadr event)
          ('sending (setq sending t))
          ('sent (setq sending nil))
          ('redraw
           (throw 'redraw
                  (concat
                   (pcase (nth 2 event)
                     ('gap "Incomplete redraw")
                     ('obscured "Window obscured")
                     ('inactive "Inactive pane refreshed")
                     (_ "Redraw"))
                   (if sending " during delivery" (format " at %d milliseconds" (car event))))))))
      "No redraw recorded")))

(defun emacsvox-terminal--recorded-result (events)
  "Explain a decision in EVENTS using only the fixed reason catalogue."
  (let (decision quiet first last (requests 0) waiting owner claim)
    (dolist (event events)
      (pcase (cadr event)
        ('owner (setq owner (nth 2 event)))
        ('probes (setq claim (nth 3 event)))
        ('submission
         (setq first (or first (car event)) last (car event)
               requests (1+ requests)))
        ('decision
         (cond
          ((eq (nth 2 event) 'waiting) (setq waiting t))
          ;; A later routine refresh must not hide the actual result.
          ((eq (nth 3 event) 'no-ordinary-output) (setq quiet (nth 3 event)))
          ((nth 3 event) (setq decision event))))))
    (let ((reason (and decision (emacsvox-terminal--decision-description (nth 3 decision) t))))
      (cond
       ((nth 4 decision) (emacsvox-terminal--explain-interruption (nth 4 decision) (nth 3 decision)))
       (first
        (concat (when reason (concat reason ". "))
                (if (= requests 1)
                    (format "Speech requested at %d milliseconds" first)
                  (format "%d speech requests, first at %d milliseconds, last at %d milliseconds"
                          requests first last))))
       ((eq (nth 3 decision) 'movement-unconfirmed) reason)
       (reason (format "%s at %d milliseconds" reason (car decision)))
       (waiting "Waiting for a result")
       (quiet (emacsvox-terminal--decision-description quiet))
       ((eq claim 'reader) "Application handled the update without a recorded speech decision")
       ((eq claim 'question) "Question kept for review")
       ((eq claim 'focus) "Focus change kept for review")
       ((eq claim 'transition) "Screen change kept for review")
       ((eq owner 'profile) "Editor handled the update without a recorded speech decision")
       ((eq owner 'position) "Window change without a confirmed result")
       (t "No speech decision recorded")))))

(defun emacsvox-terminal--explain-replay (events)
  "Identify the first priority rule in EVENTS that now gives a different answer."
  (let (matched)
    (catch 'difference
      (dolist (event events)
        (pcase (emacsvox-terminal--replay-check (cdr event))
          ('match (setq matched t))
          ('mismatch
           (throw 'difference
                  (format "Replay differed on %s at %d milliseconds"
                          (pcase-exhaustive (cadr event)
                            ('owner "who handled the redraw")
                            ('output "output selection")
                            ('reply "shell reply priority")
                            ('probes "the order of screen checks"))
                          (car event))))))
      (if matched "Replay matched" "No priority decision to replay"))))

(defun emacsvox-terminal--explain-recording (recording)
  "Replay recorded priorities and report the result of RECORDING once."
  (let* ((events (plist-get recording :events))
         (kinds (mapcar #'cadr events)))
    (cond
     ((null events) "Recording cancelled. No terminal input recorded")
     ((memq 'prefix kinds) "Multiplexer prefix recognised. No following command recorded")
     ((memq 'failed kinds) "Terminal input failed during delivery")
     (t
      (string-join
       (delq nil
             (list (when (memq 'command kinds) "Multiplexer command")
                   (when (memq 'paused kinds) "Terminal speech paused")
                   (emacsvox-terminal--recorded-redraw events)
                   (emacsvox-terminal--recorded-result events)
                   (emacsvox-terminal--explain-replay events)
                   (when (eq (plist-get recording :phase) 'full) "Recording limit reached")))
       ". ")))))

(defun emacsvox-terminal--explain-view ()
  "Explain why reading stopped or describe the latest speech decision."
  (pcase (or (and (emacsvox-terminal--protected-row-p) 'protected-input)
             (emacsvox-terminal--observation-hold)
             (plist-get (emacsvox-terminal--retained-view) :review-only)
             (and (not (emacsvox-terminal--retained-display))
                  (emacsvox-terminal--attached-p)
                  (if emacsvox-terminal--screen-snapshot 'no-screen
                    (or (emacsvox-terminal--decision-reason) 'no-screen))))
    ('protected-input "Waiting for protected input to finish")
    ('no-screen "No terminal screen snapshot is available")
    ('display-unavailable "Display unavailable. Review uses the last complete screen")
    ('pending-redraw
     (if (emacsvox-terminal--retained-display)
         "Waiting for redraw. Review uses the last complete screen"
       "Waiting for the first complete screen"))
    ('screen-unknown "Screen type unknown. Automatic reading suspended")
    ('cursor-unknown "Cursor visibility unknown. Automatic reading suspended")
    ('protection-unknown "Input protection unknown. Automatic reading suspended")
    ('redraw-unknown "Redraw completion unknown. Automatic reading suspended")
    (_ (emacsvox-terminal--explain-interaction (emacsvox-terminal--decision-reason)))))

(defun emacsvox-terminal--explain-line-result (result)
  "Describe a local RESULT without quoting the editable line."
  (pcase result
    ('deleted-character "Control-D deleted a character")
    ('deleted-text "Control-D deleted several characters")
    ('history "History input selected for speech")
    ('empty-history "History input was empty")
    ('corfu "Tab opened Corfu")
    ('completion "Tab opened the completion list")
    ('completed "Tab completed the input")
    ('unchanged "Tab left the input unchanged")
    ('no-match "Tab found no match")
    ('miss-indent "No match. Tab ran indentation")
    ('indent "Tab ran indentation")
    ('retry "Output moved the input again. Press Tab to retry")
    ('failed "Tab completion failed")))

(defun emacsvox-terminal--explain-interaction (reason)
  "Describe the retained profile, layout, activity and speech REASON.
Use fixed descriptions and visible window numbers.  Omit titles,
session names and application text."
  (let* ((screen emacsvox-terminal--screen-snapshot)
         (profile (emacsvox-terminal--profile-reader))
         (control (plist-get screen :mux-control))
         (alternate (plist-get screen :alternate-screen))
         (layout (plist-get screen :layout))
         (area (and (plist-get screen :size) (emacsvox-terminal--application-area screen)))
         (activity (emacsvox-terminal--current-activity screen))
         (interruption (emacsvox-terminal--decision-interruption))
         (line-result (emacsvox-terminal--explain-line-result (emacsvox-terminal--line-result)))
         (direct (plist-get activity :direct))
         (locations (or (and (eq (plist-get control :kind) 'blank) (emacsvox-terminal--mux-path control))
                        (and area (not direct)
                             (emacsvox-terminal--window-locations screen emacsvox-terminal--outer-screen))))
         (place
          (cond
           ((null screen) "No retained screen")
           (direct (concat "Direct " (emacsvox-terminal--name)))
           (locations (mapconcat #'emacsvox-terminal--location-description (reverse locations) " inside "))
           (control (concat (emacsvox-terminal--mux-name (plist-get control :tool)) " controls"))
           ((eq (caar layout) 'multiplexer) "Multiplexer controls")
           ((eq (caar layout) 'uncertain) "Layout uncertain")
           ((emacsvox-terminal--mux-name (or (caar layout) (car (plist-get area :window)))))
           (alternate "Unidentified alternate screen")
           (t "Main screen")))
         (kind
          (cond
           (line-result "Line mode")
           (control (emacsvox-terminal--mux-control-label control))
           (profile (if emacsvox-terminal--profile-suspended "Waiting for editor evidence" (plist-get profile :label)))
           ((emacsvox-terminal--activity-label activity))
           ((plist-get screen :reply-question) "Question")
           ((plist-get (plist-get screen :reader-field) :label))
           ((and area (or (emacsvox-terminal--alternate-prompt screen)
                          (emacsvox-terminal--shell-editing-row-p screen))) "Shell")
           ((eq reason 'question) "Question")
           ((not alternate) "Terminal output")
           (t "Interaction uncertain")))
         (why
          (cond
           (line-result)
           (emacsvox-terminal--interpretation-paused "Terminal speech is paused")
           ((and (not control) (emacsvox-terminal--unresolved-view-p screen))
            "Active area unavailable")
           ;; Input and requested navigation can speak independently of
           ;; foreground output, verbosity and the alternate output choice.
           ((emacsvox-terminal--program-tab-description reason))
           ((memq reason
                  '(typing input-movement deletion focus scroll
                    program-progress program-wait program-result))
            (emacsvox-terminal--decision-description reason))
           (interruption (emacsvox-terminal--explain-interruption interruption reason))
           ((not emacsvox-terminal-autospeak) (emacsvox-terminal--decision-description 'autospeak-off))
           ;; A failed opening can leave no application identity. Explain
           ;; the expired action before considering the fallback policy.
           ((emacsvox-terminal--expired-reason-p reason)
            (emacsvox-terminal--decision-description reason))
           (control
            (if emacsvox-terminal--alternate-screen-output
                (emacsvox-terminal--decision-description reason)
              (emacsvox-terminal--decision-description 'alternate-output-off)))
           ((and alternate (not profile) (not direct)
                 (not (emacsvox-terminal--alternate-feedback-p emacsvox-terminal--alternate-screen-output area)))
            (if (eq emacsvox-terminal--alternate-screen-output 'automatic)
                "Automatic output needs a recognised window"
              (emacsvox-terminal--decision-description 'alternate-output-off)))
           ((and (eq emacsvox-terminal-verbosity 'terse) (not profile)
                 (not (memq reason '(prompt-cue prompt-text prompt-silent)))
                 (not (emacsvox-terminal--mux-position-p reason 'include-notices)))
            (emacsvox-terminal--decision-description 'terse))
           ((plist-get activity :incomplete) "Incomplete display held for review")
           (t (emacsvox-terminal--decision-description reason)))))
    (string-join (list (concat (or (plist-get profile :name) "Terminal") " profile")
                       place kind why)
                 ". ")))

(provide 'emacsvox-terminal-explanation)
;;; emacsvox-terminal-explanation.el ends here

;;; emacsvox-terminal-explanation.el --- Explain a terminal speech decision  -*- lexical-binding: t; -*-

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

;; Describe the evidence and the speech decision stored in a view.
;; A frozen review can use the same explanation as the live buffer.

;;; Code:

(require 'emacsvox-terminal-scheduler)
(require 'emacsvox-terminal-settings)

(defun emacsvox-terminal--decision-description (reason)
  "Describe a fixed REASON without including terminal text."
  (pcase reason
    ((app emacsvox-terminal--reader-explanation (and explanation (pred stringp))) explanation)
    ('scroll "Scroll selected for speech")
    ('editor "Editor feedback selected for speech")
    ('activity-unconfirmed "Change unconfirmed at the deadline")
    ('completion "Completion selected for speech")
    ('completion-pending "Waiting for completion to finish")
    ('completion-unconfirmed "Completion unconfirmed at the deadline")
    ('autospeak-off "Foreground output is off")
    ('terse "Terse output")
    ('editing-window-unconfirmed "Automatic editing needs a recognised window")
    ('alternate-editing-off "Alternate editing is off")
    ('alternate-output-off "Alternate output is off")
    ('typing "Typing echo selected")
    ('input-movement "Input movement selected for speech")
    ('movement-unconfirmed "Movement unconfirmed at the deadline")
    ('focus "Focus change selected for speech")
    ('prompt-text "Prompt text selected for speech")
    ('prompt-cue "Ready cue selected")
    ('prompt-silent "Prompt feedback is silent")
    ('deletion "Deletion feedback selected")
    ('question "Question or choice selected for speech")
    ('status "Status selected for speech")
    ('program-progress "The program reported progress")
    ('program-wait "The program needs attention")
    ('program-result "The program reported its result")
    ('screen-transition "Screen change selected for speech")
    ((app emacsvox-terminal--mux-explanation (and explanation (pred stringp))) explanation)
    ((or 'collected-output 'screen-output) "Output selected for speech")
    ('running-output-throttled "Latest line mode is spacing out updates")
    ('continuity-unproven "Could not separate new output from existing text")
    ('window-changed "Window changed. Previous actions discarded")
    ('layout-obscured "Previous window no longer identifiable")
    ('reviewing-scrollback "Reviewing scrollback")
    ('interrupted "Pending feedback interrupted")
    ('resumed "Resumed without replaying earlier updates")
    ((or 'burst-ineligible 'automatic-feedback-boundary) "Earlier output held for review")
    (_ "No confirmed result to report")))

(defun emacsvox-terminal--explain-interruption (detail reason)
  "Explain what happened to the pending work in DETAIL alongside REASON."
  (let ((cause (car detail)))
    (if (eq cause 'question)
        (concat (emacsvox-terminal--decision-description reason) ". Pending progress cancelled")
      (concat
       (when (and (eq cause 'pane) (not (eq reason 'window-changed)))
         (concat (emacsvox-terminal--decision-description reason) ". "))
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
         ((or 'launch 'reply) "a pending command response")
         (_ "pending input feedback"))))))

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
           (emacsvox-terminal--interpretation-paused "Terminal speech is paused")
           ((and (not control) (emacsvox-terminal--unresolved-view-p screen))
            "Active area unavailable")
           ;; Input and requested navigation can speak independently of
           ;; foreground output, verbosity and the alternate output choice.
           ((memq reason
                  '(typing input-movement deletion completion focus scroll
                    program-progress program-wait program-result
                    editing-window-unconfirmed alternate-editing-off))
            (emacsvox-terminal--decision-description reason))
           (interruption (emacsvox-terminal--explain-interruption interruption reason))
           ((not emacsvox-eat-autospeak) (emacsvox-terminal--decision-description 'autospeak-off))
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
           ((and (eq emacsvox-eat-verbosity 'terse) (not profile)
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

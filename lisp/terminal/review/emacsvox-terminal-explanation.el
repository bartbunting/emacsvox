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

(defun emacsvox-eat--decision-description (reason)
  "Describe a fixed REASON without including terminal text."
  (pcase reason
    ((app emacsvox-eat--reader-explanation (and explanation (pred stringp))) explanation)
    ('scroll "Scroll selected for speech")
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
    ('program-progress "The program reported progress")
    ('program-wait "The program needs attention")
    ('program-result "The program reported its result")
    ('screen-transition "Screen change selected for speech")
    ((app emacsvox-eat--mux-explanation (and explanation (pred stringp))) explanation)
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
         (profile (emacsvox-eat--profile-reader))
         (control (plist-get screen :mux-control))
         (alternate (plist-get screen :alternate-screen))
         (layout (plist-get screen :layout))
         (area (and (plist-get screen :size) (emacsvox-eat--application-area screen)))
         (activity (emacsvox-eat--current-activity screen))
         (pending (plist-get emacsvox-eat--activity-action :interruption))
         (direct (plist-get activity :direct))
         (locations (or (and (eq (plist-get control :kind) 'blank) (emacsvox-eat--mux-path control))
                        (and area (not direct)
                             (emacsvox-eat--window-locations screen emacsvox-eat--outer-screen))))
         (place
          (cond
           ((null screen) "No retained screen")
           (direct (concat "Direct " (emacsvox-terminal--name)))
           (locations (mapconcat #'emacsvox-eat--location-description (reverse locations) " inside "))
           (control (concat (emacsvox-eat--mux-name (plist-get control :tool)) " controls"))
           ((eq (caar layout) 'multiplexer) "Multiplexer controls")
           ((eq (caar layout) 'uncertain) "Layout uncertain")
           ((emacsvox-eat--mux-name (or (caar layout) (car (plist-get area :window)))))
           (alternate "Unidentified alternate screen")
           (t "Main screen")))
         (kind
          (cond
           (control (emacsvox-eat--mux-control-label control))
           (profile (if emacsvox-eat--profile-suspended "Waiting for editor evidence" (plist-get profile :label)))
           ((emacsvox-eat--activity-label activity))
           ((plist-get screen :reply-question) "Question")
           ((plist-get (plist-get screen :reader-field) :label))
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
                    program-progress program-wait program-result
                    editing-window-unconfirmed alternate-editing-off))
            (emacsvox-eat--decision-description emacsvox-eat--last-decision))
           ((not emacsvox-eat-autospeak) "Foreground output is off")
           (pending)
           (emacsvox-eat--completion-snapshot "Review interrupted a pending completion")
           ((and emacsvox-eat--activity-action (not (eq (plist-get emacsvox-eat--activity-action :operation) 'launch)))
            "Review interrupted a pending change")
           ;; A failed opening can leave no application identity. Explain
           ;; the expired action before considering the fallback policy.
           ((emacsvox-eat--expired-reason-p emacsvox-eat--last-decision)
            (emacsvox-eat--decision-description emacsvox-eat--last-decision))
           (control
            (if emacsvox-eat--alternate-screen-output
                (emacsvox-eat--decision-description emacsvox-eat--last-decision)
              "Alternate output is off"))
           ((and alternate (not profile) (not direct)
                 (not (emacsvox-eat--alternate-feedback-p emacsvox-eat--alternate-screen-output area)))
            (if (eq emacsvox-eat--alternate-screen-output 'automatic)
                "Automatic output needs a recognised window" "Alternate output is off"))
           ((and (eq emacsvox-eat-verbosity 'terse) (not profile)
                 (not (memq emacsvox-eat--last-decision '(prompt-cue prompt-text prompt-silent)))
                 (not (emacsvox-eat--mux-position-p emacsvox-eat--last-decision 'include-notices)))
            "Terse output")
           ((plist-get activity :incomplete) "Incomplete display held for review")
           (t (emacsvox-eat--decision-description emacsvox-eat--last-decision)))))
    (string-join (list (concat (or (plist-get profile :name) "Terminal") " profile")
                       place kind why)
                 ". ")))

(provide 'emacsvox-terminal-explanation)
;;; emacsvox-terminal-explanation.el ends here

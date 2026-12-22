;;; emacsvox-terminal-priority.el --- Choose which terminal response takes priority  -*- lexical-binding: t; -*-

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

;; A change of pane, an editor and the ordinary terminal compete for
;; the same redraw.  Once the terminal owns it, stop at the first
;; confirmed response.  Checking an edit may consume pending input.
;; These rules take their evidence from the caller.  They do not read
;; the current buffer, consult a clock or submit speech.

;;; Code:

(defun emacsvox-terminal--update-owner (burst live profile)
  "Select the owner of BURST at the LIVE cursor or in scrollback.
PROFILE is nil, active or resuming.  A move takes precedence over
an editor.  A transition can expose ordinary output while the
editor remains selected.  An editor in scrollback still has to
discard any pending motion."
  (let ((transition (plist-get burst :transitions)))
    (cond
     ((and live (plist-get burst :window-origin)
           (not (plist-get burst :exiting)) (not transition)) 'position)
     ((and profile (or (plist-get burst :profile-origin) (not transition)
                       (not (plist-get (plist-get burst :snapshot) :alternate-screen))
                       (eq profile 'resuming))) 'profile)
     (live 'terminal)
     (t 'review))))

(defconst emacsvox-terminal--screen-priority
  '(transition reader deletion completion question focus scroll movement pending)
  "Order in which a live screen can claim a redraw before ordinary output.
An application can own the display while waiting for a result.  A pending
completion still yields to actual navigation or a question.")

(defun emacsvox-terminal--first-screen-response (probe)
  "Ask PROBE about each candidate in priority order until it claims the change.
A silent response is a claim.  Only nil permits another check."
  (catch 'claimed
    (dolist (candidate emacsvox-terminal--screen-priority)
      (let ((response (funcall probe candidate)))
        (when response (throw 'claimed response))))))

(defun emacsvox-terminal--feedback-policy (enabled eligible detail)
  "Return DETAIL or the reason to retain automatic feedback.
Automatic speech must be ENABLED now and the entire burst must have
been ELIGIBLE.  A later move back to the prompt cannot restore it."
  (cond ((not enabled) 'autospeak-off)
        ((not eligible) 'burst-ineligible)
        (t detail)))

(defun emacsvox-terminal--automatic-feedback-p (policy)
  "Whether POLICY permits automatic feedback, including questions."
  (not (memq policy '(autospeak-off burst-ineligible))))

(defun emacsvox-terminal--routine-feedback-p (policy)
  "Whether POLICY also permits routine output and status changes."
  (and (emacsvox-terminal--automatic-feedback-p policy) (not (eq policy 'terse))))

(defun emacsvox-terminal--ordinary-owner (diff output status meter policy)
  "Decide how to read DIFF with completed OUTPUT, STATUS and a progress METER.
POLICY is the detail level or the reason automatic speech is unavailable.
A meter can share a redraw with complete lines.  Once output has been
observed, a second pass over the grid would risk repeating it."
  (cond
   ((not (emacsvox-terminal--routine-feedback-p policy)) policy)
   ((and status (not meter) (or (not output) (plist-get diff :unfinished-output-only))) 'status)
   (output 'command)
   ((not (plist-get diff :output-observed)) 'screen)
   (t 'no-ordinary-output)))

(defun emacsvox-terminal--reply-priority (result)
  "Choose how an application RESULT can share the redraw with a shell reply.
An explicit handoff needs both.  A completed application result owns
the screen.  A shell reply can supersede a reader that is still waiting."
  (cond
   ((plist-get result :with-reply) 'both)
   ((eq (plist-get result :outcome) 'results) 'reader)
   (t 'prefer-reply)))

(defun emacsvox-terminal--remaining-prompt (prompt result)
  "Keep PROMPT for delivery after RESULT unless a reader already returns it."
  (when prompt
    (catch 'duplicate
      (dolist (item (plist-get result :results))
        (when (and (eq (car item) 'prompt) (equal (nth 2 item) prompt))
          (throw 'duplicate nil)))
      prompt)))

(provide 'emacsvox-terminal-priority)
;;; emacsvox-terminal-priority.el ends here

;;; emacsvox-terminal-reasons.el --- Explain fixed terminal speech decisions  -*- lexical-binding: t; -*-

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

;; Look up a fixed reason without loading the application readers.
;; An unknown reason has no recordable description.  Never use the
;; original symbol name as a substitute for a missing description.

;;; Code:

(require 'emacsvox-terminal-catalogue)
(require 'emacsvox-terminal-multiplexers)

(defun emacsvox-terminal--program-tab-description (reason)
  "Describe a Tab sent to the running program using only REASON."
  (when-let* ((result
               (pcase reason
                 ('completion "Inline completion selected for speech")
                 ('completion-list "Completion list selected for speech")
                 ('completion-repeat "Same list, only the count selected for speech")
                 ('completion-pending "Waiting for completion to finish")
                 ('completion-unconfirmed "Completion unconfirmed at the deadline")
                 ('editing-window-unconfirmed "Automatic editing needs a recognised window")
                 ('alternate-editing-off "Alternate editing is off"))))
    (concat "Tab went to the program. " result)))

(defun emacsvox-terminal--decision-description (reason &optional known-only)
  "Describe a fixed REASON without including terminal text.
With KNOWN-ONLY, return nil for an unregistered reason."
  (pcase reason
    ((app emacsvox-terminal--reader-explanation (and explanation (pred stringp))) explanation)
    ('scroll "Scroll selected for speech")
    ('editor "Editor feedback selected for speech")
    ('activity-unconfirmed "Change unconfirmed at the deadline")
    ((app emacsvox-terminal--program-tab-description (and explanation (pred stringp))) explanation)
    ('autospeak-off "Foreground output is off")
    ('terse "Terse output")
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
    ('region-output "Reading the selected region")
    ('region-filtered "No text to read in the monitored region")
    ('no-ordinary-output "No completed output to read")
    ('running-output-throttled "Latest line mode is spacing out updates")
    ('continuity-unproven "Could not separate new output from existing text")
    ('window-changed "Window changed. Previous actions discarded")
    ('layout-obscured "Previous window no longer identifiable")
    ('reviewing-scrollback "Reviewing scrollback")
    ('interrupted "Pending feedback interrupted")
    ('resumed "Resumed without replaying earlier updates")
    ((or 'burst-ineligible 'automatic-feedback-boundary) "Earlier output held for review")
    (_ (unless known-only "No confirmed result to report"))))

(provide 'emacsvox-terminal-reasons)
;;; emacsvox-terminal-reasons.el ends here

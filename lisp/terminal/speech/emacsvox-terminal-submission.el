;;; emacsvox-terminal-submission.el --- Terminal speech submissions  -*- lexical-binding: t; -*-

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

;; Build the shared facts and delivery options for terminal speech.
;; Record a submission without retaining the text of the utterance.

;;; Code:

(require 'emacsvox-preamble)
(require 'emacsvox-terminal-recording)

(defun emacsvox-terminal--interrupt-for-submit ()
  "Stop main speech before a foreground terminal submits input.
Keep ordered output together until the next submission takes its place."
  (when (and (emacsvox-terminal--live-p) (emacsvox-terminal--active-foreground-p))
    (tts-stop)))

(defun emacsvox-terminal--discard-queued-output ()
  "Cancel this terminal's replaceable output on its original workers."
  (dolist (owner (list tts-speaker-process tts-notify-process))
    (when owner
      (dolist (kind '(status metadata running-output))
        (emacsvox-aural-cancel-pending-deliveries
         owner (emacsvox-terminal--delivery-key kind))))))

(defun emacsvox-terminal--facts (role event &optional operation properties)
  "Return terminal command-interaction facts for ROLE and EVENT.
OPERATION and additional PROPERTIES are optional."
  (append
   (list :role role
         :command-interaction-kind 'shell
         :events (list event))
   (when operation (list :command-operation operation))
   properties))

(defun emacsvox-terminal--submit
    (content facts occasion &optional icon delivery-policy replacement-key)
  "Submit terminal CONTENT with semantic and delivery metadata.
FACTS, OCCASION, and compatibility ICON describe presentation.  Optional
DELIVERY-POLICY and REPLACEMENT-KEY control whole-transaction delivery."
  ;; A local history command can run while the previous reply is still timed.
  (when (and emacsvox-terminal--recording (not (eq occasion 'inspection))
             (not (eq (plist-get facts :command-operation) 'history-navigation)))
    (emacsvox-terminal--record-event 'submission))
  (apply
   #'emacsvox-aural-submit content
   (append
    (list :facts facts :module 'terminal :occasion occasion)
    (when delivery-policy (list :delivery-policy delivery-policy))
    (when replacement-key (list :replacement-key replacement-key))
    (list
     :compatibility-actions
     (when icon
       (list (emacsvox-aural-compatibility-icon icon)))))))

(provide 'emacsvox-terminal-submission)
;;; emacsvox-terminal-submission.el ends here

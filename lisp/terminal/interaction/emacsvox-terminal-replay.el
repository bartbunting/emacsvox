;;; emacsvox-terminal-replay.el --- Replay terminal priorities without application text  -*- lexical-binding: t; -*-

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

;; Keep only evidence that a priority rule can use again.  Values from
;; a display or reader result can include arbitrary text even in slots
;; usually used as flags.  Convert each flag to t or nil and accept only
;; known categories.  Replay never consults a terminal or sends a key.

;;; Code:

(require 'seq)
(require 'emacsvox-terminal-priority)
(require 'emacsvox-terminal-reasons)

(defun emacsvox-terminal--decision-event (kind &rest facts)
  "Make a detached event of KIND from the approved parts of FACTS.
A priority check holds its original answer followed by the minimum
arguments needed to run the same rule again."
  (pcase kind
    ('owner
     (pcase-let ((`(,answer ,burst ,live ,profile) facts))
       (list kind (and (memq answer '(position profile terminal review)) answer)
             (list :transitions (and (plist-get burst :transitions) t)
                   :window-origin (and (plist-get burst :window-origin) t)
                   :exiting (and (plist-get burst :exiting) t)
                   :profile-origin (and (plist-get burst :profile-origin) t)
                   :snapshot (and (plist-get (plist-get burst :snapshot) :alternate-screen)
                                  '(:alternate-screen t)))
             (and live t) (and (memq profile '(active resuming)) profile))))
    ('output
     (pcase-let ((`(,answer ,diff ,output ,status ,meter ,policy) facts))
       (list kind (and (memq answer '(status command screen no-ordinary-output
                                             autospeak-off burst-ineligible terse)) answer)
             (list :unfinished-output-only (and (plist-get diff :unfinished-output-only) t)
                   :output-observed (and (plist-get diff :output-observed) t))
             (and output t) (and status t) (and meter t)
             (and (memq policy '(autospeak-off burst-ineligible terse)) policy))))
    ('reply
     (let ((answer (car facts)) (result (cadr facts)))
       (list kind (and (memq answer '(both reader prefer-reply)) answer)
             (list :with-reply (and (plist-get result :with-reply) t)
                   :outcome (and (eq (plist-get result :outcome) 'results) 'results)))))
    ('probes
     (let ((tried (car facts)) (claim (cadr facts)))
       (list kind (seq-filter (lambda (probe) (memq probe emacsvox-terminal--screen-priority)) tried)
             (and (memq claim emacsvox-terminal--screen-priority) claim))))
    ('decision
     (let ((action (car facts)) (reason (cadr facts)) (detail (nth 2 facts)))
       (list kind (and (memq action '(presentation-selected discarded waiting retained)) action)
             (and (symbolp reason) (emacsvox-terminal--decision-description reason t) reason)
             (when (and (eq reason 'interrupted)
                        (memq (car-safe detail) '(stop review status resize origin focus pane question)))
               (cons (car detail)
                     (and (memq (cdr detail) '(progress report output page scroll application
                                                       completion navigation deletion window entry
                                                       editor launch reply prompt))
                          (cdr detail)))))))
    ('redraw
     (let ((change (car facts)))
       (list kind (and (memq change '(enter leave inactive obscured gap)) change))))
    ((or 'input 'sending 'sent 'prefix 'command 'failed 'submission 'paused)
     (list kind))))

(defun emacsvox-terminal--replay-check (event)
  "Compare a priority EVENT to the current rules without repeating its effects.
Return match, mismatch or nil for an observation without a rule.
Only the probes tried before the first claim are known.  A different
order could involve an untested reader and cannot be confirmed."
  (let ((kind (car event)) (expected (cadr event)) (args (cddr event)))
    (when (memq kind '(owner output reply probes))
      (if (equal
           expected
           (pcase kind
             ('owner (apply #'emacsvox-terminal--update-owner args))
             ('output (apply #'emacsvox-terminal--ordinary-owner args))
             ('reply (apply #'emacsvox-terminal--reply-priority args))
             ('probes
              (let (tried)
                (emacsvox-terminal--first-screen-response
                 (lambda (probe)
                   (push probe tried)
                   (eq probe (car args))))
                (nreverse tried)))))
          'match 'mismatch))))

(provide 'emacsvox-terminal-replay)
;;; emacsvox-terminal-replay.el ends here

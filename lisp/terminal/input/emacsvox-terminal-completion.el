;;; emacsvox-terminal-completion.el --- Track terminal completions  -*- lexical-binding: t; -*-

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

;; Use the prompt that owned Tab to distinguish an inline extension from
;; a list.  Keep the deadline and repeated candidate list in the same place.

;;; Code:

(require 'emacsvox-terminal-editing)
(require 'emacsvox-terminal-motion)
(require 'emacsvox-terminal-completion-change)
(require 'emacsvox-terminal-presentation)
(eval-when-compile (require 'cl-lib))

(defvar-local emacsvox-terminal--completion-snapshot nil
  "Generation-scoped public screen state captured before terminal Tab input.")

(defvar-local emacsvox-terminal--completion-serial 0
  "Monotonic identity for terminal completion transactions in this buffer.")

(defvar-local emacsvox-terminal--last-completion-output nil
  "Latest quiesced terminal candidate/help-row presentation.")

(defun emacsvox-terminal--capture-completion (cursor)
  "Start a terminal completion transaction at terminal CURSOR."
  (emacsvox-terminal--cancel-completion)
  (emacsvox-terminal--cancel-navigation)
  (setq emacsvox-terminal--completion-serial
        (1+ emacsvox-terminal--completion-serial))
  (when-let* ((cursor)
              (screen (emacsvox-terminal--capture-view)))
    (let* ((started-at (float-time))
           (deadline (+ started-at emacsvox-terminal--completion-timeout)))
      (setq emacsvox-terminal--completion-snapshot
            (list
             :generation emacsvox-terminal--generation
             :serial emacsvox-terminal--completion-serial
             :started-at started-at
             :deadline deadline
             :screen screen))
      (emacsvox-terminal--arm 'emacsvox-terminal--completion-timer emacsvox-terminal--completion-timeout nil
            #'emacsvox-terminal--expire-completion (current-buffer) emacsvox-terminal--generation emacsvox-terminal--completion-serial))))

(defun emacsvox-terminal--cancel-completion (&optional reset)
  "Cancel pending completion and on RESET forget earlier candidate lists."
  (when reset (setq emacsvox-terminal--last-completion-output nil))
  (emacsvox-terminal--disarm 'emacsvox-terminal--completion-timer)
  (setq emacsvox-terminal--completion-snapshot nil))

(defun emacsvox-terminal--completion-deadline ()
  "Retire the unanswered Tab without replacing a newer decision."
  (emacsvox-terminal--cancel-completion)
  (when (memq (emacsvox-terminal--decision-reason) '(nil completion-pending))
    (emacsvox-terminal--diagnose-output 'retained 'completion-unconfirmed)))

(defun emacsvox-terminal--expire-completion (buffer generation serial)
  "Expire BUFFER's terminal completion identified by GENERATION and SERIAL."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (and emacsvox-terminal--completion-snapshot
                 (= generation emacsvox-terminal--generation)
                 (= serial emacsvox-terminal--completion-serial)
                 (= serial
                    (plist-get emacsvox-terminal--completion-snapshot :serial)))
        (emacsvox-terminal--completion-deadline)))))

(defun emacsvox-terminal--completion-current-p ()
  "Return non-nil when the terminal completion transaction is current."
  (when-let* ((snapshot emacsvox-terminal--completion-snapshot))
    (cond
     ((/= (plist-get snapshot :generation) emacsvox-terminal--generation)
      (emacsvox-terminal--cancel-completion) nil)
     ((<= (float-time) (plist-get snapshot :deadline)) t)
     (t (emacsvox-terminal--completion-deadline) nil))))

(defun emacsvox-terminal--pending-inline-completion (snapshot)
  "Return inline completion facts for the pending Tab at SNAPSHOT."
  (when (emacsvox-terminal--completion-current-p)
    (let ((old (plist-get emacsvox-terminal--completion-snapshot :screen)))
      (if (plist-get old :alternate-screen)
          (and (emacsvox-terminal--alternate-editing-p)
               (emacsvox-terminal--alternate-inline-completion-change old snapshot))
        (emacsvox-terminal--inline-completion-change old snapshot)))))

(defun emacsvox-terminal--completion-repeated-p (completion)
  "Return non-nil when COMPLETION repeats the retained completion output."
  (and emacsvox-terminal--last-completion-output
       (equal (plist-get completion :signature)
              (plist-get emacsvox-terminal--last-completion-output :signature))))

(defun emacsvox-terminal--pending-completion-output (snapshot)
  "Return candidate/help rows for the pending transaction at SNAPSHOT."
  (when (emacsvox-terminal--completion-current-p)
    (emacsvox-terminal--completion-output-change
     (plist-get emacsvox-terminal--completion-snapshot :screen) snapshot)))

(defun emacsvox-terminal--completion-response (snapshot)
  "Resolve an inline extension or candidate list shown in SNAPSHOT.
Keep a candidate list for a second Tab at this prompt."
  (let* ((inline (emacsvox-terminal--pending-inline-completion snapshot))
         (completion (or inline (emacsvox-terminal--pending-completion-output snapshot))))
    (when completion
      (emacsvox-terminal--retain-screen-change (plist-get completion :diff) snapshot)
      (emacsvox-terminal--cancel-completion)
      (if inline
          (progn
            (setq emacsvox-terminal--last-completion-output nil)
            (list 'inline 'completion (plist-get inline :text)))
        (setq emacsvox-terminal--last-completion-output
              (plist-put completion :repeated (emacsvox-terminal--completion-repeated-p completion)))
        (list 'candidates 'completion emacsvox-terminal--last-completion-output)))))

(provide 'emacsvox-terminal-completion)
;;; emacsvox-terminal-completion.el ends here

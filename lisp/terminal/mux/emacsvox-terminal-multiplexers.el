;;; emacsvox-terminal-multiplexers.el --- Terminal multiplexer readers  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Emacsvox contributors
;; Maintainer: Emacsvox contributors
;; Keywords: accessibility, terminals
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

;; Keep program names, prefix keys and callback ownership together.
;; Navigation can use the names and reasons without loading either
;; command interpreter. The coordinator loads the registered libraries.

;;; Code:

(eval-when-compile (require 'cl-lib))

(defconst emacsvox-terminal--multiplexers
  '((tmux :library emacsvox-terminal-tmux :name "tmux" :prefix ?\C-b
          :binding emacsvox-terminal--tmux-binding
          :prepare emacsvox-terminal--tmux-prepare
          :action emacsvox-terminal--tmux-control-action
          :opening emacsvox-terminal--tmux-opening-hint
          :view emacsvox-terminal--tmux-view :passive t
          :feedback emacsvox-terminal--tmux-feedback
          :exit emacsvox-terminal--tmux-leaving
          :closing emacsvox-terminal--tmux-closing-p
          :closed emacsvox-terminal--tmux-pane-closed-p
          :inner-notice emacsvox-terminal--tmux-inner-notice
          :motion-notice :tmux-notice
          :pane-title t
          :reasons ((position . tmux-position) (question . tmux-question)
                    (cancelled . tmux-cancelled) (control . tmux-control)
                    (request . tmux-request) (notice . tmux-window-notice)))
    (screen :library emacsvox-terminal-gnu-screen :name "GNU Screen" :short "Screen" :prefix ?\C-a
            :timed-keys (escape 27)
            :binding emacsvox-terminal--gnu-screen-binding
            :prepare emacsvox-terminal--gnu-screen-prepare
            :action emacsvox-terminal--gnu-screen-control-action
            :opening emacsvox-terminal--gnu-screen-opening-hint
            :view emacsvox-terminal--gnu-screen-view
            :feedback emacsvox-terminal--gnu-screen-feedback
            :exit emacsvox-terminal--gnu-screen-leaving
            :resume emacsvox-terminal--gnu-screen-resume
            :describe emacsvox-terminal--gnu-screen-describe
            :placement emacsvox-terminal--gnu-screen-review-placement
            :status-notice :screen-notice
            :reasons ((position . screen-position) (question . screen-question)
                      (cancelled . screen-cancelled) (control . screen-control)
                      (request . screen-request))))
  "Readers for addressed terminal windows in recognition order.
Each binding names a command and a short label. A reader can add
evidence before the key changes the display. Only a passive reader
can claim an update without a request or a prior control.

The view callback takes the previous active and outer displays,
the new views, the request and the observation time. Return the
original views when unclaimed. Feedback takes the addressed path,
active and outer views, unchanged flag, request and update serial.
Return a fixed reason, text or character, optional cue and an
optional window marker. Missing operations leave no result.")

(defun emacsvox-terminal--mux-option (tool key)
  "Return the registered KEY for TOOL, or nil for an unknown owner."
  (plist-get (cdr (assq tool emacsvox-terminal--multiplexers)) key))

(defun emacsvox-terminal--mux-prefix-tool (event)
  "Find the owner of a delivered prefix EVENT."
  (cl-loop for (tool . options) in emacsvox-terminal--multiplexers
           when (eq event (plist-get options :prefix)) return tool))

(defun emacsvox-terminal--mux-name (tool &optional short)
  "Return the spoken name of TOOL, using its SHORT form inside a window."
  (or (and short (emacsvox-terminal--mux-option tool :short))
      (emacsvox-terminal--mux-option tool :name)))

(defun emacsvox-terminal--mux-reason (tool role)
  "Return the fixed reason for ROLE from TOOL."
  (alist-get role (emacsvox-terminal--mux-option tool :reasons)))

(defun emacsvox-terminal--mux-reason-info (reason)
  "Return the registered owner and role of a fixed REASON."
  (when reason
    (cl-loop for (tool . options) in emacsvox-terminal--multiplexers
             for entry = (rassq reason (plist-get options :reasons))
             when entry return (cons tool (car entry)))))

(defun emacsvox-terminal--mux-position-p (reason &optional include-notices)
  "Whether REASON reports a position or, with INCLUDE-NOTICES, a window notice."
  (let ((role (cdr (emacsvox-terminal--mux-reason-info reason))))
    (or (eq role 'position) (and include-notices (eq role 'notice)))))

(defun emacsvox-terminal--mux-explanation (reason)
  "Explain REASON without window titles, field contents or application text."
  (when-let* ((info (emacsvox-terminal--mux-reason-info reason))
              (message
               (pcase (cdr info)
                 ('position " position selected for speech")
                 ('question " question selected for speech")
                 ('cancelled " cancellation selected for speech")
                 ('control " control selected for speech")
                 ('request " request sent, result unconfirmed")
                 ('notice " window notice selected for speech"))))
    (concat (emacsvox-terminal--mux-name (car info)) message)))

(defun emacsvox-terminal--mux-notice-key (screen kind)
  "Return the property holding a notice of KIND on SCREEN."
  (cl-loop for (_ . options) in emacsvox-terminal--multiplexers
           for key = (plist-get options kind)
           when (and key (plist-get screen key)) return key))

(provide 'emacsvox-terminal-multiplexers)
;;; emacsvox-terminal-multiplexers.el ends here

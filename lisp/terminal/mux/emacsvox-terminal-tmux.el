;;; emacsvox-terminal-tmux.el --- Follow tmux controls  -*- lexical-binding: t; -*-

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

;; Interpret a redacted display, including remote tmux sessions.  A
;; control can cover the status line or obscure the current split.
;; Keep its origin for orientation when the control closes.  Never send
;; a key, query a server, or interpret the covered pane as a response.

;;; Code:

(require 'emacsvox-terminal-navigation)
(require 'emacsvox-terminal-focus)
(require 'emacsvox-terminal-tmux-windows)
(require 'emacsvox-terminal-tmux-copy)
(require 'emacsvox-terminal-tmux-fields)
(require 'emacsvox-terminal-tmux-chooser)

(defconst emacsvox-terminal--tmux-bindings
  '((?x confirm "Pane confirmation") (?& confirm "Window confirmation")
    (?: command "tmux command") (?, rename-window "Rename window")
    (?$ rename-session "Rename session") (?' index "Window index")
    (?. move-window "Move window") (?f find-window "Find window") (?/ key "Key help")
    (?w windows "Windows") (?s sessions "Sessions") (?D clients "Clients")
    (?= buffers "Paste buffers") (?C options "Options")
    (?< window-menu "Window menu") (?> pane-menu "Pane menu")
    (?\[ copy "Copy mode") (prior copy "Copy mode")
    (?? bindings "Key bindings") (?# list-buffers "Buffer list") (?~ messages "Messages")
    (?q numbers "Pane numbers") (?t clock "Clock") (?i info "Window information")
    (?m mark "Toggle pane mark") (?M mark "Clear pane mark")
    (?z zoom "Zoom toggle") (?E layout "Even spacing") (?\s layout "Next layout")
    (?\M-1 layout "Even horizontal layout") (?\M-2 layout "Even vertical layout")
    (?\M-3 layout "Main horizontal layout") (?\M-4 layout "Main vertical layout")
    (?\M-5 layout "Tiled layout") (?\M-6 layout "Mirrored main horizontal layout")
    (?\M-7 layout "Mirrored main vertical layout")
    (?{ swap "Swap with previous pane") (?} swap "Swap with next pane")
    (?\C-o rotate "Rotate panes") (?\M-o rotate "Reverse rotation")
    (?\" split "Horizontal split") (?% split "Vertical split") (?! break "Separate window")
    (?o cycle "Next pane") (?\; pane "Last pane")
    (up pane "Pane above") (down pane "Pane below")
    (left pane "Pane to the left") (right pane "Pane to the right")
    (C-up resize "Resize up") (C-down resize "Resize down")
    (C-left resize "Resize left") (C-right resize "Resize right")
    (M-up resize "Resize up five rows") (M-down resize "Resize down five rows")
    (M-left resize "Resize left five columns") (M-right resize "Resize right five columns")
    (S-up pan "Pan up") (S-down pan "Pan down") (S-left pan "Pan left") (S-right pan "Pan right")
    (?c create "New window") (?n window "Next window") (?p window "Previous window")
    (?\M-n window "Next window with alerts") (?\M-p window "Previous window with alerts")
    (?l window "Last window") (?\( session "Previous session") (?\) session "Next session")
    (?L session "Last session") (?d detach "Detach") (?\C-z suspend "Suspend")
    (?- delete-buffer "Delete buffer") (?\] paste "Paste")
    (?r refresh "Refresh") (delete reset-pan "Reset panning")
    (?\C-b send-prefix "Send prefix"))
  "Default tmux prefix bindings other than digits.
Each entry gives a delivered event, an interaction and an optional
request label.  A binding alone never proves a change took place.")

(defun emacsvox-terminal--tmux-binding (event)
  "Find the default binding for one input EVENT following C-b."
  (if (and (integerp event) (<= ?0 event ?9))
      (list event 'window (format "Window %c" event))
    (assq (if (eq event 'deletechar) 'delete event) emacsvox-terminal--tmux-bindings)))

(defun emacsvox-terminal--tmux-prepare (request screen outer _now)
  "Keep the notice and any prior pane mark for REQUEST in SCREEN and OUTER."
  (list :notice (and (plist-get screen :tmux-notice) t)
        :mark (when (eq (plist-get request :command) 'mark)
                (emacsvox-terminal--tmux-mark (emacsvox-terminal--mux-inside
                               (or outer screen) (plist-get request :parents))))))

(defun emacsvox-terminal--tmux-closing-p (prior)
  "Whether PRIOR may be closing a pane under the active control."
  (or (equal (plist-get prior :target) "pane") (eq (plist-get prior :kind) 'pane-menu)))

(defun emacsvox-terminal--tmux-inner-notice (before current request prior)
  "Read an inner notice in CURRENT since BEFORE, preserving REQUEST or PRIOR."
  (when-let* ((notice (emacsvox-terminal--tmux-window-notice before current)))
    (list :tool 'tmux :kind 'notice :notice notice :text (nth 2 notice)
          :window (nth 1 notice) :row (car notice)
          :origin (or (plist-get request :origin) (plist-get prior :origin)))))

(defun emacsvox-terminal--tmux-control-action (control key)
  "Keep the pending selection or chooser action after KEY in CONTROL."
  (list :next (emacsvox-terminal--tmux-copy-input control key)
        :label (or (and (emacsvox-terminal--tmux-incremental-search-p control)
                        (pcase key (?\C-r "Search up") (?\C-s "Search down")))
                   (emacsvox-terminal--tmux-copy-label control key)
                   (emacsvox-terminal--tmux-list-label (plist-get control :kind) key))))

(defun emacsvox-terminal--tmux-opening-hint (request)
  "Keep the expected display in the original window of REQUEST until its deadline.
A remote terminal can paint this after the request acknowledgement."
  (let* ((kind (plist-get request :command))
         (field (assq kind emacsvox-terminal--tmux-fields))
         (id (caar (plist-get request :origin))))
    (when (or field (assq kind emacsvox-terminal--tmux-lists)
              (assq kind emacsvox-terminal--tmux-scroll-views) (memq kind '(numbers clock)))
      (list :tool 'tmux :command kind :window id :deadline (plist-get request :deadline)
            :await-field (and field t)
            :parents (plist-get request :parents) :origin (plist-get request :origin)))))

(defun emacsvox-terminal--tmux-view (old before views request _now)
  "Propose a tmux control over the apparent pane in VIEWS following REQUEST.
OLD and BEFORE are the preceding active and full displays.  Only a
numbered tmux window can establish the position of its status row."
  (let* ((previous (or before old))
         (new (plist-get views :active))
         (outer (plist-get views :outer))
         (raw (or outer new))
         (prior (plist-get old :mux-control)))
    (if-let* ((new)
              (address (or (emacsvox-terminal--tmux-status-address previous raw)
                           ;; A resize can displace the bar just as help
                           ;; arrives.  The new frame can identify itself
                           ;; only while its numbered bar is still visible.
                           (emacsvox-terminal--tmux-status-address raw raw)))
              (id (plist-get address :window)) (row (plist-get address :row))
              ((or (not (plist-get request :window)) (equal id (plist-get request :window))))
              (control (or (emacsvox-terminal--tmux-status-control raw row prior request)
                           (and (equal id (plist-get (emacsvox-terminal--application-area raw) :window))
                                (or (emacsvox-terminal--tmux-overlay raw old before prior request)
                                    (emacsvox-terminal--tmux-list raw prior request)
                                    (emacsvox-terminal--tmux-scroll-view new outer prior request)))))
              (origin (or (plist-get request :origin) (plist-get prior :origin)
                          (emacsvox-terminal--window-locations old before)
                          (emacsvox-terminal--window-locations new raw))))
        (let ((panes (if prior (plist-get prior :panes)
                       (emacsvox-terminal--tmux-pane-count (car (emacsvox-terminal--window-locations old before t))))))
          ;; The field cursor can stay still while only the match moves.
          (when (emacsvox-terminal--tmux-incremental-search-p control)
            (setq control (plist-put control :search-hit
                                     (emacsvox-terminal--tmux-search-hit raw control origin prior))))
          (emacsvox-terminal--control-views
           raw (append control (list :tool 'tmux :row row :window id :origin origin :panes panes))
           (list :row row :window id :kind (plist-get control :kind))))
      views)))

(defun emacsvox-terminal--tmux-pane-closed-p (prior origin location)
  "Check whether LOCATION lost a pane since PRIOR at ORIGIN."
  (emacsvox-terminal--tmux-remaining-panes prior origin location))

(defun emacsvox-terminal--tmux-control-result (control prior key origin view outer)
  "Report CONTROL or the verified return from PRIOR after KEY.
Compare ORIGIN with the destination VIEW within OUTER before naming
the result of a destructive command."
  (cond
   ((eq (plist-get control :kind) 'confirm)
    (list 'tmux-question (plist-get control :text) 'ask-short-question))
   ((eq (plist-get control :kind) 'pending-list)
    (unless prior (list 'tmux-request (plist-get control :text))))
   ((plist-get control :unconfirmed) (list 'tmux-request (plist-get control :text)))
   ((memq (plist-get control :kind) '(numbers clock))
    (list 'tmux-control (plist-get control :text) (if (eq (plist-get control :kind) 'clock) 'time 'item)))
   ((eq (plist-get prior :kind) 'clock) (list 'tmux-control "Clock closed" 'close-object))
   ((eq (plist-get prior :kind) 'numbers)
    (emacsvox-terminal--tmux-number-result prior key origin view outer))
   ((plist-get control :field)
    (emacsvox-terminal--tmux-field-result control prior key))
   ((assq (plist-get control :kind) emacsvox-terminal--tmux-scroll-views)
    (emacsvox-terminal--tmux-scroll-result control prior key))
   ((and control (eq (plist-get control :kind) (plist-get prior :parent)))
    (if (or (memq key '(?\C-g ?\e escape ?\C-c))
            (and (eq (plist-get prior :kind) 'confirm) (memq key '(?n ?N))))
        (list 'tmux-cancelled "Cancelled" (if (memq key '(?n ?N)) 'n-answer 'close-object))
      (list 'tmux-control (plist-get control :text) 'item)))
   ((assq (plist-get control :kind) emacsvox-terminal--tmux-lists)
    (emacsvox-terminal--tmux-list-result control prior key outer))
   ((assq (plist-get prior :kind) emacsvox-terminal--tmux-lists)
    (emacsvox-terminal--tmux-list-return prior key origin view outer))
   ((and (assq (plist-get prior :kind) emacsvox-terminal--tmux-scroll-views)
         (memq key '(?q ?\e escape ?\C-c)))
    (list 'tmux-control (concat (plist-get prior :title) " closed") 'close-object))
   ((plist-get prior :field) (emacsvox-terminal--tmux-field-return prior key origin view outer))
   ((eq (plist-get prior :kind) 'confirm)
    (emacsvox-terminal--tmux-confirmation-return prior key origin view outer))))

(defun emacsvox-terminal--tmux-leaving (screen request transitions)
  "Resolve REQUEST on SCREEN when TRANSITIONS confirm a shell return."
  (when (equal transitions '(nil))
    (emacsvox-terminal--tmux-exit screen request)))

(defun emacsvox-terminal--tmux-feedback (origin view outer unchanged request serial)
  "Describe the settled VIEW in OUTER relative to ORIGIN.
Prefer the rendered effect to an acknowledgement of REQUEST.  Only
an UNCHANGED screen can justify a single-pane reply.  SERIAL identifies
the display update that supplied the response."
  (let* ((control (plist-get view :mux-control))
         (prior (plist-get request :control))
         (key (plist-get request :key))
         (command (plist-get request :command))
         (notice (or (plist-get view :tmux-notice) (plist-get control :notice))))
    (or (and notice (not (equal (plist-get request :serial) serial))
             (list 'tmux-window-notice
                   (or (and (eq (nth 3 notice) 'help) (emacsvox-terminal--tmux-binding-line (nth 2 notice)))
                       (nth 2 notice))
                   (nth 3 notice)))
        (emacsvox-terminal--tmux-control-result control prior key origin view outer)
        (emacsvox-terminal--tmux-command-result request origin view outer)
        (emacsvox-terminal--window-feedback
         origin view outer (and unchanged (eq command 'cycle)) (emacsvox-terminal--tmux-position-cue command))
        (when (and (plist-get request :label)
                   (or prior unchanged (plist-get request :notice)
                       (memq command '(mark refresh paste delete-buffer pan rotate swap layout resize reset-pan)))
                   (equal (caar origin) (or (plist-get control :window)
                                            (caar (emacsvox-terminal--window-locations view outer)))))
          (list 'tmux-request (concat (plist-get request :label) " requested"))))))

(provide 'emacsvox-terminal-tmux)
;;; emacsvox-terminal-tmux.el ends here

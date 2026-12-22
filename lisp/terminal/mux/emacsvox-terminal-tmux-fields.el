;;; emacsvox-terminal-tmux-fields.el --- Read tmux questions and editable fields  -*- lexical-binding: t; -*-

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

;; Interpret a field only when the status row and the preceding action
;; identify it.  Match the result of a rename against the visible name.

;;; Code:

(require 'emacsvox-terminal-navigation)
(require 'emacsvox-terminal-output)
(require 'emacsvox-terminal-tmux-windows)
(require 'emacsvox-terminal-tmux-copy)

(defun emacsvox-terminal--tmux-confirmation (text)
  "Describe a complete tmux confirmation in TEXT, including the answer keys."
  (when (string-match (rx string-start "kill-" (group (or "pane" "window"))
                          " " (group (+ anything)) "? (y/n)" string-end) text)
    (let ((target (match-string 1 text))
          (name (emacsvox-terminal--sanitize-metadata-value (match-string 2 text))))
      (when (and name (or (equal target "window")
                          (string-match-p (rx string-start (+ digit) string-end) name)))
        (list :kind 'confirm :target target
              :text (format "Kill %s %s? Lowercase y for yes, n for no." target name))))))

(defconst emacsvox-terminal--tmux-fields
  '((command ":" "tmux command")
    (rename-window "(rename-window) " "Rename window")
    (rename-session "(rename-session) " "Rename session")
    (index "index " "Window index")
    (move-window "(move-window) " "Move window")
    (find-window "(find-window) " "Find window")
    (key "key " "Key help, press a key")
    (search "(search) " "Search")
    (filter "(filter) " "Filter")
    (order "(order) " "Sort order")
    (search-down "(search down) " "Search down")
    (search-up "(search up) " "Search up")
    (goto "(goto line) " "Go to line")
    (repeat "(repeat) " "Repeat")
    (jump-forward "(jump forward) " "Jump forward, press a character")
    (jump-backward "(jump backward) " "Jump backward, press a character")
    (jump-to-forward "(jump to forward) " "Jump to next character")
    (jump-to-backward "(jump to backward) " "Jump to previous character"))
  "Visible prompts and their spoken headings on the tmux status line.")

(defun emacsvox-terminal--tmux-chooser-field (line prior)
  "Match a dynamic prompt in LINE to the chooser in PRIOR."
  (pcase (or (plist-get prior :parent) (plist-get prior :kind))
    ('options
     (when (string-match (rx string-start "(" (group (+ (any alnum "_@-"))) ") ") line)
       (let ((name (match-string 1 line)) (prefix (match-string 0 line)))
         (when (or (string-prefix-p (concat name ":") (plist-get prior :text))
                   (equal (concat "Edit " name) (plist-get prior :heading)))
           (list 'option-edit prefix (concat "Edit " name))))))
    ((or 'windows 'sessions)
     (cond
      ((string-prefix-p "(current) " line) '(current "(current) " "Command for current item"))
      ((string-match (rx string-start "(" (group (+ digit)) " tagged) ") line)
       (let ((n (match-string 1 line)))
         (list 'tagged (match-string 0 line)
               (concat "Command for " n " tagged " (if (equal n "1") "item" "items")))))))))

(defun emacsvox-terminal--tmux-field (line column prior request)
  "Read the field before and after COLUMN in LINE for PRIOR and REQUEST.
Short labels need the corresponding key or an existing field.  A
copy-mode search retains the view to return to when it closes."
  (when-let* ((spec (or (emacsvox-terminal--tmux-chooser-field line prior)
                        (seq-find (lambda (item) (string-prefix-p (cadr item) line))
                                  emacsvox-terminal--tmux-fields)))
              (kind (car spec)) (prefix (cadr spec)) (title (nth 2 spec))
              (index (emacsvox-terminal--column-index line column))
              ((<= (length prefix) index))
              ((or (eq kind (plist-get request :command)) (eq kind (plist-get prior :kind))
                   (and prior (string-prefix-p "(" prefix)))))
    (let* ((end (max index (length (string-trim-right line))))
           (field (emacsvox-terminal--sanitize-output-row (substring line (length prefix) end)))
           (parent (or (plist-get prior :parent) (plist-get prior :kind))))
      (list :kind kind :heading title :field field :point (- index (length prefix))
            :parent (unless (eq kind parent) parent)
            :document (emacsvox-terminal--tmux-copy-origin prior)
            :text (if (string-empty-p field) title (concat title ", " field))))))

(defun emacsvox-terminal--tmux-list-question (text prior)
  "Read a complete question in TEXT from the chooser in PRIOR."
  (let ((parent (or (plist-get prior :parent) (plist-get prior :kind))))
    (when (pcase parent
            ((or 'sessions 'windows)
             (string-match-p (rx string-start "Kill " (or (seq (+ digit) " tagged")
                                                           (seq (or "pane" "window" "session")
                                                                " " (+ nonl))) "?" string-end) text))
            ('options
             (string-match-p (rx string-start (or (seq "Reset " (+ nonl) " to default")
                                                  (seq (or "Unset " "Unbind ") (+ nonl)))
                                 "?" string-end) text))
            ('clients (string-match-p (rx string-start "Detach client " (+ nonl) "?" string-end) text)))
      (list :kind 'confirm :parent parent
            :text (concat text " Lowercase y for yes, n for no.")))))

(defun emacsvox-terminal--tmux-status-control (screen row prior request)
  "Find a prompt replacing ROW of SCREEN in response to PRIOR or REQUEST."
  (when-let* (((eq row (plist-get screen :cursor-row)))
              ((emacsvox-terminal--visible-cursor-p screen))
              (line (emacsvox-terminal--tmux-status-line screen row))
              (text (string-trim-right line)))
    (or (emacsvox-terminal--tmux-confirmation text)
        (emacsvox-terminal--tmux-list-question text prior)
        (emacsvox-terminal--tmux-field line (plist-get screen :cursor-column) prior request))))

(defun emacsvox-terminal--tmux-field-result (control prior key)
  "Report a field opening or a match in CONTROL after KEY in PRIOR."
  (cond
   ((not (eq (plist-get control :kind) (plist-get prior :kind)))
    (list 'tmux-control (plist-get control :text) 'ask-question))
   ((and (memq key '(?\C-r ?\C-s)) (emacsvox-terminal--tmux-incremental-search-p prior))
    (let ((hit (plist-get control :search-hit)))
      (cond ((plist-get hit :failed) '(tmux-control "No matches" warn-user))
            ((and hit (not (equal hit (plist-get prior :search-hit))))
             (list 'tmux-control (plist-get hit :text) 'item)))))
   ((memq key '(up down ?\C-p ?\C-n ?\t tab))
    (list 'tmux-control (plist-get control :field) 'item))))

(defun emacsvox-terminal--tmux-field-return (prior key origin view outer)
  "Read the visible result of KEY leaving PRIOR for VIEW in OUTER from ORIGIN."
  (let* ((after (emacsvox-terminal--window-locations view outer t))
         (location (car after))
         (id (car location))
         (title (nth 4 location))
         (field (plist-get prior :field))
         (kind (plist-get prior :kind))
         (change (emacsvox-terminal--window-change origin after 'select-object)))
    (when (eq (car id) 'tmux)
      (cond
       ((memq key '(?\C-g ?\e escape ?\C-c)) (list 'tmux-cancelled "Cancelled" 'close-object))
       (change)
       ((not (memq key '(?\r ?\n return))) nil)
       ((and (eq kind 'rename-session) (equal field (cadr id)))
        (list 'tmux-position (format "Session %s, window %s" field (caddr id)) 'select-object 'window))
       ((and (eq kind 'rename-window) (equal field title))
        (list 'tmux-position (format "Window %s, %s" (caddr id) title) 'select-object 'window))
       (t (list 'tmux-request (if (eq kind 'command) "tmux command sent"
                               (concat (plist-get prior :heading) " requested"))))))))

(defun emacsvox-terminal--tmux-confirmation-return (prior key origin view outer)
  "Check the effect of KEY answering PRIOR at ORIGIN against VIEW and OUTER."
  (let* ((after (emacsvox-terminal--window-locations view outer t))
         (location (car after))
         (icon (pcase key (?y 'y-answer) ((or ?n ?N) 'n-answer) (_ 'close-object)))
         (change (emacsvox-terminal--window-change origin after icon)))
    (cond
     ((not (eq (caar location) 'tmux)) nil)
     ((memq key '(?n ?N ?\e escape ?\C-g))
      (list 'tmux-cancelled "Cancelled" icon))
     ((and (eq key ?y) (equal (plist-get prior :target) "pane")
           (emacsvox-terminal--tmux-pane-closed prior origin location icon)))
     (change)
     (t (list 'tmux-control "Confirmation closed" icon)))))

(provide 'emacsvox-terminal-tmux-fields)
;;; emacsvox-terminal-tmux-fields.el ends here

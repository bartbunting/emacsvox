;;; emacsvox-eat-mux.el --- Resolve nested terminal controls  -*- lexical-binding: t; -*-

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

;; Use the same display readers for inner and outer controls.  Return a
;; proposed active view and the matching outer geometry in one result.

;;; Code:

(require 'emacsvox-eat-tmux)
(require 'emacsvox-eat-gnu-screen)

(defun emacsvox-eat--mux-read-level (old before views request now)
  "Read the control at one level of VIEWS in response to REQUEST at NOW.
OLD and BEFORE are the previous active and complete displays at this level."
  (let ((prior (plist-get old :mux-control)))
    (if (eq (or (plist-get request :tool) (plist-get prior :tool)) 'screen)
        (emacsvox-eat--gnu-screen-view views before (or prior (plist-get request :control)) request now)
      (emacsvox-eat--tmux-view old before views request))))

(defun emacsvox-eat--mux-inner-view (old before views request parents now)
  "Check VIEWS inside PARENTS against OLD and BEFORE following REQUEST at NOW.
Keep the full display for explicit review.  Only a confirmed control
can replace the active view, even when it temporarily covers a bar."
  (let* ((new (plist-get views :active))
         (raw (or (plist-get views :outer) new)))
    (if-let* ((new) (before)
              ((equal (plist-get raw :size) (plist-get before :size)))
              ((equal (plist-get raw :generation) (plist-get before :generation)))
              (previous (emacsvox-eat--mux-inside before parents))
              (current (emacsvox-eat--mux-inside raw parents)))
        (let* ((prior (plist-get old :mux-control))
               (metadata (plist-get before :mux-control))
               (continued (equal parents (plist-get prior :parents)))
               (local-old (if continued old (emacsvox-eat--active-screen previous)))
               (local-before (if continued
                                 (plist-put (copy-sequence previous) :mux-control (plist-get metadata :local))
                               previous))
               (notice (emacsvox-eat--tmux-window-notice local-before current))
               (local (emacsvox-eat--mux-read-level
                       local-old local-before
                       (list :active (emacsvox-eat--active-screen current) :outer current)
                       request now))
               (result (plist-get local :active))
               (geometry (plist-get (plist-get local :outer) :mux-control)))
          (if-let* ((control
                     (or (plist-get result :mux-control)
                         (and notice (eq (plist-get request :tool) 'tmux)
                              (list :tool 'tmux :kind 'notice :notice notice :text (nth 2 notice)
                                    :window (nth 1 notice) :row (car notice)
                                    :origin (or (plist-get request :origin) (plist-get prior :origin)))))))
              (emacsvox-eat--control-views
               raw (plist-put (copy-sequence control) :parents parents)
               (list :tool (plist-get control :tool) :kind (plist-get control :kind)
                     :parents parents
                     :local (or geometry (list :row (car notice) :window (nth 1 notice)))))
            (if-let* ((status (plist-get result :screen-notice)))
                (emacsvox-eat--with-view-property views :screen-notice status)
              views)))
      ;; Never retry the inner request in a different pane.
      (plist-put (copy-sequence views) :drop-request t))))

(defun emacsvox-eat--mux-prompt-hint (control)
  "Keep just enough of CONTROL to recognise a prompt after an overlay.
Never retain the covered field, question text or application rows."
  (cond
   ((plist-get control :hint) control)
   ((or (plist-get control :field) (eq (plist-get control :kind) 'confirm))
    (append '(:hint t)
            (cl-loop for key in '(:tool :kind :target :parent :origin :parents :window :row :covered)
                     for value = (plist-get control key)
                     when value append (list key value))))))

(defun emacsvox-eat--mux-resume (views before covered now)
  "Recheck COVERED in VIEWS after an enclosing command or prompt at NOW.
BEFORE is the previous full display.  A redisplay may leave the inner
control in place.  A prompt that was hidden must be recognised anew."
  (let* ((view (plist-get views :active))
         (control (plist-get view :mux-control))
         (raw (or (plist-get views :outer) view))
         (parents (plist-get covered :parents)))
    (cond
     (control
      (if-let* ((hint (emacsvox-eat--mux-prompt-hint covered)))
          (emacsvox-eat--with-view-property views :mux-control
                               (plist-put (copy-sequence control) :covered hint))
        views))
     ((or (not (plist-get raw :alternate-screen)) (plist-get view :tmux-notice)
          (plist-get view :screen-notice)
          (not (equal (plist-get before :generation) (plist-get raw :generation)))
          (not (equal (plist-get before :size) (plist-get raw :size)))) views)
     (t
      (let* ((previous (if (plist-get covered :hint) raw before))
             (metadata (list :local (list :row (plist-get covered :row)
                                          :window (plist-get covered :window))))
             (candidate (emacsvox-eat--mux-inner-view
                         (list :mux-control covered)
                         (plist-put (copy-sequence previous) :mux-control metadata)
                         views nil parents now))
             (current (plist-get (plist-get candidate :active) :mux-control)))
        (if (eq (plist-get current :kind) (plist-get covered :kind)) candidate views))))))

(defun emacsvox-eat--mux-view (old before views request now)
  "Resolve VIEWS at NOW against OLD and the preceding full display BEFORE.
Only the level receiving REQUEST can claim a response to its key."
  (let* ((prior (plist-get old :mux-control))
         (parents (plist-get (or request prior) :parents))
         (covered (if (< (length parents) (length (plist-get prior :parents)))
                      prior (plist-get prior :covered)))
         (result (if parents
                     (emacsvox-eat--mux-inner-view old before views request parents now)
                   (emacsvox-eat--mux-read-level
                    (if (plist-get prior :parents) (emacsvox-eat--active-screen before) old)
                    before views request now))))
    (if (and (plist-get result :active) covered)
        (emacsvox-eat--mux-resume result before covered now)
      result)))

(defun emacsvox-eat--mux-feedback (origin view outer unchanged request serial)
  "Describe the response to REQUEST in the window path that owns it.
ORIGIN is the complete path.  Localise VIEW and OUTER for a nested
reader, then identify the program on entry and numbered window
changes.  SERIAL identifies this update.  UNCHANGED distinguishes a
request from a visible result."
  (let* ((visible (plist-get view :mux-control))
         (parents (plist-get (or request visible) :parents))
         (control (and (equal parents (plist-get visible :parents)) visible))
         (raw (and parents (emacsvox-eat--mux-inside (or outer view) parents)))
         (path (if raw (nthcdr (length parents) origin) origin))
         (local (cond
                 ;; An outer command may leave a question open inside
                 ;; its pane.  Only the enclosing layout can answer it.
                 ((and visible (not control))
                  (emacsvox-eat--active-screen
                   (plist-put (copy-sequence (or raw outer)) :mux-control nil)))
                 ((and raw (not control))
                  (let ((active (emacsvox-eat--active-screen raw)))
                    (if-let* ((notice (plist-get view :screen-notice)))
                        (plist-put active :screen-notice notice)
                      active)))
                 (t view)))
         (feedback (funcall (if (eq (caaar path) 'screen)
                                #'emacsvox-eat--gnu-screen-feedback
                              #'emacsvox-eat--tmux-feedback)
                            path local (or raw outer) unchanged
                            (and (or raw (not parents)) request) serial))
         (text (cadr feedback))
         (prior (plist-get request :control))
         (window (eq (nth 3 feedback) 'window))
         (entry (and raw control (not (and prior (eq (plist-get control :kind) 'notice)))
                     (not (eq (plist-get control :kind) (plist-get prior :kind)))
                     (not (eq (plist-get control :kind) (plist-get prior :parent)))))
         (name (if (or (eq (car feedback) 'screen-position)
                       (and (not window) (eq (caaar path) 'screen))) "Screen" "tmux")))
    (if (and (stringp text)
             (or entry (and window (or (cdr origin) (cdr (emacsvox-eat--window-locations view outer)))))
             (not (string-prefix-p name text)))
        (cons (car feedback) (cons (concat name ". " text) (cddr feedback)))
      feedback)))

(provide 'emacsvox-eat-mux)
;;; emacsvox-eat-mux.el ends here

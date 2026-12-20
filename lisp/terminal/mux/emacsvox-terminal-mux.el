;;; emacsvox-terminal-mux.el --- Resolve nested terminal controls  -*- lexical-binding: t; -*-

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

;; Interpret delivered keys and visible replies at the same level of
;; a nested display.  The caller owns pending input, deadlines and
;; presentation.  These operations never send keys or start a timer.

;;; Code:

(require 'emacsvox-terminal-tmux)
(require 'emacsvox-terminal-gnu-screen)
(eval-when-compile (require 'cl-lib))

(defconst emacsvox-terminal--mux-prefix-keys '((?\C-a . screen) (?\C-b . tmux))
  "Default prefix events and the programs that consume them.")

(defun emacsvox-terminal--mux-input-control (screen)
  "Return the visible control that consumes ordinary input in SCREEN."
  (let ((control (plist-get screen :mux-control)))
    (unless (memq (plist-get control :kind) '(notice blank)) control)))

(defun emacsvox-terminal--mux-control-action (control event)
  "Return the next state of CONTROL, request label and any wait after EVENT."
  (pcase (plist-get control :tool)
    ('screen (emacsvox-terminal--gnu-screen-control-action control event))
    ('tmux (emacsvox-terminal--tmux-control-action control event))))

(defun emacsvox-terminal--mux-claim-prefix (tool available start generation)
  "Address the first TOOL in AVAILABLE at or below START in GENERATION."
  (when-let* (((< start (length available)))
              (level (cl-position tool available :key #'caar :start start)))
    (list :prefix (cons generation (seq-take available (1+ level))))))

(defun emacsvox-terminal--mux-command (binding event path parents screen outer now)
  "Describe BINDING for EVENT on PATH below PARENTS at NOW.
Take evidence from SCREEN and OUTER before the command can change it."
  (let* ((origin (nthcdr (length parents) path))
         (tool (caaar origin))
         (command (cadr binding)))
    (append (list :tool tool :key event :command command :label (nth 2 binding)
                  :parents parents :origin origin)
            (pcase tool
              ('screen
               (list :wait-until (emacsvox-terminal--gnu-screen-wait-until screen command event now)))
              ('tmux
               (list :notice (and (plist-get screen :tmux-notice) t)
                     :mark (when (eq command 'mark)
                             (emacsvox-terminal--tmux-mark
                              (emacsvox-terminal--mux-inside (or outer screen) parents)))))))))

(defun emacsvox-terminal--mux-key (event prefix generation screen outer now)
  "Route a delivered prefix or following EVENT through SCREEN and OUTER at NOW.
Return a new prefix, a request, or the key forwarded to a visible
control.  A stale PREFIX cannot address another window or GENERATION.
Return nil for keys that pass through to ordinary input."
  (when-let* (((or prefix (assq event emacsvox-terminal--mux-prefix-keys)))
              (path (or (emacsvox-terminal--mux-path (plist-get screen :mux-control))
                        (emacsvox-terminal--window-locations screen outer))))
    (let* ((control (emacsvox-terminal--mux-input-control screen))
           (available (if control (plist-get control :parents) path))
           (tool (and prefix (emacsvox-terminal--mux-prefix-current-p prefix generation available)
                      (caaar (last prefix))))
           (binding (pcase tool
                      ('screen (emacsvox-terminal--gnu-screen-binding event))
                      ('tmux (emacsvox-terminal--tmux-binding event))))
           (forward (and (eq (cadr binding) 'send-prefix)
                         (car (rassq tool emacsvox-terminal--mux-prefix-keys)))))
      (cond
       ((not prefix)
        (emacsvox-terminal--mux-claim-prefix (alist-get event emacsvox-terminal--mux-prefix-keys) available 0 generation))
       ((not binding) '(:consumed t))
       ;; A prefix can pass through another copy of the same program.
       ((and forward (emacsvox-terminal--mux-claim-prefix tool available (length (cdr prefix)) generation)))
       ((and forward control) (list :control control :forward forward))
       (t (list :request (emacsvox-terminal--mux-command
                          binding event path (butlast (cdr prefix)) screen outer now)))))))

(defun emacsvox-terminal--mux-opening-hint (request reason)
  "Retain only the evidence needed for a late reply to REQUEST after REASON."
  (pcase reason
    ('tmux-request (emacsvox-terminal--tmux-opening-hint request (caar (plist-get request :origin))))
    ('screen-request (emacsvox-terminal--gnu-screen-opening-hint request))))

(defun emacsvox-terminal--mux-wait-until (request serial screen)
  "Return the hold time if REQUEST still awaits a reply at SERIAL in SCREEN."
  (when (and (plist-get request :wait-until)
             (or (equal serial (plist-get request :serial))
                 ;; Escape may arrive before Screen's key timeout expires.
                 (and (memq (plist-get request :key) '(escape 27))
                      (not (plist-get screen :mux-control)))))
    (plist-get request :wait-until)))

(defun emacsvox-terminal--mux-exit (screen request transitions)
  "Describe a return to SCREEN following REQUEST and alternate screen TRANSITIONS."
  (pcase (plist-get request :tool)
    ('screen
     (when (or (equal transitions '(nil))
               (and (equal transitions '(nil t)) (eq (plist-get request :command) 'lock)))
       (emacsvox-terminal--gnu-screen-exit screen request)))
    ('tmux
     (when (equal transitions '(nil))
       (emacsvox-terminal--tmux-exit screen request)))))

(defun emacsvox-terminal--mux-boundary (old before new outer profile &optional opening)
  "Classify the change from OLD in BEFORE to NEW in OUTER.
Entry into a pane can reduce its size while the terminal stays the
same size.  During OPENING the first redraw can precede all captions.
An inactive refresh leaves the key in place.  A changed
layout or confirmed destination requires a new baseline.  A missing
caption alone obscures the window.  An editor PROFILE must also leave
on that evidence so a later key cannot reach the wrong editor."
  (cond
   ((emacsvox-terminal--inactive-refresh-p before old new outer) 'inactive)
   ((and old outer (plist-get new :alternate-screen)
         (or (not (plist-get old :alternate-screen))
             (and opening (not before) (not profile) (not (plist-get old :activity))
                  (not (emacsvox-terminal--window-locations old nil))))
         (equal (plist-get old :generation) (plist-get new :generation))
         (equal (plist-get old :size) (plist-get outer :size))
         (emacsvox-terminal--window-locations new outer))
    'enter)
   ((and (plist-get old :alternate-screen) (plist-get new :alternate-screen)
         (not (equal (plist-get old :layout) (plist-get new :layout))))
    'leave)
   ((emacsvox-terminal--window-changed-p old new)
    (if (or profile (emacsvox-terminal--window-locations new outer)) 'leave 'obscured))))

(defun emacsvox-terminal--mux-update (old new request)
  "Identify control changes and motion replies in NEW since OLD for REQUEST.
A changed control needs a position decision.  An unchanged motion
notice consumes a key only if the caller has fresh input evidence."
  (let* ((prior (plist-get old :mux-control))
         (control (plist-get new :mux-control))
         (notice (plist-get new :tmux-notice))
         (changed (or (plist-get new :screen-notice)
                      (and (or prior control) (not (equal prior control))
                           (or (not (eq (plist-get prior :kind) (plist-get control :kind))) request)))))
    (when (or changed notice)
      (list :changed (and changed t)
            :origin (when changed (or (emacsvox-terminal--mux-path (or prior control))
                                      (emacsvox-terminal--mux-path request)))
            :motion (when notice (if (equal notice (plist-get old :tmux-notice)) 'repeat 'new))))))

(defun emacsvox-terminal--mux-resume-motion (prior before new outer)
  "Recover the display behind PRIOR in BEFORE if NEW and OUTER confirm it."
  (when (eq (plist-get prior :tool) 'screen)
    (emacsvox-terminal--gnu-screen-resume prior before new outer)))

(defun emacsvox-terminal--mux-pane-change (old before new outer unzoomed request)
  "Compare OLD in BEFORE with NEW in OUTER after REQUEST.
Return whether the active pane changed and the UNZOOMED geometry to
retain.  A control may have temporarily hidden the previous location."
  (let* ((prior (plist-get old :mux-control))
         (from (or (emacsvox-terminal--mux-path prior) (emacsvox-terminal--window-locations old before)))
         (closing (and (eq (plist-get prior :tool) 'tmux)
                       (or (equal (plist-get prior :target) "pane") (eq (plist-get prior :kind) 'pane-menu))))
         (to (emacsvox-terminal--window-locations new outer closing))
         (kind (car (emacsvox-terminal--window-transition from to))))
    ;; A single command can restore the split and select another pane.
    (pcase kind
      ('zoom (setq unzoomed from))
      ('unzoom
       (setq kind (if unzoomed
                      (car (emacsvox-terminal--window-transition unzoomed to))
                    (and (memq (plist-get request :command) '(cycle pane)) 'pane))
             unzoomed nil)))
    (list :unzoomed unzoomed
          :left (and (or (memq kind '(window pane split))
                         (and closing (emacsvox-terminal--tmux-pane-closed-p prior from (car to))))
                     t))))

(defun emacsvox-terminal--mux-read-level (old before views request now)
  "Read the control at one level of VIEWS in response to REQUEST at NOW.
OLD and BEFORE are the previous active and complete displays at this level."
  (let ((prior (plist-get old :mux-control)))
    (if (eq (or (plist-get request :tool) (plist-get prior :tool)) 'screen)
        (emacsvox-terminal--gnu-screen-view views before (or prior (plist-get request :control)) request now)
      (emacsvox-terminal--tmux-view old before views request))))

(defun emacsvox-terminal--mux-inner-view (old before views request parents now)
  "Check VIEWS inside PARENTS against OLD and BEFORE following REQUEST at NOW.
Keep the full display for explicit review.  Only a confirmed control
can replace the active view, even when it temporarily covers a bar."
  (let* ((new (plist-get views :active))
         (raw (or (plist-get views :outer) new)))
    (if-let* ((new) (before)
              ((equal (plist-get raw :size) (plist-get before :size)))
              ((equal (plist-get raw :generation) (plist-get before :generation)))
              (previous (emacsvox-terminal--mux-inside before parents))
              (current (emacsvox-terminal--mux-inside raw parents)))
        (let* ((prior (plist-get old :mux-control))
               (metadata (plist-get before :mux-control))
               (continued (equal parents (plist-get prior :parents)))
               (local-old (if continued old (emacsvox-terminal--active-screen previous)))
               (local-before (if continued
                                 (plist-put (copy-sequence previous) :mux-control (plist-get metadata :local))
                               previous))
               (notice (emacsvox-terminal--tmux-window-notice local-before current))
               (local (emacsvox-terminal--mux-read-level
                       local-old local-before
                       (list :active (emacsvox-terminal--active-screen current) :outer current)
                       request now))
               (result (plist-get local :active))
               (geometry (plist-get (plist-get local :outer) :mux-control)))
          (if-let* ((control
                     (or (plist-get result :mux-control)
                         (and notice (eq (plist-get request :tool) 'tmux)
                              (list :tool 'tmux :kind 'notice :notice notice :text (nth 2 notice)
                                    :window (nth 1 notice) :row (car notice)
                                    :origin (or (plist-get request :origin) (plist-get prior :origin)))))))
              (emacsvox-terminal--control-views
               raw (plist-put (copy-sequence control) :parents parents)
               (list :tool (plist-get control :tool) :kind (plist-get control :kind)
                     :parents parents
                     :local (or geometry (list :row (car notice) :window (nth 1 notice)))))
            (if-let* ((status (plist-get result :screen-notice)))
                (emacsvox-terminal--with-view-property views :screen-notice status)
              views)))
      ;; Never retry the inner request in a different pane.
      (plist-put (copy-sequence views) :drop-request t))))

(defun emacsvox-terminal--mux-prompt-hint (control)
  "Keep just enough of CONTROL to recognise a prompt after an overlay.
Never retain the covered field, question text or application rows."
  (cond
   ((plist-get control :hint) control)
   ((or (plist-get control :field) (eq (plist-get control :kind) 'confirm))
    (append '(:hint t)
            (cl-loop for key in '(:tool :kind :target :parent :origin :parents :window :row :covered)
                     for value = (plist-get control key)
                     when value append (list key value))))))

(defun emacsvox-terminal--mux-resume (views before covered now)
  "Recheck COVERED in VIEWS after an enclosing command or prompt at NOW.
BEFORE is the previous full display.  A redisplay may leave the inner
control in place.  A prompt that was hidden must be recognised anew."
  (let* ((view (plist-get views :active))
         (control (plist-get view :mux-control))
         (raw (or (plist-get views :outer) view))
         (parents (plist-get covered :parents)))
    (cond
     (control
      (if-let* ((hint (emacsvox-terminal--mux-prompt-hint covered)))
          (emacsvox-terminal--with-view-property views :mux-control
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
             (candidate (emacsvox-terminal--mux-inner-view
                         (list :mux-control covered)
                         (plist-put (copy-sequence previous) :mux-control metadata)
                         views nil parents now))
             (current (plist-get (plist-get candidate :active) :mux-control)))
        (if (eq (plist-get current :kind) (plist-get covered :kind)) candidate views))))))

(defun emacsvox-terminal--mux-view (old before views request now)
  "Resolve VIEWS at NOW against OLD and the preceding full display BEFORE.
Only the level receiving REQUEST can claim a response to its key."
  (let* ((prior (plist-get old :mux-control))
         (parents (plist-get (or request prior) :parents))
         (covered (if (< (length parents) (length (plist-get prior :parents)))
                      prior (plist-get prior :covered)))
         (result (if parents
                     (emacsvox-terminal--mux-inner-view old before views request parents now)
                   (emacsvox-terminal--mux-read-level
                    (if (plist-get prior :parents) (emacsvox-terminal--active-screen before) old)
                    before views request now))))
    (if (and (plist-get result :active) covered)
        (emacsvox-terminal--mux-resume result before covered now)
      result)))

(defun emacsvox-terminal--mux-feedback (origin view outer unchanged request serial)
  "Describe the response to REQUEST in the window path that owns it.
ORIGIN is the complete path.  Localise VIEW and OUTER for a nested
reader, then identify the program on entry and numbered window
changes.  SERIAL identifies this update.  UNCHANGED distinguishes a
request from a visible result."
  (let* ((visible (plist-get view :mux-control))
         (parents (plist-get (or request visible) :parents))
         (control (and (equal parents (plist-get visible :parents)) visible))
         (raw (and parents (emacsvox-terminal--mux-inside (or outer view) parents)))
         (path (if raw (nthcdr (length parents) origin) origin))
         (local (cond
                 ;; An outer command may leave a question open inside
                 ;; its pane.  Only the enclosing layout can answer it.
                 ((and visible (not control))
                  (emacsvox-terminal--active-screen
                   (plist-put (copy-sequence (or raw outer)) :mux-control nil)))
                 ((and raw (not control))
                  (let ((active (emacsvox-terminal--active-screen raw)))
                    (if-let* ((notice (plist-get view :screen-notice)))
                        (plist-put active :screen-notice notice)
                      active)))
                 (t view)))
         (feedback (funcall (if (eq (caaar path) 'screen)
                                #'emacsvox-terminal--gnu-screen-feedback
                              #'emacsvox-terminal--tmux-feedback)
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
             (or entry (and window (or (cdr origin) (cdr (emacsvox-terminal--window-locations view outer)))))
             (not (string-prefix-p name text)))
        (cons (car feedback) (cons (concat name ". " text) (cddr feedback)))
      feedback)))

(defun emacsvox-terminal--mux-position-p (reason &optional include-notices)
  "Whether REASON reports a position or, with INCLUDE-NOTICES, a window notice."
  (or (memq reason '(tmux-position screen-position))
      (and include-notices (eq reason 'tmux-window-notice))))

(defun emacsvox-terminal--mux-explanation (reason)
  "Explain REASON without window titles, field contents or application text."
  (pcase reason
    ('tmux-position "tmux position selected for speech")
    ('tmux-question "tmux question selected for speech")
    ('tmux-cancelled "tmux cancellation selected for speech")
    ('tmux-control "tmux control selected for speech")
    ('tmux-request "tmux request sent, result unconfirmed")
    ('tmux-window-notice "tmux window notice selected for speech")
    ('screen-position "GNU Screen position selected for speech")
    ('screen-question "GNU Screen question selected for speech")
    ('screen-cancelled "GNU Screen cancellation selected for speech")
    ('screen-control "GNU Screen control selected for speech")
    ('screen-request "GNU Screen request sent, result unconfirmed")))

(defun emacsvox-terminal--mux-control-label (control)
  "Identify CONTROL without including its contents."
  (or (plist-get control :title) (plist-get control :heading)
      (pcase (plist-get control :kind)
        ('confirm "Question") ('numbers "Pane numbers") ('clock "Clock")
        ('blank "Empty region") ('notice "Message")
        (_ "Control"))))

(defun emacsvox-terminal--mux-describe (control)
  "Return text or rows for explicit review of CONTROL."
  (if (eq (plist-get control :tool) 'screen)
      (emacsvox-terminal--gnu-screen-describe control)
    (plist-get control :text)))

(defun emacsvox-terminal--mux-review-placement (control)
  "Choose the window and initial row for frozen review of CONTROL.
Keep Screen at its current width.  Start a page at its first visible
row, counting offsets from all enclosing regions."
  (when (eq (plist-get control :tool) 'screen)
    (list :same-window t
          :row (when-let* (((memq (plist-get control :kind) '(help license)))
                           (bounds (nth 2 (car (plist-get control :origin)))))
                 (+ (car bounds)
                    (cl-loop for parent in (plist-get control :parents) sum (car (nth 2 parent))))))))

(provide 'emacsvox-terminal-mux)
;;; emacsvox-terminal-mux.el ends here

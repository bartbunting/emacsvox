;;; emacsvox-settings-integrations.el --- Integration settings discovery -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Emacsvox contributors
;; Maintainer: Emacsvox contributors
;; Keywords: accessibility, multimedia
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
;; Discover actual integration options and invoke existing source controls.
;;; Code:
(require 'emacsvox-settings)
(declare-function emacsvox-agent-shell--session-buffer "emacsvox-agent-shell" (&optional buffer))
(declare-function emacsvox-agent-shell--set-session-speech-level "emacsvox-agent-shell" (shell-buffer level))
(declare-function emacsvox-agent-shell-select-speech-level "emacsvox-agent-shell" ())
(declare-function emacsvox-agent-shell--cancel-background-pending-speech "emacsvox-agent-shell" ())
(declare-function emacsvox-terminal--control-buffer "emacsvox-terminal-commands" ())
(declare-function emacsvox-terminal--buffer-p "emacsvox-terminal-session" ())
(declare-function emacsvox-terminal--profile-reader "emacsvox-terminal-registry" (&optional profile))
(declare-function emacsvox-terminal--profile-choices "emacsvox-terminal-catalogue" ())
(declare-function emacsvox-terminal--set-application-profile "emacsvox-terminal-interaction" (choice))
(declare-function emacsvox-terminal--set-alternate-policy "emacsvox-terminal-transition" (kind value))
(declare-function emacsvox-terminal--set-progress-policy "emacsvox-terminal-commands" (kind value))
(defvar emacsvox-terminal--generation)
(defvar emacsvox-terminal--profile-scope)
(declare-function emacsvox-eww-shr-outline-toggle "emacsvox-eww" ())
(defvar emacsvox-eww-masquerade)
(defvar outline-search-function)
(defvar outline-regexp)
(defvar outline-level)

(defconst emacsvox-settings-integrations--menus
  '((notmuch . emacsvox-settings-integrations--notmuch)
    (eww . emacsvox-settings-integrations--eww)
    (org . emacsvox-settings-integrations--org)
    (markdown . emacsvox-settings-integrations--markdown)
    (info . emacsvox-settings-integrations--info)
    (corfu . emacsvox-settings-integrations--corfu)
    (agent . emacsvox-settings-integrations--agent)
    (comint . emacsvox-settings-integrations--comint)
    (eat . emacsvox-settings-integrations--eat))
  "Focused Transient prefixes for converted integrations.")

;;;###autoload
(defun emacsvox-settings-for-buffer ()
  "Open Emacsvox settings for the current buffer.
Use its focused integration menu when available, otherwise general buffer
settings.  Changes retain the scope shown by each control."
  (interactive)
  (let* ((context (emacsvox-aural-menu--capture nil))
         (kind (let ((transient--prefix
                      (transient-prefix :command 'emacsvox-settings-integrations
                                        :scope context)))
                 (emacsvox-settings-integrations--kind)))
         (menu (alist-get kind emacsvox-settings-integrations--menus)))
    (setq transient--stack nil)
    (transient-setup (or menu 'emacsvox-settings-buffer) nil nil :scope context)))

(defconst emacsvox-settings-integrations--catalogue
  '((comint "Shell/comint" comint emacsvox-comint nil)
    (agent "Agent Shell" agent-shell emacsvox-agent-shell emacsvox-agent-shell)
    (eat "Term, EAT and Ghostel terminals" (term eat ghostel) emacsvox-terminal-commands emacsvox-terminal)
    (org "Org tables" org emacsvox-org emacsvox-org)
    (markdown "Markdown reading" markdown-mode emacsvox-markdown emacsvox)
    (info "Info reading" info emacsvox-info emacsvox-info)
    (notmuch "Notmuch mail" notmuch emacsvox-notmuch emacsvox-notmuch)
    (corfu "Corfu completion" corfu emacsvox-corfu emacsvox-corfu)
    (vertico "Vertico completion" vertico emacsvox-vertico emacsvox-vertico)
    (eww "EWW browser" eww emacsvox-eww emacsvox-eww))
  "Integration ID, label, package or packages, speech feature and Custom group.
For a shared menu, loading any listed package makes the entry available.
A nil group denotes a focused menu with buffer-only controls.")
(defun emacsvox-settings-integrations--loaded-p (kind)
  "Whether KIND's underlying package has already been loaded."
  (when-let* ((entry (assq kind emacsvox-settings-integrations--catalogue)))
    (seq-some #'featurep (ensure-list (nth 2 entry)))))
(defun emacsvox-settings-integrations--kind ()
  "Identify the integration belonging to the captured buffer."
  (with-current-buffer (emacsvox-aural-menu--source (emacsvox-aural-menu--context))
    (let ((kind
           (cond ((derived-mode-p 'agent-shell-mode 'agent-shell-viewport-view-mode
                           'agent-shell-viewport-edit-mode) 'agent)
          ((or (derived-mode-p 'emacsvox-terminal-review-mode)
               (and (fboundp 'emacsvox-terminal--buffer-p)
                    (emacsvox-terminal--buffer-p))) 'eat)
          ((derived-mode-p 'comint-mode) 'comint)
          ((derived-mode-p 'org-mode) 'org)
          ((derived-mode-p 'markdown-mode 'gfm-mode) 'markdown)
          ((derived-mode-p 'Info-mode) 'info)
          ((derived-mode-p 'notmuch-hello-mode 'notmuch-search-mode 'notmuch-show-mode 'notmuch-tree-mode) 'notmuch)
          ((derived-mode-p 'eww-mode) 'eww))))
      (and (emacsvox-settings-integrations--loaded-p kind) kind))))
(defun emacsvox-settings-integrations--open (kind suffix)
  "Open KIND's focused menu or Custom group, returning to SUFFIX."
  (let ((entry (assq kind emacsvox-settings-integrations--catalogue)))
    (unless entry (user-error "No integration settings group for this buffer"))
    (unless (emacsvox-settings-integrations--loaded-p kind)
      (user-error "Open %s before changing its settings" (nth 1 entry)))
    (require (nth 3 entry))
    (if-let* ((menu (alist-get kind emacsvox-settings-integrations--menus)))
        (transient-setup
         menu nil nil
         :scope (plist-put (copy-sequence (emacsvox-aural-menu--context))
                           :integration-return suffix))
      (emacsvox-settings--custom (nth 4 entry) suffix))))
(defun emacsvox-settings-integrations--current ()
  "Open settings for the captured buffer's integration."
  (interactive)
  (emacsvox-settings-integrations--open (emacsvox-settings-integrations--kind)
                                       'emacsvox-settings-integrations--current))
(defun emacsvox-settings-integrations--all ()
  "Choose a loaded integration's speech settings without loading other packages."
  (interactive)
  (condition-case nil
      (let* ((choices (mapcar (lambda (entry) (cons (nth 1 entry) (car entry)))
                             (cl-remove-if-not
                              (lambda (entry) (emacsvox-settings-integrations--loaded-p (car entry)))
                              emacsvox-settings-integrations--catalogue)))
             (_ (unless choices (user-error "No supported integration is loaded")))
             (kind (cdr (assoc (completing-read "Integration settings: " choices nil t) choices))))
        (emacsvox-settings-integrations--open kind 'emacsvox-settings-integrations--all))
    (quit (emacsvox-settings-integrations--return 'emacsvox-settings-integrations--all))))

(defun emacsvox-settings-integrations--return (suffix)
  "Restore the parent at SUFFIX, or announce the buffer when closing directly."
  (if (transient--stack-pop)
      (progn
        (transient--show)
        (when-let* ((object (cl-find suffix transient--suffixes
                                    :key (lambda (item) (oref item command)))))
          (with-selected-window transient--window
            (transient--goto-button object))))
    (emacsvox-transient--submit-text
     (emacsvox-transient--buffer-summary)
     (emacsvox-transient--menu-facts 'back 'command-menu-closed)
     'state-change 'close-object)))
(defun emacsvox-settings-integrations--comint-back ()
  "Return from Comint settings to the originating menu entry."
  (interactive)
  (emacsvox-settings-integrations--return
   (or (plist-get (emacsvox-aural-menu--context) :integration-return)
       'emacsvox-settings-search)))
(defun emacsvox-settings-integrations--control-label ()
  "Describe the source integration's existing local speech control."
  (pcase (emacsvox-settings-integrations--kind)
    ('agent "Choose this Agent Shell session's speech level")
    ('eat "Toggle this terminal's foreground speech")
    ('comint "Toggle this buffer's automatic output speech")
    (_ "Local speech control unavailable for this buffer")))
(defun emacsvox-settings-integrations--control-p ()
  "Whether the captured integration provides a local speech control."
  (memq (emacsvox-settings-integrations--kind) '(agent eat comint)))
(defun emacsvox-settings-integrations--group-p ()
  "Whether the captured integration has an inventoried settings entry."
  (assq (emacsvox-settings-integrations--kind) emacsvox-settings-integrations--catalogue))
(defun emacsvox-settings-integrations--current-label ()
  "Describe the settings entry or explain how to choose another integration."
  (if (emacsvox-settings-integrations--group-p)
      "This integration's settings"
    "No settings for this buffer; use a to choose an integration"))
(defun emacsvox-settings-integrations--control ()
  "Run the existing local control in the captured buffer, without saving."
  (interactive)
  (let ((command (pcase (emacsvox-settings-integrations--kind)
                   ('agent 'emacsvox-agent-shell-select-speech-level)
                   ('eat 'emacsvox-terminal-toggle-autospeak)
                   ('comint 'emacsvox-toggle-comint-autospeak))))
    (unless (and command (fboundp command))
      (user-error "The source integration's speech control is unavailable"))
    (with-current-buffer (emacsvox-aural-menu--source (emacsvox-aural-menu--context))
      ;; These commands interpret prefixes differently; this entry is local.
      (let ((current-prefix-arg nil)) (call-interactively command)))))

(defun emacsvox-settings-integrations--comint-p ()
  "Whether the captured buffer supports ordinary Comint speech controls."
  (eq (emacsvox-settings-integrations--kind) 'comint))
(defun emacsvox-settings-integrations--comint-label (variable label)
  "Describe Comint VARIABLE with LABEL in the captured buffer."
  (if (not (emacsvox-settings-integrations--comint-p))
      (concat label ": open from a shell or Comint buffer")
    (require 'emacsvox-comint)
    (format "%s: %s" label
            (if (buffer-local-value variable
                   (emacsvox-aural-menu--source (emacsvox-aural-menu--context)))
                "on" "off"))))
(defun emacsvox-settings-integrations--comint-toggle (command)
  "Run Comint COMMAND locally in the captured buffer."
  (unless (emacsvox-settings-integrations--comint-p)
    (user-error "Open these controls from a shell or Comint buffer"))
  (require 'emacsvox-comint)
  (with-current-buffer (emacsvox-aural-menu--source (emacsvox-aural-menu--context))
    (let ((current-prefix-arg nil)) (call-interactively command))))
(defun emacsvox-settings-integrations--comint-autospeak ()
  "Toggle automatic output speech only in the captured Comint buffer."
  (interactive)
  (emacsvox-settings-integrations--comint-toggle 'emacsvox-toggle-comint-autospeak))
(defun emacsvox-settings-integrations--comint-monitor ()
  "Toggle background output monitoring only in the captured Comint buffer."
  (interactive)
  (emacsvox-settings-integrations--comint-toggle 'emacsvox-toggle-comint-output-monitor))

(transient-define-prefix emacsvox-settings-integrations--comint ()
  "Control output speech for the captured Comint buffer without saving defaults."
  ["Shell/comint: this buffer, temporary"
   ("s" (lambda () (emacsvox-settings-integrations--comint-label
                    'emacsvox-comint-autospeak "Automatic output speech"))
    emacsvox-settings-integrations--comint-autospeak
    :inapt-if-not emacsvox-settings-integrations--comint-p :transient t)
   ("b" (lambda () (emacsvox-settings-integrations--comint-label
                    'emacsvox-comint-output-monitor "Background monitoring (needs automatic speech)"))
    emacsvox-settings-integrations--comint-monitor
    :inapt-if-not emacsvox-settings-integrations--comint-p :transient t)]
  ["Finish"
   ("q" "Back" emacsvox-settings-integrations--comint-back :transient transient--do-replace)
   ("C-q" "Close menus" transient-quit-all)]
  (interactive)
  (transient-setup 'emacsvox-settings-integrations--comint nil nil
                   :scope (emacsvox-aural-menu--context)))

(defconst emacsvox-settings-integrations--eat-options
  '(emacsvox-terminal-autospeak emacsvox-terminal-monitor-background-output
    emacsvox-terminal-prompt-feedback emacsvox-terminal-verbosity emacsvox-terminal-running-output
    emacsvox-terminal-progress-feedback emacsvox-terminal-progress-interval)
  "Options saved for Term, EAT and Ghostel by the terminal menu's Save action.")
(defun emacsvox-settings-integrations--eat-source ()
  "Return the source terminal of the captured buffer or frozen review."
  (require 'emacsvox-terminal-commands)
  (with-current-buffer (emacsvox-aural-menu--source (emacsvox-aural-menu--context))
    (emacsvox-terminal--control-buffer)))
(defun emacsvox-settings-integrations--eat-p ()
  "Whether the captured source still owns a supported terminal."
  (and (eq (emacsvox-settings-integrations--kind) 'eat)
       (condition-case nil (emacsvox-settings-integrations--eat-source)
         (user-error nil))))
(defun emacsvox-settings-integrations--eat-label (variable label)
  "Describe terminal VARIABLE with LABEL, including its current value."
  (if (not (emacsvox-settings-integrations--eat-p))
      (concat label ". Open from a supported terminal or its review")
    (let* ((source (emacsvox-settings-integrations--eat-source))
           (value (buffer-local-value variable source)))
      (format "%s: %s" label
              (pcase value
                ('t "on") ('nil "off") ('earcon "ready cue")
                ('text "read prompt")
                ('groups "short groups") ('latest "latest line") ('all "all lines in order")
                ((pred integerp) (format "%d seconds" value))
                ((and 'automatic (guard (eq variable 'emacsvox-terminal--profile-choice)))
                 (concat "Automatic, using " (emacsvox-settings-integrations--eat-reader source)))
                ((guard (eq variable 'emacsvox-terminal--profile-choice))
                 (emacsvox-settings-integrations--eat-reader source))
                (_ value))))))
(defun emacsvox-settings-integrations--eat-reader (source)
  "Name the reader currently handling input in SOURCE."
  (with-current-buffer source
    (or (plist-get (emacsvox-terminal--profile-reader) :name) "Terminal")))
(defun emacsvox-settings-integrations--eat-call (command)
  "Run the local COMMAND in the captured terminal."
  (with-current-buffer (emacsvox-settings-integrations--eat-source)
    (let ((current-prefix-arg nil)
          (emacsvox-aural-submission-lane 'main)
          (emacsvox-aural-submission-delivery-policy 'replaceable)
          (emacsvox-aural-submission-replacement-key 'speaker)
          (emacsvox-aural-submission-interruption-policy 'lane))
      (call-interactively command))))
(defun emacsvox-settings-integrations--eat-autospeak ()
  "Turn automatic speech on or off for this terminal while it is selected."
  (interactive)
  (emacsvox-settings-integrations--eat-call 'emacsvox-terminal-toggle-autospeak))
(defun emacsvox-settings-integrations--eat-monitor ()
  "Turn background output cues and unread counts on or off for this terminal."
  (interactive)
  (emacsvox-settings-integrations--eat-call 'emacsvox-terminal-toggle-background-monitoring))
(defun emacsvox-settings-integrations--eat-editing ()
  "Choose typing, deletion, movement and Tab feedback in the Terminal profile.
Automatic follows shells, finder queries and visible dialogue fields
in recognised tmux and GNU Screen windows.  At a shell prompt, Up and
Down read the recalled command when it fits on the same row.  On also
permits verified edits in other layouts.  Direct applications and
output are independent.
Each process starts on Automatic.  Save defaults leaves this choice out."
  (interactive)
  (emacsvox-settings-integrations--terminal-choose 'editing))
(defun emacsvox-settings-integrations--eat-output ()
  "Choose shell replies, pages, controls and Git staging questions.
Automatic follows recognised tmux and GNU Screen windows in the
Terminal profile.  On also permits other layouts and an empty Return
in line mode at a recognised prompt.  Apps can imitate a shell.
With foreground speech on, both choices announce tmux pane and GNU
Screen region changes in every profile.  Switching windows includes
the number and visible name, which can contain private text.
Direct applications, including whiptail and dialog, still use foreground
speech at normal or verbose detail.  Each process starts on Automatic.
Save defaults omits this choice."
  (interactive)
  (emacsvox-settings-integrations--terminal-choose 'output))
(defconst emacsvox-settings-integrations--eat-choices
  '((profile emacsvox-terminal--profile-choice "Application profile"
             emacsvox-settings-integrations--eat-profile)
    (editing emacsvox-terminal--alternate-screen-editing "Editing on alternate screens"
             emacsvox-settings-integrations--eat-editing
             (automatic "Automatic, follow recognised tmux and Screen fields")
             (t "On, also follow verified edits in other layouts")
             (nil "Off, silence editing in alternate-screen windows"))
    (output emacsvox-terminal--alternate-screen-output "Output on alternate screens"
            emacsvox-settings-integrations--eat-output
            (automatic "Automatic, follow recognised tmux and Screen windows")
            (t "On, also allow other layouts and empty Return at a shell prompt")
            (nil "Off, keep direct applications and manual review"))
    (prompt emacsvox-terminal-prompt-feedback "Prompt feedback"
            emacsvox-settings-integrations--eat-prompt
            (earcon "Ready cue") (text "Read prompt") (silent "Silent"))
    (running emacsvox-terminal-running-output "Running output"
             emacsvox-settings-integrations--eat-running
             (groups "Short groups, read up to eight new lines at a time")
             (latest "Latest line, give occasional updates without a backlog")
             (all "All lines in order, speech can fall behind"))
    (progress emacsvox-terminal-progress-feedback "Progress feedback"
              emacsvox-settings-integrations--eat-progress
              (off "Off, use C-e q t to check progress")
              (milestones "Milestones, read advances of ten points and the final step to 100")
              (periodic "Periodic, read changes at the interval you choose")
              (detailed "Detailed, read changes up to twice a second"))
    (interval emacsvox-terminal-progress-interval "Periodic interval"
              emacsvox-settings-integrations--eat-interval
              (2 "2 seconds, frequent updates in Periodic mode")
              (5 "5 seconds, the default in Periodic mode")
              (10 "10 seconds, fewer updates in Periodic mode")
              (30 "30 seconds, occasional updates in Periodic mode"))
    (detail emacsvox-terminal-verbosity "Automatic feedback detail"
            emacsvox-settings-integrations--eat-detail
            (terse "Terse: retain routine output for review")
            (normal "Normal: bounded output and status")
            (verbose "Verbose: also title and directory changes")))
  "Terminal choice menus with kind, option, label, return command and value labels.")
(defun emacsvox-settings-integrations--eat-spec (kind)
  "Capture the available choices for KIND in the order shown this visit."
  (let ((spec (assq kind emacsvox-settings-integrations--eat-choices)))
    (if (eq kind 'profile)
        (append spec
                (mapcar (pcase-lambda (`(,value ,key ,name ,effect))
                          (list value (concat name ", " effect) key))
                        (emacsvox-terminal--profile-choices)))
      spec)))

(defun emacsvox-settings-integrations--eat-choice-spec ()
  "Return the choices captured when this terminal menu opened."
  (plist-get (emacsvox-aural-menu--context) :eat-choice))

(defun emacsvox-settings-integrations--eat-choice-key (spec index)
  "Return the stable key for INDEX in SPEC, using list order for ordinary settings."
  (or (nth 2 (nth index (nthcdr 4 spec))) (number-to-string (1+ index))))

(defun emacsvox-settings-integrations--eat-choice-label (index)
  "Describe choice INDEX, including whether it is the current terminal value."
  (let* ((spec (emacsvox-settings-integrations--eat-choice-spec))
         (choice (nth index (nthcdr 4 spec)))
         (source (emacsvox-settings-integrations--eat-source))
         (selected (eq (car choice) (buffer-local-value (nth 1 spec) source))))
    (concat (cadr choice)
            (when (and selected (eq (car spec) 'profile) (eq (car choice) 'automatic))
              (concat ", using " (emacsvox-settings-integrations--eat-reader source)))
            (when selected ", selected"))))
(defun emacsvox-settings-integrations--terminal-choose (kind &optional context)
  "Open KIND's choices for CONTEXT or the terminal in the current menu."
  (let* ((context (copy-sequence (or context (emacsvox-aural-menu--context))))
         (spec (emacsvox-settings-integrations--eat-spec kind))
         (source (with-current-buffer (emacsvox-aural-menu--source context)
                   (emacsvox-terminal--control-buffer)))
         (value (buffer-local-value (nth 1 spec) source))
         (index (or (seq-position (nthcdr 4 spec) value
                                 (lambda (choice selected) (eq (car choice) selected))) 0)))
    (when (memq kind '(profile editing output))
      (with-current-buffer source
        (setq context (plist-put context :eat-generation emacsvox-terminal--generation)
              context (plist-put context :eat-profile-scope emacsvox-terminal--profile-scope))))
    (transient-setup
     'emacsvox-settings-integrations--eat-choice nil nil
     :scope (plist-put context :eat-choice spec))
    (transient--show)
    (with-selected-window transient--window
      (transient--goto-button
       (cl-find (emacsvox-settings-integrations--eat-choice-key spec index)
                transient--suffixes :key (lambda (item) (oref item key)) :test #'equal)))
    (emacsvox-transient--speak-button)))
(defun emacsvox-settings-integrations--eat-profile ()
  "Choose speech for the application running in this terminal, including over SSH."
  (interactive)
  (emacsvox-settings-integrations--terminal-choose 'profile))
(defun emacsvox-settings-integrations--eat-detail ()
  "Choose how much automatic terminal output to hear."
  (interactive)
  (emacsvox-settings-integrations--terminal-choose 'detail))
(defun emacsvox-settings-integrations--eat-running ()
  "Choose how to read new lines while a command runs in this terminal.
Use foreground speech at normal or verbose detail.  Recognised tmux
and GNU Screen windows also need alternate-screen output.  Even All
lines has a safety limit on large bursts.  Progress feedback controls
percentages separately.  Save defaults includes this choice."
  (interactive)
  (emacsvox-settings-integrations--terminal-choose 'running))
(defun emacsvox-settings-integrations--eat-progress ()
  "Choose how often to hear percentages in this terminal.
Use foreground speech at normal or verbose detail.  In tmux and GNU
Screen you also need alternate-screen output.  Milestones waits at
least 1.5 seconds between updates.  Periodic uses the interval under i.
Off leaves C-e q t, questions and results available.  Save defaults
includes this choice and the interval."
  (interactive)
  (emacsvox-settings-integrations--terminal-choose 'progress))
(defun emacsvox-settings-integrations--eat-interval ()
  "Choose the minimum time between updates in Periodic mode.
This interval affects only this terminal until you save defaults.
The first positive reading can speak immediately.  Later updates
give the latest changed percentage.  Choose Periodic under g to use it."
  (interactive)
  (emacsvox-settings-integrations--terminal-choose 'interval))
(defun emacsvox-settings-integrations--eat-prompt ()
  "Choose a cue, text or silence for ready prompts in this terminal.
With foreground speech on, this covers shell integration, the prompt
after clear and recognised Python and psql prompts.  Read prompt can
speak the database name.  Inside tmux and GNU Screen, enable output
on alternate screens to hear these prompts."
  (interactive)
  (emacsvox-settings-integrations--terminal-choose 'prompt))
(defun emacsvox-settings-integrations--eat-choice-back ()
  "Return without changing the terminal choice."
  (interactive)
  (emacsvox-settings-integrations--return
   (nth 3 (emacsvox-settings-integrations--eat-choice-spec))))
(defun emacsvox-settings-integrations--eat-choice-apply (index)
  "Apply choice INDEX locally and return to its parent control."
  (let* ((spec (emacsvox-settings-integrations--eat-choice-spec))
         (value (car (nth index (nthcdr 4 spec))))
         label prompt)
    (with-current-buffer (emacsvox-settings-integrations--eat-source)
      (let ((context (emacsvox-aural-menu--context)))
        (when (and (memq (car spec) '(profile editing output))
                   (/= emacsvox-terminal--generation (plist-get context :eat-generation)))
          (user-error "The terminal session has ended"))
        (pcase (car spec)
          ('profile
           (unless (= emacsvox-terminal--profile-scope (plist-get context :eat-profile-scope))
             (user-error "The active pane or application has changed. Open the profile menu again"))
           (setq prompt (emacsvox-terminal--set-application-profile value)))
          ((or 'editing 'output) (emacsvox-terminal--set-alternate-policy (car spec) value))
          ((or 'progress 'interval) (emacsvox-terminal--set-progress-policy (car spec) value))
          (_ (set (make-local-variable (nth 1 spec)) value)))))
    (setq label (emacsvox-settings-integrations--eat-label (nth 1 spec) (nth 2 spec)))
    (emacsvox-settings-integrations--return (nth 3 spec))
    (emacsvox-settings-integrations--say (if prompt (concat label ". " prompt) label))))
(defun emacsvox-settings-integrations--eat-choice-children (_children)
  "Build the terminal choices with a separate action and Help for each value."
  (let* ((spec (emacsvox-settings-integrations--eat-choice-spec))
         (details (documentation (nth 3 spec))))
    (transient-parse-suffixes
     'emacsvox-settings-integrations--eat-choice
     (cl-loop for choice in (nthcdr 4 spec)
              for index from 0
              collect
              (let ((position index)
                    (help (concat (cadr choice) ".\n" details)))
                (list (emacsvox-settings-integrations--eat-choice-key spec position)
                      (emacsvox-settings-integrations--eat-choice-label position)
                      (lambda () (:documentation help) (interactive)
                        (emacsvox-settings-integrations--eat-choice-apply position))
                      :transient 'transient--do-replace))))))

(transient-define-prefix emacsvox-settings-integrations--eat-choice ()
  "Choose an option. Enter applies it and q cancels."
  [:description (lambda () (nth 2 (emacsvox-settings-integrations--eat-choice-spec)))
   :class transient-column :setup-children emacsvox-settings-integrations--eat-choice-children]
  ["Finish"
   ("q" "Cancel" emacsvox-settings-integrations--eat-choice-back :transient transient--do-replace)
   ("C-q" "Close menus" transient-quit-all)]
  (interactive)
  (transient-setup 'emacsvox-settings-integrations--eat-choice nil nil
                   :scope (emacsvox-aural-menu--context)))

(defun emacsvox-settings-integrations--eat-save ()
  "Save speech defaults for Term, EAT and Ghostel.
New terminals inherit speech, monitoring, prompts, detail, running
output, progress feedback and the periodic interval.  Existing terminals
keep their local overrides.  The profile and alternate-screen choices
stay local.  Term also honours its own autospeak default."
  (interactive)
  (let* ((source (emacsvox-settings-integrations--eat-source))
         (values (mapcar (lambda (option) (cons option (buffer-local-value option source)))
                         emacsvox-settings-integrations--eat-options)))
    (dolist (entry values) (customize-save-variable (car entry) (cdr entry))))
  (emacsvox-transient--submit-text
   "Saved speech defaults for Term, EAT and Ghostel. Local overrides stay in effect"
   (emacsvox-transient--menu-facts 'eat-defaults 'command-menu-value-changed)
   'state-change 'save-object))
(defun emacsvox-settings-integrations--eat-custom ()
  "Open shared terminal options in Customize and return here."
  (interactive)
  (require 'emacsvox-terminal-commands)
  (emacsvox-settings--custom 'emacsvox-terminal 'emacsvox-settings-integrations--eat-custom))
(defun emacsvox-settings-integrations--eat-back ()
  "Return from terminal settings to the originating menu entry."
  (interactive)
  (emacsvox-settings-integrations--return
   (or (plist-get (emacsvox-aural-menu--context) :integration-return)
       'emacsvox-settings-search)))

(transient-define-prefix emacsvox-settings-integrations--eat ()
  "Control the captured terminal and save defaults on request."
  ["Term, EAT and Ghostel, captured terminal, local changes"
   ("s" (lambda () (emacsvox-settings-integrations--eat-label
                    'emacsvox-terminal-autospeak "Automatic foreground speech"))
    emacsvox-settings-integrations--eat-autospeak
    :inapt-if-not emacsvox-settings-integrations--eat-p :transient t)
   ("b" (lambda () (emacsvox-settings-integrations--eat-label
                    'emacsvox-terminal-monitor-background-output "Background cues and unread count"))
    emacsvox-settings-integrations--eat-monitor
    :inapt-if-not emacsvox-settings-integrations--eat-p :transient t)
   ("p" (lambda () (emacsvox-settings-integrations--eat-label
                    'emacsvox-terminal-prompt-feedback "Prompt feedback"))
    emacsvox-settings-integrations--eat-prompt
    :inapt-if-not emacsvox-settings-integrations--eat-p :transient transient--do-suspend)
   ("d" (lambda () (emacsvox-settings-integrations--eat-label
                    'emacsvox-terminal-verbosity "Automatic feedback detail"))
    emacsvox-settings-integrations--eat-detail
    :inapt-if-not emacsvox-settings-integrations--eat-p :transient transient--do-suspend)
   ("r" (lambda () (emacsvox-settings-integrations--eat-label
                    'emacsvox-terminal-running-output "Running output"))
    emacsvox-settings-integrations--eat-running
    :inapt-if-not emacsvox-settings-integrations--eat-p :transient transient--do-suspend)
   ("g" (lambda () (emacsvox-settings-integrations--eat-label
                    'emacsvox-terminal-progress-feedback "Progress feedback"))
    emacsvox-settings-integrations--eat-progress
    :inapt-if-not emacsvox-settings-integrations--eat-p :transient transient--do-suspend)
   ("i" (lambda () (emacsvox-settings-integrations--eat-label
                    'emacsvox-terminal-progress-interval "Periodic interval"))
    emacsvox-settings-integrations--eat-interval
    :inapt-if-not emacsvox-settings-integrations--eat-p :transient transient--do-suspend)
   ("a" (lambda () (emacsvox-settings-integrations--eat-label
                    'emacsvox-terminal--profile-choice "Application profile"))
    emacsvox-settings-integrations--eat-profile
    :inapt-if-not emacsvox-settings-integrations--eat-p :transient transient--do-suspend)
   ("t" (lambda () (emacsvox-settings-integrations--eat-label
                    'emacsvox-terminal--alternate-screen-editing "Editing on alternate screens"))
    emacsvox-settings-integrations--eat-editing
    :inapt-if-not emacsvox-settings-integrations--eat-p :transient transient--do-suspend)
   ("o" (lambda () (emacsvox-settings-integrations--eat-label
                    'emacsvox-terminal--alternate-screen-output "Output on alternate screens"))
    emacsvox-settings-integrations--eat-output
    :inapt-if-not emacsvox-settings-integrations--eat-p :transient transient--do-suspend)]
  ["Defaults and advanced settings"
   ("c" "Line and boundary cues, including Vim words (global)" emacsvox-aural-menu-line-cues
    :transient transient--do-stack)
   ("w" "Save speech defaults for Term, EAT and Ghostel" emacsvox-settings-integrations--eat-save
    :inapt-if-not emacsvox-settings-integrations--eat-p :transient t)
   ("A" "Advanced terminal settings (Customize)" emacsvox-settings-integrations--eat-custom
    :transient transient--do-suspend)]
  ["Finish"
   ("q" "Back" emacsvox-settings-integrations--eat-back :transient transient--do-replace)
   ("C-q" "Close menus" transient-quit-all)]
  (interactive)
  (transient-setup 'emacsvox-settings-integrations--eat nil nil
                   :scope (emacsvox-aural-menu--context)))

(defconst emacsvox-settings-integrations--options
  '((emacsvox-settings-integrations--notmuch-completion emacsvox-notmuch
     emacsvox-notmuch-search-completion-style "Search completion" ((adaptive . "adaptive") (summary . "count only") (cue . "cue only") (silent . "silent")))
    (emacsvox-settings-integrations--notmuch-field-characters emacsvox-notmuch
     emacsvox-notmuch-automatic-field-character-limit "Per-field characters" nil 100 "no character limit")
    (emacsvox-settings-integrations--notmuch-field-bytes emacsvox-notmuch
     emacsvox-notmuch-automatic-field-byte-limit "Per-field UTF-8 bytes" nil 100 "no byte limit")
    (emacsvox-settings-integrations--notmuch-total-characters emacsvox-notmuch
     emacsvox-notmuch-automatic-total-character-limit "Total characters" nil 100 "no character limit")
    (emacsvox-settings-integrations--notmuch-total-bytes emacsvox-notmuch
     emacsvox-notmuch-automatic-total-byte-limit "Total UTF-8 bytes" nil 100 "no byte limit")
    (emacsvox-settings-integrations--eww-autospeak emacsvox-eww
     emacsvox-eww-autospeak "Section navigation autospeak" ((t . "on") (nil . "off")))
    (emacsvox-settings-integrations--eww-images emacsvox-eww
     emacsvox-eww-inhibit-images "Suppress images (next rendering)" ((t . "on") (nil . "off")))
    (emacsvox-settings-integrations--markdown-auto emacsvox-markdown
     emacsvox-markdown-auto-reading-mode "Reading mode in new buffers" ((t . "on") (nil . "off")))
    (emacsvox-settings-integrations--info-chunk emacsvox-info
     emacsvox-info-select-node-speak-chunk "Read when entering a node"
     ((screenfull . "screenful from point") (node . "entire node")))
    (emacsvox-settings-integrations--corfu-input emacsvox-corfu
     emacsvox-corfu-input-feedback "Input label"
     ((speech . "speech") (earcon . "earcon") (both . "both")))
    (emacsvox-settings-integrations--org-feedback emacsvox-org
     emacsvox-org-table-after-movement-function "After moving in a table"
     ((emacsvox-org-table-speak-current-element . "cell")
      (emacsvox-org-table-speak-column-header . "column header")
      (emacsvox-org-table-speak-row-header . "row header")
      (emacsvox-org-table-speak-column-header-and-element . "column header and cell")
      (emacsvox-org-table-speak-row-header-and-element . "row header and cell")
      (emacsvox-org-table-speak-both-headers-and-element . "both headers and cell")))
    (emacsvox-settings-integrations--agent-foreground emacsvox-agent-shell
     emacsvox-agent-shell-foreground-speech-level "Foreground speech"
     ((full . "full") (response . "responses") (notify . "notifications") (quiet . "quiet")))
    (emacsvox-settings-integrations--agent-input emacsvox-agent-shell
     emacsvox-agent-shell-input-activation "Input activation"
     ((automatic . "automatic") (explicit . "explicit")))
    (emacsvox-settings-integrations--agent-input-feedback emacsvox-agent-shell
     emacsvox-agent-shell-input-state-feedback "Input state feedback"
     ((speech . "speech") (earcon . "earcon") (both . "both")))
    (emacsvox-settings-integrations--agent-background emacsvox-agent-shell
     emacsvox-agent-shell-background-speech-level "Background speech"
     ((full . "full") (response . "responses") (notify . "notifications") (quiet . "quiet")))
    (emacsvox-settings-integrations--agent-thoughts emacsvox-agent-shell
     emacsvox-agent-shell-speak-thought-process "Thought feedback"
     ((icon . "cue") (speak . "speak") (nil . "silent")))
    (emacsvox-settings-integrations--agent-tools emacsvox-agent-shell
     emacsvox-agent-shell-tool-output-verbosity "Tool output"
     ((summary . "summary") (status . "status cues") (full . "full")))
    (emacsvox-settings-integrations--agent-permissions emacsvox-agent-shell
     emacsvox-agent-shell-speak-permissions "Speak permission requests" ((t . "on") (nil . "off")))
    (emacsvox-settings-integrations--agent-calls emacsvox-agent-shell
     emacsvox-agent-shell-speak-tool-calls "Announce tool calls" ((t . "on") (nil . "off")))
    (emacsvox-settings-integrations--agent-processing emacsvox-agent-shell
     emacsvox-agent-shell-signal-processing "Processing start and finish cues" ((t . "on") (nil . "off")))
    (emacsvox-settings-integrations--agent-automatic-limit emacsvox-agent-shell
     emacsvox-agent-shell-automatic-content-max-characters "Automatic content characters" nil 100 "complete content")
    (emacsvox-settings-integrations--agent-line-limit emacsvox-agent-shell
     emacsvox-agent-shell-line-speech-max-characters "Line navigation characters" nil 100 "core long-line policy")
    (emacsvox-settings-integrations--agent-block-limit emacsvox-agent-shell
     emacsvox-agent-shell-block-navigation-max-characters "Block navigation characters" nil 100 "complete body"))
  "Global controls: command, feature, option, label, choices, step and nil label.
Choices are value/label pairs.
Numeric controls accept positive integers or none.")
(defun emacsvox-settings-integrations--option (command)
  "Return the global control owned by COMMAND, loading its option definitions."
  (let ((entry (assq command emacsvox-settings-integrations--options)))
    (unless entry (user-error "Select a settings control first"))
    (require (nth 1 entry))
    entry))
(defun emacsvox-settings-integrations--label (command)
  "Describe COMMAND's global default, preserving custom values."
  (let* ((entry (emacsvox-settings-integrations--option command))
         (value (default-value (nth 2 entry))))
    (format "%s: %s" (nth 3 entry)
            (or (cdr (assoc value (nth 4 entry)))
                (and (null value) (nth 6 entry))
                (format "%s" value)))))
(defun emacsvox-settings-integrations--say (text)
  "Speak interruptible settings feedback TEXT."
  (emacsvox-transient--submit-text text
   (emacsvox-transient--menu-facts 'integration-setting 'command-menu-value-changed)
   'state-change 'select-object))
(defun emacsvox-settings-integrations--read-limit (prompt initial)
  "Read a limit with PROMPT and INITIAL, retaining the invoking control."
  (emacsvox-transient--read #'read-string prompt initial))
(defun emacsvox-settings-integrations--edit (command &optional delta)
  "Change COMMAND's global option, optionally adjusting its number by DELTA."
  (emacsvox-aural-menu--source (emacsvox-aural-menu--context))
  (let* ((entry (emacsvox-settings-integrations--option command))
         (option (nth 2 entry)) (old (default-value option))
         (choices (nth 4 entry))
         (value
          (if choices
              (car (or (cadr (member (assoc old choices) choices)) (car choices)))
            (if delta (max 1 (+ (or old 0) (* delta (nth 5 entry))))
              (let ((input (emacsvox-settings-integrations--read-limit (format "%s (positive integer or none): " (nth 3 entry))
                                        (if old (number-to-string old) "none"))))
                (cond ((equal (downcase (string-trim input)) "none") nil)
                      ((string-match-p "\\`[0-9]+\\'" input) (string-to-number input))
                      (t (user-error "Enter a positive integer or none"))))))))
    (when (and (not choices) value (<= value 0))
      (user-error "Enter a positive integer or none"))
    (emacsvox-settings-integrations--set-option entry value)))
(defun emacsvox-settings-integrations--set-option (entry value)
  "Apply ENTRY's global VALUE with its existing lifecycle and speech feedback."
  (emacsvox-aural-menu--source (emacsvox-aural-menu--context))
  (let ((option (nth 2 entry)))
    (customize-set-variable option value)
    ;; Preserve the lifecycle used by the existing background-level command.
    (when (and (eq option 'emacsvox-agent-shell-background-speech-level)
               (memq value '(notify quiet)))
      (emacsvox-agent-shell--cancel-background-pending-speech))
    (emacsvox-settings-integrations--say
     (emacsvox-settings-integrations--label (car entry)))))
(defun emacsvox-settings-integrations--adjust (direction)
  "Adjust the selected numeric integration control in DIRECTION."
  (let* ((command (with-selected-window (emacsvox-transient--navigation-window)
                    (when-let* ((button (button-at (point))))
                      (oref (button-get button 'button-data) command))))
         (entry (assq command emacsvox-settings-integrations--options)))
    (unless (nth 5 entry) (user-error "Select a numeric control first"))
    (emacsvox-settings-integrations--edit command direction)))
(defun emacsvox-settings-integrations--decrease ()
  "Decrease the selected integration limit." (interactive)
  (emacsvox-settings-integrations--adjust -1))
(defun emacsvox-settings-integrations--increase ()
  "Increase the selected integration limit." (interactive)
  (emacsvox-settings-integrations--adjust 1))
(defun emacsvox-settings-integrations--number-bindings (map)
  "Add shifted-arrow adjustment to focused integration MAP."
  (when (and transient--prefix
             (memq (oref transient--prefix command)
                   '(emacsvox-settings-integrations--agent emacsvox-settings-integrations--notmuch)))
    (keymap-set map "S-<left>" #'emacsvox-settings-integrations--decrease)
    (keymap-set map "S-<right>" #'emacsvox-settings-integrations--increase))
  map)
(advice-add 'transient--make-transient-map :filter-return
            #'emacsvox-settings-integrations--number-bindings)
(define-key transient-predicate-map [emacsvox-settings-integrations--decrease] #'transient--do-stay)
(define-key transient-predicate-map [emacsvox-settings-integrations--increase] #'transient--do-stay)
(defun emacsvox-settings-integrations--save-options (feature)
  "Save FEATURE's displayed global controls through Customize."
  (emacsvox-aural-menu--source (emacsvox-aural-menu--context))
  (require feature)
  (dolist (entry emacsvox-settings-integrations--options)
    (when (eq feature (nth 1 entry))
      (customize-save-variable (nth 2 entry) (default-value (nth 2 entry)))))
  (emacsvox-settings-integrations--say "Saved displayed global defaults"))
(defun emacsvox-settings-integrations--back ()
  "Return to the originating integration entry, or close a direct menu."
  (interactive)
  (emacsvox-settings-integrations--return
   (or (plist-get (emacsvox-aural-menu--context) :integration-return)
       'emacsvox-settings-search)))

(defun emacsvox-settings-integrations--choice-entry-for (command)
  "Return COMMAND's choice control with concise explanations of its values."
  (let* ((session (eq command 'emacsvox-settings-integrations--agent-session))
         (entry (cond
                 (session
                  (list command 'emacsvox-agent-shell 'emacsvox-agent-shell-speech-level
                        "Session speech" nil))
                 ((memq command '(emacsvox-settings-integrations--eww-outline
                                  emacsvox-settings-integrations--eww-identity))
                  (emacsvox-settings-integrations--eww-choice-entry command))
                 (t (copy-tree (emacsvox-settings-integrations--option command)))))
         (levels '((full . "Full: responses and configured thought, plan and tool feedback")
                   (response . "Responses: responses and completion feedback")
                   (notify . "Notifications: completion only")
                   (quiet . "Quiet: suppress routine feedback; permissions and errors remain separate"))))
    (setf (nth 4 entry)
          (if session
              (cons '(auto . "Auto: follow foreground and background defaults") levels)
            (pcase (nth 2 entry)
              ((or 'emacsvox-agent-shell-foreground-speech-level
                   'emacsvox-agent-shell-background-speech-level) levels)
              ('emacsvox-agent-shell-speak-thought-process
               '((icon . "Cue: a sound without reading thoughts")
                 (speak . "Speak: read thought content") (nil . "Silent: no thought feedback")))
              ('emacsvox-agent-shell-tool-output-verbosity
               '((summary . "Summary: tool status and title")
                 (status . "Status cues: sounds when tools start and finish")
                 (full . "Full: read tool output within the reading limits")))
              ('emacsvox-org-table-after-movement-function
               '((emacsvox-org-table-speak-current-element . "Cell: read the cell contents")
                 (emacsvox-org-table-speak-column-header . "Column header: read the heading only")
                 (emacsvox-org-table-speak-row-header . "Row header: read the first column only")
                 (emacsvox-org-table-speak-column-header-and-element . "Column and cell: read the heading then the cell")
                 (emacsvox-org-table-speak-row-header-and-element . "Row and cell: read the first column then the cell")
                 (emacsvox-org-table-speak-both-headers-and-element . "Both headers and cell: read row, column, then cell")))
              ('emacsvox-notmuch-search-completion-style
               '((adaptive . "Adaptive: read a result in an untouched focused search; otherwise count only")
                 (summary . "Count only: announce the number of results")
                 (cue . "Cue only: signal successful completion with a sound")
                 (silent . "Silent: suppress successful completion feedback; failures remain audible")))
              ('emacsvox-info-select-node-speak-chunk
               '((screenfull . "Screenful: read about one window height from point")
                 (node . "Entire node: read all of the selected node")))
              ('emacsvox-corfu-input-feedback
               '((speech . "Speech, say Input before the text")
                 (earcon . "Earcon, replace Input with a sound when earcons are on")
                 (both . "Both, play the sound and say Input")))
              ('emacsvox-agent-shell-input-state-feedback
               '((speech . "Speech: say Editing or Browsing")
                 (earcon . "Earcon: play the editing or browsing sound")
                 (both . "Both: speak the state and play its sound")))
              ('emacsvox-agent-shell-input-activation
               '((automatic . "Automatic: type as soon as you reach the prompt")
                 (explicit . "Explicit: browse until you activate input")))
              (_ (nth 4 entry)))))
    entry))
(defun emacsvox-settings-integrations--choice-entry ()
  "Return the control whose choices are open."
  (emacsvox-settings-integrations--choice-entry-for
   (plist-get (emacsvox-aural-menu--context) :integration-choice)))
(defun emacsvox-settings-integrations--choice-value (entry)
  "Return ENTRY's current value in its session or global scope."
  (pcase (car entry)
    ('emacsvox-settings-integrations--agent-session
     (buffer-local-value (nth 2 entry) (emacsvox-settings-integrations--agent-source)))
    ('emacsvox-settings-integrations--eww-outline
     (buffer-local-value 'outline-search-function
                         (emacsvox-settings-integrations--eww-source)))
    ('emacsvox-settings-integrations--eww-identity
     (and (default-value 'emacsvox-eww-masquerade) t))
    (_ (default-value (nth 2 entry)))))
(defun emacsvox-settings-integrations--choice-label (index)
  "Describe choice INDEX and mark the current value."
  (let* ((entry (emacsvox-settings-integrations--choice-entry))
         (choice (nth index (nth 4 entry))))
    (concat (cdr choice)
            (when (equal (car choice) (emacsvox-settings-integrations--choice-value entry))
              ", selected"))))
(defun emacsvox-settings-integrations--choice-third-p ()
  "Whether the current control has a third choice."
  (nth 2 (nth 4 (emacsvox-settings-integrations--choice-entry))))
(defun emacsvox-settings-integrations--choice-fourth-p ()
  "Whether the current control has a fourth choice."
  (nth 3 (nth 4 (emacsvox-settings-integrations--choice-entry))))
(defun emacsvox-settings-integrations--choice-fifth-p ()
  "Whether the current control has a fifth choice."
  (nth 4 (nth 4 (emacsvox-settings-integrations--choice-entry))))
(defun emacsvox-settings-integrations--choice-sixth-p ()
  "Whether the current control has a sixth choice."
  (nth 5 (nth 4 (emacsvox-settings-integrations--choice-entry))))
(defun emacsvox-settings-integrations--choice-heading ()
  "Describe the current choice scope."
  (let ((entry (emacsvox-settings-integrations--choice-entry)))
    (concat (nth 3 entry)
            (pcase (car entry)
              ('emacsvox-settings-integrations--agent-session " (this session, temporary)")
              ('emacsvox-settings-integrations--eww-outline " (this EWW buffer, temporary)")
              ('emacsvox-settings-integrations--eww-identity " (Emacs URL default, temporary)")
              (_ " (global default)")))))
(defun emacsvox-settings-integrations--choose (command)
  "Open COMMAND's choices without applying or saving a value."
  (emacsvox-aural-menu--source (emacsvox-aural-menu--context))
  (let* ((entry (emacsvox-settings-integrations--choice-entry-for command))
         (index (or (seq-position (nth 4 entry) (emacsvox-settings-integrations--choice-value entry)
                                 (lambda (choice value) (equal (car choice) value))) 0)))
    (transient-setup
     'emacsvox-settings-integrations--choice nil nil
     :scope (plist-put (copy-sequence (emacsvox-aural-menu--context)) :integration-choice command))
    (transient--show)
    (with-selected-window transient--window
      (transient--goto-button
       (cl-find (nth index '(emacsvox-settings-integrations--choice-first
                            emacsvox-settings-integrations--choice-second
                            emacsvox-settings-integrations--choice-third
                            emacsvox-settings-integrations--choice-fourth
                            emacsvox-settings-integrations--choice-fifth
                            emacsvox-settings-integrations--choice-sixth))
                transient--suffixes :key (lambda (item) (oref item command)))))
    (emacsvox-transient--speak-button)))
(defun emacsvox-settings-integrations--choice-back ()
  "Cancel and return to the originating control."
  (interactive)
  (emacsvox-settings-integrations--return
   (car (emacsvox-settings-integrations--choice-entry))))
(defun emacsvox-settings-integrations--choice-apply (index)
  "Apply choice INDEX and return to the originating control."
  (emacsvox-aural-menu--source (emacsvox-aural-menu--context))
  (let* ((entry (emacsvox-settings-integrations--choice-entry))
         (value (car (nth index (nth 4 entry)))))
    (emacsvox-settings-integrations--return (car entry))
    (pcase (car entry)
      ('emacsvox-settings-integrations--agent-session
       (let ((emacsvox-aural-submission-lane 'main)
              (emacsvox-aural-submission-delivery-policy 'replaceable)
              (emacsvox-aural-submission-replacement-key 'speaker)
              (emacsvox-aural-submission-interruption-policy 'lane))
          (emacsvox-agent-shell--set-session-speech-level
           (emacsvox-settings-integrations--agent-source) value)))
      ((or 'emacsvox-settings-integrations--eww-outline
           'emacsvox-settings-integrations--eww-identity)
       (emacsvox-settings-integrations--eww-apply (car entry) value))
      (_ (emacsvox-settings-integrations--set-option entry value)))))
(defun emacsvox-settings-integrations--choice-help (object)
  "Explain choice OBJECT and its scope without applying it."
  (let* ((entry (emacsvox-settings-integrations--choice-entry))
         (choice (nth (1- (string-to-number (oref object key))) (nth 4 entry))))
    ;; Help recreates the menu on return.  Retain the browsed button, which
    ;; can differ from both the current value and the key requested for Help.
    (with-selected-window transient--window
      (when-let* ((button (button-at (point)))
                 (suffix (button-get button 'button-data)))
        (oset transient--prefix scope
              (plist-put (oref transient--prefix scope)
                         :integration-choice-help-key (oref suffix key)))))
    (with-help-window (help-buffer)
      (princ (emacsvox-settings-integrations--choice-heading))
      (princ "\n\n")
      (princ (cdr choice))
      (princ "\n\n")
      (princ (pcase (car entry)
               ('emacsvox-settings-integrations--agent-session
                "Selecting this value changes only the captured session. Auto follows the foreground and background defaults.")
               ('emacsvox-settings-integrations--eww-outline
                "Selecting this value changes outlining in the captured EWW buffer. It does not move point, reload the page, or change other buffers. The parent menu's w does not save this temporary choice.")
               ('emacsvox-settings-integrations--eww-identity
                "Selecting this value changes the HTTP identity default for Emacs URL requests, including requests outside EWW. EWW link following explicitly uses browser identity regardless of this default. It does not reload pages. The parent menu's w does not save this session choice.")
               (_ "Selecting this value changes the global default. Use w in the parent menu to save it for future sessions.")))
      (princ "\n\n")
      (princ
       (pcase (nth 2 entry)
         ('outline-search-function
          "SHR-aware outlining uses the rendered HTML structure. Native outlining uses Emacsvox's text pattern for list markers. EWW's existing 0 command remains available.")
         ('emacsvox-eww-masquerade
          "Browser identity sends the existing emacsvox-eww-masquerade-as header. Emacs identity sends URL/Emacs. This changes identification, not browser capabilities or authentication.")
         ('emacsvox-org-table-after-movement-function
          "This controls speech after moving between Org table cells. Column headers come from the first row; row headers come from the first column. Buffer-local settings take precedence over this global default.")
         ('emacsvox-info-select-node-speak-chunk
          "This controls automatic speech after interactive Info node navigation. Screenful starts at point and uses the window height; it is not restricted to the visible text. Changing this default does not read the current node. Buffer-local settings take precedence.")
         ('emacsvox-corfu-input-feedback
          "When no candidate is selected, Return keeps your input. This choice changes only the Input label wherever you use Corfu, including Shell. You still hear the text, completion count and opening suggestion. Earcon and Both use the corfu-input cue. With auditory icons off you hear Input. Buffer-local settings take precedence.")
         ('emacsvox-agent-shell-input-state-feedback
          "This controls feedback when activating inline editing or returning to browsing. Editing uses agent-input-on; browsing uses agent-input-off. The bundled sounds are 08-pop-and-collapse-on and 08-pop-and-collapse-off. With Earcon or Both selected, moving out of input plays the browsing sound without replacing destination speech. Movement within input keeps editing active. Earcons require auditory icons to be enabled. Submission confirmations and prompt reading remain separate. The global default applies immediately; buffer-local overrides take precedence.")
         ('emacsvox-agent-shell-input-activation
          "Automatic preserves ordinary inline prompt editing. Explicit keeps navigation letters active at the prompt: RET there or C-c i starts editing; C-c e returns to browsing and preserves your draft. Leaving input or submitting it also returns to browsing. The choice applies to existing and new shells; buffer-local overrides take precedence. Dedicated viewport editors keep normal editing. Browse mode protects the draft from typing and ordinary paste; incoming output and inserted source context can still arrive.")
         ('emacsvox-notmuch-search-completion-style
          "This controls successful asynchronous searches. Adaptive can read the selected result while results arrive, then announce the final count. After another command or leaving the search, it announces only a count. Counts normally use the notification stream; refresh feedback uses the primary stream and can be interrupted. Failures remain audible in every style.")
         ((or 'emacsvox-agent-shell-speak-thought-process
              'emacsvox-agent-shell-tool-output-verbosity)
          "The session speech level must allow this kind of feedback.")
         (_ "Permissions and errors remain controlled separately."))))
    (pop-to-buffer (help-buffer))
    (emacsvox-transient--submit-text
     (emacsvox-aural-source-substring (point-min) (point-max))
     (emacsvox-transient--menu-facts 'help 'command-menu-suspended)
     'inspection 'help)))
(defun emacsvox-settings-integrations--choice-restore-help-focus (&rest _)
  "Restore the browsed choice once after returning from its Help."
  (when (and transient--prefix (window-live-p transient--window)
             (eq (oref transient--prefix command) 'emacsvox-settings-integrations--choice))
    (when-let* ((key (plist-get (oref transient--prefix scope) :integration-choice-help-key)))
      (oset transient--prefix scope
            (plist-put (oref transient--prefix scope) :integration-choice-help-key nil))
      (with-selected-window transient--window
        (transient--goto-button
         (cl-find key transient--suffixes :key (lambda (item) (oref item key)) :test #'equal))))))
(advice-add 'transient--show :after
            #'emacsvox-settings-integrations--choice-restore-help-focus)
(defun emacsvox-settings-integrations--choice-first ()
  "Apply this choice." (interactive)
  (emacsvox-settings-integrations--choice-apply 0))
(defun emacsvox-settings-integrations--choice-second ()
  "Apply this choice." (interactive)
  (emacsvox-settings-integrations--choice-apply 1))
(defun emacsvox-settings-integrations--choice-third ()
  "Apply this choice." (interactive)
  (emacsvox-settings-integrations--choice-apply 2))
(defun emacsvox-settings-integrations--choice-fourth ()
  "Apply this choice." (interactive)
  (emacsvox-settings-integrations--choice-apply 3))
(defun emacsvox-settings-integrations--choice-fifth ()
  "Apply this choice." (interactive)
  (emacsvox-settings-integrations--choice-apply 4))
(defun emacsvox-settings-integrations--choice-sixth ()
  "Apply this choice." (interactive)
  (emacsvox-settings-integrations--choice-apply 5))
(transient-define-prefix emacsvox-settings-integrations--choice ()
  "Choose an option; Enter applies it and q cancels."
  [:description emacsvox-settings-integrations--choice-heading
   ("1" (lambda () (emacsvox-settings-integrations--choice-label 0))
    emacsvox-settings-integrations--choice-first
    :show-help emacsvox-settings-integrations--choice-help :transient transient--do-replace)
   ("2" (lambda () (emacsvox-settings-integrations--choice-label 1))
    emacsvox-settings-integrations--choice-second
    :show-help emacsvox-settings-integrations--choice-help :transient transient--do-replace)
   ("3" (lambda () (emacsvox-settings-integrations--choice-label 2))
    emacsvox-settings-integrations--choice-third
    :if emacsvox-settings-integrations--choice-third-p
    :show-help emacsvox-settings-integrations--choice-help :transient transient--do-replace)
   ("4" (lambda () (emacsvox-settings-integrations--choice-label 3))
    emacsvox-settings-integrations--choice-fourth
    :show-help emacsvox-settings-integrations--choice-help
    :if emacsvox-settings-integrations--choice-fourth-p :transient transient--do-replace)
   ("5" (lambda () (emacsvox-settings-integrations--choice-label 4))
    emacsvox-settings-integrations--choice-fifth
    :show-help emacsvox-settings-integrations--choice-help
    :if emacsvox-settings-integrations--choice-fifth-p :transient transient--do-replace)
   ("6" (lambda () (emacsvox-settings-integrations--choice-label 5))
    emacsvox-settings-integrations--choice-sixth
    :show-help emacsvox-settings-integrations--choice-help
    :if emacsvox-settings-integrations--choice-sixth-p :transient transient--do-replace)]
  ["Finish"
   ("q" "Cancel" emacsvox-settings-integrations--choice-back :transient transient--do-replace)
   ("C-q" "Close menus" transient-quit-all)]
  (interactive)
  (transient-setup 'emacsvox-settings-integrations--choice nil nil
                   :scope (emacsvox-aural-menu--context)))

(defun emacsvox-settings-integrations--agent-source ()
  "Resolve the captured Agent Shell session or viewport without creating one."
  (require 'emacsvox-agent-shell)
  (emacsvox-agent-shell--session-buffer
   (emacsvox-aural-menu--source (emacsvox-aural-menu--context))))
(defun emacsvox-settings-integrations--agent-p ()
  "Whether the captured buffer owns an Agent Shell session."
  (condition-case nil (emacsvox-settings-integrations--agent-source) (user-error nil)))
(defun emacsvox-settings-integrations--agent-session-label ()
  "Describe the current session override, separate from global defaults."
  (if (emacsvox-settings-integrations--agent-p)
      (format "Session speech: %s"
              (buffer-local-value 'emacsvox-agent-shell-speech-level
                                  (emacsvox-settings-integrations--agent-source)))
    "Session speech: open from Agent Shell or its viewport"))
(defun emacsvox-settings-integrations--agent-session ()
  "Override automatic speech for this session; Auto follows focus defaults."
  (interactive)
  (emacsvox-settings-integrations--choose 'emacsvox-settings-integrations--agent-session))
(defun emacsvox-settings-integrations--agent-save ()
  "Save these global defaults for future sessions; exclude the session override."
  (interactive)
  (emacsvox-settings-integrations--save-options 'emacsvox-agent-shell))
(defun emacsvox-settings-integrations--agent-custom ()
  "Edit additional Agent Shell options in Customize, with its own Save action."
  (interactive)
  (require 'emacsvox-agent-shell)
  (emacsvox-settings--custom 'emacsvox-agent-shell 'emacsvox-settings-integrations--agent-custom))

(defun emacsvox-settings-integrations--agent-foreground ()
  "Choose automatic feedback for focused sessions using Auto." (interactive)
  (emacsvox-settings-integrations--choose 'emacsvox-settings-integrations--agent-foreground))

(defun emacsvox-settings-integrations--agent-background ()
  "Choose automatic feedback for unfocused sessions using Auto." (interactive)
  (emacsvox-settings-integrations--choose 'emacsvox-settings-integrations--agent-background))

(defun emacsvox-settings-integrations--agent-thoughts ()
  "Choose thought speech or cues when the session speech level allows thoughts." (interactive)
  (emacsvox-settings-integrations--choose 'emacsvox-settings-integrations--agent-thoughts))

(defun emacsvox-settings-integrations--agent-tools ()
  "Choose tool feedback when the session speech level allows tool output." (interactive)
  (emacsvox-settings-integrations--choose 'emacsvox-settings-integrations--agent-tools))

(defun emacsvox-settings-integrations--agent-permissions ()
  "Speak permission requests as soon as they arrive." (interactive)
  (emacsvox-settings-integrations--edit 'emacsvox-settings-integrations--agent-permissions))

(defun emacsvox-settings-integrations--agent-calls ()
  "Announce tool calls when the session speech level allows tool feedback." (interactive)
  (emacsvox-settings-integrations--edit 'emacsvox-settings-integrations--agent-calls))

(defun emacsvox-settings-integrations--agent-processing ()
  "Signal processing start and completion, subject to the session speech level." (interactive)
  (emacsvox-settings-integrations--edit 'emacsvox-settings-integrations--agent-processing))

(defun emacsvox-settings-integrations--agent-automatic-limit ()
  "Limit automatic speech. Shift arrows change the limit by 100 characters.
Explicit response inspection stays complete. A short request cue can
exceed a very small limit so you can find a pending decision.
Enter a positive character count or none for complete automatic content.
Provider-controlled permission fields and tool labels remain concise." (interactive)
  (emacsvox-settings-integrations--edit 'emacsvox-settings-integrations--agent-automatic-limit))

(defun emacsvox-settings-integrations--agent-line-limit ()
  "Set the line speech limit; Shift arrows change it by 100 characters.
Limit long-line navigation speech and announce the omitted count.
Enter a positive character count or none to use the core long-line policy.
Explicit response and block-reading commands remain complete." (interactive)
  (emacsvox-settings-integrations--edit 'emacsvox-settings-integrations--agent-line-limit))

(defun emacsvox-settings-integrations--agent-block-limit ()
  "Set the block speech limit; Shift arrows change it by 100 characters.
Limit the body read after block navigation; block labels stay concise.
Enter a positive character count or none for the complete body." (interactive)
  (emacsvox-settings-integrations--edit 'emacsvox-settings-integrations--agent-block-limit))

(defun emacsvox-settings-integrations--agent-input ()
  "Choose automatic or explicit activation of the inline Agent Shell prompt.
Apply to existing and new shells, preserving local overrides and drafts.
Explicit uses RET at the prompt or C-c i to edit, and C-c e to browse.
Viewport editors retain normal editing. Use w to save for future sessions."
  (interactive)
  (emacsvox-settings-integrations--choose 'emacsvox-settings-integrations--agent-input))

(defun emacsvox-settings-integrations--agent-input-feedback ()
  "Choose speech, an earcon, or both for inline Editing and Browsing feedback.
Editing uses agent-input-on and Browsing uses agent-input-off.  Earcons
require auditory icons.  With Earcon or Both, leaving input plays the
browsing sound and preserves destination speech.  Submission confirmations
remain separate.  The global default applies immediately.  Local overrides
take precedence.  Use w to save."
  (interactive)
  (emacsvox-settings-integrations--choose 'emacsvox-settings-integrations--agent-input-feedback))

(defun emacsvox-settings-integrations--agent-status-labels ()
  "Edit global words spoken for rendered Agent Shell status icons.
Only speech copies change; visual icons remain unchanged. Removing an entry
leaves its icon to the speech server. Customize has separate Apply and Save
actions; q returns here. The menu's w does not save this option."
  (interactive)
  (require 'emacsvox-agent-shell)
  (emacsvox-settings-integrations--custom-option
   'emacsvox-agent-shell-status-speech-labels 'emacsvox-settings-integrations--agent-status-labels))

(defun emacsvox-settings-integrations--agent-speech-delay ()
  "Edit the global delay for grouping out-of-turn Agent Shell messages.
The delay is in seconds and applies to unsolicited streaming messages only.
Normal submitted responses follow turn completion, not this timer.
Customize has separate Apply and Save actions; q returns here.
The menu's w does not save this option."
  (interactive)
  (require 'emacsvox-agent-shell)
  (emacsvox-settings-integrations--custom-option
   'emacsvox-agent-shell-speech-delay 'emacsvox-settings-integrations--agent-speech-delay))

(transient-define-prefix emacsvox-settings-integrations--agent ()
  "Control Agent Shell speech, separating session overrides and global defaults."
  ["Captured session (temporary)"
   ("s" (lambda () (emacsvox-settings-integrations--agent-session-label))
    emacsvox-settings-integrations--agent-session
    :inapt-if-not emacsvox-settings-integrations--agent-p :transient transient--do-suspend)]
  ["Global speech defaults; w saves"
   ("f" (lambda () (emacsvox-settings-integrations--label 'emacsvox-settings-integrations--agent-foreground))
    emacsvox-settings-integrations--agent-foreground :transient transient--do-suspend)
   ("b" (lambda () (emacsvox-settings-integrations--label 'emacsvox-settings-integrations--agent-background))
    emacsvox-settings-integrations--agent-background :transient transient--do-suspend)
   ("t" (lambda () (emacsvox-settings-integrations--label 'emacsvox-settings-integrations--agent-thoughts))
    emacsvox-settings-integrations--agent-thoughts :transient transient--do-suspend)
   ("o" (lambda () (emacsvox-settings-integrations--label 'emacsvox-settings-integrations--agent-tools))
    emacsvox-settings-integrations--agent-tools :transient transient--do-suspend)
   ("p" (lambda () (emacsvox-settings-integrations--label 'emacsvox-settings-integrations--agent-permissions))
    emacsvox-settings-integrations--agent-permissions :transient t)
   ("c" (lambda () (emacsvox-settings-integrations--label 'emacsvox-settings-integrations--agent-calls))
    emacsvox-settings-integrations--agent-calls :transient t)
   ("l" (lambda () (emacsvox-settings-integrations--label 'emacsvox-settings-integrations--agent-processing))
    emacsvox-settings-integrations--agent-processing :transient t)
  ]
  ["Shared structured reading"
   ("T" "Tables: reading, navigation and scoped defaults" emacsvox-table-settings :transient transient--do-stack)
   ("Y" "Trees and diagrams, levels and connections" emacsvox-tree-settings :transient transient--do-stack)]
  ["Global input preferences; w saves"
   ("i" (lambda () (emacsvox-settings-integrations--label 'emacsvox-settings-integrations--agent-input))
    emacsvox-settings-integrations--agent-input :transient transient--do-suspend)
   ("e" (lambda () (emacsvox-settings-integrations--label 'emacsvox-settings-integrations--agent-input-feedback))
    emacsvox-settings-integrations--agent-input-feedback :transient transient--do-suspend)]
  ["Global reading limits"
   ("a" (lambda () (emacsvox-settings-integrations--label 'emacsvox-settings-integrations--agent-automatic-limit))
    emacsvox-settings-integrations--agent-automatic-limit :transient t)
   ("n" (lambda () (emacsvox-settings-integrations--label 'emacsvox-settings-integrations--agent-line-limit))
    emacsvox-settings-integrations--agent-line-limit :transient t)
   ("k" (lambda () (emacsvox-settings-integrations--label 'emacsvox-settings-integrations--agent-block-limit))
    emacsvox-settings-integrations--agent-block-limit :transient t)
  ]
  ["Defaults and advanced settings"
   ("x" "Status icon spoken labels (separate Save)" emacsvox-settings-integrations--agent-status-labels :transient transient--do-suspend)
   ("d" "Out-of-turn speech delay (separate Save)" emacsvox-settings-integrations--agent-speech-delay :transient transient--do-suspend)
   ("w" "Save displayed global defaults" emacsvox-settings-integrations--agent-save :transient t)
   ("A" "Advanced Agent Shell settings (Customize)" emacsvox-settings-integrations--agent-custom :transient transient--do-suspend)]
  ["Finish"
   ("q" "Back" emacsvox-settings-integrations--back :transient transient--do-replace)
   ("C-q" "Close menus" transient-quit-all)]
  (interactive)
  (transient-setup 'emacsvox-settings-integrations--agent nil nil :scope (emacsvox-aural-menu--context)))

(defun emacsvox-settings-integrations--org-feedback ()
  "Choose what to read after moving between Org table cells.
Change the global default; buffer-local settings still take precedence."
  (interactive)
  (emacsvox-settings-integrations--choose 'emacsvox-settings-integrations--org-feedback))
(defun emacsvox-settings-integrations--org-save ()
  "Save global table feedback for future sessions; preserve local overrides."
  (interactive)
  (emacsvox-settings-integrations--save-options 'emacsvox-org))
(defun emacsvox-settings-integrations--org-tables ()
  "Edit Org table layout and behavior in Customize, with its own Save action."
  (interactive)
  (require 'org-table)
  (emacsvox-settings--custom 'org-table 'emacsvox-settings-integrations--org-tables))
(defun emacsvox-settings-integrations--org-custom ()
  "Edit additional Org speech options in Customize, with its own Save action."
  (interactive)
  (require 'emacsvox-org)
  (emacsvox-settings--custom 'emacsvox-org 'emacsvox-settings-integrations--org-custom))
(transient-define-prefix emacsvox-settings-integrations--org ()
  "Choose Org table feedback and reach its structured settings."
  ["Org table feedback (global); w saves"
   ("c" (lambda () (emacsvox-settings-integrations--label 'emacsvox-settings-integrations--org-feedback))
    emacsvox-settings-integrations--org-feedback :transient transient--do-suspend)]
  ["Shared table reading"
   ("T" "Tables: reading, navigation and scoped defaults" emacsvox-table-settings :transient transient--do-stack)]
  ["Structured and advanced settings"
   ("t" "Org table options (Customize)" emacsvox-settings-integrations--org-tables :transient transient--do-suspend)
   ("A" "Advanced Emacsvox Org settings (Customize)" emacsvox-settings-integrations--org-custom :transient transient--do-suspend)]
  ["Save"
   ("w" "Save table feedback default" emacsvox-settings-integrations--org-save :transient t)]
  ["Finish"
   ("q" "Back" emacsvox-settings-integrations--back :transient transient--do-replace)
   ("C-q" "Close menus" transient-quit-all)]
  (interactive)
  (transient-setup 'emacsvox-settings-integrations--org nil nil :scope (emacsvox-aural-menu--context)))

(defun emacsvox-settings-integrations--markdown-auto ()
  "Toggle automatic reading mode for newly initialized Markdown buffers.
Reading mode removes literal markup from speech while retaining voice cues.
This changes the global default without switching existing buffers. Use
`emacsvox-markdown-reading-mode' to switch the current buffer. Local overrides
take precedence. Use w to save the default for future sessions."
  (interactive)
  (emacsvox-settings-integrations--edit 'emacsvox-settings-integrations--markdown-auto))
(defun emacsvox-settings-integrations--markdown-save ()
  "Save automatic Markdown reading mode for future sessions.
Existing buffers keep their current reading mode and local overrides."
  (interactive)
  (emacsvox-settings-integrations--save-options 'emacsvox-markdown))
(transient-define-prefix emacsvox-settings-integrations--markdown ()
  "Control automatic Markdown reading mode."
  ["Markdown default (global); w saves"
   ("r" (lambda () (emacsvox-settings-integrations--label 'emacsvox-settings-integrations--markdown-auto))
    emacsvox-settings-integrations--markdown-auto :transient t)
   ("w" "Save automatic reading default" emacsvox-settings-integrations--markdown-save :transient t)]
  ["Finish"
   ("q" "Back" emacsvox-settings-integrations--back :transient transient--do-replace)
   ("C-q" "Close menus" transient-quit-all)]
  (interactive)
  (transient-setup 'emacsvox-settings-integrations--markdown nil nil :scope (emacsvox-aural-menu--context)))

(defun emacsvox-settings-integrations--corfu-input ()
  "Choose how Corfu signals that no candidate is selected.
Say Input, play an earcon or do both. With auditory icons off you
hear Input. This global default keeps the text and count spoken.
Use w to save it for future sessions."
  (interactive)
  (emacsvox-settings-integrations--choose 'emacsvox-settings-integrations--corfu-input))
(defun emacsvox-settings-integrations--corfu-save ()
  "Save the global Corfu input label choice for future sessions.
Buffer-local overrides remain unchanged."
  (interactive)
  (emacsvox-settings-integrations--save-options 'emacsvox-corfu))
(transient-define-prefix emacsvox-settings-integrations--corfu ()
  "Control feedback when Corfu is on the input."
  ["Corfu completion (global default)"
   ("i" (lambda () (emacsvox-settings-integrations--label 'emacsvox-settings-integrations--corfu-input))
    emacsvox-settings-integrations--corfu-input :transient transient--do-suspend)
   ("w" "Save input label default" emacsvox-settings-integrations--corfu-save :transient t)]
  ["Finish"
   ("q" "Back" emacsvox-settings-integrations--back :transient transient--do-replace)
   ("C-q" "Close menus" transient-quit-all)]
  (interactive)
  (transient-setup 'emacsvox-settings-integrations--corfu nil nil :scope (emacsvox-aural-menu--context)))

(defun emacsvox-settings-integrations--info-chunk ()
  "Choose automatic speech after interactive Info node navigation.
Browse a screenful from point or the entire node without changing the default
until selecting a choice. Changing it does not read the current node.
Buffer-local overrides take precedence. Use w to save for future sessions."
  (interactive)
  (emacsvox-settings-integrations--choose 'emacsvox-settings-integrations--info-chunk))
(defun emacsvox-settings-integrations--info-save ()
  "Save the global Info node reading amount for future sessions.
Buffer-local overrides remain unchanged."
  (interactive)
  (emacsvox-settings-integrations--save-options 'emacsvox-info))
(transient-define-prefix emacsvox-settings-integrations--info ()
  "Control automatic speech when entering Info nodes."
  ["Info default (global); w saves"
   ("c" (lambda () (emacsvox-settings-integrations--label 'emacsvox-settings-integrations--info-chunk))
    emacsvox-settings-integrations--info-chunk :transient transient--do-suspend)
   ("w" "Save node reading default" emacsvox-settings-integrations--info-save :transient t)]
  ["Finish"
   ("q" "Back" emacsvox-settings-integrations--back :transient transient--do-replace)
   ("C-q" "Close menus" transient-quit-all)]
  (interactive)
  (transient-setup 'emacsvox-settings-integrations--info nil nil :scope (emacsvox-aural-menu--context)))

(defun emacsvox-settings-integrations--eww-source ()
  "Return the captured EWW buffer or explain its absence."
  (let ((source (emacsvox-aural-menu--source (emacsvox-aural-menu--context))))
    (unless (and (featurep 'eww)
                 (with-current-buffer source (derived-mode-p 'eww-mode)))
      (user-error "Open outline settings from an EWW page"))
    source))

(defun emacsvox-settings-integrations--eww-p ()
  "Whether the captured source is an EWW page."
  (condition-case nil (emacsvox-settings-integrations--eww-source) (user-error nil)))

(defun emacsvox-settings-integrations--eww-choice-entry (command)
  "Describe EWW session control COMMAND without changing its state."
  (unless (featurep 'eww) (user-error "Open EWW before changing its settings"))
  (require 'emacsvox-eww)
  (pcase command
    ('emacsvox-settings-integrations--eww-outline
     (list command 'emacsvox-eww 'outline-search-function "Page outlining"
           '((shr-outline-search . "SHR-aware: follow rendered HTML structure")
             (nil . "Native: follow text list markers"))))
    ('emacsvox-settings-integrations--eww-identity
     (list command 'emacsvox-eww 'emacsvox-eww-masquerade "HTTP identity default"
           '((t . "Browser: use the configured browser header")
             (nil . "Emacs: identify requests as URL/Emacs"))))))

(defun emacsvox-settings-integrations--eww-label (command)
  "Describe EWW session COMMAND, including unavailable or custom outlining."
  (if (and (eq command 'emacsvox-settings-integrations--eww-outline)
           (not (emacsvox-settings-integrations--eww-p)))
      "Page outlining: open from an EWW page"
    (let* ((entry (emacsvox-settings-integrations--eww-choice-entry command))
           (value (emacsvox-settings-integrations--choice-value entry)))
      (format "%s: %s" (nth 3 entry)
              (if (eq command 'emacsvox-settings-integrations--eww-outline)
                  (pcase value ('shr-outline-search "SHR-aware") ('nil "native") (_ "custom"))
                (if value "browser" "Emacs"))))))

(defun emacsvox-settings-integrations--eww-apply (command value)
  "Apply the selected EWW session VALUE for COMMAND and announce it once."
  (pcase command
    ('emacsvox-settings-integrations--eww-outline
     (with-current-buffer (emacsvox-settings-integrations--eww-source)
       (unless (eq outline-search-function value)
         (dolist (option '(outline-search-function outline-regexp outline-level))
           (make-local-variable option))
         (let ((emacsvox-use-icons nil))
           (ems-with-messages-silenced
            (when outline-search-function (emacsvox-eww-shr-outline-toggle))
            (when value (emacsvox-eww-shr-outline-toggle)))))))
    ('emacsvox-settings-integrations--eww-identity
     (set-default 'emacsvox-eww-masquerade value)))
  (emacsvox-settings-integrations--say
   (emacsvox-settings-integrations--eww-label command)))

(defun emacsvox-settings-integrations--eww-outline ()
  "Choose outlining for the captured EWW page without moving or reloading it.
SHR-aware outlining follows rendered HTML structure; native outlining follows
text list markers. Arrows browse without applying, Enter applies, and q cancels.
This buffer-only choice is temporary; the parent menu's w does not save it."
  (interactive)
  (emacsvox-settings-integrations--eww-source)
  (emacsvox-settings-integrations--choose 'emacsvox-settings-integrations--eww-outline))

(defun emacsvox-settings-integrations--eww-identity ()
  "Choose the HTTP identity default for Emacs URL requests in this session.
Browser uses the existing configured browser header; Emacs uses URL/Emacs.
This applies beyond EWW and does not reload pages or change authentication.
EWW link following explicitly uses browser identity regardless of this default.
Arrows browse without applying, Enter applies, and q cancels. The parent menu's
w saves only speech and image defaults, not this temporary identity choice."
  (interactive)
  (emacsvox-settings-integrations--choose 'emacsvox-settings-integrations--eww-identity))

(defun emacsvox-settings-integrations--eww-autospeak ()
  "Toggle global automatic speech during EWW section navigation."
  (interactive)
  (emacsvox-settings-integrations--edit 'emacsvox-settings-integrations--eww-autospeak))
(defun emacsvox-settings-integrations--eww-images ()
  "Toggle image suppression and apply it to subsequent SHR rendering."
  (interactive)
  (emacsvox-settings-integrations--edit 'emacsvox-settings-integrations--eww-images)
  ;; Match EWW speech setup without reloading a page or replacing local overrides.
  (set-default 'shr-inhibit-images (default-value 'emacsvox-eww-inhibit-images)))
(defun emacsvox-settings-integrations--eww-save ()
  "Save displayed EWW defaults through Customize."
  (interactive)
  (emacsvox-settings-integrations--save-options 'emacsvox-eww))
(defun emacsvox-settings-integrations--eww-custom ()
  "Open advanced EWW speech settings and return here."
  (interactive)
  (require 'emacsvox-eww)
  (emacsvox-settings--custom 'emacsvox-eww 'emacsvox-settings-integrations--eww-custom))
(transient-define-prefix emacsvox-settings-integrations--eww ()
  "Control EWW speech, images, page outlining, and session HTTP identity."
  ["EWW defaults (global); w saves"
   ("s" (lambda () (emacsvox-settings-integrations--label 'emacsvox-settings-integrations--eww-autospeak))
    emacsvox-settings-integrations--eww-autospeak :transient t)
   ("i" (lambda () (emacsvox-settings-integrations--label 'emacsvox-settings-integrations--eww-images))
    emacsvox-settings-integrations--eww-images :transient t)]
  ["Page outlining (captured buffer, temporary)"
   ("o" (lambda () (emacsvox-settings-integrations--eww-label 'emacsvox-settings-integrations--eww-outline))
    emacsvox-settings-integrations--eww-outline :inapt-if-not emacsvox-settings-integrations--eww-p :transient transient--do-suspend)]
  ["HTTP identity default (Emacs URL requests, temporary)"
   ("m" (lambda () (emacsvox-settings-integrations--eww-label 'emacsvox-settings-integrations--eww-identity))
    emacsvox-settings-integrations--eww-identity :transient transient--do-suspend)]
  ["Defaults and advanced settings"
   ("w" "Save displayed EWW defaults" emacsvox-settings-integrations--eww-save :transient t)
   ("A" "Advanced EWW settings (Customize)" emacsvox-settings-integrations--eww-custom :transient transient--do-suspend)]
  ["Finish"
   ("q" "Back" emacsvox-settings-integrations--back :transient transient--do-replace)
   ("C-q" "Close menus" transient-quit-all)]
  (interactive)
  (transient-setup 'emacsvox-settings-integrations--eww nil nil :scope (emacsvox-aural-menu--context)))

(defun emacsvox-settings-integrations--custom-option (option command)
  "Open the structured OPTION editor and return to menu COMMAND."
  (emacsvox-aural-menu--open-browser
   (lambda ()
     (customize-option option)
     (let ((buffer (window-buffer (selected-window))))
       (with-current-buffer buffer
         (use-local-map (copy-keymap (current-local-map)))
         (local-set-key (kbd "q") #'emacsvox-settings--custom-quit))
       buffer)) command))
(defun emacsvox-settings-integrations--notmuch-completion ()
  "Choose feedback for successful Notmuch searches; failures remain audible."
  (interactive)
  (emacsvox-settings-integrations--choose 'emacsvox-settings-integrations--notmuch-completion))
(defun emacsvox-settings-integrations--notmuch-field-characters ()
  "Set the per-field character limit; Shift arrows change it by 100.
Limit characters read from each automatic mail field.
Enter a positive count or none; total presentation limits still apply."
  (interactive)
  (emacsvox-settings-integrations--edit 'emacsvox-settings-integrations--notmuch-field-characters))
(defun emacsvox-settings-integrations--notmuch-field-bytes ()
  "Set the per-field UTF-8 byte limit; Shift arrows change it by 100.
Limit UTF-8 bytes prepared and read from each automatic mail field.
Enter a positive count or none; total presentation limits still apply."
  (interactive)
  (emacsvox-settings-integrations--edit 'emacsvox-settings-integrations--notmuch-field-bytes))
(defun emacsvox-settings-integrations--notmuch-total-characters ()
  "Set the total character limit; Shift arrows change it by 100.
Limit characters in automatic mail feedback, including truncation notices.
Enter a positive count or none; the byte limit still applies."
  (interactive)
  (emacsvox-settings-integrations--edit 'emacsvox-settings-integrations--notmuch-total-characters))
(defun emacsvox-settings-integrations--notmuch-total-bytes ()
  "Set the total UTF-8 byte limit; Shift arrows change it by 100.
Limit UTF-8 bytes in automatic mail feedback, including truncation notices.
Enter a positive count or none; the character limit still applies."
  (interactive)
  (emacsvox-settings-integrations--edit 'emacsvox-settings-integrations--notmuch-total-bytes))
(defun emacsvox-settings-integrations--notmuch-search-fields ()
  "Choose which search-result fields are spoken and their order.
The structured editor has its own Apply and Save actions."
  (interactive)
  (require 'emacsvox-notmuch)
  (emacsvox-settings-integrations--custom-option
   'emacsvox-notmuch-search-result-fields 'emacsvox-settings-integrations--notmuch-search-fields))
(defun emacsvox-settings-integrations--notmuch-show-fields ()
  "Choose which message fields are spoken and their order.
The structured editor has its own Apply and Save actions."
  (interactive)
  (require 'emacsvox-notmuch)
  (emacsvox-settings-integrations--custom-option
   'emacsvox-notmuch-show-message-fields 'emacsvox-settings-integrations--notmuch-show-fields))
(defun emacsvox-settings-integrations--notmuch-search-separator ()
  "Edit the global text separating spoken Notmuch search-result fields.
This changes speech, not displayed columns. Punctuation policy affects how
the separator sounds. Customize has separate Apply and Save actions;
q returns here. The menu's w does not save this option."
  (interactive)
  (require 'emacsvox-notmuch)
  (emacsvox-settings-integrations--custom-option
   'emacsvox-notmuch-search-field-separator 'emacsvox-settings-integrations--notmuch-search-separator))

(defun emacsvox-settings-integrations--notmuch-show-separator ()
  "Edit the global text separating spoken fields for a Notmuch message.
This changes speech, not displayed headers. Punctuation policy affects how
the separator sounds. Customize has separate Apply and Save actions;
q returns here. The menu's w does not save this option."
  (interactive)
  (require 'emacsvox-notmuch)
  (emacsvox-settings-integrations--custom-option
   'emacsvox-notmuch-show-field-separator 'emacsvox-settings-integrations--notmuch-show-separator))

(defun emacsvox-settings-integrations--notmuch-search-icons ()
  "Map search status tags to fallback sounds or silence instead of spoken tags.
Semantic status cues take precedence when enabled.
This editor has its own Save action."
  (interactive)
  (require 'emacsvox-notmuch)
  (emacsvox-settings-integrations--custom-option
   'emacsvox-notmuch-search-status-icons 'emacsvox-settings-integrations--notmuch-search-icons))
(defun emacsvox-settings-integrations--notmuch-show-icons ()
  "Map message status tags to fallback sounds or silence instead of spoken tags.
Semantic status cues take precedence when enabled.
This editor has its own Save action."
  (interactive)
  (require 'emacsvox-notmuch)
  (emacsvox-settings-integrations--custom-option
   'emacsvox-notmuch-show-status-icons 'emacsvox-settings-integrations--notmuch-show-icons))
(defun emacsvox-settings-integrations--notmuch-presentation ()
  "Configure semantic mail status sounds in Presentation Options."
  (interactive)
  (require 'emacsvox-aural-feature-fragments)
  (emacsvox-aural-menu--open-browser
   #'emacsvox-aural-list-feature-fragments
   'emacsvox-settings-integrations--notmuch-presentation))
(defun emacsvox-settings-integrations--notmuch-save ()
  "Save completion and reading defaults for future sessions.
Structured field and status editors have their own Save actions."
  (interactive)
  (emacsvox-settings-integrations--save-options 'emacsvox-notmuch))
(defun emacsvox-settings-integrations--notmuch-custom ()
  "Edit additional mail speech options in Customize, with its own Apply and Save.
MIME node and depth limits bound attachment-summary inspection across Notmuch
buffers.  Lower limits can leave attachment counts incomplete; higher limits
allow more scanning.  They do not limit spoken text or alter the mail itself."
  (interactive)
  (require 'emacsvox-notmuch)
  (emacsvox-settings--custom 'emacsvox-notmuch 'emacsvox-settings-integrations--notmuch-custom))
(transient-define-prefix emacsvox-settings-integrations--notmuch ()
  "Control mail feedback and open its structured field and cue editors."
  ["Spoken content: save inside each editor"
   ("s" "Spoken search fields (ordered list)" emacsvox-settings-integrations--notmuch-search-fields :transient transient--do-suspend)
   ("m" "Spoken message fields (ordered list)" emacsvox-settings-integrations--notmuch-show-fields :transient transient--do-suspend)
   ("S" "Search field separator (separate Save)" emacsvox-settings-integrations--notmuch-search-separator :transient transient--do-suspend)
   ("M" "Message field separator (separate Save)" emacsvox-settings-integrations--notmuch-show-separator :transient transient--do-suspend)]
  ["Status feedback (global)"
   ("c" (lambda () (emacsvox-settings-integrations--label 'emacsvox-settings-integrations--notmuch-completion))
    emacsvox-settings-integrations--notmuch-completion :transient transient--do-suspend)
   ("i" "Search status tags and fallback cues (separate Save)" emacsvox-settings-integrations--notmuch-search-icons :transient transient--do-suspend)
   ("I" "Message status tags and fallback cues (separate Save)" emacsvox-settings-integrations--notmuch-show-icons :transient transient--do-suspend)
   ("p" "Semantic status cues (Presentation Options; separate Save)" emacsvox-settings-integrations--notmuch-presentation :transient transient--do-suspend)]
  ["Reading limits (global); w saves"
   ("f" (lambda () (emacsvox-settings-integrations--label 'emacsvox-settings-integrations--notmuch-field-characters))
    emacsvox-settings-integrations--notmuch-field-characters :transient t)
   ("b" (lambda () (emacsvox-settings-integrations--label 'emacsvox-settings-integrations--notmuch-field-bytes))
    emacsvox-settings-integrations--notmuch-field-bytes :transient t)
   ("t" (lambda () (emacsvox-settings-integrations--label 'emacsvox-settings-integrations--notmuch-total-characters))
    emacsvox-settings-integrations--notmuch-total-characters :transient t)
   ("B" (lambda () (emacsvox-settings-integrations--label 'emacsvox-settings-integrations--notmuch-total-bytes))
    emacsvox-settings-integrations--notmuch-total-bytes :transient t)]
  ["Defaults and advanced settings"
   ("w" "Save completion and reading defaults" emacsvox-settings-integrations--notmuch-save :transient t)
   ("A" "Advanced Notmuch settings (Customize)" emacsvox-settings-integrations--notmuch-custom :transient transient--do-suspend)]
  ["Finish"
   ("q" "Back" emacsvox-settings-integrations--back :transient transient--do-replace)
   ("C-q" "Close menus" transient-quit-all)]
  (interactive)
  (transient-setup 'emacsvox-settings-integrations--notmuch nil nil :scope (emacsvox-aural-menu--context)))

;;;###autoload
(transient-define-prefix emacsvox-settings-integrations ()
  "Find integration settings and existing local speech controls."
  ["Captured buffer"
   ("s" (lambda () (emacsvox-settings-integrations--control-label))
    emacsvox-settings-integrations--control :if emacsvox-settings-integrations--control-p :transient t)
   ("c" (lambda () (emacsvox-settings-integrations--current-label)) emacsvox-settings-integrations--current
    :if emacsvox-settings-integrations--group-p :transient transient--do-suspend)]
  ["Loaded integrations"
   ("a" "Choose loaded integration settings" emacsvox-settings-integrations--all :transient transient--do-suspend)]
  ["Finish"
   ("q" "Back" transient-quit-one)
   ("C-q" "Close menus" transient-quit-all)]
  (interactive)
  (transient-setup 'emacsvox-settings-integrations nil nil :scope (emacsvox-aural-menu--context)))
(provide 'emacsvox-settings-integrations)
;;; emacsvox-settings-integrations.el ends here

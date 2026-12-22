;;; emacsvox-terminal.el --- Coordinate terminal access  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Bart Bunting
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Bart Bunting <bart@ursys.com.au>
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

;; Adapters attach with `emacsvox-terminal--setup', deliver input through
;; `emacsvox-terminal--deliver-input' and report a completed redraw through
;; `emacsvox-terminal--update'.  This entry point also installs shared focus
;; and speech protection hooks.  Loading it needs no emulator package.

;;; Code:

(require 'emacsvox-terminal-process)
(require 'emacsvox-terminal-input)
(require 'emacsvox-terminal-echo)
(require 'emacsvox-terminal-review-mode)
(require 'emacsvox-terminal-result-review)
(require 'emacsvox-terminal-region-commands)

(defun emacsvox-terminal--before-command ()
  "Cancel pending feedback on an explicit Stop in this terminal.
Other commands can interrupt speech internally while sending a key."
  (when (eq this-command 'tts-stop)
    (emacsvox-terminal--interrupt-interaction)))

(defun emacsvox-terminal--apply-redraw (old before new outer boundary changed-origin)
  "Publish NEW and OUTER and collect one update for the current reader.
OLD and BEFORE are the previous active and outer views.  BOUNDARY
classifies the pane change.  A CHANGED-ORIGIN prevents speech based
on a comparison with a different frame or speech endpoint."
  (let* ((profile (or emacsvox-terminal--pending-profile-origin emacsvox-terminal-application-profile))
         (destination (emacsvox-terminal--prepare-destination old before new outer boundary))
         (baseline (plist-get destination :baseline))
         (navigation (emacsvox-terminal--prepare-profile
                      baseline new (plist-get destination :navigation))))
    (emacsvox-terminal--check-burst-eligibility)
    (let* ((update (emacsvox-terminal--reader-update
                    baseline new navigation boundary (plist-get old :mux-control)))
           (view (car update)))
      (emacsvox-terminal--remember-profile-change profile (plist-get destination :origin))
      (cl-incf emacsvox-terminal--update-serial)
      (when (and (plist-get old :alternate-screen) (not (plist-get view :alternate-screen)))
        (emacsvox-terminal--leave-result-panes))
      ;; Identify this reply in the new layout before publishing its prompt.
      (let ((emacsvox-terminal--outer-screen outer))
        (setq view (emacsvox-terminal--observe-result view boundary emacsvox-terminal--alternate-submission)))
      (emacsvox-terminal--publish-views view outer)
      (when emacsvox-terminal--alternate-submission
        (emacsvox-terminal--check-alternate-display baseline view))
      (let* ((motion (emacsvox-terminal--record-transition baseline view (cdr update)))
             (evidence (emacsvox-terminal--profile-evidence)))
        (emacsvox-terminal--aggregate-screen
         (unless changed-origin baseline) view motion
         (plist-get evidence :input) (plist-get evidence :unchanged) (or before old))))))

(defun emacsvox-terminal--capture-views (raw snapshot before)
  "Locate the active and outer displays in RAW following SNAPSHOT and BEFORE."
  (let* ((previous (or before snapshot))
         (activity (emacsvox-terminal--current-activity snapshot))
         (layout (emacsvox-terminal--layout-views raw (plist-get activity :direct) previous))
         (views (emacsvox-terminal--mux-view snapshot previous layout
                                            (emacsvox-terminal--mux-current-request) (float-time))))
    (when (plist-get views :drop-request) (emacsvox-terminal--take-mux-request))
    views))

(defun emacsvox-terminal--observe-screen ()
  "Capture a display and return whether it can be compared with the last one."
  (if (emacsvox-terminal--protected-row-p)
      ;; Never retain or classify a partially echoed password.
      (progn
        (when emacsvox-terminal--recording (emacsvox-terminal--take-recording))
        (emacsvox-terminal--cancel-quiescence)
        nil)
    (when-let* ((raw (emacsvox-terminal--capture-redraw)))
      (cond
       ((or (plist-get raw :review-only)
            (plist-get emacsvox-terminal--screen-snapshot :review-only))
        ;; Never follow an old pane across a gap.  The first reliable
        ;; paint starts a new comparison without replaying the gap.
        (when emacsvox-terminal--recording (emacsvox-terminal--record-event 'redraw 'gap))
        (emacsvox-terminal--leave-result-panes)
        (emacsvox-terminal--discard-display-feedback 'screen)
        (if-let* ((reason (plist-get raw :review-only)))
            (progn
              (emacsvox-terminal--publish-views raw nil)
              (emacsvox-terminal--diagnose-output 'discarded reason))
          (let ((views (emacsvox-terminal--capture-views raw nil nil)))
            (emacsvox-terminal--publish-views (plist-get views :active) (plist-get views :outer))
            (emacsvox-terminal--diagnose-output 'discarded 'resumed)))
        nil)
       (t (emacsvox-terminal--observe-redrawn-screen raw))))))

(defun emacsvox-terminal--observe-redrawn-screen (raw)
  "Record the change to RAW and return non-nil for an observed update."
  (emacsvox-terminal--remember-redraw-history raw)
  (let* ((changed-origin (emacsvox-terminal--check-origin))
         (before emacsvox-terminal--outer-screen)
         (snapshot emacsvox-terminal--screen-snapshot)
         (views (emacsvox-terminal--capture-views raw snapshot before))
         (outer (plist-get views :outer))
         (prior (plist-get snapshot :mux-control)))
    (when-let* ((new (plist-get views :active)))
      ;; A single redraw can uncover a caption and move the cursor.
      (let* ((old (or (and before (not (plist-get new :mux-control))
                           (not emacsvox-terminal--pending-window-origin)
                           (eq (plist-get prior :kind) 'notice)
                           (emacsvox-terminal--resume-notice-motion prior before new outer))
                      snapshot))
             (boundary (emacsvox-terminal--classify-redraw old before new outer)))
        (when emacsvox-terminal--recording (emacsvox-terminal--record-event 'redraw boundary))
        (if (and (eq boundary 'inactive) (emacsvox-terminal--automatic-eligible-p)
                 (not (emacsvox-terminal--monitoring-regions-p)))
            (emacsvox-terminal--publish-views snapshot outer)
          (emacsvox-terminal--apply-redraw old before new outer boundary changed-origin))
        t))))

(defun emacsvox-terminal--window-selection-changed (window)
  "Report unread terminal output when WINDOW selects this terminal buffer."
  (if (and (window-live-p window)
           (eq window (selected-window))
           (emacsvox-terminal--selected-buffer-p))
      (emacsvox-terminal--report-background-output #'emacsvox-terminal--present-background-output)
    (emacsvox-terminal--check-foreground)))

(defun emacsvox-terminal--bell ()
  "Record the terminal bell after the emulator handles it.
A bell can be the entire response to a deletion at the input boundary.
Do not also echo the character at point."
  (emacsvox-terminal--take-input-echo)
  (emacsvox-terminal--cancel-deletion)
  (emacsvox-terminal--present-bell (emacsvox-terminal--retain-bell)))

(defun emacsvox-terminal--concealed-character-p (position &optional _insertion-end)
  "Use the ordinary masked character response for a concealed terminal POSITION."
  (and (local-variable-p 'emacsvox-terminal--generation)
       (<= (point-min) position)
       (< position (point-max))
       (memq 'concealed (plist-get (emacsvox-terminal--style-at position) :traits))))

(defun emacsvox-terminal--protect-source (original start end &optional buffer)
  "Blank concealed cells in ORIGINAL's speech copy of START to END in BUFFER.
Mask at extraction so word spelling, point indication and partial lines all
use the same protected text, including when inspecting scrollback."
  (let ((text (funcall original start end buffer)))
    (with-current-buffer (or buffer (current-buffer))
      ;; Embedded EAT output can stay in Eshell after the terminal exits.
      (if (local-variable-p 'emacsvox-terminal--generation)
          (emacsvox-terminal--redact-concealed-text
           text (emacsvox-terminal--style-runs (min start end) (max start end)))
        text))))

(advice-add 'emacsvox-speak--line-condition :around #'emacsvox-terminal--line-condition)
(advice-add 'emacsvox-aural--password-at-p :after-until #'emacsvox-terminal--concealed-character-p)
(advice-add 'emacsvox-aural-source-substring :around #'emacsvox-terminal--protect-source)

(defun emacsvox-terminal--setup (adapter)
  "Attach ADAPTER and start session and focus tracking for this buffer."
  (emacsvox-terminal--attach adapter)
  (emacsvox-terminal--initialize-process)
  (add-hook 'window-selection-change-functions
            #'emacsvox-terminal--window-selection-changed nil t)
  (add-hook 'window-buffer-change-functions
            #'emacsvox-terminal--window-selection-changed nil t)
  (add-hook 'pre-command-hook #'emacsvox-terminal--before-command nil t)
  (add-hook 'post-command-hook #'emacsvox-terminal--check-foreground nil t)
  (add-hook 'kill-buffer-hook #'emacsvox-terminal--cancel-process nil t)
  (add-hook 'change-major-mode-hook #'emacsvox-terminal--cancel-process nil t))

(defun emacsvox-terminal--foreground-context-changed (&rest _)
  "Recheck initialized terminals after window, minibuffer, or frame changes."
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (local-variable-p 'emacsvox-terminal--generation)
        (emacsvox-terminal--check-foreground)))))

(add-hook 'window-selection-change-functions
          #'emacsvox-terminal--foreground-context-changed)
;; On Emacs 30 the buffer-local hook only runs in the incoming buffer.
;; Recheck focus when a window leaves a terminal without losing selection.
(when (< emacs-major-version 31)
  (add-hook 'window-buffer-change-functions
            #'emacsvox-terminal--foreground-context-changed))
(add-hook 'minibuffer-setup-hook #'emacsvox-terminal--foreground-context-changed)
(add-function :after after-focus-change-function
              #'emacsvox-terminal--foreground-context-changed)

(defun emacsvox-terminal--update ()
  "Observe one completed redraw and route any feedback to its owner."
  (emacsvox-terminal--realign-draft-field)
  (if emacsvox-terminal--secure-input-active-p
      (emacsvox-terminal--clear-sensitive-screen-state t)
    (let ((selected-p (emacsvox-terminal--selected-buffer-p))
          (old emacsvox-terminal--screen-snapshot))
      (when selected-p
        (emacsvox-terminal--report-background-output #'emacsvox-terminal--present-background-output))
      (let ((comparable (emacsvox-terminal--observe-screen)))
        (cond
         ((not selected-p)
          (emacsvox-terminal--cancel-completion)
          (emacsvox-terminal--cancel-deletion)
          (emacsvox-terminal--take-input-echo)
          (when comparable
            (emacsvox-terminal--monitor-background-output
             'text #'emacsvox-terminal--present-background-output old emacsvox-terminal--screen-snapshot)))
         (comparable
          (let ((emacsvox-show-point t)
                (cursor (emacsvox-terminal--cursor)))
            (if (or (emacsvox-terminal--capturing-activity emacsvox-terminal--screen-snapshot)
                    (plist-get emacsvox-terminal--screen-snapshot :mux-control))
                (emacsvox-terminal--speak-field-change old emacsvox-terminal--screen-snapshot)
              (emacsvox-terminal--speak-input-correlated-update
               cursor old emacsvox-terminal--pending-screen-diff)))))))))

(defvaralias 'emacsvox-eat-review-map 'emacsvox-terminal-review-map)
(defvar emacsvox-terminal-review-map)
(define-prefix-command 'emacsvox-terminal-review-map)
(defalias 'emacsvox-eat-review-map #'emacsvox-terminal-review-map)

;; Keep the bound symbols stable for command remapping.
(define-key emacsvox-terminal-review-map (kbd "g") emacsvox-terminal-region-map)
(define-key emacsvox-terminal-review-map (kbd "a") #'emacsvox-eat-select-application-profile)
(define-key emacsvox-terminal-review-map (kbd "b") #'emacsvox-eat-speak-active-area)
(define-key emacsvox-terminal-review-map (kbd "e") #'emacsvox-eat-explain-speech)
(define-key emacsvox-terminal-review-map (kbd "o") #'emacsvox-terminal-review-output)
(define-key emacsvox-terminal-review-map (kbd "w") #'emacsvox-eat-describe-layout)
(define-key emacsvox-terminal-review-map (kbd "z") #'emacsvox-eat-toggle-interpretation-pause)
(define-key emacsvox-terminal-review-map (kbd "x") #'emacsvox-eat-speak-vim-selection)
(define-key emacsvox-terminal-review-map (kbd "l")
            #'emacsvox-eat-speak-current-row)
(define-key emacsvox-terminal-review-map (kbd "d")
            #'emacsvox-eat-speak-last-change)
(define-key emacsvox-terminal-review-map (kbd "h")
            #'emacsvox-eat-speak-likely-focus)
(define-key emacsvox-terminal-review-map (kbd "c")
            #'emacsvox-eat-speak-completion-output)
(define-key emacsvox-terminal-review-map (kbd "s")
            #'emacsvox-eat-speak-visible-screen)
(define-key emacsvox-terminal-review-map (kbd "r")
            #'emacsvox-eat-review-screen)
(define-key emacsvox-terminal-review-map (kbd "t")
            #'emacsvox-eat-speak-retained-status)
(define-key emacsvox-terminal-review-map (kbd "i")
            #'emacsvox-eat-speak-retained-metadata)
(define-key emacsvox-terminal-review-map (kbd "v")
            #'emacsvox-eat-cycle-verbosity)
(define-key emacsvox-terminal-review-map (kbd "p")
            #'emacsvox-eat-speak-prompt)
(define-key emacsvox-terminal-review-map (kbd "m")
            #'emacsvox-eat-toggle-background-monitoring)
(define-key emacsvox-keymap (kbd "q") 'emacsvox-eat-review-map)

(provide 'emacsvox-terminal)
;;; emacsvox-terminal.el ends here

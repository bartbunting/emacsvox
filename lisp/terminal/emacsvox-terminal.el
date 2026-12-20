;;; emacsvox-terminal.el --- Coordinate terminal access  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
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
(require 'emacsvox-terminal-review-mode)

(defun emacsvox-eat--before-command ()
  "Cancel pending feedback on an explicit Stop in this terminal.
Other commands can interrupt speech internally while sending a key."
  (when (eq this-command 'tts-stop)
    (emacsvox-eat--interrupt-interaction)))

(defun emacsvox-eat--apply-redraw (old before new outer boundary changed-origin)
  "Publish NEW and OUTER and collect one update for the current reader.
OLD and BEFORE are the previous active and outer views.  BOUNDARY
classifies the pane change.  A CHANGED-ORIGIN prevents speech based
on a comparison with a different frame or speech endpoint."
  (let* ((profile (or emacsvox-eat--pending-profile-origin emacsvox-eat-application-profile))
         (destination (emacsvox-eat--prepare-destination old before new outer boundary))
         (baseline (plist-get destination :baseline))
         (navigation (emacsvox-eat--prepare-profile
                      baseline new (plist-get destination :navigation))))
    (emacsvox-eat--check-burst-eligibility)
    (let* ((update (emacsvox-eat--reader-update
                    baseline new navigation boundary (plist-get old :mux-control)))
           (view (car update)))
      (emacsvox-eat--remember-profile-change profile (plist-get destination :origin))
      (cl-incf emacsvox-eat--update-serial)
      (emacsvox-eat--publish-views view outer)
      (when emacsvox-eat--alternate-submission
        (emacsvox-eat--check-alternate-display baseline view))
      (let* ((motion (emacsvox-eat--record-transition baseline view (cdr update)))
             (evidence (emacsvox-eat--profile-evidence)))
        (emacsvox-eat--aggregate-screen (unless changed-origin baseline) view motion
                             (plist-get evidence :input) (plist-get evidence :unchanged))))))

(defun emacsvox-eat--capture-views (snapshot before)
  "Locate the active and outer displays following SNAPSHOT and BEFORE."
  (if (eq emacsvox-eat--output-skip-row-p 'protected)
      ;; Never retain or classify a partially echoed password.
      (progn (emacsvox-eat--cancel-quiescence) nil)
    (let* ((previous (or before snapshot))
           (activity (emacsvox-eat--current-activity snapshot))
           (layout (emacsvox-eat--layout-views (emacsvox-eat--capture-screen)
                                    (plist-get activity :direct) previous))
           (views (emacsvox-eat--mux-view snapshot previous layout
                               (emacsvox-eat--mux-current-request) (float-time))))
      (when (plist-get views :drop-request) (emacsvox-eat--take-mux-request))
      views)))

(defun emacsvox-eat--observe-screen ()
  "Capture one completed display without presenting speech."
  (let* ((changed-origin (emacsvox-eat--check-origin))
         (before emacsvox-eat--outer-screen)
         (snapshot emacsvox-eat--screen-snapshot)
         (views (emacsvox-eat--capture-views snapshot before))
         (outer (plist-get views :outer))
         (prior (plist-get snapshot :mux-control)))
    (when-let* ((new (plist-get views :active)))
      ;; A single redraw can uncover a caption and move the cursor.
      (let* ((old (or (and before (not (plist-get new :mux-control))
                           (not emacsvox-eat--pending-window-origin)
                           (eq (plist-get prior :kind) 'notice)
                           (emacsvox-eat--resume-notice-motion prior before new outer))
                      snapshot))
             (boundary (emacsvox-eat--redraw-boundary old before new outer)))
        (if (and (eq boundary 'inactive) (emacsvox-eat--automatic-eligible-p))
            (emacsvox-eat--publish-views snapshot outer)
          (emacsvox-eat--apply-redraw old before new outer boundary changed-origin))))))

(defun emacsvox-eat--window-selection-changed (window)
  "Report unread terminal output when WINDOW selects this terminal buffer."
  (if (and (window-live-p window)
           (eq window (selected-window))
           (emacsvox-eat--selected-buffer-p))
      (progn
        (emacsvox-eat--commit-background-output-burst)
        (emacsvox-eat--present-unread-output-count))
    (emacsvox-eat--check-foreground)))

(defun emacsvox-terminal--bell ()
  "Record the terminal bell after the emulator handles it.
A bell can be the entire response to a deletion at the input boundary.
Do not also echo the character at point."
  (emacsvox-eat--take-input-echo)
  (emacsvox-eat--cancel-deletion)
  (emacsvox-eat--present-bell (emacsvox-eat--retain-bell)))

(defun emacsvox-eat--concealed-character-p (position &optional _insertion-end)
  "Use the ordinary masked character response for a concealed terminal POSITION."
  (and (local-variable-p 'emacsvox-eat--generation)
       (<= (point-min) position)
       (< position (point-max))
       (memq 'concealed (plist-get (emacsvox-eat--style-at position) :traits))))

(defun emacsvox-eat--protect-source (original start end &optional buffer)
  "Blank concealed cells in ORIGINAL's speech copy of START to END in BUFFER.
Mask at extraction so word spelling, point indication and partial lines all
use the same protected text, including when inspecting scrollback."
  (let ((text (funcall original start end buffer)))
    (with-current-buffer (or buffer (current-buffer))
      ;; Embedded EAT output can stay in Eshell after the terminal exits.
      (if (local-variable-p 'emacsvox-eat--generation)
          (emacsvox-eat--redact-concealed-text
           text (emacsvox-eat--style-runs (min start end) (max start end)))
        text))))

(advice-add 'emacsvox-speak--line-condition :around #'emacsvox-eat--line-condition)
(advice-add 'emacsvox-aural--password-at-p :after-until #'emacsvox-eat--concealed-character-p)
(advice-add 'emacsvox-aural-source-substring :around #'emacsvox-eat--protect-source)

(defun emacsvox-terminal--setup (adapter)
  "Attach ADAPTER and start session and focus tracking for this buffer."
  (emacsvox-terminal--attach adapter)
  (emacsvox-terminal--initialize-process)
  (add-hook 'window-selection-change-functions
            #'emacsvox-eat--window-selection-changed nil t)
  (add-hook 'window-buffer-change-functions
            #'emacsvox-eat--window-selection-changed nil t)
  (add-hook 'pre-command-hook #'emacsvox-eat--before-command nil t)
  (add-hook 'post-command-hook #'emacsvox-eat--check-foreground nil t)
  (add-hook 'kill-buffer-hook #'emacsvox-terminal--cancel-process nil t)
  (add-hook 'change-major-mode-hook #'emacsvox-terminal--cancel-process nil t))

(defun emacsvox-eat--check-foreground ()
  "Discard automatic feedback when this terminal loses eligibility."
  (let ((live (and (emacsvox-eat--foreground-p)
                   (emacsvox-eat--following-live-p))))
    (when live (emacsvox-eat--check-origin))
    ;; Requested input feedback can outlive autospeak, but belongs only to
    ;; the live terminal where the key was pressed.
    (unless live
      (emacsvox-eat--discard-stale-focus)
      (emacsvox-eat--profile-call :reset)
      (emacsvox-eat--cancel-terminal-action))
    (unless (and live emacsvox-eat-autospeak (not emacsvox-eat--interpretation-paused))
      (emacsvox-eat--discard-automatic-feedback))))

(defun emacsvox-eat--foreground-context-changed (&rest _)
  "Recheck initialized terminals after window, minibuffer, or frame changes."
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (local-variable-p 'emacsvox-eat--generation)
        (emacsvox-eat--check-foreground)))))

(add-hook 'window-selection-change-functions
          #'emacsvox-eat--foreground-context-changed)
;; On Emacs 30 the buffer-local hook only runs in the incoming buffer.
;; Recheck focus when a window leaves a terminal without losing selection.
(when (< emacs-major-version 31)
  (add-hook 'window-buffer-change-functions
            #'emacsvox-eat--foreground-context-changed))
(add-hook 'minibuffer-setup-hook #'emacsvox-eat--foreground-context-changed)
(add-function :after after-focus-change-function
              #'emacsvox-eat--foreground-context-changed)

(defun emacsvox-terminal--update ()
  "Observe one completed redraw and route any feedback to its owner."
  (if emacsvox-eat--secure-input-active-p
      (emacsvox-eat--clear-sensitive-screen-state t)
    (let ((selected-p (emacsvox-eat--selected-buffer-p))
          (old emacsvox-eat--screen-snapshot))
      (when (and selected-p emacsvox-eat-monitor-background-output)
        (emacsvox-eat--commit-background-output-burst)
        (emacsvox-eat--present-unread-output-count))
      (emacsvox-eat--observe-screen)
      (if (not selected-p)
          (progn
            (emacsvox-eat--cancel-completion)
            (emacsvox-eat--cancel-deletion)
            (emacsvox-eat--take-input-echo)
            (when (and emacsvox-eat-monitor-background-output
                       (emacsvox-eat--background-output-change-p
                        old emacsvox-eat--screen-snapshot))
              (emacsvox-eat--schedule-background-output-burst)))
        (let* ((emacsvox-show-point t)
               (cursor (emacsvox-terminal--cursor)))
          (if (or (emacsvox-eat--capturing-activity emacsvox-eat--screen-snapshot)
                  (plist-get emacsvox-eat--screen-snapshot :mux-control))
              (emacsvox-eat--speak-field-change old emacsvox-eat--screen-snapshot)
            (emacsvox-eat--speak-input-correlated-update cursor old emacsvox-eat--pending-screen-diff)))))))

(defvar emacsvox-eat-review-map)

(define-prefix-command 'emacsvox-eat-review-map)
(define-key emacsvox-eat-review-map (kbd "a") #'emacsvox-eat-select-application-profile)
(define-key emacsvox-eat-review-map (kbd "b") #'emacsvox-eat-speak-active-area)
(define-key emacsvox-eat-review-map (kbd "e") #'emacsvox-eat-explain-speech)
(define-key emacsvox-eat-review-map (kbd "w") #'emacsvox-eat-describe-layout)
(define-key emacsvox-eat-review-map (kbd "z") #'emacsvox-eat-toggle-interpretation-pause)
(define-key emacsvox-eat-review-map (kbd "x") #'emacsvox-eat-speak-vim-selection)
(define-key emacsvox-eat-review-map (kbd "l")
            #'emacsvox-eat-speak-current-row)
(define-key emacsvox-eat-review-map (kbd "d")
            #'emacsvox-eat-speak-last-change)
(define-key emacsvox-eat-review-map (kbd "h")
            #'emacsvox-eat-speak-likely-focus)
(define-key emacsvox-eat-review-map (kbd "c")
            #'emacsvox-eat-speak-completion-output)
(define-key emacsvox-eat-review-map (kbd "s")
            #'emacsvox-eat-speak-visible-screen)
(define-key emacsvox-eat-review-map (kbd "r")
            #'emacsvox-eat-review-screen)
(define-key emacsvox-eat-review-map (kbd "t")
            #'emacsvox-eat-speak-retained-status)
(define-key emacsvox-eat-review-map (kbd "i")
            #'emacsvox-eat-speak-retained-metadata)
(define-key emacsvox-eat-review-map (kbd "v")
            #'emacsvox-eat-cycle-verbosity)
(define-key emacsvox-eat-review-map (kbd "p")
            #'emacsvox-eat-speak-prompt)
(define-key emacsvox-eat-review-map (kbd "m")
            #'emacsvox-eat-toggle-background-monitoring)
(define-key emacsvox-keymap (kbd "q") 'emacsvox-eat-review-map)

(provide 'emacsvox-terminal)
;;; emacsvox-terminal.el ends here

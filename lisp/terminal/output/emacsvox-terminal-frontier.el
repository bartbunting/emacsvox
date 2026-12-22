;;; emacsvox-terminal-frontier.el --- Track the terminal output boundary  -*- lexical-binding: t; -*-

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

;; Own the positions that separate input, earlier output and new rows.
;; Both incremental writes and whole-screen redraws use these rules when
;; advancing through shell marks, pastes, soft wraps and interrupted text.

;;; Code:

(require 'emacsvox-terminal-capture)
(require 'emacsvox-terminal-partial)
(require 'emacsvox-terminal-feedback)
(require 'emacsvox-terminal-menu)
(require 'emacsvox-terminal-action)
(require 'emacsvox-terminal-shell)
(require 'emacsvox-terminal-paste)
(require 'emacsvox-terminal-marked-prompt)
(require 'emacsvox-terminal-progress)

(eval-when-compile (require 'cl-lib))

(defvar emacsvox-eat-autospeak)

(defvar-local emacsvox-terminal--output-frontier nil
  "Owned marker at the first unfinished rendered output row.")

(cl-defstruct (emacsvox-terminal--boundary (:constructor emacsvox-terminal--make-boundary) (:copier nil))
  "A borrowed MARKER, its saved POSITION and a fingerprint of preceding text.
Speech and command review can advance independently across the same redraw."
  marker position proof)

(defvar-local emacsvox-terminal--redraw-boundary nil
  "Last rendered boundary consumed by automatic feedback.")

(defvar-local emacsvox-terminal--redraw-history nil
  "Fingerprint immediately before the last visible grid, if it had scrollback.")

(defvar-local emacsvox-terminal--interrupted-row nil
  "Marker at the first cell of a row partly drawn before speech resumed.")

(defvar-local emacsvox-terminal--foreground-start nil
  "Marker separating earlier terminal content from new foreground output.")

(defvar-local emacsvox-terminal--output-skip-row-p nil
  "Non-nil when the unfinished rendered row belongs to terminal input.
The value `protected' also excludes delayed echo from screen observation.")

(defvar-local emacsvox-terminal--output-series 0
  "Identity of output collected continuously since the last input boundary.")

(defvar-local emacsvox-terminal--output-observed-p nil
  "Non-nil when the pending burst has a rendered-output observation.")

(defvar-local emacsvox-terminal--output-continuity-lost-p nil
  "Non-nil when the pending burst can no longer be collected as appended output.")

(defun emacsvox-terminal--anchor (position)
  "Track new main-screen output from POSITION through repaint and scrolling."
  (unless emacsvox-terminal--output-frontier
    (setq emacsvox-terminal--output-frontier (make-marker)))
  (set-marker emacsvox-terminal--output-frontier position))

(defun emacsvox-terminal--boundary-fingerprint (position)
  "Identify up to 512 characters before POSITION without retaining text."
  (secure-hash 'sha256 (current-buffer) (max (point-min) (- position 512)) position t))

(defun emacsvox-terminal--capture-boundary (marker)
  "Record the position and preceding context of the caller's MARKER."
  (let ((position (marker-position marker)))
    (emacsvox-terminal--make-boundary
     :marker marker :position position :proof (emacsvox-terminal--boundary-fingerprint position))))

(defun emacsvox-terminal--verified-boundary (saved position limit)
  "Return POSITION up to LIMIT if it preserves the context of SAVED.
A replacement can displace the marker while preserving its old position.
Scrollback trimming can preserve the marker at a different position."
  (and position (eq (marker-buffer (emacsvox-terminal--boundary-marker saved)) (current-buffer))
       (<= (point-min) position (min limit (point-max)))
       (equal (emacsvox-terminal--boundary-proof saved) (emacsvox-terminal--boundary-fingerprint position))
       position))

(defun emacsvox-terminal--remember-boundary ()
  "Keep evidence of consumed output if a redraw can erase the marker."
  (when (emacsvox-terminal--property :replaces-rows)
    (setq emacsvox-terminal--redraw-boundary
          (and emacsvox-terminal--output-frontier (> emacsvox-terminal--output-frontier (point-min))
               (emacsvox-terminal--capture-boundary emacsvox-terminal--output-frontier)))))

(defun emacsvox-terminal--remember-redraw-history (screen)
  "Identify the end of scrollback before SCREEN without keeping its text."
  (when emacsvox-terminal--redraw-boundary
    (setq emacsvox-terminal--redraw-history
          (when-let* ((start (plist-get screen :display-beginning))
                      ((< (point-min) start))
                      ((not (plist-get screen :alternate-screen))))
            (emacsvox-terminal--boundary-fingerprint start)))))

(defun emacsvox-terminal--anchor-input-row (cursor)
  "Exclude input from the start of CURSOR's row even if a repaint moves it."
  (emacsvox-terminal--anchor (save-excursion (goto-char cursor) (pos-bol)))
  (emacsvox-terminal--remember-boundary))

(defun emacsvox-terminal--resume-redraw (position)
  "Resume ordinary output collection at POSITION after a break in observation."
  (setq emacsvox-terminal--output-observed-p t
        emacsvox-terminal--output-skip-row-p nil)
  (emacsvox-terminal--anchor position))

(defun emacsvox-terminal--start-append (display cursor end collect)
  "Anchor at CURSOR and mark earlier text in DISPLAY through END if COLLECT."
  (unless emacsvox-terminal--output-frontier
    (emacsvox-terminal--anchor cursor)
    (when collect
      (save-excursion
        ;; Menu choices can finish several bursts after the question.
        (goto-char end)
        (skip-chars-backward " \t\n" cursor)
        (setq emacsvox-terminal--foreground-start (copy-marker (point)))
        (goto-char cursor)
        ;; Inserting at the start of this row distinguishes a repaint.
        (let ((start (max (pos-bol) (marker-position display))))
          (when (< start cursor)
            (setq emacsvox-terminal--interrupted-row (copy-marker start t))))))))

(defun emacsvox-terminal--advance-append (display cursor alternate)
  "Release the interrupted row when CURSOR leaves it or DISPLAY goes ALTERNATE."
  (setq emacsvox-terminal--output-observed-p t)
  (when (and emacsvox-terminal--interrupted-row
             (or alternate
                 (save-excursion
                   (goto-char cursor)
                   (/= (max (pos-bol) display) emacsvox-terminal--interrupted-row))))
    (set-marker emacsvox-terminal--interrupted-row nil)
    (setq emacsvox-terminal--interrupted-row nil)))

(defun emacsvox-terminal--end-echo-at-break (anchor cursor width switched)
  "End a muted echo at a hard break from ANCHOR to CURSOR at WIDTH or if SWITCHED."
  (when (and emacsvox-terminal--output-skip-row-p
             (or switched
                 (save-excursion
                   (goto-char anchor)
                   (emacsvox-terminal--forward-output-line cursor width))))
    (setq emacsvox-terminal--output-skip-row-p nil)))

(defun emacsvox-terminal--await-row-end ()
  "Keep unfinished input excluded through the next hard break."
  (setq emacsvox-terminal--output-skip-row-p t))

(defun emacsvox-terminal--preview-through (end)
  "Cache uncommitted output through END, advancing only past a known prompt."
  (unless (emacsvox-terminal--cache-row emacsvox-terminal--output-frontier end)
    (emacsvox-terminal--anchor end)))

(defun emacsvox-terminal--begin-redraw ()
  "Retire the old preview before observing replacement rows."
  (setq emacsvox-terminal--output-observed-p t)
  (emacsvox-terminal--clear-unfinished-output))

(defvar-local emacsvox-terminal--submitted-menu nil
  "Question marker, expected rendered answer and deadline for a submitted menu.")

(defun emacsvox-terminal--remember-menu (origin)
  "Ask ORIGIN for the display start when a menu needs confirmation."
  (when-let* (((emacsvox-terminal--live-p))
              ((not emacsvox-terminal--secure-input-active-p))
              (snapshot emacsvox-terminal--screen-snapshot)
              ((not (plist-get snapshot :alternate-screen)))
              ((emacsvox-terminal--automatic-eligible-p))
              (menu (emacsvox-terminal--question-menu
                     (plist-get snapshot :rows) (plist-get snapshot :cursor-row)
                     (car (plist-get snapshot :size))))
              ((plist-get menu :expo)))
    (emacsvox-terminal--forget-submitted-menu)
    (save-excursion
      (goto-char (funcall origin))
      (forward-line (plist-get menu :question-row))
      (setq emacsvox-terminal--submitted-menu
            (list (point-marker)
                  (concat "✔ " (plist-get menu :question) " › "
                          (nth (plist-get menu :index) (plist-get menu :choices)))
                  (+ (float-time) emacsvox-terminal--navigation-timeout))))))

(defun emacsvox-terminal--forget-submitted-menu ()
  "Release the marker for the last submitted terminal menu."
  (when emacsvox-terminal--submitted-menu
    (set-marker (car emacsvox-terminal--submitted-menu) nil)
    (setq emacsvox-terminal--submitted-menu nil)))

(defun emacsvox-terminal--submitted-paste-boundary ()
  "Return the input boundary when a verified paste ends at the live cursor."
  (when (emacsvox-terminal--paste-input-p)
    (save-restriction
      (widen)
      (pcase (emacsvox-terminal--call :paste-bounds)
        (`(,begin ,display ,end)
         (emacsvox-terminal--submit-paste begin display end emacsvox-terminal--output-skip-row-p))))))

(defun emacsvox-terminal--protected-row-p ()
  "Whether the terminal could still echo a protected value on this row.
The protected send can finish before the next prompt or line break."
  (eq emacsvox-terminal--output-skip-row-p 'protected))

(defun emacsvox-terminal--begin-input-echo (&optional submit insert)
  "Exclude the current input row from output collection.
A SUBMIT can arrive before the terminal echoes a preceding paste.
INSERT means more input may extend the last pasted row."
  (emacsvox-terminal--forget-submitted-menu)
  (emacsvox-terminal--cancel-submission)
  (cl-incf emacsvox-terminal--output-series)
  (emacsvox-terminal--forget-progress-tail)
  (emacsvox-terminal--clear-unfinished-output)
  ;; Another key can arrive before the program finishes echoing protected
  ;; input. Only a line boundary or identified prompt can release that row.
  (emacsvox-terminal--clear-submitted-paste)
  (unless (emacsvox-terminal--protected-row-p)
    (if-let* ((boundary (and submit (emacsvox-terminal--submitted-paste-boundary))))
        ;; An empty final row can already receive the reply.
        (progn
          (unless emacsvox-terminal--output-frontier
            (setq emacsvox-terminal--output-frontier (make-marker)))
          (set-marker emacsvox-terminal--output-frontier (plist-get boundary :through))
          (setq emacsvox-terminal--output-skip-row-p (plist-get boundary :occupied)))
      (setq emacsvox-terminal--output-skip-row-p t)))
  (emacsvox-terminal--paste-input insert)
  (emacsvox-terminal--forget-wrap))

(defun emacsvox-terminal--forget-input-echo (&optional protected)
  "Drop paste evidence and exclude any delayed PROTECTED input through wraps."
  (emacsvox-terminal--reset-paste)
  (setq emacsvox-terminal--output-skip-row-p (and protected 'protected)))

(defun emacsvox-terminal--render-eligible-p ()
  "Whether foreground rendering can contribute to automatic speech."
  (and emacsvox-eat-autospeak (not emacsvox-terminal--interpretation-paused)
       (emacsvox-terminal--foreground-p)))

(defun emacsvox-terminal--observe-shell-mark (command)
  "Apply a parsed shell prompt COMMAND to the current input boundary."
  (pcase (emacsvox-terminal--observe-prompt-command
          command emacsvox-terminal--output-frontier (emacsvox-terminal--render-eligible-p))
    ('start
     ;; The marked prompt owns feedback even before its end arrives.
     (emacsvox-terminal--cancel-submission)
     (emacsvox-terminal--cancel-tracked-action))
    ('end
     ;; A prompt can follow protected input without a newline.
     (when (emacsvox-terminal--protected-row-p)
       (emacsvox-terminal--await-row-end)))))

(defun emacsvox-terminal--earlier-rows (snapshot)
  "Count rows in SNAPSHOT that began before foreground speech resumed."
  (or (when-let* ((boundary emacsvox-terminal--foreground-start)
                  (begin (plist-get snapshot :display-beginning))
                  ((< begin boundary)))
        (save-restriction
          (widen)
          (count-lines begin boundary)))
      0))

(defun emacsvox-terminal--clear-collected-output ()
  "Discard the pending bounded output collection."
  (emacsvox-terminal--clear-unfinished-output)
  (emacsvox-terminal--clear-submitted-paste)
  (emacsvox-terminal--clear-meter-evidence)
  (emacsvox-terminal--clear-completed-output)
  (setq emacsvox-terminal--output-continuity-lost-p nil
        emacsvox-terminal--output-observed-p nil))

(defun emacsvox-terminal--clear-output-frontier (&optional keep-paste)
  "Discard rendered-output continuity and its pending collection.
With KEEP-PASTE, keep only the evidence needed to exclude an input echo."
  (emacsvox-terminal--forget-submitted-menu)
  (emacsvox-terminal--forget-progress-tail)
  (cl-incf emacsvox-terminal--output-series)
  (when (markerp emacsvox-terminal--output-frontier)
    (set-marker emacsvox-terminal--output-frontier nil))
  (when emacsvox-terminal--foreground-start
    (set-marker emacsvox-terminal--foreground-start nil)
    (setq emacsvox-terminal--foreground-start nil))
  (when emacsvox-terminal--interrupted-row
    (set-marker emacsvox-terminal--interrupted-row nil)
    (setq emacsvox-terminal--interrupted-row nil))
  ;; A pending input echo still belongs to the command after a focus
  ;; change or a pause in automatic speech. Keep the row excluded.
  (emacsvox-terminal--clear-collected-output)
  (emacsvox-terminal--cancel-submission)
  (unless keep-paste (emacsvox-terminal--reset-paste))
  (setq emacsvox-terminal--output-frontier nil
        emacsvox-terminal--redraw-boundary nil
        emacsvox-terminal--redraw-history nil)
  (emacsvox-terminal--forget-wrap))

(defun emacsvox-terminal--discard-rendered-output (reason)
  "Discard a redraw for REASON, including its tail until the burst settles."
  (emacsvox-terminal--diagnose-output 'discarded reason)
  (emacsvox-terminal--clear-collected-output)
  (emacsvox-terminal--forget-progress-tail)
  (emacsvox-terminal--forget-paste-end)
  (setq emacsvox-terminal--output-observed-p t
        emacsvox-terminal--output-continuity-lost-p t)
  (emacsvox-terminal--forget-wrap))

(defun emacsvox-terminal--append-failed ()
  "Discard the unverified output and remember that the grid changed."
  (emacsvox-terminal--clear-output-frontier)
  (setq emacsvox-terminal--output-observed-p t))

(defun emacsvox-terminal--collect-rows (limit width collect &optional before end)
  "Advance to the last complete row before LIMIT at terminal WIDTH.
When COLLECT is nil advance only past input.  BEFORE and END optionally
identify a progress bar and the limit of its repaint."
  (save-excursion
    (goto-char emacsvox-terminal--output-frontier)
    (let ((status (and emacsvox-terminal--progress-tail
                       (emacsvox-terminal--status-row emacsvox-terminal--last-screen-diff
                                                      emacsvox-terminal--last-changed-screen))))
      (when (and collect end) (emacsvox-terminal--observe-meter-width before limit end))
      (when-let* ((paste (emacsvox-terminal--match-paste-echo limit width)))
        (set-marker emacsvox-terminal--output-frontier (plist-get paste :through))
        (when (plist-get paste :complete)
          (emacsvox-terminal--forget-wrap)
          (setq emacsvox-terminal--output-skip-row-p (plist-get paste :occupied))))
      ;; Advance through the initial input row.  Leave any
      ;; possible continuation in the buffer until it is identified.
      (while (and (or emacsvox-terminal--output-skip-row-p
                      (and collect
                           (not (emacsvox-terminal--matching-paste-p))))
                  (<= (point) limit)
                  (search-forward "\n" limit t))
        (let* ((begin emacsvox-terminal--output-frontier)
               (end (emacsvox-terminal--completed-row-end begin (1- (point)) status))
               (wrapped (emacsvox-terminal--output-wrap-p (1- (point)) width)))
          (if emacsvox-terminal--output-skip-row-p
              (unless wrapped
                (setq emacsvox-terminal--output-skip-row-p nil))
            (unless (and (or (< end (1- (point)))
                             (zerop (emacsvox-terminal--completed-count)))
                         (not (emacsvox-terminal--partial-output-p))
                         (= begin (emacsvox-terminal--rendered-row-end begin end)))
              (emacsvox-terminal--collect-output-row begin end wrapped))))
        (set-marker emacsvox-terminal--output-frontier (point))))))

(provide 'emacsvox-terminal-frontier)
;;; emacsvox-terminal-frontier.el ends here

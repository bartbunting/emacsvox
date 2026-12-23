;;; emacsvox-ghostel-display.el --- Observe rendered Ghostel screens  -*- lexical-binding: t; -*-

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
;;
;; Read the grid after Ghostel has painted it.  Shell marks distinguish
;; new prompts from redraws.  Neither PTY bytes nor command arguments
;; are needed to identify completed output.

;;; Code:

(require 'emacsvox-terminal-render)
(require 'emacsvox-terminal-program)
(declare-function ghostel-cursor-point "ghostel" ())
(declare-function ghostel-alt-screen-p "ghostel" ())
(declare-function ghostel-last-prompt "ghostel-shell" ())
(declare-function ghostel--viewport-start "ghostel" ())
(declare-function ghostel--prompt-start "ghostel-shell" (pos))
(declare-function ghostel--prompt-end "ghostel-shell" (pos))
(defvar ghostel--term-rows)
(defvar ghostel--term-cols)
(defvar ghostel--cursor-style)
(defvar ghostel--cursor-pos)
(defvar ghostel--password-mode-p)
(defvar ghostel--password-prompt-active)
(defvar ghostel--password-handled-cursor)
(defvar ghostel--pending-redraw)
(defvar ghostel--redraw-timer)
(defvar ghostel--input-mode)
(defvar ghostel--line-input-start)
(defvar ghostel--line-input-end)
(defvar ghostel-title)
(defvar ghostel-status--title)
(defvar ghostel--osc-title)

(defvar-local emacsvox-ghostel--prompt nil
  "Last opaque Ghostel shell mark observed in this session.")
(defvar-local emacsvox-ghostel--status nil
  "Status of the most recent command reported by the shell.")

(defun emacsvox-ghostel--reset-display ()
  "Forget all shell evidence from the previous display."
  (setq emacsvox-ghostel--prompt nil
        emacsvox-ghostel--status nil))

(defun emacsvox-ghostel--started (buffer)
  "Associate the next shell result with the command in BUFFER."
  (with-current-buffer buffer
    (emacsvox-terminal--clear-program)
    (setq emacsvox-ghostel--status 'running)))

(defun emacsvox-ghostel--finished (buffer status)
  "Record STATUS when the shell reported a command start in BUFFER.
Bash can repeat its last status on empty Return and report an
interrupt when cancelling a draft.  Neither starts a command."
  (with-current-buffer buffer
    (setq emacsvox-ghostel--status
          (and (eq emacsvox-ghostel--status 'running) (integerp status)
               (if (zerop status) 'success 'failure)))
    (when emacsvox-ghostel--status
      (unless (emacsvox-terminal--program-result-p emacsvox-ghostel--status)
        (emacsvox-terminal--clear-program))
      (emacsvox-terminal--command-result))))

(defun emacsvox-ghostel--prompt-started ()
  "Forget an unfinished command if a new shell has replaced the old one."
  (when (eq emacsvox-ghostel--status 'running)
    (setq emacsvox-ghostel--status nil)))

(defun emacsvox-ghostel--cursor ()
  "Return the live grid cursor, even when point is reviewing scrollback."
  (and (fboundp 'ghostel-cursor-point) (ghostel-cursor-point)))

(defun emacsvox-ghostel--alternate-p ()
  "Ask Ghostel whether an alternate grid is active."
  (and (fboundp 'ghostel-alt-screen-p) (ghostel-alt-screen-p)))

(defun emacsvox-ghostel--draft-start ()
  "Locate Ghostel's editable line even while point is in scrollback."
  (and (eq ghostel--input-mode 'line) ghostel--line-input-start))

(defun emacsvox-ghostel--draft-end ()
  "Locate the end of the draft above any lower display rows."
  ghostel--line-input-end)

(defun emacsvox-ghostel--redraw-pending-p ()
  "Whether Ghostel has deferred or scheduled a paint."
  (or (bound-and-true-p ghostel--pending-redraw)
      (bound-and-true-p ghostel--redraw-timer)))

(defun emacsvox-ghostel--protected-p ()
  "Whether Ghostel is handling a password or still on its input row."
  (or (bound-and-true-p ghostel--password-mode-p)
      (bound-and-true-p ghostel--password-prompt-active)
      (and (bound-and-true-p ghostel--password-handled-cursor)
           (equal ghostel--cursor-pos ghostel--password-handled-cursor))))

(defun emacsvox-ghostel--following-p ()
  "Whether the selected window follows the live display or editable draft."
  (if-let* ((cursor (emacsvox-ghostel--cursor))
            (position (window-point (selected-window))))
      (pcase ghostel--input-mode
        ((or 'semi-char 'char) (= position cursor))
        ('line (and ghostel--line-input-start ghostel--line-input-end
                    (<= ghostel--line-input-start position ghostel--line-input-end))))
    ;; A focus check can precede the first paint.  There is no scrollback
    ;; to review yet, so retain the starting position for the first prompt.
    (and (memq ghostel--input-mode '(semi-char char line))
         (zerop (buffer-size))
         (eq (plist-get emacsvox-terminal--screen-snapshot :cursor-type) :unknown))))

(defun emacsvox-ghostel--face-trait (face)
  "Return the emphasis represented by Ghostel's named FACE."
  (pcase face
    ('ghostel-bold 'bold)
    ('ghostel-italic 'italic)))

(defun emacsvox-ghostel--wrap-p (newline _width)
  "Return the native renderer's soft break flag at NEWLINE."
  (get-text-property newline 'ghostel-wrap))

(defun emacsvox-ghostel--grid-end (cursor)
  "Exclude the final row terminator and a local draft after CURSOR.
Ghostel can also draw a status bar below the input.  Keep those rows
when the editable region ends before the end of the buffer."
  (cond
   ((= cursor (point-max)) cursor)
   ((and (eq ghostel--input-mode 'line)
         (bound-and-true-p ghostel--line-input-start)
         (bound-and-true-p ghostel--line-input-end)
         (= cursor ghostel--line-input-start)
         (= (point-max) ghostel--line-input-end))
    cursor)
   ((eq (char-before (point-max)) ?\n) (1- (point-max)))
   (t (point-max))))

(defun emacsvox-ghostel--capture ()
  "Capture only the grid, excluding history and its final row terminator."
  (when-let* ((cursor (emacsvox-ghostel--cursor))
              (position ghostel--cursor-pos)
              ;; Line mode trims the blank rows below the draft.  Use
              ;; the grid cursor to exclude history even on a blank row.
              (begin (if (eq ghostel--input-mode 'line)
                         (save-excursion
                           (goto-char cursor)
                           (forward-line (- (cdr position)))
                           (point))
                       (ghostel--viewport-start)))
              (end (emacsvox-ghostel--grid-end cursor))
              ((<= begin cursor end)))
    (let ((alternate (ghostel-alt-screen-p)))
      (emacsvox-terminal--snapshot
       begin end cursor (cons (cdr position) (car position))
       (cons ghostel--term-cols ghostel--term-rows)
       (if ghostel--cursor-style :block :invisible)
       alternate (if (bound-and-true-p ghostel-status--title) ghostel--osc-title ghostel-title)
       (unless alternate emacsvox-ghostel--status)))))

(defun emacsvox-ghostel--paste-bounds ()
  "Locate the visible input in a repainted, possibly scrollable grid."
  (when-let* ((end (emacsvox-ghostel--cursor))
              (display (plist-get emacsvox-terminal--screen-snapshot :display-beginning))
              ((<= (point-min) display end (point-max))))
    (list (point-min) display end)))

(defconst emacsvox-ghostel--adapter
  '(:name "Ghostel" :owns-buffer always :live emacsvox-ghostel--cursor
    :capabilities (:cursor-visibility reported :alternate-screen reported
                   :concealment unavailable :protected-input handler :redraw deferred)
    :protected-p emacsvox-ghostel--protected-p
    :redraw-pending emacsvox-ghostel--redraw-pending-p
    :cursor emacsvox-ghostel--cursor :cursor-end identity :following emacsvox-ghostel--following-p
    :alternate emacsvox-ghostel--alternate-p :capture emacsvox-ghostel--capture
    :draft-start emacsvox-ghostel--draft-start :draft-end emacsvox-ghostel--draft-end
    :wrap emacsvox-ghostel--wrap-p :replaces-rows t :paste-bounds emacsvox-ghostel--paste-bounds
    :face-trait emacsvox-ghostel--face-trait)
  "Operations for the shared terminal readers.")

(defun emacsvox-ghostel--prompt-bounds (cursor)
  "Find the current shell-marked prompt ending at or before CURSOR.
A delayed repaint may include text already typed after the prompt."
  (let ((edge cursor))
    (when (and (> edge (point-min)) (get-text-property (1- edge) 'ghostel-input))
      (setq edge (previous-single-property-change edge 'ghostel-input nil (point-min))))
    (when (and (> edge (point-min)) (get-text-property (1- edge) 'ghostel-prompt))
      (let ((start (ghostel--prompt-start edge)))
        (cons start (ghostel--prompt-end start))))))

(defun emacsvox-ghostel--resizing-prompt-p (&optional end)
  "Whether a resize can be repainting the current prompt.
Fresh input after END can arrive while the shell redraws the prefix."
  (let ((old emacsvox-terminal--screen-snapshot))
    (and emacsvox-ghostel--prompt emacsvox-terminal--last-prompt
         (not (eq emacsvox-ghostel--status 'running))
         (or (not emacsvox-terminal--output-skip-row-p)
             (and end (get-text-property end 'ghostel-input)))
         (not (equal (plist-get old :size) (cons ghostel--term-cols ghostel--term-rows)))
         (equal (plist-get old :prompt-result-serial) emacsvox-terminal--prompt-result-serial)
         (not (or (plist-get old :alternate-screen) (ghostel-alt-screen-p))))))

(defun emacsvox-ghostel--blank-resize-p (cursor)
  "Recognize the empty footprint of the old prompt at CURSOR.
Ghostel can blank an idle prompt synchronously during a resize.
Keep the last complete view for review until the shell repaints."
  (and (emacsvox-ghostel--resizing-prompt-p)
       (eq (ghostel-last-prompt) emacsvox-ghostel--prompt)
       (save-excursion
         (goto-char cursor)
         (and (eolp) (= (current-column) (string-width emacsvox-terminal--last-prompt))
              (string-blank-p (buffer-substring-no-properties (pos-bol) cursor))))))

(defun emacsvox-ghostel--observe-prompt (bounds eligible)
  "Record a new prompt at BOUNDS and queue it only when ELIGIBLE.
A fresh OSC 133 mark can restore identical cells after clear."
  (when-let* ((bounds) (id (ghostel-last-prompt))
              ((not (eq id emacsvox-ghostel--prompt))))
    (let* ((text (emacsvox-terminal--prompt-text (car bounds) (cdr bounds)))
           (repaint (and (equal text emacsvox-terminal--last-prompt)
                         (emacsvox-ghostel--resizing-prompt-p (cdr bounds)))))
      (setq emacsvox-ghostel--prompt id)
      (emacsvox-terminal--remember-prompt text (and eligible (not repaint)) (car bounds)))))

(defun emacsvox-ghostel--input-p (position)
  "Whether POSITION belongs to the marked prompt or command."
  (or (get-text-property position 'ghostel-input)
      (get-text-property position 'ghostel-prompt)))

(defun emacsvox-ghostel--observe-output (cursor)
  "Record shell evidence at CURSOR before the readers settle the frame."
  (let* ((alternate (ghostel-alt-screen-p))
         (bounds (unless alternate (emacsvox-ghostel--prompt-bounds cursor))))
    (when bounds
      (emacsvox-ghostel--observe-prompt
       bounds (and (emacsvox-terminal--automatic-eligible-p)
                   (or (plist-get emacsvox-terminal--screen-snapshot :alternate-screen)
                       emacsvox-terminal--output-frontier))))
    (emacsvox-terminal--observe-redraw
     cursor ghostel--term-cols alternate (car bounds) #'emacsvox-ghostel--input-p)))

(provide 'emacsvox-ghostel-display)
;;; emacsvox-ghostel-display.el ends here

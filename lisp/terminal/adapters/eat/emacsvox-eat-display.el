;;; emacsvox-eat-display.el --- EAT display operations for terminal speech  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop eat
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

;; Keep EAT's cursor conventions, wraps, annotations and editable draft
;; out of the common screen format.  Loading this file installs no hooks.

;;; Code:

(require 'emacsvox-eat-render)
(require 'emacsvox-terminal-capture)
(defvar eat--line-mode)
(declare-function eat-term-beginning "eat" (terminal))
(defvar eat-terminal)
(declare-function eat-term-live-p "eat" (object))
(declare-function eat-term-display-beginning "eat" (terminal))
(declare-function eat-term-end "eat" (terminal))
(declare-function eat-term-display-cursor "eat" (terminal))
(declare-function eat-term-in-alternative-display-p "eat" (terminal))
(declare-function eat-term-size "eat" (terminal))
(declare-function eat-term-title "eat" (terminal))
(declare-function eat-term-cursor-type "eat" (terminal))

(defun emacsvox-eat--live-p ()
  "Whether EAT has a live terminal in this buffer."
  (and (bound-and-true-p eat-terminal) (eat-term-live-p eat-terminal)))

(defun emacsvox-eat--owns-buffer-p ()
  "Keep review in EAT after exit, but release an embedded Eshell session."
  (or (derived-mode-p 'eat-mode)
      (and (derived-mode-p 'eshell-mode) (emacsvox-eat--live-p))))

(defun emacsvox-eat--cursor ()
  "Return EAT's cursor while its terminal is live."
  (and (emacsvox-eat--live-p) (eat-term-display-cursor eat-terminal)))

(defun emacsvox-eat--cursor-end (cursor)
  "Convert CURSOR to the boundary after the preceding text.
EAT returns an integer on the last cell when a wrap is pending."
  (if (markerp cursor) (marker-position cursor) (1+ cursor)))

(defun emacsvox-eat--alternate-p ()
  "Whether EAT is showing its alternate display."
  (and (emacsvox-eat--live-p) (eat-term-in-alternative-display-p eat-terminal)))

(defun emacsvox-eat--display-end ()
  "Return the live display end, excluding any unsent line-mode draft."
  (and (emacsvox-eat--live-p) (eat-term-end eat-terminal)))

(defun emacsvox-eat--draft-start ()
  "Return the beginning of the editable draft in EAT line mode."
  (and (bound-and-true-p eat--line-mode) (emacsvox-eat--display-end)))

(defun emacsvox-eat--following-p ()
  "Check live follow, including a line draft or a final output drain."
  (when-let* ((cursor (emacsvox-eat--cursor)))
    (if emacsvox-terminal--exit-follow-window
        (eq emacsvox-terminal--exit-follow-window (selected-window))
      (let ((position (window-point (selected-window))))
        (or (= cursor position)
            (when-let* ((start (emacsvox-eat--draft-start)))
              (>= position start)))))))

(defun emacsvox-eat--paste-bounds ()
  "Supply bounds only when the rendered input reaches the terminal end."
  (when-let* ((cursor (emacsvox-eat--cursor))
              (end (emacsvox-eat--cursor-end cursor))
              ((= end (eat-term-end eat-terminal))))
    (list (eat-term-beginning eat-terminal)
          (marker-position (eat-term-display-beginning eat-terminal))
          end)))

(defun emacsvox-eat--face-trait (face)
  "Interpret an EAT FACE without changing the name kept for review."
  (pcase face
    ('eat-term-bold 'bold)
    ('eat-term-faint 'faint)
    ('eat-term-italic 'italic)
    ((or 'eat-term-slow-blink 'eat-term-fast-blink) 'blink)
    ((pred symbolp)
     (when (string-match-p (rx bos "eat-term-font-" (in "1-9") (* digit) eos)
                           (symbol-name face))
       'alternate-font))))

(defun emacsvox-eat--row-end (begin end)
  "Exclude unprinted trailing cells in the row from BEGIN to END.
EAT sets the face property on every graphic run, even for a nil face.
Spaces inserted while moving the cursor have no such property."
  (while (and (< begin end) (eq (char-before end) ?\s)
              (not (plist-member (text-properties-at (1- end)) 'face)))
    (setq end (1- end)))
  end)

(defun emacsvox-eat--wrap-p (newline width)
  "Return non-nil when the rendered row at NEWLINE wrapped at WIDTH.
EAT can retain an old wrap property when a menu erases and rewrites a
shorter row. Its rendered buffer uses one position per terminal cell."
  (and (get-text-property newline 'eat--t-wrap-line)
       (or (null width)
           (save-excursion
             (goto-char newline)
             ;; EAT marks existing text as a field between updates.  The
             ;; newly appended part alone can be shorter than the row.
             (let ((room (- width (- newline (pos-bol)))))
               (or (<= room 0)
                   ;; EAT wraps early if the next glyph cannot fit. The
                   ;; invisible leading cells carry its full display width.
                   (and (< (1+ newline) (point-max))
                        (get-text-property (1+ newline) 'invisible)
                        (> (or (get-text-property (1+ newline) 'eat--t-char-width) 1)
                           room))))))))

(defconst emacsvox-eat--prompt-status-faces
  '((eat-shell-prompt-annotation-running . running)
    (eat-shell-prompt-annotation-success . success)
    (eat-shell-prompt-annotation-failure . failure))
  "Public EAT prompt annotation faces and their semantic status.")

(defun emacsvox-eat--prompt-status-in-display (value &optional depth)
  "Return an EAT prompt status represented inside display VALUE.
DEPTH bounds traversal of standard face, string-property, list, and vector
display data.  Only EAT's public prompt annotation faces are recognized."
  (let ((depth (or depth 0)))
    (when (< depth 8)
      (cond
       ((symbolp value)
        (alist-get value emacsvox-eat--prompt-status-faces))
       ((stringp value)
        (let ((position 0)
              (length (length value))
              status)
          (while (and (< position length) (null status))
            (setq status
                  (or
                   (emacsvox-eat--prompt-status-in-display
                    (get-text-property position 'face value) (1+ depth))
                   (emacsvox-eat--prompt-status-in-display
                    (get-text-property position 'font-lock-face value)
                    (1+ depth))
                   (emacsvox-eat--prompt-status-in-display
                    (get-text-property position 'display value) (1+ depth))))
            (setq position
                  (or (next-property-change position value length)
                      length)))
          status))
       ((consp value)
        (or
         (emacsvox-eat--prompt-status-in-display (car value) (1+ depth))
         (emacsvox-eat--prompt-status-in-display (cdr value) (1+ depth))))
       ((vectorp value)
        (seq-some
         (lambda (item)
           (emacsvox-eat--prompt-status-in-display item (1+ depth)))
         value))))))

(defun emacsvox-eat--capture-prompt-status
    (beginning end cursor alternate-screen-p)
  "Return the latest public EAT prompt status in BEGINNING through END.
CURSOR bounds the search to annotations at or before the terminal cursor.
No main-screen prompt annotation is inferred on ALTERNATE-SCREEN-P."
  (unless alternate-screen-p
    (let ((limit (or cursor end))
          best-position
          best-status)
      (dolist (overlay (overlays-in beginning end))
        (when-let* ((position (overlay-start overlay))
                    ((<= beginning position limit))
                    (status
                     (emacsvox-eat--prompt-status-in-display
                      (overlay-get overlay 'before-string))))
          (when (or (null best-position) (>= position best-position))
            (setq best-position position
                  best-status status))))
      best-status)))

(defun emacsvox-eat--capture-display ()
  "Read the rendered EAT display through public terminal accessors."
  (when (emacsvox-eat--live-p)
    (let* ((beginning
            (marker-position (eat-term-display-beginning eat-terminal)))
           (end (marker-position (eat-term-end eat-terminal)))
           (cursor-marker (eat-term-display-cursor eat-terminal))
           ;; EAT returns an integer when its logical cursor is past the
           ;; right margin, and a marker at other positions.
           (cursor (and cursor-marker (+ 0 cursor-marker)))
           (alternate-screen
            (not (null (eat-term-in-alternative-display-p eat-terminal))))
           (size (eat-term-size eat-terminal)))
      (emacsvox-terminal--snapshot
       beginning end cursor
       (emacsvox-terminal--cursor-coordinates cursor beginning end)
       size (eat-term-cursor-type eat-terminal) alternate-screen
       (eat-term-title eat-terminal)
       (emacsvox-eat--capture-prompt-status beginning end cursor alternate-screen)
       (integerp cursor-marker)))))

(defconst emacsvox-eat--adapter
  '(:name "EAT" :owns-buffer emacsvox-eat--owns-buffer-p :live emacsvox-eat--live-p
    :capabilities (:cursor-visibility reported :alternate-screen reported
                   :concealment colours :protected-input explicit :redraw completed)
    :cursor emacsvox-eat--cursor :cursor-end emacsvox-eat--cursor-end
    :following emacsvox-eat--following-p :alternate emacsvox-eat--alternate-p
    :capture emacsvox-eat--capture-display :wrap emacsvox-eat--wrap-p :row-end emacsvox-eat--row-end
    :plain-face eat-term-font-0 :face-trait emacsvox-eat--face-trait
    :display-end emacsvox-eat--display-end :draft-start emacsvox-eat--draft-start
    :paste-bounds emacsvox-eat--paste-bounds :before-submit emacsvox-eat--remember-menu-submit)
  "Operations exposed by EAT and its Eshell integration.")

(provide 'emacsvox-eat-display)
;;; emacsvox-eat-display.el ends here

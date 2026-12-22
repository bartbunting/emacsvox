;;; emacsvox-terminal-motion.el --- Track terminal navigation keys  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, Audio Desktop, terminals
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

;; Track a movement from the key through intermediate redraws.  Associate
;; a change of focus or history with the key only while it is current.
;; Starting a new edit cancels any movement still awaiting a reply.

;;; Code:

(require 'emacsvox-terminal-editing)
(require 'emacsvox-terminal-focus)
(require 'emacsvox-terminal-menu)
(require 'emacsvox-terminal-comparison)
(require 'emacsvox-terminal-area)
(require 'emacsvox-terminal-prompt)

(eval-when-compile (require 'cl-lib))

(defvar-local emacsvox-terminal--recent-navigation-intent nil
  "Content-free terminal navigation intent awaiting its first screen update.")

(defvar-local emacsvox-terminal--pending-navigation-intent nil
  "Content-free terminal navigation intent for the current update burst.")

(defun emacsvox-terminal--take-navigation ()
  "Consume the motion associated with the current screen burst."
  (prog1 emacsvox-terminal--pending-navigation-intent (setq emacsvox-terminal--pending-navigation-intent nil)))

(defun emacsvox-terminal--cancel-navigation ()
  "Forget both unobserved keys and motion awaiting a settled display."
  (setq emacsvox-terminal--recent-navigation-intent nil
        emacsvox-terminal--pending-navigation-intent nil))

(defun emacsvox-terminal--reset-editing (&optional boundary)
  "Discard typing and movement that cannot cross BOUNDARY."
  (emacsvox-terminal--cancel-navigation)
  (emacsvox-terminal--reset-typing boundary))

(defun emacsvox-terminal--record-input (event)
  "Let typing supersede pending movement before recording EVENT."
  (emacsvox-terminal--cancel-navigation)
  (emacsvox-terminal--remember-typing event))

(defun emacsvox-terminal--check-navigation (intent)
  "Return live INTENT or record an unanswered movement at its deadline.
An idle terminal can reach the deadline without another redraw.  Use
the same check on review, before a repaint and when settling a burst."
  (when (and intent (= (plist-get intent :generation) emacsvox-terminal--generation))
    (if (<= (float-time) (plist-get intent :deadline))
        intent
      (unless (emacsvox-terminal--decision-reason)
        (emacsvox-terminal--diagnose-output 'retained 'movement-unconfirmed))
      nil)))

(defun emacsvox-terminal--alternate-history-start (old new navigation)
  "Locate recalled input when NAVIGATION replaces one shell field in OLD.
The prompt and the rest of the active region must survive in NEW.  A
clock update or output in a neighbouring pane can accompany the recall."
  (when-let* (((memq (plist-get navigation :direction) '(up down)))
              ((memq (plist-get navigation :unit) '(arrow history)))
              ((and (plist-get old :alternate-screen) (plist-get new :alternate-screen)))
              ((not (or (plist-get old :activity) (plist-get new :activity))))
              ((equal (plist-get old :size) (plist-get new :size)))
              (row (plist-get new :cursor-row))
              ((equal row (plist-get old :cursor-row)))
              ((equal row (plist-get navigation :cursor-row)))
              (start (emacsvox-terminal--shell-input-start old))
              ((equal start (emacsvox-terminal--shell-input-start new)))
              (area (emacsvox-terminal--application-area new))
              ((emacsvox-terminal--same-area-p (emacsvox-terminal--application-area old) area))
              (top (plist-get area :top))
              (bottom (plist-get area :bottom))
              ((<= top row (1- bottom)))
              (before (plist-get old :rows))
              (after (plist-get new :rows))
              ((= (length before) (length after)))
              ((not (equal (nth row before) (nth row after))))
              ((equal (substring (nth row before) 0 start) (substring (nth row after) 0 start))))
    (when (cl-loop for y from top below bottom
                   for a on (nthcdr top before) for b on (nthcdr top after)
                   always (or (= row y) (equal (car a) (car b))))
      start)))

(defun emacsvox-terminal--settled-navigation (baseline snapshot diff navigation)
  "Add confirmed NAVIGATION from BASELINE to SNAPSHOT to DIFF."
  (when (and (emacsvox-terminal--check-navigation navigation)
             (not (plist-get navigation :ambiguous)))
    (when (emacsvox-terminal--alternate-editing-p)
      (setq diff (plist-put diff :alternate-editing t))
      (when (emacsvox-terminal--status-refresh-p baseline snapshot 'allow-motion)
        (setq diff (plist-put diff :status-refresh t)))
      (when-let* (((not emacsvox-terminal--alternate-multiline-input-p))
                  (start (emacsvox-terminal--alternate-history-start baseline snapshot navigation)))
        (setq diff (plist-put diff :history-start start))))
    (when-let* ((focus
                 (emacsvox-terminal--likely-focus-change
                  baseline snapshot diff navigation)))
      (setf (plist-get focus :screen-serial) emacsvox-terminal--update-serial
            (plist-get focus :observed-at) (float-time)
            (plist-get diff :likely-focus) focus))
    (setq diff (plist-put diff :navigation navigation)))
  diff)

(defun emacsvox-terminal--current-navigation-intent ()
  "Return current terminal navigation intent, clearing it when stale."
  (setq emacsvox-terminal--recent-navigation-intent
        (emacsvox-terminal--check-navigation emacsvox-terminal--recent-navigation-intent)))

(defun emacsvox-terminal--merge-pending-navigation-intent (intent)
  "Merge content-free navigation INTENT into the current update burst."
  (if (null emacsvox-terminal--pending-navigation-intent)
      (setq emacsvox-terminal--pending-navigation-intent (copy-sequence intent))
    (if (and
         (eq (plist-get emacsvox-terminal--pending-navigation-intent :direction)
             (plist-get intent :direction))
         ;; Left and C-b, or Right and C-f, still form one movement.
         ;; The arrow distinction only shortens the wait for a single key.
         (or (memq (plist-get intent :direction) '(left right))
             (eq (plist-get emacsvox-terminal--pending-navigation-intent :unit)
                 (plist-get intent :unit))))
        (progn
          (setq emacsvox-terminal--pending-navigation-intent
                (plist-put
                 emacsvox-terminal--pending-navigation-intent :count
                 (1+
                  (or
                   (plist-get
                    emacsvox-terminal--pending-navigation-intent :count)
                   1))))
          (setq emacsvox-terminal--pending-navigation-intent
                (plist-put
                 emacsvox-terminal--pending-navigation-intent :deadline
                 (max
                  (plist-get
                   emacsvox-terminal--pending-navigation-intent :deadline)
                  (plist-get intent :deadline)))))
      (setq emacsvox-terminal--pending-navigation-intent
            (plist-put
             emacsvox-terminal--pending-navigation-intent :ambiguous t)))))

(defun emacsvox-terminal--record-navigation-intent (direction &optional unit view)
  "Record content-free terminal navigation in DIRECTION and optional UNIT on VIEW."
  (let* ((now (float-time))
         (screen
          (or view emacsvox-terminal--screen-snapshot
              (ignore-errors (emacsvox-terminal--capture-view)))))
    ;; Two keys before the first paint need the same wait as a repeated
    ;; arrow.  Keep the direction but drop the single-arrow distinction.
    (when (and (eq unit 'arrow) (memq direction '(left right))
               emacsvox-terminal--recent-navigation-intent
               (<= now (plist-get emacsvox-terminal--recent-navigation-intent :deadline)))
      (setq unit nil))
    (emacsvox-terminal--take-input-echo)
    (setq emacsvox-terminal--recent-navigation-intent
          (list
           :generation emacsvox-terminal--generation
           :direction direction
           :unit unit
           :wrap-limit (when (eq unit 'word)
                         (emacsvox-terminal--wrapped-row-limit screen (eq direction 'forward)))
           :started-at now
           :deadline (+ now emacsvox-terminal--navigation-timeout)
           :count 1
           :cursor-offset (plist-get screen :cursor-offset)
           :cursor-row (plist-get screen :cursor-row)
           :cursor-column (plist-get screen :cursor-column)
           :cursor-past-margin (plist-get screen :cursor-past-margin)
           :input-row-offset emacsvox-terminal--input-row-offset
           :input-start-row emacsvox-terminal--input-start-row))))

(defun emacsvox-terminal--navigation-for-update (old new navigation)
  "Return NAVIGATION when the change from OLD to NEW can consume it."
  ;; A redraw in another pane can leave the active view unchanged.
  ;; Reserve the arrow until the application moves or the key expires.
  (if (or (and navigation
               (or (memq (plist-get navigation :direction) '(up down))
                   (emacsvox-terminal--alternate-editing-p))
               (or (emacsvox-terminal--status-refresh-p old new)
                   (and (plist-get new :layout)
                        (equal (plist-get old :layout) (plist-get new :layout))
                        (equal (plist-get old :text) (plist-get new :text))
                        (plist-get (emacsvox-terminal--screen-diff old new) :unchanged))))
          (and (memq (plist-get navigation :direction) '(up down))
               (emacsvox-terminal--automatic-eligible-p)
               (not (plist-get new :alternate-screen))
               (equal (car (plist-get old :size)) (car (plist-get new :size)))
               (equal (plist-get old :text) (plist-get new :text))
               (emacsvox-terminal--question-menu (plist-get new :rows)
                                                 (plist-get new :cursor-row)
                                                 (car (plist-get new :size)))))
      nil
    (setq emacsvox-terminal--recent-navigation-intent nil)
    navigation))

(provide 'emacsvox-terminal-motion)
;;; emacsvox-terminal-motion.el ends here

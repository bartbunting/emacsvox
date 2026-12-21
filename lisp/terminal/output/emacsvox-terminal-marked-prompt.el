;;; emacsvox-terminal-marked-prompt.el --- Track shell prompt marks  -*- lexical-binding: t; -*-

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

;; Keep prompt ranges out of command output even when the shell paints
;; them across several updates.  Only announce a fresh prompt that was
;; eligible when it started and when it ended.

;;; Code:

(require 'emacsvox-terminal-capture)
(require 'emacsvox-terminal-output)
(eval-when-compile (require 'cl-lib))

(defvar-local emacsvox-terminal--prompt-ranges nil
  "Bounded rendered prompt ranges, newest first, as owned marker pairs.
An unfinished prompt has a nil end marker.")

(defvar-local emacsvox-terminal--prompt-overflow-p nil
  "Non-nil when too many prompts make the current output burst ambiguous.")

(defvar-local emacsvox-terminal--prompt-eligible-p nil
  "Non-nil when the current shell prompt began in eligible foreground state.")

(defvar-local emacsvox-terminal--pending-prompt nil
  "Bounded, redacted ready prompt awaiting foreground presentation.")

(defvar-local emacsvox-terminal--last-prompt nil
  "Most recently identified prompt, bounded and concealed-redacted.")

(defvar-local emacsvox-terminal--prompt-result-pending-p nil
  "Non-nil between a parsed shell result and the end of the next prompt.")

(defvar-local emacsvox-terminal--prompt-identity nil
  "Owned start marker and redacted text for deduplicating prompt redraws.")

(defun emacsvox-terminal--forget-prompt-range (range)
  "Release owned markers in prompt RANGE."
  (set-marker (car range) nil)
  (when (cdr range) (set-marker (cdr range) nil)))

(defun emacsvox-terminal--discard-prompt (&optional ineligible)
  "Drop a pending announcement, also ignoring unfinished prompts if INELIGIBLE."
  (setq emacsvox-terminal--pending-prompt nil)
  (when ineligible (setq emacsvox-terminal--prompt-eligible-p nil)))

(defun emacsvox-terminal--clear-prompt-state ()
  "Discard retained prompt content and owned marker ranges."
  (mapc #'emacsvox-terminal--forget-prompt-range emacsvox-terminal--prompt-ranges)
  (when emacsvox-terminal--prompt-identity
    (set-marker (car emacsvox-terminal--prompt-identity) nil))
  (setq emacsvox-terminal--prompt-result-serial 0
        emacsvox-terminal--prompt-result-pending-p nil
        emacsvox-terminal--prompt-identity nil
        emacsvox-terminal--prompt-ranges nil
        emacsvox-terminal--prompt-overflow-p nil
        emacsvox-terminal--prompt-eligible-p nil
        emacsvox-terminal--pending-prompt nil
        emacsvox-terminal--last-prompt nil))

(defun emacsvox-terminal--prune-prompt-ranges (frontier)
  "Release completed prompt ranges already passed by FRONTIER."
  (setq emacsvox-terminal--prompt-ranges
        (cl-delete-if
         (lambda (range)
           (when (and (cdr range)
                      (or (not (marker-buffer (car range)))
                          (and frontier (<= (cdr range) frontier))))
             (emacsvox-terminal--forget-prompt-range range)
             t))
         emacsvox-terminal--prompt-ranges)))

(defun emacsvox-terminal--finish-prompt-chunk (frontier)
  "Release marks through FRONTIER after discarding an ambiguous chunk."
  (when emacsvox-terminal--prompt-overflow-p
    (setq emacsvox-terminal--prompt-overflow-p nil)
    (emacsvox-terminal--prune-prompt-ranges frontier)))

(defun emacsvox-terminal--begin-marked-prompt (frontier eligible)
  "Remember ELIGIBLE at prompt start and clear old marks through FRONTIER."
  (emacsvox-terminal--prune-prompt-ranges frontier)
  (when (>= (length emacsvox-terminal--prompt-ranges) emacsvox-terminal--maximum-output-lines)
    (mapc #'emacsvox-terminal--forget-prompt-range emacsvox-terminal--prompt-ranges)
    (setq emacsvox-terminal--prompt-ranges nil
          emacsvox-terminal--prompt-overflow-p t))
  (push (cons (point-marker) nil) emacsvox-terminal--prompt-ranges)
  (setq emacsvox-terminal--last-prompt nil
        emacsvox-terminal--prompt-eligible-p eligible)
  'start)

(defun emacsvox-terminal--prompt-text (begin end)
  "Return bounded speech for a marked prompt between BEGIN and END."
  (let ((visible (emacsvox-terminal--visible-output begin end emacsvox-terminal--maximum-output-characters)))
    (emacsvox-terminal--bounded-output
     (split-string (concat (car visible) (when (cdr visible) " … prompt truncated")) "\n"))))

(defun emacsvox-terminal--command-result ()
  "Mark the next view as a new command result, even for identical cells."
  (cl-incf emacsvox-terminal--prompt-result-serial))

(defun emacsvox-terminal--remember-prompt (text eligible begin)
  "Retain marked prompt TEXT starting at BEGIN and queue it when ELIGIBLE."
  (when emacsvox-terminal--prompt-identity
    (set-marker (car emacsvox-terminal--prompt-identity) nil))
  (setq emacsvox-terminal--prompt-identity (cons (copy-marker begin) text)
        emacsvox-terminal--last-prompt text)
  (when eligible (setq emacsvox-terminal--pending-prompt (or text ""))))

(defun emacsvox-terminal--end-marked-prompt (eligible)
  "Close an open prompt at point and queue it if both ends were ELIGIBLE.
Return the end event even for a duplicate.  The collector still
needs the boundary to exclude input echo."
  (when-let* ((range (car emacsvox-terminal--prompt-ranges))
              ((null (cdr range))) (begin (car range)) ((<= begin (point))))
    (when emacsvox-terminal--prompt-result-pending-p
      (setq emacsvox-terminal--prompt-result-pending-p nil)
      (emacsvox-terminal--command-result))
    (setcdr range (point-marker))
    (let* ((text (emacsvox-terminal--prompt-text begin (point)))
           (repeated (and emacsvox-terminal--prompt-identity
                          (= begin (car emacsvox-terminal--prompt-identity))
                          (equal text (cdr emacsvox-terminal--prompt-identity)))))
      (emacsvox-terminal--remember-prompt
       text (and (not repeated) emacsvox-terminal--prompt-eligible-p eligible) begin))
    'end))

(defun emacsvox-terminal--observe-prompt-command (command frontier eligible)
  "Track parsed shell COMMAND at point with output FRONTIER and ELIGIBLE state.
Return a start or end event only for a confirmed prompt boundary."
  (pcase command
    ("e;G" (setq emacsvox-terminal--prompt-result-pending-p nil))
    ((rx string-start "e;H;" (+ digit) string-end)
     ;; Count a fast command only when the prompt annotations change.
     (setq emacsvox-terminal--prompt-result-pending-p t)
     nil)
    ("e;J"
     ;; A new shell cycle differs from Readline repainting the same prompt.
     (when emacsvox-terminal--prompt-identity
       (set-marker (car emacsvox-terminal--prompt-identity) nil))
     (setq emacsvox-terminal--prompt-identity nil))
    ("e;B" (emacsvox-terminal--begin-marked-prompt frontier eligible))
    ("e;C" (emacsvox-terminal--end-marked-prompt eligible))))

(defun emacsvox-terminal--output-pieces (begin end)
  "Return BEGIN through END with known prompt ranges removed.
The result contains buffer-bound pairs only, with at most one more piece than
the bounded prompt-range list.  Text is redacted separately before retention."
  (let ((cursor begin) pieces)
    (dolist (range (reverse emacsvox-terminal--prompt-ranges))
      (let ((start (max begin (min end (car range))))
            (finish (max begin (min end (or (cdr range) end)))))
        (when (> start cursor) (push (cons cursor start) pieces))
        (setq cursor (max cursor finish))))
    (when (< cursor end) (push (cons cursor end) pieces))
    (nreverse pieces)))

(provide 'emacsvox-terminal-marked-prompt)
;;; emacsvox-terminal-marked-prompt.el ends here

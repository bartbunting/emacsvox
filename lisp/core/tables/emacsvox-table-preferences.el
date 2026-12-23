;;; emacsvox-table-preferences.el --- Table reading preferences  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Bart Bunting
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Bart Bunting <bart@ursys.com.au>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop tables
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

;; Resolve buffer, mode and common choices without loading the table
;; commands or speech services.  Keep older Agent Shell choices scoped
;; to its transcript and viewport until you explicitly choose inheritance.

;;; Code:

(require 'cl-lib)
(require 'seq)

(defgroup emacsvox-table-reader nil
  "Read logical tables in place."
  :group 'emacsvox)

(defcustom emacsvox-table-reader-titles '(column)
  "Default titles spoken with logical table cells."
  :type '(set (const column) (const row))
  :group 'emacsvox-table-reader)

(defcustom emacsvox-table-reader-empty-cell-phrase nil
  "What to say for an empty cell in Org and shared table reading.
With nil or a blank phrase, Org's own table commands say “space”
and the shared reader says “blank” in all modes.  A phrase such as
“No value” replaces both.  Org also uses it when you ask for an
empty header alone.  Copying still gives you the original contents."
  :type '(choice (const :tag "Use each reader's wording" nil)
                 (string :tag "Shared phrase"))
  :group 'emacsvox-table-reader)

(defcustom emacsvox-table-reader-data-position 'first
  "Whether table cell data precedes or follows its titles."
  :type '(choice (const first) (const last))
  :group 'emacsvox-table-reader)

(defcustom emacsvox-table-reader-movement-speech 'row
  "What plain Up and Down read while navigating a table.
Control-Meta arrows always read the destination cell."
  :type '(choice (const row) (const cell)) :group 'emacsvox-table-reader)
(defcustom emacsvox-table-reader-activation nil
  "When table reading starts.
Nil uses each adapter's default: automatic in Agent Shell and HTML mail in
Notmuch, and on demand elsewhere.  An explicit choice applies to modes
without an override."
  :type '(choice (const :tag "Mode defaults" nil)
                 (const automatic) (const on-demand)) :group 'emacsvox-table-reader)
(defcustom emacsvox-table-reader-coordinates nil
  "Whether table movement also announces the destination coordinates."
  :type 'boolean :group 'emacsvox-table-reader)
(defcustom emacsvox-table-reader-entry-detail 'full
  "Whether entering a table announces its dimensions as well as the cell."
  :type '(choice (const full) (const brief)) :group 'emacsvox-table-reader)
(defcustom emacsvox-table-reader-repeat-titles t
  "Whether movement repeats titles that were already spoken.
When nil, omit unchanged row and column titles on consecutive cell moves.
Explicit inspection always uses the selected titles."
  :type 'boolean :group 'emacsvox-table-reader)
(defcustom emacsvox-table-reader-edge-action 'leave
  "Whether plain row movement leaves a table or stops at its edge.
Control-Meta arrows and application lists always stop."
  :type '(choice (const leave) (const stop)) :group 'emacsvox-table-reader)
(defcustom emacsvox-table-reader-mode-preferences nil
  "Table preferences by major mode.
Each entry is (MODE . ((SETTING . VALUE) ...)).  SETTING is titles,
data-position, movement-speech, activation, coordinates, entry-detail,
repeat-titles or edge-action.  VALUE inherit explicitly follows common
defaults, including when an older Agent Shell option is set.
Agent Shell transcript and viewport share the agent-shell-mode entry."
  :type '(alist :key-type symbol :value-type (alist :key-type symbol :value-type sexp))
  :group 'emacsvox-table-reader)

(defconst emacsvox-table-reader--options
  '((titles . emacsvox-table-reader-titles)
    (data-position . emacsvox-table-reader-data-position)
    (movement-speech . emacsvox-table-reader-movement-speech)
    (activation . emacsvox-table-reader-activation)
    (coordinates . emacsvox-table-reader-coordinates)
    (entry-detail . emacsvox-table-reader-entry-detail)
    (repeat-titles . emacsvox-table-reader-repeat-titles)
    (edge-action . emacsvox-table-reader-edge-action)))
(defvar-local emacsvox-table-reader--buffer-preferences nil
  "Explicit temporary choices, including inherit to ignore older local values.")
(defvar emacsvox-table-reader--preference-mode nil
  "Adapter's mode while running an operation outside its usual major mode.")
(defconst emacsvox-table-reader--legacy-options
  '((titles . emacsvox-agent-shell-table-titles)
    (data-position . emacsvox-agent-shell-table-data-position))
  "Earlier options that apply only to Agent Shell.")
(defvar emacsvox-table-reader--legacy-preexisting nil
  "Legacy options already bound before their initial definition.")
(defvar emacsvox-table-reader--legacy-assigned nil
  "Legacy options assigned after definition, even to their old default.")
(defvar emacsvox-table-reader--legacy-watching nil)
(defvar-local emacsvox-table-reader--last-titles nil
  "Row and column titles remembered for consecutive movement.")

(defun emacsvox-table-reader--mode ()
  "Return the settings mode, grouping both Agent Shell reading views."
  (or emacsvox-table-reader--preference-mode
      (when (derived-mode-p 'agent-shell-mode 'agent-shell-viewport-view-mode)
        'agent-shell-mode)
      major-mode))

(defun emacsvox-table-reader--legacy-watch (symbol _value operation where)
  "Record explicit assignments to legacy SYMBOL with OPERATION and WHERE."
  (when (eq operation 'set)
    (if (bufferp where)
        (with-current-buffer where
          ;; The variable itself records a local legacy choice.
          (setq emacsvox-table-reader--last-titles nil))
      (cl-pushnew symbol emacsvox-table-reader--legacy-assigned))))

(defun emacsvox-table-reader--remember-legacy ()
  "Record existing choices before Agent Shell defines its table options."
  (unless emacsvox-table-reader--legacy-watching
    (dolist (entry emacsvox-table-reader--legacy-options)
      (when (boundp (cdr entry))
        (cl-pushnew (cdr entry) emacsvox-table-reader--legacy-preexisting)))))

(defun emacsvox-table-reader--watch-legacy ()
  "Observe future legacy assignments without changing or saving values."
  (unless emacsvox-table-reader--legacy-watching
    (dolist (entry emacsvox-table-reader--legacy-options)
      (add-variable-watcher (cdr entry) #'emacsvox-table-reader--legacy-watch))
    (setq emacsvox-table-reader--legacy-watching t)))

(defun emacsvox-table-reader--legacy-origin (symbol)
  "Return the strongest evidence of a prior choice for SYMBOL."
  (cond ((get symbol 'saved-value) 'saved)
        ((get symbol 'customized-value) 'customized)
        ((memq symbol emacsvox-table-reader--legacy-assigned) 'assigned)
        ((memq symbol emacsvox-table-reader--legacy-preexisting) 'preexisting)))

(defun emacsvox-table-reader--mode-choice (key)
  "Return the most specific mode entry for KEY, retaining explicit nil."
  (let ((mode (emacsvox-table-reader--mode)) choice)
    (while (and mode (not choice))
      (setq choice (assq key (alist-get mode emacsvox-table-reader-mode-preferences))
            mode (get mode 'derived-mode-parent)))
    choice))

(defun emacsvox-table-reader--resolve (key)
  "Return (:value VALUE :source SCOPE) for table preference KEY.
An explicit nil title list is a value, never an inheritance marker."
  (let* ((option (alist-get key emacsvox-table-reader--options))
         (buffer-choice (assq key emacsvox-table-reader--buffer-preferences))
         (mode-choice (emacsvox-table-reader--mode-choice key))
         (legacy (and (eq (emacsvox-table-reader--mode) 'agent-shell-mode)
                      (alist-get key emacsvox-table-reader--legacy-options)))
         (legacy-bound (and legacy (boundp legacy)))
         (origin (and legacy-bound (emacsvox-table-reader--legacy-origin legacy)))
         (old-default (if (eq key 'titles) '(column) 'first))
         (local-inherit (eq (cdr buffer-choice) 'inherit))
         value source)
    (cond
     ((and buffer-choice (not local-inherit))
      (setq value (cdr buffer-choice) source 'buffer))
     ((and (not local-inherit) (local-variable-p option))
      (setq value (symbol-value option) source 'buffer))
     ((and (not local-inherit) legacy-bound (local-variable-p legacy))
      (setq value (symbol-value legacy) source 'legacy-buffer))
     (mode-choice
      (if (eq (cdr mode-choice) 'inherit)
          (setq value (default-value option) source 'common)
        (setq value (cdr mode-choice) source 'mode)))
     ((and legacy-bound (or origin (not (equal (default-value legacy) old-default))))
      (setq value (default-value legacy)
            source (if (and (equal value old-default) (eq origin 'preexisting))
                       'legacy-ambiguous 'legacy-mode)))
     (t (setq value (default-value option) source 'common)))
    (when (and (eq key 'activation) (null value))
      (setq value (if (memq (emacsvox-table-reader--mode)
                            '(agent-shell-mode notmuch-show-mode))
                      'automatic 'on-demand)
            source 'built-in))
    (list :value value :source source)))

(defun emacsvox-table-reader--preference (key)
  "Return the effective value for table preference KEY."
  (plist-get (emacsvox-table-reader--resolve key) :value))

(defun emacsvox-table-reader--toggle-title (titles title)
  "Toggle TITLE in TITLES, keeping column before row."
  (let ((updated (if (memq title titles) (remq title titles) (cons title titles))))
    (seq-filter (lambda (item) (memq item updated)) '(column row))))

(provide 'emacsvox-table-preferences)
;;; emacsvox-table-preferences.el ends here

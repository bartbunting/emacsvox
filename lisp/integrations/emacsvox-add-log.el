;;; emacsvox-add-log.el --- Speech-enable add-log  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop ChangeLogs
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
;; Speech-enable Changelog mode

;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-input-protection)

;;;  define personalities

(defgroup emacsvox-add-log nil
  "Customize Emacsvox for change-log-mode and friends."
  :group 'emacsvox)

(voice-setup-add-map
 '(
   (change-log-acknowledgment voice-smoothen)
   (change-log-conditionals voice-animate)
   (change-log-email voice-lighten)
   (change-log-function voice-bolden-extra)
   (change-log-file voice-bolden)
   (change-log-email voice-lighten)
   (change-log-list voice-lighten)
   (change-log-name voice-lighten-extra)
   (change-log-date voice-monotone-extra)
   ))

;;; Source visits and comment history

(defvar change-log-find-tail)
(defvar emacsvox--message-presenter)
(defvar emacsvox--quiet-progress-text)
(declare-function emacsvox-compile--take-next-error "emacsvox-compile")
(declare-function emacsvox-speak--present-source-line "emacsvox-speak")
(declare-function emacsvox-speak--remember-visited-path "emacsvox-speak-status" (source))

(defun emacsvox-add-log--file (name)
  "Keep speech marks on NAME from the file match in the ChangeLog."
  ;; A search backwards uses group four.  The source lookup still needs
  ;; the original match data to compare two possible files.
  (save-match-data
    (if-let* (name (start (or (match-beginning 2) (match-beginning 4))))
        (emacsvox--protect-choice-text name start (+ start (length name)))
      name)))

(defun emacsvox-add-log--tag (match)
  "Keep marks on the tag at the position returned in MATCH.
The position can be at either end of the name or inside it."
  (if-let* ((tag (car match)) (at (cdr match)))
      (save-match-data
        (save-excursion
          (save-restriction
            (widen)
            (goto-char at)
            (goto-char (max (pos-bol) (- at (length tag))))
            (let ((case-fold-search nil))
              (if (search-forward tag (min (point-max) (+ at (length tag))) t)
                  (cons (emacsvox--protect-choice-text tag (match-beginning 0) (point)) at)
                match)))))
    match))

(defun emacsvox-add-log--visit (target original &rest args)
  "Read the destination reached by TARGET through ORIGINAL with ARGS.
A failed lookup leaves the last preview window in place.  Use the
window returned by this search, even when it is not selected."
  (let ((kind (cond ((ems-interactive-p target)
                     (if (eq target 'change-log-goto-source) 'preview 'jump))
                    ((and (eq target 'change-log-next-error)
                          (fboundp 'emacsvox-compile--take-next-error))
                     (emacsvox-compile--take-next-error)))))
    (if (not kind) (apply original args)
      (let ((file (symbol-function 'change-log-search-file-name))
            (tag (symbol-function 'change-log-search-tag-name))
            (previous (and (eq last-command 'change-log-goto-source) change-log-find-tail))
            paths result)
        (cl-letf (((symbol-function 'change-log-search-file-name)
                   (lambda (where)
                     (let ((name (emacsvox-add-log--file (funcall file where))))
                       (when (emacsvox-aural--marked-string-p name)
                         (push (if (file-name-absolute-p name) name
                                 (concat default-directory name)) paths))
                       name)))
                  ((symbol-function 'change-log-search-tag-name)
                   (lambda (&rest params) (emacsvox-add-log--tag (apply tag params)))))
          (setq result (apply original args)))
        (when-let* ((window (cond ((windowp result) result)
                                  ((bufferp result) (get-buffer-window result t))
                                  ((not (equal result previous)) (car-safe result))))
                    ((window-live-p window)))
          (with-selected-window window
            (mapc #'emacsvox-speak--remember-visited-path paths)
            (emacsvox-speak--present-source-line 'add-log (eq kind 'preview))))
        result))))

(dolist (target '(change-log-find-file change-log-next-error change-log-goto-source))
  (advice-add (if (eq target 'change-log-goto-source) 'change-log-goto-source-internal target)
              :around (apply-partially #'emacsvox-add-log--visit target)
              '((name . emacsvox))))

(defun emacsvox-add-log--history (target original &rest args)
  "Speak the comment recalled by TARGET after ORIGINAL indents it with ARGS."
  (if (not (ems-interactive-p target)) (apply original args)
    (let* ((tick (buffer-chars-modified-tick))
           (emacsvox--quiet-progress-text "Indenting region...")
           (outer (bound-and-true-p emacsvox--message-presenter))
           (emacsvox--message-presenter
            (lambda (arguments result)
              (or (equal (car arguments) "Comment %d")
                  (equal result "Indenting region...done")
                  (and outer (funcall outer arguments result))))))
      (prog1 (apply original args)
        (when (and (/= tick (buffer-chars-modified-tick)) (mark) (< (mark) (point)))
          (emacsvox-aural-submit
           (emacsvox-aural-source-substring (mark) (point))
           :module 'add-log :occasion 'navigation :facts '(:events (focus-entered))
           :compatibility-actions (list (emacsvox-aural-compatibility-icon 'large-movement))
           :delivery-policy 'replaceable :replacement-key 'add-log-history
           :interruption-policy 'lane))))))

(dolist (target '(add-log-edit-prev-comment add-log-edit-next-comment))
  (advice-add target :around (apply-partially #'emacsvox-add-log--history target)
              '((name . emacsvox))))

(provide 'emacsvox-add-log)

;;; emacsvox-add-log.el ends here

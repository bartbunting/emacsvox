;;; emacsvox-diff-mode.el --- Speech-enable DIFF -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop diff-mode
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
;; DIFF-MODE  support.
;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-advice-editing)
(require 'diff-mode)

;;;  Faces from  diff-mode.el

(voice-setup-add-map
 '(
   (diff-added voice-brighten)
   (diff-changed voice-animate)
   (diff-context voice-monotone-extra)
   (diff-file-header voice-bolden)
   (diff-function voice-smoothen)
   (diff-header voice-bolden-extra)
   (diff-hunk-header voice-bolden-medium)
   (diff-index voice-monotone-extra)
   (diff-indicator-added voice-animate)
   (diff-indicator-changed voice-lighten)
   (diff-indicator-removed voice-smoothen)
   (diff-nonexistent voice-monotone-extra)
   (diff-refine-added voice-lighten)
   (diff-refine-changed voice-brighten-medium)
   (diff-refine-removed voice-smoothen)
   (diff-removed voice-smoothen-extra)))

;;;  Advice Interactive Commands:

(dolist (target '(diff-next-complex-hunk diff-hunk-prev diff-hunk-next
                  diff-file-next diff-file-prev))
  (advice-add target :around
              (apply-partially #'emacsvox--code-movement-around
                               'diff-mode target 'large-movement 'before)
              '((name . emacsvox))))

(defvar emacsvox-speak--reading-transform-function)
(declare-function emacsvox-compile--take-next-error "emacsvox-compile")
(declare-function emacsvox-speak--present-source-line "emacsvox-speak")
(declare-function emacsvox-speak--remember-visited-path "emacsvox-speak-status" (source))
(declare-function emacsvox-speak--marked-components "emacsvox-speak-status" (text path))
(declare-function emacsvox-speak--copy-path-masks "emacsvox-speak-status" (target source offset))

(defun emacsvox-diff-mode--paths ()
  "Return marked names from the current patch header."
  (save-excursion
    (save-restriction
      (widen)
      (when (ignore-errors (diff-beginning-of-file) t)
        (let ((end (pos-eol 2)) (case-fold-search nil) paths)
          (while (save-excursion
                   (and (zerop (forward-line -1)) (looking-at-p diff-file-junk-re)))
            (forward-line -1))
          (while (re-search-forward
                  (rx bol
                      (or (seq (or "--- " "+++ " "*** " "Index: ") (group (+ (not (any "\t\n")))))
                          (seq "diff " (* "-" (+ (not space)) (+ blank))
                               (group (+ (not space))) (+ blank) (group (+ (not space))))))
                  end t)
            (dolist (n '(1 2 3))
              (when-let* ((from (match-beginning n))
                          (name (save-match-data (emacsvox--plain-copy-source from (match-end n))))
                          ((emacsvox-aural--marked-string-p name)))
                (push name paths))))
          paths)))))

(defun emacsvox-diff-mode--prompt (paths directory)
  "Keep marks from PATHS when Diff suggests a missing file in DIRECTORY."
  (dolist (name paths)
    (let ((file (expand-file-name name directory)))
      (when (equal (minibuffer-prompt) (format "Use file %s: " file))
        (emacsvox--protect-default-copies
         (emacsvox-speak--marked-components file name) (list (+ (point-min) (length "Use file "))))
        (let ((input (minibuffer-contents-no-properties)))
          (when (member input (list file (abbreviate-file-name file)))
            (emacsvox--protect-default-copies
             (emacsvox-speak--marked-components input name) (list (minibuffer-prompt-end)))))))))

(defun emacsvox-diff-mode--remember-path (name directory)
  "Match header NAME against the visited file relative to DIRECTORY.
Diff tries successively shorter paths, dropping prefixes like a/ and b/."
  (when buffer-file-name
    (while (and name (not (equal (expand-file-name name directory) buffer-file-name)))
      (setq name (diff-filename-drop-dir name)))
    (when name
      (emacsvox-speak--remember-visited-path
       (if (file-name-absolute-p name) name (concat directory name))))))

(defun emacsvox-diff-mode--row (location reverse)
  "Return the patch row for LOCATION, accounting for REVERSE lookup.
Next Error starts on the hunk header.  Find the first line of the
version that matched, skipping changes to the other version."
  (save-excursion
    (beginning-of-line)
    (when (looking-at diff-hunk-header-re)
      (let ((new (xor reverse (nth 5 location)))
            (style (char-after)))
        (goto-char (match-end 0))
        (if (eq style ?@)
            (progn
              (forward-line 1)
              (while (memq (char-after) (list (if new ?- ?+) ?\\))
                (forward-line 1)))
          (when new
            (cond ((eq style ?*) (re-search-forward diff-context-mid-hunk-header-re nil t))
                  ((save-excursion (beginning-of-line) (looking-at-p "[0-9,]+c"))
                   (re-search-forward "^---$" nil t))))
          (forward-line 1))))
    (let ((start (pos-bol)) (end (pos-eol)))
      (emacsvox--protect-choice-text (buffer-substring-no-properties start end) start end))))

(defun emacsvox-diff-mode--reader (row)
  "Keep marks from ROW on an exact copy of the changed line.
The destination still supplies its own folds, highlighting and mode reader."
  (let ((reader (bound-and-true-p emacsvox-speak--reading-transform-function)))
    (lambda (text start end unit)
      ;; Unified diffs have one prefix character, context and normal diffs two.
      (when-let* ((offset (- (length row) (length text)))
                  ((memq offset '(1 2)))
                  ((member (substring row 0 offset) '(" " "+" "-" "  " "+ " "- " "! " "< " "> ")))
                  ((string-suffix-p text row))
                  (line (substring row offset)))
        (setq text (emacsvox-speak--copy-path-masks text line 0))
        (pcase-dolist (`(,from ,to ,props) (object-intervals line))
          (when (emacsvox-aural-voice-inaudible-p (plist-get props 'personality))
            (put-text-property from to 'personality 'inaudible text))))
      (if reader (funcall reader text start end unit) text))))

(defun emacsvox-diff-mode--visit (original &rest args)
  "Speak the old or new source reached by ORIGINAL with ARGS."
  (let ((kind (if (ems-interactive-p 'diff-goto-source) 'jump
                (when (fboundp 'emacsvox-compile--take-next-error)
                  (emacsvox-compile--take-next-error)))))
    (if (not kind) (apply original args)
      (let ((locate (symbol-function 'diff-find-source-location))
            directory paths line location)
        ;; A mouse event can move point to a different hunk before lookup.
        (cl-letf (((symbol-function 'diff-find-source-location)
                   (lambda (&rest params)
                     (save-match-data
                       (setq directory default-directory
                             paths (emacsvox-diff-mode--paths)))
                     (setq location
                           (if (not paths) (apply locate params)
                             (minibuffer-with-setup-hook
                                 (lambda () (emacsvox-diff-mode--prompt paths directory))
                               (apply locate params))))
                     (when (cadr location)
                       (setq line (save-match-data
                                    (emacsvox-diff-mode--row location (cadr params)))))
                     location)))
          (prog1 (apply original args)
            (when (eq (current-buffer) (car location))
              (dolist (name paths) (emacsvox-diff-mode--remember-path name directory))
              ;; Without a line offset Diff falls back to an estimated
              ;; position.  It can be past the last line of a shorter file.
              (when (cadr location)
                (let ((emacsvox-speak--reading-transform-function (emacsvox-diff-mode--reader line)))
                  (emacsvox-speak--present-source-line 'diff-mode (eq kind 'preview)))))))))))

(advice-add 'diff-goto-source :around #'emacsvox-diff-mode--visit '((name . emacsvox)))

(provide 'emacsvox-diff-mode)

;;; emacsvox-diff-mode.el ends here

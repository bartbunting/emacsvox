;;; emacsvox-supercite.el --- Speech enable SC  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, supercite, mail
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

;; Speech-enable supercite.

;;; Code:

;;;  requires
(require 'emacsvox-preamble)
(require 'supercite)

;;;  Advice

(declare-function emacsvox--speak-region-result "emacsvox-advice-editing")
(declare-function emacsvox--present-yank "emacsvox-advice")
(defvar emacsvox-aural-module)
(defvar emacsvox--message-presenter)

(defconst emacsvox-supercite--regions
  '((sc-cite-region . "Cited")
    (sc-recite-region . "Re-cited")
    (sc-uncite-region . "Uncited")))

(defun emacsvox-supercite--edit-region (original start end &rest args)
  "Report the effect of ORIGINAL on START through END, passing ARGS through."
  (if-let* ((entry (assq ems--interactive-fn-name emacsvox-supercite--regions))
            ((ems-interactive-p (car entry))))
      ;; Supercite can rewrite an identical prefix.  Compare the affected
      ;; lines, including prefixes to the left of a partial selection.
      (let* ((count (count-lines start end))
             (first (copy-marker (save-excursion (goto-char start) (pos-bol))))
             (last (copy-marker (save-excursion (goto-char end) (pos-eol)) t))
             (before (buffer-substring-no-properties first last)))
        (unwind-protect
            (prog1 (apply original start end args)
              (let ((emacsvox-aural-module 'supercite))
                (if (equal before (buffer-substring-no-properties first last))
                    (emacsvox--speak-region-result "No change")
                  (emacsvox--speak-region-result
                   (format "%s %d selected line%s" (cdr entry) count (if (= count 1) "" "s"))
                   'edit nil 'mark-object))))
          (set-marker first nil)
          (set-marker last nil)))
    (apply original start end args)))

(dolist (entry emacsvox-supercite--regions)
  (advice-add (car entry) :around #'emacsvox-supercite--edit-region))

(defun emacsvox-supercite--insert (original &rest args)
  "Read just the citation or reference inserted by ORIGINAL with ARGS."
  (if-let* ((command (cl-find-if #'ems-interactive-p
                                 '(sc-insert-citation sc-insert-reference))))
      ;; Citations go at the start of the line and restore point.  A
      ;; reference goes at point and can use an empty header style.
      (let* ((start (copy-marker (if (eq command 'sc-insert-citation)
                                     (pos-bol) (point))))
             (end (copy-marker start t))
             (draft (current-buffer))
             (outer (bound-and-true-p emacsvox--message-presenter))
             ;; Keep the chooser's style message, then let the paste
             ;; confirm the result when Supercite returns to the draft.
             (emacsvox--message-presenter
              (lambda (arguments text)
                (or (and (eq (current-buffer) draft)
                         (equal (car arguments) "Ref header %d [%d line%s]: %s"))
                    (and outer (funcall outer arguments text))))))
        (unwind-protect
            (prog1 (apply original args)
              (when (and (marker-buffer start) (< start end))
                (with-current-buffer (marker-buffer start)
                  (save-mark-and-excursion
                    (goto-char end)
                    (set-marker (mark-marker) start)
                    (emacsvox--present-yank nil 'supercite)))))
          (set-marker start nil)
          (set-marker end nil)))
    (apply original args)))

(advice-add 'sc-insert-citation :around #'emacsvox-supercite--insert)
(advice-add 'sc-insert-reference :around #'emacsvox-supercite--insert)

(defun emacsvox--advice-sc-open-line-after (count)
  "Report the COUNT line breaks that Supercite inserted."
  (when (and (ems-interactive-p 'sc-open-line) (> count 0))
    (let ((emacsvox-aural-module 'supercite))
      (emacsvox--speak-region-result
       (if (= count 1) "Inserted a line break" (format "Inserted %d line breaks" count))
       'edit 'line-created 'open-object))))

(advice-add 'sc-open-line :after
            #'emacsvox--advice-sc-open-line-after)

(provide 'emacsvox-supercite)

;;; emacsvox-supercite.el ends here

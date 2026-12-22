;;; emacsvox-terminal-draft-completion.el --- Complete editable terminal input  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Bart Bunting
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Bart Bunting <bart@ursys.com.au>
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

;; Line editors offer the unsent text to Emacs completion.  Keep the draft
;; boundaries for later field checks, even after the editor has widened.
;; Tab sent to a running application uses the screen reader separately.

;;; Code:

(defvar ems--interactive-fn-name)

(defvar emacsvox-terminal--draft-completion-function #'funcall
  "Run a draft completion thunk with any temporary interface bindings.")

(defvar emacsvox-terminal--draft-finish-hook nil
  "Functions that release a completion interface when line editing ends.")

(defun emacsvox-terminal--draft-predicate (predicate)
  "Check PREDICATE in the same editable range on subsequent commands."
  (let ((start (copy-marker (point-min)))
        (end (copy-marker (point-max) t)))
    (lambda ()
      (and (eq (marker-buffer start) (current-buffer))
           (<= (point-min) start (point) end (point-max))
           (save-restriction
             (narrow-to-region start end)
             (funcall predicate))))))

(defun emacsvox-terminal--run-draft-command (command)
  "Keep COMMAND's narrowed input for the provider's later field checks."
  (let* ((provider completion-in-region-function)
         (completion-in-region-function
          (lambda (beg end table &optional pred)
            (let ((completion-in-region-function provider)
                  (completion-in-region-mode-predicate
                   (when completion-in-region-mode-predicate
                     (emacsvox-terminal--draft-predicate completion-in-region-mode-predicate))))
              (funcall provider beg end table pred)))))
    (funcall command)))

(defun emacsvox-terminal--complete-draft (command)
  "Run an interactive completion COMMAND restricted to the editable input.
COMMAND narrows to the draft and calls `completion-at-point'.  Its provider
may recheck the field after COMMAND has restored the full terminal."
  (let ((ems--interactive-fn-name 'completion-at-point))
    (funcall emacsvox-terminal--draft-completion-function
             (lambda () (emacsvox-terminal--run-draft-command command)))))

(defun emacsvox-terminal--finish-draft ()
  "Release any completion interface enabled temporarily for this draft."
  (run-hooks 'emacsvox-terminal--draft-finish-hook))

(defun emacsvox-terminal--complete-input (start &optional end)
  "Offer only input from START to END or the end of the buffer to Emacs."
  (save-restriction
    (narrow-to-region start (or end (point-max)))
    (emacsvox-terminal--complete-draft #'completion-at-point)))

(provide 'emacsvox-terminal-draft-completion)
;;; emacsvox-terminal-draft-completion.el ends here

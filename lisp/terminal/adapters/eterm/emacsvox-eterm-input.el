;;; emacsvox-eterm-input.el --- Observe Emacs Term input  -*- lexical-binding: t; -*-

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

;; Term encodes keys in character mode and passes a complete draft to
;; its chosen sender in line mode.  Observe each at the point of dispatch.

;;; Code:

(require 'emacsvox-eterm-display)
(require 'emacsvox-terminal-input)
(require 'emacsvox-terminal-draft-completion)
(require 'emacsvox-terminal-line-feedback)

(defvar term-input-sender)
(declare-function shell-completion-vars "shell" ())

(defun emacsvox-eterm--input-ready-p ()
  "Whether the active Term process accepts ordinary input."
  (and (emacsvox-terminal--attached-p emacsvox-eterm--adapter)
       (not emacsvox-terminal--secure-input-active-p)
       (not (emacsvox-terminal--protected-row-p))
       emacsvox-terminal--active-process
       (eq (get-buffer-process (current-buffer)) emacsvox-terminal--active-process)))

(defun emacsvox-eterm--line-delete (original count)
  "Read a deletion when ORIGINAL removes COUNT characters locally."
  (emacsvox-terminal--delete-in-draft 'term-delchar-or-maybe-eof original count))

(defun emacsvox-eterm--try-completion ()
  "Offer shell completion without reporting a miss before indentation."
  (unless (memq #'comint-completion-at-point completion-at-point-functions)
    (shell-completion-vars))
  (let ((completion-fail-discreetly t))
    (emacsvox-terminal--complete-input)))

(defun emacsvox-eterm--complete-line ()
  "Try shell completion on the editable line, then fall back to indentation.
A prefix argument or an active region requests indentation directly."
  (interactive)
  (let* ((draft (emacsvox-terminal--draft-at-point))
         (local (and draft (emacsvox-eterm--input-ready-p) (emacsvox-terminal--foreground-p)))
         (generation emacsvox-terminal--generation)
         (complete (and local (not (or current-prefix-arg (use-region-p) buffer-read-only))
                        (save-excursion (skip-chars-backward " \t\n" (car draft)) (> (point) (car draft))))))
    (unless (and complete (emacsvox-eterm--try-completion))
      ;; Emacs widens before calling the indentation function. Narrow
      ;; inside it so it cannot replace whitespace in the prompt.
      (let* ((tab-always-indent (if (eq tab-always-indent 'complete) t tab-always-indent))
             (indent indent-line-function)
             (indent-line-function
              (if (or (not draft) (eq indent 'indent-to-left-margin)) indent
                (lambda ()
                  (when-let* ((current (emacsvox-terminal--draft-at-point)))
                    (with-restriction (car current) (cdr current)
                      (let ((indent-line-function indent)) (funcall indent))))))))
        (prog1 (call-interactively #'indent-for-tab-command)
          (when (and local (eql generation emacsvox-terminal--generation)
                     (emacsvox-eterm--input-ready-p) (emacsvox-terminal--draft-at-point))
            (emacsvox-terminal--remember-line-result (if complete 'miss-indent 'indent))))))))

(defun emacsvox-eterm--raw-key-p ()
  "Recognise commands that forward the current event to Term."
  (and (term-in-char-mode)
       last-command-event
       (memq this-command
             '(term-send-raw term-send-raw-meta emacsvox-eterm-maybe-send-raw
               term-send-left term-send-right term-send-up term-send-down
               term-send-ctrl-left term-send-ctrl-right term-send-ctrl-up term-send-ctrl-down
               term-send-home term-send-end term-send-prior term-send-next
               term-send-insert term-send-del term-send-backspace))))

(defun emacsvox-eterm--send-raw (original chars)
  "Let ORIGINAL send CHARS unchanged, observing keyboard input and pastes."
  (cond
   ((not (emacsvox-eterm--input-ready-p)) (funcall original chars))
   ((and (memq this-command '(term-paste term-mouse-paste term--xterm-paste
                              emacsvox-eterm-paste-register))
         (stringp chars) (not (string-empty-p chars)))
    ;; The register command already plays the yank icon.
    (emacsvox-terminal--deliver-paste
     chars (lambda () (funcall original chars))
     (unless (eq this-command 'emacsvox-eterm-paste-register)
       #'emacsvox-terminal--present-paste)))
   ((emacsvox-eterm--raw-key-p)
    (emacsvox-terminal--deliver-input 1 last-command-event (lambda () (funcall original chars))))
   (t (funcall original chars))))

(defun emacsvox-eterm--send-input (original)
  "Observe the draft ORIGINAL actually submits, including recalled input."
  (if (not (emacsvox-eterm--input-ready-p))
      (funcall original)
    (let* ((sender term-input-sender)
           (term-input-sender
            (lambda (process input)
              (let ((send (lambda () (funcall sender process input))))
                (if (term-in-line-mode)
                    (emacsvox-terminal--deliver-line input send)
                  ;; Switching back to character mode transfers the draft
                  ;; without a newline.  Suppress its echo until Return.
                  (emacsvox-terminal--deliver-paste input send))))))
      (funcall original))))

(defun emacsvox-eterm--install-input ()
  "Observe raw keystrokes, local deletions and submitted lines."
  (advice-add 'term-delchar-or-maybe-eof :around #'emacsvox-eterm--line-delete)
  (advice-add 'term-send-raw-string :around #'emacsvox-eterm--send-raw)
  (advice-add 'term-send-input :around #'emacsvox-eterm--send-input))

(provide 'emacsvox-eterm-input)
;;; emacsvox-eterm-input.el ends here

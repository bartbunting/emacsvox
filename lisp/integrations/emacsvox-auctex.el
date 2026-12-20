;;; emacsvox-auctex.el --- Speech enable AucTeX -- -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: emacsvox, audio interface to emacs AUCTEX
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
;; Speech-enables the AucTeX package.  AucTeX, now available from
;; ELPA, has been my authoring environment of choice for writing LaTeX
;; since 1991.
;;; Code:

;;; Dependencies and declarations:

(require 'emacsvox-preamble)
(require 'emacsvox-advice-editing)

;;; Forward variable declarations:

(defvar imenu-create-index-function)
(defvar imenu-generic-expression)

;;;  voice locking:

;; faces from AUCTeX 11
(voice-setup-add-map
 '(
   (font-latex-bold-face voice-bolden)
   (font-latex-doctex-documentation-face voice-monotone-medium)
   (font-latex-doctex-preprocessor-face voice-brighten-medium)
   (font-latex-italic-face voice-animate)
   (font-latex-math-face voice-brighten-extra)
   (font-latex-sedate-face voice-smoothen)
   (font-latex-string-face voice-lighten)
   (font-latex-subscript-face voice-smoothen)
   (font-latex-superscript-face voice-brighten)
   (font-latex-verbatim-face voice-monotone-extra)
   (font-latex-warning-face voice-bolden-and-animate)
   ))

;;;   Marking structured objects:

(defvar emacsvox-auctex--advice nil
  "Current AUCTeX targets and their native advice functions.")

(defun emacsvox--advice-LaTeX-fill-paragraph-after (&rest _)
  "speak."
  (when (ems-interactive-p 'LaTeX-fill-paragraph)
    (emacsvox-icon 'fill-object)))

(defun emacsvox--advice-LaTeX-mark-section-after (&rest _)
  "Speak the first line. \nAlso provide an auditory icon. "
  (when (ems-interactive-p 'LaTeX-mark-section)
    (emacsvox-speak-line) (emacsvox-icon 'mark-object)))

(defun emacsvox--advice-LaTeX-mark-environment-after (&rest _)
  "Speak the first line. \nAlso provide an auditory icon. "
  (when (ems-interactive-p 'LaTeX-mark-environment)
    (emacsvox-speak-line) (emacsvox-icon 'mark-object)))

;;;   delimiter matching:

(defun emacsvox--advice-LaTeX-find-matching-begin-after (&rest _)
  "speak."
  (when (ems-interactive-p 'LaTeX-find-matching-begin)
    (emacsvox-speak-line)))

(defun emacsvox--advice-LaTeX-find-matching-end-after (&rest _)
  "speak."
  (when (ems-interactive-p 'LaTeX-find-matching-end)
    (emacsvox-speak-line)))

(declare-function LaTeX-backward-up-environment "latex" (&optional arg))
(declare-function LaTeX-environment-name-regexp "latex" ())

(defun emacsvox-auctex--restore-environment (reopen)
  "Carry explicit speech marks to a generated end name and optional REOPEN."
  (save-match-data
    (save-excursion
      (let ((case-fold-search nil)
            (next (pos-bol)))
        ;; Use AUCTeX's nesting and comment rules.  Its default
        ;; document environment may have no corresponding opening.
        (when-let* ((close (search-backward "\\end{" (pos-bol 0) t))
                    ((LaTeX-backward-up-environment 1))
                    ((re-search-forward
                      (concat "{" (LaTeX-environment-name-regexp) "}") close t))
                    (from (match-beginning 1))
                    (to (match-end 1))
                    (name (buffer-substring from to))
                    (mask (emacsvox-aural-source-substring from to)))
          (goto-char close)
          (dolist (tag (if reopen '("\\end{" "\\begin{") '("\\end{")))
            (when (equal tag "\\begin{") (goto-char next))
            (when (search-forward (concat tag name "}") (pos-eol) t)
              (let* ((end (1- (point))) (start (- end (length name))))
                (emacsvox--restore-inserted-masks start mask)
                (emacsvox--restore-inserted-voices start end name)))))))))

(defun emacsvox--advice-LaTeX-close-environment-after (&optional reopen)
  "Read the inserted line and preserve marks if REOPEN repeats the name."
  (emacsvox-auctex--restore-environment reopen)
  (when (ems-interactive-p 'LaTeX-close-environment)
    (save-excursion
      (forward-line -1)
      (emacsvox-auctex--edit 'LaTeX-close-environment nil 'close-object))))

(cl-loop
 for target in
 '(TeX-insert-dollar TeX-insert-quote)
 for advice-function = (intern (format "emacsvox--advice-%s-around" target))
 do
 (eval
  `(defun ,advice-function (original &rest arguments)
     "Speak quotes that were inserted."
     (let ((origin (point))
           (result (apply original arguments)))
       (when (ems-interactive-p ',target)
         (emacsvox-speak-region origin (point)))
       result)))
 (push (list target :around advice-function) emacsvox-auctex--advice))

;;;   Inserting structures

(defun emacsvox--advice-TeX-newline-after (&rest _)
  "speak to indicate indentation."
  (when (ems-interactive-p 'TeX-newline)
    (emacsvox-speak-line)))

(defun emacsvox-auctex--edit (command &optional start line-cue)
  "Read the edit by COMMAND from START to point or the line with LINE-CUE."
  (let* ((facts (list :role 'code-construct :events '(object-changed)
                      :code-edit-kind command))
         (object (list command (or start (line-beginning-position))
                       (if start (point) (line-end-position)))))
    (if start
        (when (< start (point))
          (if-let* ((text (emacsvox-speak-region-content start (point))))
              (emacsvox-aural-submit
               (emacsvox-speak--line-object text object)
               :module 'auctex :occasion 'edit :facts facts)
            (emacsvox-speak-region start (point))))
      (let ((emacsvox-aural-submission-module 'auctex)
            (emacsvox-aural-submission-occasion 'edit)
            (emacsvox-aural-submission-facts facts))
        (emacsvox-speak--present-physical-line
         nil (when line-cue (list (emacsvox-aural-compatibility-icon line-cue)))
         object)))))

(defun emacsvox--advice-LaTeX-insert-item-after (&rest _)
  "Read a new item once, including its text."
  (when (ems-interactive-p 'LaTeX-insert-item)
    (emacsvox-auctex--edit 'LaTeX-insert-item)))

(defun emacsvox--advice-LaTeX-environment-after (&rest _)
  "speak, by speaking\nthe opening line of the newly inserted environment. "
  (when (ems-interactive-p 'LaTeX-environment)
    (emacsvox-icon 'open-object) (emacsvox-read-previous-line)))

(defun emacsvox--advice-TeX-insert-macro-around (original &rest args)
  "Read a direct macro insertion.  Leave list items to their own command."
  (if (not (ems-interactive-p 'TeX-insert-macro))
      (apply original args)
    (let ((source (current-buffer)) (origin (point))
          (tick (buffer-chars-modified-tick)))
      (prog1 (apply original args)
        (when (and (eq source (current-buffer))
                   (/= tick (buffer-chars-modified-tick)))
          (emacsvox-auctex--edit 'TeX-insert-macro origin))))))

;;;   Commenting chunks:

(defun emacsvox--advice-TeX-comment-or-uncomment-paragraph-after (&rest _)
  "Provide spoken and auditory feedback. "
  (when (ems-interactive-p 'TeX-comment-or-uncomment-paragraph)
    (emacsvox-speak-line) (emacsvox-icon 'select-object)))

;;;   Debugging tex

(defun emacsvox--advice-TeX-next-error-after (&rest _)
  "Speak the error line. "
  (when (ems-interactive-p 'TeX-next-error)
    (emacsvox-icon 'item) (emacsvox-speak-line)))

;;;   Hooks

;; We add imenu settings to LaTeX-mode-hook

(add-hook  'LaTeX-mode-hook
           #'(lambda ()
               (require 'imenu)
               (setq imenu-create-index-function
                     'imenu-default-create-index-function)
               (setq imenu-generic-expression
                     '(
                       (nil
                        "^ *\\\\\\(sub\\)*section{\\([^}]+\\)"
                        2)))))

;;;  advice font changes 

(defvar TeX-font-list)

(defun emacsvox--advice-TeX-font-around (original replace what)
  "Read a font edit in the document that received it."
  (if (not (ems-interactive-p 'TeX-font))
      (funcall original replace what)
    (let ((source (current-buffer)) (origin (point))
          (tick (buffer-chars-modified-tick)))
      (prog1 (funcall original replace what)
        ;; Unknown keys open Help.  A font entry may request replacement
        ;; even when the command had no prefix, as Delete Font does.
        (when (and (eq source (current-buffer))
                   (/= tick (buffer-chars-modified-tick)))
          (let ((entry (assq what TeX-font-list)))
            (emacsvox-auctex--edit
             'TeX-font
             (unless (or replace (eq t (nth 3 entry)) (eq t (nth 5 entry)))
               origin))))))))

(dolist
    (entry
     '((LaTeX-fill-paragraph :after
        emacsvox--advice-LaTeX-fill-paragraph-after)
       (LaTeX-mark-section :after
        emacsvox--advice-LaTeX-mark-section-after)
       (LaTeX-mark-environment :after
        emacsvox--advice-LaTeX-mark-environment-after)
       (LaTeX-find-matching-begin :after
        emacsvox--advice-LaTeX-find-matching-begin-after)
       (LaTeX-find-matching-end :after
        emacsvox--advice-LaTeX-find-matching-end-after)
       (LaTeX-close-environment :after
        emacsvox--advice-LaTeX-close-environment-after)
       (TeX-newline :after emacsvox--advice-TeX-newline-after)
       (LaTeX-insert-item :after
        emacsvox--advice-LaTeX-insert-item-after)
       (LaTeX-environment :after
        emacsvox--advice-LaTeX-environment-after)
       (TeX-insert-macro :around
        emacsvox--advice-TeX-insert-macro-around)
       (TeX-comment-or-uncomment-paragraph :after
        emacsvox--advice-TeX-comment-or-uncomment-paragraph-after)
       (TeX-next-error :after emacsvox--advice-TeX-next-error-after)
       (TeX-font :around emacsvox--advice-TeX-font-around)))
  (push entry emacsvox-auctex--advice))

(defun emacsvox-auctex--install-advice ()
  "Install advice for functions present in current AUCTeX."
  (dolist (entry emacsvox-auctex--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target where function '((name . emacsvox)))))))

(dolist (feature '(tex latex))
  (eval-after-load feature #'emacsvox-auctex--install-advice))

;;;  tex utils:

(defun emacsvox-auctex-end-of-word (arg)
  "move to end of word"
  (interactive "p")
  (forward-word (or arg 1)))

(defun emacsvox-auctex-comma-at-end-of-word ()
  "Move to the end of current word and add a comma."
  (interactive)
  (forward-word 1)
  (insert-char ?,))

(defun emacsvox-auctex-lacheck-buffer-file ()
  "Run Lacheck on current buffer."
  (interactive)
  (unless buffer-file-name
    (user-error "Buffer is not visiting a file"))
  (compile (concat "lacheck " (shell-quote-argument buffer-file-name))))

(defun emacsvox-auctex-tex-tie-current-word (n)
  "Tie the next n  words."
  (interactive "P")
  (or n (setq n 1))
  (while
      (> n 0)
    (setq n (- n 1))
    (forward-word 1)
    (delete-horizontal-space)
    (insert-char 126 1))
  (forward-word 1))

(provide  'emacsvox-auctex)

;;; emacsvox-auctex.el ends here

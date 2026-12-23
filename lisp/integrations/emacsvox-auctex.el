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
(require 'emacsvox-input-protection)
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
                    (mask (emacsvox-aural--source-masks from to)))
          (goto-char close)
          (dolist (tag (if reopen '("\\end{" "\\begin{") '("\\end{")))
            (when (equal tag "\\begin{") (goto-char next))
            (when (search-forward (concat tag name "}") (pos-eol) t)
              (let* ((end (1- (point))) (start (- end (length name))))
                (emacsvox--restore-inserted-masks start mask)
                (emacsvox--restore-inserted-voices start end name)))))))))

(defun emacsvox--advice-LaTeX-close-environment-after (&optional reopen)
  "Read the closing line and any opening line added by REOPEN."
  (emacsvox-auctex--restore-environment reopen)
  (when (ems-interactive-p 'LaTeX-close-environment)
    (save-excursion
      (forward-line -1)
      (emacsvox-auctex--edit 'LaTeX-close-environment
                             (and reopen (pos-bol)) 'close-object
                             (and reopen (pos-eol 2))))))

(defun emacsvox-auctex--echo (command original args)
  "Echo an electric quote or dollar inserted by COMMAND with ARGS.
Leave literal self insertion to the regular typing hook.  Use the
quote strings that ORIGINAL resolved for the current language."
  (if (not (ems-interactive-p command))
      (apply original args)
    (let* ((source (current-buffer))
           (tick (buffer-chars-modified-tick))
           (size (buffer-size))
           (get-quotes (and (eq command 'TeX-insert-quote)
                            (fboundp 'TeX-get-quote-characters)
                            (symbol-function 'TeX-get-quote-characters)))
           quotes delegated
           (post-self-insert-hook
            (cons (lambda () (setq delegated t)) post-self-insert-hook)))
      (prog1 (if get-quotes
                 (cl-letf (((symbol-function 'TeX-get-quote-characters)
                            (lambda () (setq quotes (funcall get-quotes)))))
                   (apply original args))
               (apply original args))
        (when (and (not delegated) (eq source (current-buffer))
                   ;; Repeating an electric dollar can unwrap the selection.
                   (or (eq command 'TeX-insert-quote) (>= (buffer-size) size))
                   (/= tick (buffer-chars-modified-tick)) (> (point) (point-min))
                   (not (or executing-kbd-macro noninteractive)))
          (let* ((last-command-event (preceding-char))
                 (name (cl-loop
                        for text in quotes
                        for description in '("Opening quote" "Closing quote")
                        when (and (stringp text) (not (string-empty-p text))
                                  (not (equal text "\""))
                                  (<= (length text) (- (point) (point-min)))
                                  (equal text (buffer-substring-no-properties
                                               (- (point) (length text)) (point))))
                        return description)))
            (if (not name)
                (emacsvox-post-self-insert-hook)
              (tts-stop 'all)
              (when emacsvox-character-echo
                (emacsvox-speak--inserted-character last-command-event name)))))))))

(defun emacsvox--advice-TeX-insert-dollar-around (original &rest args)
  "Echo an inserted math delimiter once."
  (emacsvox-auctex--echo 'TeX-insert-dollar original args))

(defun emacsvox--advice-TeX-insert-quote-around (original &rest args)
  "Name an opening or closing quote with character echo."
  (emacsvox-auctex--echo 'TeX-insert-quote original args))

;;;   Inserting structures

(defun emacsvox--advice-TeX-newline-after (&rest _)
  "speak to indicate indentation."
  (when (ems-interactive-p 'TeX-newline)
    (emacsvox-speak-line)))

(defun emacsvox-auctex--edit (command &optional start cue end)
  "Read the edit by COMMAND with CUE.
Use START through END, defaulting to point, or the line without START."
  (let* ((facts (list :role 'code-construct :events '(object-changed)
                      :code-edit-kind command))
         (actions (when cue (list (emacsvox-aural-compatibility-icon cue))))
         (limit (or end (if start (point) (pos-eol))))
         (object (list command (or start (pos-bol)) limit)))
    (if start
        (when (< start limit)
          (if-let* ((text (emacsvox-speak-region-content start limit)))
              (emacsvox-aural-submit
               (emacsvox-speak--line-object text object)
               :module 'auctex :occasion 'edit :facts facts
               :compatibility-actions actions)
            (let ((emacsvox-speak--passage-icon cue))
              (emacsvox-speak-region start limit))))
      (let ((emacsvox-aural-submission-module 'auctex)
            (emacsvox-aural-submission-occasion 'edit)
            (emacsvox-aural-submission-facts facts))
        (emacsvox-speak--present-physical-line nil actions object)))))

(defun emacsvox--advice-LaTeX-insert-item-after (&rest _)
  "Read a new item once, including its text."
  (when (ems-interactive-p 'LaTeX-insert-item)
    (emacsvox-auctex--edit 'LaTeX-insert-item)))

(defvar LaTeX-after-insert-env-hook)
(defvar LaTeX-after-modify-env-hook)

(defun emacsvox--advice-LaTeX-environment-around (original change)
  "Read the opening line that ORIGINAL inserted or modified with CHANGE."
  (if (not (ems-interactive-p 'LaTeX-environment))
      (funcall original change)
    ;; AUCTeX can leave point anywhere in the body or after an inserted item.
    (let* ((source (current-buffer))
           opening
           (LaTeX-after-modify-env-hook
            (cons (lambda (_name _old start _end)
                    (when (and change (eq source (current-buffer)))
                      (setq opening (copy-marker start))))
                  LaTeX-after-modify-env-hook))
           (LaTeX-after-insert-env-hook
            (cons (lambda (_name start _end)
                    (when (and (not change) (eq source (current-buffer)))
                      (setq opening (copy-marker start))))
                  LaTeX-after-insert-env-hook)))
      (prog1 (funcall-interactively original change)
        (when (and opening (eq source (current-buffer)) (marker-position opening))
          (save-excursion
            (goto-char opening)
            (emacsvox-auctex--edit 'LaTeX-environment nil 'open-object)))))))

(defvar TeX-font-list)

(defun emacsvox-auctex--format (command original args)
  "Read the text formatted by interactive COMMAND using ORIGINAL and ARGS."
  (if (not (ems-interactive-p command))
      (apply original args)
    ;; Inserting a command around the selection can leave point at either
    ;; edge or inside the new braces.  Include insertions at both endpoints.
    (let* ((source (current-buffer))
           (tick (buffer-chars-modified-tick))
           (selected (use-region-p))
           (start (if selected (region-beginning) (point)))
           (end (and selected (copy-marker (region-end) t))))
      (prog1 (apply #'funcall-interactively original args)
        ;; An unknown font key opens Help.  A replacement, including
        ;; Delete Font, edits the surrounding command.
        (when (and (eq source (current-buffer))
                   (/= tick (buffer-chars-modified-tick)))
          (if (and (eq command 'TeX-font)
                   (let ((entry (assq (cadr args) TeX-font-list)))
                     (or (car args) (eq t (nth 3 entry)) (eq t (nth 5 entry)))))
              (emacsvox-auctex--edit command)
            (emacsvox-auctex--edit command start nil (and end (marker-position end)))))))))

(defun emacsvox--advice-TeX-insert-macro-around (original &rest args)
  "Read a direct macro insertion.  Leave list items to their own command."
  (emacsvox-auctex--format 'TeX-insert-macro original args))

(defun emacsvox--advice-TeX-font-around (original replace what)
  "Read the font command wrapping the selection or the changed line."
  (emacsvox-auctex--format 'TeX-font original (list replace what)))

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

;;;  Register the commands available in this version.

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
       (TeX-insert-quote :around emacsvox--advice-TeX-insert-quote-around)
       (TeX-insert-dollar :around emacsvox--advice-TeX-insert-dollar-around)
       (TeX-newline :after emacsvox--advice-TeX-newline-after)
       (LaTeX-insert-item :after
        emacsvox--advice-LaTeX-insert-item-after)
       (LaTeX-environment :around
        emacsvox--advice-LaTeX-environment-around)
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
  "Tie adjacent words with up to N tildes, one by default.
Replace spaces or tabs on this line.  Stop at punctuation or the end
of the line.  A universal prefix makes up to four ties."
  (interactive "p")
  (emacsvox--tie-tex-words n 'auctex 'emacsvox-auctex-tex-tie-current-word))

(provide  'emacsvox-auctex)

;;; emacsvox-auctex.el ends here

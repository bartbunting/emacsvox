;;; emacsvox-texinfo.el --- Speech enable texinfo -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, texinfo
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

;; This module speech enables net-texinfo mode

;;; Code:

;;; Dependencies and declarations:

(require 'emacsvox-preamble)
(require 'texinfo)
(require 'emacsvox-advice-editing)

;;;  voice locking

(defun emacsvox-texinfo-mode-hook ()
  "Setup Emacsvox extensions"
  
  (tts-apply-punctuation-mode-policy)
  (or tts-split-caps
      (tts-toggle-split-caps))
  (or emacsvox-audio-indentation
      (emacsvox-toggle-audio-indentation)))

(add-hook 'texinfo-mode-hook 'emacsvox-texinfo-mode-hook)

;;;  advice

(defconst emacsvox-texinfo--movements
  '(texinfo-next-environment-start texinfo-previous-environment-start
    texinfo-next-environment-end texinfo-previous-environment-end
    texinfo-to-environment-bounds)
  "Commands for moving among Texinfo environments.")

(dolist (target emacsvox-texinfo--movements)
  (when (fboundp target)
    (advice-add target :around
                (apply-partially #'emacsvox--code-movement-around
                                 'texinfo target 'large-movement 'before)
                '((name . emacsvox)))))

(declare-function emacsvox-speak--destination "emacsvox-speak-status")

(defun emacsvox--advice-texinfo-show-structure-after (&rest _)
  "Read the selected heading with its source line number.
Before the first heading, the Occur header contains a long regexp.
Report the selected buffer there.  An empty search has no Occur row."
  (when (and (ems-interactive-p 'texinfo-show-structure)
             (derived-mode-p 'occur-mode)
             (eq (current-buffer) (window-buffer)))
    (cond
     ((get-text-property (point) 'occur-target)
      (emacsvox--present-code-line 'texinfo 'open-object 'before))
     ((text-property-not-all (point-min) (point-max) 'occur-target nil)
      (let ((emacsvox-aural-submission-module 'texinfo))
        (emacsvox-speak--destination 'open-object))))))

(advice-add 'texinfo-show-structure :after #'emacsvox--advice-texinfo-show-structure-after)

(defconst emacsvox-texinfo--insertions
  '((close-object texinfo-insert-@end)
    (item texinfo-insert-@item)
    (open-object texinfo-insert-@node texinfo-insert-block texinfo-insert-@example
                 texinfo-insert-@quotation texinfo-insert-@table)
    (select-object texinfo-insert-braces texinfo-insert-@code texinfo-insert-@dfn
                   texinfo-insert-@email texinfo-insert-@emph texinfo-insert-@file
                   texinfo-insert-@kbd texinfo-insert-@noindent texinfo-insert-dwim-@ref
                   texinfo-insert-@samp texinfo-insert-@strong texinfo-insert-@var
                   texinfo-insert-@uref texinfo-insert-@url))
  "Texinfo insertion commands grouped by their existing edit cues.")

(defun emacsvox-texinfo--present (target cue start)
  "Read TARGET's edit at START and the destination with CUE."
  ;; Without a matching environment Texinfo still inserts a bare @end.
  (when (and (eq target 'texinfo-insert-@end)
             (save-excursion (goto-char start) (looking-at-p "@end[ \t]*$")))
    (setq cue 'select-object))
  (let ((emacsvox-aural-submission-module 'texinfo)
        (emacsvox-aural-submission-occasion 'edit)
        (emacsvox-aural-submission-facts
         (list :role 'code-construct :events '(object-changed) :code-edit-kind target))
        (lead (unless (<= (pos-bol) start (pos-eol))
                (save-excursion
                  (goto-char start)
                  (emacsvox-aural-source-substring (point) (pos-eol))))))
    (emacsvox-speak--present-physical-line
     nil (list (emacsvox-aural-compatibility-icon cue))
     (list target start (point)) nil lead)))

(declare-function emacsvox-replace--read-template "emacsvox-advice-search")
(declare-function emacsvox-replace--mark-template "emacsvox-advice-search")

(defun emacsvox-texinfo--read-block (reader &rest args)
  "Keep speech marks on the block name returned by READER with ARGS.
The same string supplies both directives and the next prompt default."
  (let ((completing-read-function reader))
    (emacsvox-replace--read-template
     (lambda () (emacsvox-replace--mark-template (apply reader args))))))

(defun emacsvox-texinfo--insert (target cue original &rest args)
  "Track the directive that TARGET actually inserts with ORIGINAL and ARGS.
The skeleton may wrap an active region, indent lines and leave point
on a different line.  Give the directive and destination one CUE."
  (if (not (ems-interactive-p target)) (apply original args)
    (let* ((source (current-buffer))
           (initial (if (eq target 'texinfo-insert-braces) ?{ ?@))
           (completing-read-function
            (if (eq target 'texinfo-insert-block)
                (apply-partially #'emacsvox-texinfo--read-block completing-read-function)
              completing-read-function))
           start
           (track (lambda (beg end _)
                    (when (and (not start) (eq source (current-buffer))
                               (< beg end) (eq (char-after beg) initial))
                      (setq start (copy-marker beg t))))))
      (unwind-protect
          (progn
            (add-hook 'after-change-functions track nil t)
            (prog1 (apply original args)
              (when (and start (eq source (current-buffer))
                         (eq (char-after start) initial))
                (emacsvox-texinfo--present target cue (marker-position start)))))
        (when start (set-marker start nil))
        (when (buffer-live-p source)
          (with-current-buffer source (remove-hook 'after-change-functions track t)))))))

(dolist (group emacsvox-texinfo--insertions)
  (dolist (target (cdr group))
    (when (fboundp target)
      (advice-add target :around
                  (apply-partially #'emacsvox-texinfo--insert target (car group))
                  '((name . emacsvox))))))

(defun emacsvox--advice-texinfo-insert-quote-around (original &rest args)
  "Echo the quote pair inserted by ORIGINAL or let Emacs echo a literal.
With a prefix in ARGS, Texinfo always delegates to self insertion."
  (if (not (ems-interactive-p 'texinfo-insert-quote)) (apply original args)
    (let* ((origin (point))
           (start (unless (car args) (- origin (length texinfo-open-quote))))
           delegated
           (post-self-insert-hook
            (cons (lambda () (setq delegated t)) post-self-insert-hook)))
      (prog1 (emacsvox--replace-punctuation start original args)
        (when (and (not delegated) (> (point) origin)
                   (not (or executing-kbd-macro noninteractive)))
          (tts-stop 'all)
          (when emacsvox-character-echo
            (let* ((text (buffer-substring-no-properties origin (point)))
                   (name (cond ((equal text texinfo-open-quote) "Opening quote")
                               ((equal text texinfo-close-quote) "Closing quote")))
                   (mask (emacsvox-aural--word-protection origin (point))))
              (unless (cl-loop for pos from origin below (point)
                               thereis (emacsvox-speak--muted-character-p pos))
                (emacsvox-speak--inserted-character
                 (preceding-char)
                 (if (and name mask)
                     (propertize name 'emacsvox-aural--password-source mask)
                   name))))))))))

(advice-add 'texinfo-insert-quote :around #'emacsvox--advice-texinfo-insert-quote-around)

(provide 'emacsvox-texinfo)

;;; emacsvox-texinfo.el ends here

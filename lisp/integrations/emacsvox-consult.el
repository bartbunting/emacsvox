;;; emacsvox-consult.el --- Speech-enable CONSULT  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2022, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop consult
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
;; CONSULT ==  A modern completing-read 
;; @itemize
;; @item Setup @code{consult-after-jump-hook} to speak  where we
;; land.
;; @item Advice needed interactive commands.
;; @item Map faces.
;; @item Setup: Put consult commands on @code{C-/}
;; @end itemize
;;; Code:

;;   Required modules

(eval-when-compile (require 'cl-lib) (require 'xref))
(require 'emacsvox-preamble)
(require 'emacsvox-aural-source)
(require 'emacsvox-aural-submission)
(eval-when-compile  (require 'consult "consult" 'no-error))
;;;  Map Faces:

(voice-setup-add-map 
 '(
   (consult-async-failed voice-lighten)
   (consult-async-finished voice-monotone)
   (consult-async-running voice-animate)
   (consult-async-split voice-brighten)
   (consult-bookmark voice-bolden)
   (consult-buffer voice-bolden)
   (consult-file voice-bolden)
   (consult-grep-context voice-animate)
   (consult-help voice-lighten)
   (consult-highlight-mark voice-animate)
   (consult-highlight-match voice-brighten)
   (consult-key voice-monotone)
   (consult-line-number voice-smoothen)
   (consult-line-number-prefix voice-lighten)
   (consult-line-number-wrapped voice-lighten)
   (consult-preview-insertion voice-bolden)
   (consult-preview-line voice-animate)
   (consult-preview-match voice-bolden)))

;;;  Interactive Commands:

'(
  consult-complex-command
  consult-flymake
  consult-focus-lines
  consult-global-mark
  consult-goto-line
  consult-history
  consult-isearch-backward
  consult-isearch-forward
  consult-isearch-history
  consult-keep-lines
  consult-kmacro
  consult-line
  consult-line-multi
  consult-mark
  consult-minor-mode-menu
  consult-mode-command
  consult-narrow
  consult-narrow-help
  consult-preview-at-point
  consult-preview-at-point-mode
  consult-register-store
  consult-theme
  )

(declare-function emacsvox-advice-completion--typed-text "emacsvox-advice-completion")
(declare-function emacsvox--text-for-insertion "emacsvox-advice-editing")

(declare-function emacsvox--protect-buffer-name "emacsvox-advice-input")

(defun emacsvox-consult--buffer-choice (pair)
  "Keep explicit title masks on the name in Consult's buffer PAIR."
  (if (and (stringp (car-safe pair)) (fboundp 'emacsvox--protect-buffer-name))
      (cons (emacsvox--protect-buffer-name (car pair)) (cdr pair))
    pair))

(defun emacsvox-consult--line-choice (choice &optional start end)
  "Keep speech marks from START to END on matching CHOICE.
The bounds default to the current line.
Consult can add a space for a mark at the end or an invisible suffix
to distinguish duplicate lines.  The choice has its own visibility."
  (let* ((start (or start (pos-bol))) (end (or end (pos-eol))) (len (- end start)))
    (if (or (zerop len)
            (not (string-prefix-p (buffer-substring-no-properties start end) choice)))
        choice
      (let* ((line (substring choice 0 len))
             (copy (emacsvox-advice-completion--typed-text line start end)))
        (if (eq copy line) choice
          ;; A voice in the document must not override a mute on a choice.
          (pcase-dolist (`(,from ,to ,props) (object-intervals line))
            (when-let* ((voice (plist-get props 'personality))
                        ((emacsvox-aural-voice-inaudible-p voice)))
              (put-text-property from to 'personality voice copy)))
          (concat (emacsvox--text-for-insertion copy) (substring choice len)))))))

(defun emacsvox-consult--marked-buffer-p ()
  "Return non-nil when the accessible text can have speech marks."
  (or (emacsvox-aural--password-input-start)
      (cl-some (lambda (property)
                 (text-property-not-all (point-min) (point-max) property nil))
               '(secret emacsvox--overlay-secret emacsvox-aural--password-source
                 eww-form personality))
      (cl-some (lambda (ov) (overlay-get ov 'secret))
               (overlays-in (point-min) (point-max)))))

(defun emacsvox-consult--line-choices (choices)
  "Retain explicit voices and protection on one buffer's line CHOICES."
  (let* ((first (and choices (car (get-text-property 0 'consult-location (car choices)))))
         (buffer (car-safe first)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        ;; Plain buffers can have thousands of matches.  Avoid touching
        ;; each candidate when there are no speech marks to retain.
        (when (emacsvox-consult--marked-buffer-p)
          (save-excursion
            (cl-loop for tail on choices
                     for choice = (car tail)
                     for pos = (car (get-text-property 0 'consult-location choice))
                     when (and (eq (car-safe pos) buffer) (integerp (cdr pos))
                               (<= (point-min) (cdr pos) (point-max)))
                     do (goto-char (cdr pos))
                     (setcar tail (emacsvox-consult--line-choice choice)))))))
    choices))

(declare-function consult--async-pipeline "consult")
(declare-function consult--async-transform "consult")
(defvar consult-grep-max-columns)

(defun emacsvox-consult--grep-choice (choice offset)
  "Keep speech marks when CHOICE from OFFSET matches the source line.
Consult can truncate the line.  A changed or unrelated buffer provides
no reliable source for the marks."
  (let ((len (- (length choice) offset))
        (size (- (pos-eol) (point))))
    (if (and (> len 0)
             (or (= len size)
                 (and (< len size) (equal len (bound-and-true-p consult-grep-max-columns)))))
        (let* ((content (substring choice offset))
               (copy (emacsvox-consult--line-choice content (point) (+ (point) len))))
          (if (eq copy content) choice (concat (substring choice 0 offset) copy)))
      choice)))

(defun emacsvox-consult--grep-rows (rows base)
  "Restore voice and redaction marks in a batch of grep ROWS rooted at BASE.
Look up each group of hits once, without visiting files.  Use Consult's
filename property since a name can itself contain a colon or a dash."
  (save-match-data
    (cl-loop with file with source with line with start
             for tail on rows
             for choice = (car tail)
             for name = (get-text-property 0 'consult--group choice)
             unless (equal file name) do
             (setq file name line 1 start 1
                   source (when-let* (((stringp name))
                                      (buf (get-file-buffer (expand-file-name name base))))
                            (with-current-buffer buf
                              (without-restriction
                                (and (emacsvox-consult--marked-buffer-p) buf)))))
             when (and source (string-prefix-p file choice)
                       (equal (length file)
                              (string-match "[:-]\\([0-9]+\\)[:-]" choice (length file))))
             do
             (let ((number (string-to-number (match-string 1 choice)))
                   (offset (match-end 0)))
               ;; Grep normally yields lines in order.  Advance from the last hit.
               (with-current-buffer source
                 (save-excursion
                   (without-restriction
                     (goto-char start)
                     (when (and (zerop (forward-line (- number line))) (bolp))
                       (setq line number start (point))
                       (setcar tail (emacsvox-consult--grep-choice choice offset)))))))))
  rows)

(defun emacsvox-consult--grep-format (formatter)
  "Keep marks from open files after FORMATTER adds filenames and line numbers."
  (let ((base default-directory))
    (consult--async-pipeline
     formatter
     (consult--async-transform
      (lambda (rows) (emacsvox-consult--grep-rows rows base))))))

(declare-function xref-item-location "xref")
(declare-function xref-item-summary "xref")
(declare-function emacsvox-xref--open-files "emacsvox-xref")
(declare-function emacsvox-xref--source-line "emacsvox-xref")

(defun emacsvox-consult--xref-key (choice)
  "Identify the file and source line of an Xref CHOICE."
  (when-let* ((item (get-text-property 0 'consult-xref choice))
              (location (xref-item-location item))
              ((xref-file-location-p location)))
    (cons (xref-file-location-file location) (xref-file-location-line location))))

(defun emacsvox-consult--xref-row (first rest start end)
  "Match the choices from FIRST up to REST against START to END.
Consecutive hits on one line can supply a piece each.  Other
backends repeat the whole line for each hit."
  (let* ((pos start)
         (pieces
          (and (not (eq (cdr first) rest))
               (equal (buffer-substring-no-properties start end)
                      (cl-loop for tail on first until (eq tail rest)
                               concat (xref-item-summary
                                       (get-text-property 0 'consult-xref (car tail))))))))
    (while (not (eq first rest))
      (let* ((choice (car first))
             (item (get-text-property 0 'consult-xref choice))
             (summary (xref-item-summary item))
             (size (length summary))
             (beg (if (= size (- end start)) start pos)))
        (when (and (or pieces (= size (- end start))) (string-suffix-p summary choice))
          (let* ((offset (- (length choice) size))
                 (line (substring choice offset))
                 (copy (emacsvox-consult--line-choice line beg (+ beg size))))
            (unless (eq copy line)
              (setcar first (concat (substring choice 0 offset) copy)))))
        (setq pos (+ beg size) first (cdr first))))))

(defun emacsvox-consult--xref-choices (choices)
  "Keep current marks on Xref CHOICES matching an open source line."
  (let ((files (emacsvox-xref--open-files)) (inhibit-field-text-motion t)
        (rest choices))
    (while rest
      (let* ((first rest)
             (item (get-text-property 0 'consult-xref (car first)))
             (key (emacsvox-consult--xref-key (car first))))
        (setq rest (cdr rest))
        (while (and key rest (equal key (emacsvox-consult--xref-key (car rest))))
          (setq rest (cdr rest)))
        (when item
          (emacsvox-xref--source-line
           (xref-item-location item) files
           (lambda (start end)
             (emacsvox-consult--xref-row first rest start end)))))))
  choices)

(with-eval-after-load 'consult-xref
  (when (fboundp 'consult-xref--candidates)
    (require 'emacsvox-xref)
    (advice-add 'consult-xref--candidates :filter-return #'emacsvox-consult--xref-choices
                '((name . emacsvox)))))

(defun emacsvox-consult--diagnostics (choices)
  "Keep the marks from each compilation message on its entry in CHOICES."
  (mapcar
   (lambda (choice)
     (if-let* ((pos (get-text-property 0 'consult--candidate choice))
               ((markerp pos)) (buffer (marker-buffer pos)))
         (with-current-buffer buffer
           (save-excursion
             (goto-char pos)
             (emacsvox-consult--line-choice choice (point))))
       choice))
   choices))

(defun emacsvox-consult--multi-lines (original buffers input callback)
  "Keep speech marks when ORIGINAL returns lines from BUFFERS for INPUT.
Consult calls CALLBACK with each buffer's matches in turn."
  (funcall original buffers input
           (lambda (lines)
             (funcall callback (emacsvox-consult--line-choices lines)))))

(defconst emacsvox-consult--yank-targets
  '(consult-yank-from-kill-ring consult-yank-pop consult-yank-replace)
  "Consult commands that insert a kill ring choice.")

(defvar emacsvox--yank-rows)
(declare-function emacsvox--present-yank "emacsvox-advice" (rows &optional module))

(defun emacsvox-consult--yank-around (original &rest args)
  "Report the insertion made by ORIGINAL with ARGS, including a replacement."
  ;; With no recent paste, Consult calls its chooser interactively.
  (if-let* (((not (bound-and-true-p emacsvox--yank-rows)))
            (command (cl-find-if #'ems-interactive-p emacsvox-consult--yank-targets)))
      (let ((emacsvox--yank-rows (list (current-buffer)))
            (start (and (eq command 'consult-yank-replace)
                        (eq last-command 'yank)
                        (mark t) (< (mark t) (point)) (mark t))))
        (prog1 (apply original args)
          (when-let* (((eq (car emacsvox--yank-rows) (current-buffer)))
                      (rows (nreverse (cdr emacsvox--yank-rows))))
            ;; Consult 20261004.957 sets mark at the old end after deleting
            ;; the paste.  A further yank-pop would delete the next words.
            ;; Only correct that displaced mark for a verified replacement.
            (when (and start (= start (nth 1 (car rows)))
                       (= (point) (nth 2 (car (last rows))))
                       (mark t) (> (mark t) (point)))
              (set-marker (mark-marker) start (current-buffer)))
            (emacsvox--present-yank rows 'consult))))
    (apply original args)))

(defvar emacsvox-show-point)
(declare-function emacsvox-speak--present-physical-line "emacsvox-speak")

(defun emacsvox-consult--location (&optional icon)
  "Read the destination of a Consult jump with its optional ICON."
  (let ((emacsvox-aural-submission-module 'consult)
        (emacsvox-aural-submission-occasion 'navigation)
        (emacsvox-aural-submission-facts '(:events (focus-entered))))
    (emacsvox-speak--present-physical-line
     nil (when icon (list (emacsvox-aural-compatibility-icon icon)))
     (list 'consult 'position (point)))))

(defun emacsvox-consult--register-command-p ()
  "Return non-nil for a register loaded from the list or the quick key."
  (or (ems-interactive-p 'consult-register-load)
      (ems-interactive-p 'consult-register)))

(defun emacsvox-consult--register-jump (&rest _)
  "Read the line when Consult successfully visits a register."
  (when (emacsvox-consult--register-command-p)
    (let ((emacsvox-show-point t))
      (emacsvox-consult--location 'large-movement))))

(defun emacsvox-consult--insert-register (original &rest args)
  "Call ORIGINAL with ARGS and report the text inserted by Consult."
  (if (not (emacsvox-consult--register-command-p))
      (apply original args)
    (let ((emacsvox--yank-rows (list (current-buffer))))
      (prog1 (apply original args)
        (emacsvox--present-yank (nreverse (cdr emacsvox--yank-rows)) 'consult)))))

;; Consult first tries to jump.  A failed jump can lead to an insertion.
;; Only the successful operation should produce a result.
(with-eval-after-load 'consult-register
  (advice-add 'jump-to-register :after #'emacsvox-consult--register-jump
              '((name . emacsvox-consult)))
  (advice-add 'insert-register :around #'emacsvox-consult--insert-register
              '((name . emacsvox-consult))))

(defun emacsvox-consult--bookmark-set (name &rest _)
  "Confirm the NAME Emacs stored, including a default chosen on empty input."
  (when (ems-interactive-p 'consult-bookmark)
    (emacsvox-aural-submit
     (concat "Set bookmark " (if (equal name (buffer-name))
                                 (emacsvox--protect-buffer-name name)
                               name))
     :module 'consult :occasion 'state-change
     :facts '(:events (object-changed))
     :compatibility-actions (list (emacsvox-aural-compatibility-icon 'mark-object))
     :delivery-policy 'replaceable :replacement-key 'speaker
     :interruption-policy 'lane)))

(defun emacsvox-consult--bookmark-jump (&rest _)
  "Read the location after following a bookmark in Consult."
  (when (ems-interactive-p 'consult-bookmark)
    (emacsvox-consult--location 'select-object)))

(with-eval-after-load 'bookmark
  (advice-add 'bookmark-store :after #'emacsvox-consult--bookmark-set
              '((name . emacsvox-consult)))
  (advice-add 'bookmark-jump :after #'emacsvox-consult--bookmark-jump
              '((name . emacsvox-consult))))

(defvar emacsvox-consult--compile-depth nil)

(defun emacsvox-consult--compile-around (original &rest args)
  "Remember the prompt depth while ORIGINAL selects a diagnostic with ARGS."
  (let ((emacsvox-consult--compile-depth
         (and (ems-interactive-p 'consult-compile-error) (minibuffer-depth))))
    (apply original args)))

(defvar-local emacsvox-consult--automatic-preview nil
  "Non-nil in a list prompt when Consult schedules an automatic preview.")

(defun emacsvox-consult--preview-keys (keys)
  "Remember how Consult requested the preview when it resolves KEYS.
A delayed preview can run during a different command.  Use the keys
Consult already resolved, without calling its predicate a second time."
  (when-let* ((window (active-minibuffer-window)))
    (with-current-buffer (window-buffer window)
      (when (and minibuffer-completion-table (bound-and-true-p consult--preview-function))
        (cond
         ((assoc (this-single-command-keys) keys)
          (setq emacsvox-consult--automatic-preview nil))
         ((assq 'any keys)
          (setq emacsvox-consult--automatic-preview t))))))
  keys)

(defun emacsvox-consult--after-jump ()
  "Read a Consult destination, an explicit preview or a line number preview."
  ;; Automatic previews in a completion list would interrupt the choice.
  (unless (when-let* ((window (active-minibuffer-window)))
            (buffer-local-value 'emacsvox-consult--automatic-preview (window-buffer window)))
    (emacsvox-consult--location
     (when (eq emacsvox-consult--compile-depth (minibuffer-depth)) 'select-object))))

(with-eval-after-load 'consult
  (add-hook 'consult-after-jump-hook #'emacsvox-consult--after-jump))

(declare-function emacsvox-speak--destination "emacsvox-speak-status")

(defconst emacsvox-consult--open-targets
  '(consult-buffer
    consult-buffer-other-frame
    consult-buffer-other-tab
    consult-buffer-other-window
    consult-project-buffer
    consult-recent-file
    consult-find
    consult-fd)
  "Consult commands that open a buffer or file.")

(cl-loop
 for target in emacsvox-consult--open-targets
 for advice-function =
 (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(defun ,advice-function (&rest _)
     "Speak after opening a Consult selection."
     (when (ems-interactive-p ',target)
       (let ((emacsvox-aural-submission-module 'consult))
         (emacsvox-speak--destination 'open-object 'all))))))

(defconst emacsvox-consult--advice-targets
  emacsvox-consult--open-targets
  "Current Consult targets that receive native after advice.")

(defun emacsvox-consult--install-advice ()
  "Install advice for functions present in current Consult."
  (dolist (target '(consult--line-candidates consult--outline-candidates))
    (when (fboundp target)
      (advice-add target :filter-return #'emacsvox-consult--line-choices
                  '((name . emacsvox)))))
  (when (fboundp 'consult--preview-key-normalize)
    (advice-add 'consult--preview-key-normalize :filter-return #'emacsvox-consult--preview-keys
                '((name . emacsvox))))
  (when (and (fboundp 'consult--grep-format) (fboundp 'consult--async-transform)
             (fboundp 'consult--async-pipeline))
    (advice-add 'consult--grep-format :filter-return #'emacsvox-consult--grep-format
                '((name . emacsvox))))
  (when (fboundp 'consult--buffer-pair)
    (advice-add 'consult--buffer-pair :filter-return #'emacsvox-consult--buffer-choice
                '((name . emacsvox))))
  (when (fboundp 'consult-compile-error)
    (advice-add 'consult-compile-error :around #'emacsvox-consult--compile-around
                '((name . emacsvox))))
  (when (fboundp 'consult-compile--candidates)
    (advice-add 'consult-compile--candidates :filter-return #'emacsvox-consult--diagnostics
                '((name . emacsvox))))
  (when (fboundp 'consult--line-multi-candidates)
    (advice-add 'consult--line-multi-candidates :around #'emacsvox-consult--multi-lines
                '((name . emacsvox))))
  (when (fboundp 'consult--line-with-mark)
    (advice-add 'consult--line-with-mark :filter-return #'emacsvox-consult--line-choice
                '((name . emacsvox))))
  (dolist (target emacsvox-consult--yank-targets)
    (when (and (fboundp target)
               (not (advice-member-p #'emacsvox-consult--yank-around target)))
      (advice-add target :around #'emacsvox-consult--yank-around '((name . emacsvox)))))
  (dolist (target emacsvox-consult--advice-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target :after function '((name . emacsvox)))))))

(dolist (feature '(consult consult-compile))
  (eval-after-load feature #'emacsvox-consult--install-advice))

;;; Set it up:
(defvar  emacsvox-consult-keymap nil "Emacsvox consult keymap")

(define-prefix-command 'emacsvox-consult-keymap)

(global-set-key (kbd "C-/") 'emacsvox-consult-keymap)

(cl-loop
 for b in
 '(
   ("#" consult-register-load)
   ("'" consult-register-store)
   ("/" consult-history)
   ("4b" consult-buffer-other-window)
   ("5b" consult-buffer-other-frame)
   (":" consult-complex-command)
   ("B" consult-bookmark)
   ("G" consult-goto-line)
   ("H" consult-history)
   ("K" consult-keep-lines)
   ("L" consult-line-multi)
   ("M" consult-mark)
   ("M-x" consult-mode-command)
   ("M-y" consult-yank-pop)
   ("b" consult-buffer)
   ("c" consult-locate)
   ("d" consult-find)
   ("e" consult-compile-error)
   ("g" consult-grep)
   ("f" consult-fd)
   ("h" consult-org-heading)
   ("i" consult-info)
   ("j" consult-imenu)
   ("k" consult-global-mark)
   ("l" consult-line)
   ("m" consult-man)
   ("o" consult-outline)
   ("p" consult-project-buffer)
   ("r" consult-ripgrep)
   ("s" consult-isearch-history)
   ("u" consult-focus-lines)
   )
 do
 (define-key  emacsvox-consult-keymap (kbd (car b))  (cadr b)))

(provide 'emacsvox-consult)

;;; emacsvox-consult.el ends here

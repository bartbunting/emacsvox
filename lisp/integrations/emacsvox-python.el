;;; emacsvox-python.el --- Speech enable Python -*- lexical-binding: t; -*-

;; Copyright (c) 1995 -- 2024, T. V. Raman
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, Speak, Spoken Output, python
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

;; This speech-enables python-mode bundled with Emacs

;;; Code:

;;   Required modules:
(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-advice-editing)
(require 'emacsvox-input-protection)
(require 'emacsvox-aural-submission)
(require 'emacsvox-aural-transport)
(require 'emacsvox-aural-provider-workflows)

(require 'python "python" 'no-error)

;;;  Semantic aural presentation:

(defun emacsvox-python-enable-aural-context ()
  "Identify the current Python buffer to Aural Presentation."
  (setq-local emacsvox-aural-module 'python))

(add-hook 'python-mode-hook #'emacsvox-python-enable-aural-context)

(defun emacsvox-python-navigation-facts (target)
  "Return semantic navigation facts for Python command TARGET."
  (let* ((name (symbol-name target))
         (syntax-role
          (cond
           ((string-match-p "defun" name) 'function)
           ((string-match-p "block" name) 'block)
           ((string-match-p "statement" name) 'statement)
           ((string-match-p "sexp\\|list" name) 'expression)
           ((string-match-p "if-name-main" name) 'main-guard)
           (t 'construct))))
    (list
     :role 'code-construct
     :events '(boundary-entered focus-entered)
     :syntax-role syntax-role)))

(defun emacsvox-python--edit-facts (kind &optional syntax-role)
  "Return semantic facts for Python edit KIND and optional SYNTAX-ROLE."
  (list
   :role 'code-construct
   :events '(object-changed)
   :syntax-role (or syntax-role 'construct)
   :code-edit-kind kind))

(defun emacsvox-python--operation-facts (target outcome)
  "Return facts for Python operation TARGET with OUTCOME.
OUTCOME is `started', `completed', or `failed'."
  (list
   :role 'code-operation
   :events
   (list
    (pcase outcome
      ('started 'operation-started)
      ('completed 'operation-completed)
      (_ 'operation-failed)))
   :code-operation-kind target))

(defun emacsvox-python--submit-actions (facts occasion)
  "Submit Python FACTS under OCCASION without spoken content."
  (emacsvox-aural-submit-actions
   :facts facts :module 'python :occasion occasion))

(defun emacsvox-python--submit-text (text facts occasion)
  "Submit Python TEXT under FACTS and OCCASION."
  (emacsvox-aural-submit
   text
   :facts facts
   :module 'python
   :occasion occasion))

(defun emacsvox-python--submit-message (text facts occasion)
  "Display and natively present Python TEXT under FACTS and OCCASION."
  (let ((emacsvox-speak-messages nil))
    (message "%s" text))
  (emacsvox-python--submit-text text facts occasion))

(defun emacsvox-python--remove-captured-source-icon
    (content icon source-offset source-length)
  "Return CONTENT without the ICON already captured at SOURCE-OFFSET.
SOURCE-LENGTH is the unprefixed source-line length.  Other text properties and
other auditory icons are preserved."
  (if (null icon)
      content
    (let* ((result (copy-sequence content))
           (prefix-length (max 0 (- (length result) source-length)))
           (expected
            (min
             (max 0 (+ prefix-length source-offset))
             (max 0 (1- (length result)))))
           (position
            (and
             (<= 0 source-offset)
             (< source-offset source-length)
             (< expected (length result))
             (eq
              (get-text-property expected 'auditory-icon result)
              icon)
             expected)))
      (when position
        (let ((start
               (or
                (previous-single-property-change
                 (1+ position) 'auditory-icon result)
                0))
              (end
               (or
                (next-single-property-change
                 position 'auditory-icon result)
                (length result))))
          (remove-text-properties
           start end '(auditory-icon nil) result)))
      result)))

(defun emacsvox-python--present-current-line (facts occasion)
  "Present the current line as one Python transaction.
FACTS and OCCASION describe the selected construct.  Structural line cues
are captured as compatibility actions instead of resolving independently."
  (let* ((source-icon (get-char-property (point) 'auditory-icon))
         (source-offset (- (point) (line-beginning-position)))
         (source-length
          (- (line-end-position) (line-beginning-position)))
         (context (emacsvox-aural-capture-context 'python occasion))
         (submit-actions
          (symbol-function 'emacsvox-aural-submit-actions))
         icons
         submitted)
    (let ((emacsvox-aural-submission-facts facts)
          (emacsvox-aural-submission-context context)
          (emacsvox-aural-submission-module 'python)
          (emacsvox-aural-submission-occasion occasion))
      (cl-letf
          (((symbol-function 'emacsvox-icon)
            (lambda (icon)
              (setq icons (append icons (list icon)))))
           ((symbol-function 'emacsvox-aural-submit-actions)
            (lambda (&rest arguments)
              (setq submitted t)
              (apply
               submit-actions
               (plist-put
                arguments :compatibility-actions
                (append
                 (mapcar #'emacsvox-aural-compatibility-icon icons)
                 (plist-get arguments :compatibility-actions)))))))
        (emacsvox-speak-line-with-speaker
         (lambda (content)
           (setq submitted t)
           (emacsvox-aural-submit
            (emacsvox-python--remove-captured-source-icon
             content source-icon source-offset source-length)
            :facts facts
            :context context
            :module 'python
            :occasion occasion
            :compatibility-actions
            (mapcar #'emacsvox-aural-compatibility-icon icons))))))
    (unless submitted
      (emacsvox-aural-submit-actions
       :facts facts
       :context context
       :module 'python
       :occasion occasion
       :compatibility-actions
       (mapcar #'emacsvox-aural-compatibility-icon icons)))))

;;;  interactive programming

(defun emacsvox-python--operation-started (target)
  "Present TARGET as started when it is the interactive Python command."
  (when (ems-interactive-p target)
    (emacsvox-python--submit-actions
     (emacsvox-python--operation-facts target 'started)
     'state-change)))

(defun emacsvox--advice-python-check-after (&rest _)
  "Report starting an interactive asynchronous Python check."
  (emacsvox-python--operation-started 'python-check))

(advice-add 'python-check :after
            #'emacsvox--advice-python-check-after)

(defun emacsvox-python--status-copy (text start end)
  "Keep marks and current mutes on TEXT quoted from START through END."
  (if (not (equal text (buffer-substring-no-properties start end)))
      text
    (let ((copy (emacsvox--protect-choice-text text start end))
          (pos start))
      ;; The status describes the current line while its overlays still apply.
      (while (< pos end)
        (let ((next (next-single-char-property-change pos 'personality nil end))
              (voice (get-char-property pos 'personality)))
          (when (and voice (emacsvox-aural-voice-inaudible-p voice))
            (when (eq copy text) (setq copy (copy-sequence text)))
            (put-text-property (- pos start) (- next start) 'personality voice copy))
          (setq pos next)))
      copy)))

(defun emacsvox--advice-python-shell-send-region-around
    (original start end &rest args)
  "Protect Python's status line while ORIGINAL sends START to END with ARGS.
Python quotes the first line after leading newlines without properties.
Restore marks on that exact copy, leaving the program sent to Python alone."
  (let ((source (current-buffer))
        (notify (symbol-function 'message)))
    (cl-letf (((symbol-function 'message)
               (lambda (control &rest values)
                 (when (and (eq source (current-buffer))
                            (equal control "Sent: %s...")
                            (stringp (car values))
                            (<= (point-min) start end (point-max)))
                   (save-excursion
                     (goto-char start)
                     (skip-chars-forward "\n" end)
                     (setq values
                           (cons (emacsvox-python--status-copy
                                  (car values) (point) (min end (pos-eol)))
                                 (cdr values)))))
                 (apply notify control values))))
      (apply original start end args))))

(advice-add 'python-shell-send-region :around
            #'emacsvox--advice-python-shell-send-region-around)

(defun emacsvox--advice-python-shell-send-region-after (&rest _)
  "Report submitting a region to an inferior Python process."
  (emacsvox-python--operation-started 'python-shell-send-region))

(advice-add 'python-shell-send-region :after
            #'emacsvox--advice-python-shell-send-region-after)

(defun emacsvox--advice-python-shell-send-defun-after (&rest _)
  "Report submitting a defun to an inferior Python process."
  (emacsvox-python--operation-started 'python-shell-send-defun))

(advice-add 'python-shell-send-defun :after
            #'emacsvox--advice-python-shell-send-defun-after)

(defun emacsvox--advice-python-shell-send-file-after (&rest _)
  "Report submitting a file to an inferior Python process."
  (emacsvox-python--operation-started 'python-shell-send-file))

(advice-add 'python-shell-send-file :after
            #'emacsvox--advice-python-shell-send-file-after)

(defun emacsvox--advice-python-shell-send-buffer-after (&rest _)
  "Report submitting a buffer to an inferior Python process."
  (emacsvox-python--operation-started 'python-shell-send-buffer))

(advice-add 'python-shell-send-buffer :after
            #'emacsvox--advice-python-shell-send-buffer-after)

(defun emacsvox--advice-python-shell-send-string-after (&rest _)
  "Report submitting a string to an inferior Python process."
  (emacsvox-python--operation-started 'python-shell-send-string))

(advice-add 'python-shell-send-string :after
            #'emacsvox--advice-python-shell-send-string-after)

;;;   whitespace management and indentation

(defun emacsvox--advice-python-indent-dedent-line-around
    (orig-fun &rest arguments)
  "Present the result of interactively dedenting the current line."
  (if (ems-interactive-p 'python-indent-dedent-line)
      (let ((result (apply orig-fun arguments)))
        (if result
            (emacsvox-python--present-current-line
             (emacsvox-python--edit-facts 'dedent-line 'indentation)
             'edit)
          (emacsvox-python--submit-message
           "Line indentation unchanged"
           (emacsvox-python--operation-facts 'dedent-line 'failed)
           'state-change))
        result)
    (apply orig-fun arguments)))

(advice-add 'python-indent-dedent-line :around
            #'emacsvox--advice-python-indent-dedent-line-around)

(defun emacsvox--advice-python-indent-dedent-line-backspace-around
    (orig-fun arg)
  "Report the text removed or the indentation set by ORIG-FUN with ARG."
  (if (not (eq ems--interactive-fn-name 'python-indent-dedent-line-backspace))
      (funcall orig-fun arg)
    (let* ((selection (and (= arg 1) delete-active-region (use-region-p)))
           (indentation (current-indentation))
           (at-indent (and (not selection) (<= (current-column) indentation))))
      (emacsvox--deletion-around
       'python-indent-dedent-line-backspace orig-fun (list arg) nil
       (lambda (removed)
         (let* ((dedent (and at-indent (< (current-indentation) indentation)
                             (string-match-p "\\`[ \t]+\\'" removed)))
                (kind (if selection 'delete-selection 'delete-character))
                (role (if dedent 'indentation 'character))
                (facts (append (emacsvox-python--edit-facts kind role)
                               '(:edit-operation deletion)))
                (text (if selection "Deleted selection"
                        (emacsvox--deletion-text
                         removed
                         (and dedent (format "Indent %d" (current-indentation)))))))
           (if text
               (emacsvox-python--submit-text text facts 'edit)
             (emacsvox-python--submit-actions facts 'edit))))))))

(advice-add 'python-indent-dedent-line-backspace :around
            #'emacsvox--advice-python-indent-dedent-line-backspace-around)

(defun emacsvox--advice-python-fill-paragraph-around (original &rest arguments)
  "Cue an interactive fill only if ORIGINAL with ARGUMENTS changes text."
  (if (not (ems-interactive-p 'python-fill-paragraph))
      (apply original arguments)
    (let ((tick (buffer-chars-modified-tick)))
      (prog1 (apply original arguments)
        (unless (= tick (buffer-chars-modified-tick))
          (emacsvox-python--submit-actions
           (emacsvox-python--edit-facts 'fill-paragraph 'paragraph) 'edit))))))

(advice-add 'python-fill-paragraph :around
            #'emacsvox--advice-python-fill-paragraph-around)

(defun emacsvox-python--indent-around
    (target kind original start end &rest args)
  "Report interactive TARGET's edit KIND over the original Python lines.
ORIGINAL takes START, END and ARGS.  Both Python and rigid indentation
skip a partial first line.  A negative right shift moves lines left."
  (if (not (ems-interactive-p target))
      (apply original start end args)
    (let* ((first (save-excursion
                    (goto-char start)
                    (unless (bolp) (forward-line 1))
                    (point)))
           (lines (if (< first end) (count-lines first end) 0))
           (tick (buffer-chars-modified-tick))
           (count (and (car args) (prefix-numeric-value (car args))))
           (edit (if (and (eq kind 'shift-right) count (< count 0))
                     'shift-left
                   kind)))
      (prog1 (apply original start end args)
        (when (and (> lines 0) (not (eq count 0))
                   (/= tick (buffer-chars-modified-tick)))
          (emacsvox-python--submit-text
           (format "%s containing %d line%s"
                   (pcase edit
                     ('shift-left "Left shifted block")
                     ('shift-right "Right shifted block")
                     ('indent-region "Indented region"))
                   lines (if (= lines 1) "" "s"))
           (emacsvox-python--edit-facts edit 'block)
           'edit))))))

(defun emacsvox--advice-python-indent-shift-left-around (original &rest args)
  "Report lines shifted left by ORIGINAL with ARGS."
  (apply #'emacsvox-python--indent-around
         'python-indent-shift-left 'shift-left original args))

(advice-add 'python-indent-shift-left :around
            #'emacsvox--advice-python-indent-shift-left-around)

(defun emacsvox--advice-python-indent-shift-right-around (original &rest args)
  "Report lines shifted right by ORIGINAL with ARGS."
  (apply #'emacsvox-python--indent-around
         'python-indent-shift-right 'shift-right original args))

(advice-add 'python-indent-shift-right :around
            #'emacsvox--advice-python-indent-shift-right-around)

(defun emacsvox--advice-python-indent-region-around (original &rest args)
  "Report the region indented by ORIGINAL with ARGS."
  (apply #'emacsvox-python--indent-around
         'indent-region 'indent-region original args))

(advice-add 'python-indent-region :around
            #'emacsvox--advice-python-indent-region-around)

;;;   buffer navigation

(defun emacsvox--advice-python-mark-defun-after (&rest _)
  "Present the function selected by an interactive mark command."
  (when (and (ems-interactive-p 'python-mark-defun)
             (mark t) (/= (point) (mark t)))
    (let ((lines (count-lines (point) (mark t))))
      (emacsvox-python--submit-message
       (format "Marked function containing %d line%s"
               lines (if (= lines 1) "" "s"))
       '(:role code-construct
         :events (code-selection-created)
         :syntax-role function)
       'state-change))))

(advice-add 'python-mark-defun :after
            #'emacsvox--advice-python-mark-defun-after)

(defun emacsvox-python--navigation-feedback (target)
  "Present the destination of TARGET with its Python syntax role."
  (emacsvox-python--present-current-line
   (emacsvox-python-navigation-facts target)
   'navigation))

(defun emacsvox-python--navigate (target original &rest arguments)
  "Present the destination of interactive TARGET if ORIGINAL moves point.
Pass ARGUMENTS through and preserve the return value on a missed search."
  (if (not (ems-interactive-p target))
      (apply original arguments)
    (let ((start (point)))
      (prog1 (apply original arguments)
        (unless (= start (point))
          (emacsvox-python--navigation-feedback target))))))

(dolist (target '(python-nav-up-list python-nav-backward-up-list
                  python-nav-if-name-main
                  python-nav-forward-statement python-nav-backward-statement
                  python-nav-beginning-of-statement python-nav-end-of-statement
                  python-nav-forward-sexp-safe python-nav-backward-sexp-safe
                  python-nav-forward-sexp python-nav-backward-sexp
                  python-nav-forward-defun python-nav-backward-defun
                  python-nav-end-of-defun
                  python-nav-forward-block python-nav-backward-block
                  python-nav-beginning-of-block python-nav-end-of-block))
  (advice-add target :around (apply-partially #'emacsvox-python--navigate target)
              '((name . emacsvox))))

(provide 'emacsvox-python)

;;; emacsvox-python.el ends here

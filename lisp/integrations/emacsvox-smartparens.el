;;; emacsvox-smartparens.el --- SMARTPARENS  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2007, 2011, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop smartparens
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

;; SMARTPARENS == Automatic insertion, wrapping and paredit-like
;; navigation with user defined pairs this module speech-enables
;; smartparens.  Insertion of a matching delimiter is indicated by a
;; short auditory icon.  Structured navigation speaks the current
;; line with the position of point aurally highlighted.

;;; Code:

;;   Required modules:
(eval-when-compile (require 'cl-lib))
(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-input-protection)
(require 'emacsvox-advice-editing)

;;;  Map Faces:

(voice-setup-add-map
 '(
   (sp-pair-overlay-face voice-lighten)
   (sp-show-pair-enclosing voice-bolden)
   (sp-show-pair-match-face voice-animate)
   (sp-show-pair-mismatch-face voice-monotone-extra)
   (sp-wrap-overlay-closing-pair voice-smoothen)
   (sp-wrap-overlay-face voice-smoothen)
   (sp-wrap-overlay-opening-pair voice-bolden)
   (sp-wrap-tag-overlay-face voice-bolden)))

;;;  Advice low-level helpers:

(defvar emacsvox-smartparens--advice nil
  "Current Smartparens targets and their native advice functions.")
(setq emacsvox-smartparens--advice nil)

(defun emacsvox--advice-sp--pair-overlay-create-after (&rest _)
  "speak." (emacsvox-icon 'item))

(push '(sp--pair-overlay-create :after
        emacsvox--advice-sp--pair-overlay-create-after)
      emacsvox-smartparens--advice)

(defun emacsvox--advice-sp-wrap--initialize-after (&rest _)
  "speak." (emacsvox-icon 'select-object))

(push '(sp-wrap--initialize :after
        emacsvox--advice-sp-wrap--initialize-after)
      emacsvox-smartparens--advice)

;;;  Navigators And Modifiers:

(defun emacsvox-smartparens--crossed-delimiters (start end)
  "Name delimiters crossed between START and END, even with punctuation off."
  (let ((text (emacsvox-aural-source-substring start end)) names)
    (dotimes (index (length text))
      (let* ((char (substring text index (1+ index)))
             (name (if (emacsvox--hidden-deletion-p char) "Hidden text"
                     (emacsvox--deletion-text char))))
        (when name (push name names))))
    (when names (string-join (if (< start end) (nreverse names) names) " "))))

(defun emacsvox-smartparens--delete-around (target original arguments)
  "Follow TARGET across a delimiter or report an edit by ORIGINAL."
  (if (or (not (eq ems--interactive-fn-name target))
          (emacsvox-aural--password-input-start))
      (apply original arguments)
    (let ((source (current-buffer)) (tick (buffer-chars-modified-tick))
          (start (point)))
      (prog1 (emacsvox--code-deletion-around 'smartparens target original arguments)
        (when (and (eq source (current-buffer)) (= tick (buffer-chars-modified-tick))
                   (< (point-min) (point-max)))
          (let* ((blocked (= start (point)))
                 (text (if blocked "Pair protected"
                         (emacsvox-smartparens--crossed-delimiters start (point)))))
            (when text
              (emacsvox-aural-submit
               text :module 'smartparens :occasion 'navigation
               :facts (list :role 'code-construct :syntax-role 'delimiter
                            :code-navigation-kind target
                            :events (if blocked '(operation-failed) '(focus-entered)))
               :lane 'main :delivery-policy 'replaceable :replacement-key target
               :interruption-policy 'lane))))))))

(defun emacsvox--advice-sp-backward-delete-char-around (orig-fun &rest args)
  "Follow a strict Backspace, including a protected pair."
  (emacsvox-smartparens--delete-around 'sp-backward-delete-char orig-fun args))

(push '(sp-backward-delete-char :around
        emacsvox--advice-sp-backward-delete-char-around)
      emacsvox-smartparens--advice)

(defun emacsvox--advice-sp-delete-char-around (orig-fun &rest args)
  "Follow a strict forward deletion, including a protected pair."
  (emacsvox-smartparens--delete-around 'sp-delete-char orig-fun args))

(push '(sp-delete-char :around emacsvox--advice-sp-delete-char-around)
      emacsvox-smartparens--advice)

(defvar emacsvox-speak--passage-icon)
(declare-function emacsvox-speak--present-physical-line "emacsvox-speak")

(defun emacsvox-smartparens--read-destination ()
  "Read the destination with the movement cue and point highlighted."
  (let ((emacsvox-show-point t)
        (emacsvox-aural-submission-module 'smartparens)
        (emacsvox-aural-submission-occasion 'navigation))
    (emacsvox-speak--present-physical-line
     nil (list (emacsvox-aural-compatibility-icon 'large-movement)))))

(defun emacsvox-smartparens--movement-around (target orig-fun &rest args)
  "Call ORIG-FUN with ARGS and read the movement made by TARGET."
  (if (not (ems-interactive-p target))
      (apply orig-fun args)
    (let ((start (point)) (line (pos-bol)))
      (prog1 (apply orig-fun args)
        (unless (= start (point))
          (if (= line (pos-bol))
              (let ((emacsvox-speak--passage-icon 'large-movement))
                (emacsvox-speak-region start (point)))
            (emacsvox-smartparens--read-destination)))))))

(dolist (target '(sp-forward-sexp sp-backward-sexp))
  (let ((advice-function
         (intern (format "emacsvox--advice-%s-around" target))))
    (eval
     `(defun ,advice-function (orig-fun &rest args)
        ,(format "Speak movement performed by `%s'." target)
        (apply #'emacsvox-smartparens--movement-around
               ',target orig-fun args)))
    (push (list target :around advice-function)
          emacsvox-smartparens--advice)))

(declare-function emacsvox-speak--copy-content "emacsvox-speak" (text &optional source))

(defun emacsvox-smartparens--copy-around (target original arguments)
  "Read only the text TARGET adds to the kill ring."
  (let* ((previous (and (eq last-command 'kill-region) (car kill-ring)))
         (copy (emacsvox--observe-copy original arguments nil 'declined))
         (entry (cdr copy))
         (text (cond ((or (not previous) (not (stringp entry))) entry)
                     ((string-prefix-p previous entry) (substring entry (length previous)))
                     ((string-suffix-p previous entry) (substring entry 0 (- (length previous)))))))
    (when (or (eq text 'declined) (and text (not (string-empty-p text))))
      (emacsvox--present-copy
       'smartparens text (list :role 'code-operation :code-operation-kind target)))
    (car copy)))

(declare-function emacsvox-speak--present-physical-line "emacsvox-speak")

(defun emacsvox-smartparens--report-kill (target &optional text)
  "Report the deletion made by TARGET, or the resulting line after a splice."
  (let ((facts (list :role 'code-construct :events '(object-changed)
                     :code-edit-kind target))
        (actions (list (emacsvox-aural-compatibility-icon 'delete-object))))
    (if text
        (emacsvox-aural-submit
         (emacsvox-speak--copy-content text text)
         :module 'smartparens :occasion 'edit :facts facts :compatibility-actions actions)
      (let ((emacsvox-aural-submission-module 'smartparens)
            (emacsvox-aural-submission-occasion 'edit)
            (emacsvox-aural-submission-facts facts)
            (emacsvox-aural-submission-lane 'main)
            (emacsvox-aural-submission-delivery-policy 'replaceable)
            (emacsvox-aural-submission-replacement-key target)
            (emacsvox-aural-submission-interruption-policy 'lane))
        (emacsvox-speak--present-physical-line nil actions)))))

(defun emacsvox--advice-sp--splice-sexp-do-killing-around
    (original from to &rest arguments)
  "Keep masks and voices on text ORIGINAL retains between FROM and TO.
Smartparens can pass the bounds in either order.  Restore these properties
on insertion, before reindentation moves words in a multiline expression.
Pass ARGUMENTS and the original bounds to Smartparens unchanged."
  (let ((source (current-buffer))
        (mask (emacsvox-aural--source-masks from to)))
    (if (not (or (emacsvox--protected-deletion-p mask)
                 (text-property-not-all 0 (length mask) 'personality nil mask)))
        (apply original from to arguments)
      (let* ((kept (buffer-substring from to))
             (restore
              (lambda (beg end old)
                (when (and kept (eq source (current-buffer)) (zerop old)
                           (= (- end beg) (length kept))
                           (equal kept (buffer-substring-no-properties beg end)))
                  (emacsvox--restore-inserted-masks beg mask)
                  (emacsvox--restore-inserted-voices beg end kept)
                  (setq kept nil)))))
        (unwind-protect
            (progn
              (add-hook 'after-change-functions restore nil t)
              (apply original from to arguments))
          (when (buffer-live-p source)
            (with-current-buffer source
              (remove-hook 'after-change-functions restore t))))))))

(push '(sp--splice-sexp-do-killing :around
        emacsvox--advice-sp--splice-sexp-do-killing-around)
      emacsvox-smartparens--advice)

(defconst emacsvox-smartparens--word-edits
  '((sp-kill-word              word   kill-word)
    (sp-backward-kill-word     word   kill-word)
    (sp-delete-word            word   delete-word)
    (sp-backward-delete-word   word   delete-word)
    (sp-kill-symbol            symbol kill-symbol)
    (sp-backward-kill-symbol   symbol kill-symbol)
    (sp-delete-symbol          symbol delete-symbol)
    (sp-backward-delete-symbol symbol delete-symbol))
  "Smartparens commands with their syntax role and edit kind.")

(defun emacsvox-smartparens--kill-around (target original &rest arguments)
  "Call ORIGINAL with ARGUMENTS and report only TARGET's own changes."
  (cond
   ;; At zero, Smartparens calls the opposite direction with zero again.
   ((and (eq (car arguments) 0) (assq target emacsvox-smartparens--word-edits)
         (ems-interactive-p target))
    nil)
   ((or (not (eq target ems--interactive-fn-name))
        (emacsvox-aural--password-input-start))
    (apply original arguments))
   ((or (memq target '(sp-copy-sexp sp-backward-copy-sexp))
        (and (memq target '(sp-kill-sexp sp-backward-kill-sexp)) (cadr arguments))
        (and (eq target 'sp--kill-or-copy-region) (nth 2 arguments)))
    (ems-interactive-p target)
    (emacsvox-smartparens--copy-around target original arguments))
   ((assq target emacsvox-smartparens--word-edits)
    (let ((edit (alist-get target emacsvox-smartparens--word-edits)))
      (emacsvox--deletion-around
       target original arguments " "
       (lambda (text)
         (emacsvox-aural-submit
          text :module 'smartparens :occasion 'edit
          :facts (list :role 'code-construct :events '(object-changed)
                       :syntax-role (car edit) :code-edit-kind (cadr edit))
          :compatibility-actions (list (emacsvox-aural-compatibility-icon 'delete-object)))))))
   ((memq target '(sp-raise-sexp sp-splice-sexp-killing-around
                   sp-splice-sexp-killing-forward sp-splice-sexp-killing-backward))
    ;; Splicing can delete the whole list and reinsert the part to keep.
    ;; Neither the temporary deletion nor an old kill describes the edit.
    (ems-interactive-p target)
    (let ((tick (buffer-chars-modified-tick)))
      ;; Smartparens suppresses its indentation messages.  Keep the
      ;; corresponding progress sound out of the edit confirmation too.
      (prog1 (let ((emacsvox-use-icons nil)) (apply original arguments))
        (unless (= tick (buffer-chars-modified-tick))
          (emacsvox-smartparens--report-kill target)))))
   (t
    (emacsvox--deletion-around
     target original arguments " "
     (lambda (text) (emacsvox-smartparens--report-kill target text))))))

(dolist (target (append
                 (mapcar #'car emacsvox-smartparens--word-edits)
                 '(sp-kill-whole-line sp-kill-region sp-backward-kill-sexp
                   sp-splice-sexp-killing-around sp-splice-sexp-killing-backward
                   sp-raise-sexp sp-splice-sexp-killing-forward sp-kill-sexp
                   sp-kill-hybrid-sexp sp-copy-sexp sp-backward-copy-sexp
                   sp--kill-or-copy-region)))
  (let ((advice-function
         (intern (format "emacsvox--advice-%s-around" target))))
    (eval
     `(defun ,advice-function (original &rest arguments)
        ,(format "Report what %s actually copied or removed." target)
        (apply #'emacsvox-smartparens--kill-around ',target original arguments)))
    (push (list target :around advice-function)
          emacsvox-smartparens--advice)))

(defun emacsvox-smartparens--insert-clone (copy buffer source &optional from to)
  "Run COPY on SOURCE from FROM to TO, preserving speech marks in BUFFER.
Smartparens can insert before or after the source.  Restore the marks
before it inserts a newline and reindents the expression."
  (if (not (and (eq source buffer) (eq buffer (current-buffer)) from to))
      (funcall copy source from to)
    (let ((start (point))
          (text (buffer-substring from to))
          (mask (emacsvox-aural--source-masks from to)))
      (prog1 (funcall copy source from to)
        (emacsvox--protect-insertion text mask start (point))
        (emacsvox--restore-inserted-voices start (point) text)))))

(defun emacsvox--advice-sp-clone-sexp-around (original &rest arguments)
  "Keep marks on the clone and read the result of ORIGINAL with ARGUMENTS."
  (let ((tick (and (ems-interactive-p 'sp-clone-sexp) (buffer-chars-modified-tick)))
        (copy (symbol-function 'insert-buffer-substring-no-properties)))
    (prog1
        (cl-letf (((symbol-function 'insert-buffer-substring-no-properties)
                   (apply-partially #'emacsvox-smartparens--insert-clone copy (current-buffer))))
          (apply original arguments))
      (when (and tick (/= tick (buffer-chars-modified-tick)))
        (emacsvox-smartparens--read-destination)))))

(push '(sp-clone-sexp :around emacsvox--advice-sp-clone-sexp-around)
      emacsvox-smartparens--advice)

(defvar emacsvox--quiet-progress-text)

(defun emacsvox-smartparens--edit-around (target original &rest arguments)
  "Read the result of TARGET when ORIGINAL changes text, point or selection.
Pass ARGUMENTS unchanged.  An explicit highlight preserves point by design."
  (if (not (ems-interactive-p target))
      (apply original arguments)
    (let ((start (point)) (tick (buffer-chars-modified-tick))
          (selection (and mark-active (mark t)))
          (emacsvox--quiet-progress-text "Indenting region..."))
      (prog1 (apply original arguments)
        (when (or (/= start (point)) (/= tick (buffer-chars-modified-tick))
                  (not (equal selection (and mark-active (mark t))))
                  (eq target 'sp-highlight-current-sexp))
          (emacsvox-smartparens--read-destination))))))

(defconst emacsvox-smartparens--structural-commands
  '(sp-absorb-sexp sp-emit-sexp
   sp-add-to-next-sexp sp-add-to-previous-sexp
   sp-backward-barf-sexp sp-forward-barf-sexp sp-down-sexp
   sp-backward-up-sexp sp-backward-symbol
   sp-beginning-of-previous-sexp sp-beginning-of-next-sexp
   sp-beginning-of-sexp sp-backward-slurp-sexp
   sp-convolute-sexp sp-comment
   sp-end-of-next-sexp sp-end-of-previous-sexp
   sp-extract-before-sexp sp-extract-after-sexp
   sp-forward-parallel-sexp sp-backward-parallel-sexp
   sp-forward-slurp-sexp sp-backward-unwrap-sexp
   sp-forward-symbol sp-mark-sexp
   sp-highlight-current-sexp sp-forward-whitespace
   sp-html-previous-tag sp-html-next-tag
   sp-next-sexp sp-previous-sexp
   sp-rewrap-sexp sp-swap-enclosing-sexp
   sp-ruby-forward-sexp sp-ruby-backward-sexp
   sp-select-next-thing sp-select-previous-thing
   sp-select-next-thing-exchange sp-end-of-sexp
   sp-split-sexp sp-join-sexp
   sp-transpose-sexp
   sp-unwrap-sexp sp-backward-down-sexp
   sp-up-sexp)
  "Smartparens commands that report the resulting line.")

(dolist (target emacsvox-smartparens--structural-commands)
  (push (list target :around (apply-partially #'emacsvox-smartparens--edit-around target))
        emacsvox-smartparens--advice))

(defun emacsvox-smartparens--install-advice ()
  "Install advice for Smartparens features loaded so far."
  (dolist (entry emacsvox-smartparens--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target where function '((name . emacsvox)))))))

(dolist (feature '(smartparens smartparens-html smartparens-ruby))
  (eval `(with-eval-after-load ',feature
           (emacsvox-smartparens--install-advice))))

(provide 'emacsvox-smartparens)

;;; emacsvox-smartparens.el ends here

;;; emacsvox-lispy.el --- Speech-enable LISPY  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2007, 2011, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop lispy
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
;; LISPY == smart Navigation Of Lisp code This module speech-enables
;; lispy.
;; @subsection Overview
;; Lispy editing keeps delimiters
;; balanced and Lispy navigators reliably place point on either the
;; opening or closing delimiter of the current s-expression. Emacsvox
;; leverages this fact in the type of spoken feedback that is
;; produced. All navigation commands produce the following:
;; @itemize
;; @item Speak the current s-expression when at the front of a sexp.
;; @item Speak the current line with option
;; @code{emacsvox-show-point} turned on when at the end of an
;; s-expression. 
;;  @item Produce auditory icon @code{left} or
;; @code{right} to indicate point being at the beginning or end of
;; current line. 
;; @item Indicate with an auditory icon if point did
;; not move.
;;   @end itemize

;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-input-protection)
(require 'emacsvox-advice-editing)
(require 'lispy "lispy" 'no-error)

;;;  Map Faces:

(voice-setup-add-map
 '(
   (lispy-command-name-face voice-bolden)
   (lispy-cursor-face voice-animate)
   (lispy-face-hint voice-smoothen)
   (lispy-face-key-nosel voice-monotone-extra)
   (lispy-face-key-sel voice-brighten)
   (lispy-face-opt-nosel voice-monotone-extra)
   (lispy-face-opt-sel voice-lighten)
   (lispy-face-req-nosel voice-monotone-extra)
   (lispy-face-req-sel voice-brighten-extra)
   (lispy-face-rst-nosel voice-monotone-extra)
   (lispy-face-rst-sel voice-lighten-extra)
   (lispy-test-face voice-annotate)))

;;;  Setup:

(defun emacsvox-lispy-setup ()
  "Setup emacsvox for use with lispy"
  
  (when (bound-and-true-p lispy-mode-map)
    (define-key lispy-mode-map (kbd "C-e") 'emacsvox-keymap)))

(emacsvox-lispy-setup)

;;;  Advice Navigation:

(defvar emacsvox-lispy--advice nil
  "Current Lispy targets and their native advice functions.")
(setq emacsvox-lispy--advice nil)

(defvar emacsvox-speak--passage-icon)

(defun emacsvox-lispy--navigation-around (target orig-fun &rest args)
  "Report TARGET's destination after ORIG-FUN and all its recursive calls."
  (if (not (ems-interactive-p target))
      (apply orig-fun args)
    (let ((origin (point)) (source (current-buffer))
          (tick (buffer-chars-modified-tick))
          (selection (and (region-active-p) (mark t))))
      (prog1 (if (eq target 'lispy-teleport)
                 (emacsvox-lispy--edit orig-fun args)
               (apply orig-fun args))
        (let ((emacsvox-show-point t) (emacsvox-aural-module 'lispy))
          (cond
           ((and (not (eq target 'lispy-view)) (eq source (current-buffer))
                 (= origin (point)) (= tick (buffer-chars-modified-tick))
                 (equal selection (and (region-active-p) (mark t))))
            (tts-notify "Did not move")
            (emacsvox-icon 'tick-tick))
           ((use-region-p)
            (let ((emacsvox-speak--passage-icon 'select-object))
              (emacsvox-speak-region (region-beginning) (region-end))))
           ((= ?\) (char-syntax (preceding-char)))
            (emacsvox--present-code-line 'lispy 'select-object))
           (t (emacsvox-speak-sexp))))))))

(dolist
    (target
     '(lispy-goto-symbol lispy-splice lispy-view
       lispy-ace-paren lispy-ace-symbol lispy-teleport lispy-ace-char
       lispy-ace-subword lispy-move-up lispy-move-down lispy-undo
       lispy-right-nostring lispy-left lispy-right lispy-up lispy-down
       lispy-back lispy-different lispy-backward lispy-forward lispy-flow
       lispy-to-defun lispy-beginning-of-defun))
  (let ((advice-function
         (intern (format "emacsvox--advice-%s-around" target))))
    (eval
     `(defun ,advice-function (orig-fun &rest args)
        ,(format "Provide movement feedback around `%s'." target)
        (apply #'emacsvox-lispy--navigation-around
               ',target orig-fun args)))
    (push (list target :around advice-function) emacsvox-lispy--advice)))

(dolist (entry '((lispy-move-beginning-of-line . left) (lispy-move-end-of-line . right)))
  (push (list (car entry) :around
              (apply-partially #'emacsvox--code-movement-around
                               'lispy (car entry) (cdr entry) 'after))
        emacsvox-lispy--advice))

;;; Advice Insertions:

(declare-function lispy--bounds-dwim "lispy")
(declare-function emacsvox--protect-source-copy "emacsvox-advice-completion")
(defvar emacsvox-lispy--copy-buffer nil)
(defvar emacsvox--quiet-progress-text)

(defun emacsvox-lispy--copy-text (original &optional bounds)
  "Keep speech marks on the plain text ORIGINAL copies from BOUNDS."
  (let ((text (funcall original bounds)))
    (if (and (eq emacsvox-lispy--copy-buffer (current-buffer)) bounds)
        (save-match-data
          (emacsvox--protect-choice-text text (car bounds) (cdr bounds)))
      text)))

(push '(lispy--string-dwim :around emacsvox-lispy--copy-text)
      emacsvox-lispy--advice)

(defvar emacsvox--message-presenter)

(defun emacsvox-lispy--edit (original args)
  "Run ORIGINAL with ARGS without echoing automatic newlines or indentation."
  (let* ((emacsvox--newline-echo-count 0)
         (emacsvox--quiet-progress-text "Indenting region...")
         (outer (bound-and-true-p emacsvox--message-presenter))
         (emacsvox--message-presenter
          (lambda (message result)
            (or (and outer (funcall outer message result))
                (equal result "Indenting region...done")))))
    (apply original args)))

(defun emacsvox-lispy--copy-around (target original &rest args)
  "Protect text copied by TARGET and report its final destination.
Pass ARGS to ORIGINAL.  A swap is one step of a larger move."
  (let ((emacsvox-lispy--copy-buffer (current-buffer)))
    (cond
     ((or (eq target 'lispy--swap-regions) (not (eq target ems--interactive-fn-name)))
      (apply original args))
     ((ems-interactive-p 'lispy-clone)
      (let ((tick (buffer-chars-modified-tick)))
        (prog1 (emacsvox-lispy--edit original args)
          (unless (= tick (buffer-chars-modified-tick))
            ;; At a closing delimiter the next expression can be unrelated.
            (when-let* ((bounds (save-match-data (lispy--bounds-dwim))))
              (let ((emacsvox-aural-module 'lispy)
                    (emacsvox-speak--passage-icon 'yank-object))
                (emacsvox-speak-region (car bounds) (cdr bounds))))))))
     (t (emacsvox-lispy--navigation-around target #'emacsvox-lispy--edit original args)))))

(dolist (target '(lispy--swap-regions lispy-move-left lispy-move-right lispy-clone))
  (push (list target :around (apply-partially #'emacsvox-lispy--copy-around target))
        emacsvox-lispy--advice))

(defun emacsvox-lispy--teleport (original beg end &rest args)
  "Protect the expression ORIGINAL moves from BEG to END with ARGS.
Lispy can insert indentation or fail after it inserts the expression.
Restore speech marks as soon as the plain text reaches its destination."
  (let* ((source (current-buffer))
         (plain (buffer-substring-no-properties beg end))
         (text (save-match-data
                 (emacsvox--protect-choice-text plain (min beg end) (max beg end))))
         (restore (lambda (start finish old-length)
                    (when (and text (zerop old-length) (eq source (current-buffer))
                               (emacsvox--protect-source-copy text start finish))
                      (setq text nil)))))
    (if (eq text plain)
        (apply original beg end args)
      (add-hook 'after-change-functions restore nil t)
      (unwind-protect
          (apply original beg end args)
        (when (buffer-live-p source)
          (with-current-buffer source
            (remove-hook 'after-change-functions restore t)))))))

(push '(lispy--teleport :around emacsvox-lispy--teleport)
      emacsvox-lispy--advice)

(declare-function emacsvox-post-self-insert-hook "emacsvox-speak-characters")

(defun emacsvox-lispy--wrap (target original args)
  "Read the text wrapped by TARGET after ORIGINAL runs with ARGS."
  (let ((beg (and (region-active-p) (copy-marker (region-beginning))))
        (end (and (region-active-p) (copy-marker (region-end) t)))
        (tick (buffer-chars-modified-tick))
        (icon
         (pcase target
           ((or 'lispy-parens 'lispy-braces 'lispy-brackets) 'item)
           ('lispy-quotes 'select-object))))
    (unwind-protect
        (prog1 (emacsvox-lispy--edit original args)
          (unless (= tick (buffer-chars-modified-tick))
            (let ((emacsvox-speak--passage-icon icon) finish)
              (cond
               ((and beg (< beg end)) (emacsvox-speak-region beg end))
               ((and (eq (char-syntax (preceding-char)) ?\()
                     (setq finish (ignore-errors (scan-sexps (1- (point)) 1))))
                (emacsvox-speak-region (1- (point)) finish))
               (icon (emacsvox--present-code-line 'lispy icon))
               (t (emacsvox-speak-line))))))
      (when beg (set-marker beg nil) (set-marker end nil)))))

(defun emacsvox-lispy--type (target original &rest args)
  "Respect typing echo when ORIGINAL inserts punctuation for TARGET.
An active selection or a prefix for a pair command asks for a wrap."
  (cond
   ((not (ems-interactive-p target)) (apply original args))
   ((or (and (region-active-p)
             (memq target '(lispy-tick lispy-backtick lispy-parens lispy-braces
                            lispy-brackets lispy-quotes)))
        (and (car args) (memq target '(lispy-parens lispy-braces lispy-brackets lispy-quotes))))
    (emacsvox-lispy--wrap target original args))
   ;; The apostrophe always uses self-insert.  A double quote uses it
   ;; only in a character literal.  Other keys call insert directly.
   ((eq target 'lispy-tick) (apply original args))
   (t
    (let* ((start (point)) (tick (buffer-chars-modified-tick)) inserted
           (post-self-insert-hook (cons (lambda () (setq inserted t)) post-self-insert-hook)))
      (prog1 (apply original args)
        (when (and (not inserted) (> (point) (point-min))
                   (or (/= tick (buffer-chars-modified-tick)) (/= start (point))))
          (let ((last-command-event (char-before)))
            (emacsvox-post-self-insert-hook))))))))

(dolist (target '(lispy-at lispy-colon lispy-hash lispy-hat lispy-tick lispy-backtick
                  lispy-parens lispy-braces lispy-brackets lispy-quotes))
  (push (list target :around (apply-partially #'emacsvox-lispy--type target))
        emacsvox-lispy--advice))

(defun emacsvox-lispy--register-after-group (targets feedback)
  "Define and register after advice for TARGETS using FEEDBACK."
  (dolist (target targets)
    (let ((advice-function
           (intern (format "emacsvox--advice-%s-after" target))))
      (eval
       `(defun ,advice-function (&rest _)
          ,(format "Provide speech feedback after `%s'." target)
          (when (ems-interactive-p ',target)
            (,feedback))))
      (push (list target :after advice-function) emacsvox-lispy--advice))))

;;;  Slurp and barf:

(declare-function emacsvox-speak--present-physical-line "emacsvox-speak")

(defun emacsvox-lispy--structure-feedback (target changed)
  "Read the result of TARGET, giving edit cues only for CHANGED text."
  (let* ((formatting (memq target '(lispy-tab lispy-fill lispy-space lispy-oneline
                                   lispy-string-oneline lispy-multiline
                                   lispy-alt-multiline)))
         (emacsvox-show-point (if formatting emacsvox-show-point t))
         (emacsvox-aural-submission-module 'lispy)
         (emacsvox-aural-submission-occasion (if changed 'edit 'navigation))
         (emacsvox-aural-submission-delivery-policy 'replaceable)
         (emacsvox-aural-submission-replacement-key 'speaker)
         (emacsvox-aural-submission-interruption-policy (if tts-stop-immediately 'lane 'none))
         (icons (cond
                 ((not changed) nil)
                 ((and (eq target 'lispy-tab) (buffer-modified-p))
                  '(fill-object modified-object))
                 (formatting '(fill-object))
                 (t '(select-object)))))
    (if (and (use-region-p) (or (not changed) (eq target 'lispy-comment)))
        (let ((emacsvox-speak--passage-icon (if changed 'select-object 'mark-object)))
          (emacsvox-speak-region (region-beginning) (region-end)))
      (emacsvox-speak--present-physical-line
       nil (mapcar #'emacsvox-aural-compatibility-icon icons)))))

(defun emacsvox-lispy--structure-around (target original &rest args)
  "Follow TARGET when ORIGINAL changes text, point, selection or a fold."
  (if (not (ems-interactive-p target))
      (apply original args)
    (let* ((start (point)) (selection (and (region-active-p) (mark t)))
           (fold (invisible-p (pos-eol)))
           (edit (emacsvox--format-result #'emacsvox-lispy--edit (list original args))))
      (when (or (cdr edit) (/= start (point))
                (not (equal selection (and (region-active-p) (mark t))))
                (not (equal fold (invisible-p (pos-eol)))))
        (emacsvox-lispy--structure-feedback target (cdr edit)))
      (car edit))))

(dolist (target '(lispy-barf lispy-slurp lispy-up-slurp lispy-down-slurp
                  lispy-join lispy-split lispy-comment lispy-stringify-oneline
                  lispy-out-forward-newline lispy-parens-down lispy-meta-return
                  lispy-tab lispy-fill))
  (push (list target :around (apply-partially #'emacsvox-lispy--structure-around target))
        emacsvox-lispy--advice))

;;; Advice Marking:

(defun emacsvox-lispy--mark-feedback ()
  "Read the selection Lispy left active."
  (when (use-region-p)
    (let ((emacsvox-speak--passage-icon 'mark-object))
      (emacsvox-speak-region (region-beginning) (region-end)))))

(emacsvox-lispy--register-after-group
 '(lispy-mark-list lispy-mark lispy-mark-symbol)
 #'emacsvox-lispy--mark-feedback)

;;; Advice WhiteSpace Manipulation:

(defun emacsvox-lispy--transfer (old beg end new start finish)
  "Carry marks from OLD between BEG and END to NEW from START to FINISH."
  (when (and (< beg end) (< start finish))
    (dolist (prop '(emacsvox-aural--password-source personality))
      (when-let* ((pos (text-property-not-all beg end prop nil old)))
        (put-text-property start finish prop (get-text-property pos prop old) new)))))

(defun emacsvox-lispy--align (target old new)
  "Keep marks in order when TARGET reflows, quotes or unquotes OLD into NEW.
Moving comments or rewriting a literal can defeat alignment.  Protect
the replacement as a whole when the original offsets are ambiguous."
  (let* ((quote-p (eq target 'lispy-stringify))
         (unquote-p (eq target 'lispy-unstringify))
         (i (if unquote-p 1 0)) (j (if quote-p 1 0))
         (n (- (length old) i)) (m (- (length new) j))
         (space '(?\s ?\t ?\n ?\r)))
    (unless
        (catch 'mismatch
          (while (or (< i n) (< j m))
            (let ((a i) (b j) (x (and (< i n) (aref old i))) (y (and (< j m) (aref new j))))
              (cond
               ((and (or quote-p
                         (and (memq target '(lispy-string-oneline lispy-oneline))
                              (eq x ?\n)))
                     x (eq y ?\\) (< (1+ j) m)
                     (= (aref new (1+ j)) (if (= x ?\n) ?n x)))
                (cl-incf i) (cl-incf j 2))
               ((and unquote-p y (eq x ?\\) (< (1+ i) n)
                     (= (aref old (1+ i)) (if (= y ?\n) ?n y)))
                (cl-incf i 2) (cl-incf j))
               ((and (not quote-p) (not unquote-p) (or (memq x space) (memq y space)))
                (while (and (< i n) (memq (aref old i) space)) (cl-incf i))
                (while (and (< j m) (memq (aref new j) space)) (cl-incf j)))
               ((eq x y) (cl-incf i) (cl-incf j))
               (t (throw 'mismatch nil)))
              (emacsvox-lispy--transfer old a i new b j)))
          t)
      (when (emacsvox-aural--marked-string-p old)
        (put-text-property 0 (length new) 'emacsvox-aural--password-source t new))
      (when (cl-some (lambda (run)
                       (emacsvox-aural-voice-inaudible-p (plist-get (nth 2 run) 'personality)))
                     (object-intervals old))
        (put-text-property 0 (length new) 'personality 'inaudible new)))
    new))

(defun emacsvox-lispy--rewrite (target original args)
  "Retain marks on the text TARGET replaces by calling ORIGINAL with ARGS."
  (let* ((buffer (current-buffer)) ranges
         (capture
          (lambda (beg end)
            (when (and (eq buffer (current-buffer)) (< beg end))
              (save-match-data
                (let* ((plain (buffer-substring-no-properties beg end))
                       (text (emacsvox--protect-choice-text plain beg end)))
                  (when (or (emacsvox-aural--marked-string-p text)
                            (text-property-not-all 0 (length text) 'personality nil text))
                    (push (list (copy-marker beg) (copy-marker end t) text) ranges))))))))
    (add-hook 'before-change-functions capture nil t)
    (unwind-protect
        (apply original args)
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (remove-hook 'before-change-functions capture t)
          (save-match-data
            (pcase-dolist (`(,start ,end ,old) ranges)
              (when (and (<= (point-min) start end (point-max)) (< start end)
                         (not (emacsvox--protect-source-copy old start end)))
                (let ((new (buffer-substring-no-properties start end)))
                  (emacsvox--protect-source-copy
                   (emacsvox-lispy--align target old new) start end)))
              (set-marker start nil)
              (set-marker end nil))))))))

(defun emacsvox-lispy--rewrite-around (target original &rest args)
  "Restore marks before describing the result of TARGET with ARGS."
  (pcase target
    ('lispy-stringify
     (emacsvox-lispy--navigation-around target #'emacsvox-lispy--rewrite target original args))
    ((or 'lispy-oneline 'lispy-multiline 'lispy-alt-multiline
         'lispy-string-oneline 'lispy-unstringify)
     (emacsvox-lispy--structure-around target #'emacsvox-lispy--rewrite target original args))
    (_ (emacsvox-lispy--rewrite target original args))))

(dolist (target '(lispy--normalize-1 lispy-oneline lispy-string-oneline
                  lispy-multiline lispy-alt-multiline
                  lispy-stringify lispy-unstringify))
  (push (list target :around (apply-partially #'emacsvox-lispy--rewrite-around target))
        emacsvox-lispy--advice))

(declare-function lispy--in-string-or-comment-p "lispy" ())

(defun emacsvox-lispy--space (original arg)
  "Follow the effect of Space with ARG, leaving ordinary typing to ORIGINAL."
  (cond
   ((or (not (eq ems--interactive-fn-name 'lispy-space))
        (bound-and-true-p edebug-active))
    (funcall original arg))
   ((region-active-p) (emacsvox-lispy--type 'lispy-space original arg))
   ((and (memq arg '(2 3 4)) (not (save-match-data (lispy--in-string-or-comment-p))))
    (if (= arg 4) (emacsvox-lispy--newline 'lispy-space original arg)
      (emacsvox-lispy--structure-around 'lispy-space original arg)))
   ((and (not (memq arg '(2 3 4)))
         (eq (char-syntax (preceding-char)) ?\()
         (looking-at-p "[[:space:]]"))
    (let ((emacsvox-aural-submission-module 'lispy))
      (emacsvox--deletion-around 'lispy-space original (list arg) nil
                                 #'emacsvox--present-whitespace-deletion)))
   (t (funcall original arg))))

(push '(lispy-space :around emacsvox-lispy--space) emacsvox-lispy--advice)

(defun emacsvox-lispy--open-line (original arg)
  "Report the number of lines ORIGINAL opens above or below a form with ARG."
  (if (not (ems-interactive-p 'lispy-open-line))
      (funcall original arg)
    (let ((emacsvox-aural-module 'lispy) (count (abs arg)))
      (prog1 (emacsvox-lispy--edit original (list arg))
        (when (> count 0)
          (emacsvox--speak-region-result
           (if (= count 1) "Inserted a line break" (format "Inserted %d line breaks" count))
           'edit 'line-created 'open-object))))))

(push '(lispy-open-line :around emacsvox-lispy--open-line) emacsvox-lispy--advice)

(defun emacsvox-lispy--newline (target original &rest args)
  "Read a line once when TARGET calls ORIGINAL with ARGS.
Return normally describes the new line.  Other keys use typing echo.
With line echo, read the completed line instead."
  (let ((return (memq target '(lispy-newline-and-indent lispy-newline-and-indent-plain))))
    (if (or (not (or return emacsvox-line-echo)) (not (ems-interactive-p target)))
        (apply original args)
      (let ((source (current-buffer)) (tick (buffer-chars-modified-tick)))
        (prog1 (emacsvox-lispy--edit original args)
          (when (eq source (current-buffer))
            (cond
             ((and emacsvox-line-echo (/= tick (buffer-chars-modified-tick))
                   (> (pos-bol) (point-min)))
              (emacsvox-read-previous-line))
             (return (let ((emacsvox-show-point t)) (emacsvox-speak-line))))))))))

(dolist (target '(lispy-newline-and-indent lispy-newline-and-indent-plain lispy-alt-line))
  (push (list target :around (apply-partially #'emacsvox-lispy--newline target))
        emacsvox-lispy--advice))

;;; Advice Kill/Yank:

(declare-function lispy--find-safe-regions "lispy" (beg end))
(defvar lispy-safe-copy)

(defun emacsvox-lispy--copy-source (bounds safe)
  "Keep speech protection on the parts Lispy copies within BOUNDS.
When SAFE is non-nil, Lispy omits unmatched delimiters.  Its ranges
are in deletion order, so collect the parts in the opposite order."
  (when bounds
    (let ((start (car bounds)) (end (cdr bounds)))
      (if (not safe)
          (emacsvox--plain-copy-source start end)
        (mapconcat (lambda (range)
                     (emacsvox--plain-copy-source (car range) (cdr range)))
                   (reverse (lispy--find-safe-regions start end)) "")))))

(defun emacsvox-lispy--report-copy (text repeated)
  "Give the character count for TEXT, distinguishing a REPEATED copy."
  (let* ((size (length text))
         (label (format "%s %d character%s" (if repeated "Already copied." "Copied")
                        size (if (= size 1) "" "s")))
         (facts (append '(:role code-operation :code-operation-kind lispy-new-copy)
                        (unless repeated (emacsvox--kill-ring-facts 'copy))))
         (actions (unless repeated (list (emacsvox-aural-compatibility-icon 'mark-object)))))
    (let ((emacsvox-speak-messages nil)) (message "%s" label))
    (cond
     ((and emacsvox-speak-messages (not inhibit-message))
      (emacsvox-aural-submit
       label :module 'lispy :occasion 'state-change :facts facts :compatibility-actions actions
       :lane 'main :delivery-policy 'replaceable :replacement-key 'speaker
       :interruption-policy 'lane))
     (actions
      (emacsvox-aural-submit-actions
       :module 'lispy :occasion 'state-change :facts facts :compatibility-actions actions)))))

(defun emacsvox--advice-lispy-new-copy-around (original &rest arguments)
  "Follow Lispy's own clipboard check without importing the next clipboard entry."
  (cond
   ((not (ems-interactive-p 'lispy-new-copy)) (apply original arguments))
   ((= (point-min) (point-max))
    (emacsvox--present-copy
     'lispy 'declined '(:role code-operation :code-operation-kind lispy-new-copy))
    nil)
   (t
    (let* ((source (save-match-data
                     (emacsvox-lispy--copy-source
                      (lispy--bounds-dwim) (and (region-active-p) lispy-safe-copy))))
           (copy (emacsvox--observe-copy original arguments source 'declined))
           (saved (cdr copy)))
      (cond
       ((eq saved 'declined)
        (emacsvox--present-copy
         'lispy saved '(:role code-operation :code-operation-kind lispy-new-copy)))
       ((stringp saved) (emacsvox-lispy--report-copy saved nil))
       ((and source (equal source (car kill-ring)))
        (emacsvox-lispy--report-copy source t)))
      (car copy)))))

(push '(lispy-new-copy :around emacsvox--advice-lispy-new-copy-around)
      emacsvox-lispy--advice)

(declare-function emacsvox-speak--copy-content "emacsvox-speak" (text &optional source))

(defun emacsvox-lispy--kill-around (target original arguments)
  "Read the text removed by TARGET, even if Lispy did not save a kill."
  (let ((word (memq target '(lispy-kill-word lispy-backward-kill-word))))
    (emacsvox--deletion-around
     target original arguments (and word " ")
     (lambda (text)
       (emacsvox-aural-submit
        (emacsvox-speak--copy-content text text)
        :module 'lispy :occasion 'edit
        :facts (append (list :role 'code-construct :events '(object-changed)
                             :code-edit-kind target)
                       (when word '(:syntax-role word)))
        :compatibility-actions
        (list (emacsvox-aural-compatibility-icon 'delete-object)))))))

(dolist (target '(lispy-kill lispy-kill-word lispy-backward-kill-word
                  lispy-kill-sentence))
  (let ((function (intern (format "emacsvox--advice-%s-around" target))))
    (eval
     `(defun ,function (original &rest arguments)
        ,(format "Report the text removed by %s." target)
        (emacsvox-lispy--kill-around ',target original arguments)))
    (push (list target :around function) emacsvox-lispy--advice)))

(defvar lispy-safe-delete)

(defun emacsvox--advice-lispy-kill-at-point-around (original &rest arguments)
  "Report the actual C-, deletion or a copy from a read-only buffer."
  (if (or (not (eq ems--interactive-fn-name 'lispy-kill-at-point))
          (emacsvox-aural--password-input-start))
      (apply original arguments)
    (let* ((buffer (current-buffer))
           (tick (buffer-chars-modified-tick))
           (source
            (cond
             ((and lispy-safe-delete (region-active-p))
              (save-match-data
                (emacsvox-lispy--copy-source (cons (region-beginning) (region-end)) t)))
             ;; A read-only expression goes straight to `kill-new', bypassing
             ;; the protection that normally accompanies `kill-region'.
             ((and buffer-read-only (not (region-active-p))) t)))
           (outer (bound-and-true-p emacsvox--message-presenter))
           (emacsvox--message-presenter
            (lambda (args result)
              (or (equal args '("Read only text copied to kill ring"))
                  (and outer (funcall outer args result)))))
           (outcome (emacsvox--observe-copy
                     #'emacsvox-lispy--kill-around
                     (list 'lispy-kill-at-point original arguments) source 'declined))
           (saved (cdr outcome)))
      (when (and saved (eq (current-buffer) buffer) (= tick (buffer-chars-modified-tick)))
        (emacsvox--present-copy
         'lispy saved '(:role code-operation :code-operation-kind lispy-kill-at-point)))
      (car outcome))))

(push '(lispy-kill-at-point :around emacsvox--advice-lispy-kill-at-point-around)
      emacsvox-lispy--advice)

(declare-function emacsvox--yank-text "emacsvox-advice" (start end))

(defun emacsvox--advice-lispy-yank-around (original &rest arguments)
  "Speak the insertion made by ORIGINAL, including text escaped inside quotes."
  (if (not (ems-interactive-p 'lispy-yank))
      (apply original arguments)
    ;; Lispy sets the mark only for an ordinary paste.  The markers also
    ;; converge at the insertion point when Lispy first removes a selection.
    (let ((start (point-marker)) (end (copy-marker (point) t)))
      (unwind-protect
          (prog1 (apply original arguments)
            (when (and (eq (current-buffer) (marker-buffer start)) (< start end))
              (if (emacsvox-aural--password-input-start)
                  (emacsvox-icon 'yank-object)
                (emacsvox-aural-submit
                 (emacsvox--yank-text (marker-position start) (marker-position end))
                 :module 'lispy :occasion 'edit
                 :facts '(:role code-construct :events (object-changed)
                          :code-edit-kind lispy-yank)
                 :compatibility-actions
                 (list (emacsvox-aural-compatibility-icon 'yank-object))
                 :delivery-policy 'replaceable :replacement-key 'speaker
                 :interruption-policy 'lane))))
        (set-marker start nil)
        (set-marker end nil)))))

(push '(lispy-yank :around emacsvox--advice-lispy-yank-around)
      emacsvox-lispy--advice)

(defun emacsvox-lispy--delete-around (target original arguments)
  "Report an actual deletion by TARGET or follow its delimiter jump."
  (if (or (not (eq ems--interactive-fn-name target))
          (emacsvox-aural--password-input-start))
      (apply original arguments)
    (let ((source (current-buffer)) (tick (buffer-chars-modified-tick))
          (start (point)))
      (prog1 (emacsvox--code-deletion-around 'lispy target original arguments 'newline t)
        (when (and (eq source (current-buffer)) (= tick (buffer-chars-modified-tick))
                   (/= start (point)))
          ;; Lispy lands on an opening delimiter but just after a closing quote.
          (let* ((pos (if (< (point) start) (point) (1- (point))))
                 (char (emacsvox-aural-source-substring pos (1+ pos)))
                 (name (if (emacsvox--hidden-deletion-p char) "Hidden text"
                         (emacsvox--deletion-text char))))
            (when name
              (emacsvox-aural-submit
               name :module 'lispy :occasion 'navigation
               :facts (list :role 'code-construct :syntax-role 'delimiter
                            :code-navigation-kind target :events '(focus-entered))
               :lane 'main :delivery-policy 'replaceable :replacement-key target
               :interruption-policy 'lane))))))))

(defun emacsvox--advice-lispy-delete-backward-around (original &rest arguments)
  "Report the result of a Lispy Backspace."
  (emacsvox-lispy--delete-around 'lispy-delete-backward original arguments))

(push '(lispy-delete-backward :around
        emacsvox--advice-lispy-delete-backward-around)
      emacsvox-lispy--advice)

(defun emacsvox--advice-lispy-delete-around (original &rest arguments)
  "Report the result of Lispy forward deletion."
  (emacsvox-lispy--delete-around 'lispy-delete original arguments))

(push '(lispy-delete :around emacsvox--advice-lispy-delete-around)
      emacsvox-lispy--advice)

;;; Advice Help:

(defvar lispy-overlay)
(declare-function emacsvox--protect-symbol-copies "emacsvox-advice-completion")
(declare-function emacsvox-speak--buffer "emacsvox-speak")

(defun emacsvox-lispy--hint (text)
  "Keep the source function's marks on its name in TEXT.
Lispy calls the display function at the beginning of the form."
  (let* ((bounds (save-excursion
                   (when (eq (char-after) ?\() (forward-char 1))
                   (skip-chars-forward "#'`")
                   (bounds-of-thing-at-point 'symbol)))
         (name (and bounds
                    (emacsvox--protect-choice-text
                     (buffer-substring-no-properties (car bounds) (cdr bounds))
                     (car bounds) (cdr bounds)))))
    (if (not (and name (or (emacsvox-aural--marked-string-p name)
                           (text-property-not-all 0 (length name) 'personality nil name))))
        text
      (with-temp-buffer
        (insert text)
        ;; A Lisp name can end in ? or ! even in prose.
        (with-syntax-table (copy-syntax-table)
          (modify-syntax-entry (aref name 0) "_")
          (modify-syntax-entry (aref name (1- (length name))) "_")
          (emacsvox--protect-symbol-copies name (point-min) (point-max)))
        (buffer-string)))))

(defun emacsvox--advice-lispy--show-around (original text)
  "Read TEXT once after ORIGINAL displays a hint or opens the Help window."
  (let* ((hint (save-match-data (emacsvox-lispy--hint text)))
         (help (get-buffer "*lispy-help*"))
         (tick (and help (buffer-chars-modified-tick help))))
    (prog1 (funcall original hint)
      (cond
       ((and (get-buffer-window "*lispy-help*")
             (with-current-buffer "*lispy-help*"
               (not (equal tick (buffer-chars-modified-tick)))))
        (with-current-buffer "*lispy-help*"
          (let ((emacsvox-aural-module 'lispy))
            (emacsvox-speak--buffer nil 'help))))
       ((and (overlayp lispy-overlay) (eq (overlay-buffer lispy-overlay) (current-buffer)))
        (let ((emacsvox-aural-module 'lispy))
          (emacsvox-aural--submit-passage hint 'help)))))))

(push '(lispy--show :around emacsvox--advice-lispy--show-around)
      emacsvox-lispy--advice)

;;; Advice Outliner:

(declare-function emacsvox--restriction-around "emacsvox-advice")

(defun emacsvox--advice-lispy-narrow-around (original &rest args)
  "Describe the bounds left by ORIGINAL with ARGS, even with no mark."
  (let ((emacsvox-aural-module 'lispy))
    (emacsvox--restriction-around 'lispy-narrow original args)))

(push '(lispy-narrow :around emacsvox--advice-lispy-narrow-around)
      emacsvox-lispy--advice)

(defun emacsvox--advice-lispy-widen-around (original &rest args)
  "Describe the bounds after ORIGINAL with ARGS, including a partial widening."
  (if (not (ems-interactive-p 'lispy-widen))
      (apply original args)
    (let ((emacsvox-aural-module 'lispy) (ems--interactive-fn-name 'widen))
      (emacsvox--restriction-around 'widen original args))))

(push '(lispy-widen :around emacsvox--advice-lispy-widen-around)
      emacsvox-lispy--advice)

(defun emacsvox-lispy--outline-feedback ()
  "Speak after moving through a Lispy outline."
  (let ((emacsvox-show-point t))
    (emacsvox-speak-line)))

(defun emacsvox-lispy--heading (target original &rest args)
  "Read a heading when TARGET moves there with ARGS."
  (let ((start (point)))
    (prog1 (apply original args)
      (when (and (ems-interactive-p target) (/= (point) start))
        (emacsvox-lispy--outline-feedback)))))

(dolist (target '(lispy-outline-next lispy-outline-prev))
  (push (list target :around (apply-partially #'emacsvox-lispy--heading target))
        emacsvox-lispy--advice))

(emacsvox-lispy--register-after-group '(lispy-shifttab) #'emacsvox-lispy--outline-feedback)

(defun emacsvox-lispy--install-advice ()
  "Install native advice after Lispy loads."
  (dolist (entry emacsvox-lispy--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target where function '((name . emacsvox)))))))

(with-eval-after-load 'lispy
  (emacsvox-lispy--install-advice))

(provide 'emacsvox-lispy)

;;; emacsvox-lispy.el ends here

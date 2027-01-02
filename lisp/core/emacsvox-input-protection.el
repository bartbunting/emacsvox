;;; emacsvox-input-protection.el --- Preserve privacy across input copies  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Bart Bunting
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Bart Bunting <bart@ursys.com.au>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, Audio Desktop, input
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

;; Editing, messages and completion can all copy text into a new view.
;; Keep the protection on the copy even when its source overlay disappears.
;; Loading these helpers does not register advice or start a speaker.

;;; Code:

(require 'cl-lib)
(require 'minibuffer)
(require 'subr-x)
(require 'emacsvox-aural)
(require 'emacsvox-aural-source)

;;; Copied and inserted text

(defun emacsvox--overlay-nonsticky (start end properties &optional object)
  "Keep mirrored PROPERTIES on START through END out of following text.
Protect every character since the overlay may shrink before insertion.
Preserve other stickiness choices in OBJECT."
  (while (< start end)
    (let ((next (next-single-property-change start 'rear-nonsticky object end))
          (nonsticky (get-text-property start 'rear-nonsticky object)))
      (unless (eq nonsticky t)
        (let ((missing (cl-set-difference properties nonsticky)))
          (when missing
            (put-text-property start next 'rear-nonsticky
                               (append missing nonsticky) object))))
      (setq start next))))

(defun emacsvox--protect-yanked-range (start end kind &optional incoming)
  "Retain missing speech protection KIND from START through END.
For INCOMING private text, the destination's temporary overlay cannot
substitute for the source mask.  Only a mark on the text survives undo."
  (with-silent-modifications
    (while (< start end)
      (let ((next (next-char-property-change start end)))
        (unless (if incoming
                    (or (get-text-property start 'emacsvox-aural--password-source)
                        (get-text-property start 'secret))
                  (or (emacsvox-aural--password-at-p start)
                      (get-char-property start 'secret)))
          (put-text-property start next 'emacsvox-aural--password-source kind)
          (emacsvox--overlay-nonsticky start next '(emacsvox-aural--password-source)))
        (setq start next)))))

(defun emacsvox--restore-inserted-masks (start mask)
  "Apply protected ranges in MASK to matching text inserted at START."
  (let ((offset 0) (limit (length mask)) from)
    (while (setq from (text-property-not-all
                       offset limit 'emacsvox-aural--masked-password nil mask))
      (setq offset (next-single-property-change
                    from 'emacsvox-aural--masked-password mask limit))
      (emacsvox--protect-yanked-range
       (+ start from) (+ start offset)
       (let ((kind (get-text-property from 'emacsvox-aural--masked-password mask)))
         (if (eq kind 'concealed) t kind))
       t))))

(defun emacsvox--mask-source-folds (text)
  "Mark protected and folded runs when describing TEXT in its original view."
  (let* ((mask (emacsvox-aural--mask-passwords text))
         (size (length mask)))
    (when (or (text-property-not-all 0 size 'invisible nil mask)
              (text-property-not-all 0 size emacsvox-aural-source-invisible-property nil mask))
      ;; Masking can return TEXT itself.  Keep the source safe for explicit review.
      (setq mask (copy-sequence mask))
      (let ((start 0))
        (while (< start size)
          (let ((end (next-property-change start mask size)))
            (when (emacsvox-aural--string-invisible-p mask start)
              (put-text-property start end 'emacsvox-aural--masked-password 'hidden mask))
            (setq start end)))))
    mask))

(defun emacsvox--text-for-insertion (text)
  "Restore the properties beneath temporary overlays on a copy of TEXT.
Do this before an insertion filter can set the same property to the
same value for a new reason.  Leave the original string intact."
  (let ((size (length text)) copy)
    (pcase-dolist (`(,marker . ,property)
                   '((emacsvox--overlay-invisible . invisible)
                     (emacsvox--overlay-personality . personality)))
      (let ((pos 0) from)
        (while (setq from (text-property-not-all pos size marker nil text))
          (unless copy (setq copy (copy-sequence text)))
          (setq pos (min (next-single-property-change from marker text size)
                         (next-single-property-change from property text size)))
          (let ((record (get-text-property from marker text)))
            (when (and (consp record) (equal (car record) (get-text-property from property text)))
              (put-text-property from pos property (cdr record) copy)))
          (remove-list-of-text-properties from pos (list marker) copy))))
    ;; A copied mask still applies when inspecting the kill.  On
    ;; insertion the new field controls what is visible.
    (let ((pos 0) (property 'emacsvox-aural--password-source) from)
      (while (setq from (text-property-any pos size property 'concealed text))
        (unless copy (setq copy (copy-sequence text)))
        (setq pos (next-single-property-change from property text size))
        (put-text-property from pos property t copy)))
    (when (or (text-property-not-all 0 size emacsvox-aural-source-invisible-property nil text)
              (text-property-not-all
               0 size emacsvox-aural--source-visibility-captured-property nil text))
      (unless copy (setq copy (copy-sequence text)))
      (remove-list-of-text-properties
       0 size (list emacsvox-aural-source-invisible-property
                    emacsvox-aural--source-visibility-captured-property) copy))
    (or copy text)))

(defun emacsvox--restore-inserted-voices (start end source)
  "Restore explicit voices from SOURCE when it matches START through END.
Case changes can strip text properties.  Retain the underlying voice
of highlighted text, leaving temporary overlays and faces to the mode."
  (let ((size (length source)) (offset 0) from)
    (when (and (= (- end start) size)
               (text-property-not-all 0 size 'personality nil source)
               (string-equal-ignore-case source (buffer-substring-no-properties start end)))
      (with-silent-modifications
        (while (setq from (text-property-not-all offset size 'personality nil source))
          (setq offset
                (min (next-single-property-change from 'personality source size)
                     (next-single-property-change from 'emacsvox--overlay-personality source size)))
          (let* ((current (emacsvox-aural-source-text-property from 'personality source))
                 (mirror (get-text-property from 'emacsvox--overlay-personality source))
                 (voice (if (and (consp mirror) (equal (car mirror) current))
                            (cdr mirror) current)))
            (when voice
              (put-text-property (+ start from) (+ start offset) 'personality voice)
              (emacsvox--overlay-nonsticky (+ start from) (+ start offset) '(personality)))))))))

(defun emacsvox--protect-insertion (string mask start end)
  "Keep MASK on the part of STRING pasted between START and END."
  (when (and (< start end)
             (text-property-not-all 0 (length mask) 'emacsvox-aural--masked-password nil mask))
    ;; A transform can move or expand the protected characters.
    (if (equal string (buffer-substring-no-properties start end))
        (emacsvox--restore-inserted-masks start mask)
      (emacsvox--protect-yanked-range start end 'hidden t))))

(defun emacsvox--insertion-invisible-p (start end)
  "Check the whole insertion from START to END before speech masks replace text."
  (while-let ((next (emacsvox-aural--hidden-end start end)))
    (setq start next))
  (= start end))

;;; Source protection during copying

(declare-function org-fold-folded-p "org-fold" (&optional pos spec-or-alias))

(defun emacsvox--org-copy-fold-p (pos)
  "Return non-nil if only an Org structure fold hides POS.
An Org overlay can take precedence over an unrelated hidden span.  Check
the original properties and lower overlays before allowing explicit review."
  (and (derived-mode-p 'org-mode)
       (fboundp 'org-fold-folded-p)
       (let ((fold (org-fold-folded-p pos '(outline block drawer))))
         (and fold
              (eq fold (get-char-property pos 'invisible))
              (let ((char-property-alias-alist nil))
                (not (emacsvox-aural--invisible-value-p
                      (get-text-property pos 'invisible))))
              (cl-every
               (lambda (overlay)
                 (let ((value (overlay-get overlay 'invisible)))
                   (or (eq value fold)
                       (not (emacsvox-aural--invisible-value-p value)))))
               (overlays-at pos))))))

(defun emacsvox--kill-protection-at (pos)
  "Return the protection or effective source visibility to keep at POS."
  (cond
   ((emacsvox-aural--concealed-at-p pos) 'concealed)
   ((eq (get-text-property pos 'emacsvox-aural--password-source) 'hidden) 'hidden)
   ((or (get-char-property pos 'secret) (emacsvox-aural--password-at-p pos)) t)
   ((invisible-p pos) (if (emacsvox--org-copy-fold-p pos) 'org-fold 'folded))
   ((or (get-char-property pos 'invisible)
        (get-text-property pos emacsvox-aural-source-invisible-property))
    'visible)))

(defun emacsvox--kill-string-protection (string masked pos)
  "Read the protection at POS in STRING before filtering the copy.
The record copy MASKED uses the same stars for visible private text and
an actual password.  Only the latter must stay concealed in live review."
  (let ((kind (get-text-property pos 'emacsvox-aural--password-source string)))
    (cond
     ((memq kind '(concealed concealed-text)) kind)
     ((equal (plist-get (get-text-property pos 'eww-form string) :type) "password")
      'concealed)
     ((get-text-property pos 'emacsvox-aural--masked-password masked))
     (t (pcase (get-text-property pos emacsvox-aural-source-invisible-property masked)
          ('org-fold 'org-fold)
          ('t 'folded))))))

(defun emacsvox--filter-kill (start limit filter &optional string)
  "Call FILTER once, keeping speech protection from START to LIMIT.
The first filter extracts the region.  A later filter can change the
resulting STRING just before Emacs puts it on the kill ring, including
text from a previous cut.  Capture ranges before either filter runs."
  (let* ((source (and string (emacsvox-aural--mask-passwords string)))
         ;; Leave invalid buffer bounds for the original command to report.
         (pos (if source start (max (point-min) start)))
         (stop (if source limit (min (point-max) limit)))
         ranges fallback)
    ;; A copy can span many lines with identical text properties.  Keep
    ;; selective display separately so it can overlap a redaction mark.
    ;; A changed filter result no longer has these source positions.
    (when (and (not source) selective-display (< pos stop))
      (pcase-dolist (`(,from . ,to) (emacsvox-aural--selective-ranges pos stop))
        (push (list (- from start) (- to start) 'folded) ranges)))
    (while (< pos stop)
      (let ((next (if source
                      (min (next-property-change pos source stop)
                           (next-property-change pos string stop))
                    (next-char-property-change pos stop)))
            (kind (if source
                      (emacsvox--kill-string-protection string source pos)
                    (emacsvox--kill-protection-at pos))))
        (when kind
          (unless (eq kind 'visible)
            (when (or (not fallback) (eq fallback 'folded)
                      (memq kind '(concealed concealed-text)))
              ;; A transformed copy cannot safely identify an Org fold.
              (setq fallback (if (eq kind 'org-fold) 'folded kind))))
          (push (list (- pos start) (- next start) kind) ranges))
        (setq pos next)))
    (let* ((original (and ranges
                          (cond (string (substring-no-properties string start limit))
                                ((<= (point-min) start limit (point-max))
                                 (buffer-substring-no-properties start limit)))))
           (text (funcall filter)))
      (when (and ranges (stringp text))
        (setq text (copy-sequence text))
        ;; A filter may change the offsets of the protected characters.
        (unless (equal text original)
          (setq ranges (when fallback (list (list 0 (length text) fallback)))))
        (pcase-dolist (`(,from ,to ,kind) ranges)
          (if (memq kind '(visible folded org-fold))
              ;; A fold affects review of the copy.  Rereading pasted text
              ;; takes a fresh visibility snapshot at its destination.
              (let ((captured emacsvox-aural--source-visibility-captured-property)
                    (hidden emacsvox-aural-source-invisible-property))
                (add-text-properties
                 from to (list captured t hidden
                               (pcase kind ('folded t) ('org-fold 'org-fold))) text)
                (emacsvox--overlay-nonsticky from to (list captured hidden) text))
            (put-text-property from to 'emacsvox-aural--password-source kind text)
            (emacsvox--overlay-nonsticky from to '(emacsvox-aural--password-source) text))))
      text)))

(defun emacsvox--plain-copy-source (start end)
  "Capture speech protection when a command copies START to END as plain text."
  (emacsvox--filter-kill
   start end (lambda () (buffer-substring-no-properties start end))))

(defun emacsvox--extract-kill (extract beg end &optional delete)
  "Pass BEG, END and DELETE to EXTRACT, retaining source protection."
  (let ((filter-buffer-substring-function extract))
    (emacsvox--filter-kill
     (min beg end) (max beg end) (lambda () (funcall extract beg end delete)))))

(defun emacsvox--protect-typed-text (word start end)
  "Keep masks and explicit voices from START through END on typed WORD."
  (let ((copy (emacsvox--extract-kill (lambda (&rest _) word) start end)))
    (when (and (<= (point-min) start end (point-max))
               (= (length word) (- end start))
               (text-property-not-all start end 'personality nil))
      ;; The destination supplies faces and temporary highlights.
      (let ((source (emacsvox--text-for-insertion (buffer-substring start end))))
        (pcase-dolist (`(,from ,to ,props) (object-intervals source))
          (when-let* ((voice (plist-get props 'personality)))
            (when (eq copy word) (setq copy (copy-sequence word)))
            (put-text-property from to 'personality voice copy)
            (emacsvox--overlay-nonsticky from to '(personality) copy)))))
    copy))

(defun emacsvox--protect-choice-text (text start end)
  "Keep marks from START to END on matching TEXT in a separate view.
The choice has its own visibility.  Keep an explicit mute on either copy."
  (if (not (equal text (buffer-substring-no-properties start end)))
      text
    (let ((copy (emacsvox--protect-typed-text text start end)))
      (if (eq copy text) text
        (pcase-dolist (`(,from ,to ,props) (object-intervals text))
          (when-let* ((voice (plist-get props 'personality))
                      ((emacsvox-aural-voice-inaudible-p voice)))
            (put-text-property from to 'personality voice copy)))
        (emacsvox--text-for-insertion copy)))))

(defun emacsvox--plain-yank-choice (text)
  "Make a plain choice from TEXT with its explicit masks and voices.
The chooser displays the words in its own buffer.  Leave behind source
folds, transient highlights and properties that can change the paste."
  (let* ((source (emacsvox--text-for-insertion text))
         (size (length source))
         (copy (emacsvox--filter-kill
                0 size (lambda () (substring-no-properties source)) source))
         (pos 0))
    (while (setq pos (text-property-not-all pos size 'personality nil source))
      (let ((next (next-single-property-change pos 'personality source size)))
        (put-text-property pos next 'personality (get-text-property pos 'personality source) copy)
        (emacsvox--overlay-nonsticky pos next '(personality) copy)
        (setq pos next)))
    copy))

(defun emacsvox--quoted-choice (value)
  "Quote a string VALUE for a selector without printing its properties.
Keep the marks and voice of each escaped character on its backslash too."
  (if (not (and (stringp value) (object-intervals value))) (prin1-to-string value)
    (let ((text (emacsvox--plain-yank-choice (emacsvox-aural--describe-passwords value t))))
      (concat "\""
              (replace-regexp-in-string
               "[\"\\\\]" (lambda (s)
                           (let ((escape (copy-sequence s)))
                             (aset escape 0 ?\\)
                             (concat escape s)))
               text t t)
              "\""))))

;;; Completion defaults and choices

(defun emacsvox--completion-may-have-mask-p (text size)
  "Check the first SIZE characters of TEXT for possible speech masks."
  (and (or (text-properties-at 0 text) (next-property-change 0 text))
       (or (text-property-not-all 0 size 'secret nil text)
           (text-property-not-all 0 size 'emacsvox--overlay-secret nil text)
           (text-property-not-all 0 size 'emacsvox-aural--password-source nil text)
           (text-property-not-all 0 size 'emacsvox-aural--masked-password nil text)
           (text-property-not-all 0 size 'eww-form nil text))))

(defun emacsvox--prompt-default-copies (value)
  "Locate VALUE in the formatted prompt and any matching initial input."
  (let* ((prompt (minibuffer-prompt))
         ;; Mark the conversion to distinguish the value from a word in the
         ;; prompt.  A custom format can omit the default altogether.
         (field (ignore-errors
                  (format (substitute-command-keys minibuffer-default-prompt-format)
                          (propertize value 'emacsvox--default-value t))))
         (offset (and field (text-property-any 0 (length field)
                                               'emacsvox--default-value t field)))
         (pos 0) copies)
    (when (and offset (stringp prompt)
               (or (not (equal field value))
                   (string-suffix-p (concat field ": ") prompt)
                   (string-suffix-p field prompt))
               (<= (+ offset (length value)) (length field))
               (equal (substring field offset (+ offset (length value))) value))
      (while (setq pos (string-search field prompt pos))
        (push (+ (point-min) pos offset) copies)
        (cl-incf pos (length field))))
    ;; Readers with their own prompt format can mark the default in place.
    (when-let* (((stringp prompt))
                (start (text-property-any 0 (length prompt) 'emacsvox--default-value t prompt))
                ((<= (+ start (length value)) (length prompt)))
                ((equal value (substring prompt start (+ start (length value))))))
      (cl-pushnew (+ (point-min) start) copies))
    (when (equal value (minibuffer-contents-no-properties))
      (push (minibuffer-prompt-end) copies))
    copies))

(defun emacsvox--protect-default-copies (value copies &optional choice partial keep-folds)
  "Keep masks from VALUE and its COPIES on each copy or on CHOICE.
Mark CHOICE alone when supplied.  PARTIAL marks a shared prefix
whose protection can be replaced when the choice is known.
Each copy has its own visibility.  Use KEEP-FOLDS when describing the
original object, as in Help for a button label."
  (let ((size (length value)) (property 'emacsvox-aural--masked-password)
        (protect (if keep-folds #'emacsvox--mask-source-folds
                   #'emacsvox-aural--mask-passwords)))
    (dolist (source (cons nil copies))
      (let ((mask (funcall protect (if source
                                      (emacsvox-aural-source-substring source (+ source size))
                                    value)))
            (end 0) start)
        (while (setq start (text-property-not-all end size property nil mask))
          (setq end (next-single-property-change start property mask size))
          (let ((kind (get-text-property start property mask)))
            (if choice
                (put-text-property start end 'emacsvox-aural--password-source kind choice)
              (dolist (dest copies)
                (emacsvox--protect-yanked-range
                  (+ dest start) (+ dest end)
                  (cond (partial (if (eq kind 'hidden) 'hidden-prefix 'completion-prefix))
                        ((eq kind t) 'completion-default)
                        (t kind))
                  (null source))))))))))

(defun emacsvox--buffer-name-prompt-p ()
  "Return non-nil while a buffer reader owns this prompt."
  (or (memq minibuffer-history-variable '(buffer-name-history ido-buffer-history))
      (eq minibuffer-completion-table 'internal-complete-buffer)))

(defun emacsvox--completion-field-mask (end &optional default)
  "Return explicit field masks on input up to END, excluding candidate rows.
Masks restored from DEFAULT protect that choice alone.  Each displayed
choice and the completed input have their own visibility."
  (when (minibufferp)
    (let* ((start (minibuffer-prompt-end))
           (pos start)
           (copy (and default (equal default (buffer-substring-no-properties start end))))
           (titles (emacsvox--buffer-name-prompt-p))
           kind)
      (while (and (< pos end) (not kind))
        (let ((source (emacsvox-aural--password-at-p pos))
              (restored (and copy (get-text-property
                                   (- pos start) 'emacsvox-aural--password-source default))))
          (setq kind
                (cond
                 ((get-char-property pos 'secret) t)
                 ((and restored (or (eq source 'completion-default)
                                    (and (eq source 'hidden) (eq restored 'hidden)))) nil)
                 ((memq source '(completion-prefix hidden-prefix)) nil)
                 ((eq source 'hidden) 'hidden)
                 ;; Each buffer candidate has its own title masks.
                 ((and (not titles) source) t))
                pos (next-char-property-change pos end))))
      kind)))

(defun emacsvox--protect-buffer-name (name)
  "Restore the title's masks on a speech copy of NAME."
  (when-let* ((buffer (get-buffer name))
              ((not (equal name (emacsvox-aural--feedback-buffer-name buffer))))
              (source (car (buffer-local-value 'emacsvox-aural--protected-source-name buffer)))
              ((equal name source)))
    (setq name (copy-sequence name))
    (pcase-dolist (`(,start ,end ,props) (object-intervals source))
      (when props (add-text-properties start end props name))))
  name)

(defun emacsvox--protect-buffer-input (&optional partial)
  "Keep buffer title masks on a completed name or a history entry.
With PARTIAL, the newly completed text can be a prefix shared by
several names.  Keep protection from every matching title."
  (when (and (minibufferp) (emacsvox--buffer-name-prompt-p))
    (let* ((input (minibuffer-contents-no-properties))
           (match (get-buffer input))
           (buffers (if match (list match) (and partial (buffer-list))))
           (start (minibuffer-prompt-end))
           (property 'emacsvox-aural--password-source))
      ;; Emacs can keep the shared letters when it inserts a choice.
      ;; Replace only their provisional masks once the name is known.
      (when match
        (let ((pos start))
          (with-silent-modifications
            (while (setq pos (text-property-any pos (point-max) property 'buffer-prefix))
              (remove-list-of-text-properties
               pos (next-single-property-change pos property nil (point-max))
               (list property))))))
      (unless (string-empty-p input)
        (dolist (buffer buffers)
          (when-let* ((name (buffer-name buffer))
                      ((string-prefix-p input name completion-ignore-case))
                      (source (emacsvox--protect-buffer-name name))
                      ((not (eq name source)))
                      (prefix (substring source 0 (length input))))
            (pcase-dolist (`(,from ,to ,props) (object-intervals prefix))
              (when-let* ((kind (plist-get props property)))
                (emacsvox--protect-yanked-range
                 (+ start from) (+ start to)
                 (if (or match (eq kind 'hidden)) kind 'buffer-prefix))))))))))

(defun emacsvox--protect-command-buffer-names ()
  "Keep live buffer title masks in the editable command history.
Match the strings Emacs printed without reading or evaluating the input."
  (when (and (minibufferp) (eq minibuffer-history-variable 'command-history))
    (let ((input (minibuffer-contents-no-properties))
          (start (minibuffer-prompt-end)))
      (dolist (buffer (buffer-list))
        (when-let* ((name (buffer-name buffer))
                    (literal (prin1-to-string name))
                    (pos (string-search literal input))
                    (source (emacsvox--protect-buffer-name name))
                    ((not (eq name source))))
          ;; A quote or backslash needs more space in the printed string.
          ;; Count the opening quote, omitting the closing one on each prefix.
          (while pos
            (pcase-dolist (`(,from ,to ,props) (object-intervals source))
              (when-let* ((kind (plist-get props 'emacsvox-aural--password-source)))
                (emacsvox--protect-yanked-range
                 (+ start pos -1 (length (prin1-to-string (substring name 0 from))))
                 (+ start pos -1 (length (prin1-to-string (substring name 0 to))))
                 kind)))
            (setq pos (string-search literal input (+ pos (length literal))))))))))

(defvar-local emacsvox--protected-completion-default nil
  "Default with masks from the prompt, the value and matching input.")

(defun emacsvox--completion-table-item (name table)
  "Find the original string for NAME in TABLE without querying a provider."
  (when (and (stringp name) (consp table) (not (functionp table)))
    (let* ((entry (assoc-string name table))
           (key (if (consp entry) (car entry) entry)))
      (and (stringp key) key))))

(defun emacsvox--file-default-offset (value)
  "Return the file name offset if VALUE names a file in the prompt directory."
  (when (and minibuffer-completing-file-name (stringp default-directory))
    ;; The file reader can abbreviate the directory before entering the prompt.
    (let* ((directory (if (string-prefix-p default-directory value)
                          default-directory
                        (abbreviate-file-name default-directory)))
           (offset (length directory)))
      (and (< 0 offset (length value))
           (string-prefix-p directory value)
           (not (string-search "/" value offset))
           offset))))

(defun emacsvox--remember-completion-default (value &optional candidate)
  "Protect copies of VALUE and any matching CANDIDATE, returning the positions."
  (when (and (stringp value) (not (string-empty-p value)))
    (let ((copies (emacsvox--prompt-default-copies value))
          (copy (substring-no-properties value))
          short-copies)
      (emacsvox--protect-default-copies value copies copy)
      (when (and (equal value candidate) (not (eq value candidate)))
        (emacsvox--protect-default-copies candidate nil copy))
      ;; Save prompts can display just the file name for an absolute default.
      ;; Exchange masks only over the characters shared by both copies.
      (when-let* ((offset (emacsvox--file-default-offset value))
                  (name (substring copy offset))
                  ((setq short-copies (emacsvox--prompt-default-copies name))))
        (emacsvox--protect-default-copies name short-copies name)
        (emacsvox--protect-default-copies name short-copies)
        (setq copy (concat (substring copy 0 offset) name)))
      (when (text-property-not-all 0 (length copy) 'emacsvox-aural--password-source nil copy)
        (setq emacsvox--protected-completion-default copy)
        (emacsvox--protect-default-copies copy copies))
      (or copies short-copies))))

(defun emacsvox--completion-default-form (value name)
  "Return default VALUE in the same form as NAME in this prompt.
File choices can omit the directory, as can the editable input.
A name in another directory denotes a different file."
  (if-let* (((stringp value))
            ((stringp name))
            ((minibufferp))
            (offset (emacsvox--file-default-offset value))
            ((not (file-name-directory name)))
            (dir (or (file-name-directory (minibuffer-contents-no-properties))
                     default-directory))
            ((or (equal dir default-directory)
                 (equal dir (substring value 0 offset))
                 (equal dir (abbreviate-file-name default-directory)))))
      (substring value offset)
    value))

(defun emacsvox--protect-default-choice (name)
  "Return NAME with the default's masks when it is the same choice."
  (when-let* ((source (emacsvox--completion-default-form
                        emacsvox--protected-completion-default name))
              ((equal name source)))
    (setq name (copy-sequence name))
    (emacsvox--protect-default-copies source nil name))
  name)

(defun emacsvox--protect-default-input (&optional partial)
  "Restore the default's masks on matching input, allowing a prefix if PARTIAL."
  (when-let* (((minibufferp))
              (input (minibuffer-contents-no-properties))
              ((not (string-empty-p input)))
              (source (emacsvox--completion-default-form
                       emacsvox--protected-completion-default input))
              ((if partial (string-prefix-p input source) (equal input source))))
    (emacsvox--protect-default-copies (substring source 0 (length input))
                                       (list (minibuffer-prompt-end)) nil
                                       (< (length input) (length source)))))

(defun emacsvox--prepare-minibuffer-default ()
  "Protect existing copies of the default and return any separate value."
  (let* ((raw (if (consp minibuffer-default) (car minibuffer-default) minibuffer-default))
         (value (if (and (stringp raw) (emacsvox--buffer-name-prompt-p))
                    (emacsvox--protect-buffer-name raw)
                  raw))
         (copies (emacsvox--remember-completion-default
                  value (emacsvox--completion-table-item value minibuffer-completion-table))))
    (and (not copies) (stringp minibuffer-default) value)))

(provide 'emacsvox-input-protection)

;;; emacsvox-input-protection.el ends here

;;; emacsvox-emoji.el --- Conservative emoji speech names -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Emacsvox contributors
;; Maintainer: Emacsvox contributors
;; Keywords: accessibility, multimedia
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

;; Optional speech naming uses exact entries from Emacs's bundled emoji data.
;; Keep the private upstream table behind this adapter; never use the picker
;; helper, which can fall back to naming the first character of a sequence.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(defvar emoji--names)

(declare-function ucs-normalize-NFC-string "ucs-normalize" (str))

(defun emacsvox-emoji--greek-letter-p (char)
  "Whether CHAR is a letter in the Greek or Greek Extended block."
  (and (or (<= #x370 char #x3ff) (<= #x1f00 char #x1fff))
       (eq (aref char-script-table char) 'greek)
       (memq (get-char-code-property char 'general-category) '(Lu Ll Lt))))

(defun emacsvox-emoji--greek-data (sequence)
  "Name a complete Greek letter SEQUENCE, ignoring case and accents.
Only accept sequences that compose to one letter.  Preserve unknown marks,
presentation selectors and joined sequences."
  (when (and (<= 1 (length sequence) 4)
             (emacsvox-emoji--greek-letter-p (aref sequence 0)))
    (let ((letter (if (= (length sequence) 1) sequence
                    (require 'ucs-normalize)
                    (ucs-normalize-NFC-string sequence))))
      (when (= (length letter) 1)
        (let* ((char (aref letter 0))
               (name (get-char-code-property char 'name))
               ;; Variant forms such as ϕ decompose to the standard letter.
               (parts (get-char-code-property char 'decomposition))
               (base (if (eq (car parts) 'compat)
                         (get-char-code-property (cadr parts) 'name)
                       name)))
          (when base
            (let* ((stem (car (split-string base " WITH ")))
                   (spoken (downcase
                            (string-remove-suffix
                             " SYMBOL"
                             (replace-regexp-in-string
                              "^GREEK \\(?:SMALL \\|CAPITAL \\)?\\(?:LETTER \\)?\\(?:FINAL \\)?"
                              "" stem)))))
              (list :name (if (equal spoken "lamda") "lambda" spoken) ; codespell:ignore lamda
                    :source 'unicode-greek :unicode-name name
                    :emacs-version emacs-version))))))))

(defun emacsvox-emoji--arrow-data (sequence)
  "Return Unicode evidence for a complete arrow or harpoon SEQUENCE.
Accept a single symbol, optionally followed by a text or emoji presentation
selector.  Joined sequences and other combining characters stay intact."
  (when (and (stringp sequence)
             (or (= (length sequence) 1)
                 (and (= (length sequence) 2)
                      (memq (aref sequence 1) '(#xFE0E #xFE0F)))))
    (let ((char (aref sequence 0)))
      (when (and (> char 127)
                 (memq (get-char-code-property char 'general-category)
                       '(Sm So Sk)))
        (let ((name (get-char-code-property char 'name)))
          (when (and (stringp name)
                     (string-match-p "\\b\\(?:ARROW\\|HARPOON\\)" name))
            (list :name (downcase name) :source 'unicode-arrow
                  :unicode-name name :emacs-version emacs-version)))))))

(defun emacsvox-emoji--box-drawing-data (sequence)
  "Return the Unicode name of a complete box-drawing SEQUENCE.
Only a single character in the Box Drawing block qualifies.  Joined or
accented sequences retain their original text."
  (when (and (stringp sequence) (= (length sequence) 1)
             (<= #x2500 (aref sequence 0) #x257F))
    (when-let* ((name (get-char-code-property (aref sequence 0) 'name)))
      (list :name (downcase name) :source 'unicode-box-drawing
            :unicode-name name :emacs-version emacs-version))))

(defun emacsvox-emoji--lookup (sequence)
  "Return a bundled name and data evidence for SEQUENCE, or a diagnostic.
Arrows prefer emoji names, then use their exact Unicode symbol names.
Failures are data, never speech errors.  No network or display is involved."
  (condition-case nil
      (if (and (stringp sequence)
               ;; `require' walks load history even for a loaded feature.
               ;; Avoid that work for every character in a spoken item.
               (or (featurep 'emoji-labels) (require 'emoji-labels nil t))
               (boundp 'emoji--names)
               (hash-table-p emoji--names)
               (eq (hash-table-test emoji--names) 'equal))
          (let* ((arrow (emacsvox-emoji--arrow-data sequence))
                 (base (and arrow (substring sequence 0 1)))
                 (lookup-sequence
                  (cond ((gethash sequence emoji--names) sequence)
                        ((and base (gethash base emoji--names)) base)
                        (base (or (cdr (assoc base '(("←" . "⬅") ("↑" . "⬆")
                                                    ("→" . "➡") ("↓" . "⬇"))))
                                  base))
                        (t sequence)))
                 (name (gethash lookup-sequence emoji--names)))
            (if (and (stringp name) (not (string-empty-p name)))
                (list :name (substring-no-properties name)
                      :name-sequence lookup-sequence
                      :emacs-version emacs-version
                      :data-file (symbol-file 'emoji--names 'defvar))
              (or arrow (emacsvox-emoji--box-drawing-data sequence)
                  (emacsvox-emoji--greek-data sequence)
                  (list :diagnostic 'missing-name))))
        (list :diagnostic 'unavailable-data))
    (error (list :diagnostic 'unavailable-data))))

(defgroup emacsvox-emoji nil
  "Optional names for emoji, symbols and Greek letters in speech."
  :group 'emacsvox)

(defcustom emacsvox-emoji-naming-enabled t
  "Whether speech names emoji, arrows, box drawings and Greek letters.
This option and the other emoji options can be set buffer-locally or in a
mode hook.  Source buffers keep their original text."
  :type 'boolean :group 'emacsvox-emoji)

(defcustom emacsvox-emoji-greek-letters 'always
  "How to read Greek letters when emoji and symbol naming is enabled.
English letter names omit case and accents.  The approved sequences and
occurrence limit still apply.  Set this locally for a buffer or mode."
  :type '(choice
          (const :tag "Always name"
                 :doc "Spell out even whole Greek words by letter name." always)
          (const :tag "Isolated letters only"
                 :doc "Leave adjacent Greek letters together for the speech engine." isolated)
          (const :tag "Original text"
                 :doc "Send Greek letters unchanged, allowing engine fallback." original))
  :group 'emacsvox-emoji)

(defcustom emacsvox-emoji-approved-sequences t
  "Complete sequences eligible for automatic speech naming.
The default t uses Emacs's emoji table, Unicode arrow, harpoon, box-drawing
and Greek letter names, and custom names.  A list restricts naming to complete
sequences; inclusion does not imply that this Emacs version supplies a name."
  :type '(choice (const :tag "All named emoji" t)
                 (repeat :tag "Only these sequences" string))
  :group 'emacsvox-emoji)

(defcustom emacsvox-emoji-maximum-count 64
  "Maximum eligible occurrences per speech object or preview sample.
Accepts zero through 64; repetitions count separately.  The default 64 allows
ordinary decorated messages to retain their preferred speech engine.
Above this limit, the entire item retains its original symbols and letters."
  :type 'natnum :group 'emacsvox-emoji)

(defcustom emacsvox-emoji-custom-names nil
  "Spoken names overriding Emacs data for eligible complete sequences.
Names must contain 1 to 80 characters with no control characters.  Empty
names are invalid; use an explicit pronunciation to omit a symbol."
  :type '(alist :key-type string :value-type string) :group 'emacsvox-emoji)

(defun emacsvox-emoji--copy-policy-value (value)
  "Copy policy VALUE, including mutable configuration strings."
  (cond ((stringp value) (substring-no-properties value))
        ((consp value) (cons (emacsvox-emoji--copy-policy-value (car value))
                             (emacsvox-emoji--copy-policy-value (cdr value))))
        (t value)))

(defun emacsvox-emoji--snapshot ()
  "Copy the current source's naming policy for one operation."
  (list :enabled emacsvox-emoji-naming-enabled
        :greek emacsvox-emoji-greek-letters
        :approved (emacsvox-emoji--copy-policy-value emacsvox-emoji-approved-sequences)
        :maximum emacsvox-emoji-maximum-count
        :names (emacsvox-emoji--copy-policy-value emacsvox-emoji-custom-names)))

(defun emacsvox-emoji--valid-name-p (name)
  "Whether NAME is a bounded nonempty spoken expansion."
  (and (stringp name) (<= 1 (length name) 80)
       (not (string-match-p "[[:cntrl:]]" name))
       (not (string-empty-p (string-trim name)))))

(defun emacsvox-emoji--valid-policy-p (policy)
  "Whether POLICY is safe to use without unbounded expansion."
  (let ((approved (plist-get policy :approved)) (names (plist-get policy :names))
        (maximum (plist-get policy :maximum)))
    (and (integerp maximum) (<= 0 maximum 64)
         (or (eq approved t)
             (and (proper-list-p approved) (<= (length approved) 64)
                  (cl-every (lambda (s) (and (stringp s) (<= 1 (length s) 32))) approved)))
         (proper-list-p names) (<= (length names) 64)
         (cl-every (lambda (entry)
                     (and (consp entry) (stringp (car entry))
                          (<= 1 (length (car entry)) 32)
                          (emacsvox-emoji--valid-name-p (cdr entry)))) names))))

(defun emacsvox-emoji--extension-p (char)
  "Whether CHAR must stay attached to its preceding base."
  (and char
       (or (memq (get-char-code-property char 'general-category) '(Mn Mc Me))
           (<= #xFE00 char #xFE0F) (<= #xE0100 char #xE01EF)
           (<= #x1F3FB char #x1F3FF) (<= #xE0020 char #xE007F))))

(defun emacsvox-emoji--sequence-end (text start)
  "Find a conservative complete sequence in TEXT at START.
Keep unknown joined sequences intact without depending on font composition."
  (let ((end (1+ start)) (length (length text)))
    (when (and (<= #x1F1E6 (aref text start) #x1F1FF)
               (< end length) (<= #x1F1E6 (aref text end) #x1F1FF))
      (cl-incf end))
    (while (and (< end length)
                (or (emacsvox-emoji--extension-p (aref text end))
                    (= (aref text end) #x200D)
                    (= (aref text (1- end)) #x200D)))
      (cl-incf end))
    end))

(defconst emacsvox-emoji--anchor-properties
  '(emacsvox-aural-positioned-facts emacsvox-aural-concrete-positioned-actions)
  "Properties that belong only to the first character of an expansion.")

(defun emacsvox-emoji--ordinary-properties (text position)
  "Copy TEXT properties at POSITION, excluding positioned anchors."
  (let ((properties (copy-sequence (text-properties-at position text))))
    (dolist (property emacsvox-emoji--anchor-properties)
      (cl-remf properties property))
    properties))

(defun emacsvox-emoji--replaceable-p (text start end)
  "Whether a sequence has uniform ownership and no internal positioned cue."
  (and (not (get-text-property start 'emacsvox-emoji-blocked text))
       (not (get-text-property start 'emacsvox-emoji-prepared text))
       (not (get-text-property start 'emacsvox-emoji-pronounced text))
       (let ((properties (emacsvox-emoji--ordinary-properties text start))
             (position (1+ start)) (valid t))
         (while (and valid (< position end))
           (setq valid
                 (and (equal properties (emacsvox-emoji--ordinary-properties text position))
                      (not (cl-some (lambda (p) (get-text-property position p text))
                                    emacsvox-emoji--anchor-properties))))
           (cl-incf position))
         valid)))

(defun emacsvox-emoji--isolated-greek-p (text start end)
  "Whether the Greek letter at START through END has no Greek neighbour in TEXT."
  (while (and (> start 0) (emacsvox-emoji--extension-p (aref text (1- start))))
    (cl-decf start))
  (not (or (and (> start 0) (emacsvox-emoji--greek-letter-p (aref text (1- start))))
           (and (< end (length text)) (emacsvox-emoji--greek-letter-p (aref text end))))))

(defun emacsvox-emoji--eligible-p (text start end sequence policy)
  "Whether SEQUENCE at START through END in TEXT qualifies under POLICY."
  (and (or (not (emacsvox-emoji--greek-letter-p (aref text start)))
           (pcase (plist-get policy :greek)
             ('always t)
             ('isolated (emacsvox-emoji--isolated-greek-p text start end))))
       (if (eq (plist-get policy :approved) t)
           (or (assoc sequence (plist-get policy :names))
               (plist-get (emacsvox-emoji--lookup sequence) :name))
         (member sequence (plist-get policy :approved)))))

(defun emacsvox-emoji--item-policy (text policy)
  "Freeze the original eligible occurrence limit for TEXT under POLICY."
  (let ((policy (copy-tree policy)) (position 0) (count 0))
    (when (and (plist-get policy :enabled) (emacsvox-emoji--valid-policy-p policy))
      (while (and (< position (length text)) (<= count (plist-get policy :maximum)))
        (let ((end (emacsvox-emoji--sequence-end text position)))
          (when (emacsvox-emoji--eligible-p
                 text position end (substring-no-properties text position end) policy)
            (cl-incf count))
          (setq position end)))
      (setq policy (plist-put policy :count-exceeded (> count (plist-get policy :maximum)))))
    policy))

(defun emacsvox-emoji--prepare (text policy)
  "Prepare one original TEXT item under explicit frozen POLICY.
Return :text, bounded :replacements and :diagnostics.  Replacement evidence
contains zero-based source and output boundaries.  Never modify TEXT or POLICY.
Unknown sequences and mixed-property candidates remain intact."
  (cond
   ((not (plist-get policy :enabled)) (list :text text))
   ((not (emacsvox-emoji--valid-policy-p policy))
    (list :text text :diagnostics '(invalid-policy)))
   ((plist-get policy :count-exceeded) (list :text text :diagnostics '(count-exceeded)))
   (t
    (let ((position 0) (count 0) candidates diagnostics)
      ;; Missing individual names are ordinary text in full-table mode.
      ;; Still report a broken table once, even with no eligible candidates.
      (when (and (eq (plist-get policy :approved) t)
                 (eq (plist-get (emacsvox-emoji--lookup "") :diagnostic) 'unavailable-data))
        (push 'unavailable-data diagnostics))
      (while (< position (length text))
        (let* ((end (emacsvox-emoji--sequence-end text position))
               (sequence (substring-no-properties text position end)))
          (when (and (emacsvox-emoji--eligible-p text position end sequence policy)
                     (not (get-text-property position 'emacsvox-emoji-pronounced text))
                     (not (get-text-property position 'emacsvox-emoji-prepared text)))
            (cl-incf count)
            ;; Never retain more candidates than can be expanded.
            (when (<= count (plist-get policy :maximum))
              (if (emacsvox-emoji--replaceable-p text position end)
                  (push (list position end sequence) candidates)
                (cl-pushnew 'property-boundary diagnostics))))
          (setq position end)))
      (if (> count (plist-get policy :maximum))
          (list :text text :diagnostics '(count-exceeded))
        (let ((source 0) (output 0) pieces replacements)
          (dolist (candidate (nreverse candidates))
            (pcase-let* ((`(,start ,end ,sequence) candidate)
                         (custom (assoc sequence (plist-get policy :names)))
                         (data (if custom (list :name (cdr custom) :source 'custom)
                                 (emacsvox-emoji--lookup sequence)))
                         (name (plist-get data :name)))
              (if (not (emacsvox-emoji--valid-name-p name))
                  (cl-pushnew (or (plist-get data :diagnostic) 'invalid-name) diagnostics)
                (let* ((before (substring text source start))
                       (prefix (if (and (> start 0)
                                        (not (and (= start source) pieces
                                                  (string-suffix-p " " (car pieces))))
                                        (or (memq (char-syntax (aref text (1- start))) '(?w ?_))
                                            (eq (get-char-code-property (aref text (1- start))
                                                                        'general-category) 'So))) " " ""))
                       (suffix (if (and (< end (length text))
                                        (memq (char-syntax (aref text end)) '(?w ?_))) " " ""))
                       (spoken (concat prefix name suffix)))
                  (set-text-properties 0 (length spoken)
                                       (emacsvox-emoji--ordinary-properties text start) spoken)
                  (put-text-property 0 (length spoken) 'emacsvox-emoji-prepared t spoken)
                  (dolist (property emacsvox-emoji--anchor-properties)
                    (when-let* ((value (get-text-property start property text)))
                      (put-text-property 0 1 property value spoken)))
                  (push before pieces) (cl-incf output (length before))
                  ;; A replaceable sequence has uniform properties.  Keep a
                  ;; marked name in live speech only, including in previews.
                  (unless (get-text-property start 'emacsvox-aural--password-source text)
                    (push (append (list :sequence sequence :name name
                                        :source-start start :source-end end
                                        :output-start output :output-end (+ output (length spoken)))
                                  (copy-tree data)) replacements))
                  (push spoken pieces) (cl-incf output (length spoken))
                  (setq source end)))))
          (push (substring text source) pieces)
          (list :text (apply #'concat (nreverse pieces))
                :replacements (nreverse replacements) :diagnostics diagnostics)))))))

(defun emacsvox-emoji--retained-text (text evidence)
  "Mark retained TEXT with its original naming EVIDENCE for voice auditions."
  (if (and evidence (stringp text))
      (propertize (copy-sequence text) 'emacsvox-emoji-retained t
                  'emacsvox-emoji-evidence (copy-tree evidence))
    text))

(defun emacsvox-emoji--explanation (evidence)
  "Describe bounded preparation EVIDENCE without claiming playback."
  (append
   (mapcar (lambda (entry)
             (format "Speech text: %s spoken as %s."
                     (plist-get entry :sequence) (plist-get entry :name)))
           (plist-get evidence :replacements))
   (mapcar (lambda (diagnostic)
             (concat "Emoji naming skipped: "
                     (pcase diagnostic
                       ('count-exceeded "the original item exceeds the occurrence limit")
                       ('property-boundary "a sequence crosses a style or cue boundary")
                       ('invalid-policy "invalid emoji settings")
                       ('missing-name "this Emacs has no exact name")
                       ('invalid-name "the name is empty, too long, or contains controls")
                       (_ "Emacs emoji data is unavailable")) "."))
           (plist-get evidence :diagnostics))))

(provide 'emacsvox-emoji)
;;; emacsvox-emoji.el ends here

;;; emacsvox-py.el --- Speech enable Python -*- lexical-binding: t; -*-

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

;; This speech-enables python-mode available on sourceforge and ELPA

;;; Code:

;;   Required modules:
(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-advice-editing)
(require 'emacsvox-input-protection)
(require 'emacsvox-aural-submission)
(require 'emacsvox-aural-transport)
(require 'emacsvox-aural-provider-workflows)

(with-no-warnings (require 'python-mode "python-mode" 'no-error))

(declare-function py-beginning-of-block "ext:python-mode" ())
(declare-function py-forward-block "ext:python-mode" (&optional bol))
(declare-function emacsvox--protect-symbol-copies "emacsvox-advice-completion")
(declare-function emacsvox-advice-completion--in-region "emacsvox-advice-completion")
(declare-function emacsvox-post-self-insert-hook "emacsvox-speak-characters")
(defvar py-dotted-expression-syntax-table)
(defvar py-result)
(defvar py-output-buffer)

;;;  Semantic aural presentation:

(defun emacsvox-py-enable-aural-context ()
  "Identify the current Python Mode buffer to Aural Presentation."
  (setq-local emacsvox-aural-module 'python))

(add-hook 'python-mode-hook #'emacsvox-py-enable-aural-context)

(defun emacsvox-py--edit-facts (kind &optional syntax-role)
  "Return facts for Python Mode edit KIND and optional SYNTAX-ROLE."
  (list
   :role 'code-construct
   :events '(object-changed)
   :syntax-role (or syntax-role 'construct)
   :code-edit-kind kind))

(defun emacsvox-py--operation-facts (target outcome)
  "Return facts for Python Mode operation TARGET with OUTCOME."
  (list
   :role 'code-operation
   :events
   (list
    (pcase outcome
      ('started 'operation-started)
      ('completed 'operation-completed)
      (_ 'operation-failed)))
   :code-operation-kind target))

(defun emacsvox-py--submit-actions
    (facts occasion &optional icons)
  "Submit Python Mode FACTS under OCCASION with compatibility ICONS."
  (emacsvox-aural-submit-actions
   :facts facts
   :module 'python
   :occasion occasion
   :compatibility-actions
   (mapcar #'emacsvox-aural-compatibility-icon icons)))

(defun emacsvox-py--submit-text
    (text facts occasion &optional before-icons after-icons)
  "Submit Python Mode TEXT under FACTS and OCCASION.
BEFORE-ICONS and AFTER-ICONS preserve package feedback inside the transaction."
  (emacsvox-aural-submit
   text
   :facts facts
   :module 'python
   :occasion occasion
   :compatibility-actions
   (append
    (mapcar #'emacsvox-aural-compatibility-icon before-icons)
    (mapcar
     (lambda (icon)
       (emacsvox-aural-compatibility-icon icon 'after))
     after-icons))))

(defun emacsvox-py--submit-message
    (text facts occasion &optional before-icons after-icons)
  "Display and natively present Python Mode TEXT."
  (let ((emacsvox-speak-messages nil))
    (message "%s" text))
  (emacsvox-py--submit-text
   text facts occasion before-icons after-icons))

(defun emacsvox-py--buffer-summary ()
  "Return a concise voice-preserving summary of the selected buffer."
  (concat
   (propertize (emacsvox--protect-buffer-name (buffer-name))
               'personality 'voice-lighten-medium)
   ", "
   (propertize
    (downcase (format-mode-line mode-name))
    'personality 'voice-animate)))

(defun emacsvox-py--remove-captured-source-icon
    (content icon source-offset source-length)
  "Return CONTENT without ICON already captured at SOURCE-OFFSET.
SOURCE-LENGTH is the length of the source line before spoken prefixes."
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

(defun emacsvox-py--present-current-line
    (facts occasion &optional before-icons after-icons)
  "Present the current line as one Python Mode transaction.
FACTS and OCCASION describe the line.  BEFORE-ICONS and AFTER-ICONS add
package-specific feedback around speech."
  (let* ((source-icon (get-char-property (point) 'auditory-icon))
         (source-offset (- (point) (line-beginning-position)))
         (source-length
          (- (line-end-position) (line-beginning-position)))
         (context (emacsvox-aural-capture-context 'python occasion))
         (submit-actions
          (symbol-function 'emacsvox-aural-submit-actions))
         (icons (copy-sequence before-icons))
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
                 (plist-get arguments :compatibility-actions)
                 (mapcar
                  (lambda (icon)
                    (emacsvox-aural-compatibility-icon icon 'after))
                  after-icons)))))))
        (emacsvox-speak-line-with-speaker
         (lambda (content)
           (setq submitted t)
           (emacsvox-aural-submit
            (emacsvox-py--remove-captured-source-icon
             content source-icon source-offset source-length)
            :facts facts
            :context context
            :module 'python
            :occasion occasion
            :compatibility-actions
            (append
             (mapcar #'emacsvox-aural-compatibility-icon icons)
             (mapcar
              (lambda (icon)
                (emacsvox-aural-compatibility-icon icon 'after))
              after-icons)))))))
    (unless submitted
      (emacsvox-aural-submit-actions
       :facts facts
       :context context
       :module 'python
       :occasion occasion
       :compatibility-actions
       (append
        (mapcar #'emacsvox-aural-compatibility-icon icons)
        (mapcar
         (lambda (icon)
           (emacsvox-aural-compatibility-icon icon 'after))
         after-icons))))))

(defun emacsvox-py--navigation-facts (target)
  "Return source navigation facts for Python Mode command TARGET."
  (let ((name (symbol-name target)))
    (list
     :role 'code-construct
     :events '(boundary-entered focus-entered)
     :syntax-role
     (cond
      ((string-match-p "class" name) 'class)
      ((string-match-p "def\\|function" name) 'function)
      ((string-match-p "block\\|clause" name) 'block)
      ((string-match-p "statement\\|assignment" name) 'statement)
      ((string-match-p "expression\\|paren\\|list" name) 'expression)
      ((string-match-p "comment" name) 'comment)
      ((string-match-p "section" name) 'section)
      (t 'construct)))))

;;;   electric editing

(defvar emacsvox-py--advice nil
  "Python Mode targets and their native advice functions.")

(defun emacsvox-py--enclosing-block ()
  "Find the block containing the current line before a Python dedent."
  (let ((line (line-beginning-position)))
    (save-excursion
      (save-match-data
        (save-restriction
          (narrow-to-region (point-min) (line-end-position))
          (ignore-errors
            (when (and (py-beginning-of-block) (< (point) line))
              (let ((header (point)))
                ;; Moving back can find a block that has already ended.
                (when (py-forward-block)
                  (when (< (point) line) (skip-chars-forward " \t\n" line))
                  (when (>= (point) line) header))))))))))

(defun emacsvox-py--electric-deletion (target original arguments)
  "Report the removal by TARGET after calling ORIGINAL with ARGUMENTS."
  (if (not (eq ems--interactive-fn-name target))
      (apply original arguments)
    (let* ((size (buffer-size))
           (region (and (use-region-p) (cons (region-beginning) (region-end))))
           (indent (current-indentation))
           (leading (and (> indent 0) (<= (current-column) indent)))
           (header (and leading (eq target 'py-electric-backspace)
                        (emacsvox-py--enclosing-block))))
      (emacsvox--deletion-around
       target original arguments nil
       (lambda (removed)
         (let* ((selection (and region (= (point) (car region))
                                (= (+ (point) (length removed)) (cdr region))))
                (dedent (and leading (not selection)
                             (< (current-indentation) indent)
                             (string-match-p "\\`[ \t]+\\'" removed)))
                (facts (append (emacsvox-py--edit-facts
                                (if selection 'delete-selection 'delete-character)
                                (if dedent 'indentation 'character))
                               '(:edit-operation deletion)))
                (text
                 (cond
                  (selection "Deleted selection")
                  (dedent (emacsvox--deletion-text
                           removed (format "Indent %d" (current-indentation))))
                  ;; Fixing up whitespace can also delete a reinserted space.
                  ((and (= 1 (- size (buffer-size))) (member removed '("  " "\t ")))
                   (emacsvox--deletion-text (substring removed 0 1)))
                  (t (emacsvox--deletion-text removed)))))
           (if text
               (emacsvox-py--submit-text text facts 'edit)
             (emacsvox-py--submit-actions facts 'edit))
           (when (and dedent header)
             (save-excursion
               (goto-char header)
               (let ((emacsvox-aural-submission-delivery-policy 'ordered)
                     (emacsvox-aural-submission-interruption-policy 'none))
                 (emacsvox-py--present-current-line
                  '(:role code-construct :events (focus-entered) :syntax-role block)
                  'edit '(close-object)))))))))))

(defun emacsvox--advice-py-electric-backspace-around (orig-fun &rest args)
  "Report the deletion and the block around a changed indentation."
  (emacsvox-py--electric-deletion 'py-electric-backspace orig-fun args))

(push '(py-electric-backspace :around
        emacsvox--advice-py-electric-backspace-around)
      emacsvox-py--advice)

(defun emacsvox--advice-py-electric-delete-around (orig-fun &rest args)
  "Report the actual forward deletion."
  (emacsvox-py--electric-deletion 'py-electric-delete orig-fun args))

(push '(py-electric-delete :around
        emacsvox--advice-py-electric-delete-around)
      emacsvox-py--advice)

;;;  interactive programming

(defun emacsvox--advice-py-shell-around (original &rest args)
  "Read the interpreter opened or selected by ORIGINAL with ARGS."
  (if (not (ems-interactive-p 'py-shell))
      (apply original args)
    (let* ((prior (window-buffer))
           (running (process-list))
           (result (apply original args)))
      (when-let* (((buffer-live-p result))
                  (process (get-buffer-process result))
                  ((process-live-p process))
                  ((or (not (memq process running))
                       (and (eq result (window-buffer)) (not (eq prior result))))))
        (with-current-buffer result
          (emacsvox-py--submit-text
           (emacsvox-py--buffer-summary)
           '(:role command-interaction
             :events (focus-entered)
             :command-interaction-kind repl)
           'state-change '(open-object))))
      result)))

(cl-loop
 for target in '(py-clear-queue py-execute-region py-execute-buffer)
 for advice-function = (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(defun ,advice-function (&rest _)
     "Present an interactive Python operation as started."
     (when (ems-interactive-p ',target)
       (emacsvox-py--submit-actions
        (emacsvox-py--operation-facts ',target 'started)
        'state-change))))
 (push (list target :after advice-function) emacsvox-py--advice))

(cl-loop
 for target in '(py-goto-exception py-down-exception py-up-exception)
 for advice-function = (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(defun ,advice-function (&rest _)
     "Speak the exception destination."
     (when (ems-interactive-p ',target)
       (emacsvox-py--present-current-line
        '(:role code-construct
          :events (focus-entered)
          :syntax-role exception)
        'navigation '(large-movement)))))
 (push (list target :after advice-function) emacsvox-py--advice))

(push '(py-shell :around emacsvox--advice-py-shell-around)
      emacsvox-py--advice)

;;;   whitespace management and indentation

(defun emacsvox-py--fill (target original &rest arguments)
  "Cue interactive TARGET if ORIGINAL fills text with ARGUMENTS."
  (if (not (ems-interactive-p target))
      (apply original arguments)
    (let ((tick (buffer-chars-modified-tick)))
      (prog1 (apply original arguments)
        (unless (= tick (buffer-chars-modified-tick))
          (emacsvox-py--submit-actions
           (emacsvox-py--edit-facts 'fill-paragraph 'paragraph) 'edit))))))

(dolist (target '(py-fill-paragraph py-fill-comment py-fill-string))
  (push (list target :around (apply-partially #'emacsvox-py--fill target))
        emacsvox-py--advice))

(defun emacsvox-py--indent-line (original &rest arguments)
  "Read the resulting column if ORIGINAL with ARGUMENTS changes indentation."
  (if (not (or (ems-interactive-p 'py-indent-line)
               (ems-interactive-p 'py-indent-or-complete)))
      (apply original arguments)
    (let ((indent (current-indentation)) (column (current-column)))
      (prog1 (apply original arguments)
        (when (or (/= indent (current-indentation)) (/= column (current-column)))
          (emacsvox-py--submit-text
           (format "Column %d" (current-column))
           (emacsvox-py--edit-facts 'indent-line 'indentation)
           'edit '(fill-object)))))))

(defun emacsvox-py--tab (original &rest arguments)
  "Follow Python Mode's choice of indentation or completion through ORIGINAL.
Pass ARGUMENTS once.  Tab can restore point and return nil after a
successful completion, so use the observed edit to identify the result."
  (cond
   ((not (eq ems--interactive-fn-name 'py-indent-or-complete))
    (apply original arguments))
   ((use-region-p)
    (let ((ems--interactive-fn-name 'py-indent-region))
      (apply original arguments)))
   (t
    (let ((tick (buffer-chars-modified-tick)) result)
      (emacsvox-advice-completion--in-region
       'py-indent-or-complete
       (lambda ()
         (setq result (apply original arguments))
         (or result (/= tick (buffer-chars-modified-tick))))
       nil)
      result))))

(push '(py-indent-line :around emacsvox-py--indent-line) emacsvox-py--advice)
(push '(py-indent-or-complete :around emacsvox-py--tab) emacsvox-py--advice)

(defun emacsvox--advice-py-newline-and-indent-after (&rest _)
  "Present the indentation of a newly inserted line."
  (when (ems-interactive-p 'py-newline-and-indent)
    (emacsvox-py--submit-text
     (propertize
      (format "indent %s" (current-column))
      'personality 'voice-annotate)
     (emacsvox-py--edit-facts 'newline-and-indent 'indentation)
     'edit)))

(push '(py-newline-and-indent :after emacsvox--advice-py-newline-and-indent-after)
      emacsvox-py--advice)

(defun emacsvox-py--region-line-count ()
  "Return the number of selected lines, or zero for an empty selection."
  (if (and (mark t) (/= (mark t) (point)))
      (count-lines (region-beginning) (region-end))
    0))

(defun emacsvox-py--columns (start lines)
  "Return the indentation of LINES starting at START."
  (save-excursion
    (goto-char start)
    (cl-loop repeat lines collect (prog1 (current-indentation) (forward-line 1)))))

(defun emacsvox-py--region-edit (target original &rest arguments)
  "Report the block edit made by TARGET through ORIGINAL with ARGUMENTS.
Python Mode can collapse the selection or rewrite identical indentation.
Compare the original lines to distinguish both directions of a shift."
  (if (not (and (ems-interactive-p target) (mark t)))
      (apply original arguments)
    (let* ((lines (emacsvox-py--region-line-count))
           (start (save-excursion (goto-char (region-beginning)) (pos-bol)))
           (comment (eq target 'py-comment-region))
           (before (if comment (buffer-size) (emacsvox-py--columns start lines))))
      (prog1 (apply original arguments)
        (let* ((after (if comment (buffer-size) (emacsvox-py--columns start lines)))
               (kind
                (cond
                 ((or (zerop lines) (equal before after)) nil)
                 (comment (if (< after before) 'uncomment-region 'comment-region))
                 ((eq target 'py-indent-region) 'indent-region)
                 (t (cl-loop for old in before for new in after
                             unless (= old new)
                             return (if (< new old) 'shift-left 'shift-right))))))
          (when kind
            (emacsvox-py--submit-text
             (format "%s containing %d line%s"
                     (pcase kind
                       ('shift-left "Left shifted block")
                       ('shift-right "Right shifted block")
                       ('indent-region "Indented region")
                       ('comment-region "Commented block")
                       ('uncomment-region "Uncommented block"))
                     lines (if (= lines 1) "" "s"))
             (emacsvox-py--edit-facts kind 'block) 'edit)))))))

(dolist (target '(py-shift-region-left py-shift-region-right
                  py-indent-region py-comment-region))
  (push (list target :around (apply-partially #'emacsvox-py--region-edit target))
        emacsvox-py--advice))

;;;   buffer navigation

(defun emacsvox-py--navigate (target original &rest arguments)
  "Report movement by interactive TARGET through ORIGINAL with ARGUMENTS."
  (if (not (ems-interactive-p target))
      (apply original arguments)
    (let ((start (point)) (tick (buffer-chars-modified-tick)))
      (prog1 (apply original arguments)
        (cond
         ((= (point) start))
         ((and (eq target 'py-match-paren)
               (/= tick (buffer-chars-modified-tick))
               (= (point) (1+ start)) (eq (char-before) ?%))
          (let ((last-command-event ?%)) (emacsvox-post-self-insert-hook)))
         ((memq target '(py-forward-into-nomenclature py-backward-into-nomenclature))
          ;; Forward motion ends immediately after the word component.
          (emacsvox-py--submit-text
           (emacsvox-aural-source-substring (min start (point)) (max start (point)))
           '(:role code-construct :events (focus-entered) :syntax-role identifier)
           'navigation))
         (t (emacsvox-py--present-current-line
             (emacsvox-py--navigation-facts target) 'navigation)))))))

(cl-loop
 for target in
 '(
   py-forward-into-nomenclature py-backward-into-nomenclature
   py-forward-assignment py-forward-assignment-bol
   py-forward-indent py-forward-indent-bol py-forward-region
   py-backward-assignment py-backward-assignment-bol
   py-backward-block-current-column py-backward-indent py-backward-indent-bol
   py-backward-region py-beginning-of-assignment py-beginning-of-block-or-clause-bol
   py-beginning-of-def py-beginning-of-def-bol py-beginning-of-def-or-class-bol
   py-end-of-block-bol py-end-of-block-or-clause-bol py-end-of-class-bol
   py-end-of-clause-bol py-end-of-def py-end-of-def-bol py-end-of-def-or-class-bol
   py-up-block py-up-block-bol py-up-block-or-clause py-up-block-or-clause-bol
   py-up-class py-up-class-bol py-up-clause py-up-clause-bol
   py-up-def py-up-def-bol py-up-def-or-class py-up-def-or-class-bol
   py-up-minor-block py-up-minor-block-bol py-up-statement
   py-goto-block-or-clause-up py-goto-clause-up
   py-previous-class py-previous-clause py-previous-def-or-class
   py-forward-block
   py-forward-block-bol
   py-forward-block-or-clause
   py-forward-block-or-clause-bol
   py-forward-buffer
   py-forward-class
   py-forward-class-bol
   py-forward-clause
   py-forward-clause-bol
   py-forward-comment
   py-forward-decorator
   py-forward-def-bol
   py-forward-def-or-class-bol
   py-forward-elif-block
   py-forward-elif-block-bol
   py-forward-else-block
   py-forward-else-block-bol
   py-forward-except-block
   py-forward-except-block-bol
   py-forward-expression
   py-forward-for-block
   py-forward-for-block-bol
   py-forward-function
   py-forward-if-block
   py-forward-if-block-bol
   py-forward-line
   py-forward-minor-block
   py-forward-minor-block-bol
   py-forward-paragraph
   py-forward-partial-expression
   py-forward-section
   py-forward-statement-bol
   py-forward-statements
   py-forward-top-level
   py-forward-top-level-bol
   py-forward-try-block
   py-forward-try-block-bol
   py-backward-block py-backward-block-bol
   py-backward-block-or-clause py-backward-block-or-clause-bol
   py-backward-class py-backward-class-bol
   py-backward-clause py-backward-clause-bol
   py-backward-comment py-backward-decorator py-backward-decorator-bol
   py-backward-def-bol py-backward-def-or-class-bol
   py-backward-elif-block py-backward-elif-block-bol
   py-backward-else-block py-backward-else-block-bol
   py-backward-except-block py-backward-except-block-bol
   py-backward-expression py-backward-for-block py-backward-for-block-bol
   py-backward-function py-backward-if-block py-backward-if-block-bol
   py-backward-line py-backward-minor-block py-backward-minor-block-bol
   py-backward-paragraph py-backward-partial-expression py-backward-same-level
   py-backward-section py-backward-statement-bol py-backward-statements
   py-backward-top-level py-backward-top-level-p
   py-backward-try-block py-backward-try-block-bol
   py-match-paren
   py-beginning py-beginning-of-block-bol
   py-beginning-of-block-current-column
   py-beginning-of-block-or-clause py-beginning-of-class
   py-beginning-of-class-bol
   py-beginning-of-clause-bol py-beginning-of-comment
   py-beginning-of-declarations
   py-beginning-of-decorator py-beginning-of-decorator-bol
   py-beginning-of-expression py-beginning-of-line
   py-beginning-of-list-pps
   py-beginning-of-minor-block
   py-beginning-of-partial-expression
   py-beginning-of-section py-beginning-of-statement-bol
   py-beginning-of-top-level
   py-forward-declarations py-backward-declarations
   py-down py-up
   py-down-block py-down-block-bol
   py-down-block-or-clause py-down-block-or-clause-bol
   py-down-class py-down-class-bol
   py-down-clause py-down-clause-bol
   py-down-def py-down-def-bol
   py-down-def-or-class py-down-def-or-class-bol
   py-down-minor-block py-down-minor-block-bol
   py-down-section py-down-section-bol
   py-down-statement py-down-top-level
   py-backward-statement py-forward-statement
   py-goto-block-up  py-go-to-beginning-of-comment
   py-end py-end-of-block-or-clause
   py-end-of-class py-end-of-comment
   py-end-of-decorator py-end-of-expression
   py-end-of-line py-end-of-list-position
   py-end-of-partial-expression py-end-of-section
   py-end-of-statement-bol py-end-of-string
   py-end-of-top-level
   py-beginning-of-statement py-end-of-statement
   py-beginning-of-block py-end-of-block
   py-beginning-of-clause py-end-of-clause
   py-next-statement py-previous-statement
   py-backward-def py-forward-def
   py-backward-def-or-class py-forward-def-or-class
   py-beginning-of-def-or-class py-end-of-def-or-class)
 do (push (list target :around (apply-partially #'emacsvox-py--navigate target))
          emacsvox-py--advice))

(cl-loop
 for target in
 '(
   py-mark-assignment py-mark-block py-mark-block-or-clause py-mark-class
   py-mark-elif-block py-mark-else-block py-mark-for-block py-mark-indent
   py-mark-class-bol py-mark-clause py-mark-clause-bol py-mark-comment
   py-mark-comment-bol py-mark-def py-mark-def-bol
   py-mark-def-or-class py-mark-def-or-class-bol py-mark-except-block
   py-mark-except-block-bol py-mark-expression py-mark-expression-bol
   py-mark-if-block py-mark-if-block-bol py-mark-line py-mark-line-bol
   py-mark-minor-block py-mark-minor-block-bol py-mark-paragraph
   py-mark-paragraph-bol py-mark-partial-expression
   py-mark-partial-expression-bol py-mark-section py-mark-statement
   py-mark-statement-bol py-mark-top-level py-mark-top-level-bol
   py-mark-try-block py-mark-try-block-bol)
 for advice-function = (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(defun ,advice-function (&rest _)
     "Speak number of lines marked"
     (when-let* (((ems-interactive-p ',target))
                 (lines (emacsvox-py--region-line-count))
                 ((> lines 0)))
       (emacsvox-py--submit-message
        (format "Marked block containing %d line%s"
                lines (if (= lines 1) "" "s"))
        '(:role code-construct
          :events (code-selection-created)
          :syntax-role construct)
        'state-change))))
 (push (list target :after advice-function) emacsvox-py--advice))

(cl-loop
 for target in
 '(
   py-narrow-to-block py-narrow-to-block-or-clause py-narrow-to-class
   py-narrow-to-clause         py-narrow-to-def
   py-narrow-to-def-or-class
   py-narrow-to-statement
   )
 for advice-function = (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(defun ,advice-function (&rest _)
     "Present the narrowed Python Mode region."
     (when (ems-interactive-p ',target)
       (emacsvox-py--submit-message
        (format
         "Narrowed %s lines"
         (count-lines (point-min) (point-max)))
        (emacsvox-py--operation-facts ',target 'completed)
        'state-change))))
 (push (list target :after advice-function) emacsvox-py--advice))

;;;  the process buffer

(defun emacsvox--advice-py-process-filter-around
    (orig-fun process output)
  "Submit newly inserted visible Python process output for autospeech."
  (let* ((buffer
          (and
           emacsvox-comint-autospeak
           (processp process)
           (process-buffer process)))
         (prior
          (and
           (buffer-live-p buffer)
           (with-current-buffer buffer (point-max))))
         (tts-stop-immediately nil)
         (result (funcall orig-fun process output)))
    (when
        (and
         emacsvox-comint-autospeak
         (buffer-live-p buffer)
         (window-live-p (get-buffer-window buffer)))
      (with-current-buffer buffer
        (let ((end (point-max)))
          (when (and prior (< prior end))
            (emacsvox-py--submit-text
             (emacsvox-aural-source-substring prior end)
             '(:role command-output
               :events (command-output-received)
               :command-interaction-kind repl)
             'continuous)))))
    result))

(push '(py-process-filter :around emacsvox--advice-py-process-filter-around)
      emacsvox-py--advice)

;;;  Voice Mappings:
(voice-setup-add-map
 '(
   (py-number-face voice-lighten)
   (py-XXX-tag-face voice-animate)
   (py-pseudo-keyword-face voice-animate-medium)
   (py-variable-name-face  voice-animate)
   (py-decorators-face voice-lighten)
   (py-builtins-face voice-smoothen)
   (py-class-name-face voice-bolden-extra)
   (py-exception-name-face voice-brighten)
   (py-def-class-face voice-lighten)
   (py-import-from-face voice-animate)
   (py-object-reference-face voice-bolden-and-animate)
   (py-try-if-face voice-lighten)
   ))

;;;  pydoc advice:

(defun emacsvox--advice-py-pydoc-after (name)
  "Follow the displayed Pydoc window for NAME when using Python Mode alone."
  (when-let* (((ems-interactive-p 'pydoc))
              (window (get-buffer-window
                       (if (derived-mode-p 'pydoc-mode) (current-buffer) "*pydoc*"))))
    (with-selected-window window
      (when (derived-mode-p 'pydoc-mode)
        (emacsvox--protect-symbol-copies name (point-min) (point-max))
        (emacsvox-py--submit-text
         (emacsvox-aural-source-substring (point-min) (point-max))
         '(:role code-construct :events (focus-entered) :syntax-role documentation)
         'navigation '(open-object))))))

(defun emacsvox-py--help-name ()
  "Return the selection or dotted symbol being looked up, with speech marks."
  (when-let* ((bounds (if (use-region-p)
                          (cons (region-beginning) (region-end))
                        (with-syntax-table py-dotted-expression-syntax-table
                          (bounds-of-thing-at-point 'symbol)))))
    (emacsvox--protect-choice-text
     (buffer-substring-no-properties (car bounds) (cdr bounds))
     (car bounds) (cdr bounds))))

(defun emacsvox-py--help-reply (text name prior)
  "Return new Help TEXT with marks on NAME after the PRIOR output position."
  ;; The first request can include the interpreter's startup banner.
  (when (and (string-prefix-p "Python " text)
             (string-match "^\\(?:Help on \\|No Python documentation found\\)" text))
    (setq text (substring text (match-beginning 0))))
  (or (when-let* ((output (and py-output-buffer (get-buffer py-output-buffer))))
        (with-current-buffer output
          (save-excursion
            (goto-char (point-max))
            (let ((case-fold-search nil)
                  (start (if (eq output (car prior)) (cdr prior) (point-min))))
              (when (and (<= (point-min) start (point-max))
                         (search-backward text start t))
                (let ((end (+ (point) (length text))))
                  (emacsvox--protect-symbol-copies name (point) end)
                  (emacsvox-aural-source-substring (point) end)))))))
      ;; Process filters may already have removed prompts from the reply.
      (with-temp-buffer
        (insert text)
        (emacsvox--protect-symbol-copies name (point-min) (point-max))
        (buffer-string))))

(defun emacsvox--advice-py-help-at-point-around (original &rest args)
  "Read only a fresh Help reply from ORIGINAL with ARGS."
  (if (not (or (ems-interactive-p 'py-help-at-point)
               (ems-interactive-p 'py-describe-symbol)))
      (apply original args)
    (let ((name (emacsvox-py--help-name))
          (prior (when-let* ((output (and py-output-buffer (get-buffer py-output-buffer))))
                   (cons output (with-current-buffer output (point-max)))))
          (previous py-result))
      (prog1 (apply original args)
        (when (and (stringp py-result) (not (eq previous py-result))
                   (not (string-blank-p py-result)))
          (emacsvox-py--submit-text
           (save-match-data (emacsvox-py--help-reply py-result name prior))
           '(:role code-construct :events (focus-entered) :syntax-role documentation)
           'navigation '(help)))))))

(push '(pydoc :after emacsvox--advice-py-pydoc-after)
      emacsvox-py--advice)
(push '(py-help-at-point :around emacsvox--advice-py-help-at-point-around)
      emacsvox-py--advice)

(defun emacsvox-py--install-advice ()
  "Install advice for functions present in Python Mode and Pydoc."
  (dolist (entry emacsvox-py--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target where function '((name . emacsvox-py)))))))

(emacsvox-py--install-advice)
(dolist (feature '(python-mode pydoc))
  (eval-after-load feature #'emacsvox-py--install-advice))

(provide 'emacsvox-py)

;;; emacsvox-py.el ends here

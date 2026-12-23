;;; emacsvox-bibtex.el --- Speech enable bibtex -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1995 by T. V. Raman
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: emacsvox, audio interface to emacs, bibtex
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
;; Speech extensions for bibtex mode.
;;; Code:

;;; Dependencies and declarations:

(require 'emacsvox-preamble)
(require 'emacsvox-input-protection)
(require 'emacsvox-advice-editing)

(require 'bibtex)

(defmacro emacsvox-bibtex--define-after-advice (target &rest body)
  "Define direct after advice for interactive BibTeX TARGET using BODY."
  (declare (indent 1))
  (let ((function
         (intern (format "emacsvox--advice-%s-after" target))))
    `(progn
       (defun ,function (&rest _)
         ,(format "Provide spoken feedback after `%s'." target)
         (when (ems-interactive-p ',target)
           ,@body))
       (advice-add
        ',target :after #',function '((name . emacsvox))))))

;;;  Advice navigation commands

(defvar emacsvox-last-message)
(defvar emacsvox--message-presenter)

(defun emacsvox-bibtex--line (cue occasion facts &optional hint)
  "Read the line and any field HINT with CUE, OCCASION and FACTS."
  (require 'emacsvox-aural-provider-workflows)
  (let ((emacsvox-aural-submission-module 'bibtex)
        (emacsvox-aural-submission-occasion occasion)
        (emacsvox-aural-submission-facts facts)
        (field (when (eq (plist-get facts :role) 'field)
                 (save-match-data (bibtex-find-text-internal t nil t)))))
    (emacsvox-speak--present-physical-line
     nil (when cue (list (emacsvox-aural-compatibility-icon cue)))
     (if field (list 'bibtex 'field (nth 1 field) (nth 2 field))
       (list 'bibtex (pos-bol) (pos-eol)))
     hint)))

(defun emacsvox-bibtex--with-hint (original args command finish)
  "Pass the hint from COMMAND during ORIGINAL with ARGS to FINISH.
Capture only hints which passed the normal message filters.
Leave the displayed text, the log and unrelated messages alone."
  (let ((help (symbol-function command)) hint)
    (cl-letf (((symbol-function command)
               (lambda (&rest values)
                 (cl-letf (((symbol-function 'emacsvox--announce-message)
                            (lambda (text &optional _echo)
                              (setq hint text
                                    emacsvox-last-message
                                    (emacsvox-aural--replay-copy text)))))
                   (apply help values)))))
      (prog1 (apply #'funcall-interactively original args)
        (funcall finish hint)))))

(defconst emacsvox-bibtex--moves
  '(bibtex-next-field bibtex-find-text
    bibtex-beginning-of-entry bibtex-end-of-entry))

(defun emacsvox-bibtex--move (original &rest args)
  "Announce the destination of ORIGINAL with ARGS once."
  (let ((command ems--interactive-fn-name))
    (if (not (and (memq command emacsvox-bibtex--moves)
                  (ems-interactive-p command)))
        (apply original args)
      (let* ((start (point))
             (field (memq command '(bibtex-next-field bibtex-find-text)))
             (outer (bound-and-true-p emacsvox--message-presenter))
             missed
             (emacsvox--message-presenter
              (lambda (arguments text)
                (when (and (eq command 'bibtex-end-of-entry)
                           (equal arguments '("Not on a known BibTeX entry.")))
                  (setq missed t)
                  (when (and emacsvox-speak-messages (not inhibit-message))
                    (setq emacsvox-last-message nil)))
                (and outer (funcall outer arguments text)))))
        (emacsvox-bibtex--with-hint
         original args 'bibtex-print-help-message
         (lambda (hint)
           (unless missed
             (let ((moved (/= start (point))))
               (emacsvox-bibtex--line
                (when moved
                  (if (eq command 'bibtex-find-text) 'button 'large-movement))
                (if moved 'navigation 'inspection)
                (append (when field '(:role field :field-kind bibtex))
                        (when moved '(:events (boundary-entered))))
                hint)))))))))

(dolist (command emacsvox-bibtex--moves)
  (advice-add command :around #'emacsvox-bibtex--move))

;;;  Field and entry history

(defun emacsvox-bibtex--marked-text (text start end)
  "Keep deliberate speech marks when TEXT copies START through END.
BibTeX removes all properties.  Leave ordinary folds, buttons and
fontification to the document that receives the copy."
  (when (equal text (buffer-substring-no-properties start end))
    (let ((mask (emacsvox-aural--source-masks start end))
          (source (buffer-substring start end)))
      (when (or (text-property-not-all 0 (length mask)
                                       'emacsvox-aural--masked-password nil mask)
                (text-property-not-all 0 (length source) 'personality nil source))
        (with-temp-buffer
          (insert text)
          (emacsvox--restore-inserted-masks (point-min) mask)
          (emacsvox--restore-inserted-voices (point-min) (point-max) source)
          (setq text (buffer-string))))))
  text)

(defun emacsvox-bibtex--copy-field (original &rest args)
  "Use ORIGINAL's own field bounds, including on repeated field transfers."
  (let ((source (current-buffer))
        (get-name (symbol-function 'bibtex-name-in-field))
        (get-text (symbol-function 'bibtex-text-in-field-bounds)))
    (cl-letf (((symbol-function 'bibtex-name-in-field)
               (lambda (bounds &optional strip)
                 (let ((name (funcall get-name bounds strip)))
                   (if (or strip (not (eq source (current-buffer)))) name
                     (emacsvox-bibtex--marked-text
                      name (bibtex-start-of-name-in-field bounds)
                      (bibtex-end-of-name-in-field bounds))))))
              ((symbol-function 'bibtex-text-in-field-bounds)
               (lambda (bounds &optional expand)
                 (let ((text (funcall get-text bounds expand)))
                   (if (or expand (not (eq source (current-buffer)))) text
                     (emacsvox-bibtex--marked-text
                      text (bibtex-start-of-text-in-field bounds)
                      (bibtex-end-of-text-in-field bounds)))))))
      (apply original args))))

(advice-add 'bibtex-kill-field :around #'emacsvox-bibtex--copy-field)
(advice-add 'bibtex-pop :around #'emacsvox-bibtex--copy-field)

(defun emacsvox-bibtex--copy-entry (original &optional copy-only)
  "Keep speech marks in the entry ORIGINAL puts on the BibTeX ring."
  ;; Include trailing space and comments up to the next entry, as
  ;; BibTeX does.  A read-only error can follow an actual ring update
  ;; before any change hooks have run.
  (let ((ring bibtex-entry-kill-ring)
        (entry
         (save-match-data
           (save-excursion
             (let* ((case-fold-search t)
                    (beg (bibtex-beginning-of-entry)))
               (bibtex-end-of-entry)
               (when (re-search-forward bibtex-any-entry-maybe-empty-head nil 'move)
                 (goto-char (match-beginning 0)))
               (emacsvox-bibtex--marked-text
                (buffer-substring-no-properties beg (point)) beg (point)))))))
    (unwind-protect
        (funcall original copy-only)
      (when (and (not (eq ring bibtex-entry-kill-ring))
                 (equal entry (car bibtex-entry-kill-ring)))
        (setcar bibtex-entry-kill-ring entry)))))

(advice-add 'bibtex-kill-entry :around #'emacsvox-bibtex--copy-entry)

(defun emacsvox-bibtex--history (&optional copy-only &rest _)
  "Name the new history item after a cut or COPY-ONLY operation.
Both dedicated copy commands call the corresponding kill command."
  (let ((command ems--interactive-fn-name))
    (when (and (or (memq command '(bibtex-kill-field bibtex-copy-field-as-kill))
                   (and (memq command '(bibtex-kill-entry bibtex-copy-entry-as-kill))
                        ;; An empty buffer gives BibTeX an empty ring item.
                        (not (string-empty-p (car bibtex-entry-kill-ring)))))
               (ems-interactive-p command))
      (let* ((field (memq command '(bibtex-kill-field bibtex-copy-field-as-kill)))
             (name (if field (caar bibtex-field-kill-ring)
                     (save-match-data
                       (let ((entry (car bibtex-entry-kill-ring))
                             (case-fold-search t))
                         (when (string-match bibtex-any-entry-maybe-empty-head entry)
                           (match-string bibtex-key-in-head entry))))))
             (label (concat (if copy-only "Copied " "Cut ")
                            (if field "field" "entry")
                            (when (and name (not (string-empty-p name)))
                              (concat " " name)))))
        (emacsvox-aural-submit
         label :module 'bibtex :occasion (if copy-only 'state-change 'edit)
         :facts (append (unless copy-only '(:edit-operation deletion))
                        (emacsvox--kill-ring-facts (if copy-only 'copy 'cut)))
         :compatibility-actions
         (list (emacsvox-aural-compatibility-icon
                (if copy-only 'mark-object 'delete-object)))
         :delivery-policy 'replaceable :replacement-key 'speaker
         :interruption-policy 'lane)))))

(advice-add 'bibtex-kill-field :after #'emacsvox-bibtex--history)
(advice-add 'bibtex-kill-entry :after #'emacsvox-bibtex--history)

(declare-function emacsvox--present-yank "emacsvox-advice")
(declare-function emacsvox--yank-text "emacsvox-advice")

(emacsvox-bibtex--define-after-advice bibtex-yank
  (emacsvox--present-yank nil 'bibtex))

(emacsvox-bibtex--define-after-advice bibtex-yank-pop
  (emacsvox--present-yank nil 'bibtex))

(defun emacsvox-bibtex--fill-field (original &rest args)
  "Read the field filled by ORIGINAL with ARGS and any source hint."
  (let ((command ems--interactive-fn-name))
    (if (not (and (memq command '(bibtex-pop-previous bibtex-pop-next))
                  (ems-interactive-p command)))
        (apply original args)
      (emacsvox-bibtex--with-hint
       original args 'bibtex-flash-head
       (lambda (hint)
         (let* ((bounds (save-match-data (bibtex-enclosing-field t)))
                (text (emacsvox--yank-text (bibtex-start-of-name-in-field bounds)
                                           (bibtex-end-of-text-in-field bounds))))
           (require 'emacsvox-aural-provider-workflows)
           (emacsvox-aural-submit
            (if hint (concat text ". " hint) text)
            :module 'bibtex :occasion 'state-change
            :facts '(:role field :field-kind bibtex :events (object-changed))
            :compatibility-actions (list (emacsvox-aural-compatibility-icon 'yank-object))
            :delivery-policy 'replaceable :replacement-key 'speaker
            :interruption-policy 'lane)))))))

(advice-add 'bibtex-pop-previous :around #'emacsvox-bibtex--fill-field)
(advice-add 'bibtex-pop-next :around #'emacsvox-bibtex--fill-field)

(defun emacsvox-bibtex--summary-value (value start end)
  "Keep speech marks on the pieces of VALUE copied from START to END.
BibTeX can concatenate quoted strings, braced strings and constants.
Only supply properties if the result matches BibTeX's text."
  (let ((raw (emacsvox-bibtex--marked-text
              (buffer-substring-no-properties start end) start end)))
    (cond
     ((equal raw value) raw)
     ((not (object-intervals raw)) value)
     (t
      (save-excursion
        (save-match-data
          (goto-char start)
          (let (parts)
            (catch 'unmatched
              (while (< (point) end)
                (if-let* ((span (bibtex-parse-field-string)))
                    (progn
                      (push (substring raw (- (1+ (car span)) start)
                                       (- (1- (cdr span)) start))
                            parts)
                      (goto-char (cdr span)))
                  (unless (looking-at bibtex-field-const)
                    (throw 'unmatched value))
                  (let ((word (substring raw (- (point) start) (- (match-end 0) start))))
                    (goto-char (match-end 0))
                    (push (or (and bibtex-expand-strings
                                   (cdr (assoc-string word (bibtex-strings) t)))
                              word)
                          parts)))
                (re-search-forward "\\=[ \t\n]*#[ \t\n]*" end t))
              (let ((joined (apply #'concat (nreverse parts))))
                (if (equal joined value) joined value))))))))))

(defun emacsvox-bibtex--summary-around (original &rest args)
  "Retain speech marks through ORIGINAL's summary and address formatting."
  (let ((source (current-buffer))
        (read-text (symbol-function 'bibtex-text-in-field-bounds))
        (read-year (symbol-function 'bibtex-autokey-get-year))
        (read-field (symbol-function 'bibtex-autokey-get-field)))
    (cl-letf (((symbol-function 'bibtex-text-in-field-bounds)
               (lambda (bounds &optional expand)
                 (let ((text (funcall read-text bounds expand)))
                   (if (not (and expand (eq source (current-buffer)))) text
                     (emacsvox-bibtex--summary-value
                      text (bibtex-start-of-text-in-field bounds)
                      (bibtex-end-of-text-in-field bounds))))))
              ;; ISO date conversion builds a fresh number string.  Keep
              ;; the digits only when the date field contains that year.
              ((symbol-function 'bibtex-autokey-get-year)
               (lambda ()
                 (let (date)
                   (cl-letf (((symbol-function 'bibtex-autokey-get-field)
                              (lambda (&rest arguments)
                                (setq date (apply read-field arguments)))))
                     (let* ((year (funcall read-year))
                            (start (and date (string-search year date))))
                       (if start (substring date start (+ start (length year)))
                         year)))))))
      ;; Only interactive browsing displays the URL or reports its absence.
      (if (ems-interactive-p 'bibtex-url)
          (apply #'funcall-interactively original args)
        (apply original args)))))

(defun emacsvox-bibtex--copy-summary (original &optional prefix)
  "Cover custom formatters too when ORIGINAL copies a summary with PREFIX.
The built-in formatter and the URL command handle their own source fields."
  (if (or prefix (eq bibtex-summary-function #'bibtex-summary))
      (funcall original prefix)
    (emacsvox-bibtex--summary-around original prefix)))

(advice-add 'bibtex-copy-summary-as-kill :around #'emacsvox-bibtex--copy-summary)
(advice-add 'bibtex-summary :around #'emacsvox-bibtex--summary-around)
(advice-add 'bibtex-url :around #'emacsvox-bibtex--summary-around)

(defun emacsvox-bibtex--flash-head (original prompt)
  "Keep speech marks if ORIGINAL prints the source entry after PROMPT.
BibTeX moves to the start of the entry type, then either pauses there
or prints the text through the key.  Only annotate that exact copy."
  (let ((notify (symbol-function 'message))
        (source (current-buffer)))
    (cl-letf (((symbol-function 'message)
               (lambda (control &rest args)
                 (let ((text (cadr args)))
                   (if (and (eq source (current-buffer))
                            (equal control "%s%s") (equal prompt (car args))
                            (stringp text) (<= (+ (point) (length text)) (point-max)))
                       (funcall notify control prompt
                                (emacsvox-bibtex--marked-text
                                 text (point) (+ (point) (length text))))
                     (apply notify control args))))))
      (funcall original prompt))))

(advice-add 'bibtex-flash-head :around #'emacsvox-bibtex--flash-head)

;;;  Advice record editing commands

(emacsvox-bibtex--define-after-advice bibtex-remove-OPT-or-ALT
  (emacsvox-icon 'button)
  (emacsvox-speak-line))

(emacsvox-bibtex--define-after-advice bibtex-empty-field
  (emacsvox-icon 'delete-object)
  (emacsvox-speak-line))

(emacsvox-bibtex--define-after-advice bibtex-clean-entry
  (emacsvox-icon 'task-done)
  (message "Cleaned up entry"))

;;;  Advice record creation

(dolist
    (target
     '(bibtex-Unpublished
       bibtex-String
       bibtex-TechReport
       bibtex-Preamble
       bibtex-Proceedings
       bibtex-PhdThesis
       bibtex-Misc
       bibtex-MastersThesis
       bibtex-Manual
       bibtex-InProceedings
       bibtex-InCollection
       bibtex-InBook
       bibtex-Book
       bibtex-Article))
  (eval
   `(emacsvox-bibtex--define-after-advice ,target
      (emacsvox-icon 'open-object)
      (emacsvox-speak-line))))

(provide  'emacsvox-bibtex)

;;; emacsvox-bibtex.el ends here

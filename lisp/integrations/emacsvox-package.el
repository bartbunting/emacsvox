;;; emacsvox-package.el --- Speech-enable PACKAGE  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop package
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
;; PACKAGE == package.el
;; Manage Emacs packages.
;; This module speech-enables package.el with a few convenience commands.

;;   Required modules:
;;; Code:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-advice-completion)
(require 'calendar)
(require 'package)

;;;  Map Faces:

(voice-setup-add-map
 '(
   (package-help-section-name voice-lighten)
   (package-name voice-bolden)
   (package-description voice-lighten)
   (package-status-built-in voice-monotone-medium)
   (package-status-external voice-animate)
   (package-status-available voice-annotate)
   (package-status-new voice-brighten)
   (package-status-held voice-monotone-extra)
   (package-status-disabled voice-smoothen)
   (package-status-installed voice-lighten-extra)
   (package-status-dependency voice-monotone-medium)
   (package-status-unsigned voice-animate-extra)
   (package-status-incompat voice-animate-extra)
   (package-status-avail-obso voice-monotone-extra)
   ))

;;;  Additional Commands

(defvar emacsvox-last-message)
(defvar ems--message-filter)
(declare-function emacsvox-log-notification "emacsvox-speak-messages" (text))
(declare-function emacsvox-speak--echo-result "emacsvox-speak-status"
                  (module text facts occasion &optional icon))

(defun emacsvox-package--report (text facts occasion &optional icon)
  "Announce TEXT with FACTS for OCCASION and optional ICON.
Respect the message filter and repeat deliberate requests."
  (cl-flet ((report () (emacsvox-speak--echo-result 'package text facts occasion icon)))
    (if (equal (string-trim text) (bound-and-true-p emacsvox-last-message))
        (let ((emacsvox-last-message nil)) (report))
      (report))))

(defun emacsvox-package--field (column &optional copy)
  "Read COLUMN from the printed package row, or prepare a separate COPY.
Only the row itself uses the menu's folds and temporary highlights."
  (let* ((cell (aref (tabulated-list-get-entry) column))
         (value (if (consp cell) (car cell) cell))
         (heading (car (aref tabulated-list-format column)))
         (limit (pos-eol))
         (beg (text-property-any (pos-bol) limit 'tabulated-list-column-name heading)))
    (if (not (and beg (<= (+ beg (length value)) limit)
                  (equal value (buffer-substring-no-properties beg (+ beg (length value))))))
        (copy-sequence value)
      (let ((end (+ beg (length value))))
        (if copy
            (emacsvox--protect-choice-text (substring-no-properties value) beg end)
          (let ((text (emacsvox-aural-source-substring beg end)))
            ;; The button and row metadata hold plain copies of other cells.
            (remove-list-of-text-properties
             0 (length text) '(display help-echo button action category package-desc
                               auditory-icon emacsvox-aural--button-start
                               tabulated-list-entry tabulated-list-id) text)
            text))))))

(defun emacsvox-package--name ()
  "Read the name on this row with its usual emphasis and any mutes."
  (let ((name (emacsvox-package--field 0)))
    (emacsvox-speak--highlight-text name 0 (length name) 'voice-bolden-medium)
    name))

(defun emacsvox-package--summary (occasion)
  "Report the current package name, status cue and description for OCCASION."
  (let* ((entry (tabulated-list-get-entry))
         (name (emacsvox-package--name))
         ;; Prepare the summary before assigning it to this row.
         (text (propertize
                (emacsvox-aural--replay-copy (concat name ": " (emacsvox-package--field 4)) t)
                emacsvox-aural-object-property (list 'package (line-beginning-position))))
         (facts (append '(:role field :field-kind summary)
                        (when (eq occasion 'navigation) '(:events (focus-entered)))
                        (when (memq (char-after (line-beginning-position)) '(?D ?I))
                          '(:states (marked)))))
         (icon (pcase (aref entry 2)
                 ("installed" 'select-object)
                 ("built-in" 'mark-object)
                 ("dependency" 'close-object)
                 ("obsolete" 'deselect-object)
                 ("incompat" 'alert-user)
                 (_ 'item))))
    (emacsvox-package--report text facts occasion icon)))

(defun emacsvox-package--visit (count)
  "Move COUNT rows, or review the current package when COUNT is zero."
  (let ((origin (point))
        (occasion (if (zerop count) 'inspection 'navigation)))
    (if (and (or (zerop count) (zerop (forward-line count)))
             (tabulated-list-get-entry))
        (emacsvox-package--summary occasion)
      ;; A menu can start with column labels and end with a blank row.
      (let ((first (or (< count 0) (and (zerop count) (not (eobp))))))
        (goto-char (if first (point-min) (point-max)))
        (while (and (not (tabulated-list-get-entry))
                    (zerop (forward-line (if first 1 -1)))))
        (if (tabulated-list-get-entry)
            (emacsvox-package--report
             (if first "First package" "Last package")
             '(:events (operation-failed)) occasion)
          (goto-char origin)
          (emacsvox-package--report
           "No packages"
           '(:role field :field-kind summary :states (empty) :events (operation-failed))
           occasion))))))

(defun emacsvox-package-summarize-line ()
  "Read the name and description of the current package."
  (interactive)
  (emacsvox-package--visit 0))

(defun emacsvox-package-next-line ()
  "Move to the next package and read its summary.
A prefix gives the number of rows to move.  Zero reviews the current row."
  (interactive)
  (emacsvox-package--visit (if (ems-interactive-p 'emacsvox-package-next-line)
                                (prefix-numeric-value current-prefix-arg)
                              1)))

(defun emacsvox-package-previous-line ()
  "Move to the previous package and read its summary.
A prefix gives the number of rows to move.  Zero reviews the current row."
  (interactive)
  (emacsvox-package--visit (if (ems-interactive-p 'emacsvox-package-previous-line)
                                (- (prefix-numeric-value current-prefix-arg))
                              -1)))

(defun emacsvox-package-mode-hook ()
  "Emacsvox setup hook for package-mode."
  (setq-local emacsvox-aural-module 'package)
  (define-key package-menu-mode-map " " 'emacsvox-package-summarize-line)
  (define-key package-menu-mode-map "n" 'emacsvox-package-next-line)
  (define-key package-menu-mode-map "p" 'emacsvox-package-previous-line)
  (emacsvox-pronounce-add-local-entry
   emacsvox-pronounce-date-yyyymmdd-pattern
   (cons #'re-search-forward 'emacsvox-pronounce-yyyymmdd-date)))

(add-hook 'package-menu-mode-hook 'emacsvox-package-mode-hook)

;;;  Managing packages:

(defun emacsvox-package--protect-help (name fields)
  "Keep speech marks on NAME and the matching FIELDS in Package Help."
  (when-let* ((buffer (get-buffer "*Help*")))
    (with-current-buffer buffer
      (emacsvox--protect-symbol-copies name (point-min) (point-max))
      (save-match-data
        (save-excursion
          (let ((case-fold-search nil))
            (pcase-dolist (`(,label . ,value) fields)
              (goto-char (point-min))
              (when (and (not (string-empty-p value))
                         (re-search-forward (rx bol (* blank) (literal label) ":" (+ blank)
                                                (group (literal value)) eol) nil t))
                (emacsvox--protect-source-copy value (match-beginning 1) (match-end 1))))))))))

(defun emacsvox--advice-package-menu-describe-package-around (original &rest args)
  "Read the description opened by ORIGINAL with ARGS, keeping this row's marks."
  (if (not (ems-interactive-p 'package-menu-describe-package)) (apply original args)
    (let* ((name (and (tabulated-list-get-entry) (emacsvox-package--field 0 t)))
           (fields (when name
                     (list (cons "Version" (emacsvox-package--field 1 t))
                           (cons "Archive" (emacsvox-package--field 3 t))
                           (cons "Summary" (emacsvox-package--field 4 t))))))
      (prog1 (apply original args)
        (when name (emacsvox-package--protect-help name fields))
        (emacsvox-speak-help)))))

(advice-add 'package-menu-describe-package :around
            #'emacsvox--advice-package-menu-describe-package-around)

(declare-function emacsvox-speak--present-physical-line "emacsvox-speak")

(defvar-local emacsvox-package--opening-window nil
  "Window waiting for its first package list after an interactive opening.")

(defun emacsvox-package--read-opening (actions &optional loading)
  "Read the first available package with ACTIONS or wait if still LOADING."
  ;; A header printed inside the buffer can precede the first package.
  (unless (tabulated-list-get-entry)
    (when-let* ((row (text-property-not-all
                      (point-min) (point-max) 'tabulated-list-entry nil)))
      (goto-char row)))
  (cond
   ((tabulated-list-get-entry)
    (let ((emacsvox-aural-submission-facts
           '(:role field :field-kind summary :events (focus-entered))))
      (emacsvox-speak--present-physical-line
       nil actions (list 'package (line-beginning-position)))))
   (loading
    (setq emacsvox-package--opening-window (selected-window))
    (emacsvox-aural-submit-actions
     :module 'package :occasion 'navigation :facts '(:events (focus-entered))
     :compatibility-actions actions))
   (t
    (emacsvox-aural-submit
     "No packages" :module 'package :occasion 'navigation
     :facts '(:role field :field-kind summary :states (empty))
     :compatibility-actions actions))))

(defun emacsvox--advice-package-show-package-list-after (&rest _)
  "Read the list requested interactively, including an empty filter."
  (when (and (ems-interactive-p 'package-show-package-list)
             (derived-mode-p 'package-menu-mode))
    (emacsvox-package--read-opening
     (list (emacsvox-aural-compatibility-icon 'open-object)))))

(advice-add 'package-show-package-list :after
            #'emacsvox--advice-package-show-package-list-after)

(defun emacsvox--advice-list-packages-after (&optional no-fetch)
  "Announce the menu, waiting only for a refresh requested without NO-FETCH."
  ;; Both the alias and the no-fetch command call `list-packages'.
  (when (and (or (ems-interactive-p 'list-packages)
                 (ems-interactive-p 'package-list-packages)
                 (ems-interactive-p 'package-list-packages-no-fetch))
             (derived-mode-p 'package-menu-mode))
    (emacsvox-package--read-opening
     (list (emacsvox-aural-compatibility-icon 'open-object))
     (and (not no-fetch) package--downloads-in-progress))))

(advice-add 'list-packages :after #'emacsvox--advice-list-packages-after)

(defun emacsvox--advice-package-menu--post-refresh-after ()
  "Finish a pending opening once, while its window is still selected."
  (when-let* ((buffer (get-buffer "*Packages*"))
              ((not package--downloads-in-progress)))
    (with-current-buffer buffer
      (when-let* ((window emacsvox-package--opening-window))
        (setq emacsvox-package--opening-window nil)
        (when (and (eq window (selected-window)) (eq buffer (window-buffer window)))
          (emacsvox-package--read-opening nil))))))

(advice-add 'package-menu--post-refresh :after
            #'emacsvox--advice-package-menu--post-refresh-after)

(defvar emacsvox--message-presenter)
(declare-function emacsvox--protect-logged-message "emacsvox-advice-messages" (text))

(defvar emacsvox-package--labels nil
  "Full package identifiers and marked copies of their names and versions.")

(defun emacsvox-package--operation-labels (&optional current)
  "Collect speech marks on flagged packages or the CURRENT row when requested.
An upgrade can use either version's identifier.  Keep marks from both rows."
  (save-match-data
    (save-excursion
      (let ((origin (point)) rows packages (case-fold-search nil)
            (copies (make-hash-table :test #'eq)))
        (goto-char (point-min))
        (while (re-search-forward "^[ID]" nil t) (push (pos-bol) rows))
        (when (and current (not rows)) (push origin rows))
        (dolist (row rows)
          (goto-char row)
          (when-let* ((id (tabulated-list-get-id)) ((package-desc-p id)))
            (push id packages)
            (let ((name (emacsvox-package--field 0 t))
                  (version (emacsvox-package--field 1 t)))
              (when (cl-some (lambda (s) (or (emacsvox-aural--marked-string-p s)
                                             (text-property-not-all 0 (length s) 'personality nil s)))
                             (list name version))
                (push (cons name version) (gethash (package-desc-name id) copies))))))
        (cl-loop for id in packages
                 for marked = (gethash (package-desc-name id) copies)
                 when marked collect (cons (package-desc-full-name id) marked))))))

(defun emacsvox-package--protect-operation (text &optional summary)
  "Keep speech marks on package identifiers in TEXT.
A SUMMARY uses only the name.  Emacs supplies the full name for a
question or error, including any version it chooses to display."
  (if (not emacsvox-package--labels) text
    (save-match-data
      (with-temp-buffer
        (insert text)
        (let ((case-fold-search nil))
          (pcase-dolist (`(,full . ,sources) emacsvox-package--labels)
            (let* ((name (caar sources)) (label (if summary name full))
                   (pattern (rx (or bos (any " (`‘'")) (group (literal label))
                                (or eos (any " ,)’'") (seq "." (or blank eos))))))
              (goto-char (point-min))
              (while (re-search-forward pattern nil t)
                (let* ((from (match-beginning 1)) (to (match-end 1))
                       (end (+ from (length name))))
                  (pcase-dolist (`(,word . ,version) sources)
                    (emacsvox--protect-source-copy word from end)
                    (when (< end to)
                      (emacsvox--protect-source-copy version (1+ end) to))))))))
        (buffer-string)))))

(advice-add 'package-menu--list-to-prompt :filter-return #'emacsvox-package--protect-operation)

(defvar emacsvox-package--transaction-answer nil
  "Answer to the current interactive package transaction, if any.")

(defun emacsvox-package--remember-answer (answer)
  "Record a package confirmation ANSWER without changing it."
  (when emacsvox-package--transaction-answer
    (setq emacsvox-package--transaction-answer (if answer 'accepted 'declined)))
  answer)

(advice-add 'package-menu--prompt-transaction-p :filter-return
            #'emacsvox-package--remember-answer)

(defun emacsvox--advice-package-menu-execute-around (original &rest args)
  "Announce only the result of ORIGINAL with ARGS.
A successful operation returns its final message.  A declined
operation and a failed deletion both return nil.  Keep the errors
that Package Menu reports while progress messages are silent."
  (let* (errors
         (emacsvox-package--labels
          (emacsvox-package--operation-labels package-menu-use-current-if-no-marks))
         (emacsvox-package--transaction-answer
          (when (ems-interactive-p 'package-menu-execute) 'pending))
         (outer (bound-and-true-p emacsvox--message-presenter))
         (result
          (ems-with-messages-silenced
            (let ((emacsvox--message-presenter
                   (lambda (arguments text)
                     (if (and (stringp text)
                              ;; Emacs 30 prints the error object, 31 its description.
                              (member (car arguments)
                                      '("Error trying to delete `%s': %S"
                                        "Error trying to delete `%s': %s")))
                         (let ((copy (emacsvox-package--protect-operation text)))
                           (when message-log-max (emacsvox--protect-logged-message copy))
                           (push (emacsvox-aural--replay-copy copy t) errors))
                       (and outer (funcall outer arguments text))))))
              (apply original args))))
         (declined (eq emacsvox-package--transaction-answer 'declined))
         (report (cond (declined "Cancelled")
                       (errors (string-join (nreverse errors) "\n"))
                       ((stringp result) (emacsvox-aural--replay-copy result t)))))
    (when report
      (emacsvox-aural-submit
       report :module 'package :occasion 'state-change
       :facts (cond (declined '(:role field :field-kind confirmation))
                    (errors '(:events (operation-failed)))
                    (t '(:events (operation-completed))))
       ;; The question reader just stopped speech and played the answer.
       :interruption-policy (if (or declined (not tts-stop-immediately)) 'none 'lane))
      (setq emacsvox-last-message (emacsvox-aural--replay-copy report)))
    result))

(advice-add 'package-menu-execute :around
            #'emacsvox--advice-package-menu-execute-around)

(defvar emacsvox-package--upgrade-marks nil
  "Cons of packages flagged for installation and deletion during U.")

(defun emacsvox-package--mark-report (position flag &optional versions)
  "Read the change to FLAG at POSITION, naming VERSIONS for a bulk mark."
  (let* ((cleared (eq flag ?\s))
         (action (pcase flag
                   (?I "Marked for installation.")
                   (?D "Marked for deletion.")
                   (_ "Unmarked")))
         (text (cond
                (versions
                 (concat action " "
                         (when (cdr versions) (format "%d versions. " (length versions)))
                         (string-join versions ", ")))
                ;; Delete moves back to the row it clears.  The line already names it.
                ((= position (line-beginning-position)) action)
                (t (concat action " "
                           (save-excursion (goto-char position) (emacsvox-package--field 0)))))))
    (emacsvox-aural-submit
     (propertize (emacsvox-aural--replay-copy text t)
                 emacsvox-aural-object-property (list 'package position))
     :module 'package :occasion 'state-change
     :facts (append '(:role field :field-kind mark :events (operation-completed))
                    (unless cleared '(:states (marked))))
     :interruption-policy 'lane
     :compatibility-actions
     (list (emacsvox-aural-compatibility-icon (if cleared 'deselect-object 'mark-object))))))

(defun emacsvox-package--obsolete (original &rest args)
  "Read only versions newly flagged for deletion by ORIGINAL with ARGS."
  (if (not (ems-interactive-p 'package-menu-mark-obsolete-for-deletion))
      (apply original args)
    ;; The command replaces fixed-width tags in place and keeps point.
    (let ((before (make-hash-table :test #'eql)) first versions)
      (save-match-data
        (save-excursion
          (goto-char (point-min))
          (while (re-search-forward "^D" nil t) (puthash (pos-bol) t before))))
      (prog1 (apply original args)
        (save-match-data
          (save-excursion
            (goto-char (point-min))
            (while (re-search-forward "^D" nil t)
              (when (and (not (gethash (pos-bol) before)) (tabulated-list-get-entry))
                (unless first (setq first (pos-bol)))
                (push (concat (emacsvox-package--field 0) " " (emacsvox-package--field 1))
                      versions)))))
        (when first (emacsvox-package--mark-report first ?D (nreverse versions)))))))

(advice-add 'package-menu-mark-obsolete-for-deletion :around #'emacsvox-package--obsolete)

(defun emacsvox-package--change-mark (command original args)
  "Report the effect of COMMAND when calling ORIGINAL with ARGS."
  (cond
   (emacsvox-package--upgrade-marks
    (let ((row (line-beginning-position)))
      (prog1 (apply original args)
        (pcase (char-after row)
          (?I (push (tabulated-list-get-id row) (car emacsvox-package--upgrade-marks)))
          (?D (push (tabulated-list-get-id row) (cdr emacsvox-package--upgrade-marks)))))))
   ((ems-interactive-p command)
    (let* ((origin (line-beginning-position))
           (row (if (eq command 'package-menu-backup-unmark)
                    (line-beginning-position 0) origin))
           (entry (tabulated-list-get-entry row))
           (before (char-after row))
           (result (apply original args))
           (after (char-after row))
           (changed (and entry (not (eq before after)))))
      (when changed (emacsvox-package--mark-report row after))
      ;; Read the destination after the mark, without interrupting it.
      (when (or changed (/= origin (pos-bol)))
        (let ((emacsvox-aural-submission-delivery-policy (when changed 'ordered))
              (emacsvox-aural-submission-interruption-policy (when changed 'none))
              (emacsvox-aural-submission-facts
               (when (tabulated-list-get-entry)
                 (append (unless (= origin (pos-bol)) '(:events (focus-entered)))
                         (when (memq (char-after (pos-bol)) '(?I ?D))
                           '(:states (marked)))))))
          (emacsvox-speak-line)))
      result))
   (t (apply original args))))

(cl-loop
 for target in '(package-menu-mark-delete package-menu-mark-install
                 package-menu-mark-unmark package-menu-backup-unmark)
 for function = (intern (format "emacsvox--advice-%s-around" target))
 do
 (eval
  `(progn
     (defun ,function (original &rest args)
       "Report any flag change and the package at the destination."
       (emacsvox-package--change-mark ',target original args))
     (advice-add ',target :around #',function '((name . emacsvox))))))

;;;  Advice Upgrade:

(defvar-local emacsvox-package--pending-upgrades nil
  "Non-nil when an interactive U is waiting for the package list.")

(defun emacsvox--advice-package-menu-mark-upgrades-after (&rest _)
  "Remember an interactive request if marking had to wait for a refresh."
  (when (ems-interactive-p 'package-menu-mark-upgrades)
    (setq emacsvox-package--pending-upgrades package-menu--mark-upgrades-pending)))

(advice-add 'package-menu-mark-upgrades :after
            #'emacsvox--advice-package-menu-mark-upgrades-after)

(defun emacsvox-package--upgrade-report (marks)
  "Describe the installation and deletion MARKS as the x command will."
  (let ((actions (package-menu--partition-transaction (car marks) (cdr marks)))
        groups)
    (pcase-dolist (`(,action . ,label)
                   '((delete . "deletion") (install . "installation") (upgrade . "upgrade")))
      (when-let* ((descs (alist-get action actions)))
        (let ((names (mapcar (lambda (desc) (symbol-name (package-desc-name desc))) descs)))
          (push (format "Marked for %s. %s%s" label
                        (if (cdr names) (format "%d packages. " (length names)) "")
                        (string-join names ", "))
                groups))))
    (if groups (emacsvox-package--protect-operation (string-join (nreverse groups) ". ") t)
      "No upgrades marked")))

(defun emacsvox--advice-package-menu-mark-upgrades-1-around (original &rest args)
  "Report the marks made by ORIGINAL with ARGS when U actually runs.
Emacs can find upgrades outside the filtered view.  Only the flags
on the rows it visited tell us what will happen on confirmation."
  (let ((requested (or (ems-interactive-p 'package-menu-mark-upgrades)
                       (and emacsvox-package--pending-upgrades
                            package-menu--mark-upgrades-pending))))
    (setq emacsvox-package--pending-upgrades nil)
    (if (not requested) (apply original args)
      (let* ((emacsvox-package--upgrade-marks (cons nil nil))
             (result (let ((emacsvox-speak-messages nil)) (apply original args)))
             (emacsvox-package--labels (emacsvox-package--operation-labels))
             (report (emacsvox-package--upgrade-report emacsvox-package--upgrade-marks))
             (state (if (or (car emacsvox-package--upgrade-marks)
                            (cdr emacsvox-package--upgrade-marks)) 'marked 'empty)))
        (emacsvox-log-notification report)
        (emacsvox-aural-submit
         report :module 'package :lane 'notification
         :occasion (if (eq state 'empty) 'inspection 'state-change)
         :facts (list :role 'field :field-kind 'mark :states (list state))
         :delivery-policy (if tts-stop-immediately 'urgent 'ordered)
         :interruption-policy (if tts-stop-immediately 'lane 'none)
         :compatibility-actions
         (when (and emacsvox-speak-messages (not inhibit-message)
                    (not (and ems--message-filter (stringp result)
                              (string-match-p ems--message-filter result))))
           (list (emacsvox-aural-compatibility-icon 'key))))
        (setq emacsvox-last-message (emacsvox-aural--replay-copy report))
        result))))

(advice-add 'package-menu--mark-upgrades-1 :around
            #'emacsvox--advice-package-menu-mark-upgrades-1-around)

(provide 'emacsvox-package)

;;; emacsvox-package.el ends here

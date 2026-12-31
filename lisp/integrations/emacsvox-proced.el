;;; emacsvox-proced.el --- Speech-enable PROCED -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop proced Task Manager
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
;; PROCED ==  Process Editor
;; A new Task Manager for Emacs.
;; Proced is part of emacs 23.

;;   Required modules:
;;; Code:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-input-protection)
(require 'emacsvox-aural-provider-workflows)
(require 'emacsvox-aural-submission)
(require 'emacsvox-aural-transport)
(require 'emacsvox-speak-messages)

(defvar proced-header-line)
(defvar proced-grammar-alist)
(defvar proced-current-process)
(defvar proced-process-alist)
(defvar proced-mode-map)
(defvar emacsvox-last-message)

;;;  Variables

(defvar emacsvox-proced-minibuffer-history nil
  "History variable to track minibuffer usage in proced.")

(defvar-local emacsvox-proced-fields nil
  "Association list holding field-name . column-position pairs.")
(defvar-local emacsvox-proced-process-cache nil
  "Cache of processes that are displayed.")

;;;  Helpers and actions

(defun emacsvox-proced-update-fields ()
  "Cache each field and the columns occupied by its heading."
  (let* ((header proced-header-line)
         (start (string-match "[^ \t]" header))
         positions)
    (while start
      (let* ((end (if (get-text-property start 'proced-key header)
                      (next-single-property-change
                       start 'proced-key header (length header))
                    (or (string-match "[ \t]" header start) (length header))))
             (next (string-match "[^ \t]" header end)))
        (push (cons (substring header start end)
                    (cons start (if next (1- next) (max end (window-width)))))
              positions)
        (setq start next)))
    (setq emacsvox-proced-fields (nreverse positions))))

;; Destructuring: (field-name . (start . end))
(defun emacsvox-proced-field-name (entry)
  "Return field name."
  (car entry))

(defun emacsvox-proced-field-start (entry)
  "Return start column."
  (cadr entry))

(defun emacsvox-proced-field-end (entry)
  "Return end column."
  (cddr entry))

(defun emacsvox-proced-field-to-position (field)
  "Return column position of this field."
  
  (cdr (assoc-string field emacsvox-proced-fields)))

(defun emacsvox-proced-position-to-field (pos)
  "Return the field covering column POS, including the initial mark column."
  (or (seq-find (lambda (field) (<= (emacsvox-proced-field-start field) pos))
                (reverse emacsvox-proced-fields))
      (car emacsvox-proced-fields)))

(defun emacsvox-proced--field-key (field)
  "Return the Proced attribute corresponding to the header entry FIELD."
  (let ((name (emacsvox-proced-field-name field)))
    (or (get-text-property 0 'proced-key name)
        (car (cl-find name proced-grammar-alist :key #'cadr :test #'equal)))))

(defun emacsvox-proced--current-process ()
  "Return the process on this line, including when point is on its marker."
  (or (when-let* ((pos (emacsvox-proced--row-position)))
        (assq (get-text-property pos 'proced-pid) proced-process-alist))
      (user-error "No process on this line")))

(defun emacsvox-proced--cell-start (key)
  "Find KEY on this row, allowing for alignment and multiword values."
  (and key (text-property-any (line-beginning-position) (line-end-position)
                              'proced-key key)))

(defun emacsvox-proced--displayed-value (key)
  "Read this row's displayed KEY with its current masks, folds and voices."
  (when-let* ((start (emacsvox-proced--cell-start key)))
    (string-trim
     (emacsvox-aural-source-substring
      start (next-single-property-change start 'proced-key nil (line-end-position))))))

(defun emacsvox-proced--read-field (key occasion &optional cue)
  "Present the current process's KEY for OCCASION with optional CUE."
  (let* ((proced-current-process (emacsvox-proced--current-process))
         (grammar (assq key proced-grammar-alist))
         (formatter (nth 2 grammar))
         (displayed (emacsvox-proced--displayed-value key))
         (value (alist-get key (cdr proced-current-process))))
    (emacsvox-proced--present
     (or (cadr grammar) (symbol-name key)) key
     (cond
      (displayed displayed)
      ((null value) nil)
      ;; A mnemonic can request an attribute outside the visible columns.
      ((stringp formatter) (format formatter value))
      (formatter (funcall formatter value))
      (t (format "%s" value)))
     occasion cue)))

(defun emacsvox-proced-speak-this-field (&optional position)
  "Speak the field at column POSITION, defaulting to the field at point."
  (interactive)
  (let ((field (emacsvox-proced-position-to-field (or position (current-column)))))
    (cond
     ((and field (emacsvox-proced--row-position))
      (emacsvox-proced--read-field
       (or (and (not position) (get-text-property (point) 'proced-key))
           (emacsvox-proced--field-key field))
       'inspection))
     ((called-interactively-p 'any) (user-error "No process on this line")))))

(defun emacsvox-proced-speak-that-field ()
  "Speak desired field via single keystroke."
  (interactive)
  (cl-case (read-char "?")
    (?u (emacsvox-proced-speak-field 'user))
    (?p (emacsvox-proced-speak-field 'pid))
    (?c (emacsvox-proced-speak-field 'pcpu))
    (?m (emacsvox-proced-speak-field 'pmem))
    (?v (emacsvox-proced-speak-field 'vsize))
    (?r (emacsvox-proced-speak-field 'rss))
    (?T (emacsvox-proced-speak-field 'ttname))
    (?S (emacsvox-proced-speak-field 'state))
    (?s (emacsvox-proced-speak-field 'start))
    (?t (emacsvox-proced-speak-field 'time))
    (?a (emacsvox-proced-speak-field 'args))
    (otherwise (message "Pick field using mnemonic chars"))))

(defun emacsvox-proced-speak-args ()
  "Speak command  invocation  for this process."
  (interactive)
  (emacsvox-proced-speak-field 'args))

(defun emacsvox-proced--move-field (backward speak)
  "Visit an adjacent field, going left if BACKWARD, and announce it if SPEAK."
  (emacsvox-proced--current-process)
  (let* ((fields (if backward (reverse emacsvox-proced-fields)
                   emacsvox-proced-fields))
         (key (get-text-property (point) 'proced-key))
         (here (if key (cl-find key fields :key #'emacsvox-proced--field-key)
                 (emacsvox-proced-position-to-field (current-column))))
         (field (if (and (not backward) (not key) here
                         (< (current-column) (emacsvox-proced-field-start here)))
                    here
                  (cadr (memq here fields)))))
    (unless field (user-error (if backward "On first field" "On last field")))
    (let ((target (emacsvox-proced--field-key field)))
      (if-let* ((start (emacsvox-proced--cell-start target)))
          (goto-char start)
        (move-to-column (emacsvox-proced-field-start field)))
      (when speak
        (emacsvox-proced--read-field target 'navigation 'large-movement)))))

(defun emacsvox-proced-next-field ()
  "Navigate to next field."
  (interactive)
  (emacsvox-proced--move-field nil (called-interactively-p 'any)))

(defun emacsvox-proced-previous-field ()
  "Navigate to previous field."
  (interactive)
  (emacsvox-proced--move-field t (called-interactively-p 'any)))

(defun emacsvox-proced-speak-field (field-name)
  "Speak value of specified field in current line."
  (interactive
   (list
    (let ((completion-ignore-case t))
      (intern
       (completing-read "Field: "
                        (mapcar #'car (cdr (emacsvox-proced--current-process)))
                        nil t)))))
  (emacsvox-proced--read-field field-name 'inspection))

(defun emacsvox-proced-add-keys ()
  "Add additional keybindings for emacsvox."
  
  (define-key proced-mode-map "a" 'emacsvox-proced-speak-args)
  (define-key proced-mode-map "n" 'emacsvox-proced-next-line)
  (define-key proced-mode-map "p" 'emacsvox-proced-previous-line)
  (define-key proced-mode-map "j" 'emacsvox-proced-jump-to-process)
  (define-key proced-mode-map "\t" 'emacsvox-proced-next-field)
  (define-key proced-mode-map [S-tab] 'emacsvox-proced-previous-field)
  (define-key proced-mode-map [backtab] 'emacsvox-proced-previous-field)
  (define-key proced-mode-map "." 'emacsvox-proced-speak-field)
  (define-key proced-mode-map "<" 'beginning-of-buffer)
  (define-key proced-mode-map ">" 'end-of-buffer)
  (define-key proced-mode-map ";" 'emacsvox-proced-speak-that-field)
  (define-key proced-mode-map "," 'emacsvox-proced-speak-this-field))

(add-hook 'proced-mode-hook #'emacsvox-proced-add-keys)

(defun emacsvox-proced--row-position ()
  "Return a position bearing the current row's PID, skipping the mark column."
  (text-property-not-all (line-beginning-position) (line-end-position)
                         'proced-pid nil))

(defun emacsvox-proced--process-label (process &optional positions)
  "Return a label for PROCESS, using its current row in POSITIONS when available."
  (let* ((pid (car process))
         (args (alist-get 'args (cdr process)))
         (command (alist-get 'comm (cdr process)))
         (key (cond
               ((and (stringp args) (not (string-blank-p args))
                     (text-property-any 0 (length proced-header-line)
                                        'proced-key 'args proced-header-line))
                'args)
               ((and (stringp command) (not (string-blank-p command))) 'comm)
               (t 'pid)))
         (value (or (when-let* ((pos (and positions (gethash pid positions))))
                      (save-excursion
                        (goto-char pos)
                        (emacsvox-proced--displayed-value key)))
                    (pcase key ('args args) ('comm command) ('pid (number-to-string pid))))))
    (propertize (emacsvox--plain-yank-choice (emacsvox-aural--describe-passwords value t))
                'proced-key key 'proced-pid pid)))

(defun emacsvox-proced-update-process-cache ()
  "Cache the displayed processes and distinguish repeated names by PID."
  (emacsvox-proced--cache-names nil))

(defun emacsvox-proced--cache-names (for-completion)
  "Refresh the process names, also checking current row marks FOR-COMPLETION."
  (let ((counts (make-hash-table :test #'equal))
        (positions (when for-completion (make-hash-table :test #'eql)))
        names)
    ;; Capture the listing just before opening completion.  An automatic
    ;; update need not read the text of every row.
    (when positions
      (save-excursion
        (goto-char (point-min))
        (while (not (eobp))
          (when-let* ((pos (emacsvox-proced--row-position)))
            (puthash (get-text-property pos 'proced-pid) pos positions))
          (forward-line 1))))
    (setq names (mapcar (lambda (process) (emacsvox-proced--process-label process positions))
                        proced-process-alist))
    (dolist (name names)
      (cl-incf (gethash name counts 0)))
    (setq emacsvox-proced-process-cache
          (mapcar
           (lambda (name)
             (when (> (gethash name counts) 1)
               (let ((suffix (format " (PID %d)" (get-text-property 0 'proced-pid name))))
                 ;; A literal command line can already include this suffix.
                 (while (gethash name counts)
                   (setq name (concat name suffix)))))
             name)
           names))))

(defun emacsvox--advice-proced-omit-processes-after (&rest _)
  "Refresh jump choices when Proced removes rows without a full update."
  (emacsvox-proced-update-process-cache))

(advice-add 'proced-omit-processes :after
            #'emacsvox--advice-proced-omit-processes-after
            '((name . emacsvox)))

(defun emacsvox-proced--present (name key value occasion &optional cue)
  "Echo NAME and VALUE and present field KEY for OCCASION with optional CUE."
  (let ((empty (or (null value) (string-blank-p value))))
    (emacsvox-proced--feedback
     (format "%s: %s" name (if empty "unavailable" value))
     key occasion cue (when empty '(empty)))))

(defun emacsvox-proced--feedback (text key occasion cue states &optional echoed)
  "Present TEXT for field KEY with OCCASION, CUE and STATES.
If ECHOED is non-nil, Proced already displayed TEXT."
  (let ((options
          (list :module 'proced :occasion occasion
                :facts (append (list :role 'field :field-kind key)
                               (when (eq occasion 'navigation)
                                 '(:events (focus-entered)))
                               (when states (list :states states)))
                :compatibility-actions
                (when cue (list (emacsvox-aural-compatibility-icon cue))))))
    (prog1 (if echoed text
             (let ((emacsvox-speak-messages nil)) (message "%s" text)))
      (cond
       ((or (memq occasion '(navigation inspection))
            (and emacsvox-speak-messages (not inhibit-message)
                 (not (and ems--message-filter (string-match-p ems--message-filter text)))))
        (tts-with-punctuations 'all
          (apply #'emacsvox-aural-submit text options))
        (setq emacsvox-last-message (emacsvox-aural--replay-copy text)))
       (cue (apply #'emacsvox-aural-submit-actions options))))))

(defun emacsvox-proced--cached-label (pid &optional position)
  "Read PID's current field at POSITION, retaining any disambiguating suffix."
  (when-let* ((label (seq-find (lambda (entry) (eq pid (get-text-property 0 'proced-pid entry)))
                               emacsvox-proced-process-cache))
              (pos (or position (text-property-any (point-min) (point-max) 'proced-pid pid))))
    (save-excursion
      (goto-char pos)
      (let* ((key (get-text-property 0 'proced-key label))
             (value (emacsvox-proced--displayed-value key))
             (suffix (next-single-property-change 0 'proced-pid label)))
        (if (or (null value) (string-empty-p value)) label
          (concat (propertize value 'proced-key key 'proced-pid pid)
                  (and suffix (substring label suffix))))))))

(defun emacsvox-proced--visit (position)
  "Move to a verified process POSITION and announce its summary."
  (let* ((pid (get-text-property position 'proced-pid))
         (label (emacsvox-proced--cached-label pid position))
         (key (and label (get-text-property 0 'proced-key label))))
    (unless label (user-error "Process no longer listed"))
    (goto-char position)
    (skip-chars-forward " \t" (line-end-position))
    (emacsvox-proced--present
     (cadr (assq key proced-grammar-alist)) key
     label 'navigation)))

(defun emacsvox-proced-jump-to-process (name)
  "Jump to process by name."
  (interactive
   (let ((choices (emacsvox-proced--cache-names t)))
     (unless choices (user-error "No processes listed"))
     (let* ((starts (mapcar (lambda (process)
                              (cons (car process) (alist-get 'start (cdr process))))
                            proced-process-alist))
            (name (completing-read "Jump to process: " choices nil t))
            (entry (car (member name choices)))
            (pid (and entry (get-text-property 0 'proced-pid entry))))
       ;; A timer can refresh the listing while completion is active.
       ;; Even the same command can have restarted with a reused PID.
       (unless (and pid
                    (equal-including-properties
                     entry (car (member name emacsvox-proced-process-cache)))
                    (equal (alist-get pid starts)
                           (alist-get 'start (alist-get pid proced-process-alist))))
         (user-error "Process list changed.  Choose the process again"))
       (list name))))
  (let* ((entry (car (member name emacsvox-proced-process-cache)))
         (pid (and entry (get-text-property 0 'proced-pid entry)))
         (position (and pid (text-property-any (point-min) (point-max)
                                               'proced-pid pid))))
    (unless position (user-error "Process no longer listed"))
    (emacsvox-proced--visit position)))

;;;  Advice interactive commands:

(defconst emacsvox-proced--mark-commands
  '(proced-mark proced-unmark proced-unmark-backward proced-toggle-marks
    proced-mark-all proced-unmark-all)
  "Commands whose feedback depends on which processes changed marks.")

(declare-function proced-marker-regexp "proced" ())

(defun emacsvox-proced--marked-pids ()
  "Collect actual marks without Proced's fallback to the current process."
  (let ((marks (make-hash-table :test #'eql))
        (regexp (proced-marker-regexp)))
    (save-excursion
      (save-match-data
        (goto-char (point-min))
        (while (re-search-forward regexp nil t)
          (when-let* ((pos (emacsvox-proced--row-position)))
            (puthash (get-text-property pos 'proced-pid) t marks)))))
    marks))

(defun emacsvox-proced--mark-feedback (before result)
  "Compare marks with BEFORE and keep any native count message in RESULT."
  (let* ((after (emacsvox-proced--marked-pids))
         (added (cl-loop for pid being the hash-keys of after
                         unless (gethash pid before) collect pid))
         (removed (cl-loop for pid being the hash-keys of before
                           unless (gethash pid after) collect pid))
         (changed (or added removed))
         (cue (cond ((and added removed) 'modified-object)
                    (added 'mark-object)
                    (removed 'deselect-object)))
         (text (cond
                ((stringp result) result)
                ((not changed) "No marks changed")
                ((and added removed)
                 (format "Marked %d, unmarked %d" (length added) (length removed)))
                (t
                 (format "%s %s" (if added "Marked" "Unmarked")
                         (if (cdr changed)
                             (format "%d processes" (length changed))
                           (or (emacsvox-proced--cached-label (car changed))
                               (format "PID %d" (car changed)))))))))
    (emacsvox-proced--feedback text 'mark 'state-change cue
                               (when (and added (not removed)) '(marked))
                               (stringp result))))

(defun emacsvox--advice-proced-marks-around (original &rest args)
  "Report actual changes after ORIGINAL succeeds with ARGS."
  (if (not (cl-some #'ems-interactive-p emacsvox-proced--mark-commands))
      (apply original args)
    (let* ((before (emacsvox-proced--marked-pids))
           (result (let ((emacsvox-speak-messages nil)) (apply original args))))
      (emacsvox-proced--mark-feedback before result)
      result)))

(dolist (command emacsvox-proced--mark-commands)
  (advice-add command :around #'emacsvox--advice-proced-marks-around
              '((name . emacsvox))))

(cl-loop
 for target in
 '(proced proced-update)
 for function = (intern (format "emacsvox--advice-%s-around" target))
 do
 (eval
  `(progn
     (defun ,function (orig-fun &rest args)
       "Run a Proced update, refresh speech caches, and preserve its result."
       (let ((emacsvox-speak-messages nil)
             result)
         (setq result (apply orig-fun args))
         (emacsvox-proced-update-fields)
         (emacsvox-proced-update-process-cache)
         (when (ems-interactive-p ',target)
           (emacsvox-icon 'open-object)
           (funcall-interactively #'emacsvox-speak-mode-line))
         result))
     (advice-add
      ',target :around #',function '((name . emacsvox))))))

(cl-loop
 for target in
 '(proced-sort-pcpu proced-sort-start
                    proced-sort-time proced-sort-interactive
                    proced-sort-user  proced-sort-pmem
                    proced-sort-pid)
 for function = (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(progn
     (defun ,function (&rest _)
       "Speak and cue after an interactive Proced sort command."
       (when (ems-interactive-p ',target)
         (emacsvox-proced-speak-this-field)
         (emacsvox-icon 'task-done)))
     (advice-add
      ',target :after #',function '((name . emacsvox))))))

;;;  additional commands:

(defun emacsvox-proced--move (step)
  "Move STEP lines only if the destination contains a process."
  (let ((position (save-excursion
                    (when (zerop (forward-line step))
                      (emacsvox-proced--row-position)))))
    (unless position
      (user-error (cond ((not emacsvox-proced-process-cache) "No processes listed")
                        ((< step 0) "On first process")
                        (t "On last process"))))
    (emacsvox-proced--visit position)))

(defun emacsvox-proced-next-line ()
  "Move to the next process and speak a summary."
  (interactive)
  (emacsvox-proced--move 1))

(defun emacsvox-proced-previous-line ()
  "Move to the previous process and speak a summary."
  (interactive)
  (emacsvox-proced--move -1))

(provide 'emacsvox-proced)

;;; emacsvox-proced.el ends here

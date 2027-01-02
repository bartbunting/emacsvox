;;; emacsvox-rmail.el --- Speech enable RMail -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1995 by T. V. Raman
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: emacsvox, audio interface to emacs mail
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
;; emacsvox extensions to rmail
;;; Code:

;;;  requires
(require 'emacsvox-preamble)
(require 'emacsvox-advice-search)

;;;   customizations:
(declare-function emacsvox-speak--destination "emacsvox-speak-status" (icon &optional all))
(declare-function rmail-apply-in-message "rmail" (msgnum function &rest args))
(declare-function rmail-message-deleted-p "rmail" (n))
(declare-function rmail-buffers-swapped-p "rmail" ())
(declare-function rmail-get-labels "rmail" (&optional msg))
(declare-function emacsvox-aural-source-substring "emacsvox-aural-source"
                  (start end &optional buffer))

(cl-declaim (special rmail-buffer rmail-current-message rmail-total-messages
                     rmail-ignored-headers))
(setq rmail-ignored-headers
      (concat "^X-\\|"
              "^Content-\\|"
              "^Mime-\\|"
              rmail-ignored-headers))

;;;   helper functions:

(defun emacsvox-rmail--header (name)
  "Return the displayed value of NAME in the narrowed headers."
  (goto-char (point-min))
  (let ((case-fold-search t))
    (when (re-search-forward (concat "^" name "[ \t]*:[ \t]*") nil t)
      (let ((start (point)))
        (end-of-line)
        (while (looking-at "\n[ \t]")
          (forward-line)
          (end-of-line))
        (unless (= start (point))
          (emacsvox-aural-source-substring start (point)))))))

(defun emacsvox-rmail--fields ()
  "Collect headers and the line count from one view of a message."
  (save-match-data
    (save-excursion
      (save-restriction
        (let ((lines (count-lines (point-min) (point-max))))
          (goto-char (point-min))
          (if (search-forward "\n\n" nil t)
              (narrow-to-region (point-min) (1- (point)))
            (narrow-to-region (point-min) (point-min)))
          (list (emacsvox-rmail--header "From") (emacsvox-rmail--header "To")
                (emacsvox-rmail--header "Subject") lines))))))

(defun emacsvox-rmail--summary (message)
  "Return the summary of MESSAGE in the current Rmail folder."
  (when (and (buffer-live-p rmail-buffer) (integerp message))
    (with-current-buffer rmail-buffer
      (when (and (integerp rmail-total-messages) (<= 1 message rmail-total-messages))
        ;; Rmail swaps the decoded view into the folder buffer.  The
        ;; message vector still points into the stored mailbox.
        (pcase-let ((`(,from ,to ,subject ,lines)
                     (if (and (= message rmail-current-message) (rmail-buffers-swapped-p))
                         (emacsvox-rmail--fields)
                       (rmail-apply-in-message message #'emacsvox-rmail--fields)))
                    (labels (string-trim (rmail-get-labels message))))
          (string-join
           (delq nil (list from (when (and to (< (length to) 80)) (concat "to " to))
                           (when subject (concat "on " subject))
                           (format "%d lines" lines)
                           (format "%d of %d" message rmail-total-messages)
                           (unless (string-empty-p labels) (concat "labelled " labels))))
           ", "))))))

(defun emacsvox-rmail-summarize-message (message)
  "Summarize message in rmail identified by message number message"
  (tts-speak (or (emacsvox-rmail--summary message) "No messages")))

;;;   Advice some commands.

(defmacro emacsvox-rmail--define-advice (target where &rest body)
  "Define direct WHERE advice for interactive Rmail TARGET."
  (declare (indent 2))
  (let ((function
         (intern (format "emacsvox--advice-%s-%s"
                         target
                         (substring (symbol-name where) 1)))))
    `(progn
       (defun ,function (&rest _)
         ,(format "Provide spoken feedback %s `%s'." where target)
         (when (ems-interactive-p ',target)
           ,@body))
       (advice-add
        ',target ,where #',function
        '((name . ,function))))))

;;;   buffer selection

(emacsvox-rmail--define-advice rmail-quit :after
  (emacsvox-speak--destination 'close-object 'all))

(emacsvox-rmail--define-advice rmail-bury :after
  (emacsvox-speak--destination 'select-object 'all))

(emacsvox-rmail--define-advice rmail :after
  (emacsvox-rmail--present-current))

(emacsvox-rmail--define-advice rmail-summary-quit :after
  (emacsvox-speak--destination 'close-object 'all))

(emacsvox-rmail--define-advice rmail-summary-wipe :after
  (emacsvox-icon 'close-object)
  (emacsvox-rmail--present-current nil t))

;;;   message navigation

(defun emacsvox-rmail--read-edge (&optional end)
  "Read the line shown at the start or END of the message."
  (when-let* ((window (get-buffer-window rmail-buffer)))
    (with-selected-window window
      (when (> rmail-total-messages 0)
        (save-excursion
          ;; At the end Rmail leaves point after the final newline.
          (when end (skip-chars-backward "\n"))
          (emacsvox-icon 'large-movement)
          (emacsvox-speak-line))))))

(emacsvox-rmail--define-advice rmail-beginning-of-message :after
  (emacsvox-rmail--read-edge))

(emacsvox-rmail--define-advice rmail-end-of-message :after
  (emacsvox-rmail--read-edge t))

(emacsvox-rmail--define-advice rmail-summary-beginning-of-message :after
  (emacsvox-rmail--read-edge))

(emacsvox-rmail--define-advice rmail-summary-end-of-message :after
  (emacsvox-rmail--read-edge t))

;;;   folder navigation

(defvar emacsvox--message-presenter)

(defun emacsvox-rmail--run (original args)
  "Run ORIGINAL with ARGS.  Leave the boundary announcement to the caller."
  (let* ((folder rmail-buffer)
         (outer (bound-and-true-p emacsvox--message-presenter))
         (emacsvox--message-presenter
          (lambda (arguments text)
            (or (and (eq (current-buffer) folder)
                     (member text '("No mail." "No previous message" "No following message"
                                    "No previous nondeleted message"
                                    "No following nondeleted message")))
                (and outer (funcall outer arguments text))))))
    (apply original args)))

(defun emacsvox-rmail--present-current (&optional boundary review)
  "Read the current message or explain a failed step at BOUNDARY.
Omit the movement sound for a zero-count REVIEW."
  (let ((summary (unless boundary (emacsvox-rmail--summary rmail-current-message))))
    (emacsvox-aural-submit
     (or summary (and (> rmail-total-messages 0) boundary) "No messages")
     :module 'rmail :occasion 'navigation
     :facts (if summary '(:role message :events (focus-entered))
              '(:events (operation-failed)))
     :compatibility-actions
     (and summary (not review) (list (emacsvox-aural-compatibility-icon 'select-object))))))

(defconst emacsvox-rmail--step-commands
  '(rmail-next-message rmail-previous-message
    rmail-next-undeleted-message rmail-previous-undeleted-message
    rmail-next-same-subject rmail-previous-same-subject))

(defun emacsvox-rmail--edge (command count)
  "Name the end reached by a failed COMMAND with signed COUNT."
  (let ((step (if (memq command '(rmail-next-message rmail-next-undeleted-message
                                 rmail-next-same-subject rmail-delete-forward
                                 rmail-summary-next-msg rmail-summary-next-all
                                 rmail-summary-scroll-msg-up rmail-summary-delete-forward))
                  count (- count))))
    (cond ((< step 0) "First message") ((> step 0) "Last message"))))

(defun emacsvox-rmail--step (original &rest args)
  "Preserve the movement and result of ORIGINAL with ARGS."
  (if-let* ((command (cl-find-if #'ems-interactive-p emacsvox-rmail--step-commands)))
      (let ((start rmail-current-message))
        (prog1 (emacsvox-rmail--run original args)
          (emacsvox-rmail--present-current
           (when (= start rmail-current-message)
             (emacsvox-rmail--edge command (car args)))
           (zerop (car args)))))
    (apply original args)))

(dolist (target emacsvox-rmail--step-commands)
  (advice-add target :around #'emacsvox-rmail--step))

(dolist (target '(rmail-first-message rmail-first-unseen-message
                  rmail-last-message rmail-show-message))
  (eval
   `(emacsvox-rmail--define-advice ,target :after
      (emacsvox-rmail--present-current))))

(defun emacsvox-rmail--read-search (original prompt &rest args)
  "Keep marks on Rmail patterns entered through ORIGINAL with PROMPT and ARGS."
  (cond
   ((not (and (stringp prompt) (derived-mode-p 'rmail-mode 'rmail-summary-mode)))
    (apply original prompt args))
   ((or (string-prefix-p "Rmail search (regexp" prompt)
        (string-prefix-p "Reverse Rmail search (regexp" prompt))
    (emacsvox-replace--read-template
     (lambda () (emacsvox-replace--mark-template (apply original prompt args)))))
   ((and (or (string-prefix-p "Topics to summarize by (regexp" prompt)
             (string-prefix-p "Senders to summarize by (regexp" prompt))
         (stringp (nth 2 args)))
    (when-let* ((runs (emacsvox-rmail--marked-headers)))
      (setf (nth 2 args)
            (with-temp-buffer
              (insert (nth 2 args))
              (dolist (run runs) (emacsvox-rmail--copy-marks run))
              (buffer-string))))
    (apply original prompt args))
   (t (apply original prompt args))))

(advice-add 'read-string :around #'emacsvox-rmail--read-search)

(defun emacsvox-rmail--search-result (query)
  "Read the destination and a matching body line visible after searching for QUERY."
  (let ((summary (emacsvox-rmail--summary rmail-current-message))
        (body (and (rmail-buffers-swapped-p)
                   (save-match-data (save-excursion (search-backward "\n\n" nil t)))
                   (emacsvox-aural-source-substring (pos-bol) (pos-eol)))))
    (when summary
      (emacsvox-aural-submit
       (emacsvox-search--mark-result
        (if (and body (not (string-blank-p body))) (concat summary ". " body) summary)
        (emacsvox-search--result-mask query))
       :module 'rmail :occasion 'navigation
       :facts '(:role message :events (focus-entered))
       :compatibility-actions (list (emacsvox-aural-compatibility-icon 'search-hit 'after))))))

(defun emacsvox-rmail--search (original regexp &optional count)
  "Report the result of ORIGINAL for REGEXP and COUNT in the displayed folder."
  (let ((command ems--interactive-fn-name))
    (if (not (and (memq command '(rmail-search rmail-search-backwards
                                  rmail-summary-search rmail-summary-search-backward))
                  (ems-interactive-p command)))
        (funcall original regexp count)
      (let* ((folder rmail-buffer)
             (start (with-current-buffer folder rmail-current-message))
             (outer emacsvox--message-presenter)
             failure
             (emacsvox--message-presenter
              (lambda (arguments text)
                (or (and (eq (current-buffer) folder)
                         (equal (car (last arguments)) regexp)
                         (pcase (car arguments)
                           ((or "%sRmail search for %s..." "%sRmail search for %s...done") t)
                           ("Search failed: %s" (setq failure text))))
                    (and outer (funcall outer arguments text))))))
        (prog1 (funcall original regexp count)
          (with-current-buffer folder
            (cond
             (failure
              (emacsvox-aural-submit
               failure :module 'rmail :occasion 'navigation
               :facts '(:events (operation-failed))
               :compatibility-actions (list (emacsvox-aural-compatibility-icon 'search-miss))))
             ((/= start rmail-current-message)
              (emacsvox-rmail--search-result regexp)))))))))

;; Both directions in a folder or summary pass through this search.
(advice-add 'rmail-search :around #'emacsvox-rmail--search)

(defmacro emacsvox-rmail--define-labeled-advice (target)
  "Define direct around advice for labeled-message TARGET."
  (let ((function
         (intern (format "emacsvox--advice-%s-around" target))))
    `(progn
       (defun ,function (original &rest arguments)
         ,(format "Call `%s' once and report whether it moved." target)
         (let ((interactive-p (ems-interactive-p ',target))
               (original-message rmail-current-message))
           (let ((result (apply original arguments)))
             (when interactive-p
               (if (/= original-message rmail-current-message)
                   (progn
                     (emacsvox-icon 'select-object)
                     (emacsvox-rmail-summarize-message
                      rmail-current-message))
                 (emacsvox-icon 'search-miss)))
             result)))
       (advice-add
        ',target :around #',function
        '((name . ,function))))))

(emacsvox-rmail--define-labeled-advice rmail-next-labeled-message)
(emacsvox-rmail--define-labeled-advice rmail-previous-labeled-message)

;;;   label copies

(defvar rmail-label-obarray)
(defvar rmail-last-label)
(defvar emacsvox-rmail--label-marks (make-hash-table :test #'eq :weakness 'key)
  "Speech properties of labels in Rmail's own completion table.")

(defun emacsvox-rmail--mark-label (label offset &optional text)
  "Apply LABEL's speech marks at OFFSET in TEXT or the current buffer."
  (pcase-dolist (`(,from ,to ,props) (gethash label emacsvox-rmail--label-marks))
    (add-text-properties (+ offset from) (+ offset to) props text)))

(defun emacsvox-rmail--label-choices (table)
  "Give completion marked copies of the names in Rmail's TABLE."
  (if (not (and (eq table rmail-label-obarray)
                (> (hash-table-count emacsvox-rmail--label-marks) 0)))
      table
    (let ((completion-regexp-list nil))
      (mapcar
       (lambda (name)
         (let ((copy (copy-sequence name)))
           (emacsvox-rmail--mark-label (intern-soft name table) 0 copy)
           copy))
       (all-completions "" table)))))

(defun emacsvox-rmail--read-label (original prompt)
  "Keep marks from ORIGINAL's completion PROMPT on Rmail's chosen label."
  (let* ((reader completing-read-function)
         input
         (completing-read-function
          (lambda (question table &rest args)
            (when-let* (((gethash rmail-last-label emacsvox-rmail--label-marks))
                        (start (cl-search (symbol-name rmail-last-label) question :from-end t)))
              (setq question (copy-sequence question))
              (emacsvox-rmail--mark-label rmail-last-label start question))
            (let ((completing-read-function reader))
              (emacsvox-replace--read-template
               (lambda ()
                 (setq input
                       (emacsvox-replace--mark-template
                        (apply reader question (emacsvox-rmail--label-choices table) args)))
                 ;; Rmail interns this value.  Leave its symbol name alone.
                 (substring-no-properties input))))))
         (label (funcall original prompt)))
    (when (and label input (not (string-empty-p input))
               (equal (downcase input) (symbol-name label)))
      ;; Downcasing can strip properties.  Keep the original offsets
      ;; unless case conversion also changed the number of characters.
      (let ((plain (emacsvox--plain-yank-choice input)))
        (unless (= (length input) (length (symbol-name label)))
          (let ((copy (copy-sequence (symbol-name label))))
            (when (emacsvox-aural--marked-string-p plain)
              (put-text-property 0 (length copy) 'emacsvox-aural--password-source t copy))
            (when (text-property-any 0 (length plain) 'personality 'inaudible plain)
              (put-text-property 0 (length copy) 'personality 'inaudible copy))
            (setq plain copy)))
        (when (= (length input) (length (symbol-name label)))
          (emacsvox-rmail--mark-label label 0 input))
        (when (object-intervals plain)
          (emacsvox-rmail--mark-label label 0 plain)
          (puthash label (object-intervals plain) emacsvox-rmail--label-marks))))
    label))

(advice-add 'rmail-read-label :around #'emacsvox-rmail--read-label)

(defun emacsvox-rmail--mark-labels (text &optional start)
  "Mark labels in TEXT or the corresponding field beginning at START."
  (when (and (boundp 'rmail-label-obarray) (> (hash-table-count emacsvox-rmail--label-marks) 0))
    (save-match-data
      (let ((offset 0))
        (dolist (name (split-string text "[,;] " t " +"))
          (when-let* ((position (string-search name text offset)))
            (setq offset (+ position (length name)))
            (when-let* ((label (intern-soft name rmail-label-obarray)))
              (if start
                  (emacsvox-rmail--mark-label label (+ start position))
                (emacsvox-rmail--mark-label label position text))))))))
  text)

(advice-add 'rmail-get-labels :filter-return #'emacsvox-rmail--mark-labels)

(defun emacsvox-rmail--mark-label-fields (&rest _)
  "Restore marks where Rmail prints plain labels in headers and summary rows."
  (when (> (hash-table-count emacsvox-rmail--label-marks) 0)
    (save-match-data
      (save-excursion
        (let* ((summary (derived-mode-p 'rmail-summary-mode))
               (pattern (if summary
                            "^ *[0-9]+.*?\\[ *[0-9]+k?\\] { \\(.*?\\) } "
                          "^X-RMAIL-KEYWORDS: *\\(.*\\)$"))
               (case-fold-search t))
          (goto-char (point-min))
          (let ((end (if summary (point-max) (or (search-forward "\n\n" nil t) (point-min)))))
            (goto-char (point-min))
            (with-silent-modifications
              (while (re-search-forward pattern end t)
                (emacsvox-rmail--mark-labels (match-string-no-properties 1)
                                              (match-beginning 1))))))))))

(advice-add 'rmail-show-message-1 :after #'emacsvox-rmail--mark-label-fields)

;;;   summary selection

(defvar rmail-summary-redo)

(defun emacsvox-rmail--read-filter (spec)
  "Keep speech marks on the pattern read by Rmail's interactive SPEC."
  (emacsvox-replace--read-template
   (lambda ()
     (let ((args (advice-eval-interactive-spec spec)))
       (dolist (arg args)
         (when (stringp arg) (emacsvox-replace--mark-template arg)))
       args))))

(defun emacsvox-rmail--marked-headers ()
  "Return marked parts of the displayed sender, recipient and subject."
  (when (buffer-live-p rmail-buffer)
    (with-current-buffer rmail-buffer
      (when (and (> rmail-total-messages 0) (rmail-buffers-swapped-p))
        (let (runs)
          (dolist (value (butlast (emacsvox-rmail--fields)))
            (when value
              (let ((plain (emacsvox--plain-yank-choice value)))
                (pcase-dolist (`(,start ,end ,props) (object-intervals plain))
                  (when (or (plist-get props 'personality)
                            (plist-get props 'emacsvox-aural--password-source))
                    (push (substring plain start end) runs))))))
          runs)))))

(defun emacsvox-rmail--copy-marks (source)
  "Keep speech marks on literal copies of SOURCE in the accessible buffer."
  (when (and (stringp source) (not (string-empty-p source))
             (or (emacsvox-aural--marked-string-p source)
                 (text-property-not-all 0 (length source) 'personality nil source)))
    (let ((mask (emacsvox-aural--mask-passwords source))
          (case-fold-search t))
      (save-match-data
        (save-excursion
          (goto-char (point-min))
          (while (search-forward source nil t)
            (let ((start (- (point) (length source))))
              (emacsvox--restore-inserted-masks start mask)
              (emacsvox--restore-inserted-voices start (point) source))))))))

(defun emacsvox-rmail--protect-summary (buffer)
  "Keep marks from the active filter and displayed message in summary BUFFER."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (emacsvox-rmail--mark-label-fields)
      (emacsvox-rmail--copy-marks (cadr rmail-summary-redo))
      (when-let* ((runs (emacsvox-rmail--marked-headers))
                  (n (buffer-local-value 'rmail-current-message rmail-buffer)))
        (save-excursion
          (save-match-data
            (goto-char (point-min))
            (when (re-search-forward (format "^%5d[^0-9]" n) nil t)
              (save-restriction
                (narrow-to-region (pos-bol) (pos-eol))
                (dolist (run runs) (emacsvox-rmail--copy-marks run)))))))))
  buffer)

(advice-add 'rmail-new-summary-1 :filter-return #'emacsvox-rmail--protect-summary)

(defun emacsvox-rmail--protect-updated-row (number)
  "Restore marks on the row Rmail just rewrote for NUMBER."
  (save-excursion
    ;; Without highlighting Rmail leaves point just after this row.
    (unless (= (rmail-summary-msg-number) number) (forward-line -1))
    (when (= (rmail-summary-msg-number) number)
      (save-restriction
        (narrow-to-region (pos-bol) (pos-eol))
        (emacsvox-rmail--protect-summary (current-buffer))))))

(advice-add 'rmail-summary-update-line :after #'emacsvox-rmail--protect-updated-row)

(defun emacsvox-rmail--row ()
  "Return the summary row at point, following Rmail at the end of the list."
  (save-excursion
    (when (eobp) (forward-line -1))
    (unless (eobp)
      (string-trim (emacsvox-aural-source-substring (pos-bol) (pos-eol))))))

(defun emacsvox-rmail--present-row (&optional boundary review)
  "Read the current row or BOUNDARY.  A REVIEW omits the movement sound."
  (let ((row (unless boundary (emacsvox-rmail--row))))
    (emacsvox-aural-submit
     (or row (and (> (buffer-size) 0) boundary) "No messages")
     :module 'rmail :occasion 'navigation
     :facts (if row '(:role message :events (focus-entered)) '(:events (operation-failed)))
     :compatibility-actions
     (and row (not review) (list (emacsvox-aural-compatibility-icon 'select-object))))))

(defconst emacsvox-rmail--summary-commands
  '(rmail-summary rmail-summary-by-regexp rmail-summary-by-labels
    rmail-summary-by-recipients rmail-summary-by-topic rmail-summary-by-senders
    rmail-summary-by-thread rmail-summary-invert))

(defun emacsvox-rmail--open-summary (original &rest args)
  "Report the selected row after ORIGINAL builds a summary with ARGS."
  (interactive #'emacsvox-rmail--read-filter)
  (if (not (cl-some #'ems-interactive-p emacsvox-rmail--summary-commands))
      (apply original args)
    (let* ((outer (bound-and-true-p emacsvox--message-presenter))
           (emacsvox--message-presenter
            (lambda (arguments text)
              (or (member text '("Computing summary lines..." "Computing summary lines...done"
                                 "No preceding message"))
                  (and outer (funcall outer arguments text))))))
      (prog1 (apply original args)
        (when (derived-mode-p 'rmail-summary-mode)
          (emacsvox-rmail--present-row))))))

(dolist (target emacsvox-rmail--summary-commands)
  (advice-add target :around #'emacsvox-rmail--open-summary))

(declare-function rmail-summary-msg-number "rmailsum" ())
(declare-function emacsvox--speak-scrolled-window "emacsvox-advice-windows" ())

(defun emacsvox-rmail--row-number ()
  "Return the number of the row Rmail will visit, or zero in an empty list."
  (save-excursion
    (when (eobp) (forward-line -1))
    (rmail-summary-msg-number)))

(defconst emacsvox-rmail--row-commands
  '(rmail-summary-next-msg rmail-summary-previous-msg
    rmail-summary-next-all rmail-summary-previous-all
    rmail-summary-first-message rmail-summary-last-message rmail-summary-goto-msg
    rmail-summary-next-same-subject rmail-summary-previous-same-subject
    rmail-summary-next-labeled-message rmail-summary-previous-labeled-message))

(defun emacsvox-rmail--move-row (original &rest args)
  "Read the row selected by ORIGINAL with ARGS before the message pane updates."
  (interactive #'emacsvox-rmail--read-filter)
  (if-let* ((command (cl-find-if #'ems-interactive-p emacsvox-rmail--row-commands)))
      (let* ((start (emacsvox-rmail--row-number))
             (outer (bound-and-true-p emacsvox--message-presenter))
             missing
             (emacsvox--message-presenter
              (lambda (arguments text)
                (or (and (derived-mode-p 'rmail-summary-mode)
                         (or (member text '("No preceding message" "No following message"))
                             (when (string-match-p "\\`Message [0-9]+ not found\\'" text)
                               (setq missing text))))
                    (and outer (funcall outer arguments text))))))
        (prog1 (apply original args)
          (let ((same (= start (emacsvox-rmail--row-number))))
            (emacsvox-rmail--present-row
             (or missing
                 (when (and same (memq command '(rmail-summary-next-msg
                                                 rmail-summary-previous-msg
                                                 rmail-summary-next-all
                                                 rmail-summary-previous-all)))
                   (emacsvox-rmail--edge command (car args))))
             same))))
    (apply original args)))

(dolist (target emacsvox-rmail--row-commands)
  (advice-add target :around #'emacsvox-rmail--move-row))

(defconst emacsvox-rmail--scroll-commands
  '(rmail-summary-scroll-msg-up rmail-summary-scroll-msg-down))

(defun emacsvox-rmail--scroll (original &rest args)
  "Read the page or message reached by ORIGINAL with ARGS from the summary."
  (if-let* ((command (cl-find-if #'ems-interactive-p emacsvox-rmail--scroll-commands)))
      (let* ((row (emacsvox-rmail--row-number))
             (window (get-buffer-window rmail-buffer))
             (start (and window (window-start window)))
             (offset (and window (window-vscroll window t))))
        (prog1 (apply original args)
          (cond ((/= row (emacsvox-rmail--row-number)) (emacsvox-rmail--present-row))
                ((not window) (emacsvox-rmail--read-edge))
                ((and (window-live-p window)
                      (or (/= start (window-start window))
                          (/= offset (window-vscroll window t))))
                 (with-selected-window window (emacsvox--speak-scrolled-window)))
                (t (emacsvox-rmail--present-row
                    (emacsvox-rmail--edge command (prefix-numeric-value (car args)))
                    t)))))
    (apply original args)))

(dolist (target emacsvox-rmail--scroll-commands)
  (advice-add target :around #'emacsvox-rmail--scroll))

;;;  delete and undelete messages

(defconst emacsvox-rmail--flag-commands
  '(rmail-delete-forward rmail-delete-backward
    rmail-delete-message rmail-undelete-previous-message))

(defvar emacsvox-rmail--flag-observer nil
  "Function to call after a deletion flag actually changes.")

(defun emacsvox-rmail--observe-flag (original number state)
  "Observe the flag ORIGINAL sets for NUMBER to STATE during a mark command."
  (if (not emacsvox-rmail--flag-observer)
      (funcall original number state)
    (let ((old (rmail-message-deleted-p number)))
      (prog1 (funcall original number state)
        (unless (eq old (rmail-message-deleted-p number))
          (funcall emacsvox-rmail--flag-observer number))))))

(advice-add 'rmail-set-message-deleted-p :around #'emacsvox-rmail--observe-flag)

(defun emacsvox-rmail--flag-result (start count title restore &optional first)
  "Report COUNT changes from START, naming TITLE for a single change.
RESTORE means that Rmail cleared deletion flags.  In a summary
FIRST identifies the first change, which can differ from START."
  (let* ((end (if first (emacsvox-rmail--row-number) rmail-current-message))
         (moved (/= start end))
         (change (cond ((> count 1)
                        (format "%d messages %s" count
                                (if restore "restored" "flagged for deletion")))
                       ((and first (/= first end))
                        (format "Message %d %s" first
                                (if restore "restored" "flagged for deletion")))
                       (first (concat (if restore "Restored " "Flagged for deletion ")
                                      (emacsvox-rmail--row)))
                       ((and moved restore) "Restored")
                       (t (concat (if restore "Restored " "Flagged for deletion ") title))))
         (destination (and moved
                           (if first
                               (when (or (> count 1) (/= first end)) (emacsvox-rmail--row))
                             (emacsvox-rmail--summary end)))))
    (emacsvox-aural-submit
     (if destination (concat change ". " destination) change)
     :module 'rmail :occasion 'state-change :facts '(:role message)
     :compatibility-actions
     (list (emacsvox-aural-compatibility-icon
            (if restore 'deselect-object 'mark-object))))))

(defun emacsvox-rmail--flag (original &rest args)
  "Report only changes made by ORIGINAL with ARGS in this folder."
  (if-let* ((command (cl-find-if #'ems-interactive-p emacsvox-rmail--flag-commands)))
      (let* ((folder rmail-buffer)
             (start rmail-current-message)
             (restore (eq command 'rmail-undelete-previous-message))
             (count 0)
             title
             ;; A repeated delete can visit the last message several times.
             ;; Capture its displayed subject before Rmail moves on.
             (emacsvox-rmail--flag-observer
              (lambda (number)
                (when (and (eq folder (current-buffer)) (= number rmail-current-message))
                  (when (= 1 (cl-incf count))
                    (setq title (or (nth 2 (emacsvox-rmail--fields))
                                    (format "message %d" number))))))))
        (prog1
            (condition-case err
                (emacsvox-rmail--run original args)
              (error
               (if (and restore (> count 0)
                        (equal err '(error "No previous deleted message")))
                   (error "%s, %d restored" (cadr err) count)
                 (signal (car err) (cdr err)))))
          (with-current-buffer folder
            (cond ((> count 0) (emacsvox-rmail--flag-result start count title restore))
                  ((or (/= start rmail-current-message) (zerop rmail-total-messages))
                   (emacsvox-rmail--present-current))
                  ((and (memq command '(rmail-delete-forward rmail-delete-backward))
                        (not (zerop (car args))))
                   (emacsvox-rmail--present-current
                    (emacsvox-rmail--edge command (car args))))))))
    (apply original args)))

(dolist (target emacsvox-rmail--flag-commands)
  (advice-add target :around #'emacsvox-rmail--flag))

(defconst emacsvox-rmail--summary-flags
  '(rmail-summary-delete-forward rmail-summary-delete-backward
    rmail-summary-undelete rmail-summary-undelete-many))

(defun emacsvox-rmail--flag-row (original &rest args)
  "Run ORIGINAL with ARGS on a summary row and count actual flag changes."
  (if-let* ((command (cl-find-if #'ems-interactive-p emacsvox-rmail--summary-flags)))
      (let* ((start (emacsvox-rmail--row-number))
             (folder rmail-buffer)
             (restore (memq command '(rmail-summary-undelete rmail-summary-undelete-many)))
             (count 0) first
             (emacsvox-rmail--flag-observer
              (lambda (number)
                (when (eq folder (current-buffer))
                  (cl-incf count)
                  (unless first (setq first number))))))
        ;; In an empty filtered list Rmail can still delete the message
        ;; left in the other window, even though there is no selected row.
        (if (zerop start)
            (progn (emacsvox-rmail--present-row) nil)
          (prog1 (apply original args)
            (cond (first (emacsvox-rmail--flag-result start count nil restore first))
                  ((/= start (emacsvox-rmail--row-number)) (emacsvox-rmail--present-row))
                  ((and (not restore) (not (zerop (car args))))
                   (emacsvox-rmail--present-row
                    (emacsvox-rmail--edge command (car args))))))))
    (apply original args)))

(dolist (target emacsvox-rmail--summary-flags)
  (advice-add target :around #'emacsvox-rmail--flag-row))

;;;   expunging and saving

(defconst emacsvox-rmail--expunge-commands
  '(rmail-expunge rmail-only-expunge rmail-expunge-and-save
    rmail-summary-expunge rmail-summary-expunge-and-save))

(defun emacsvox-rmail--expunge-result (count saved)
  "Report COUNT messages removed from the folder and a confirmed write if SAVED."
  (if (> count 0)
      (let ((destination (if (derived-mode-p 'rmail-summary-mode)
                             (emacsvox-rmail--row)
                           (emacsvox-rmail--summary rmail-current-message))))
        (emacsvox-aural-submit
         (concat (if (= count 1) "1 message expunged" (format "%d messages expunged" count))
                 ". " (or destination "No messages"))
         :module 'rmail :occasion 'state-change :facts '(:role message)
         :compatibility-actions
         (delq nil (list (emacsvox-aural-compatibility-icon 'delete-object)
                         (and saved (emacsvox-aural-compatibility-icon 'save-object))))))
    (when saved (emacsvox-icon 'save-object))))

(defun emacsvox-rmail--expunge (original &rest args)
  "Report only removals and writes completed by ORIGINAL with ARGS."
  (if (not (cl-some #'ems-interactive-p emacsvox-rmail--expunge-commands))
      (apply original args)
    (let* ((folder rmail-buffer)
           (before (buffer-local-value 'rmail-total-messages folder))
           (outer (bound-and-true-p emacsvox--message-presenter))
           (emacsvox--message-presenter
            (lambda (arguments text)
              (or (and (or (eq (current-buffer) folder)
                           (derived-mode-p 'rmail-summary-mode))
                       (or (member text '("Computing summary lines..."
                                          "Computing summary lines...done"
                                          "Expunging deleted messages..."
                                          "Expunging deleted messages...done"
                                          "No previous message" "No preceding message"
                                          "No mail."))
                           (string-prefix-p "Saving file " text)))
                  (and outer (funcall outer arguments text)))))
           saved
           (observe (lambda () (setq saved t))))
      ;; Declining to expunge still allows Rmail to save pending changes.
      (unwind-protect
          (progn
            (with-current-buffer folder (add-hook 'after-save-hook observe nil t))
            (prog1 (apply original args)
              (emacsvox-rmail--expunge-result
               (- before (buffer-local-value 'rmail-total-messages folder)) saved)))
        (when (buffer-live-p folder)
          (with-current-buffer folder (remove-hook 'after-save-hook observe t)))))))

(dolist (target emacsvox-rmail--expunge-commands)
  (advice-add target :around #'emacsvox-rmail--expunge))

;;;   message labels and headers

(defconst emacsvox-rmail--label-commands
  '(rmail-add-label rmail-kill-label rmail-summary-add-label rmail-summary-kill-label))

(defun emacsvox-rmail--label-change (original label)
  "Report a change only if ORIGINAL actually changed LABEL."
  (if-let* ((command (cl-find-if #'ems-interactive-p emacsvox-rmail--label-commands)))
      (cond
       ;; The label "deleted" also sets the deletion flag.
       ((and (derived-mode-p 'rmail-summary-mode) (zerop (emacsvox-rmail--row-number)))
        (emacsvox-rmail--present-row)
        nil)
       (t
        (let* ((folder rmail-buffer)
               (number (buffer-local-value 'rmail-current-message folder))
               (before (with-current-buffer folder
                         (when (> number 0) (rmail-get-labels number)))))
          (prog1 (funcall original label)
            (when (and before
                       (not (equal before (with-current-buffer folder
                                            (rmail-get-labels number)))))
              (let* ((added (memq command '(rmail-add-label rmail-summary-add-label)))
                     (name (if (symbolp label) (copy-sequence (symbol-name label)) label)))
                (when (symbolp label) (emacsvox-rmail--mark-label label 0 name))
                (emacsvox-aural-submit
                 (concat (if added "Added " "Removed ") name)
                 :module 'rmail :occasion 'state-change :facts '(:role message)
                 :compatibility-actions
                 (list (emacsvox-aural-compatibility-icon
                        (if added 'mark-object 'deselect-object))))))))))
    (funcall original label)))

(dolist (target emacsvox-rmail--label-commands)
  (advice-add target :around #'emacsvox-rmail--label-change))

(declare-function rmail-msg-is-pruned "rmail" ())

(defun emacsvox-rmail--toggle-header (original &rest args)
  "Announce the actual header style after ORIGINAL runs with ARGS."
  (if (not (or (ems-interactive-p 'rmail-toggle-header)
               (ems-interactive-p 'rmail-summary-toggle-header)))
      (apply original args)
    (let* ((folder rmail-buffer)
           (before (with-current-buffer folder (rmail-msg-is-pruned))))
      (prog1 (apply original args)
        (with-current-buffer folder
          (let ((normal (rmail-msg-is-pruned)))
            (when (and (> rmail-total-messages 0) (not (eq before normal)))
              (emacsvox-aural-submit
               (if normal "Normal headers" "Full headers")
               :module 'rmail :occasion 'state-change :facts '(:role message)
               :compatibility-actions
               (list (emacsvox-aural-compatibility-icon (if normal 'off 'on)))))))))))

(dolist (target '(rmail-toggle-header rmail-summary-toggle-header))
  (advice-add target :around #'emacsvox-rmail--toggle-header))

;;;   Additional interactive commands

(defun emacsvox-rmail-summarize-current-message ()
  "Summarize current message"
  (interactive)
  (emacsvox-rmail-summarize-message rmail-current-message))

(defun emacsvox-rmail-speak-current-message-labels ()
  "Speak labels of current message"
  (interactive)
  (let ((labels (when (and (integerp rmail-current-message) (> rmail-current-message 0))
                  (string-trim (rmail-get-labels)))))
    (tts-speak (cond ((not labels) "No messages")
                     ((string-empty-p labels) "No labels")
                     (t (concat "Labels are " labels))))))

;;;   key bindings
(when (and (boundp 'rmail-mode-map) (keymapp rmail-mode-map))  
  (cl-declaim (special rmail-mode-map))
  (define-key rmail-mode-map "\C-m" 'emacsvox-rmail-summarize-current-message)
  (define-key rmail-mode-map "L"
              'emacsvox-rmail-speak-current-message-labels))

(provide  'emacsvox-rmail)

;;; emacsvox-rmail.el ends here

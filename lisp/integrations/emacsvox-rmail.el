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

(emacsvox-rmail--define-advice rmail-expunge-and-save :after
  (emacsvox-icon 'save-object))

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
                                 rmail-next-same-subject rmail-delete-forward))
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
  "Keep marks on an Rmail pattern entered through ORIGINAL with PROMPT and ARGS."
  (if (not (and (stringp prompt)
                (or (string-prefix-p "Rmail search (regexp" prompt)
                    (string-prefix-p "Reverse Rmail search (regexp" prompt))
                (derived-mode-p 'rmail-mode 'rmail-summary-mode)))
      (apply original prompt args)
    (emacsvox-replace--read-template
     (lambda () (emacsvox-replace--mark-template (apply original prompt args))))))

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

(defun emacsvox-rmail--flag-result (start count title restore)
  "Report COUNT changes from START, naming TITLE for a single change.
RESTORE means that Rmail cleared deletion flags."
  (let* ((moved (/= start rmail-current-message))
         (change (cond ((> count 1)
                        (format "%d messages %s" count
                                (if restore "restored" "flagged for deletion")))
                       ((and moved restore) "Restored")
                       (t (concat (if restore "Restored " "Flagged for deletion ") title))))
         (destination (and moved (emacsvox-rmail--summary rmail-current-message))))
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

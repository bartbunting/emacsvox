;;; emacsvox-terminal-result-review.el --- Read and browse shell replies  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Emacsvox contributors
;; Maintainer: Emacsvox contributors
;; Keywords: accessibility, terminals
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
;;
;; Speak one result or freeze the current shell's recent results in
;; chronological order.  Ordinary incremental search can cross results.
;; Only explicit review formats the rows or creates a history buffer.

;;; Code:

(require 'emacsvox-terminal-review)
(require 'emacsvox-terminal-results)
(eval-when-compile (require 'cl-lib))

(defvar-local emacsvox-terminal-review--entries nil
  "Vector of (HEADING . RESULT) pairs in reading order for this browser.")

(defvar-local emacsvox-terminal-review--screen-window nil
  "Window borrowed from frozen screen review, if any.")

(defconst emacsvox-terminal-review--gap "Some output was missed"
  "Mark a break between observed lines of a command result.")

(defun emacsvox-terminal-review--result-description (result &optional heading text)
  "Qualify HEADING or TEXT with the limits of RESULT.  Omit exit status."
  (let ((rows (plist-get result :rows)))
    (string-join
     (delq nil
           (list heading
                 (when (plist-get result :truncated) "Earlier output omitted")
                 ;; A short reading may end before the gap.  In the browser
                 ;; announce it when landing on the first surviving row.
                 (when (and (memq nil rows) (or (car rows) (cdr rows))
                            (not (and text (string-search emacsvox-terminal-review--gap text))))
                   "Incomplete output")
                 (when (plist-get result :running) "No final prompt detected yet")
                 text))
     ". ")))

(defun emacsvox-terminal-review--result-lines (result)
  "Return review lines for RESULT, marking each gap in place."
  (if-let* ((rows (plist-get result :rows)))
      (mapcar (lambda (row) (or row emacsvox-terminal-review--gap)) rows)
    (list (if (plist-get result :running) "No complete lines yet" "No command output"))))

(defun emacsvox-terminal-review--speak-result (result)
  "Read RESULT within the usual terminal review limits."
  (emacsvox-terminal--submit-review
   (emacsvox-terminal-review--result-description
    result nil (or (emacsvox-terminal--bounded-review-output
                    (emacsvox-terminal-review--result-lines result))
                   "Blank output"))
   'output-navigation))

(defun emacsvox-terminal-review--result-index ()
  "Find the result containing point, even after a search."
  (unless (and (derived-mode-p 'emacsvox-terminal-output-review-mode) emacsvox-terminal-review--entries)
    (user-error "Open command output review first"))
  (let ((index (1- (length emacsvox-terminal-review--entries))))
    (while (and (> index 0) (< (point) (car (aref emacsvox-terminal-review--entries index))))
      (cl-decf index))
    index))

(defun emacsvox-terminal-review--goto-result (index)
  "Move to the first line of result INDEX and describe the destination."
  (let* ((entry (aref emacsvox-terminal-review--entries index))
         (rows (plist-get (cdr entry) :rows))
         (heading (progn (goto-char (car entry))
                         (buffer-substring-no-properties (point) (pos-eol)))))
    (forward-line (if (and (not (car rows)) (cdr rows)) 2 1))
    (concat heading ". "
            (or (emacsvox-terminal--bounded-review-output
                 (list (buffer-substring-no-properties (point) (pos-eol))))
                "Blank"))))

(defun emacsvox-terminal-review--move-result (step)
  "Move STEP results and speak the first line, leaving point at either limit."
  (let ((destination (emacsvox-terminal--review-destination
                      (+ (emacsvox-terminal-review--result-index) step)
                      (length emacsvox-terminal-review--entries))))
    (emacsvox-terminal--submit
     (pcase (cdr destination)
       (:first "Oldest result")
       (:last "Newest result")
       (_ (emacsvox-terminal-review--goto-result (car destination))))
     (emacsvox-terminal--review-facts 'output-navigation) 'inspection
     nil 'replaceable emacsvox-terminal-review--navigation-delivery-key)))

(defun emacsvox-terminal-previous-result ()
  "Move to the previous command result in output review."
  (interactive)
  (emacsvox-terminal-review--move-result -1))

(defun emacsvox-terminal-next-result ()
  "Move to the next command result in output review."
  (interactive)
  (emacsvox-terminal-review--move-result 1))

(defun emacsvox-terminal-quit-output-review ()
  "Close the command output browser and return to the previous buffer."
  (interactive)
  (unless (derived-mode-p 'emacsvox-terminal-output-review-mode)
    (user-error "Open command output review first"))
  (emacsvox-terminal--submit
   "Output review closed"
   (emacsvox-terminal--facts 'command-interaction 'operation-completed)
   'state-change 'close-object 'urgent)
  ;; Only the frozen screen owns the return path in a borrowed window.
  ;; On Emacs 30 quitting that window here would discard its history.
  (if (eq emacsvox-terminal-review--screen-window (selected-window))
      (kill-buffer (current-buffer))
    (quit-window t)))

(defvar emacsvox-terminal-output-review-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "M-p") #'emacsvox-terminal-previous-result)
    (define-key map (kbd "M-n") #'emacsvox-terminal-next-result)
    (define-key map (kbd "q") #'emacsvox-terminal-quit-output-review)
    map)
  "Keymap for browsing recent output from a single shell.")

(define-derived-mode emacsvox-terminal-output-review-mode special-mode "Terminal Output"
  "Read a frozen copy of recent output from one shell.
Move between results with M-p and M-n.  Search across results with
C-s and C-r.  C-e q o reads the result at point.  Type q to return."
  (setq-local emacsvox-aural-module 'eat
              emacsvox-aural-source-transform-function #'emacsvox-terminal--speech-text)
  (buffer-disable-undo)
  (add-hook 'kill-buffer-hook #'emacsvox-terminal-review--forget-source nil t))

(defun emacsvox-terminal-review--render-results (results)
  "Write the newest-first list RESULTS in chronological order."
  (let ((inhibit-read-only t)
        (inhibit-modification-hooks t)
        (count (length results)))
    (erase-buffer)
    (setq emacsvox-terminal-review--entries (make-vector count nil))
    (cl-loop for result in (reverse results)
             for index from 0 do
             (aset emacsvox-terminal-review--entries index (cons (point) result))
             (let ((heading (format "Result %d of %d" (1+ index) count)))
               (insert (propertize (emacsvox-terminal-review--result-description result heading)
                                   'face 'bold) "\n"))
             (dolist (line (emacsvox-terminal-review--result-lines result)) (insert line "\n")))
    (set-buffer-modified-p nil)
    (emacsvox-terminal-review--goto-result (1- count))))

(defun emacsvox-terminal-review--browse-results (source results)
  "Open the frozen RESULTS belonging to terminal SOURCE."
  (unless (buffer-live-p source)
    (user-error "The terminal session has ended"))
  (let* ((buffer (with-current-buffer source (emacsvox-terminal--review-buffer-for-source 'output)))
         (key (with-current-buffer source (emacsvox-terminal--delivery-key 'review-navigation)))
         (description
          (with-current-buffer buffer
            (emacsvox-terminal-output-review-mode)
            (emacsvox-terminal-review--attach source key)
            (emacsvox-terminal-review--render-results results))))
    ;; Displaying another temporary buffer here would replace the
    ;; frozen screen's return window.  Keep its quit history intact.
    (if (and (derived-mode-p 'emacsvox-eat-review-mode)
             (eq (current-buffer) (window-buffer))
             (not (window-dedicated-p)))
        (progn
          (set-window-buffer nil buffer)
          (set-buffer buffer)
          (setq-local emacsvox-terminal-review--screen-window (selected-window)))
      (pop-to-buffer-same-window buffer))
    (emacsvox-terminal--submit
     (concat "Output review. " description)
     (emacsvox-terminal--facts 'command-interaction 'operation-started)
     'state-change 'open-object 'urgent)
    buffer))

(defun emacsvox-terminal-review-output (&optional browse)
  "Read the latest command output for this shell or recognised pane.
With a prefix argument BROWSE, open a read-only copy of recent results.
Use M-p and M-n to move between results, C-s and C-r to search, and q
to return.  In output review read the result at point.  In frozen
screen review use the results saved with that screen."
  (interactive "P")
  (if (derived-mode-p 'emacsvox-terminal-output-review-mode)
      (emacsvox-terminal-review--speak-result
       (cdr (aref emacsvox-terminal-review--entries (emacsvox-terminal-review--result-index))))
    (let* ((frozen (derived-mode-p 'emacsvox-eat-review-mode))
           (source (if frozen emacsvox-terminal-review--source-buffer (current-buffer)))
           (results (if frozen emacsvox-terminal-review--results
                      (emacsvox-terminal--ensure-review-context
                       (lambda () (emacsvox-terminal--result-views (not browse))) t))))
      (cond
       ((not results)
        (emacsvox-terminal--submit-review "No command output recorded here" 'output-navigation))
       (browse (emacsvox-terminal-review--browse-results source results))
       (t (emacsvox-terminal-review--speak-result (car results)))))))

(provide 'emacsvox-terminal-result-review)
;;; emacsvox-terminal-result-review.el ends here

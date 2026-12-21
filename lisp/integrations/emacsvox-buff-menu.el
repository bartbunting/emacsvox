;;; emacsvox-buff-menu.el --- Speech enable buff -*- lexical-binding: t; -*-

;; Copyright (c) 1995 -- 2024, T. V. Raman
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, Speak, Spoken Output, buff-menu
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
;; Speech-enable buffer-menus.
;;; Code:

;;   Required modules:

;;; Code:

(require 'emacsvox-preamble)
(require 'emacsvox-aural-provider-workflows)
(require 'emacsvox-aural-submission)

;;;  voice personalities
(voice-setup-add-map
 '(
   (buffer-menu-buffer voice-bolden)
   ))

;;;   list buffers

(declare-function emacsvox--protect-buffer-name "emacsvox-advice-input")
(declare-function emacsvox-speak--format-status "emacsvox-speak-status")

(defun emacsvox-buff-menu--protect-name (name)
  "Keep the displayed NAME and its mouse properties with any title masks."
  (if (fboundp 'emacsvox--protect-buffer-name)
      (emacsvox--protect-buffer-name name)
    name))

(advice-add 'Buffer-menu--pretty-name :filter-return #'emacsvox-buff-menu--protect-name)

(defun emacsvox-buff-menu--notice (text &optional icon)
  "Read TEXT for a Buffer Menu boundary or result, with optional ICON."
  (emacsvox-aural-submit
   text :module 'buff-menu :occasion 'navigation
   :compatibility-actions
   (when icon (list (emacsvox-aural-compatibility-icon icon)))))

(defun emacsvox-buff-menu--boundary ()
  "Return a boundary for an empty list or the space beyond its rows."
  (unless (Buffer-menu-buffer)
    (cond ((not (text-property-not-all (point-min) (point-max)
                                       'tabulated-list-id nil))
           "No buffers")
          ((eobp) "Last buffer")
          ((not (text-property-not-all (point-min) (point)
                                       'tabulated-list-id nil))
           "First buffer"))))

(defun emacsvox-list-buffers-speak-name ()
  "Speak the name of the buffer on this line"
  (interactive)
  (unless (eq major-mode 'Buffer-menu-mode)
    (user-error "This command can be used only in buffer menus"))
  (if-let* ((boundary (emacsvox-buff-menu--boundary)))
      (emacsvox-buff-menu--notice boundary)
    (let ((buffer (Buffer-menu-buffer t)))
      (emacsvox-aural-submit
       (emacsvox-aural--feedback-buffer-name buffer) :module 'buff-menu :occasion 'inspection
       :facts (emacsvox-aural--buffer-entry-facts buffer)))))

(defun emacsvox-buff-menu--present-row (&optional icon phase label)
  "Read optional LABEL and the target summary with ICON in PHASE."
  (when-let* ((buffer (Buffer-menu-buffer))
              (facts (emacsvox-aural--buffer-entry-facts buffer))
              (summary
               (with-current-buffer buffer
                 (let ((file (or buffer-file-name (bound-and-true-p list-buffers-directory))))
                   (format "%s, a %s%s buffer%s with size %s"
                           (emacsvox-aural--feedback-buffer-name)
                           (if buffer-read-only "read-only " "")
                           (if (and noninteractive (stringp mode-name))
                               mode-name
                             (emacsvox-speak--format-status mode-name))
                           (if file (format " visiting %s" file) "")
                           (buffer-size))))))
    (emacsvox-aural-submit
     (if label (concat label ". " summary) summary)
     :module 'buff-menu :occasion 'navigation :facts facts
     :compatibility-actions
     (append
      (when icon (list (emacsvox-aural-compatibility-icon icon phase)))
      (when (and (memq 'modified (plist-get facts :states))
                 (not (eq icon 'modified-object)))
        (list (emacsvox-aural-compatibility-icon 'modified-object)))))))

(defun emacsvox-list-buffers-speak-buffer-line ()
  "Speak information about this buffer"
  (interactive)
  (unless (eq major-mode 'Buffer-menu-mode)
    (user-error "This command can be used only in buffer menus"))
  (if-let* ((boundary (emacsvox-buff-menu--boundary)))
      (emacsvox-buff-menu--notice boundary)
    (emacsvox-buff-menu--present-row)))

(defun emacsvox-buff-menu--move (count)
  "Keep the normal line motion and identify the result of moving COUNT lines."
  (let ((start (pos-bol)))
    (forward-line count)
    (cond
     ((and (/= count 0) (= start (pos-bol)) (Buffer-menu-buffer))
      (emacsvox-buff-menu--notice (if (< count 0) "First buffer" "Last buffer")))
     ((Buffer-menu-buffer) (emacsvox-list-buffers-speak-buffer-line))
     (t (if-let* ((boundary (emacsvox-buff-menu--boundary)))
            (emacsvox-buff-menu--notice boundary)
          (emacsvox-speak-line))))))

(defun emacsvox-list-buffers-next-line (count)
  "Speech enabled buffer menu navigation"
  (interactive "p")
  (emacsvox-buff-menu--move count))

(defun emacsvox-list-buffers-previous-line (count)
  "Speech enabled buffer menu navigation"
  (interactive "p")
  (emacsvox-buff-menu--move (- count)))

(define-key Buffer-menu-mode-map "," #'emacsvox-list-buffers-speak-name)
(define-key Buffer-menu-mode-map "l" #'emacsvox-list-buffers-speak-buffer-line)
(define-key Buffer-menu-mode-map "n" #'emacsvox-list-buffers-next-line)
(define-key Buffer-menu-mode-map "p" #'emacsvox-list-buffers-previous-line)

(defun emacsvox-buff-menu--open ()
  "Announce the selected row or the empty Buffer Menu."
  (when (eq major-mode 'Buffer-menu-mode)
    (if (Buffer-menu-buffer)
        (emacsvox-buff-menu--present-row 'open-object)
      (emacsvox-buff-menu--notice
       (or (emacsvox-buff-menu--boundary)
           (buffer-substring (pos-bol) (pos-eol))) 'open-object))))

(defun emacsvox-buff-menu--display (original &rest args)
  "Let ORIGINAL display the menu and its hint, then read the destination."
  (if (not (or (ems-interactive-p 'buffer-menu)
               (ems-interactive-p 'buffer-menu-other-window)))
      (apply original args)
    (prog1 (let ((emacsvox-speak-messages nil)) (apply original args))
      (emacsvox-buff-menu--open))))

(advice-add 'buffer-menu :around #'emacsvox-buff-menu--display)
(advice-add 'buffer-menu-other-window :around #'emacsvox-buff-menu--display)

(declare-function emacsvox--present-displayed-window "emacsvox-advice-windows")

(defun emacsvox--advice-list-buffers-filter-return (window)
  "Select and read the Buffer Menu when Emacs returned a live WINDOW."
  (when (ems-interactive-p 'list-buffers)
    (if (not (window-live-p window))
        (emacsvox--present-displayed-window window 'buff-menu)
      (select-window window)
      (when (Buffer-menu-buffer) (tabulated-list-next-column 3))
      (emacsvox-buff-menu--open)))
  window)

(advice-add
 'list-buffers :filter-return
 #'emacsvox--advice-list-buffers-filter-return
 '((name . emacsvox--advice-list-buffers-filter-return)))

(defmacro emacsvox-buff-menu--define-advice (target where &rest body)
  "Define direct WHERE advice for interactive Buffer Menu TARGET."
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

;;;   buffer manipulation commands 

(emacsvox-buff-menu--define-advice Buffer-menu-bury :after
  (emacsvox-buff-menu--present-row 'select-object))

(defun emacsvox-buff-menu--marks (entry)
  "Read pending display, deletion and save marks from ENTRY."
  (let ((flag (string-to-char (aref entry 0))))
    (cons (and (memq flag (list Buffer-menu-marker-char Buffer-menu-del-char)) flag)
          (equal (aref entry 2) "S"))))

(defun emacsvox-buff-menu--mark (original &rest args)
  "Report marks changed by ORIGINAL before reading the resulting row."
  (let ((action
         (cond ((ems-interactive-p 'Buffer-menu-save) 'save)
               ((ems-interactive-p 'Buffer-menu-mark) 'mark)
               ((or (ems-interactive-p 'Buffer-menu-delete)
                    (ems-interactive-p 'Buffer-menu-delete-backwards)) 'delete)
               ((or (ems-interactive-p 'Buffer-menu-unmark)
                    (ems-interactive-p 'Buffer-menu-backup-unmark)
                    (ems-interactive-p 'Buffer-menu-unmark-all)
                    (ems-interactive-p 'Buffer-menu-unmark-all-buffers)) 'unmark))))
    (if (not action) (apply original args)
      ;; Tabulated List edits each column before updating its entry vector.
      ;; Capture just the touched rows, once even when both flags change.
      (let* ((source (current-buffer))
             (start (pos-bol))
             (entries (make-hash-table :test #'eq))
             (observe
              (lambda (beg end)
                (when (and (eq (current-buffer) source) (< beg end))
                  (when-let* ((entry (tabulated-list-get-entry beg))
                              (buffer (tabulated-list-get-id beg)))
                    (unless (gethash entry entries)
                      (puthash entry (cons buffer (emacsvox-buff-menu--marks entry))
                               entries))))))
             (result (let ((before-change-functions
                            (cons observe before-change-functions)))
                       (apply original args)))
             changed)
        (maphash (lambda (entry old)
                   (unless (equal (cdr old) (emacsvox-buff-menu--marks entry))
                     (push (car old) changed)))
                 entries)
        (let* ((moved (/= start (pos-bol)))
               (target (and moved (Buffer-menu-buffer)))
               (label (emacsvox-aural--buffer-mark-label action changed target))
               (icon (when changed (if (eq action 'unmark) 'deselect-object 'mark-object))))
          (if target
              (emacsvox-buff-menu--present-row icon nil label)
            (when-let* ((text (string-join
                               (delq nil (list label (and moved (emacsvox-buff-menu--boundary))))
                               ". "))
                        ((not (string-empty-p text))))
              (emacsvox-buff-menu--notice text icon))))
        result))))

(dolist (command '(Buffer-menu-delete-backwards Buffer-menu-delete Buffer-menu-mark
                   Buffer-menu-save Buffer-menu-unmark Buffer-menu-backup-unmark
                   Buffer-menu-unmark-all Buffer-menu-unmark-all-buffers))
  (advice-add command :around #'emacsvox-buff-menu--mark))

(emacsvox-buff-menu--define-advice Buffer-menu-select :after
  (emacsvox-icon 'select-object)
  (emacsvox-speak-mode-line))

(defvar emacsvox--batch-save-observer)

(defun emacsvox-buff-menu--execute (original &rest args)
  "Count completed writes and closed buffers when ORIGINAL runs with ARGS."
  (if (not (ems-interactive-p 'Buffer-menu-execute)) (apply original args)
    (let* ((menu (current-buffer))
           saves deletions saved
           (emacsvox--batch-save-observer
            (lambda ()
              (when (memq (current-buffer) saves)
                (cl-pushnew (current-buffer) saved)))))
      ;; An entry can request both operations.  Save hooks can modify a
      ;; buffer again and a query function can refuse a close.
      (save-excursion
        (Buffer-menu-beginning)
        (while (not (eobp))
          (when-let* ((target (Buffer-menu-buffer))
                      (entry (tabulated-list-get-entry)))
            (when (equal (aref entry 2) "S") (push target saves))
            (when (and (eq (char-after) ?D) (not (eq target menu)))
              (push target deletions)))
          (forward-line)))
      (prog1 (apply original args)
        (let* ((open (cl-count-if #'buffer-live-p deletions))
               (closed (- (length deletions) open))
               (changed (or saved (> closed 0))))
          (emacsvox-aural-submit
           (concat (format "%d saved, %d closed" (length saved) closed)
                   (when (> open 0) (format ", %d still open" open)))
           :module 'buff-menu :occasion 'state-change
           :facts (and changed '(:events (operation-completed)))
           :compatibility-actions
           (when changed (list (emacsvox-aural-compatibility-icon 'task-done)))))))))

(advice-add 'Buffer-menu-execute :around #'emacsvox-buff-menu--execute)

(emacsvox-buff-menu--define-advice Buffer-menu-toggle-read-only :after
  (emacsvox-list-buffers-speak-buffer-line))

(defun emacsvox--advice-Buffer-menu-not-modified-after
    (arg &rest _)
  "Report whether `Buffer-menu-not-modified' marked the buffer modified."
  (when (ems-interactive-p 'Buffer-menu-not-modified)
    (emacsvox-buff-menu--present-row
     (if arg 'modified-object 'unmodified-object) 'after)))

(advice-add
 'Buffer-menu-not-modified :after
 #'emacsvox--advice-Buffer-menu-not-modified-after
 '((name . emacsvox--advice-Buffer-menu-not-modified-after)))

(emacsvox-buff-menu--define-advice Buffer-menu-visit-tags-table :before
  (message "Visiting tags table on current line"))

(defun emacsvox--advice-buffer-menu-quit-window-around
    (original &rest arguments)
  "Call ORIGINAL and report an interactive quit from Buffer Menu."
  (let ((interactive-p (and (eq major-mode 'Buffer-menu-mode)
                            (ems-interactive-p 'quit-window))))
    (prog1 (apply original arguments)
      (when interactive-p
        (emacsvox-speak--destination 'close-object)))))

(advice-add
 'quit-window :around
 #'emacsvox--advice-buffer-menu-quit-window-around
 '((name . emacsvox-buffer-menu)))

;;;   display buffers 

(dolist
    (target
     '(Buffer-menu-1-window
       Buffer-menu-2-window
       Buffer-menu-this-window))
  (eval
   `(emacsvox-buff-menu--define-advice ,target :after
      (emacsvox-speak-mode-line)
      (emacsvox-icon 'select-object))))

(emacsvox-buff-menu--define-advice Buffer-menu-other-window :after
  (emacsvox-icon 'open-object)
  (emacsvox-speak-mode-line))

(provide 'emacsvox-buff-menu)

;;; emacsvox-buff-menu.el ends here

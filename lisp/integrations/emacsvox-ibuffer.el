;;; emacsvox-ibuffer.el --- speech-enable ibuffer -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman<tv.raman.tv@gmail.com>
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, Audio Desktop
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

;; speech-enable ibuffer.el
;; this is an alternative to buffer-menu
;;; Code:

;;; Dependencies and declarations:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-input-protection)
(require 'emacsvox-aural-provider-workflows)
(require 'emacsvox-aural-submission)
(require 'ibuffer)
(require 'ibuf-ext)

;;;  helpers 

(declare-function emacsvox-speak--present-physical-line "emacsvox-speak")

(defun emacsvox-ibuffer--name (buffer label &optional file)
  "Keep BUFFER's title marks on its printed LABEL before clipping.
For a FILE label, match the final component and leave the directory alone."
  (when (buffer-live-p buffer)
    (let* ((name (buffer-name buffer))
           (source (emacsvox--protect-buffer-name name)))
      (unless (eq source name)
        ;; The standard name column prints a newline as ^J.
        (let ((display (if file source (string-replace "\n" "^J" source))))
          (when (equal display (if file (file-name-nondirectory label) label))
            (let ((offset (- (length label) (length display))))
              (setq label (copy-sequence label))
              (pcase-dolist (`(,start ,end ,props) (object-intervals display))
                (when-let* ((kind (plist-get props 'emacsvox-aural--password-source)))
                  (put-text-property (+ offset start) (+ offset end)
                                     'emacsvox-aural--password-source kind label)))))))))
  label)

(defun emacsvox-ibuffer--filename-column (original buffer mark)
  "Retain marks before Ibuffer clips the filename column for BUFFER and MARK."
  (emacsvox-ibuffer--name buffer (funcall original buffer mark) t))

(advice-add 'ibuffer-make-column-filename :around
            #'emacsvox-ibuffer--filename-column '((name . emacsvox)))

(defun emacsvox-ibuffer--compile-format (original format)
  "Have ORIGINAL keep title masks when compiling the name column of FORMAT.
Ibuffer inlines the column expression in each formatter.  The formatter
can then shorten the printed name from either end."
  (if-let* ((entry (assq 'ibuffer-make-column-name ibuffer-inline-columns)))
      (let ((ibuffer-inline-columns
             (cons `(ibuffer-make-column-name (emacsvox-ibuffer--name buffer ,(cadr entry)))
                   ibuffer-inline-columns)))
        (funcall original format))
    (funcall original format)))

(advice-add 'ibuffer-compile-format :around #'emacsvox-ibuffer--compile-format
            '((name . emacsvox)))

(defun emacsvox-ibuffer--present-row (&optional icon phase lead-in)
  "Read LEAD-IN and the printed row with optional ICON in PHASE."
  (let* ((buffer (ibuffer-current-buffer))
         (emacsvox-aural-submission-module 'ibuffer)
         (emacsvox-aural-submission-occasion 'navigation)
         (emacsvox-aural-submission-facts
          (when (buffer-live-p buffer)
            (emacsvox-aural--buffer-entry-facts buffer))))
    (emacsvox-speak--present-physical-line
     nil (when icon (list (emacsvox-aural-compatibility-icon icon phase)))
     nil nil lead-in)))

(defun emacsvox-ibuffer-speak-buffer-line ()
  "Speak information about this buffer"
  (interactive)
  
  (unless (eq major-mode 'ibuffer-mode)
    (error "This command can only be used in buffer menus"))
  (emacsvox-ibuffer--present-row))

;;;  summarizers

(defun emacsvox-ibuffer-summarize-line ()
  "Summarize current line."
  (emacsvox-ibuffer--present-row))

;;;  speech enable interactive commands 

(defvar emacsvox--message-presenter)

(defun emacsvox-ibuffer--setup (original &rest arguments)
  "Keep routine setup messages from interrupting an explicit list reading.
Run ORIGINAL with ARGUMENTS, leaving warnings and hook messages alone."
  (if (not (memq ems--interactive-fn-name
                 '(ibuffer ibuffer-list-buffers ibuffer-other-window ibuffer-jump
                   project-list-buffers projectile-ibuffer)))
      (apply original arguments)
    (let* ((outer (bound-and-true-p emacsvox--message-presenter))
           (emacsvox--message-presenter
            (lambda (args text)
              (or (and outer (funcall outer args text))
                  (and (derived-mode-p 'ibuffer-mode)
                       (stringp text)
                       (or (member text '("Updating buffer list..." "Updating buffer list...done"
                                          "Formats have changed, recompiling..."
                                          "Formats have changed, recompiling...done"))
                           (and (string-prefix-p "Commands: " text)
                                (string-suffix-p " for help" text))))))))
      (apply original arguments))))

(advice-add 'ibuffer :around #'emacsvox-ibuffer--setup
            '((name . emacsvox-ibuffer-setup)))

(defun emacsvox-ibuffer--opened (target)
  "Read the list displayed by TARGET, preserving the selected window."
  (when-let* ((window (if (eq target 'ibuffer-list-buffers)
                          (get-buffer-window "*Ibuffer*" 0)
                        (selected-window))))
    (with-selected-window window
      (if (and (eq target 'ibuffer-jump) (ibuffer-current-buffer))
          (emacsvox-ibuffer--present-row 'open-object)
        (let ((emacsvox-aural-submission-module 'ibuffer))
          (emacsvox-speak--destination 'open-object 'all))))))

(cl-loop
 for target in
 '(ibuffer ibuffer-other-window ibuffer-list-buffers ibuffer-jump ibuffer-customize)
 for function = (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(progn
     (defun ,function (&rest _)
       "Cue and speak after opening an Ibuffer-related display."
       (when (ems-interactive-p ',target)
         (emacsvox-ibuffer--opened ',target)))
     (advice-add
      ',target :after #',function '((name . emacsvox))))))

(defun emacsvox--advice-ibuffer-update-after (&rest _)
  "Cue after an interactive Ibuffer refresh."
  (when (ems-interactive-p 'ibuffer-update)
    (emacsvox-icon 'modified-object)))

(advice-add
 'ibuffer-update :after #'emacsvox--advice-ibuffer-update-after
 '((name . emacsvox)))

(defun emacsvox--advice-ibuffer-bury-buffer-around
    (original &rest arguments)
  "Call ORIGINAL once, then report the buried buffer when interactive."
  (let ((buffer (ibuffer-current-buffer t))
        (interactive-p (ems-interactive-p 'ibuffer-bury-buffer)))
    (let ((result (apply original arguments)))
      (when interactive-p
        (emacsvox-icon 'select-object)
        (message "Buried buffer %s" buffer))
      result)))

(advice-add
 'ibuffer-bury-buffer :around
 #'emacsvox--advice-ibuffer-bury-buffer-around
 '((name . emacsvox)))

(declare-function emacsvox--quit-window "emacsvox-advice-windows")

(defun emacsvox--advice-ibuffer-quit-window-around
    (original &rest arguments)
  "Call ORIGINAL and report an interactive quit originating in Ibuffer."
  (if (and (derived-mode-p 'ibuffer-mode) (ems-interactive-p 'quit-window))
      (emacsvox--quit-window original arguments)
    (apply original arguments)))

(advice-add
 'quit-window :around #'emacsvox--advice-ibuffer-quit-window-around
 '((name . emacsvox-ibuffer)))

(cl-loop
 for target in
 '(ibuffer-backward-line ibuffer-forward-line
   ibuffer-backward-filter-group ibuffer-forward-filter-group
   ibuffer-backwards-next-marked ibuffer-forward-next-marked)
 for function = (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(progn
     (defun ,function (&rest _)
       "Cue and summarize after interactive Ibuffer navigation."
       (when (ems-interactive-p ',target)
         (emacsvox-ibuffer--present-row 'select-object 'after)))
     (advice-add
      ',target :after #',function '((name . emacsvox))))))

(cl-loop
 for target in
 '(ibuffer-visit-buffer ibuffer-visit-buffer-1-window
   ibuffer-visit-buffer-other-window ibuffer-visit-buffer-other-frame)
 for function = (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(progn
     (defun ,function (&rest _)
       "Cue and speak after interactively visiting an Ibuffer entry."
       (when (ems-interactive-p ',target)
         (emacsvox-icon 'select-object)
         (emacsvox-speak-mode-line)))
     (advice-add
      ',target :after #',function '((name . emacsvox))))))

(defun emacsvox--advice-ibuffer-visit-buffer-other-window-noselect-after
    (&rest _)
  "Report opening an Ibuffer entry without selecting its window."
  (when (ems-interactive-p 'ibuffer-visit-buffer-other-window-noselect)
    (emacsvox-icon 'select-object)
    (tts-speak "Opened buffer in other window.")))

(advice-add
 'ibuffer-visit-buffer-other-window-noselect :after
 #'emacsvox--advice-ibuffer-visit-buffer-other-window-noselect-after
 '((name . emacsvox)))

(defun emacsvox--advice-ibuffer-diff-with-file-after (&rest _)
  "Report an interactive Ibuffer file comparison."
  (when (ems-interactive-p 'ibuffer-diff-with-file)
    (message "Displayed differences in other window.")
    (emacsvox-icon 'task-done)))

(advice-add
 'ibuffer-diff-with-file :after
 #'emacsvox--advice-ibuffer-diff-with-file-after
 '((name . emacsvox)))

(cl-loop
 for target in
 '(ibuffer-do-view ibuffer-do-view-horizontally
   ibuffer-do-view-other-frame)
 for function = (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(progn
     (defun ,function (&rest _)
       "Cue and speak after interactively viewing marked buffers."
       (when (ems-interactive-p ',target)
         (emacsvox-icon 'task-done)
         (emacsvox-speak-mode-line)))
     (advice-add
      ',target :after #',function '((name . emacsvox))))))

(defvar emacsvox--batch-save-observer)
(defun emacsvox--advice-ibuffer-do-save-around (original &rest arguments)
  "Count completed saves when ORIGINAL processes ARGUMENTS.
Ibuffer includes unchanged buffers in its final message.  A save hook
may also modify a buffer again immediately after the write."
  (if (not (ems-interactive-p 'ibuffer-do-save))
      (apply original arguments)
    (let* ((source (current-buffer))
           (targets (or (ibuffer-get-marked-buffers) (list (ibuffer-current-buffer))))
           saved
           (emacsvox--batch-save-observer
            (lambda ()
              (when (memq (current-buffer) targets)
                (cl-pushnew (current-buffer) saved))))
           (outer (bound-and-true-p emacsvox--message-presenter))
           (emacsvox--message-presenter
            (lambda (args text)
              (or (and (eq source (current-buffer))
                       (equal (car args) "Operation finished; saved %s %s"))
                  (and outer (funcall outer args text))))))
      (prog1 (apply original arguments)
        (emacsvox-aural-submit-notification
         (if saved
             (format "Saved %d %s" (length saved) (if (cdr saved) "buffers" "buffer"))
           "No buffers saved")
         :module 'ibuffer :occasion 'state-change
         :facts (and saved '(:events (operation-completed)))
         :compatibility-actions
         (and saved (list (emacsvox-aural-compatibility-icon 'save-object))))))))

(advice-add 'ibuffer-do-save :around #'emacsvox--advice-ibuffer-do-save-around
            '((name . emacsvox)))

(defconst emacsvox-ibuffer--mark-commands
  '(ibuffer-mark-forward ibuffer-unmark-forward ibuffer-unmark-backward
    ibuffer-mark-for-delete ibuffer-mark-for-delete-backwards
    ibuffer-unmark-all ibuffer-unmark-all-marks ibuffer-toggle-marks
    ibuffer-mark-by-name-regexp
    ibuffer-mark-by-mode-regexp
    ibuffer-mark-by-file-name-regexp
    ibuffer-mark-by-mode
    ibuffer-mark-modified-buffers
    ibuffer-mark-unsaved-buffers
    ibuffer-mark-dissociated-buffers
    ibuffer-mark-help-buffers
    ibuffer-mark-compressed-file-buffers
    ibuffer-mark-old-buffers
    ibuffer-mark-special-buffers
    ibuffer-mark-read-only-buffers
    ibuffer-mark-dired-buffers))

(defvar emacsvox-ibuffer--mark-observer nil)

(defun emacsvox-ibuffer--observe-mark (original mark)
  "Observe the actual row marks before and after ORIGINAL sets MARK."
  (if (not emacsvox-ibuffer--mark-observer)
      (funcall original mark)
    (let ((old (get-text-property (pos-bol) 'ibuffer-properties)))
      (prog1 (funcall original mark)
        (funcall emacsvox-ibuffer--mark-observer
                 (car old) (cadr old)
                 (cadr (get-text-property (pos-bol) 'ibuffer-properties)))))))

(advice-add 'ibuffer-set-mark-1 :around #'emacsvox-ibuffer--observe-mark)

(defun emacsvox-ibuffer--report-marks (changes start)
  "Describe CHANGES once, then read the row reached from START."
  (let (marked unmarked deletion)
    (maphash (lambda (buffer marks)
               (unless (eq (car marks) (cdr marks))
                 (if (eq (cdr marks) ?\s)
                     (push buffer unmarked)
                   (push buffer marked)
                   (setq deletion (eq (cdr marks) ibuffer-deletion-char)))))
             changes)
    (let* ((target (and (/= start (pos-bol)) (ibuffer-current-buffer)))
           (mixed (and marked unmarked))
           (icon (cond (mixed 'modified-object)
                       (marked 'mark-object)
                       (unmarked 'deselect-object)))
           (label (if mixed
                      (format "%d marked, %d unmarked" (length marked) (length unmarked))
                    (emacsvox-aural--buffer-mark-label
                     (cond (unmarked 'unmark) (deletion 'delete) (t 'mark))
                     (or marked unmarked) target))))
      (cond
       (target (emacsvox-ibuffer--present-row icon nil label))
       (label (emacsvox-aural-submit
               label :module 'ibuffer :occasion 'state-change
               :compatibility-actions (list (emacsvox-aural-compatibility-icon icon))))))))

(defun emacsvox-ibuffer--mark (original &rest args)
  "Report the buffers whose marks ORIGINAL changes with ARGS."
  (if (not (cl-some #'ems-interactive-p emacsvox-ibuffer--mark-commands))
      (apply original args)
    ;; A prefix can wrap and visit the same row twice.  Keep the first and
    ;; last marks for each touched buffer without scanning the entire list.
    (let* ((source (current-buffer))
           (start (pos-bol))
           (changes (make-hash-table :test #'eq))
           (outer (bound-and-true-p emacsvox--message-presenter))
           (emacsvox--message-presenter
            (lambda (args text)
              (or (and (eq source (current-buffer))
                       (member (car args) '("%s buffers marked" "Marked %s buffers")))
                  (and outer (funcall outer args text)))))
           (emacsvox-ibuffer--mark-observer
            (lambda (buffer old new)
              (when (and (eq source (current-buffer)) (buffer-live-p buffer))
                (puthash buffer (cons (or (car (gethash buffer changes)) old) new)
                         changes)))))
      (prog1 (apply original args)
        (emacsvox-ibuffer--report-marks changes start)))))

(dolist (command emacsvox-ibuffer--mark-commands)
  (advice-add command :around #'emacsvox-ibuffer--mark))

(defun emacsvox--advice-ibuffer-interactive-filter-by-mode-after (&rest _)
  "Report the qualifiers after interactively filtering by mode."
  (when (ems-interactive-p 'ibuffer-interactive-filter-by-mode)
    (emacsvox-icon 'modified-object)
    (tts-speak
     (concat "Filtered by " (format "%s" ibuffer-filtering-qualifiers)))))

(advice-add
 'ibuffer-interactive-filter-by-mode :after
 #'emacsvox--advice-ibuffer-interactive-filter-by-mode-after
 '((name . emacsvox)))

(cl-loop
 for (target announcement) in
 '((ibuffer-recompile-formats "Recompiled formats")
   (ibuffer-switch-format "Switched formats"))
 for function = (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(progn
     (defun ,function (&rest _)
       "Cue and report an interactive Ibuffer format change."
       (when (ems-interactive-p ',target)
         (emacsvox-icon 'task-done)
         (tts-speak ,announcement)))
     (advice-add
      ',target :after #',function '((name . emacsvox))))))

(defun emacsvox--advice-ibuffer-toggle-filter-group-after (&rest _)
  "Report the group toggled interactively at point."
  (when (ems-interactive-p 'ibuffer-toggle-filter-group)
    (let ((name
           (get-text-property (point) 'ibuffer-filter-group-name)))
      (emacsvox-icon 'modified-object)
      (tts-speak (concat "Toggled group " (format "%s" name))))))

(advice-add
 'ibuffer-toggle-filter-group :after
 #'emacsvox--advice-ibuffer-toggle-filter-group-after
 '((name . emacsvox)))

(cl-loop
 for target in
 '(ibuffer-do-shell-command-pipe-replace
   ibuffer-do-shell-command-pipe
   ibuffer-do-shell-command-file
   ibuffer-do-rename-uniquely
   ibuffer-do-replace-regexp
   ibuffer-do-kill-lines)
 for function = (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(progn
     (defun ,function (&rest _)
       "Cue completion of an interactive Ibuffer operation."
       (when (ems-interactive-p ',target)
         (emacsvox-icon 'task-done)))
     (advice-add
      ',target :after #',function '((name . emacsvox))))))

(cl-loop
 for (target announcement) in
 '((ibuffer-filters-to-filter-group "Group added.")
   (ibuffer-set-filter-groups-by-mode "Filtered by major mode.")
   (ibuffer-clear-filter-groups "Cleared all filter groups."))
 for function = (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(progn
     (defun ,function (&rest _)
       "Cue and report an interactive Ibuffer filter-group change."
       (when (ems-interactive-p ',target)
         (emacsvox-icon 'task-done)
         (tts-speak ,announcement)))
     (advice-add
      ',target :after #',function '((name . emacsvox))))))

(defun emacsvox--advice-ibuffer-pop-filter-group-around
    (original &rest arguments)
  "Call ORIGINAL once, then report the popped filter group."
  (let ((name (caar ibuffer-filter-groups))
        (interactive-p (ems-interactive-p 'ibuffer-pop-filter-group)))
    (let ((result (apply original arguments)))
      (when interactive-p
        (emacsvox-icon 'task-done)
        (tts-speak (format "Popped group %s" name)))
      result)))

(advice-add
 'ibuffer-pop-filter-group :around
 #'emacsvox--advice-ibuffer-pop-filter-group-around
 '((name . emacsvox)))

(defun emacsvox--advice-ibuffer-jump-to-filter-group-after (&rest _)
  "Cue and speak after an interactive filter-group jump."
  (when (ems-interactive-p 'ibuffer-jump-to-filter-group)
    (emacsvox-ibuffer--present-row 'large-movement)))

(advice-add
 'ibuffer-jump-to-filter-group :after
 #'emacsvox--advice-ibuffer-jump-to-filter-group-after
 '((name . emacsvox)))

(defun emacsvox--advice-ibuffer-kill-filter-group-after (name)
  "Report interactively killing the filter group NAME."
  (when (or (ems-interactive-p 'ibuffer-kill-filter-group)
            (ems-interactive-p 'ibuffer-kill-line))
    (emacsvox-icon 'delete-object)
    (tts-speak (format "Killed %s group." name))))

(advice-add
 'ibuffer-kill-filter-group :after
 #'emacsvox--advice-ibuffer-kill-filter-group-after
 '((name . emacsvox)))

(defun emacsvox--advice-ibuffer-yank-filter-group-around
    (original &rest arguments)
  "Call ORIGINAL once and report the yanked filter group."
  (let ((name (caar ibuffer-filter-group-kill-ring))
        (interactive-p (or (ems-interactive-p 'ibuffer-yank-filter-group)
                           (ems-interactive-p 'ibuffer-yank))))
    (let ((result (apply original arguments)))
      (when interactive-p
        (emacsvox-icon 'yank-object)
        (tts-speak (format "Yanked %s group." name)))
      result)))

(advice-add
 'ibuffer-yank-filter-group :around
 #'emacsvox--advice-ibuffer-yank-filter-group-around
 '((name . emacsvox)))

(defun emacsvox--advice-ibuffer-filter-disable-after (&rest _)
  "Report interactively disabling all Ibuffer filters."
  (when (ems-interactive-p 'ibuffer-filter-disable)
    (emacsvox-icon 'task-done)
    (tts-speak "Disabled all filters.")))

(advice-add
 'ibuffer-filter-disable :after
 #'emacsvox--advice-ibuffer-filter-disable-after
 '((name . emacsvox)))

(cl-loop
 for target in
 '(ibuffer-filter-by-mode ibuffer-filter-by-used-mode
   ibuffer-filter-by-name ibuffer-filter-by-filename
   ibuffer-filter-by-size-gt ibuffer-filter-by-size-lt
   ibuffer-filter-by-content ibuffer-filter-by-predicate
   ibuffer-toggle-sorting-mode ibuffer-invert-sorting)
 for function = (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(progn
     (defun ,function (&rest _)
       "Cue an interactive Ibuffer filtering or sorting change."
       (when (ems-interactive-p ',target)
         (emacsvox-icon 'task-done)))
     (advice-add
      ',target :after #',function '((name . emacsvox))))))

(cl-loop
 for (target announcement) in
 '((ibuffer-do-sort-by-major-mode "Sorted by major mode.")
   (ibuffer-do-sort-by-alphabetic "Sorted alphabetically.")
   (ibuffer-do-sort-by-size "Sorted by size."))
 for function = (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(progn
     (defun ,function (&rest _)
       "Cue and report an interactive Ibuffer sort."
       (when (ems-interactive-p ',target)
         (emacsvox-icon 'task-done)
         (tts-speak ,announcement)))
     (advice-add
      ',target :after #',function '((name . emacsvox))))))

(defun emacsvox--advice-ibuffer-bs-show-after (&rest _)
  "Cue and speak after interactively showing an Ibuffer BS display."
  (when (ems-interactive-p 'ibuffer-bs-show)
    (emacsvox-icon 'open-object) (emacsvox-speak-mode-line)))

(advice-add
 'ibuffer-bs-show :after #'emacsvox--advice-ibuffer-bs-show-after
 '((name . emacsvox)))

(cl-loop
 for (target announcement) in
 '((ibuffer-bs-toggle-all "Toggled show all.")
   (ibuffer-add-to-tmp-hide "Buffer hidden.")
   (ibuffer-add-to-tmp-show "Buffer added."))
 for function = (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(progn
     (defun ,function (&rest _)
       "Cue and report an interactive Ibuffer BS visibility change."
       (when (ems-interactive-p ',target)
         (emacsvox-icon 'task-done)
         (tts-speak ,announcement)))
     (advice-add
      ',target :after #',function '((name . emacsvox))))))

(defun emacsvox--advice-ibuffer-jump-to-buffer-after (&rest _)
  "Cue and speak after interactively jumping to an Ibuffer entry."
  (when (ems-interactive-p 'ibuffer-jump-to-buffer)
    (emacsvox-ibuffer--present-row 'large-movement)))

(advice-add
 'ibuffer-jump-to-buffer :after
 #'emacsvox--advice-ibuffer-jump-to-buffer-after
 '((name . emacsvox)))

(declare-function emacsvox--observe-copy "emacsvox-advice-editing")
(declare-function emacsvox--present-copy "emacsvox-advice-editing")
(declare-function emacsvox--announce-new-message "emacsvox-advice-messages")
(declare-function emacsvox--protect-logged-message "emacsvox-advice-messages")

(defun emacsvox-ibuffer--copy-targets (arg)
  "Return the buffers Ibuffer uses for a copy with prefix ARG."
  (if (and (integerp arg) (not (zerop arg)))
      (ibuffer--near-buffers arg)
    (or (ibuffer-get-marked-buffers) (list (ibuffer-current-buffer)))))

(defun emacsvox-ibuffer--copy-file (buffer arg)
  "Return BUFFER's filename with the directory selected by prefix ARG."
  (when-let* ((name (with-current-buffer buffer (ibuffer-buffer-file-name))))
    (emacsvox-ibuffer--name
     buffer (cond ((eql arg 0) name)
                  ((consp arg)
                   (file-relative-name name (or ibuffer-default-directory default-directory)))
                  (t (file-name-nondirectory name)))
     t)))

(defun emacsvox-ibuffer--copy (command original arguments)
  "Let ORIGINAL copy with ARGUMENTS and report the text saved by COMMAND."
  (if (not (and (derived-mode-p 'ibuffer-mode) (fboundp 'emacsvox--observe-copy)))
      (apply original arguments)
    (let* ((announce (ems-interactive-p command))
           (arg (car arguments))
           (targets (emacsvox-ibuffer--copy-targets arg)))
      (if (not (cl-some #'buffer-live-p targets))
          ;; On a heading the native fallback can copy the list's own
          ;; name or try to visit a nil buffer.
          (if announce (progn (emacsvox--present-copy 'ibuffer 'declined) nil)
            (apply original arguments))
        (let* ((files (eq command 'ibuffer-copy-filename-as-kill))
               (names (string-join
                       (delq nil
                             (mapcar (lambda (buf)
                                       (if files (emacsvox-ibuffer--copy-file buf arg)
                                         (emacsvox--protect-buffer-name (buffer-name buf))))
                                     targets))
                       " "))
               (prefix (and (eq last-command 'kill-region) (car kill-ring)))
               (source (if prefix (concat prefix names) names))
               (outer (bound-and-true-p emacsvox--message-presenter))
               (emacsvox--message-presenter
                (lambda (args text)
                  (or (and (equal (car args) "%s") (equal text names))
                      (and outer (funcall outer args text)))))
               (copy (emacsvox--observe-copy original arguments source 'declined))
               (result (car copy))
               (saved (cdr copy)))
          (when (and message-log-max (equal result names))
            (emacsvox--protect-logged-message names))
          (when (and prefix (stringp saved) (string-prefix-p prefix saved))
            (setq saved (substring saved (length prefix))))
          (cond
           (announce (emacsvox--present-copy 'ibuffer (or saved 'declined)))
           ((and emacsvox-speak-messages (not inhibit-message)
                 (stringp saved) (equal result names))
            (emacsvox--announce-new-message saved)))
          result)))))

(defun emacsvox--advice-ibuffer-copy-buffername-as-kill-around (original &rest arguments)
  "Preserve title marks when ORIGINAL copies buffer names with ARGUMENTS."
  (emacsvox-ibuffer--copy 'ibuffer-copy-buffername-as-kill original arguments))

(defun emacsvox--advice-ibuffer-copy-filename-as-kill-around (original &rest arguments)
  "Preserve title marks when ORIGINAL copies file names with ARGUMENTS."
  (emacsvox-ibuffer--copy 'ibuffer-copy-filename-as-kill original arguments))

(advice-add 'ibuffer-copy-buffername-as-kill :around
            #'emacsvox--advice-ibuffer-copy-buffername-as-kill-around '((name . emacsvox)))

(advice-add 'ibuffer-copy-filename-as-kill :around
            #'emacsvox--advice-ibuffer-copy-filename-as-kill-around '((name . emacsvox)))

(defun emacsvox--advice-ibuffer-pop-filter-after (&rest _)
  "Cue and speak after interactively popping an Ibuffer filter."
  (when (ems-interactive-p 'ibuffer-pop-filter)
    (emacsvox-icon 'select-object)
    (emacsvox-speak-line)))

(advice-add
 'ibuffer-pop-filter :after
 #'emacsvox--advice-ibuffer-pop-filter-after
 '((name . emacsvox)))

(provide 'emacsvox-ibuffer)

;;; emacsvox-ibuffer.el ends here

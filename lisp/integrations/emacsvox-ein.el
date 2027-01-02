;;; emacsvox-ein.el --- Speech-enable EIN -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop IPython, Jupyter, Notebooks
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
;; EIN ==  Emacs IPython Notebook
;; You can install package EIN via Melpa
;; This module speech-enables EIN
;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-aural-submission)
(require 'emacsvox-aural-provider-workflows)

;;;   Face->Voice mappings

(defconst emacsvox-ein--face-voice-map
  '((ein:basecell-input-area-face voice-lighten)
   (ein:basecell-input-prompt-face voice-animate)
   (ein:codecell-input-area-face voice-lighten)
   (ein:codecell-input-prompt-face voice-animate)
   (ein:htmlcell-input-area-face voice-smoothen)
   (ein:htmlcell-input-prompt-face voice-animate)
   (ein:markdowncell-input-area-face voice-smoothen)
   (ein:markdowncell-input-prompt-face voice-animate)
   (ein:rawcell-input-area-face voice-monotone)
   (ein:rawcell-input-prompt-face voice-animate)
   (ein:shared-output-cell-input-area-face voice-lighten)
   (ein:shared-output-cell-input-prompt-face voice-animate)
   (ein:textcell-input-area-face voice-smoothen)
   (ein:textcell-input-prompt-face voice-animate)
   (ein:cell-output-area voice-bolden)
   (ein:cell-output-area-error voice-monotone-extra)
   (ein:cell-output-prompt voice-monotone-extra)
   (ein:cell-output-stderr voice-monotone-extra)
   (ein:notification-tab-normal voice-smoothen-extra)
   (ein:pos-tip-face voice-annotate))
  "Voice personalities for faces defined by the current EIN package.")

(voice-setup-add-map emacsvox-ein--face-voice-map)

;;;  Additional Interactive Commands:

(defsubst emacsvox-ein-sox-gen (type)
  "Present the registered cell-type tone for TYPE.
This compatibility entry point now routes through aural policy rather than
starting an independent SoX process."
  (let ((kind
         (if (symbolp type)
             type
           (intern (downcase (format "%s" type))))))
    (emacsvox-aural-submit-actions
     :facts (list :role 'notebook-cell :notebook-cell-kind kind)
     :module 'ein
     :occasion 'inspection)))

(declare-function ein:cell-type "ein-classes" (arg &rest args))
(declare-function ein:cell-input-pos-min "ein-cell" (cell))
(declare-function ein:cell-input-pos-max "ein-cell" (cell))
(declare-function ein:worksheet-get-current-cell
                  "ein-worksheet" (&rest --cl-rest--))
(declare-function ein:worksheet-get-cells "ein-worksheet" (worksheet))
(declare-function emacsvox-speak--present-source-line "emacsvox-speak")
(defvar emacsvox--message-presenter)

(defun emacsvox-ein-enable-aural-context ()
  "Identify the current EIN buffer to Aural Presentation."
  (setq-local emacsvox-aural-module 'ein))

(defun emacsvox-ein--update-notebook-aural-context ()
  "Track EIN notebook minor-mode ownership in the current buffer."
  (if (bound-and-true-p ein:notebook-mode)
      (emacsvox-ein-enable-aural-context)
    (if (derived-mode-p 'python-mode)
        (setq-local emacsvox-aural-module 'python)
      (kill-local-variable 'emacsvox-aural-module))))

(add-hook 'ein:notebook-mode-hook
          #'emacsvox-ein--update-notebook-aural-context)
(add-hook 'ein:notebooklist-mode-hook #'emacsvox-ein-enable-aural-context)

(defun emacsvox-ein--cell-kind (&optional cell)
  "Return the normalized content kind of CELL or the current cell."
  (when-let* ((cell
               (or
                cell
                (ein:worksheet-get-current-cell :noerror t))))
    (intern (downcase (format "%s" (ein:cell-type cell))))))

(defun emacsvox-ein--cell-facts (&optional cell action events)
  "Return semantic facts for CELL, optional ACTION, and EVENTS."
  (let ((facts (list :role 'notebook-cell))
        (kind (emacsvox-ein--cell-kind cell)))
    (when events
      (setq facts (plist-put facts :events events)))
    (when kind
      (setq facts (plist-put facts :notebook-cell-kind kind)))
    (when action
      (setq facts (plist-put facts :notebook-cell-action action)))
    facts))

(defun emacsvox-ein--submit-cell (&optional action occasion events)
  "Present the current cell with optional ACTION, OCCASION, and EVENTS."
  (when-let* ((cell
               (ein:worksheet-get-current-cell :noerror t)))
    (let* ((begin (ein:cell-input-pos-min cell))
           (end (ein:cell-input-pos-max cell))
           (kind (emacsvox-ein--cell-kind cell))
           (facts (emacsvox-ein--cell-facts cell action events))
           (content
            (and
             begin end (< begin end)
             (emacsvox-aural-source-substring begin end))))
      (emacsvox-aural-submit
       (or content (format "empty %s cell" (or kind 'notebook)))
       :facts facts
       :module 'ein
       :occasion (or occasion 'inspection)))))

(defun emacsvox-ein-speak-current-cell ()
  "Speak the complete current cell as one native presentation."
  (interactive)
  (emacsvox-ein--submit-cell nil 'inspection))

(defun emacsvox-ein--present-line (facts occasion)
  "Present the current line under FACTS and OCCASION."
  (let* ((begin (line-beginning-position))
         (end (line-end-position))
         (content
          (and
           (< begin end)
           (emacsvox-aural-source-substring begin end))))
    (if content
        (emacsvox-aural-submit
         content :facts facts :module 'ein :occasion occasion)
      (emacsvox-aural-submit-actions
       :facts (plist-put (copy-sequence facts) :line-condition 'empty)
       :module 'ein
       :occasion occasion))))

(defun emacsvox-ein--buffer-summary ()
  "Return a concise summary of the current EIN buffer."
  (format
   "%s, %s"
   (emacsvox-aural--spoken-buffer-name)
   (downcase (format-mode-line mode-name))))

(defun emacsvox-ein--submit-message (text facts)
  "Display and natively present TEXT under FACTS."
  (let ((emacsvox-speak-messages nil))
    (message "%s" text))
  (emacsvox-aural-submit
   text :facts facts :module 'ein :occasion 'state-change))

;;;  Bind additional interactive commands
(when (boundp 'ein:notebook-mode-map)
  (cl-loop for k in
           '(
             ("\C-c." emacsvox-ein-speak-current-cell)
             )
           do
           (emacsvox-keymap-update ein:notebook-mode-map k)))

;;; Modules To Enable:

(defvar emacsvox-ein--advice nil
  "Current EIN targets and their native advice functions.")
(setq emacsvox-ein--advice nil)

(defun emacsvox-ein--register-after-group (targets feedback)
  "Define and register after advice for TARGETS using FEEDBACK."
  (dolist (target targets)
    (let ((advice-function
           (intern (format "emacsvox--advice-%s-after" target))))
      (eval
       `(defun ,advice-function (&rest arguments)
          ,(format "Provide speech feedback after `%s'." target)
          (when (ems-interactive-p ',target)
            (apply #',feedback ',target arguments))))
      (push (list target :after advice-function) emacsvox-ein--advice))))

(defun emacsvox-ein--line-movement-feedback (target &rest _)
  "Speak the current line after EIN navigation."
  (emacsvox-ein--present-line
   (list
    :role 'notebook
    :events '(focus-entered)
    :notebook-action target)
   'navigation))

(defun emacsvox-ein--trace-file (original file line select)
  "Read the window where ORIGINAL showed FILE at LINE.
With SELECT, follow the jump.  Otherwise leave focus in the traceback."
  (if (not (ems-interactive-p 'ein:tb-jump-to-source-at-point-command))
      (funcall original file line select)
    (prog1 (funcall original file line select)
      (when-let* ((source (get-file-buffer file)))
        (catch 'found
          (dolist (window (if select (list (selected-window))
                            (get-buffer-window-list source)))
            (when (eq (window-buffer window) source)
              (with-selected-window window
                (when (= (line-number-at-pos) line)
                  (emacsvox-speak--present-source-line 'ein (not select))
                  (throw 'found t))))))))))

(push '(ein:tb-jtsap--local :around emacsvox-ein--trace-file) emacsvox-ein--advice)

(defun emacsvox-ein--move (target original &rest args)
  "Read the line reached by TARGET through ORIGINAL with ARGS.
File previews and delegated Xref commands have their own feedback."
  (let ((source (current-buffer)) (start (point))
        (xref (pcase target
                ('ein:pytools-jump-to-source-command
                 (if (car args) 'xref-find-definitions-other-window 'xref-find-definitions))
                ('ein:pytools-jump-back-command 'xref-go-back))))
    (prog1 (apply original args)
      (when (and (ems-interactive-p target)
                 (or (not (eq source (current-buffer))) (/= start (point)))
                 (not (and xref (advice-member-p 'emacsvox xref))))
        (if (eq target 'ein:tb-jump-to-source-at-point-command)
            (emacsvox-speak--present-source-line 'ein)
          (emacsvox-ein--line-movement-feedback target))))))

(dolist (target '(ein:tb-jump-to-source-at-point-command ein:tb-next-item ein:tb-prev-item
                  ein:pytools-jump-back-command ein:pytools-jump-to-source-command
                  ein:notebooklist-prev-item ein:notebooklist-next-item))
  (push (list target :around (apply-partially #'emacsvox-ein--move target))
        emacsvox-ein--advice))

(defun emacsvox-ein--open-line-feedback (_target &rest _)
  "Speak the current line after opening an EIN view."
  (emacsvox-ein--present-line
   '(:role notebook :events (object-changed) :notebook-action opened)
   'state-change))

(emacsvox-ein--register-after-group '(ein:tb-show) #'emacsvox-ein--open-line-feedback)

(defun emacsvox-ein--delete-feedback (target &rest _)
  "Speak after deleting EIN cell content."
  (let ((description
         (pcase target
           ('ein:worksheet-clear-all-output "Cleared all cell output")
           ('ein:worksheet-clear-output "Cleared cell output")
           (_ nil))))
    (if description
        (emacsvox-ein--submit-message
         description
         '(:role notebook-cell
           :events (object-changed)
           :notebook-cell-action removed))
      (or
       (emacsvox-ein--submit-cell
        'removed 'state-change '(object-changed))
       (emacsvox-ein--submit-message
        "Cell removed"
        '(:role notebook-cell
          :events (object-changed)
          :notebook-cell-action removed))))))

(defvar emacsvox-ein--execution nil
  "Report the first cell request sent for an interactive worksheet command.")

(defun emacsvox-ein--execute (target original ws &rest args)
  "Report a submission by TARGET in WS once, even after reconnection.
ORIGINAL takes WS and ARGS.  Stepping over Markdown may just move point."
  (if (not (ems-interactive-p target))
      (apply original ws args)
    (let* ((source (current-buffer))
           (start (point))
           (multiple (or (memq target '(ein:worksheet-execute-all-cells
                                        ein:worksheet-execute-all-cells-above
                                        ein:worksheet-execute-all-cells-below))
                         (and (eq target 'ein:worksheet-execute-cell) (cadr args))))
           reported
           (emacsvox-ein--execution
            (lambda ()
              (unless reported
                (setq reported t)
                (when (and (buffer-live-p source)
                           (or (eq source (current-buffer)) (get-buffer-window source)))
                  (with-current-buffer source
                    (emacsvox-ein--submit-message
                     (if multiple "Notebook execution started" "Cell execution started")
                     (list :role 'code-operation :events '(operation-started)
                           :code-operation-kind target))))))))
      (prog1 (apply original ws args)
        (when (and (not reported) (/= start (point))
                   (memq target '(ein:worksheet-execute-cell-and-goto-next
                                  ein:worksheet-execute-cell-and-insert-below)))
          (emacsvox-ein--submit-cell nil 'navigation '(focus-entered)))))))

(defun emacsvox-ein--when-ready (original kernel callback)
  "Keep the current execution report with CALLBACK until KERNEL is ready."
  (if-let* ((report emacsvox-ein--execution))
      (funcall original kernel
               (lambda (ready)
                 (let ((emacsvox-ein--execution report))
                   (emacsvox-ein--command callback ready))))
    (funcall original kernel callback)))

(defun emacsvox-ein--request (id)
  "Report a cell request only after EIN returns its message ID."
  (when (and emacsvox-ein--execution (stringp id) (not (string-empty-p id)))
    ;; An announcement must not prevent EIN from recording the change or
    ;; dispatching the remaining cells in a batch.
    (condition-case err
        (funcall emacsvox-ein--execution)
      (error
       (emacsvox-aural-diagnostic-log-event
        'notebook-feedback-error :condition (car err)))))
  id)

(dolist (target '(ein:worksheet-execute-all-cells ein:worksheet-execute-all-cells-above
                  ein:worksheet-execute-all-cells-below ein:worksheet-execute-cell
                  ein:worksheet-execute-cell-and-insert-below
                  ein:worksheet-execute-cell-and-goto-next))
  (push (list target :around (apply-partially #'emacsvox-ein--execute target))
        emacsvox-ein--advice))

(push '(ein:kernel-when-ready :around emacsvox-ein--when-ready) emacsvox-ein--advice)
(push '(ein:cell-execute :filter-return emacsvox-ein--request) emacsvox-ein--advice)

;; EIN key wrappers invoke the worksheet command interactively and catch
;; errors.  Speak at the worksheet command, where success is observable.
(defun emacsvox-ein--goto (target original &rest args)
  "Read the input reached by interactive TARGET through ORIGINAL with ARGS."
  (if (not (ems-interactive-p target))
      (apply original args)
    (let ((start (point)))
      (prog1 (apply original args)
        (unless (= start (point))
          (emacsvox-ein--submit-cell nil 'navigation '(focus-entered)))))))

(dolist (target '(ein:worksheet-goto-next-input ein:worksheet-goto-prev-input))
  (push (list target :around (apply-partially #'emacsvox-ein--goto target))
        emacsvox-ein--advice))

(defun emacsvox-ein--insert-feedback (_target &rest _)
  "Speak after inserting an EIN cell."
  (emacsvox-ein--submit-cell 'inserted 'edit '(object-changed)))

(emacsvox-ein--register-after-group
 '(ein:worksheet-insert-cell-above ein:worksheet-insert-cell-below)
 #'emacsvox-ein--insert-feedback)

(emacsvox-ein--register-after-group
 '(ein:worksheet-split-cell-at-point)
 (lambda (_target &rest _)
   (emacsvox-ein--submit-cell 'split 'edit '(object-changed))))

(defun emacsvox-ein--yank-cell-feedback (_target &rest _)
  "Speak the cell inserted by an EIN yank command."
  (emacsvox-ein--submit-cell 'yanked 'edit '(object-changed)))

(emacsvox-ein--register-after-group
 '(ein:worksheet-yank-cell)
 #'emacsvox-ein--yank-cell-feedback)

(defun emacsvox-ein--cell-type-feedback (_target &rest _)
  "Report the current EIN cell type."
  (when-let* ((cell
               (ein:worksheet-get-current-cell :noerror t))
              (kind (emacsvox-ein--cell-kind cell)))
    (emacsvox-ein--submit-message
     (format "%s cell" kind)
     (list
      :role 'notebook-cell
      :events '(state-changed)
      :notebook-cell-kind kind
      :notebook-cell-action 'type-changed))))

(emacsvox-ein--register-after-group
 '(ein:worksheet-toggle-cell-type ein:worksheet-change-cell-type)
 #'emacsvox-ein--cell-type-feedback)

(defun emacsvox-ein--change-cells (target original ws &rest args)
  "Report the change to WS made by TARGET running ORIGINAL with ARGS."
  (if (not (ems-interactive-p target))
      (apply original ws args)
    (let ((before (buffer-chars-modified-tick)))
      (prog1 (apply original ws args)
        (unless (= before (buffer-chars-modified-tick))
          (cond
           ((eq target 'ein:worksheet-merge-cell)
            (emacsvox-ein--submit-cell 'merged 'edit '(object-changed)))
           ((memq target '(ein:worksheet-delete-cell ein:worksheet-kill-cell))
            (emacsvox-ein--delete-feedback target))
           (t
            (emacsvox-ein--submit-message
             (if (eq target 'ein:worksheet-move-cell-up)
                 "Moved cell up"
               "Moved cell down")
             '(:role notebook-cell :events (object-changed)
               :notebook-cell-action moved)))))))))

(dolist (target '(ein:worksheet-move-cell-up ein:worksheet-move-cell-down
                  ein:worksheet-merge-cell ein:worksheet-delete-cell ein:worksheet-kill-cell))
  (push (list target :around (apply-partially #'emacsvox-ein--change-cells target))
        emacsvox-ein--advice))

(defun emacsvox-ein--output-slot (cell name)
  "Read NAME when the loaded EIN class defines it for CELL."
  (and (slot-exists-p cell name) (slot-value cell name)))

(defun emacsvox-ein--output (target original &rest args)
  "Report only the existing output changed by TARGET running ORIGINAL with ARGS.
EIN can redraw an empty output area or reset an input prompt on its own."
  (if (not (ems-interactive-p target))
      (apply original args)
    (let* ((all (memq target '(ein:worksheet-set-output-visibility-all
                               ein:worksheet-clear-all-output)))
           (clear (memq target '(ein:worksheet-clear-output ein:worksheet-clear-all-output)))
           (cells (if all (ein:worksheet-get-cells (car args))
                    (list (if clear (car args) (cadr args)))))
           (before (cl-loop for cell in cells
                            when (and (slot-exists-p cell 'collapsed)
                                      (emacsvox-ein--output-slot cell 'outputs))
                            collect (cons cell (emacsvox-ein--output-slot cell 'collapsed)))))
      (prog1 (apply original args)
        (if clear
            (when (cl-some (lambda (pair)
                             (null (emacsvox-ein--output-slot (car pair) 'outputs)))
                           before)
              (emacsvox-ein--delete-feedback target))
          (when-let* ((change (cl-find-if
                               (lambda (pair)
                                 (not (eq (cdr pair)
                                          (emacsvox-ein--output-slot (car pair) 'collapsed))))
                               before)))
            (let ((hidden (emacsvox-ein--output-slot (car change) 'collapsed)))
              (emacsvox-ein--submit-message
               (format "%s%s output" (if hidden "Hid" "Showing")
                       (if all " all cell" " cell"))
               (list :role 'notebook-cell :events '(visibility-changed)
                     :visibility (if hidden 'folded 'expanded))))))))))

(dolist (target '(ein:worksheet-toggle-output ein:worksheet-set-output-visibility-all
                  ein:worksheet-clear-output ein:worksheet-clear-all-output))
  (push (list target :around (apply-partially #'emacsvox-ein--output target))
        emacsvox-ein--advice))

(defun emacsvox-ein--save-feedback (target &rest _)
  "Report that the asynchronous notebook save requested by TARGET started."
  (emacsvox-ein--submit-message
   "Saving notebook"
   (list
    :role 'code-operation
    :events '(operation-started)
    :code-operation-kind target)))

(emacsvox-ein--register-after-group
 '(ein:notebook-save-to-command ein:notebook-save-notebook-command)
 #'emacsvox-ein--save-feedback)

(defun emacsvox-ein--notebook (target original &rest args)
  "Report the destination once TARGET has switched or closed a notebook."
  (if (not (ems-interactive-p target))
      (apply original args)
    (let ((source (current-buffer)))
      (prog1 (apply original args)
        (if (eq target 'ein:notebook-close)
            (unless (buffer-live-p source)
              (with-current-buffer (window-buffer)
                (emacsvox-aural-submit
                 (format "Notebook closed. %s" (emacsvox-ein--buffer-summary))
                 :facts '(:role notebook :events (object-changed) :notebook-action closed)
                 :module 'ein :occasion 'state-change)))
          (unless (eq source (current-buffer))
            (emacsvox-aural-submit
             (emacsvox-ein--buffer-summary)
             :facts '(:role notebook :events (object-changed) :notebook-action opened)
             :module 'ein :occasion 'state-change)))))))

(dolist (target '(ein:notebook-jump-to-opened-notebook ein:notebook-close))
  (push (list target :around (apply-partially #'emacsvox-ein--notebook target))
        emacsvox-ein--advice))

(defconst emacsvox-ein--removed-targets
  '(ein
    ein:notebook-worksheet-insert-next ein:notebook-worksheet-insert-prev
    ein:notebook-worksheet-move-next ein:notebook-worksheet-move-prev
    ein:notebook-worksheet-open-1th ein:notebook-worksheet-open-2th
    ein:notebook-worksheet-open-3th ein:notebook-worksheet-open-4th
    ein:notebook-worksheet-open-5th ein:notebook-worksheet-open-6th
    ein:notebook-worksheet-open-7th ein:notebook-worksheet-open-8th
    ein:notebook-worksheet-open-last ein:notebook-worksheet-open-next
    ein:notebook-worksheet-open-next-or-first
    ein:notebook-worksheet-open-next-or-new
    ein:notebook-worksheet-open-prev ein:notebook-worksheet-open-prev-or-last)
  "Obsolete pre-nbformat-4 EIN worksheet-tab commands.")

(defun emacsvox-ein--command (original &rest args)
  "Run ORIGINAL with ARGS, leaving EIN's internal notices in Messages."
  (let* ((outer emacsvox--message-presenter)
         (source (current-buffer))
         (emacsvox--message-presenter
          (lambda (arguments result)
            (or (equal (car arguments) "Accessing slot `%S' via obsolete initarg name `%S'")
                ;; The key wrapper tries to restore the buffer just closed.
                (and (not (buffer-live-p source))
                     (equal arguments '("%s: %s" ein:notebook-close-km
                                        "Selecting deleted buffer")))
                (and outer (funcall outer arguments result))))))
    (apply original args)))

(push '(ein:notebook-close-km :around emacsvox-ein--command) emacsvox-ein--advice)

(defun emacsvox-ein--install-advice ()
  "Install native advice for currently loaded EIN features."
  (dolist (entry emacsvox-ein--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target where function '((name . emacsvox)))
        (when (and (commandp target) (not (eq function #'emacsvox-ein--command))
                   (not (advice-member-p #'emacsvox-ein--command target)))
          (advice-add target :around #'emacsvox-ein--command '((depth . -10))))))))

(dolist (feature
         '(ein ein-notebook ein-notebooklist ein-pytools
               ein-traceback ein-worksheet))
  (eval
   `(with-eval-after-load ',feature
      (emacsvox-ein--install-advice))))

(provide 'emacsvox-ein)

;;; emacsvox-ein.el ends here

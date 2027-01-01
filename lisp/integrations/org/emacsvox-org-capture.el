;;; emacsvox-org-capture.el --- Capture and refile feedback for Org  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Bart Bunting
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Bart Bunting <bart@ursys.com.au>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, org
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

;; Follow the destinations Org actually visits or changes.  Combine
;; storage and a visit in one announcement and distinguish a copy from
;; a move, including commands issued in an agenda.

;;; Code:

(require 'subr-x)
(require 'emacsvox-preamble)
(require 'emacsvox-aural)
(require 'emacsvox-org-presentation)
(require 'emacsvox-org-outline)
(require 'org)

(defvar emacsvox-speak-messages)
(defvar emacsvox--message-presenter)

;;; Capturing notes

(defvar emacsvox-org--capture-visit nil
  "During finalization, a marker for a successful visit to the stored note.")

(defvar emacsvox-org--capture-refile nil
  "During capture refiling, the base buffer paired with the latest result.")

(defvar org-capture-last-stored-marker)

(defvar emacsvox-org--closed-capture nil
  "Speech marks for the last capture closed before a bookmark visit.
Keep offsets and a content check in memory without storing the note.")

(defvar emacsvox-org--reopened-capture nil
  "Org's dead capture marker paired with its position in the reopened file.")

(defun emacsvox-org--remember-capture ()
  "Remember the last capture's marks when its file closes.
Org can close a new file before visiting the note in the same command."
  (when-let* ((id (bound-and-true-p org-capture-last-stored-marker))
              (marker (if (and (not (marker-buffer id)) (eq id (car emacsvox-org--reopened-capture)))
                          (cdr emacsvox-org--reopened-capture) id))
              ((and buffer-file-name (eq (marker-buffer marker) (current-buffer)))))
    (save-excursion
      (save-restriction
        (widen)
        (goto-char marker)
        (let* ((start (line-beginning-position))
               (end (if (and (derived-mode-p 'org-mode) (org-at-heading-p))
                        (save-excursion (org-end-of-subtree t t) (point))
                      (line-end-position)))
               (pos start) spans)
          (while (< pos end)
            (let* ((next (next-char-property-change pos end))
                   (marks (emacsvox-org--field-protection pos next)))
              (when marks (push (list pos next marks) spans))
              (setq pos next)))
          (setq emacsvox-org--reopened-capture nil
                emacsvox-org--closed-capture
                (and spans
                     (list id buffer-file-name start end
                           (secure-hash 'sha256 (current-buffer) start end) spans))))))))

(defun emacsvox-org--restore-capture-marks ()
  "Restore speech marks on a matching bookmark visit without editing the file."
  (when emacsvox-org--closed-capture
    (pcase-let ((`(,marker ,file ,start ,end ,digest ,spans) emacsvox-org--closed-capture))
      (when (and (eq marker org-capture-last-stored-marker) (not (marker-buffer marker))
                 (equal file buffer-file-name) (= start (line-beginning-position))
                 (<= end (point-max))
                 (equal digest (secure-hash 'sha256 (current-buffer) start end)))
        (dolist (span spans) (apply #'emacsvox-org--protect-agenda-field span))
        (setq emacsvox-org--closed-capture nil
              emacsvox-org--reopened-capture (cons marker (point-marker)))
        (add-hook 'kill-buffer-hook #'emacsvox-org--remember-capture nil t)))))

(defun emacsvox--advice-org-capture-goto-last-stored-around (original &rest arguments)
  "Read the last note once, together with the save result when finalizing."
  (if (not (or emacsvox-org--capture-visit
               (ems-interactive-p 'org-capture-goto-last-stored)
               (and (equal current-prefix-arg '(16)) (ems-interactive-p 'org-capture))))
      (prog1 (apply original arguments) (emacsvox-org--restore-capture-marks))
    (let* ((outer (bound-and-true-p emacsvox--message-presenter))
           (emacsvox--message-presenter
            (lambda (args result)
              (or (equal (car args) "This is the last note stored by a capture process")
                  (and outer (funcall outer args result))))))
      (prog1 (apply original arguments)
        (emacsvox-org--restore-capture-marks)
        (if emacsvox-org--capture-visit
            (set-marker emacsvox-org--capture-visit (point))
          (emacsvox-org--submit-text
           (emacsvox-org--line-content)
           (emacsvox-org--feedback-facts 'org-capture 'focus-entered 'capture-target)
           'navigation 'large-movement))))))

(defun emacsvox--advice-org-capture-goto-target-after (&rest _)
  "Cue and speak after visiting an Org capture target."
  (emacsvox-org--submit-text
   (emacsvox-org--line-content)
   (emacsvox-org--feedback-facts
    'org-capture 'focus-entered 'capture-target)
   'navigation 'large-movement))

(declare-function org-capture-get "org-capture" (property &optional local))

(defun emacsvox-org--capture-mutes ()
  "Keep explicit mutes on the captured text when Org closes its editor.
An indirect buffer shares text with its base, but has its own overlays."
  (when-let* ((start (org-capture-get :begin-marker 'local))
              (end (org-capture-get :end-marker 'local))
              ((and (markerp start) (markerp end)
                    (eq (marker-buffer start) (current-buffer))
                    (eq (marker-buffer end) (current-buffer))
                    (< start end))))
    (save-restriction
      (widen)
      (dolist (ov (overlays-in start end))
        (when (emacsvox-aural-voice-inaudible-p (overlay-get ov 'personality))
          (emacsvox-org--protect-agenda-field
           (max start (overlay-start ov)) (min end (overlay-end ov))
           '(personality inaudible)))))))

(defun emacsvox-org--capture-messages (base outer)
  "Leave save progress for BASE to the capture cue and other messages to OUTER."
  (lambda (args result)
    (or (and (eq (current-buffer) base)
             (equal (car args) "Saving file %s...")
             (equal (cadr args) buffer-file-name))
        (and outer (funcall outer args result)))))

(defun emacsvox-org--capture-result (text facts occasion icon)
  "Combine TEXT, FACTS, OCCASION and ICON with a final visit to the note."
  (when (and (eq (current-buffer) (marker-buffer emacsvox-org--capture-visit))
             (= (point) emacsvox-org--capture-visit))
    (setq text (string-join (delq nil (list text (emacsvox-org--line-content))) ", ")
          facts (plist-put facts :events '(object-changed focus-entered))))
  (emacsvox-org--submit-text text facts occasion icon))

(defun emacsvox-org--capture-stored (base no-save)
  "Report storage in BASE, checking whether NO-SAVE left changes in memory."
  ;; Org can save a newly opened target before closing it even with :no-save.
  (let ((pending (and no-save (buffer-live-p base) (buffer-modified-p base))))
    (emacsvox-org--capture-result
     (and pending "Captured in buffer")
     (emacsvox-org--feedback-facts
      'org-capture 'object-changed (if pending 'note-changed 'capture-saved))
     'notification (if pending 'task-done 'save-object))))

(defun emacsvox--advice-org-capture-refile-around (original &rest arguments)
  "Wait for ORIGINAL with ARGUMENTS to finish refiling before reporting the note."
  (if (not (ems-interactive-p 'org-capture-refile))
      (apply original arguments)
    (let* ((base (or (buffer-base-buffer) (current-buffer)))
           (emacsvox-org--capture-refile (list base))
           (emacsvox-org--capture-visit (make-marker))
           (emacsvox--message-presenter
            (emacsvox-org--capture-messages base (bound-and-true-p emacsvox--message-presenter))))
      (unwind-protect
          (apply original arguments)
        ;; Declining a destination leaves the note at its original target.
        (when-let* ((report (cdr emacsvox-org--capture-refile)))
          (funcall report))))))

(defun emacsvox--advice-org-capture-finalize-around (original &rest arguments)
  "Report a stored note and any successful jump to it in one submission."
  (let* ((editor (current-buffer))
         (base (buffer-base-buffer))
         (no-save (org-capture-get :no-save 'local))
         (emacsvox-org--capture-visit (make-marker))
         (outer (bound-and-true-p emacsvox--message-presenter))
         (stored
          (let ((kill-buffer-hook
                 (cons (lambda ()
                         (when (and base (not org-note-abort) (eq editor (current-buffer)))
                           (emacsvox-org--capture-mutes)
                           (setq emacsvox-org--closed-capture nil
                                 emacsvox-org--reopened-capture nil)
                           (with-current-buffer base
                             (add-hook 'kill-buffer-hook #'emacsvox-org--remember-capture nil t))))
                       kill-buffer-hook))
                (emacsvox--message-presenter (emacsvox-org--capture-messages base outer)))
            (apply original arguments))))
    (when (and stored (not org-note-abort))
      (if (and base (eq base (car emacsvox-org--capture-refile)))
          (setcdr emacsvox-org--capture-refile
                  (lambda () (emacsvox-org--capture-stored base no-save)))
        (emacsvox-org--capture-stored base no-save)))
    stored))

(defun emacsvox--advice-org-capture-kill-after (&rest _)
  "Cue after cancelling an Org capture."
  (emacsvox-org--submit-actions
   (emacsvox-org--feedback-facts
    'org-capture 'state-changed 'capture-cancelled)
   'notification 'close-object))

;;; Refiling and archiving

(defvar org-after-refile-insert-hook)
(defvar org-refile-keep)

(defun emacsvox-org--refile-location (marker source)
  "Read the parent of the entry at MARKER, naming a new file outside SOURCE."
  (with-current-buffer (marker-buffer marker)
    (save-excursion
      (save-restriction
        (widen)
        (goto-char marker)
        (let ((parent (and (org-up-heading-safe) (emacsvox-org--line-content)))
              (file (emacsvox-aural--spoken-buffer-name)))
          (cond
           ((or (not parent) (string-blank-p parent)) file)
           ((eq source (current-buffer)) parent)
           (t (concat parent " in " file))))))))

(defun emacsvox-org--present-refile-visit ()
  "Read the displayed destination even when Org has restored the agenda."
  (let ((position (window-point)))
    (with-current-buffer (window-buffer)
      (save-excursion
        (goto-char position)
        (emacsvox-org--submit-text
         (emacsvox-org--line-content)
         (or (and (derived-mode-p 'org-mode)
                  (emacsvox-org-heading-facts 'focus-entered 'refile-target))
             (emacsvox-org--feedback-facts 'org-content 'focus-entered 'refile-target))
         'navigation 'large-movement)))))

(defun emacsvox--advice-org-refile-goto-last-stored-around (original &rest arguments)
  "Read the last refile destination when visited directly."
  (if (not (ems-interactive-p 'org-refile-goto-last-stored))
      (apply original arguments)
    (let ((emacsvox-speak-messages nil))
      (prog1 (apply original arguments)
        (emacsvox-org--present-refile-visit)))))

(declare-function org-agenda-error "org-agenda" ())

(defun emacsvox-org--refile (original arguments agenda)
  "Call ORIGINAL with ARGUMENTS and distinguish visits, copies and moves.
AGENDA is non-nil for a command issued from the agenda."
  (let* ((prefix (car arguments))
         (origin (window-buffer))
         (start (window-point))
         (source (if agenda
                     (when-let* ((entry (org-get-at-bol 'org-hd-marker)))
                       (marker-buffer entry))
                   (current-buffer)))
         inserted copy
         ;; A numeric prefix can visit or move depending on the running
         ;; clock.  An agenda refresh replaces the result in the echo area.
         (org-after-refile-insert-hook
          (cons (lambda () (setq inserted (point-marker) copy org-refile-keep))
                (bound-and-true-p org-after-refile-insert-hook)))
         (emacsvox-speak-messages nil))
    (prog1
        (if (and agenda (equal prefix '(4)))
            ;; Agenda removes entries and restores the file's former point
            ;; even for a visit.  Let Org visit from the unchanged agenda.
            (let ((mark-active nil))
              (unless (buffer-live-p source) (org-agenda-error))
              (org-refile prefix source (nth 1 arguments)))
          (apply original arguments))
      (cond
       ((member prefix '(0 (64)))
        (emacsvox-org--submit-text
         "Refile cache has been cleared"
         (emacsvox-org--feedback-facts 'org-content nil 'refile-cache-cleared)
         'notification))
       (inserted
        (let ((text (concat (if copy "Copied to " "Refiled to ")
                            (emacsvox-org--refile-location inserted source)))
              (facts (emacsvox-org--feedback-facts
                      (if agenda 'org-agenda-entry 'org-content) 'object-changed
                      (cond (copy 'refile-copied) (agenda 'agenda-entry-refiled)
                            (t 'refile-completed)))))
          (if (and source (eq source (car emacsvox-org--capture-refile)))
              (setcdr emacsvox-org--capture-refile
                      (lambda () (emacsvox-org--capture-result text facts 'state-change 'yank-object)))
            (emacsvox-org--submit-text text facts 'state-change 'yank-object))))
       ;; Org restores the original windows after a prefix visit during capture.
       ((and source (eq source (car emacsvox-org--capture-refile))) nil)
       ((or (member prefix '((4) (16)))
            (and prefix (or (not (eq origin (window-buffer))) (/= start (window-point)))))
        (emacsvox-org--present-refile-visit))))))

(defun emacsvox-org--refile-copy (original arguments)
  "Run ORIGINAL with ARGUMENTS using a private kill ring for the transfer.
Org 9.7 consults the clipboard while copying.  Keep the actual clipboard,
its filters and the previous kill out of this internal operation."
  (let ((kill-ring nil) (kill-ring-yank-pointer nil)
        (interprogram-paste-function nil) (interprogram-cut-function nil)
        (kill-transform-function nil))
    (apply original arguments)))

(defun emacsvox-org--refile-transfer (original &rest arguments)
  "Let ORIGINAL refile the selected text with ARGUMENTS and its speech marks.
Both Org versions record the source bounds before inserting.  Org 9.7
pastes the latest kill and Org 9.8 passes a plain subtree to the paste.
Use the recorded span only for the internal paste that consumes this copy."
  (let ((source (current-buffer))
        (region (org-region-active-p))
        (copy (symbol-function 'org-copy-subtree))
        (kill (symbol-function 'org-kill-new))
        (record (symbol-function 'org-save-markers-in-region))
        (paste (symbol-function 'org-paste-subtree))
        copying selection tree folded)
    (cl-letf
        (((symbol-function 'org-copy-subtree)
          (lambda (&rest args)
            (if (and (not tree) (eq source (current-buffer))
                     (nth 2 args) (not (cadr args)))
                (let ((org-subtree-clip "") (org-subtree-clip-folded nil))
                  (setq copying t)
                  (unwind-protect
                      (prog1 (emacsvox-org--refile-copy copy args)
                        (setq folded org-subtree-clip-folded))
                    (setq copying nil)))
              (apply copy args))))
         ((symbol-function 'org-kill-new)
          (lambda (&rest args)
            (if (and region (eq source (current-buffer)) (null tree))
                (prog1 (emacsvox-org--refile-copy kill args)
                  (setq selection (car args)))
              (apply kill args))))
         ((symbol-function 'org-save-markers-in-region)
          (lambda (start end)
            (when (and (not tree) (or copying selection) (eq source (current-buffer)))
              (let ((text (buffer-substring-no-properties start end)))
                (setq tree (emacsvox-org--marked-copy
                            (if (equal selection text) selection text) start end))))
            (funcall record start end)))
         ((symbol-function 'org-paste-subtree)
          (lambda (&optional level text yank remove)
            (if (and remove (stringp tree) (or (not text) (equal text tree)))
                ;; The private kill has already gone out of scope.
                (let ((org-subtree-clip tree) (org-subtree-clip-folded folded))
                  (setq tree 'done)
                  (funcall paste level org-subtree-clip yank nil))
              (funcall paste level text yank remove)))))
      (apply original arguments))))

(defun emacsvox-org--refile-command (target original arguments)
  "Call ORIGINAL with ARGUMENTS and report the result for interactive TARGET."
  (let ((run (if (eq target 'org-refile)
                 (apply-partially #'emacsvox-org--refile-transfer original)
               original)))
    (if (ems-interactive-p target)
        (emacsvox-org--refile run arguments (eq target 'org-agenda-refile))
      (apply run arguments))))

(defun emacsvox-org--archive (target original arguments)
  "Report a subtree archived by TARGET after calling ORIGINAL with ARGUMENTS."
  (if (not (eq ems--interactive-fn-name target))
      (apply original arguments)
    (let ((prior-message (current-message))
          (emacsvox-speak-messages nil))
      (prog1
          (apply original arguments)
        (emacsvox-org--present-message-result
         'org-content 'object-changed 'subtree-archived prior-message
         "Org subtree archived" 'state-change 'save-object)))))

(provide 'emacsvox-org-capture)

;;; emacsvox-org-capture.el ends here

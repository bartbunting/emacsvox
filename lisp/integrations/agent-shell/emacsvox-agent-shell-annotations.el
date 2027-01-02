;;; emacsvox-agent-shell-annotations.el --- Read Agent Shell comments  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Emacsvox contributors
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop agent-shell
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

;; Agent Shell keeps comments in their source buffers.  The annotation
;; package can load before the first shell, including in a diff buffer.
;; Use its items for reading and let it own edits and relocation.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'emacsvox-preamble)
(require 'emacsvox-aural-submission)

(defvar agent-shell-annotation-mode)
(defvar agent-shell-annotation--items)
(defvar emacsvox-agent-shell--viewport-submission nil)
(declare-function agent-shell-annotation--item-at-point "agent-shell-annotation" ())
(declare-function agent-shell-annotation--buffer-items "agent-shell-annotation" ())
(declare-function agent-shell-annotation--overlay-bounds "agent-shell-annotation" (item))
(declare-function agent-shell-annotation--stale-p "agent-shell-annotation" (item))
(declare-function agent-shell-annotation--make-location "agent-shell-annotation" t)
(declare-function agent-shell-annotation--restore-overlays "agent-shell-annotation" t)
(declare-function agent-shell-annotation-next "agent-shell-annotation" ())
(declare-function agent-shell-annotation-previous "agent-shell-annotation" ())
(declare-function agent-shell-cwd "agent-shell-project" ())
(declare-function emacsvox-agent-shell--session-buffer
                  "emacsvox-agent-shell-presentation" (&optional buffer))

(defconst emacsvox-agent-shell--annotation-face-voice-map
  '((agent-shell-annotation-card voice-annotate)
    (agent-shell-annotation-card-me-label voice-annotate))
  "Use the annotation voice for comments and their labels.")

(defconst emacsvox-agent-shell--annotation-unvoiced-faces
  '(agent-shell-annotation-card-bar agent-shell-annotation-selected-text)
  "Ignore the decorative bar and keep the source's own voices on selection.")

(defvar emacsvox-agent-shell--annotations-active nil
  "Non-nil when Agent Shell's annotation commands have speech support.")

(defun emacsvox-agent-shell--annotation-voice (text)
  "Give TEXT the configured annotation voice, leaving source speech intact."
  ;; Drop unrelated display properties and keep protected words marked
  ;; through the review buffer and its speech history.
  (let* ((visible (emacsvox-aural--feedback-copy text t))
         (copy (substring-no-properties visible))
         (size (length copy)) (pos 0))
    (while (< pos size)
      (let ((next (next-property-change pos visible size))
            (voice (get-text-property pos 'personality visible))
            (mark (get-text-property pos 'emacsvox-aural--password-source visible)))
        (put-text-property pos next 'personality
                           (if (emacsvox-aural-voice-inaudible-p voice)
                               'inaudible 'voice-annotate)
                           copy)
        (when mark
          (put-text-property pos next 'emacsvox-aural--password-source mark copy))
        (setq pos next)))
    copy))

(defun emacsvox-agent-shell--annotation-say (text occasion &optional icon)
  "Present annotation TEXT and ICON together for OCCASION."
  (emacsvox-aural-submit
   (emacsvox-agent-shell--annotation-voice text)
   :module 'agent-shell :occasion occasion
   :compatibility-actions (when icon (list (emacsvox-aural-compatibility-icon icon)))))

(defun emacsvox-agent-shell--annotation-location (item)
  "Return ITEM's current source location, or its original one if detached."
  (if-let* ((bounds (agent-shell-annotation--overlay-bounds item)))
      (agent-shell-annotation--make-location :start (car bounds) :end (cdr bounds))
    (map-elt item :location)))

(defun emacsvox-agent-shell--annotation-description (item &optional index total root)
  "Describe ITEM with its INDEX of TOTAL and a source name relative to ROOT."
  (let* ((location (emacsvox-agent-shell--annotation-location item))
         (start (map-elt location :line))
         (end (map-elt location :line-end))
         (name (and root (or (map-elt location :file) (map-elt location :name)
                             (emacsvox-aural--spoken-buffer-name)))))
    (concat (if (agent-shell-annotation--stale-p item) "Stale annotation" "Annotation")
            (if index (format " %d of %d. " index total) ". ")
            (when root (concat (if (file-name-absolute-p name)
                                   (file-relative-name name root) name) ". "))
            (cond ((and start end (/= start end)) (format "Lines %d to %d. " start end))
                  (start (format "Line %d. " start)))
            (map-elt item :comment))))

(defun emacsvox-agent-shell--annotation-inspect (original &rest args)
  "Read the comment anywhere on its source lines, including the last column.
For other overlays call ORIGINAL with ARGS."
  (if-let* (((bound-and-true-p agent-shell-annotation-mode))
            (item (agent-shell-annotation--item-at-point)))
      (emacsvox-agent-shell--annotation-say
       (emacsvox-agent-shell--annotation-description item) 'inspection 'mark-object)
    (apply original args)))

(defun emacsvox-agent-shell--annotation-motion (original &rest args)
  "Add one entry cue to ORIGINAL's line presentation with ARGS.
Measure movement without the display-only rows below comments.  Otherwise
Up can land on a blank row at the overlay's end, and Magit can include
the whole comment in the source line.  Restore every card before redisplay."
  (if (not (and (bound-and-true-p agent-shell-annotation-mode)
                (memq ems--interactive-fn-name
                      '(next-line previous-line magit-next-line magit-previous-line))))
      (apply original args)
    (let ((source (current-buffer))
          (from (agent-shell-annotation--item-at-point))
          (submit (symbol-function 'emacsvox-aural-submit))
          (actions (symbol-function 'emacsvox-aural-submit-actions))
          cards)
      (cl-labels
          ((present (text options)
             ;; The last column belongs to the annotation even though that
             ;; position no longer carries its overlay properties.
             (when-let* (((eq source (current-buffer)))
                         ((eq (plist-get options :occasion) 'navigation))
                         (item (agent-shell-annotation--item-at-point))
                         ((not (eq item from))))
               (setq from item)
               (push (emacsvox-aural-compatibility-icon 'mark-object)
                     (plist-get options :compatibility-actions))
               (setq text (concat
                           (emacsvox-agent-shell--annotation-voice
                            (if (agent-shell-annotation--stale-p item)
                                "Stale annotation. " "Annotation. "))
                           text)))
             (if text (apply submit text options) (apply actions options))))
        (unwind-protect
            (progn
              (dolist (item agent-shell-annotation--items)
                (when-let* ((overlay (map-elt item :overlay))
                            ((eq source (overlay-buffer overlay)))
                            (card (overlay-get overlay 'after-string)))
                  (push (cons overlay card) cards)
                  (overlay-put overlay 'after-string nil)))
              ;; Blank source lines have only actions.  In both paths the
              ;; cue and source form a single interruptible presentation.
              (cl-letf (((symbol-function 'emacsvox-aural-submit)
                         (lambda (text &rest options) (present text options)))
                        ((symbol-function 'emacsvox-aural-submit-actions)
                         (lambda (&rest options) (present nil options))))
                (apply original args)))
          (dolist (card cards)
            (overlay-put (car card) 'after-string (cdr card))))))))

(defun emacsvox-agent-shell--annotation-repeat ()
  "Allow one more bracket jump in this source buffer.
Each successful jump renews the keys.  A failed jump ends repetition."
  (let* ((source (current-buffer))
         (map (make-sparse-keymap))
         (filter (lambda (command)
                   (and (eq source (current-buffer))
                        emacsvox-agent-shell--annotations-active
                        (bound-and-true-p agent-shell-annotation-mode)
                        command))))
    ;; A transient map is terminal-wide.  A newly displayed editor must
    ;; still accept literal brackets if focus moves before the next key.
    (dolist (binding '(("[" . agent-shell-annotation-previous)
                       ("]" . agent-shell-annotation-next)))
      (define-key map (kbd (car binding))
                  (list 'menu-item "Repeat jump" (cdr binding) :filter filter)))
    (set-transient-map map)))

(defun emacsvox-agent-shell--annotation-jump ()
  "Speak the destination of an interactive annotation jump."
  (when (or (ems-interactive-p 'agent-shell-annotation-next)
            (ems-interactive-p 'agent-shell-annotation-previous))
    (when-let* ((item (agent-shell-annotation--item-at-point))
                (items (agent-shell-annotation--buffer-items))
                (index (seq-position items item #'eq)))
      (emacsvox-agent-shell--annotation-say
       (emacsvox-agent-shell--annotation-description item (1+ index) (length items))
       'navigation 'mark-object)
      (emacsvox-agent-shell--annotation-repeat))))

(defun emacsvox-agent-shell--annotation-edit (original &rest args)
  "Announce completed annotation changes by ORIGINAL with ARGS."
  (let ((command ems--interactive-fn-name))
    (if (not (and (memq command '(agent-shell-annotate agent-shell-annotation-add
                                  agent-shell-annotation-delete agent-shell-annotation-clear-all))
                  (ems-interactive-p command)))
        (apply original args)
      (let* ((count (length agent-shell-annotation--items))
             (item (agent-shell-annotation--item-at-point))
             (comment (map-elt item :comment)))
        (prog1 (apply original args)
          (cond
           ((> (length agent-shell-annotation--items) count)
            (emacsvox-agent-shell--annotation-say "Annotation added." 'edit 'mark-object))
           ((< (length agent-shell-annotation--items) count)
            (emacsvox-agent-shell--annotation-say
             (if (eq command 'agent-shell-annotation-clear-all)
                 "Annotations cleared." "Annotation deleted.") 'edit 'delete-object))
           ((memq command '(agent-shell-annotate agent-shell-annotation-add))
            (if (and item (equal comment (map-elt item :comment)))
                (emacsvox-agent-shell--annotation-say "Annotation unchanged." 'edit)
              (emacsvox-agent-shell--annotation-say
               "Annotation updated." 'edit 'modified-object)))))))))

(defun emacsvox-agent-shell--annotation-submitted (&rest _)
  "Record a direct submission during an interactive annotation send."
  (when (eq (car-safe emacsvox-agent-shell--viewport-submission) 'annotations)
    (setcar emacsvox-agent-shell--viewport-submission 'submitted)))

(defun emacsvox-agent-shell--annotation-submit (original &rest args)
  "Describe the actual route taken by ORIGINAL with ARGS.
An existing draft gets its own message from Agent Shell.  A declined
confirmation or deferred prompt must not sound like a submission."
  (if (not (ems-interactive-p 'agent-shell-annotation-submit-all))
      (apply original args)
    (let ((emacsvox-agent-shell--viewport-submission (list 'annotations))
          (count (length agent-shell-annotation--items)))
      (prog1 (apply original args)
        (when-let* ((result (pcase (car emacsvox-agent-shell--viewport-submission)
                              ('submitted "submitted") ('queued "queued")
                              ('steered "sent as steering"))))
          (emacsvox-agent-shell--annotation-say
           (format "%d %s %s." count (if (= count 1) "annotation" "annotations") result)
           'state-change 'complete))))))

;;; Review comments in open buffers

(defvar-local emacsvox-agent-shell--annotation-rows nil
  "Pairs of source buffer and item in review order.
Keep them off the displayed text so copying a comment copies no source data.")

(defun emacsvox-agent-shell--annotation-entries (root)
  "Collect comments under ROOT in source order within each live buffer.
Do not visit files or start shells.  Detached comments keep their original
location, even when ordinary jumps can no longer reach them."
  (let (entries)
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (when (and (bound-and-true-p agent-shell-annotation--items)
                   (string-prefix-p root (expand-file-name
                                          (or buffer-file-name default-directory))))
          (agent-shell-annotation--restore-overlays)
          (dolist (item (agent-shell-annotation--buffer-items))
            (let ((file (map-nested-elt item '(:location :file))))
              (when (or (not file) (string-prefix-p root (expand-file-name file)))
                (push (cons buffer item) entries)))))))
    (nreverse entries)))

(defun emacsvox-agent-shell--annotation-row ()
  "Return the live source and item for the current review row."
  (let* ((entry (nth (1- (line-number-at-pos)) emacsvox-agent-shell--annotation-rows))
         (buffer (car entry)))
    (unless (and (buffer-live-p buffer)
                 (memq (cdr entry) (buffer-local-value 'agent-shell-annotation--items buffer)))
      (user-error "Annotation no longer available. Press g to refresh"))
    entry))

(defun emacsvox-agent-shell--annotation-read-row ()
  "Read the selected annotation with its position in the list."
  (interactive)
  (let ((index (line-number-at-pos))
        (count (length emacsvox-agent-shell--annotation-rows))
        (text (emacsvox-aural-source-substring (pos-bol) (pos-eol))))
    (emacsvox-agent-shell--annotation-say
     (format "%d of %d. %s" index count text) 'navigation 'mark-object)))

(defun emacsvox-agent-shell--annotation-step (&optional backward)
  "Move one annotation forward, or BACKWARD when requested."
  (interactive)
  (beginning-of-line)
  (let ((start (point)))
    (forward-line (if backward -1 1))
    (when (or (eobp) (and backward (= start (point))))
      (goto-char start)
      (user-error (if backward "First annotation" "Last annotation")))
    (emacsvox-agent-shell--annotation-read-row)))

(defun emacsvox-agent-shell--annotation-back ()
  "Read the preceding annotation."
  (interactive)
  (emacsvox-agent-shell--annotation-step t))

(defun emacsvox-agent-shell--annotation-visit ()
  "Visit the source of the selected annotation without changing its text."
  (interactive)
  (pcase-let* ((`(,source . ,item) (emacsvox-agent-shell--annotation-row))
               (start (with-current-buffer source
                        (agent-shell-annotation--restore-overlays)
                        (car (agent-shell-annotation--overlay-bounds item)))))
    (unless start (user-error "Stale annotation. The original text is gone"))
    (unless (with-current-buffer source (<= (point-min) start (point-max)))
      (user-error "Annotation outside the accessible part of the source buffer"))
    (quit-window t)
    (pop-to-buffer source)
    (goto-char start)
    (emacsvox-agent-shell--annotation-say
     (emacsvox-agent-shell--annotation-description item) 'navigation 'mark-object)))

(defun emacsvox-agent-shell--annotation-refresh (&optional backward)
  "Rebuild the current project's comments.  Start at the end for BACKWARD."
  (interactive)
  (let ((root default-directory)
        (inhibit-read-only t))
    (setq emacsvox-agent-shell--annotation-rows
          (emacsvox-agent-shell--annotation-entries root))
    (erase-buffer)
    (dolist (entry emacsvox-agent-shell--annotation-rows)
      (let ((text (with-current-buffer (car entry)
                    (emacsvox-agent-shell--annotation-description (cdr entry) nil nil root))))
        (unless (bobp) (insert "\n"))
        (insert (replace-regexp-in-string
                 "[\n\r\t]+" " " (emacsvox-agent-shell--annotation-voice text)))))
    (if emacsvox-agent-shell--annotation-rows
        (progn
          (unless backward (goto-char (point-min)))
          (beginning-of-line)
          (emacsvox-agent-shell--annotation-read-row))
      (quit-window t)
      (emacsvox-agent-shell--annotation-say "No outstanding annotations." 'navigation))))

(defun emacsvox-agent-shell--annotation-help ()
  "Speak the keys for reviewing comments."
  (interactive)
  (emacsvox-agent-shell--annotation-say
   (concat "Up and Down move between comments. Space repeats. "
           "Return visits the source. g refreshes. q closes the list.")
   'inspection))

(defun emacsvox-agent-shell--annotation-quit ()
  "Close the temporary list and return to the original window."
  (interactive)
  (tts-stop)
  (quit-window t))

(defvar emacsvox-agent-shell-annotation-list-mode-map
  (let ((map (make-sparse-keymap)))
    (dolist (key '("n" "]" "<down>" "C-n"))
      (define-key map (kbd key) #'emacsvox-agent-shell--annotation-step))
    (dolist (key '("p" "[" "<up>" "C-p"))
      (define-key map (kbd key) #'emacsvox-agent-shell--annotation-back))
    (define-key map (kbd "SPC") #'emacsvox-agent-shell--annotation-read-row)
    (define-key map (kbd "?") #'emacsvox-agent-shell--annotation-help)
    (define-key map (kbd "g") #'emacsvox-agent-shell--annotation-refresh)
    (define-key map (kbd "RET") #'emacsvox-agent-shell--annotation-visit)
    (define-key map (kbd "q") #'emacsvox-agent-shell--annotation-quit)
    map)
  "Keys for reviewing a project's annotations.")

(define-derived-mode emacsvox-agent-shell-annotation-list-mode special-mode
  "Agent annotations"
  "Review outstanding comments.  Use the arrows to move and RET to visit.
Press SPC to repeat the current comment or ? for help."
  :interactive nil
  (setq-local truncate-lines t))

(defun emacsvox-agent-shell-list-annotations (&optional backward)
  "List outstanding Agent Shell annotations in the current project.
Open the first comment, or the last with a prefix argument BACKWARD.
Use Up and Down to read comments, SPC to repeat and RET to visit the
source.  Press g to refresh, ? for help or q to close the list.  Comments
whose source has disappeared remain available for review."
  (interactive "P")
  (unless emacsvox-agent-shell--annotations-active
    (user-error "Agent Shell annotations are unavailable"))
  (let* ((source (if (derived-mode-p 'agent-shell-viewport-view-mode
                                     'agent-shell-viewport-edit-mode)
                     (emacsvox-agent-shell--session-buffer)
                   (current-buffer)))
         (root (with-current-buffer source
                 (require 'agent-shell-project)
                 (file-name-as-directory (agent-shell-cwd)))))
    (pop-to-buffer (generate-new-buffer "*Agent Shell annotations*"))
    (emacsvox-agent-shell-annotation-list-mode)
    (setq-local default-directory root)
    (emacsvox-agent-shell--annotation-refresh backward)))

;;; Activation

(defun emacsvox-agent-shell--annotation-keys ()
  "Offer bracket jumps only where the source buffer has no binding.
Refresh after a major mode change since comments survive a file revert."
  (setq minor-mode-overriding-map-alist
        (assq-delete-all 'emacsvox-agent-shell--annotations-active
                         (copy-sequence minor-mode-overriding-map-alist)))
  (remove-hook 'after-change-major-mode-hook #'emacsvox-agent-shell--annotation-keys t)
  (when (and emacsvox-agent-shell--annotations-active
             (bound-and-true-p agent-shell-annotation-mode))
    (let ((map (make-sparse-keymap)))
      (dolist (binding '(("C-c [" . agent-shell-annotation-previous)
                         ("C-c ]" . agent-shell-annotation-next)))
        (let ((key (kbd (car binding))))
          (when (and (keymapp (key-binding (kbd "C-c") nil t))
                     (not (key-binding key nil t)))
            (define-key map key (cdr binding)))))
      (push (cons 'emacsvox-agent-shell--annotations-active map)
            minor-mode-overriding-map-alist))
    (add-hook 'after-change-major-mode-hook #'emacsvox-agent-shell--annotation-keys nil t)))

(put 'emacsvox-agent-shell--annotation-keys 'permanent-local-hook t)

(defconst emacsvox-agent-shell--annotation-advice
  '((agent-shell-annotation-add :around emacsvox-agent-shell--annotation-edit)
    (agent-shell-annotation-delete :around emacsvox-agent-shell--annotation-edit)
    (agent-shell-annotation-clear-all :around emacsvox-agent-shell--annotation-edit)
    (agent-shell-annotation-submit-all :around emacsvox-agent-shell--annotation-submit)
    (shell-maker-submit :after emacsvox-agent-shell--annotation-submitted)
    (agent-shell-annotation-next :after emacsvox-agent-shell--annotation-jump)
    (agent-shell-annotation-previous :after emacsvox-agent-shell--annotation-jump)
    (emacsvox-speak-overlay-properties :around emacsvox-agent-shell--annotation-inspect)
    (next-line :around emacsvox-agent-shell--annotation-motion)
    (previous-line :around emacsvox-agent-shell--annotation-motion)
    (magit-next-line :around emacsvox-agent-shell--annotation-motion)
    (magit-previous-line :around emacsvox-agent-shell--annotation-motion))
  "Commands with feedback while the annotation package is active.")

(defun emacsvox-agent-shell--annotations-enable (&optional disable)
  "Enable feedback for installed annotation commands, or DISABLE it."
  (when (featurep 'agent-shell-annotation)
    (setq emacsvox-agent-shell--annotations-active (not disable))
    (dolist (entry emacsvox-agent-shell--annotation-advice)
      (pcase-let ((`(,command ,where ,function) entry))
        (if disable
            (advice-remove command function)
          ;; The line reader must see the source position before movement,
          ;; regardless of the order in which core and Magit advice load.
          (unless (advice-member-p function command)
            (advice-add command where function '((depth . -20)))))))
    (if disable
        (remove-hook 'agent-shell-annotation-mode-hook #'emacsvox-agent-shell--annotation-keys)
      (add-hook 'agent-shell-annotation-mode-hook #'emacsvox-agent-shell--annotation-keys))
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (when (bound-and-true-p agent-shell-annotation-mode)
          (emacsvox-agent-shell--annotation-keys))))))

(with-eval-after-load 'agent-shell-annotation
  (voice-setup-add-map emacsvox-agent-shell--annotation-face-voice-map)
  (emacsvox-agent-shell--annotations-enable))

(provide 'emacsvox-agent-shell-annotations)
;;; emacsvox-agent-shell-annotations.el ends here

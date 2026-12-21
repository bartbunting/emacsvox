;;; emacsvox-helm.el --- Speech-enable HELM  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2007, 2011, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop helm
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
;; HELM == Smart narrowing/selection in emacs This module
;; speech-enables Helm interaction.  See tvr/helm-prepare.el in the
;; GitHub repository for my helm setup.  that file provides convenient
;; emacsvox-centric keybindings for Helm interaction.

;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-google)
(require 'emacsvox-preamble)
(declare-function helm-buffer-get "ext:helm-lib" ())
(declare-function emacsvox--mark-printed-value "emacsvox-advice-editing"
                  (start end value &optional sensitive))

;;;  Setup Helm Hooks:

(defun emacsvox--advice-helm-mode-after (&rest _)
  "Cue state of helm mode."
  (when (ems-interactive-p 'helm-mode)
    (emacsvox-icon (if helm-mode 'on 'off))
    (message "Turned %s helm-mode" (if helm-mode "on" "off"))))

(declare-function emacsvox-minibuffer-setup-hook "emacsvox-advice-input" nil)

(defun emacsvox-helm-before-initialize-hook ()
  "Remove emacsvox minibuffer setup hook."
  (emacsvox-icon 'complete)
  (remove-hook 'minibuffer-setup-hook #'emacsvox-minibuffer-setup-hook))

                                        ;(add-hook
                                        ;'helm-minibuffer-set-up-hook
(defun emacsvox-helm-cleanup-hook ()
  "Restore Emacsvox's minibuffer setup hook."
  (add-hook 'minibuffer-setup-hook #'emacsvox-minibuffer-setup-hook))

(defvar helm-selection-overlay)
(defvar helm-sources)
(defvar helm-async-processes)
(declare-function helm-update-source-p "ext:helm-core" (source))

(defvar-local emacsvox-helm--result nil
  "Last state of this list, either `waiting', `empty' or `selected'.")

(defvar-local emacsvox-helm--last-source nil
  "Position of the last source read in a list with multiple sources.")

(defun emacsvox-helm--source-title (start)
  "Return the visible heading when the choice at START enters a source."
  ;; A process source is a copy with extra bookkeeping for each batch.
  (let* ((source (get-text-property start 'helm-cur-source))
         (index (and (cdr helm-sources)
                     (cl-position (assq 'name source) helm-sources
                                  :key (lambda (item) (assq 'name item))
                                  :test #'equal)))
         (previous emacsvox-helm--last-source))
    (setq emacsvox-helm--last-source index)
    (when-let* (((and index (not (eq previous index))))
                (end (previous-single-property-change start 'helm-header))
                (beg (previous-single-property-change end 'helm-header nil (point-min)))
                ((get-text-property beg 'helm-header)))
      ;; Helm can replace the header with a string computed for this
      ;; display.  Don't call the source's header function a second time.
      (let ((display (get-char-property beg 'display))
            (title (emacsvox-aural-source-substring beg end)))
        (when (stringp display)
          (setq title
                (if (string-search title display)
                    (with-temp-buffer
                      (insert display)
                      (emacsvox--mark-printed-value (point-min) (point-max) title)
                      (buffer-string))
                  display)))
        (concat (emacsvox-aural--feedback-copy title t) ". ")))))

(defun emacsvox-helm--selection ()
  "Return the live selection overlay in this results buffer, if any."
  (and (overlayp helm-selection-overlay)
       (eq (current-buffer) (overlay-buffer helm-selection-overlay))
       (< (overlay-start helm-selection-overlay) (overlay-end helm-selection-overlay))
       helm-selection-overlay))

(defun emacsvox-helm--active-p ()
  "Return non-nil for the results of the current Helm prompt."
  (when-let* ((window (active-minibuffer-window)))
    (eq (current-buffer)
        (with-current-buffer (window-buffer window)
          (and (bound-and-true-p helm--minor-mode) (get-buffer (helm-buffer-get)))))))

(defun emacsvox-helm--no-match (&optional opening)
  "Announce the empty list, preserving the prompt on OPENING."
  (setq emacsvox-helm--result 'empty emacsvox-helm--last-source nil)
  (emacsvox-aural-submit
   "No match" :module 'helm :occasion 'navigation
   :facts '(:role candidate :completion-index -1 :events (operation-failed))
   :delivery-policy (when (or opening (not tts-stop-immediately)) 'ordered)
   :interruption-policy (if (or opening (not tts-stop-immediately)) 'none 'lane)))

(defun emacsvox-helm--position (start)
  "Return the zero-based index at START and total number of choices.
Helm numbers candidates separately in each source.  Each number
covers a whole label, including its continuation lines."
  (let ((pos (point-min)) (count 0) index)
    (while (< pos (point-max))
      (when (get-text-property pos 'helm-cand-num)
        (when (= pos start) (setq index count))
        (cl-incf count))
      (setq pos (next-single-property-change pos 'helm-cand-num nil (point-max))))
    (and index (cons index count))))

(defvar helm-marked-candidates)
(declare-function helm-unmark-all "ext:helm-core" ())

(defun emacsvox-helm--label (overlay)
  "Return the displayed label in OVERLAY without its terminating newline."
  (emacsvox-aural--feedback-copy
   (emacsvox-aural-source-substring (overlay-start overlay) (1- (overlay-end overlay))) t))

(defun emacsvox-helm--describe (label position &optional total moved)
  "Identify LABEL at POSITION with the TOTAL marked.
When the selection MOVED, give the position and total with the destination."
  (let ((text
         (concat label
                 (when (and position (not moved))
                   (propertize (format " %d of %d" (1+ (car position)) (cdr position))
                               'personality 'voice-bolden))
                 (when (and total (not moved)) (format ", %d marked" total)))))
    (if position
        (propertize text emacsvox-aural-object-property (list 'helm-candidate (car position)))
      text)))

(defun emacsvox-helm--present-choice (&optional follow total)
  "Read the selected label and TOTAL marks.  FOLLOW preserves prior feedback."
  (when-let* ((overlay (emacsvox-helm--selection))
              (start (overlay-start overlay))
              (end (1- (overlay-end overlay)))
              ((< start end)))
    (setq emacsvox-helm--result 'selected)
    (let* ((marked (cl-some (lambda (o) (overlay-get o 'visible-mark)) (overlays-at start)))
           (label (concat (emacsvox-helm--source-title start)
                          (when marked "Marked ") (emacsvox-helm--label overlay)))
           (position (emacsvox-helm--position start))
           (marks (or total (and helm-marked-candidates (length helm-marked-candidates)))))
      (emacsvox-aural-submit
       (emacsvox-helm--describe label position marks)
       :module 'helm :occasion 'navigation
       :facts (append (list :role 'candidate :states (if marked '(selected marked) '(selected))
                            :events '(focus-entered))
                      (when position (list :completion-index (car position))))
       :delivery-policy (when (or follow (not tts-stop-immediately)) 'ordered)
       :interruption-policy (if (or follow (not tts-stop-immediately)) 'none 'lane)))))

(defun emacsvox-helm--search-ended (process _event)
  "Check for an empty result when PROCESS exits without producing a row.
Helm runs its update hook on output.  A successful search can have
no output at all.  Ignore cancelled searches and earlier prompts."
  (when (and (eq (process-status process) 'exit)
             (zerop (process-exit-status process))
             (not (eq (process-filter process) t))
             (assq process helm-async-processes)
             (active-minibuffer-window))
    (when-let* ((buffer (get-buffer (helm-buffer-get))))
      (with-current-buffer buffer
        (when (eq emacsvox-helm--result 'waiting)
          (emacsvox-helm--check-results))))))

(defun emacsvox-helm--pending-p ()
  "Watch the active search processes and return non-nil while any run."
  (let (waiting)
    (dolist (entry helm-async-processes waiting)
      (let ((process (car entry)))
        (when (process-live-p process)
          (setq waiting t)
          (unless (advice-function-member-p #'emacsvox-helm--search-ended
                                            (process-sentinel process))
            (add-function :after (process-sentinel process)
                          #'emacsvox-helm--search-ended)))))))

(defun emacsvox-helm--check-results (&optional reason)
  "Check the current list after a refresh, opening or deliberate move.
REASON is `opening' or `move' for an explicit request.  An asynchronous
source can select its first match without running the movement hook."
  (when (emacsvox-helm--active-p)
    (cond
     ((emacsvox-helm--selection)
      (when (or (eq reason 'opening) (eq emacsvox-helm--result 'waiting))
        (emacsvox-helm--present-choice (eq reason 'opening))))
     ((or (not (cl-some #'helm-update-source-p helm-sources))
          (emacsvox-helm--pending-p))
      (setq emacsvox-helm--result 'waiting))
     ((or reason (not (eq emacsvox-helm--result 'empty)))
      (emacsvox-helm--no-match (eq reason 'opening))))))

(defun emacsvox-helm--check-move ()
  "Repeat an empty result after deliberate movement in the minibuffer."
  (when (memq this-command '(helm-next-line helm-previous-line
                             helm-next-page helm-previous-page
                             helm-scroll-up helm-scroll-down
                             helm-beginning-of-buffer helm-end-of-buffer
                             helm-next-source helm-previous-source))
    (with-current-buffer (helm-buffer-get)
      (emacsvox-helm--check-results 'move))))

(defun emacsvox-helm--open ()
  "Read the initial choice after Helm applies preselection and the prompt runs."
  (remove-hook 'post-command-hook #'emacsvox-helm--open t)
  (with-current-buffer (helm-buffer-get)
    (setq emacsvox-helm--last-source nil)
    (emacsvox-helm--check-results 'opening)))

(defun emacsvox-helm--setup ()
  "Wait for the first display of this Helm minibuffer."
  (add-hook 'post-command-hook #'emacsvox-helm--check-move 90 t)
  (add-hook 'post-command-hook #'emacsvox-helm--open 90 t))

(defvar emacsvox-helm--moving nil
  "Non-nil during a Helm move, set to the results buffer on a selection.")

(defun emacsvox-helm--mark-result (before start label)
  "Report changes since BEFORE, identifying the initial row START by LABEL.
A counted toggle can both add and remove marks.  Helm pushes new
entries before the surviving pairs, including marks outside the filter."
  (let* ((total (length helm-marked-candidates))
         (added (cl-loop for mark in helm-marked-candidates
                         until (memq mark before) count t))
         (removed (- (+ (length before) added) total))
         (icon (cond ((and (> added 0) (> removed 0)) 'modified-object)
                     ((> added 0) 'mark-object)
                     ((> removed 0) 'deselect-object)))
         (row (and label (= 1 (+ added removed)) (emacsvox-helm--position start)))
         (selection (emacsvox-helm--selection))
         (moved (and label selection (/= start (overlay-start selection)))))
    (when (or icon (not label))
      (emacsvox-aural-submit
       (cond
        (row
         (emacsvox-helm--describe
          (concat (if (> added 0) "Marked " "Unmarked ") label)
          row total moved))
        ((and label moved)
         (cond ((zerop removed) (format "%d marked" added))
               ((zerop added) (format "%d unmarked" removed))
               (t (format "%d marked, %d unmarked" added removed))))
        (t (format "%d marked" total)))
       :module 'helm :occasion 'state-change
       :facts (append
               (if row
                   (append (list :role 'candidate :completion-index (car row))
                           (when (or (> added 0) (not moved))
                             (list :states (append (unless moved '(selected))
                                                   (when (> added 0) '(marked))))))
                 '(:role field :field-kind summary))
               (when icon '(:events (operation-completed))))
       :delivery-policy 'ordered :interruption-policy 'lane
       :compatibility-actions (when icon (list (emacsvox-aural-compatibility-icon icon)))))
    (when moved (emacsvox-helm--present-choice t total))))

(defun emacsvox-helm--mark-around (original &rest args)
  "Let ORIGINAL with ARGS finish marking before reading the new selection."
  (let* ((command ems--interactive-fn-name)
         (single (memq command '(helm-toggle-visible-mark helm-toggle-visible-mark-forward
                                 helm-toggle-visible-mark-backward)))
         (buffer (and (or single (memq command '(helm-mark-all helm-toggle-all-marks
                                                 helm-unmark-all)))
                      (ems-interactive-p command)
                      (get-buffer (helm-buffer-get)))))
    (if (not (and buffer (with-current-buffer buffer (emacsvox-helm--active-p))))
        (apply original args)
      (let* ((before (buffer-local-value 'helm-marked-candidates buffer))
             (selection (with-current-buffer buffer (emacsvox-helm--selection)))
             (start (when selection (overlay-start selection)))
             (label (and single start (with-current-buffer buffer (emacsvox-helm--label selection))))
             (emacsvox-helm--moving t))
        (if (or selection (and before (memq command '(helm-toggle-all-marks helm-unmark-all))))
            (prog1
                ;; A filter can leave marks without a current source.  In
                ;; that case Helm's toggle tries to mark an empty list.
                (if (and (not selection) (eq command 'helm-toggle-all-marks))
                    (helm-unmark-all)
                  (apply original args))
              (when (buffer-live-p buffer)
                (with-current-buffer buffer
                  (emacsvox-helm--mark-result before start label))))
          (with-current-buffer buffer (emacsvox-helm--no-match)))))))

(defun emacsvox-helm--final-choice (original &rest args)
  "Read the choice once ORIGINAL finishes moving with ARGS.
A refresh can visit the first result and a heading before restoring
the selection.  A counted move visits each intermediate row."
  (if (or emacsvox-helm--moving (not (car args)) (equal (car args) 1))
      (apply original args)
    (let ((emacsvox-helm--moving t))
      (prog1 (apply original args)
        (when (buffer-live-p emacsvox-helm--moving)
          (with-current-buffer emacsvox-helm--moving
            (emacsvox-helm--present-choice)))))))

(defun emacsvox-helm-cue-update ()
  "Speak the current Helm choice and its position."
  ;; Helm moves to a temporary first choice before entering the minibuffer.
  (when (emacsvox-helm--active-p)
    (if emacsvox-helm--moving
        (setq emacsvox-helm--moving (current-buffer))
      (emacsvox-helm--present-choice))))

(add-hook 'helm-minibuffer-set-up-hook #'emacsvox-helm--setup)
(add-hook 'helm-move-selection-after-hook #'emacsvox-helm-cue-update 'at-end)
(add-hook 'helm-after-update-hook #'emacsvox-helm--check-results 'at-end)
(defvar helm-current-buffer)
(defvar helm-saved-current-source)
(declare-function emacsvox-speak--destination "emacsvox-speak-status")

(defun emacsvox-helm--after-action ()
  "Let an executed command or edit give its own result after Helm exits."
  (unless (memq this-command '(helm-kill-selection-and-quit helm-insert-or-copy))
    ;; M-x changes `this-command' to the command it ran.  Inspect the
    ;; selected row without asking Helm to position the selection again.
    (let* ((source
            (or helm-saved-current-source
                (when-let* ((buffer (get-buffer (helm-buffer-get))))
                  (with-current-buffer buffer
                    (when-let* ((row (emacsvox-helm--selection)))
                      (get-text-property (overlay-start row) 'helm-cur-source))))))
           (actions (cdr (assq 'action source))))
      (cond
       ((or (eq ems--interactive-fn-name 'helm-M-x)
            (eq actions 'helm-type-command-actions)) nil)
       ((and (eq actions 'helm-type-buffer-actions)
             (not (eq helm-current-buffer (window-buffer))))
        (let ((emacsvox-aural-submission-module 'helm))
          (emacsvox-speak--destination 'open-object 'all)))
       (t (emacsvox-speak-mode-line))))))

(add-hook 'helm-after-action-hook #'emacsvox-helm--after-action 'at-end)

;;;  Advice helm-google-suggest to filter results:

(declare-function eww-display-dom-by-id-list  "emacsvox-eww.el" (id-list))

(defun emacsvox--advice-helm-google-suggest-before (&rest _)
  "setup emacsvox post-processing-hook"
  (add-hook 'emacsvox-eww-post-hook
            #'(lambda nil
                (let
                    ((emacsvox-google-toolbelt
                      (emacsvox-google-toolbelt)))
                  (eww-display-dom-by-id-list '("center_col" "rhs"))))))

;;;  Advice helm-recenter-top-bottom-other-window:

(defun emacsvox--advice-helm-recenter-top-bottom-other-window-after (&rest _)
  "Speak current selection."
  (when (ems-interactive-p 'helm-recenter-top-bottom-other-window)
    (with-current-buffer (helm-buffer-get)
      (emacsvox-icon 'scroll) (emacsvox-speak-line))))

;;;  Advice helm-yank-selection

(declare-function emacsvox-advice-completion--typed-text "emacsvox-advice-completion")
(declare-function emacsvox--text-for-insertion "emacsvox-advice-editing")
(declare-function emacsvox--protect-buffer-name "emacsvox-advice-input")

(defun emacsvox-helm--buffer-label (args)
  "Keep title protection on the name in ARGS before Helm decorates or clips it."
  (if (fboundp 'emacsvox--protect-buffer-name)
      (cons (emacsvox--protect-buffer-name (car args)) (cdr args))
    args))

(defvar emacsvox-helm--copying nil)
(defvar emacsvox-helm--exit-edit nil
  "Edit a Helm command has asked to run after the prompt exits.")
(defvar emacsvox--message-presenter)
(declare-function emacsvox--observe-copy "emacsvox-advice-editing")
(declare-function emacsvox--present-copy "emacsvox-advice-editing")
(declare-function emacsvox--yank-text "emacsvox-advice")
(declare-function emacsvox--present-yank "emacsvox-advice")

(defun emacsvox-helm--copy (function args)
  "Report what FUNCTION actually saves with ARGS after Helm exits."
  (let* ((outer emacsvox--message-presenter)
         (emacsvox--message-presenter
          (lambda (args text)
            (or (equal (car args) "Saved to kill-ring: %s")
                (and outer (funcall outer args text)))))
         (copy (emacsvox--observe-copy function args t 'declined)))
    (when (cdr copy) (emacsvox--present-copy 'helm (cdr copy)))
    (car copy)))

(defun emacsvox-helm--insert (function args)
  "Read the range inserted by FUNCTION with ARGS in the original buffer."
  (let* ((buffer (if (buffer-live-p helm-current-buffer)
                     helm-current-buffer (current-buffer)))
         (start (with-current-buffer buffer (point))))
    (prog1 (apply function args)
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (save-mark-and-excursion
            (set-marker (mark-marker) start)
            (emacsvox--present-yank nil 'helm)))))))

(defun emacsvox-helm--after-exit (original function &rest args)
  "Wrap FUNCTION only for an interactive copy or insertion via ORIGINAL.
Helm computes ARGS in the prompt and runs the edit after restoring
the destination.  A filtered list may still supply marked values."
  (cond
   ((not emacsvox-helm--exit-edit) (apply original function args))
   ((and (null (car args)) (emacsvox-helm--refuse-empty)) nil)
   (t
    (let ((edit emacsvox-helm--exit-edit))
      (apply original (lambda (&rest values) (funcall edit function values)) args)))))

(defun emacsvox-helm--set-input (original args)
  "Read the pattern set by ORIGINAL with ARGS, including a refused copy."
  (let* ((copy (emacsvox--observe-copy original args t 'declined))
         (declined (eq (cdr copy) 'declined))
         (text (emacsvox--yank-text (minibuffer-prompt-end) (point-max))))
    (emacsvox-aural-submit
     (if declined (concat text ". Nothing copied") text)
     :module 'helm :occasion 'edit
     :facts (list :events '(object-changed)
                  :kill-ring-result (if declined 'copy-declined 'copy))
     :compatibility-actions (list (emacsvox-aural-compatibility-icon 'yank-object))
     ;; A second key can close this prompt before the idle queue runs.
     :delivery-policy 'ordered :interruption-policy 'lane)
    (car copy)))

(defun emacsvox-helm--refuse-empty ()
  "Report an empty selection in the active menu.  Return non-nil on refusal."
  (when-let* ((buffer (get-buffer (helm-buffer-get))))
    (with-current-buffer buffer
      (when (and (emacsvox-helm--active-p) (not (emacsvox-helm--selection)))
        (emacsvox-helm--no-match)
        t))))

(defun emacsvox-helm--copy-around (original &rest args)
  "Follow the selection ORIGINAL uses with ARGS for an interactive edit."
  (let* ((command ems--interactive-fn-name)
         (emacsvox-helm--copying
          (memq command '(helm-yank-selection helm-kill-selection-and-quit)))
         (emacsvox-helm--exit-edit
          (pcase command
            ('helm-insert-or-copy
             (if (car args) #'emacsvox-helm--copy #'emacsvox-helm--insert))
            ('helm-kill-selection-and-quit #'emacsvox-helm--copy))))
    (cond
     ((and emacsvox-helm--copying (emacsvox-helm--refuse-empty)) nil)
     ((ems-interactive-p 'helm-yank-selection)
      (emacsvox-helm--set-input original args))
     (t (apply original args)))))

(defun emacsvox-helm--selection-for-copy (value)
  "Keep speech marks when Helm formats VALUE as text for the kill ring."
  (if (not emacsvox-helm--copying) value
    ;; Only the first selection is formatted for copying.  Helm can ask
    ;; for the buffer object again when it closes the prompt.
    (setq emacsvox-helm--copying nil)
    (emacsvox-helm--value-for-copy value helm-selection-overlay)))

(defun emacsvox-helm--copy-label (value start end)
  "Keep speech marks between START and END when the label matches VALUE."
  (if (and (= (- end start) (length value))
           (equal value (buffer-substring-no-properties start end)))
      (emacsvox--text-for-insertion
       (emacsvox-advice-completion--typed-text value start end))
    value))

(defun emacsvox-helm--value-for-copy (value overlay)
  "Keep speech marks from OVERLAY on matching text.  Leave distinct values intact."
  (cond
   ((and (buffer-live-p value) (fboundp 'emacsvox--protect-buffer-name))
    (let* ((name (buffer-name value))
           (copy (emacsvox--protect-buffer-name name)))
      (if (eq name copy) value copy)))
   ((and (stringp value) (overlayp overlay))
    (if-let* ((buffer (overlay-buffer overlay)))
        (with-current-buffer buffer
          ;; The selection includes the terminating newline.
          (emacsvox-helm--copy-label value (overlay-start overlay) (1- (overlay-end overlay))))
      ;; A filtered-out mark retains its label after the overlay evaporates.
      (if-let* ((label (overlay-get overlay 'string)) ((stringp label)))
          (with-temp-buffer
            (let ((inhibit-modification-hooks t)) (insert label))
            (emacsvox-helm--copy-label value (point-min) (1- (point-max))))
        value)))
   (t value)))

(defvar helm-visible-mark-overlays)

(defun emacsvox-helm--values-for-insertion (values)
  "Keep speech marks as Helm formats VALUES for insertion or copying.
Helm passes the same objects it stored on the mark overlays.  Match
by identity so equal labels can carry different voices and masks."
  (if (not (ems-interactive-p 'helm-insert-or-copy)) values
    (with-current-buffer (helm-buffer-get)
      (mapcar (lambda (value)
                (let ((mark (cl-find value helm-visible-mark-overlays
                                     :test #'eq :key (lambda (o) (overlay-get o 'real)))))
                  (emacsvox-helm--value-for-copy value (or mark helm-selection-overlay))))
              values))))

(defvar helm-help-default-prompt)

(defun emacsvox-helm--help-loop (original &rest args)
  "Read the first line before ORIGINAL waits for Help commands with ARGS.
Helm displays a key hint after each step.  Read it with the first
line when messages are on.  Leave other questions audible."
  (let ((reader (symbol-function 'emacsvox--read-key-prompt))
        (buffer (current-buffer))
        (heading (emacsvox-aural-source-substring (pos-bol) (pos-eol)))
        seen)
    (emacsvox-aural-submit
     (if emacsvox-speak-messages (concat heading " " helm-help-default-prompt) heading)
     :module 'helm :occasion 'inspection
     :compatibility-actions (list (emacsvox-aural-compatibility-icon 'open-object))
     :delivery-policy 'ordered :interruption-policy 'lane)
    (cl-letf (((symbol-function 'emacsvox--read-key-prompt)
               (lambda (prompt)
                 (if (and (eq buffer (current-buffer))
                          (equal prompt helm-help-default-prompt))
                     (unless seen
                       ;; Keep the prompt available for deliberate review.
                       (setq seen t)
                       (let ((emacsvox-speak-messages nil))
                         (funcall reader prompt)))
                   (funcall reader prompt)))))
      (apply original args))))

(defconst emacsvox-helm--advice
  '((helm-mode :after emacsvox--advice-helm-mode-after)
    (helm-update :around emacsvox-helm--final-choice)
    (helm-next-line :around emacsvox-helm--final-choice)
    (helm-previous-line :around emacsvox-helm--final-choice)
    (helm-toggle-visible-mark :around emacsvox-helm--mark-around)
    (helm-mark-all :around emacsvox-helm--mark-around)
    (helm-toggle-all-marks :around emacsvox-helm--mark-around)
    (helm-unmark-all :around emacsvox-helm--mark-around)
    (helm-google-suggest :before
     emacsvox--advice-helm-google-suggest-before)
    (helm-recenter-top-bottom-other-window :after
     emacsvox--advice-helm-recenter-top-bottom-other-window-after)
    (helm-help-event-loop :around emacsvox-helm--help-loop)
    (helm-marked-candidates :filter-return emacsvox-helm--values-for-insertion)
    (helm-get-selection :filter-return emacsvox-helm--selection-for-copy)
    (helm-buffer--show-details :filter-args emacsvox-helm--buffer-label)
    (helm-run-after-exit :around emacsvox-helm--after-exit)
    (helm-insert-or-copy :around emacsvox-helm--copy-around)
    (helm-yank-selection :around emacsvox-helm--copy-around)
    (helm-kill-selection-and-quit :around emacsvox-helm--copy-around))
  "Current Helm targets and their native advice functions.")

(defun emacsvox-helm--install-advice ()
  "Install advice for the Helm functions that are currently loaded."
  (dolist (entry emacsvox-helm--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target where function '((name . emacsvox)))))))

(dolist (feature '(helm-core helm-mode helm-net helm-buffers))
  (eval-after-load feature #'emacsvox-helm--install-advice))

;;;  Support helm-help

(add-hook 'helm-help-mode-after-hook (lambda () (emacsvox-icon 'close-object)))

(provide 'emacsvox-helm)

;;; emacsvox-helm.el ends here

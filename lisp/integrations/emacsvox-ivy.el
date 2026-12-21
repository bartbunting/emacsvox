;;; emacsvox-ivy.el --- Speech-enable IVY  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2007, 2011, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop ivy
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
;; IVY ==  One More Smart Completion Technique 
;; Speech-enable ivy-style completion.
;; This is still experimental and preliminary.
;; 
;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-aural-provider-workflows)
(require 'emacsvox-aural-submission)
(require 'emacsvox-aural-transport)

(defvar ivy--old-cands)
(defvar ivy--index)
(defvar ivy--window-index)
(defvar ivy--length)
(defvar ivy--prompt-extra)
(defvar ivy-exit)
(defvar ivy-last)
(defvar ivy-inhibit-action)
(defvar ivy-mark-prefix)
(defvar ivy-marked-candidates)
(defvar ivy-text)
(declare-function ivy--get-action "ivy" (state))
(declare-function ivy--get-multi-action "ivy" (state))
(declare-function ivy-state-action "ivy" (state))
(declare-function ivy-state-current "ivy" (state))
(declare-function ivy-state-collection "ivy" (state))
(declare-function ivy-state-def "ivy" (state))
(declare-function emacsvox--buffer-name-prompt-p "emacsvox-advice-input")
(declare-function emacsvox--completion-field-mask "emacsvox-advice-input")
(declare-function emacsvox--protect-yanked-range "emacsvox-advice-editing")
(declare-function emacsvox--protect-buffer-name "emacsvox-advice-input")
(declare-function emacsvox--prompt-default-copies "emacsvox-advice-input")
(declare-function emacsvox--protect-default-copies "emacsvox-advice-input")
(declare-function emacsvox-advice-completion--protect-buffer-input "emacsvox-advice-completion")
(declare-function emacsvox-minibuffer-setup-hook "emacsvox-advice-input" ())

;;;  Map Faces:

(voice-setup-add-map 
 '(
   (ivy-action voice-animate)
   (ivy-confirm-face voice-bolden)
   (ivy-current-match voice-lighten)
   (ivy-cursor voice-smoothen)
   (ivy-match-required-face voice-bolden-extra)
   (ivy-minibuffer-match-face-1 voice-monotone-extra)
   (ivy-minibuffer-match-face-2 voice-monotone-medium)
   (ivy-minibuffer-match-face-3 voice-monotone-medium)
   (ivy-minibuffer-match-face-4 voice-monotone-extra)
   (ivy-modified-buffer voice-bolden-and-animate)
   (ivy-remote voice-lighten)
   (ivy-subdir voice-smoothen)
   (ivy-virtual voice-animate)))

;;;  Interactive Commands:

(defconst emacsvox-ivy--switch-targets
  '(ivy-switch-buffer-other-window ivy-switch-buffer)
  "Ivy commands that switch buffers.")

(cl-loop
 for target in emacsvox-ivy--switch-targets
 for advice-function = (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(defun ,advice-function (&rest _)
     "speak."
     (when (ems-interactive-p ',target)
       (with-current-buffer (window-buffer (selected-window))
         (emacsvox-speak-mode-line))))))

(defconst emacsvox-ivy--navigation-targets
  '(ivy-beginning-of-buffer ivy-end-of-buffer ivy-next-line ivy-previous-line)
  "Ivy commands that move through candidates.")

(defvar-local emacsvox-ivy--last-display nil
  "Last selection and prompt status announced in this minibuffer.")

(defun emacsvox-ivy--buffer-reader-p ()
  "Return non-nil during an Ivy buffer selection."
  ;; Ivy formats the visible rows in the originating buffer.
  (and (fboundp 'emacsvox--buffer-name-prompt-p)
       (or (and (bound-and-true-p ivy-last)
                (eq (ivy-state-collection ivy-last) 'internal-complete-buffer))
           (and (bound-and-true-p ivy--minibuffer)
                (emacsvox--buffer-name-prompt-p)))))

(defvar-local emacsvox-ivy--field-mask nil
  "Protection on the editable field in this Ivy prompt.")

(defvar-local emacsvox-ivy--protected-default nil
  "Speech copy of the default with masks from the original prompt and input.")

(defun emacsvox-ivy--marked-p (choice)
  "Return non-nil when Ivy added a mark to CHOICE."
  (and (bound-and-true-p ivy-marked-candidates)
       (stringp choice) (string-prefix-p ivy-mark-prefix choice)
       (member choice ivy-marked-candidates)))

(defun emacsvox-ivy--protect-choice (choice)
  "Keep field, default and title masks on CHOICE, accounting for Ivy's mark."
  (when (stringp choice)
    (let* ((marked (emacsvox-ivy--marked-p choice))
           (start (if marked (length ivy-mark-prefix) 0))
           (name (if marked (substring choice start) choice)))
      (cond
       (emacsvox-ivy--field-mask
        (setq name (propertize name 'emacsvox-aural--password-source
                               emacsvox-ivy--field-mask)))
       ((equal name emacsvox-ivy--protected-default)
        (setq name (copy-sequence name))
        (emacsvox--protect-default-copies emacsvox-ivy--protected-default nil name))
       ((emacsvox-ivy--buffer-reader-p)
        (setq name (emacsvox--protect-buffer-name name))))
      (setq choice (if marked (concat (substring choice 0 start) name) name))))
  choice)

(defun emacsvox-ivy--protect-rows (arguments)
  "Protect visible rows in ARGUMENTS before Ivy decorates them."
  ;; Ivy can format the list in the originating buffer.
  (if-let* ((window (active-minibuffer-window)))
      (with-current-buffer (window-buffer window)
        (if (or emacsvox-ivy--protected-default (emacsvox-ivy--buffer-reader-p))
            (list (mapcar #'emacsvox-ivy--protect-choice (car arguments)))
          arguments))
    arguments))

(defun emacsvox-ivy--copy-candidates (original)
  "Let ORIGINAL copy all matches with their speech masks intact."
  (if (or (use-region-p)
          (not (or emacsvox-ivy--field-mask emacsvox-ivy--protected-default
                   (emacsvox-ivy--buffer-reader-p))))
      (funcall original)
    ;; Ivy copies the collection, which can include rows outside the display.
    (let ((ivy--old-cands (mapcar #'emacsvox-ivy--protect-choice ivy--old-cands)))
      (funcall original))))

(defun emacsvox-ivy--prepare-prompt ()
  "Protect the prompt and arrange to check the answer before exit hooks read it."
  ;; Ivy keeps its own default and rebuilds the prompt on every display.
  (when-let* (((fboundp 'emacsvox--prompt-default-copies))
              (value (ivy-state-def ivy-last))
              ((stringp value))
              ((not (string-empty-p value)))
              (source (if (emacsvox-ivy--buffer-reader-p)
                          (emacsvox--protect-buffer-name value)
                        value))
              (copy (substring-no-properties value)))
    (emacsvox--protect-default-copies source (emacsvox--prompt-default-copies value) copy)
    (when (text-property-not-all 0 (length copy) 'emacsvox-aural--password-source nil copy)
      (setq-local emacsvox-ivy--protected-default copy)))
  (emacsvox-ivy--protect-prompt)
  (add-hook 'minibuffer-exit-hook #'emacsvox-ivy--protect-input -90 t))

(defun emacsvox-ivy--protect-input ()
  "Protect the field and its suggestions as Ivy replaces the display."
  (when (and (minibufferp) (fboundp 'emacsvox--completion-field-mask))
    (save-excursion
      (goto-char (minibuffer-prompt-end))
      (let* ((end (line-end-position))
             (mask (emacsvox--completion-field-mask end emacsvox-ivy--protected-default)))
        ;; A redraw can strip the only indication that the input was private.
        (when mask (setq-local emacsvox-ivy--field-mask mask))
        (when emacsvox-ivy--field-mask
          (emacsvox--protect-yanked-range
           (if mask end (point)) (point-max) emacsvox-ivy--field-mask)))))
  (emacsvox-ivy--protect-prompt))

(defun emacsvox-ivy--protect-prompt ()
  "Protect default and title copies as Ivy rewrites the prompt and input."
  (save-excursion
    (goto-char (minibuffer-prompt-end))
    ;; Candidate rows follow the editable line.
    (save-restriction
      (narrow-to-region (point-min) (line-end-position))
      (when-let* ((marked (bound-and-true-p ivy-marked-candidates))
                  ((or emacsvox-ivy--protected-default (emacsvox-ivy--buffer-reader-p)))
                  (input (minibuffer-contents-no-properties))
                  ((member input marked)))
        (emacsvox--protect-default-copies
         (emacsvox-ivy--protect-choice input) (list (point))))
      (when-let* ((value emacsvox-ivy--protected-default))
        (save-match-data
          (let ((case-fold-search nil) copies)
            (when (equal value (minibuffer-contents-no-properties))
              (push (point) copies))
            ;; The match count shifts the default relative to the original prompt.
            (goto-char (point-min))
            (while (search-forward value (minibuffer-prompt-end) t)
              (push (match-beginning 0) copies))
            (emacsvox--protect-default-copies value copies))))
      (when (and (emacsvox-ivy--buffer-reader-p)
                 (fboundp 'emacsvox-advice-completion--protect-buffer-input))
        (emacsvox-advice-completion--protect-buffer-input
         (memq this-command '(ivy-partial ivy-partial-or-done)))))))

(defun emacsvox-ivy--display ()
  "Return the displayed selection, prompt status and total number marked."
  (list ivy--index ivy--length
        (if (< ivy--index 0) ivy-text (ivy-state-current ivy-last))
        ivy--prompt-extra (length (bound-and-true-p ivy-marked-candidates))))

(defun emacsvox-ivy--spoken-choice (choice index)
  "Apply masks and the folds over CHOICE at INDEX in Ivy's display."
  (let ((name (emacsvox-ivy--protect-choice choice))
        (case-fold-search nil)
        copy)
    ;; Ivy can format the choice differently or display it elsewhere.
    ;; Only use a local row when we can locate the name on that row.
    (when (and (minibufferp) (stringp name) (not (string-empty-p name))
               (boundp 'ivy--window-index))
      (save-excursion
        (goto-char (minibuffer-prompt-end))
        (when (or (< index 0)
                  (let ((row (+ ivy--window-index (- index ivy--index))))
                    (and (>= row 0) (zerop (forward-line (1+ row))))))
          (when-let* ((end (save-match-data (search-forward name (line-end-position) t))))
            (let* ((start (- end (length name))) (pos start))
              (while (< pos end)
                (let ((next (next-char-property-change pos end)))
                  (when (invisible-p pos)
                    (unless copy (setq copy (copy-sequence name)))
                    (put-text-property (- pos start) (- next start)
                                       emacsvox-aural-source-invisible-property t copy))
                  (setq pos next))))))))
    (or copy name)))

(defun emacsvox-ivy--present-selection (display)
  "Read the choice and its position and marks from DISPLAY."
  (pcase-let* ((`(,index ,count ,current ,extra ,total) display)
               (selected (and (<= 0 index) (< index count)))
               (marked (and selected (emacsvox-ivy--marked-p current)))
               (current (emacsvox-ivy--spoken-choice current index))
               (name (if marked (substring current (length ivy-mark-prefix)) current))
               (text (cond
                      (selected
                       (format "%d of %d, %s%s" (1+ index) count
                               (if marked "marked " "")
                               (if (equal name "") "Empty candidate" name)))
                      ((< index 0)
                       (if (string-empty-p current) "Empty input"
                         (concat "Input, " current)))
                      (t "No matches")))
               (message (concat text extra (when (> total 0) (format ", %d marked" total)))))
    (emacsvox-aural-submit
     (if selected
         (propertize message emacsvox-aural-object-property (list 'ivy-candidate index))
       message)
     :module 'ivy :occasion (if (zerop count) 'state-change 'navigation)
     :facts (append (list :role 'candidate
                          :events (if (zerop count) '(completion-input-updated)
                                    '(focus-entered))
                          :completion-index (if selected index -1))
                    (cond (marked '(:states (selected marked)))
                          (selected '(:states (selected)))))
     :compatibility-actions
     (when (and selected (memq this-command emacsvox-ivy--navigation-targets))
       (list (emacsvox-aural-compatibility-icon 'select-object))))))

(defun emacsvox-ivy-speak-selection ()
  "Speak current ivy selection."
  (emacsvox-ivy--present-selection (emacsvox-ivy--display)))

(defvar emacsvox-ivy--changing-marks nil
  "Non-nil while a marking command can still change Ivy's display.")

(defvar-local emacsvox-ivy--pending-mark nil
  "Change to announce with this command's final display.")

(defun emacsvox-ivy--change-marks (original)
  "Report actual changes after Ivy finishes ORIGINAL and redraws."
  (let ((command
         (and (bound-and-true-p ivy--minibuffer)
              (seq-find #'ems-interactive-p
                        '(ivy-mark ivy-unmark ivy-unmark-backward ivy-toggle-marks)))))
    (cond
     ((not command) (funcall original))
     ;; Ivy can retain a candidate even while the editable prompt has focus.
     ((and (not (eq command 'ivy-toggle-marks))
           (not (and (<= 0 ivy--index) (< ivy--index ivy--length))))
      (emacsvox-aural-submit
       (if (zerop ivy--length) "No matches" "Select a candidate first")
       :module 'ivy :occasion 'state-change
       :facts '(:role candidate :events (operation-failed) :completion-index -1)))
     (t
      (let ((before (copy-sequence ivy-marked-candidates))
            (origin ivy--index)
            (emacsvox-ivy--changing-marks t))
        (prog1 (funcall original)
          (unless (equal before ivy-marked-candidates)
            ;; Backward unmark moves first.  A bulk toggle can exchange
            ;; two sets of marks without changing the total.
            (let* ((row (pcase command
                          ('ivy-toggle-marks nil)
                          ('ivy-unmark-backward (max 0 ivy--index))
                          (_ origin)))
                   (delta (- (length ivy-marked-candidates) (length before)))
                   (added (if (zerop delta)
                              (emacsvox-ivy--marked-p (nth (max ivy--index 0) ivy--old-cands))
                            (> delta 0))))
              (setq emacsvox-ivy--pending-mark
                    (list num-input-keys origin row (when row (nth row ivy--old-cands))
                          (if added 'mark-object 'deselect-object)))))))))))

(defun emacsvox-ivy--present-mark (change display)
  "Announce CHANGE and the resulting selection in DISPLAY in order."
  (pcase-let* ((`(,_ ,origin ,row ,choice ,icon) change)
               (`(,index ,count ,_ ,_ ,total) display)
               (marked (eq icon 'mark-object))
               (moved (and row (/= row index)))
               (name (when row (emacsvox-ivy--spoken-choice choice row)))
               (text
                (if (not row) (format "%d marked" total)
                  (when marked (setq name (substring name (length ivy-mark-prefix))))
                  (concat (if marked "Marked " "Unmarked ")
                          (if (string-empty-p name) "Empty candidate" name)
                          (unless moved (format ", %d of %d" (1+ row) count))
                          (when (and (not moved) (> total 0))
                            (format ", %d marked" total))))))
    (emacsvox-aural-submit
     (if row
         (propertize (emacsvox-aural--feedback-copy text t)
                     emacsvox-aural-object-property (list 'ivy-candidate row))
       text)
     :module 'ivy :occasion 'state-change
     :facts (append
             (if (and row (not moved) (/= row origin))
                 '(:events (operation-completed focus-entered))
               '(:events (operation-completed)))
             (if row (list :role 'candidate :completion-index row)
               '(:role field :field-kind summary))
             (when (and row (or marked (not moved)))
               (list :states (append (unless moved '(selected)) (when marked '(marked))))))
     :interruption-policy 'lane
     :compatibility-actions (list (emacsvox-aural-compatibility-icon icon)))
    (when moved
      (let ((emacsvox-aural-submission-delivery-policy 'ordered)
            (emacsvox-aural-submission-interruption-policy 'none))
        (emacsvox-ivy--present-selection display)))))

(defun emacsvox--advice-ivy--insert-minibuffer-after (text)
  "Present the selection once when Ivy displays TEXT.
Both keyboard navigation and asynchronous results update this display."
  (when-let* (((stringp text))
              (window (active-minibuffer-window)))
    (with-current-buffer (window-buffer window)
      (when (bound-and-true-p ivy--minibuffer)
        (emacsvox-ivy--protect-input)
        (unless emacsvox-ivy--changing-marks
          (let ((display (emacsvox-ivy--display))
                (change emacsvox-ivy--pending-mark))
            (setq emacsvox-ivy--pending-mark nil)
            (cond
             ((and change (= (car change) num-input-keys))
              (emacsvox-ivy--present-mark change display))
             ((not (equal display emacsvox-ivy--last-display))
              (emacsvox-ivy--present-selection display)))
            (setq emacsvox-ivy--last-display display)))))))

(defun emacsvox--advice-ivy-read-before (prompt &rest _)
  "Speak PROMPT if normal minibuffer feedback is absent."
  (unless (memq #'emacsvox-minibuffer-setup-hook minibuffer-setup-hook)
    (emacsvox-icon 'open-object)
    (tts-speak prompt)))

(defun emacsvox-ivy--acts-on-marks-p ()
  "Return non-nil if Ivy will apply an action to the marked candidates."
  (when (bound-and-true-p ivy-marked-candidates)
    ;; A plain reader returns the highlighted text.  Ivy can also inhibit
    ;; the action or supply a different one while the prompt is active.
    (let ((action (cond ((functionp ivy-inhibit-action) ivy-inhibit-action)
                        ((not ivy-inhibit-action) (ivy--get-action ivy-last)))))
      (and action
           (or (not (eq action #'identity))
               (and (consp (ivy-state-action ivy-last))
                    (ivy--get-multi-action ivy-last)))))))

(defun emacsvox-ivy--exit-facts ()
  "Identify the accepted targets, input or cancellation of this Ivy prompt."
  (cond
   ((not (eq ivy-exit 'done))
    '(:role candidate :events (completion-session-closed)))
   ((emacsvox-ivy--acts-on-marks-p)
    ;; Several targets, or one outside the current filter, have no single
    ;; position in the visible list.  Minus one denotes raw input.
    (let ((index (and (null (cdr ivy-marked-candidates))
                      (cl-position (car ivy-marked-candidates) ivy--old-cands :test #'equal))))
      (append '(:role candidate :events (accepted) :states (marked))
              (when index (list :completion-index index)))))
   ((and (<= 0 ivy--index) (< ivy--index ivy--length)
         (not (eq this-command 'ivy-immediate-done)))
    (list :role 'candidate :events '(accepted) :completion-index ivy--index
          :states '(selected)))
   (t '(:role candidate :events (accepted) :completion-index -1))))

(defun emacsvox-ivy--minibuffer-exit (original)
  "Give the existing close cue in ORIGINAL the outcome of this Ivy session."
  (if (not (bound-and-true-p ivy--minibuffer))
      (funcall original)
    ;; Successful Ivy commands exit nonlocally.  Only the exit hook knows
    ;; whether the minibuffer actually closed with a selection.
    (emacsvox-aural-call-with-submission
     original :module 'ivy :occasion 'state-change :facts (emacsvox-ivy--exit-facts))))

(with-eval-after-load 'emacsvox-advice-input
  (advice-add 'emacsvox-minibuffer-exit-hook :around
              #'emacsvox-ivy--minibuffer-exit))

(defconst emacsvox-ivy--advice
  (append
   (mapcar
    (lambda (target)
      (list target :after
            (intern (format "emacsvox--advice-%s-after" target))))
    emacsvox-ivy--switch-targets)
   '((ivy--minibuffer-setup :after emacsvox-ivy--prepare-prompt)
     (ivy--wnd-cands-to-str :filter-args emacsvox-ivy--protect-rows)
     (ivy-kill-ring-save :around emacsvox-ivy--copy-candidates)
     (ivy-mark :around emacsvox-ivy--change-marks)
     (ivy-unmark :around emacsvox-ivy--change-marks)
     (ivy-unmark-backward :around emacsvox-ivy--change-marks)
     (ivy-toggle-marks :around emacsvox-ivy--change-marks)
     (ivy--insert-minibuffer :after emacsvox--advice-ivy--insert-minibuffer-after)
     (ivy-read :before emacsvox--advice-ivy-read-before)))
  "Current Ivy targets and their native advice functions.")

(defun emacsvox-ivy--install-advice ()
  "Install advice after the optional Ivy package loads."
  (dolist (entry emacsvox-ivy--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target where function '((name . emacsvox)))))))

(with-eval-after-load 'ivy
  (emacsvox-ivy--install-advice))

(provide 'emacsvox-ivy)

;;; emacsvox-ivy.el ends here

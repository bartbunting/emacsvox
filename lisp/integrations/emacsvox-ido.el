;;; emacsvox-ido.el --- speech-enable ido  -*- lexical-binding: t; -*-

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

;; speech-enable ido.el This is an interesting task since most of the
;; value-add provided by package ido.el is visual feedback.  Speech UI
;; Challenge: What is the most efficient means of conveying a
;; dynamically updating set of choices?  current strategy is to walk
;; the list using c-s and c-r as provided by ido Set number matches
;; shown (ido-max-prospects) to 2 or 3 using Custom so you dont hear the
;; entire list. You can also customize @var{ido-decorations} to taste.
;; See
;; @url{https://emacspeak.blogspot.com/2018/06/\
;;effective-suggest-and-complete-in-eyes.html},
;; for an article on how to reason about designing  good auditory
;; interfaces for these types of situations.
;;; Code:


;;  required modules

(require 'emacsvox-preamble)
(require 'emacsvox-aural-provider-workflows)
(require 'emacsvox-aural-source)
(require 'emacsvox-aural-submission)
(require 'ido)

(declare-function emacsvox--completion-field-mask "emacsvox-advice-input")
(declare-function emacsvox--protect-yanked-range "emacsvox-advice-editing")
(declare-function emacsvox--protect-buffer-name "emacsvox-advice-input")
(declare-function emacsvox--protect-default-copies "emacsvox-advice-input")
(declare-function emacsvox--remember-completion-default "emacsvox-advice-input")
(declare-function emacsvox--completion-table-item "emacsvox-advice-input")
(declare-function emacsvox--protect-default-choice "emacsvox-advice-input")
(declare-function emacsvox--protect-default-input "emacsvox-advice-input")
(declare-function emacsvox-advice-completion--protect-buffer-input "emacsvox-advice-completion")
(declare-function emacsvox-advice-completion--may-have-mask-p "emacsvox-advice-completion")

;;;  speech-enable feedback routines

(defvar emacsvox-ido-cache nil
  "Last directory presented in this Ido reader.")

(defvar emacsvox-ido--prompt nil
  "The current reader's prompt before Ido adds status and a directory.")

(defvar-local emacsvox-ido--directory-prompt nil
  "Whether this file prompt starts, changes or refreshes a directory.")

(defvar-local emacsvox-ido--initial-display nil
  "Non-nil for the first choices after a directory prompt or filter change.")

(defvar ido-find-literal)
(defvar ido-process-ignore-lists)
(defvar emacsvox-ido--filter nil
  "Filter state at the last list Ido presented in this reader.")

(defvar emacsvox-ido--pending-setting nil
  "Setting changed by the command that is refreshing the choices.")

(defvar emacsvox-speak--reading-transform-function)

(defun emacsvox-ido--full-directory (text start end unit)
  "Restore a shortened directory in TEXT for a full reading of START to END.
Only expand Ido's width limit.  Keep custom aliases and the visible
part of the prompt, including any protection added by overlays."
  (if (not (and (eq unit 'line) (= start (point-min))
                (<= (minibuffer-prompt-end) end)
                (>= (length text) (- (minibuffer-prompt-end) start))
                (not ido-rewrite-file-prompt-rules)
                (not ido-rewrite-file-prompt-functions)))
      text
    (save-match-data
      (let* ((prompt (minibuffer-prompt))
             (directory (abbreviate-file-name ido-current-directory))
             (cut (string-match "\\.\\.\\.\\(/.*\\)\\'" prompt))
             (tail (and cut (match-string 1 prompt))))
        (if (not (and cut (not (string-suffix-p directory prompt))
                      (string-suffix-p tail directory)
                      (equal "..." (emacsvox-aural--feedback-copy
                                    (substring text cut (+ cut 3))))))
            text
          (let ((prefix (substring directory 0 (- (length directory) (length tail)))))
            ;; The ellipsis has the prompt voice.  Keep explicit source
            ;; protection, including marks on the abbreviated directory.
            (dolist (property (list 'face 'font-lock-face 'personality
                                    emacsvox-aural-source-faces-property))
              (when-let* ((value (get-text-property cut property text))
                          ((not (text-property-not-all 0 (length prefix) property nil prefix))))
                (put-text-property 0 (length prefix) property value prefix)))
            (concat (substring text 0 cut)
                    (emacsvox-aural--mask-passwords prefix)
                    (substring text (+ cut 3)))))))))

(defun emacsvox-ido--speak-directory-prompt (text)
  "Announce TEXT once on entry and after a directory change."
  (tts-with-punctuations 'all
    (if (eq emacsvox-ido--directory-prompt 'refresh)
        ;; Ido can change its opening instructions in the same directory.
        (pcase this-command
          ('ido-toggle-literal
           (emacsvox-ido--announce-setting "Literal" 'literal ido-find-literal))
          ('ido-toggle-vc
           (save-match-data
             (when (string-match
                    (concat "\\`" (regexp-quote emacsvox-ido--prompt)
                            (rx (optional "(literal) ") (optional "[-VC] ")))
                    (minibuffer-prompt))
               (tts-speak (substring text 0 (match-end 0)))))))
      (emacsvox-aural-submit
       (emacsvox-ido--full-directory text (point-min) (point-max) 'line)
       :module 'ido :occasion 'navigation
       :delivery-policy 'ordered :interruption-policy 'none
       :facts '(:role field :field-kind directory :events (focus-entered))
       :compatibility-actions
       (when (eq emacsvox-ido--directory-prompt 'changed)
         (list (emacsvox-aural-compatibility-icon 'item)))))))

(defgroup emacsvox-ido nil
  "IDO Completions On The emacsvox Audio Desktop."
  :group  'emacsvox)

(defvar emacsvox-ido-typing-delay 0.15
  "How long we wait before speaking completions.")

(defvar ido-cur-item)

(defun emacsvox-ido--buffer-prompt-p ()
  "Return non-nil when Ido is choosing a buffer."
  (and (minibufferp) (eq (bound-and-true-p ido-cur-item) 'buffer)
       (fboundp 'emacsvox--protect-buffer-name)))

(defun emacsvox-ido--protect-match (name common)
  "Keep masks from NAME on the matching part of COMMON and return a safe copy."
  (let ((source (if (emacsvox-ido--buffer-prompt-p)
                    (emacsvox--protect-buffer-name name)
                  (emacsvox--protect-default-choice name))))
    (when (and common
               (or (not (eq source name))
                   (and (eq ido-cur-item 'list) (stringp source)
                        (emacsvox-advice-completion--may-have-mask-p source (length source)))))
      (save-match-data
        (let ((case-fold-search ido-case-fold))
          (when (string-match (regexp-quote common) source)
            (emacsvox--protect-default-copies (match-string 0 source) nil common)))))
    source))

(defvar emacsvox-ido--field-mask nil
  "Protection on the editable field before Ido replaced its contents.")

(defvar ido-default-item)
(defvar ido-choice-list)
(defvar ido-cur-list)
(defvar emacsvox-advice-completion--history-table)

(defvar-local emacsvox-ido--completed nil
  "Non-nil when completion changed the input before Ido refreshed its list.")

(defvar emacsvox-ido--choice-input nil
  "Protected text inserted by Ido or recalled from its history.")

(defvar emacsvox-ido--default-candidate nil
  "Original choice before Ido moves its default to the front.")

(defvar emacsvox-ido--kill-target nil
  "Buffer, virtual entry or new name chosen by the interactive kill command.")

(defvar ido-exit)
(defvar ido-enable-virtual-buffers)
(defvar ido-virtual-buffers)
(defvar recentf-list)

(defun emacsvox-ido--recent-choice (name)
  "Return the virtual choice NAME only if it belongs to recent files."
  ;; Ido also offers bookmarks, which need not be recent files.
  (when-let* ((entry (assoc name ido-virtual-buffers))
              ((member (cdr entry) (bound-and-true-p recentf-list))))
    entry))

(defun emacsvox-ido--report-removal (entry)
  "Confirm that the recent file in ENTRY has actually left the list."
  (when (and entry (not (member (cdr entry) (bound-and-true-p recentf-list))))
    (emacsvox-aural-submit
     "Removed from recent files" :module 'ido :occasion 'state-change
     :interruption-policy (if tts-stop-immediately 'lane 'none)
     :facts '(:role candidate :events (operation-completed)))))

(defun emacsvox-ido--read (original &rest args)
  "Keep field and default protection while ORIGINAL refreshes its prompt.
ARGS supplies the reader type and default.  Ido can replace an equal
choice with a plain copy before the minibuffer setup hooks run."
  (let ((emacsvox-ido-cache nil)
        (emacsvox-ido--filter nil)
        (emacsvox-ido--pending-setting nil)
        (emacsvox-ido--prompt (nth 1 args))
        (emacsvox-ido--field-mask nil)
        (emacsvox-ido--choice-input nil)
        (emacsvox-ido--default-candidate
         (and (eq (car args) 'list) (fboundp 'emacsvox--completion-table-item)
              (emacsvox--completion-table-item (nth 3 args) (bound-and-true-p ido-choice-list)))))
    (let ((name (apply original args)))
      ;; A refused kill and removing the last recent file can both
      ;; return nil.  Keep the actual choice until the command returns.
      (when (and (eq emacsvox-ido--kill-target 'reading)
                 (eq (car args) 'buffer) (stringp name)
                 (not (memq ido-exit '(fallback find-file insert-file))))
        (setq emacsvox-ido--kill-target
              (or (get-buffer name)
                  (and (bound-and-true-p ido-enable-virtual-buffers)
                       (emacsvox-ido--recent-choice name))
                  name)))
      name)))

(advice-add 'ido-read-internal :around #'emacsvox-ido--read)

(defun emacsvox-ido--restore-field ()
  "Restore the field mask before the refreshed prompt is read."
  (when emacsvox-ido--field-mask
    (emacsvox--protect-yanked-range (minibuffer-prompt-end) (point-max)
                                    emacsvox-ido--field-mask)))

(defun emacsvox-ido--filter-changed-p ()
  "Return non-nil when Control a changed the filter for the next list."
  (and (eq this-command 'ido-toggle-ignore) emacsvox-ido--filter
       (not (eq emacsvox-ido--filter (if ido-process-ignore-lists 'on 'off)))))

(defun emacsvox-ido--setting-refresh-p (&optional leaving)
  "Return non-nil when Ido is rebuilding the same prompt for a setting.
Check the exit reason when LEAVING and the new directory on entry."
  (and (minibufferp) (ido-active)
       (if leaving (memq ido-exit '(refresh keep))
         (not (memq emacsvox-ido--directory-prompt '(entry changed))))
       (or (and (eq this-command 'ido-toggle-literal) (eq ido-cur-item 'file))
           (emacsvox-ido--filter-changed-p)
           (eq num-input-keys (car emacsvox-ido--pending-setting)))))

(defun emacsvox-ido--prepare-prompt ()
  "Prepare directory, filter and protection details for this prompt."
  (emacsvox-ido--restore-field)
  (when (and (memq ido-cur-item '(file dir)) ido-current-directory)
    (setq-local emacsvox-ido--directory-prompt
                (cond ((null emacsvox-ido-cache) 'entry)
                      ((equal ido-current-directory emacsvox-ido-cache) 'refresh)
                      (t 'changed))
                emacsvox-ido--initial-display t
                emacsvox-speak--reading-transform-function #'emacsvox-ido--full-directory)
    (setq emacsvox-ido-cache ido-current-directory))
  ;; Control a can move point, show a large directory or change a
  ;; filter.  Only a new prompt with a different setting confirms it.
  (when (emacsvox-ido--filter-changed-p)
    (setq-local emacsvox-ido--initial-display 'filter))
  (when (and (eq ido-cur-item 'list) (fboundp 'emacsvox--remember-completion-default))
    (setq-local emacsvox-advice-completion--history-table ido-cur-list)
    (when (and emacsvox-ido--choice-input
               (equal emacsvox-ido--choice-input (minibuffer-contents-no-properties)))
      (emacsvox--protect-default-copies emacsvox-ido--choice-input (list (minibuffer-prompt-end))))
    (emacsvox--remember-completion-default ido-default-item emacsvox-ido--default-candidate)))

(add-hook 'ido-minibuffer-setup-hook #'emacsvox-ido--prepare-prompt)

(defun emacsvox-ido--protect-input (input)
  "Keep privacy marks from INPUT separate from those on the whole field."
  ;; The display follows the editable text.  Tab can replace that text
  ;; with a plain string, losing the only indication it was private.
  (when (and (minibufferp) (ido-active) (fboundp 'emacsvox--completion-field-mask))
    (when (bound-and-true-p emacsvox--protected-completion-default)
      (emacsvox--protect-default-input))
    (let* ((default (bound-and-true-p emacsvox--protected-completion-default))
           (mask (emacsvox--completion-field-mask ido-eoinput default)))
      (cond
       (emacsvox-ido--field-mask
        (unless mask (emacsvox-ido--restore-field)))
       ;; A private choice can be edited or replaced with a public one.
       ;; Keep only its own protected spans across an Ido refresh.
       ((and (eq ido-cur-item 'list)
             (or (and default (not mask) (equal input default))
                 (and mask
                      (or emacsvox-ido--completed emacsvox-ido--choice-input
                          (and (natnump minibuffer-history-position)
                               (> minibuffer-history-position 0)
                               (emacsvox--completion-table-item input ido-cur-list))))))
        (setq emacsvox-ido--choice-input (buffer-substring (minibuffer-prompt-end) ido-eoinput)))
       (t (setq emacsvox-ido--choice-input nil emacsvox-ido--field-mask mask))))))

(defun emacsvox-ido--prospect-limit ()
  "Return the number of choices Ido can display before its ellipsis."
  ;; With no configured limit, `ido-completions' still replaces the
  ;; 999th prospect with an ellipsis in Emacs 30 and 31.
  (if (> ido-max-prospects 0) ido-max-prospects 998))

(defun emacsvox-ido--mark-choice (text index)
  "Label the displayed copy of TEXT at INDEX in Ido's rotated list."
  (propertize text
              emacsvox-aural-object-property (list 'ido-candidate index)
              emacsvox-aural-facts-property
              (append (list :role 'candidate :completion-index index)
                      (when (zerop index) '(:states (selected) :events (focus-entered))))))

(defun emacsvox-ido--format-choices (original input)
  "Let ORIGINAL format INPUT with facts on the visible choices only."
  (if (or (not (minibufferp)) ido-incomplete-regexp)
      (funcall original input)
    (let ((tail ido-matches) (limit (emacsvox-ido--prospect-limit)) (index 0)
          display)
      (while (and tail (< index limit))
        (let* ((item (pop tail))
               (name (emacsvox-ido--mark-choice (ido-name item) index)))
          ;; Merged directories also carry the paths used by Ido.
          (push (if (consp item) (cons name (cdr item)) name) display))
        (cl-incf index))
      (let ((ido-matches (nconc (nreverse display) tail)))
        (funcall original input)))))

(defun emacsvox-ido--protect-completions (original input)
  "Protect the editable field and suggestions when ORIGINAL formats INPUT."
  (emacsvox-ido--protect-input input)
  (let* ((titles (emacsvox-ido--buffer-prompt-p))
         (choices (and (eq (bound-and-true-p ido-cur-item) 'list)
                       (fboundp 'emacsvox-advice-completion--may-have-mask-p)))
         (default (bound-and-true-p emacsvox--protected-completion-default))
         (longer (and (stringp ido-common-match-string)
                      (> (length ido-common-match-string) (length input))))
         (exact (and choices longer
                     (emacsvox--completion-table-item ido-common-match-string ido-matches))))
    (cond
     ((and emacsvox-ido--field-mask ido-matches)
      (propertize (emacsvox-ido--format-choices original input) 'emacsvox-aural--password-source 'completion))
     ((not (or titles (and choices (or longer default))))
      (emacsvox-ido--format-choices original input))
     (t
      ;; An exact choice carries its own masks.  For a shared substring,
      ;; even a match outside the displayed list can protect those letters.
      (let* ((common (and longer (not exact) (copy-sequence ido-common-match-string)))
             (limit (and (not common) (> ido-max-prospects 0) ido-max-prospects))
             (ido-matches
              (cl-loop for name in ido-matches for index from 0
                       collect (if (and limit (>= index limit)) name
                                 (emacsvox-ido--protect-match name common)))))
        (cond (common (setq ido-common-match-string common))
              (exact (setq ido-common-match-string (emacsvox--protect-default-choice exact))))
        (emacsvox-ido--format-choices original input))))))

(advice-add 'ido-completions :around #'emacsvox-ido--protect-completions)

(defvar-local emacsvox-ido--empty nil
  "Non-nil after reporting an empty list in this Ido prompt.")

(defun emacsvox-ido--choices ()
  "Return Ido's current choice count with the correct singular or plural."
  (let ((count (length ido-matches)))
    (format "%d %s" count (if (= count 1) "choice" "choices"))))

(defun emacsvox-ido--display-text ()
  "Return Ido's display with the selected choice marked even for an exact match."
  (let* ((start (minibuffer-prompt-end))
         (text (emacsvox-aural-source-substring start (point-max)))
         (end (and (minibufferp) (- ido-eoinput start))))
    ;; Ido omits the preview when the only match fills the input.
    (if (and end (null (cdr ido-matches)) (<= 1 end (length text))
             (eq t (compare-strings text 0 end (ido-name (car ido-matches)) nil nil ido-case-fold)))
        (concat (emacsvox-ido--mark-choice (substring text 0 end) 0) (substring text end))
      text)))

(defvar-local emacsvox-ido--last-display nil
  "Visible choices and count from the last refresh of this prompt.")

(defun emacsvox-ido--repeat-display-p (text)
  "Remember TEXT and return non-nil for an unchanged automatic refresh."
  (let* ((display (and text
                       (list (length ido-matches)
                             (substring-no-properties (emacsvox-aural--feedback-copy text)))))
         (unchanged (and display (equal display emacsvox-ido--last-display))))
    (setq emacsvox-ido--last-display display)
    ;; A deliberate request to cycle or complete still confirms the only
    ;; match.  Tab and Return can also repeat a regexp error.
    (and unchanged (not emacsvox-ido--completed)
         (not (memq this-command
                    '(ido-next-match ido-prev-match ido-next-match-dir ido-prev-match-dir
                      ido-complete ido-complete-space ido-completion-help ido-exit-minibuffer))))))

(defun emacsvox-ido--announce-setting (label field enabled &optional interrupt)
  "Present LABEL and its sound together when FIELD changes to ENABLED.
INTERRUPT older speech unless prompt setup has already done so."
  (let ((state (if enabled 'on 'off)))
    (emacsvox-aural-submit
     (format "%s %s" label state)
     :module 'ido :occasion 'state-change
     :delivery-policy 'ordered
     :interruption-policy (if (and interrupt tts-stop-immediately) 'lane 'none)
     :facts (list :role 'field :field-kind field :events '(state-changed))
     :compatibility-actions (list (emacsvox-aural-compatibility-icon state)))))

(defun emacsvox-ido--setting (label field enabled)
  "Keep the new ENABLED value of FIELD and LABEL until Ido updates its list.
Changing the matching rules can make Ido close and reopen the prompt."
  (if (and (minibufferp) (ido-active))
      (setq emacsvox-ido--pending-setting (list num-input-keys label field enabled))
    (emacsvox-ido--announce-setting label field enabled t)))

(defun emacsvox--advice-ido-exhibit-after (&rest _)
  "Announce Ido's current choices or the transition to no matches."
  (let ((text (and ido-matches (emacsvox-ido--display-text)))
        (initial emacsvox-ido--initial-display)
        (setting (and (eq num-input-keys (car emacsvox-ido--pending-setting))
                      (cdr emacsvox-ido--pending-setting))))
    (setq emacsvox-ido--initial-display nil emacsvox-ido--pending-setting nil)
    ;; Ido can leave a prompt before exhibiting its list, then immediately
    ;; reopen it with a match that would usually be ignored.
    (when (and (minibufferp) (ido-active) (memq ido-cur-item '(file dir buffer)))
      (setq emacsvox-ido--filter (if ido-process-ignore-lists 'on 'off)))
    (when setting
      (pcase-let ((`(,label ,field ,enabled) setting))
        (emacsvox-ido--announce-setting label field enabled (not initial))))
    (when (eq initial 'filter)
      (if (eq ido-cur-item 'buffer)
          (emacsvox-ido--announce-setting
           "Buffer filter" 'buffer-filter ido-process-ignore-lists)
        (emacsvox-ido--announce-setting
         "File filter" 'file-filter ido-process-ignore-lists)))
    (unless (emacsvox-ido--repeat-display-p text)
      ;; Keep the prompt, filter or Control k feedback on a shared speaker.
      (let ((tts-stop-immediately
             (and tts-stop-immediately
                  (not (and (or initial setting (eq this-command 'ido-kill-buffer-at-head))
                            (eq tts-speaker-process (tts-notify-process)))))))
        (emacsvox-ido--announce-display text)))))

(defun emacsvox-ido--no-match ()
  "Report that the prompt has no candidate for this action."
  (setq emacsvox-ido--empty t)
  (emacsvox-aural-submit-notification
   "No match" :module 'ido :occasion 'state-change
   :delivery-policy (if tts-stop-immediately 'urgent 'ordered)
   :facts '(:role candidate :events (operation-failed) :completion-index -1)))

(defun emacsvox-ido--announce-display (text)
  "Announce a changed Ido display or an explicit request for TEXT."
  (cond
   ((not ido-matches)
    (setq emacsvox-ido--completed nil)
    ;; Ido can also leave the list empty to ask for confirmation or
    ;; to report a directory error.  Keep those outcomes distinct.
    (when (and (minibufferp) (ido-active) ido-report-no-match
               (not emacsvox-ido--empty)
               (or (= ido-eoinput (point-max))
                   (equal (buffer-substring-no-properties ido-eoinput (point-max))
                          (nth 6 ido-decorations))))
      (emacsvox-ido--no-match)))
   (ido-incomplete-regexp
    ;; Ido puts the regexp error in the first match for display.
    (setq emacsvox-ido--completed nil emacsvox-ido--empty nil)
    (emacsvox-aural-submit-notification
     text :module 'ido :occasion 'state-change
     :delivery-policy (if tts-stop-immediately 'urgent 'ordered)
     :facts '(:role candidate :events (operation-failed) :completion-index -1)))
   (emacsvox-ido--completed
    (setq emacsvox-ido--completed nil emacsvox-ido--empty nil)
    (emacsvox-aural-submit-notification
     (concat (emacsvox-aural-source-substring (minibuffer-prompt-end) ido-eoinput)
             ", " (emacsvox-ido--choices))
     :module 'ido :occasion 'state-change
     :delivery-policy (if tts-stop-immediately 'urgent 'ordered)
     :facts '(:role candidate :events (completion-input-updated) :completion-index -1)))
   (t
    (setq emacsvox-ido--empty nil)
    (when (> (length ido-matches) (emacsvox-ido--prospect-limit))
      (emacsvox-icon 'ellipses))
    (emacsvox-aural-submit-notification
     (concat text " " (emacsvox-ido--choices))
     :module 'ido :occasion 'navigation
     :delivery-policy (if tts-stop-immediately 'urgent 'ordered)))))

(advice-add
 'ido-exhibit :after
 #'emacsvox--advice-ido-exhibit-after
 '((name . emacsvox--advice-ido-exhibit-after)))

;;;  speech-enable interactive commands:

(defmacro emacsvox-ido--define-advice (target where &rest body)
  "Define direct WHERE advice for interactive IDO TARGET."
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

(emacsvox-ido--define-advice ido-mode :after
  (emacsvox-icon (if ido-mode 'on 'off))
  (tts-speak (format "IDo set to %s" ido-mode)))

(emacsvox-ido--define-advice ido-everywhere :after
  (emacsvox-icon (if ido-everywhere 'on 'off))
  (tts-speak
   (format "Turned %s IDo everywhere."
           (if ido-everywhere " on " " off "))))

(emacsvox-ido--define-advice ido-toggle-case :after
  (emacsvox-ido--setting "Case sensitive" 'case-sensitive (not ido-case-fold)))

(emacsvox-ido--define-advice ido-toggle-regexp :after
  (emacsvox-ido--setting "Regexp" 'regexp ido-enable-regexp))

(emacsvox-ido--define-advice ido-toggle-prefix :after
  (emacsvox-ido--setting "Prefix" 'prefix ido-enable-prefix))

(defvar ido-require-match)
(defvar ido-show-confirm-message)

;; A successful Return leaves the minibuffer through a nonlocal exit.
;; Only a prompt that stayed open reaches this advice.
(emacsvox-ido--define-advice ido-exit-minibuffer :after
  (when (and (ido-active) ido-require-match (not ido-matches)
             (not ido-incomplete-regexp))
    (if ido-show-confirm-message
        (emacsvox-aural-submit-notification
         "Press Return again to confirm" :module 'ido :occasion 'notification
         :delivery-policy (if tts-stop-immediately 'urgent 'ordered)
         :facts '(:role confirmation-request))
      (emacsvox-aural-submit-notification
       "Match required" :module 'ido :occasion 'state-change
       :delivery-policy (if tts-stop-immediately 'urgent 'ordered)
       :facts '(:role candidate :events (operation-failed) :completion-index -1)))))

(defun emacsvox--advice-ido-complete-after (&rest _)
  "Report completion by Tab or Space when Ido refreshes the matches.
`ido-complete-space' skips `ido-complete' when it inserts a literal space."
  (when (or (ems-interactive-p 'ido-complete)
            (ems-interactive-p 'ido-complete-space))
    ;; The first match need not be the text Ido inserted.  Wait for
    ;; `ido-exhibit' to recalculate the matches before reporting the edit.
    (if (not ido-matches)
        (setq emacsvox-ido--empty nil)
      (when (emacsvox-ido--buffer-prompt-p)
        (emacsvox-advice-completion--protect-buffer-input))
      (setq emacsvox-ido--completed
            (not (equal ido-text (minibuffer-contents-no-properties)))))))

(advice-add 'ido-complete :after #'emacsvox--advice-ido-complete-after
            '((name . emacsvox--advice-ido-complete-after)))

(declare-function emacsvox--present-displayed-window "emacsvox-advice-windows")

(defun emacsvox-ido--open-command-p ()
  "Claim feedback for one interactive buffer or file visit."
  (cl-some #'ems-interactive-p
           '(ido-switch-buffer ido-switch-buffer-other-window ido-switch-buffer-other-frame
             ido-find-file ido-find-file-other-frame ido-find-file-other-window
             ido-find-alternate-file ido-find-alternate-file-other-window
             ido-find-file-read-only ido-find-file-read-only-other-window
             ido-find-file-read-only-other-frame)))

(defun emacsvox-ido--destination ()
  "Announce the selected Ido destination after stopping previous speech."
  (let ((emacsvox-aural-submission-module 'ido))
    (emacsvox-speak--destination 'open-object 'all)))

(defun emacsvox-ido--visit-buffer (original buffer method &optional record)
  "Report the result when ORIGINAL visits BUFFER by METHOD with RECORD.
Ido can display a choice without selecting it, even for a switch command."
  (let* ((display (memq method '(display display-even-when-displayed display-other-frame)))
         (requested (or (and display (or (ems-interactive-p 'ido-display-buffer)
                                         (ems-interactive-p 'ido-display-buffer-other-frame)))
                        (and (not (eq method 'kill)) (emacsvox-ido--open-command-p))))
         (result (funcall original buffer method record)))
    (when requested
      (cond (display (emacsvox--present-displayed-window result 'ido))
            ((eq (get-buffer buffer) (window-buffer)) (emacsvox-ido--destination))))
    result))

(advice-add 'ido-visit-buffer :around #'emacsvox-ido--visit-buffer)

(defun emacsvox-ido--visit-file (original method &rest arguments)
  "Report visits ORIGINAL completes without calling `ido-visit-buffer'.
METHOD and ARGUMENTS can lead to Dired, an alternate or read-only
file, or a fallback whose command already announces its own destination."
  (let* ((origin (window-buffer))
         (other (and (eq method 'alt-file-other-window)
                     (not (one-window-p)) (next-window)))
         (result (apply original method arguments)))
    (when (and (or (bufferp result) (eq result t) (eq ido-exit 'ffap))
               (pcase ido-exit
                 ('fallback
                  (memq this-command
                        '(find-file-other-window find-file-other-frame
                          find-alternate-file find-alternate-file-other-window
                          find-file-read-only find-file-read-only-other-window
                          find-file-read-only-other-frame)))
                 ((or 'dired 'ffap) t)
                 (_ (memq method '(alt-file alt-file-other-window read-only))))
               (emacsvox-ido--open-command-p))
      (cond
       ;; A URL handler can hand off to a browser without changing Emacs.
       ((eq ido-exit 'ffap)
        (cond ((not (eq origin (window-buffer))) (emacsvox-ido--destination))
              ((and (window-live-p result) (not (eq result (selected-window))))
               (emacsvox--present-displayed-window result 'ido))))
       ;; Replacing a file in an existing second window leaves focus here.
       ((and (window-live-p other) (not (eq other (selected-window)))
             (or (null ido-exit) (eq this-command 'find-alternate-file-other-window)))
        (emacsvox--present-displayed-window other 'ido))
       (t (emacsvox-ido--destination))))
    result))

(advice-add 'ido-file-internal :around #'emacsvox-ido--visit-file)

(defun emacsvox-ido--missing-buffer-p ()
  "Stop a buffer action on an empty list or a regexp error.
Ido can put an error message at the head of the list even when a
real buffer happens to have that name."
  (when (and (minibufferp) (ido-active))
    (cond
     (ido-incomplete-regexp
      ;; Let the next refresh repeat the error, just as Tab does.
      (setq emacsvox-ido--last-display nil)
      t)
     ((null ido-matches) (emacsvox-ido--no-match) t))))

(defun emacsvox-ido--bury-at-head (original &rest arguments)
  "Call ORIGINAL with ARGUMENTS only on a valid Ido choice.
Burying a buffer closes the prompt and starts another one."
  (unless (and (ems-interactive-p 'ido-bury-buffer-at-head)
               (emacsvox-ido--missing-buffer-p))
    (apply original arguments)))

(advice-add 'ido-bury-buffer-at-head :around #'emacsvox-ido--bury-at-head)

(declare-function emacsvox--deletion-around "emacsvox-advice-editing")

(defun emacsvox-ido--buffer-still-open (buffer)
  "Report that BUFFER refused to close."
  (emacsvox-aural-submit-notification
   "Buffer still open" :module 'ido :occasion 'state-change
   :delivery-policy (if tts-stop-immediately 'urgent 'ordered)
   :facts (append (emacsvox-aural--buffer-entry-facts buffer)
                  '(:events (operation-failed)))))

(defun emacsvox-ido--kill-at-head (original &rest arguments)
  "Distinguish editing the prompt from closing a buffer with ORIGINAL.
ARGUMENTS are passed through.  A successful kill exits the minibuffer
and Ido starts a new prompt with the remaining choices."
  (cond
   ((not (eobp))
    (let ((emacsvox-aural-submission-module 'ido))
      (emacsvox--deletion-around 'ido-kill-buffer-at-head original arguments)))
   ((not (ems-interactive-p 'ido-kill-buffer-at-head))
    (apply original arguments))
   ((emacsvox-ido--missing-buffer-p) nil)
   (t
    (let* ((name (ido-name (car ido-matches)))
           (buffer (and name (get-buffer name)))
           (recent (unless buffer (emacsvox-ido--recent-choice name))))
      (prog1 (apply original arguments)
        (if (buffer-live-p buffer)
            (emacsvox-ido--buffer-still-open buffer)
          (emacsvox-ido--report-removal recent)))))))

(advice-add 'ido-kill-buffer-at-head :around #'emacsvox-ido--kill-at-head)

(defun emacsvox-ido--kill-buffer (original &rest arguments)
  "Report the outcome of ORIGINAL with ARGUMENTS for the chosen buffer.
When Ido hands the request to another command, let that command report."
  (let* ((emacsvox-ido--kill-target
          (and ido-mode (ems-interactive-p 'ido-kill-buffer) 'reading))
         (result (apply original arguments)))
    (cond
     ((buffer-live-p emacsvox-ido--kill-target)
      (emacsvox-ido--buffer-still-open emacsvox-ido--kill-target))
     ((consp emacsvox-ido--kill-target)
      (emacsvox-ido--report-removal emacsvox-ido--kill-target))
     ((or (bufferp emacsvox-ido--kill-target)
          ;; Ido can create and kill a new name in one command.
          (and (stringp emacsvox-ido--kill-target) (eq result t)))
      (let ((emacsvox-aural-submission-module 'ido))
        (emacsvox-speak--destination 'close-object 'all))))
    result))

(advice-add 'ido-kill-buffer :around #'emacsvox-ido--kill-buffer)

(emacsvox-ido--define-advice ido-fallback-command :before
  (emacsvox-icon 'close-object)
  (emacsvox-icon 'open-object))

;;;  define personalities 

(voice-setup-add-map
 '(
   (ido-virtual voice-smoothen)
   (ido-first-match voice-bolden)
   (ido-only-match voice-lighten)
   (ido-subdir voice-monotone)
   (ido-indicator voice-brighten)
   (ido-incomplete-regexp voice-monotone-extra)
   (flx-highlight-face voice-animate)))

;;;  Additional keybindings 

(defun emacsvox-ido-keys ()
  "Setup additional  keybindings within ido."
  
  (when (boundp 'ido-common-completion-map)
    (define-key  ido-common-completion-map
                 (kbd "C-z") 'emacsvox-z-keymap)
    (define-key ido-common-completion-map (kbd "C-f") 'ido-enter-find-file)
    (define-key ido-common-completion-map "^" 'ido-up-directory)
    (define-key ido-common-completion-map emacsvox-prefix 'emacsvox-keymap)
    (define-key ido-common-completion-map (kbd "M-e")  'ido-edit-input)))

(emacsvox-ido-keys)

(provide 'emacsvox-ido)

;;; emacsvox-ido.el ends here

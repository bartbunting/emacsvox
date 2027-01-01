;;; emacsvox-eshell.el --- Speech-enable EShell -*- lexical-binding: t; -*-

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
;; EShell is a shell implemented entirely in Emacs Lisp.
;; It is part of emacs 21 --and can also be used under
;; Emacs 20.
;; This module speech-enables EShell
;;; Code:

;;; Forward variable declarations:

(defvar eshell-last-command-status)
(defvar eshell-last-input-start)
(defvar eshell-last-input-end)
(defvar eshell-last-output-end)
(defvar eshell-last-output-start)
(defvar eshell-history-index)
(defvar eshell-save-history-index)
(defvar emacsvox--message-presenter)
(defvar eshell--stored-incomplete-input)
(defvar eat-terminal)
(defvar emacsvox-eat--eshell-output-owned-p)
(declare-function eat-term-live-p "eat" (object))

;;  required modules

(require 'emacsvox-preamble)
(require 'emacsvox-advice-editing)
(require 'emacsvox-aural-provider-workflows)
(declare-function emacsvox-speak--destination-text "emacsvox-speak-status" ())
(declare-function eshell-point-within-input-p "em-rebind" (pos))
(declare-function eshell-head-process "esh-cmd" ())
(declare-function eshell-end-of-output "esh-mode" ())
(declare-function emacsvox-speak--present-physical-line "emacsvox-speak")
(require 'esh-arg)

;;;   setup various EShell hooks

(declare-function emacsvox-frame-speech-call "emacsvox-frame-speech" (endpoint function &rest args))
(declare-function emacsvox-frame-speech--origin "emacsvox-frame-speech" ())
(declare-function emacsvox-frame-speech-endpoint "emacsvox-frame-speech" (&optional frame))

(defun emacsvox-eshell--output-origin ()
  "Respect explicit speech destinations and the selected frame between commands."
  (when (featurep 'emacsvox-frame-speech)
    (or (emacsvox-frame-speech--origin)
        (and (eq (current-buffer) (window-buffer)) (emacsvox-frame-speech-endpoint))
        'desktop)))

(defun emacsvox-eshell--at-origin (origin function &rest args)
  "Call FUNCTION with ARGS at ORIGIN, dropping an expired attachment."
  (if (featurep 'emacsvox-frame-speech)
      (apply #'emacsvox-frame-speech-call origin function args)
    (apply function args)))
(defvar-local emacsvox-eshell--started-output nil
  "Non-nil after beginning speech for the current Eshell result.")

(defun emacsvox-eshell-prompt-function ()
  "Play auditory icon for prompt."
  (emacsvox-eshell--flush-output)
  (setq emacsvox-eshell--started-output nil)
  (emacsvox-eshell--at-origin (emacsvox-eshell--output-origin)
                              #'emacsvox-icon
                              (if (zerop eshell-last-command-status) 'item 'warn-user)))

(add-hook 'eshell-after-prompt-hook 'emacsvox-eshell-prompt-function)

;; Speak command output

(defun emacsvox-eshell--eat-owns-output-p ()
  "Return non-nil while EAT owns output in this Eshell.
Ownership lasts through EAT terminal cleanup until the next Eshell prompt, so
the final generic output-filter pass cannot repeat already presented text."
  (or (bound-and-true-p emacsvox-eat--eshell-output-owned-p)
      (and (boundp 'eat-terminal)
           eat-terminal
           (fboundp 'eat-term-live-p)
           (eat-term-live-p eat-terminal))))

(defvar-local emacsvox-eshell--pending-output nil
  "Unfinished line, with its bounds, earlier protection and one short timer.")

(defvar ems--large-text-size)

(defun emacsvox-eshell--cancel-output ()
  "Stop waiting for the rest of the current line."
  (when emacsvox-eshell--pending-output
    (cancel-timer (plist-get emacsvox-eshell--pending-output :timer))
    (setq emacsvox-eshell--pending-output nil)
    (remove-hook 'pre-command-hook #'emacsvox-eshell--cancel-output t)))

(defun emacsvox-eshell--read-output (start end &optional masks)
  "Read new output from START to END, retaining earlier MASKS.
Take voices, folds and any new protection from the completed line."
  (when (< start end)
    (let ((tts-stop-immediately (and tts-stop-immediately
                                     (not emacsvox-eshell--started-output))))
      (if (not masks)
          (emacsvox-speak-region start end)
        (let ((text (or (emacsvox-speak-region-content start end)
                        (emacsvox-aural-source-substring start end))))
          (pcase-dolist (`(,beg ,limit ,kind) masks)
            (let ((from (max start beg)) (to (min end limit)))
              (when (< from to)
                (put-text-property (- from start) (- to start)
                                   'emacsvox-aural--password-source kind text))))
          (emacsvox-aural--submit-passage text)))
      (setq emacsvox-eshell--started-output t))))

(defun emacsvox-eshell--flush-output (&optional end)
  "Read the pending line through END or through its last fragment."
  (when-let* ((line emacsvox-eshell--pending-output))
    (emacsvox-eshell--cancel-output)
    (unless (or tts-quiet (emacsvox-eshell--eat-owns-output-p))
      (emacsvox-eshell--at-origin
       (plist-get line :origin) #'emacsvox-eshell--read-output
       (max (point-min) (plist-get line :start))
       (min (point-max) (or end (plist-get line :end))) (plist-get line :masks)))))

(defun emacsvox-eshell--finish-line (buffer line)
  "Release LINE after a short wait if BUFFER is still collecting it."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (eq line emacsvox-eshell--pending-output)
        (emacsvox-eshell--flush-output)))))

(defun emacsvox-eshell--wait-for-line (start end)
  "Add START through END to the pending line without retaining its text."
  (unless emacsvox-eshell--pending-output
    (let ((line (list :start (copy-marker start) :end (copy-marker end)
                      :origin (emacsvox-eshell--output-origin) :masks nil :timer nil)))
      ;; An interactive program can wait for input without a newline.
      ;; Bound the wait from the first fragment even if more keep arriving.
      (setf (plist-get line :timer)
            (run-at-time 0.2 nil #'emacsvox-eshell--finish-line (current-buffer) line))
      (setq emacsvox-eshell--pending-output line)
      (add-hook 'pre-command-hook #'emacsvox-eshell--cancel-output nil t)))
  (set-marker (plist-get emacsvox-eshell--pending-output :end) end)
  (while (< start end)
    (let ((next (next-char-property-change start end))
          (mask (cond ((emacsvox-aural--concealed-at-p start) 'concealed)
                      ((emacsvox-aural--marked-at-p start) t))))
      (when mask
        (push (list (copy-marker start) (copy-marker next) mask)
              (plist-get emacsvox-eshell--pending-output :masks)))
      (setq start next))))

(defun emacsvox-eshell--present-chunk (start end)
  "Finish any pending line and read complete lines between START and END."
  (save-match-data
    (save-excursion
      (let ((prompt (eq (get-text-property start 'field) 'prompt)))
        (when-let* ((line emacsvox-eshell--pending-output))
          (goto-char start)
          (cond
           ((/= (plist-get line :end) start) (emacsvox-eshell--cancel-output))
           ((or prompt (>= (- end (plist-get line :start)) ems--large-text-size))
            (emacsvox-eshell--flush-output))
           ;; A new frame can own later lines in the same chunk.
           ((search-forward "\n" end t)
            (setq start (point))
            (emacsvox-eshell--flush-output start))))
        (goto-char end)
        (let ((ready (cond
                      ((or prompt (>= (- end start) ems--large-text-size)) end)
                      ((search-backward "\n" start t) (1+ (point)))
                      (t start))))
          (when (< start ready)
            (emacsvox-eshell--at-origin (emacsvox-eshell--output-origin)
                                        #'emacsvox-eshell--read-output start ready))
          (when (< ready end)
            (emacsvox-eshell--wait-for-line ready end)))))))

(defun emacsvox-eshell-speak-output ()
  "Speak eshell output."
  ;; EAT replaces Eshell's output-filter list while it owns a subprocess, but
  ;; retain an explicit guard in case a user adds this function buffer-locally.
  ;; The EAT screen observer owns that rendered output transaction.
  (if (or tts-quiet (emacsvox-eshell--eat-owns-output-p))
      (emacsvox-eshell--cancel-output)
    (let ((start (max (point-min) eshell-last-output-start))
          (end (min (point-max) eshell-last-output-end)))
      (when (< start end)
        (emacsvox-eshell--present-chunk start end)))))

(add-hook 
 'eshell-output-filter-functions
 'emacsvox-eshell-speak-output
 'at-end)

;;;   Advice top-level EShell

(defun emacsvox--advice-eshell-after (&rest _)
  "Announce switching to shell mode.\nProvide an auditory icon if possible."
  (when (ems-interactive-p 'eshell)
    (emacsvox-icon 'open-object)
    (tts-apply-punctuation-mode-policy)
    (or tts-split-caps (tts-toggle-split-caps))
    (emacsvox-pronounce-refresh-pronunciations)
    (emacsvox-speak-line)))

(advice-add
 'eshell :after #'emacsvox--advice-eshell-after
 '((name . emacsvox)))

;;;  advice em-hist

(defun emacsvox-eshell--save-draft (original position)
  "Keep explicit speech properties when ORIGINAL saves a draft at POSITION."
  (let* ((start (and (null eshell-history-index) (marker-position eshell-last-output-end)))
         (draft (and start (<= (point-min) start (point-max))
                     (emacsvox--protect-choice-text
                      (buffer-substring-no-properties start (point-max)) start (point-max)))))
    (prog1 (funcall original position)
      (when (and draft (equal draft eshell--stored-incomplete-input))
        (setq eshell--stored-incomplete-input draft)
        ;; Wrapping backward in Isearch can save and restore in one call.
        (when (and (null position)
                   (equal draft (buffer-substring-no-properties start (point-max))))
          (emacsvox--restore-inserted-voices start (point-max) draft)
          (emacsvox--restore-inserted-masks start (emacsvox-aural--mask-passwords draft)))))))

(defun emacsvox-eshell--history (target original &rest args)
  "Read the input recalled by interactive TARGET after ORIGINAL runs with ARGS."
  (if (not (ems-interactive-p target)) (apply original args)
    (let* ((next (eq target 'eshell-get-next-from-history))
           (missing (and next (null eshell-save-history-index)))
           (source (current-buffer))
           (outer (bound-and-true-p emacsvox--message-presenter))
           (emacsvox--message-presenter
            (lambda (arguments result)
              (or (and (eq source (current-buffer))
                       (member (car arguments)
                               '("History item: %d" "No previous history command")))
                  (and outer (funcall outer arguments result))))))
      (prog1 (apply original args)
        ;; A prefix search can leave part of the input after point.
        (let ((text (if missing "No previous history command"
                      (emacsvox-aural-source-substring eshell-last-output-end (point-max))))
              (options
               (list :module 'eshell :occasion 'navigation
                     :facts (if missing
                                '(:role command-interaction :command-interaction-kind shell
                                  :command-operation history-navigation
                                  :events (operation-failed))
                              '(:role command-input :command-interaction-kind shell
                                :command-input-origin history
                                :command-operation history-navigation
                                :events (focus-entered)))
                     :compatibility-actions
                     (unless missing
                       (list (emacsvox-aural-compatibility-icon
                              (if next 'yank-object 'select-object))))
                     :delivery-policy 'replaceable :replacement-key 'eshell-history
                     :interruption-policy 'lane)))
          (if (string-empty-p text)
              (apply #'emacsvox-aural-submit-actions options)
            (apply #'emacsvox-aural-submit text options)))))))

(with-eval-after-load 'em-hist
  (when (fboundp 'eshell-goto-history)
    (advice-add 'eshell-goto-history :around #'emacsvox-eshell--save-draft
                '((name . emacsvox))))
  (dolist (target '(eshell-next-input eshell-previous-input
                    eshell-next-matching-input eshell-previous-matching-input
                    eshell-next-matching-input-from-input
                    eshell-previous-matching-input-from-input
                    eshell-get-next-from-history))
    (advice-add target :around (apply-partially #'emacsvox-eshell--history target)
                '((name . emacsvox)))))

;;;   advice em-ls

(defgroup emacsvox-eshell nil
  "EShell on the Emacsvox Audio Desktop."
  :group 'emacsvox
  :group 'eshell
  :prefix "emacsvox-eshell-")

(defvar emacsvox-eshell-ls-use-personalities t
  "Indicates if ls in eshell uses different voice
personalities.")

;;;  voices

(voice-setup-add-map 
 '(
   (eshell-ls-archive voice-monotone)
   (eshell-ls-backup voice-monotone-extra)
   (eshell-ls-clutter voice-smoothen)
   (eshell-ls-directory voice-bolden-extra)
   (eshell-ls-executable voice-animate)
   (eshell-ls-missing voice-lighten)
   (eshell-ls-product voice-animate)
   (eshell-ls-readonly voice-monotone)
   (eshell-ls-special voice-brighten)
   (eshell-ls-symlink voice-smoothen)
   (eshell-ls-unreadable voice-animate-extra)
   (eshell-prompt voice-bolden-and-animate)))

;;;  Advice em-prompt

(defvar emacsvox-eshell--search-start nil
  "Starting position of the current matching input search.")

(defun emacsvox-eshell--move (target original &rest args)
  "Read the destination of TARGET when ORIGINAL moves with ARGS."
  (let* ((start (point))
         (emacsvox-eshell--search-start
          (if (memq target '(eshell-forward-matching-input eshell-backward-matching-input))
              start
            emacsvox-eshell--search-start)))
    (prog1 (apply original args)
      ;; Eshell keeps trying the same input at the boundary.  Going
      ;; backwards can also leave point before the first prompt.
      (when (and emacsvox-eshell--search-start (eq target 'eshell-next-prompt)
                 (or (if (< (or (car args) 1) 0) (>= (point) start) (<= (point) start))
                     (bobp) (not (eq (get-text-property (1- (point)) 'field) 'prompt))))
        (goto-char emacsvox-eshell--search-start)
        (user-error "Not found"))
      (when (and (ems-interactive-p target) (/= start (point)))
        (let* ((argument (memq target '(eshell-forward-argument eshell-backward-argument)))
               (emacsvox-show-point (or argument emacsvox-show-point))
               (sound (if argument
                          (emacsvox-aural-compatibility-icon 'large-movement 'after)
                        (emacsvox-aural-compatibility-icon 'select-object))))
          (emacsvox-aural-call-with-submission
           #'emacsvox-speak--present-physical-line
           ;; On a bare prompt the rest of the line would be empty.
           :arguments (list (unless (or argument (eolp)) 1) (list sound))
           :module 'eshell :occasion 'navigation
           :facts (if argument
                      '(:role command-input :command-interaction-kind shell
                        :command-operation command-navigation :events (focus-entered))
                    '(:role command-prompt :command-interaction-kind shell
                      :command-operation prompt-navigation :events (focus-entered)))
           :delivery-policy 'replaceable :replacement-key 'eshell-move
           :interruption-policy 'lane))))))

(with-eval-after-load 'em-prompt
  (dolist (target '(eshell-next-prompt eshell-previous-prompt
                    eshell-forward-matching-input eshell-backward-matching-input))
    (advice-add target :around (apply-partially #'emacsvox-eshell--move target)
                '((name . emacsvox)))))

(dolist (target '(eshell-forward-argument eshell-backward-argument))
  (advice-add target :around (apply-partially #'emacsvox-eshell--move target)
              '((name . emacsvox))))

;;;   advice esh-arg

(defun emacsvox-eshell--restore-reference (name start end)
  "Keep speech marks when Eshell quotes NAME in a reference from START to END."
  (when (and (stringp name) (object-intervals name))
    ;; Eshell quotes one character at a time, dropping its properties.
    ;; Quote each marked run so an escape also carries its word's marks.
    (let* ((source (emacsvox--plain-yank-choice name))
           (quoted
            (mapconcat
             (pcase-lambda (`(,from ,to ,props))
               (let ((part (eshell-quote-argument (substring-no-properties source from to))))
                 (when props (add-text-properties 0 (length part) props part))
                 part))
             (object-intervals source) ""))
           (finish (1- end))
           (begin (- finish (length quoted))))
      (when (and (<= start begin) (eq (char-before end) ?>))
        (emacsvox--protect-insertion quoted (emacsvox-aural--mask-passwords quoted)
                                      begin finish)
        (emacsvox--restore-inserted-voices begin finish quoted)))))

(defun emacsvox-eshell--insert-argument (target original &rest args)
  "Speak the argument TARGET inserts through ORIGINAL with ARGS."
  (if (not (ems-interactive-p target)) (apply original args)
    (let ((start (point)))
      (prog1 (apply original args)
        (when (< start (point))
          (unless (eq target 'eshell-insert-envvar)
            (emacsvox-eshell--restore-reference
             (pcase target
               ('eshell-insert-marker (cadr args))
               ('eshell-insert-process (process-name (car args)))
               (_ (car args)))
             start (point)))
          (emacsvox-aural-submit
           (emacsvox-aural-source-substring start (point))
           :module 'eshell :occasion 'edit
           :facts '(:role command-input :command-interaction-kind shell
                    :command-operation insert-argument :events (object-changed))
           :compatibility-actions (list (emacsvox-aural-compatibility-icon 'select-object))))))))

(dolist (target '(eshell-insert-buffer-name eshell-insert-marker
                  eshell-insert-process eshell-insert-envvar))
  (advice-add target :around (apply-partially #'emacsvox-eshell--insert-argument target)
              '((name . emacsvox))))

;;;  advice esh-mode

(defun emacsvox-eshell--input-deleted (removed)
  "Describe REMOVED command input after an Eshell deletion."
  (let ((facts '(:role command-input :command-interaction-kind shell
                 :events (object-changed) :edit-operation deletion))
        (text (emacsvox--deletion-text removed)))
    (if text
        (emacsvox-aural-submit text :module 'eshell :facts facts :occasion 'edit)
      (emacsvox-aural-submit-actions :module 'eshell :facts facts :occasion 'edit))))

(defun emacsvox-eshell--sent-eof ()
  "Confirm that Eshell sent end of file to a process."
  (let ((text "Sent EOF to process"))
    (let ((emacsvox-speak-messages nil)) (message "%s" text))
    (when (and emacsvox-speak-messages (not inhibit-message))
      (emacsvox-aural-submit
       text :module 'eshell :occasion 'state-change
       :facts '(:role command-interaction :command-interaction-kind shell
                :events (command-process-signalled) :command-operation send-eof)
       :compatibility-actions (list (emacsvox-aural-compatibility-icon 'key))))))

(defun emacsvox-eshell--input-boundary (text)
  "Report TEXT when an input binding reaches a boundary."
  (emacsvox-aural-submit
   text :module 'eshell :occasion 'navigation
   :facts '(:role command-interaction :command-interaction-kind shell
            :events (operation-failed) :command-operation input-boundary)
   :delivery-policy 'replaceable :replacement-key 'eshell-input-boundary
   :interruption-policy 'lane))

(defun emacsvox-eshell--delete-input (target original args count)
  "Call ORIGINAL with ARGS for TARGET, moving COUNT characters backward."
  (if (and (> count 0)
           (not (eshell-point-within-input-p (- (point) count)))
           (ems-interactive-p target))
      (prog1 (apply original args)
        (emacsvox-eshell--input-boundary "Beginning of input"))
    (emacsvox--deletion-around target original args nil #'emacsvox-eshell--input-deleted)))

(defun emacsvox--advice-eshell-delchar-or-maybe-eof-around (original &rest args)
  "Confirm the actual deletion, boundary, EOF or exit from ORIGINAL with ARGS."
  (cond
   ((not (eobp))
    (emacsvox-eshell--delete-input
     'eshell-delchar-or-maybe-eof original args (- (prefix-numeric-value (car args)))))
   ((not (ems-interactive-p 'eshell-delchar-or-maybe-eof)) (apply original args))
   ((/= (point) eshell-last-output-end)
    (prog1 (apply original args)
      (emacsvox-eshell--input-boundary "End of input")))
   ((eshell-head-process)
    (prog1 (apply original args) (emacsvox-eshell--sent-eof)))
   (t
    (let ((shell (current-buffer)))
      (prog1 (apply original args)
        ;; A query can veto the attempted exit.
        (unless (eq shell (window-buffer))
          (require 'emacsvox-speak-status)
          (with-current-buffer (window-buffer)
            (emacsvox-aural-submit
             (emacsvox-speak--destination-text)
             :module 'eshell :occasion 'navigation :facts '(:events (focus-entered))
             :compatibility-actions (list (emacsvox-aural-compatibility-icon 'close-object))
             :interruption-policy 'lane))))))))

(defun emacsvox--advice-eshell-delete-backward-char-around (original &rest args)
  "Confirm the input characters removed by ORIGINAL with ARGS."
  (emacsvox-eshell--delete-input
   'eshell-delete-backward-char original args (prefix-numeric-value (car args))))

(with-eval-after-load 'em-rebind
  (advice-add
   'eshell-delchar-or-maybe-eof :around
   #'emacsvox--advice-eshell-delchar-or-maybe-eof-around
   '((name . emacsvox)))
  (advice-add
   'eshell-delete-backward-char :around
   #'emacsvox--advice-eshell-delete-backward-char-around
   '((name . emacsvox))))

(defun emacsvox-eshell--output-range ()
  "Return bounds for the last command's result, excluding the startup banner.
An empty Return draws another prompt without advancing the input markers."
  (when (< eshell-last-input-start eshell-last-input-end)
    (let ((from (marker-position eshell-last-input-end))
          ;; Before the prompt arrives, the last output starts at the
          ;; newest chunk.  Stop at its end or the first actual prompt.
          (limit (min (point-max) eshell-last-output-end)))
      (when (<= (point-min) from limit)
        (let* ((end (or (text-property-any from limit 'field 'prompt) limit))
               (start (emacsvox--command-output-start from end)))
          (when (< start end) (cons start end)))))))

(defun emacsvox-eshell--present-output (marked)
  "Read the output Eshell displayed, or just its first line when MARKED."
  (let ((emacsvox-show-point t)
        (end (min (point-max) (eshell-end-of-output))))
    (emacsvox-aural-call-with-submission
     (lambda ()
       (if marked
           (save-restriction
             (narrow-to-region (point) end)
             (emacsvox-speak--present-physical-line
              nil (list (emacsvox-aural-compatibility-icon 'mark-object))))
         (emacsvox--review-command-output (point) end)))
     :module 'eshell :occasion 'navigation
     :facts '(:role command-output :command-interaction-kind shell
              :events (focus-entered) :command-operation output-navigation))))

(defun emacsvox-eshell--output-command (target original args)
  "Call ORIGINAL with ARGS on the last result for interactive TARGET."
  (if (not (ems-interactive-p target))
      (apply original args)
    (let ((clear (eq target 'eshell-delete-output)))
      (if-let* ((range (emacsvox-eshell--output-range))
                (start (car range))
                (end (cdr range))
                ;; Bound Eshell's own show, narrow, mark and delete operations.
                (eshell-last-output-start (copy-marker end)))
          (if clear
              (progn
                ;; More output may have arrived after the last flush.
                (when (and (car args) (> start eshell-last-input-end))
                  (copy-region-as-kill start end)
                  (setq args '(nil)))
                (prog1 (apply original args)
                  (setq emacsvox--output-flush-start (copy-marker eshell-last-input-end))
                  (emacsvox-aural-submit
                   "Output cleared" :module 'eshell :occasion 'state-change
                   :facts '(:role command-interaction :command-interaction-kind shell
                            :events (object-changed) :command-operation delete-output)
                   :compatibility-actions
                   (list (emacsvox-aural-compatibility-icon 'delete-object)))))
            (let ((eshell-last-input-end (copy-marker start)))
              (prog1 (apply original args)
                (emacsvox-eshell--present-output (eq target 'eshell-mark-output)))))
        (emacsvox-aural-submit
         "No output" :module 'eshell :occasion (if clear 'state-change 'navigation)
         :facts (list :role 'command-interaction :command-interaction-kind 'shell
                      :events '(operation-failed)
                      :command-operation (if clear 'delete-output 'output-navigation)))
        nil))))

(defun emacsvox--advice-eshell-show-output-around (original &rest args)
  "Handle interactive `eshell-show-output' via ORIGINAL and ARGS."
  (emacsvox-eshell--output-command 'eshell-show-output original args))

(advice-add
 'eshell-show-output :around
 #'emacsvox--advice-eshell-show-output-around
 '((name . emacsvox)))

(defun emacsvox--advice-eshell-mark-output-around (original &rest args)
  "Handle interactive `eshell-mark-output' via ORIGINAL and ARGS."
  (emacsvox-eshell--output-command 'eshell-mark-output original args))

(advice-add
 'eshell-mark-output :around
 #'emacsvox--advice-eshell-mark-output-around
 '((name . emacsvox)))

(defun emacsvox--advice-eshell-delete-output-around (original &rest args)
  "Handle interactive `eshell-delete-output' via ORIGINAL and ARGS."
  (emacsvox-eshell--output-command 'eshell-delete-output original args))

(advice-add
 'eshell-delete-output :around
 #'emacsvox--advice-eshell-delete-output-around
 '((name . emacsvox)))

(defun emacsvox--advice-eshell-kill-input-around (original &rest args)
  "Read the text ORIGINAL removed with ARGS, which may be on an earlier line."
  (let ((input (and (bound-and-true-p eshell-last-output-end)
                    (> (point) eshell-last-output-end))))
    (emacsvox--deletion-around
     'eshell-kill-input original args nil
     (lambda (removed)
       (emacsvox-aural-call-with-submission
        #'emacsvox-aural--submit-passage
        :arguments (list removed 'delete-object)
        :module 'eshell :occasion 'edit
        :facts (if input
                   '(:role command-input :command-interaction-kind shell
                     :command-input-origin current :command-operation kill-input
                     :events (object-changed))
                 '(:role command-interaction :command-interaction-kind shell
                   :command-operation kill-input :events (object-changed))))))))

(advice-add
 'eshell-kill-input :around
 #'emacsvox--advice-eshell-kill-input-around
 '((name . emacsvox)))

(defun emacsvox--advice-eshell-toggle-after (&rest _)
  "Provide spoken context feedback."
  (when (ems-interactive-p 'eshell-toggle)
    (cond
     ((eq major-mode 'eshell-mode)
      (emacsvox-setup-programming-mode)
      (emacsvox-speak-line))
     (t (emacsvox-speak-mode-line)))
    (emacsvox-icon 'select-object)))

(defun emacsvox--advice-eshell-toggle-cd-after (&rest _)
  "Provide spoken context feedback."
  (when (ems-interactive-p 'eshell-toggle-cd)
    (cond
     ((eq major-mode 'eshell-mode) (emacsvox-speak-line))
     (t (emacsvox-speak-mode-line)))
    (emacsvox-icon 'select-object)))

(with-eval-after-load 'eshell-toggle
  (advice-add
   'eshell-toggle :after
   #'emacsvox--advice-eshell-toggle-after
   '((name . emacsvox)))
  (advice-add
   'eshell-toggle-cd :after
   #'emacsvox--advice-eshell-toggle-cd-after
   '((name . emacsvox))))

;;; Argument editing and completion

(declare-function emacsvox--present-yank "emacsvox-advice")

(defun emacsvox-eshell--repeat-argument (original &rest args)
  "Report the text ORIGINAL actually pasted with ARGS."
  (let ((tick (buffer-chars-modified-tick)))
    (prog1 (apply original args)
      (when (and (ems-interactive-p 'eshell-repeat-argument)
                 (/= tick (buffer-chars-modified-tick))
                 (mark t) (/= (mark t) (point)))
        (emacsvox--present-yank nil 'eshell)))))

(advice-add 'eshell-repeat-argument :around #'emacsvox-eshell--repeat-argument
            '((name . emacsvox)))

(declare-function emacsvox-advice-completion--in-region "emacsvox-advice-completion")

(defun emacsvox--advice-eshell-complete-lisp-symbol-around (original &rest arguments)
  "Report the symbol completed by ORIGINAL with ARGUMENTS in Eshell."
  (if (not (eq ems--interactive-fn-name 'eshell-complete-lisp-symbol))
      (apply original arguments)
    (let* ((outer (bound-and-true-p emacsvox--message-presenter))
           (emacsvox--message-presenter
            (lambda (args result)
              (or (equal (car args) "Making completion list...")
                  (and outer (funcall outer args result))))))
      (emacsvox-advice-completion--in-region
       'eshell-complete-lisp-symbol original arguments t))))

(with-eval-after-load 'em-cmpl
  (advice-add
   'eshell-complete-lisp-symbol :around
   #'emacsvox--advice-eshell-complete-lisp-symbol-around
   '((name . emacsvox))))

(defun emacsvox-eshell--input-copy (original &rest args)
  "Keep marks on an old command copied by ORIGINAL with ARGS for editing or reuse."
  (let ((text (apply original args)))
    ;; A region already carries its properties.  Only the line reader
    ;; strips them before inserting the command at the current prompt.
    (if (or (car args)
            (not (memq ems--interactive-fn-name
                       '(eshell-copy-old-input eshell-send-input eshell-queue-input))))
        text
      (let* ((inhibit-field-text-motion t)
             (end (line-end-position))
             (start (- end (length text))))
        (if (< start (point-min)) text
          (emacsvox--protect-choice-text text start end))))))

(advice-add 'eshell-get-old-input :around #'emacsvox-eshell--input-copy
            '((name . emacsvox)))

(defun emacsvox--advice-eshell-copy-old-input-after (&rest _)
  "Read only the command copied in front of the draft."
  (when (and (ems-interactive-p 'eshell-copy-old-input)
             (< eshell-last-output-end (point)))
    (emacsvox-aural-submit
     (emacsvox-aural-source-substring eshell-last-output-end (point))
     :module 'eshell :occasion 'edit
     :facts '(:role command-input :command-interaction-kind shell
              :command-input-origin copied :command-operation copy-input
              :events (object-changed))
     :compatibility-actions (list (emacsvox-aural-compatibility-icon 'yank-object)))))

(advice-add
 'eshell-copy-old-input :after
 #'emacsvox--advice-eshell-copy-old-input-after
 '((name . emacsvox)))

(provide 'emacsvox-eshell)

;;; emacsvox-eshell.el ends here

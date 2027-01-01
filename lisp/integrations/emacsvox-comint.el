;;; emacsvox-comint.el --- Speech-enable COMINT  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2007, 2019, T. V. Raman
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop comint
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

;; comint == command interaction.
;; Advice comint and friends to speak.
;; 

;;; Code:

;;   Required modules:

(require 'cl-lib)
(require 'emacsvox-preamble)
(require 'emacsvox-input-protection)
(require 'emacsvox-advice-editing)
(require 'emacsvox-aural-provider-workflows)
(require 'emacsvox-aural-submission)
(require 'emacsvox-speak-completion)
(require 'comint)
(require 'shell)

(define-key comint-mode-map (kbd "C-o") #'switch-to-completions)

;; Shell output is not a Lisp structure.  Keep these arrows from jumping
;; into or out of parentheses while leaving other Comint REPLs unchanged.
(dolist (key '("C-M-<up>" "C-M-<down>"))
  (define-key shell-mode-map (kbd key) #'ignore))

;;;  comint
;;;###autoload
(defcustom emacsvox-comint-autospeak nil
  "Speak comint output.
Use \\[emacsvox-toggle-comint-autospeak] to toggle this
setting. Do not set this globally. Also see custom option
`emacsvox-wizards-project-shells' for starting up
project-specific shells that have autospeak turned on. The
default is intentionally nil, since this option should only be
turned on where needed."
  :group 'emacsvox-speak
  :type 'boolean)

(make-variable-buffer-local 'emacsvox-comint-autospeak)
(defun emacsvox-toggle-comint-autospeak (&optional prefix)
  "Toggle comint autospeak.
Interactive PREFIX arg means toggle  global default value. "
  (interactive "P")
  
  (cond
   (prefix
    (setq-default
     emacsvox-comint-autospeak
     (not (default-value 'emacsvox-comint-autospeak)))
    (setq emacsvox-comint-autospeak
          (default-value 'emacsvox-comint-autospeak)))
   (t (make-local-variable 'emacsvox-comint-autospeak)
      (setq emacsvox-comint-autospeak (not emacsvox-comint-autospeak))))
  (when (and (derived-mode-p 'comint-mode) (not emacsvox-comint-autospeak))
    (emacsvox-comint--discard-interrupted-output))
  (when (called-interactively-p 'interactive)
    (emacsvox-comint--present-feedback
     (emacsvox-comint-facts
      'command-interaction 'state-changed 'setting)
     'state-change
     (if emacsvox-comint-autospeak 'on 'off)
     #'message
     (format "Turned emacsvox-comint-autospeak %s  %s."
             (if emacsvox-comint-autospeak "on" "off")
             (if prefix "" " locally")))))

(declare-function emacsvox-terminal--buffer-p "emacsvox-terminal-session" ())
(declare-function emacsvox-terminal-toggle-autospeak "emacsvox-terminal-commands" (&optional argument))

;;;###autoload
(defun emacsvox-toggle-inaudible-or-comint-autospeak ()
  "Toggle foreground speech in Term, EAT and Ghostel.
In Comint and Vterm, toggle autospeak.
Elsewhere toggle the silence personality at point."
  (interactive)
  (cond
   ((and (fboundp 'emacsvox-terminal--buffer-p)
         (emacsvox-terminal--buffer-p))
    (funcall-interactively #'emacsvox-terminal-toggle-autospeak))
   ((or (derived-mode-p 'comint-mode)
        (eq 'vterm-mode major-mode))
    (funcall-interactively #'emacsvox-toggle-comint-autospeak))
   (t (funcall-interactively #'voice-setup-toggle-silence-personality))))

(defvar emacsvox-comint-output-monitor nil
  " Monitor comint output.
When  on,  comint output is spoken even when the
buffer is not current or its window live.")

(make-variable-buffer-local 'emacsvox-comint-output-monitor)

(defvar-local emacsvox-comint--pending-output ""
  "Short normalized output waiting for a logical line or prompt boundary.
Long unfinished lines use `emacsvox-comint--pending-buffer' instead.")

(defvar-local emacsvox-comint--pending-buffer nil
  "Owned, undo-free accumulator for a long unfinished output line.")

(defvar-local emacsvox-comint--pending-start nil
  "Marker at the start of unfinished output, even after process exit.")

(defvar-local emacsvox-comint--pending-origin nil
  "Speech connection that received the first part of the unfinished line.")

(defvar-local emacsvox-comint--question-timer nil
  "Timer waiting for more output after a possible Shell question.")

(defun emacsvox-comint--cancel-question ()
  "Cancel a delayed question without losing the rest of the line."
  (when emacsvox-comint--question-timer
    (cancel-timer emacsvox-comint--question-timer)
    (setq emacsvox-comint--question-timer nil)
    (remove-hook 'pre-command-hook #'emacsvox-comint--discard-interrupted-output t)))

(defconst emacsvox-comint--pending-string-limit 8192
  "Maximum unfinished characters assembled with string concatenation.")

(defun emacsvox-comint--clear-pending-output ()
  "Discard pending text and release its owned accumulator."
  (emacsvox-comint--cancel-question)
  (let ((buffer emacsvox-comint--pending-buffer))
    (setq emacsvox-comint--pending-output ""
          emacsvox-comint--pending-buffer nil
          emacsvox-comint--pending-start nil
          emacsvox-comint--pending-origin nil)
    (when (buffer-live-p buffer) (kill-buffer buffer))))

(defun emacsvox-comint--pending-size ()
  "Count the pending characters without copying the accumulator."
  (if (buffer-live-p emacsvox-comint--pending-buffer)
      (buffer-size emacsvox-comint--pending-buffer)
    (length emacsvox-comint--pending-output)))

(defun emacsvox-comint--pending-clipped-p ()
  "Whether any part of the pending line is outside the accessible buffer."
  (when-let* ((start emacsvox-comint--pending-start))
    (not (<= (point-min) start (+ start (emacsvox-comint--pending-size)) (point-max)))))

(defun emacsvox-comint--pending-output-text ()
  "Materialize pending output only when it needs to be delivered or inspected."
  (if (buffer-live-p emacsvox-comint--pending-buffer)
      (with-current-buffer emacsvox-comint--pending-buffer (buffer-string))
    emacsvox-comint--pending-output))

(defvar-local emacsvox-comint--last-prompt nil
  "Recognized prompt or explicit Shell prompt to match in new output.")

(defun emacsvox-comint--prompt-copy (prompt)
  "Keep a plain copy of PROMPT for matching, redacting marked words."
  (substring-no-properties (emacsvox-aural--mask-passwords prompt)))

(defvar-local emacsvox-comint--read-next-prompt nil
  "Non-nil after interactive Shell input until output or the next prompt.")

(defvar-local emacsvox-comint--prompt-awaiting-padding nil
  "Non-nil when a just-recognized prompt may receive trailing whitespace.")

(defun emacsvox-comint--discard-interrupted-output ()
  "Forget an incomplete line and any prompt feedback waiting for it."
  (emacsvox-comint--clear-pending-output)
  (setq emacsvox-comint--prompt-awaiting-padding nil
        emacsvox-comint--read-next-prompt nil))

;;; Semantic aural presentation:

(defun emacsvox-comint--module ()
  "Return the aural module for the current command-interaction buffer."
  (if (derived-mode-p 'shell-mode) 'shell 'comint))

(defun emacsvox-comint--interaction-kind ()
  "Return the semantic command-interaction kind for the current buffer."
  (if (derived-mode-p 'shell-mode) 'shell 'repl))

(defun emacsvox-comint-enable-aural-context ()
  "Identify the current command-interaction buffer to Aural Presentation."
  (setq-local emacsvox-aural-module (emacsvox-comint--module)))

(defun emacsvox-comint-facts (role &optional event operation properties)
  "Return command-interaction facts for ROLE.
EVENT and OPERATION describe the interaction.  PROPERTIES is an additional
property list appended to the result."
  (append
   (list :role role
         :command-interaction-kind
         (emacsvox-comint--interaction-kind))
   (when event (list :events (list event)))
   (when operation (list :command-operation operation))
   properties))

(defun emacsvox-comint--call-with-aural-presentation
    (facts occasion function &rest arguments)
  "Call FUNCTION with ARGUMENTS in one frozen command presentation.
FACTS describe the object or event, and OCCASION describes the interaction."
  (emacsvox-aural-call-with-submission
   function
   :facts (or facts (emacsvox-comint-facts 'command-interaction))
   :module (emacsvox-comint--module)
   :occasion (or occasion 'navigation)
   :arguments arguments))

(defun emacsvox-comint--present-feedback
    (facts occasion icon function &rest arguments)
  "Under FACTS and OCCASION, present ICON then call FUNCTION with ARGUMENTS."
  (emacsvox-comint--call-with-aural-presentation
   facts occasion
   (lambda ()
     (when icon (emacsvox-icon icon))
     (apply function arguments))))

(defun emacsvox-comint--output-text (text)
  "Omit Comint's temporary prompt highlighting from confirmed output TEXT.
Comint marks the last unfinished line as a prompt.  That can include
part of a word from a previous chunk or all the text before a prompt."
  (let (copy)
    (pcase-dolist (`(,start ,end ,props) (object-intervals text))
      (let ((face (plist-get props 'font-lock-face)))
        (when (or (eq face 'comint-highlight-prompt)
                  (and (consp face) (memq 'comint-highlight-prompt face)))
          (unless copy (setq copy (copy-sequence text)))
          (add-text-properties
           start end
           (list 'font-lock-face (and (consp face) (remq 'comint-highlight-prompt face))
                 emacsvox-aural-source-faces-property
                 (emacsvox-aural--normalize-source-face-records
                  (cl-remove-if
                   (lambda (record)
                     (and (eq (plist-get record :source) 'text-property)
                          (eq (plist-get record :property) 'font-lock-face)
                          (eq (plist-get record :face) 'comint-highlight-prompt)))
                   (plist-get props emacsvox-aural-source-faces-property))))
           copy))))
    (or copy text)))

(defun emacsvox-comint--submit
    (content facts occasion &optional icon icon-phase)
  "Submit CONTENT with FACTS and OCCASION as one aural transaction.
When ICON is non-nil, preserve it in ICON-PHASE, which defaults to `before'."
  (emacsvox-aural-submit
   (if (eq (plist-get facts :role) 'command-output)
       (emacsvox-comint--output-text content)
     content)
   :facts facts
   :module (emacsvox-comint--module)
   :occasion occasion
   :compatibility-actions
   (when icon
     (list
      (emacsvox-aural-compatibility-icon icon icon-phase)))))

(defun emacsvox-comint--present-line-feedback
    (facts occasion icon icon-phase &optional argument)
  "Present one physical line with ICON in ICON-PHASE.

FACTS, OCCASION, and ARGUMENT have their usual Comint presentation meanings.
The cue and line share one native delivery transaction."
  (emacsvox-comint--call-with-aural-presentation
   facts occasion
   #'emacsvox-speak--present-physical-line
   argument
   (when icon
     (list
      (emacsvox-aural-compatibility-icon icon icon-phase)))))

;;;###autoload
(defun emacsvox-toggle-comint-output-monitor (&optional prefix)
  "Toggle whether autospeech follows this Comint buffer in the background.
Interactive PREFIX toggles the global default and applies it locally."
  (interactive "P")
  (if prefix
      (progn
        (setq-default
         emacsvox-comint-output-monitor
         (not (default-value 'emacsvox-comint-output-monitor)))
        (setq emacsvox-comint-output-monitor
              (default-value 'emacsvox-comint-output-monitor)))
    (setq emacsvox-comint-output-monitor
          (not emacsvox-comint-output-monitor)))
  ;; The foreground line is still audible when only monitoring changes.
  (when (and (derived-mode-p 'comint-mode) (not (emacsvox-comint--automatic-feedback-p)))
    (emacsvox-comint--discard-interrupted-output))
  (when
      (and
       (boundp 'tts-speaker-process)
       (process-live-p tts-speaker-process))
    (tts--protocol-sync))
  (when (called-interactively-p 'interactive)
    (emacsvox-comint--present-feedback
     (emacsvox-comint-facts
      'command-interaction 'state-changed 'setting)
     'state-change
     (if emacsvox-comint-output-monitor 'on 'off)
     #'message
     (format "Turned %s emacsvox-comint-output-monitor  %s."
             (if emacsvox-comint-output-monitor "on" "off")
             (if prefix "" " locally")))))

(defun emacsvox-comint--prompt-regexps ()
  "Return the prompt expressions used by the current interaction buffer."
  (delq nil (list comint-prompt-regexp
                  (and (derived-mode-p 'shell-mode) shell-prompt-pattern))))

(defun emacsvox-comint--full-prompt-match-p (text)
  "Return non-nil when TEXT is exactly a configured Comint prompt."
  (and
   (> (length text) 0)
   (cl-some
    (lambda (regexp)
      (and
       (stringp regexp)
       (> (length regexp) 0)
       (condition-case nil
           (string-match-p
            (concat "\\`\\(?:" regexp "\\)\\'")
            (substring-no-properties text))
         (invalid-regexp nil))))
    (emacsvox-comint--prompt-regexps))))

(defun emacsvox-comint--final-line-start (text)
  "Return the index after TEXT's last newline, or zero.
Search backward once, including when TEXT ends in a newline."
  (if-let* ((newline (cl-position ?\n text :from-end t)))
      (1+ newline)
    0))

(defun emacsvox-comint--split-final-prompt (text)
  "Split a recognized final prompt from TEXT.
Return (OUTPUT . PROMPT), or nil when TEXT does not end in a prompt.  A
previously observed prompt can delimit output that did not end in a newline."
  (let* ((plain (substring-no-properties text))
         (known emacsvox-comint--last-prompt)
         (known-start
          (and
           (stringp known)
           (> (length known) 0)
           (string-suffix-p known plain)
           (- (length text) (length known)))))
    (cond
     (known-start
      (cons
       (substring text 0 known-start)
       (substring text known-start)))
     (t
      (let* ((line-start (emacsvox-comint--final-line-start plain))
             (tail (substring text line-start)))
        (when (emacsvox-comint--full-prompt-match-p tail)
          (cons (substring text 0 line-start) tail)))))))

(defun emacsvox-comint--partition-long-output (text)
  "Append TEXT without recopying a long unfinished line on each chunk.
Return output and prompt strings, retaining an unfinished tail privately."
  (unless (buffer-live-p emacsvox-comint--pending-buffer)
    (setq emacsvox-comint--pending-buffer
          (generate-new-buffer " *emacsvox-comint-output*"))
    (with-current-buffer emacsvox-comint--pending-buffer
      (setq buffer-undo-list t))
    (add-hook 'kill-buffer-hook #'emacsvox-comint--clear-pending-output nil t)
    (add-hook 'change-major-mode-hook #'emacsvox-comint--clear-pending-output nil t))
  (let* ((buffer emacsvox-comint--pending-buffer)
         (prefix emacsvox-comint--pending-output)
         (known emacsvox-comint--last-prompt)
         (regexps (emacsvox-comint--prompt-regexps))
         (fold-search case-fold-search)
         (syntax (syntax-table))
         output prompt pending)
    (setq emacsvox-comint--pending-output "")
    (with-current-buffer buffer
      (set-syntax-table syntax)
      ;; Comint can mark any unfinished output as a read-only prompt.
      ;; Only the private copy needs to be editable when the line ends.
      (let ((case-fold-search fold-search)
            (inhibit-read-only t)
            (inhibit-modification-hooks t))
        (goto-char (point-max))
        (insert prefix)
        (let ((start (point)))
          (insert text)
          ;; Previously retained text contains no newline. Only the new chunk
          ;; needs searching to find a new complete output boundary.
          (let* ((tail-start (if (string-search "\n" text)
                                 (+ start (emacsvox-comint--final-line-start text))
                               (point-min)))
                 (known-start
                  (and (stringp known) (not (string-empty-p known))
                       (<= (length known) (buffer-size))
                       (let ((begin (- (point-max) (length known))))
                         (and (equal known (buffer-substring-no-properties begin (point-max)))
                              begin))))
                 (prompt-start
                  (or known-start
                      (save-restriction
                        (narrow-to-region tail-start (point-max))
                        (goto-char (point-min))
                        (and (not (eobp))
                             (save-match-data
                               (cl-some
                                (lambda (regexp)
                                  (and (stringp regexp) (not (string-empty-p regexp))
                                       (condition-case nil
                                           (looking-at (concat "\\(?:" regexp "\\)\\'"))
                                         (invalid-regexp nil))))
                                regexps))
                             tail-start)))))
            (setq output (buffer-substring (point-min) (or prompt-start tail-start))
                  prompt (when prompt-start (buffer-substring prompt-start (point-max))))
            (delete-region (point-min) (if prompt-start (point-max) tail-start))
            (when (<= (buffer-size) emacsvox-comint--pending-string-limit)
              (setq pending (buffer-string)))))))
    (when pending
      (emacsvox-comint--clear-pending-output)
      (setq emacsvox-comint--pending-output pending))
    (when prompt
      (setq emacsvox-comint--last-prompt (emacsvox-comint--prompt-copy prompt)
            emacsvox-comint--prompt-awaiting-padding
            (string-match-p "[$#%>]\\'" emacsvox-comint--last-prompt)))
    (list :output output :prompt prompt :pending pending)))

(defun emacsvox-comint--partition-output (text replace-p)
  "Partition normalized inserted TEXT into output, prompt, and pending text.
When REPLACE-P is non-nil, TEXT replaces pending carriage-motion output.
The :pending field contains a short tail; long tails remain in the owned
accumulator until a line/prompt boundary or final flush."
  (when replace-p (emacsvox-comint--clear-pending-output))
  (let ((plain-text (substring-no-properties text)))
    (if
        (and
         (not replace-p)
         emacsvox-comint--prompt-awaiting-padding
         (string-match-p "\\`[ \t]+\\'" plain-text))
        (progn
          (setq emacsvox-comint--last-prompt
                (concat emacsvox-comint--last-prompt plain-text)
                emacsvox-comint--prompt-awaiting-padding nil)
          (list :output nil :prompt nil :pending ""))
      (setq emacsvox-comint--prompt-awaiting-padding nil)
      (if (or (buffer-live-p emacsvox-comint--pending-buffer)
              (> (+ (length emacsvox-comint--pending-output) (length text))
                 emacsvox-comint--pending-string-limit))
          (emacsvox-comint--partition-long-output text)
        (let* ((combined
		(if replace-p
                    text
                  (concat emacsvox-comint--pending-output text)))
               (prompt-split (emacsvox-comint--split-final-prompt combined))
               output prompt)
          (if prompt-split
              (setq output (car prompt-split)
                    prompt (cdr prompt-split)
                    emacsvox-comint--pending-output ""
                    emacsvox-comint--last-prompt
                    (emacsvox-comint--prompt-copy prompt)
                    emacsvox-comint--prompt-awaiting-padding
                    (string-match-p
                     "[$#%>]\\'" emacsvox-comint--last-prompt))
            (let* ((plain (substring-no-properties combined))
                   (pending-start (emacsvox-comint--final-line-start plain)))
              (setq output (substring combined 0 pending-start)
                    emacsvox-comint--pending-output
                    (substring combined pending-start))))
          (list :output output :prompt prompt
		:pending emacsvox-comint--pending-output))))))

(defun emacsvox-comint--automatic-feedback-p ()
  "Return non-nil when process output should be presented in this buffer."
  (and
   emacsvox-comint-autospeak
   (or
    emacsvox-comint-output-monitor
    (eq (current-buffer) (window-buffer (selected-window))))))

(declare-function emacsvox-frame-speech-endpoint "emacsvox-frame-speech" (&optional frame))
(declare-function emacsvox-frame-speech--origin "emacsvox-frame-speech" ())
(declare-function emacsvox-frame-speech-call "emacsvox-frame-speech" (endpoint function &rest args))
(declare-function emacsvox-frame-speech--with-origin "emacsvox-frame-speech"
                  (owner function &rest args))

(defun emacsvox-comint--call-in-output-buffer (buffer function &rest args)
  "Call FUNCTION with ARGS in BUFFER for process feedback.
Between commands, output in the selected window follows its frame's
speech attachment.  Preserve explicit destinations and leave background
monitors on their usual route."
  (with-current-buffer buffer
    (if-let* (((eq buffer (window-buffer (selected-window))))
              ((featurep 'emacsvox-frame-speech))
              ((not (emacsvox-frame-speech--origin)))
              (endpoint (emacsvox-frame-speech-endpoint)))
        (apply #'emacsvox-frame-speech--with-origin endpoint function args)
      (apply function args))))

(defun emacsvox-comint--check-pending-masks (text start end)
  "Check masks and folds between START and END on the pending prefix of TEXT.
A filter may recognise a secret only once it has seen the next chunk.
Keep explicit protection captured earlier.  Recheck ordinary folds when
the corresponding output is still in the buffer."
  (when (and start (not (string-empty-p text)))
    (let ((pos (max (point-min) start))
          (limit (min (point-max) end (+ start (length text)))))
      (while (< pos limit)
        (let* ((next (next-char-property-change pos limit))
               (from (- pos start)) (to (- next start))
               (hidden emacsvox-aural-source-invisible-property)
               (mask (cond ((emacsvox-aural--concealed-at-p pos) 'concealed)
                           ((emacsvox-aural--marked-at-p pos) t))))
          (when mask
            (put-text-property from to 'emacsvox-aural--password-source mask text))
          (when (emacsvox-aural-voice-inaudible-p (get-char-property pos 'personality))
            (put-text-property from to 'personality 'inaudible text))
          (cond
           ((invisible-p pos)
            (put-text-property from to hidden t text))
           ((and (text-property-not-all from to hidden nil text)
                 (equal (substring-no-properties text from to)
                        (buffer-substring-no-properties pos next)))
            (remove-list-of-text-properties from to (list hidden 'invisible) text)))
          (setq pos next)))
      (setq text (emacsvox-aural--mask-passwords text nil t))))
  text)

(defun emacsvox-comint--at-origin (origin function &rest args)
  "Present through ORIGIN, discarding a callback if the connection expired."
  (if (and origin (featurep 'emacsvox-frame-speech))
      (apply #'emacsvox-frame-speech-call origin function args)
    (apply function args)))

(defun emacsvox-comint--read-output (text &optional origin)
  "Read nonblank TEXT through the connection where it began."
  (unless (string-blank-p text)
    (emacsvox-comint--at-origin
     origin #'emacsvox-comint--submit text
     (emacsvox-comint-facts 'command-output 'command-output-received) 'continuous)))

(defvar-local emacsvox-comint--prompt-directory-width nil
  "Length of the directory name at the start of the last Shell prompt.")

(defun emacsvox-comint--earlier-prompt-prefix (prefix prompt)
  "Check PREFIX before PROMPT when autospeak discarded a partial write."
  (when-let* ((process (get-buffer-process (current-buffer)))
              (mark (marker-position (process-mark process)))
              (end (- mark (length prompt)))
              (start (- end (length prefix)))
              ((<= (point-min) start mark (point-max)))
              ((equal (concat prefix prompt) (buffer-substring-no-properties start mark))))
    (emacsvox-aural-source-substring start end)))

(defun emacsvox-comint--track-shell-directory (partition known)
  "Update the directory at a Shell prompt and correct PARTITION if needed.
When the new name ends with the old one, matching the KNOWN prompt can
leave the beginning of the new name in the output.  Use the actual text
from the process so that marks and voices survive."
  (when-let* ((prompt (plist-get partition :prompt))
              ((derived-mode-p 'shell-mode)))
    (when (bound-and-true-p dirtrack-procfs-mode)
      (emacsvox-shell-dirtrack-procfs))
    (let* ((name (file-name-nondirectory (directory-file-name default-directory)))
           (width emacsvox-comint--prompt-directory-width)
           (output (plist-get partition :output)))
      (when-let* ((extra (and width (- (length name) width)))
                  ((and (> extra 0) (equal prompt known)))
                  ((string-prefix-p (substring name extra) prompt))
                  (expected (substring name 0 extra))
                  (prefix (cond ((string-suffix-p expected output)
                                 (substring output (- extra)))
                                ((< (length output) extra)
                                 (emacsvox-comint--earlier-prompt-prefix expected prompt)))))
        (setq prompt (concat prefix prompt)
              emacsvox-comint--last-prompt (emacsvox-comint--prompt-copy prompt))
        (setf (plist-get partition :prompt) prompt
              (plist-get partition :output)
              (if (< (length output) extra) "" (substring output 0 (- extra)))))
      (setq emacsvox-comint--prompt-directory-width
            (and (not (string-empty-p name))
                 (string-prefix-p name prompt)
                 (string-match-p (rx string-start (any " #$%>:"))
                                 (substring prompt (length name)))
                 (length name)))))
  partition)

(defun emacsvox-comint--wait-for-question ()
  "Read a likely Shell question once after a short pause in output."
  (when-let* ((start emacsvox-comint--pending-start)
              ((derived-mode-p 'shell-mode))
              (buffer (current-buffer))
              (process (get-buffer-process buffer))
              (end (marker-position (process-mark process)))
              ((<= (point-min) start end (point-max)))
              ((= (+ start (emacsvox-comint--pending-size)) end))
              ((save-excursion
                 (goto-char end)
                 (skip-chars-backward " \t" start)
                 (and (> (point) start) (memq (char-before) '(?: ??))))))
    (let ((tick (buffer-chars-modified-tick)) timer)
      (setq timer
            (run-at-time
             0.2 nil
             (lambda ()
               (when (buffer-live-p buffer)
                 (with-current-buffer buffer
                   (when (eq timer emacsvox-comint--question-timer)
                     (if (and (process-live-p process)
                              (eq process (get-buffer-process buffer))
                              (= end (process-mark process))
                              (= tick (buffer-chars-modified-tick)))
                         (emacsvox-comint--flush-pending-output)
                       (emacsvox-comint--discard-interrupted-output)))))))
            emacsvox-comint--question-timer timer)
      (add-hook 'pre-command-hook #'emacsvox-comint--discard-interrupted-output nil t)
      (add-hook 'kill-buffer-hook #'emacsvox-comint--clear-pending-output nil t)
      (add-hook 'change-major-mode-hook #'emacsvox-comint--clear-pending-output nil t))))

(defun emacsvox-comint--present-process-output (text raw-output &optional start)
  "Present normalized inserted TEXT corresponding to RAW-OUTPUT.
START marks the new chunk in the process buffer.  Check earlier chunks
only when a complete line or prompt is ready.  Carriage-return chunks
replace pending progress output."
  (emacsvox-comint--cancel-question)
  (let* ((replace (string-prefix-p "\r" raw-output))
         (begin (and start (not replace) emacsvox-comint--pending-start))
         (origin (or (and (featurep 'emacsvox-frame-speech)
                          (emacsvox-frame-speech--origin))
                     'desktop))
         (previous (and (not replace) emacsvox-comint--pending-origin))
         (prefix-size (and previous (emacsvox-comint--pending-size)))
         (known emacsvox-comint--last-prompt)
         (partition (emacsvox-comint--track-shell-directory
                     (emacsvox-comint--partition-output text replace) known))
         (output (plist-get partition :output))
         (prompt (plist-get partition :prompt))
         (present-p (emacsvox-comint--automatic-feedback-p))
         (has-output (and output (not (string-blank-p output))))
         (read-prompt (and emacsvox-comint--read-next-prompt (not has-output))))
    ;; A command's output and the next prompt can arrive in separate chunks.
    (when (or prompt has-output (not present-p))
      (setq emacsvox-comint--read-next-prompt nil))
    (let ((pending (or (buffer-live-p emacsvox-comint--pending-buffer)
                       (not (string-empty-p emacsvox-comint--pending-output)))))
      (setq emacsvox-comint--pending-origin
            (and pending (or (and (zerop (length output)) previous) origin))
            emacsvox-comint--pending-start
            (when (and start pending)
              (if (zerop (length output))
                  (or begin (copy-marker start))
                (copy-marker (+ (or begin start) (length output)))))))
    (when begin
      (when output
        (setq output (emacsvox-comint--check-pending-masks output begin start)))
      (when prompt
        (setq prompt (emacsvox-comint--check-pending-masks
                      prompt (+ begin (length output)) start)
              emacsvox-comint--last-prompt (emacsvox-comint--prompt-copy prompt))))
    (if (not present-p)
        ;; Never announce output later merely because autospeak or monitoring
        ;; was enabled after it arrived.
        (emacsvox-comint--clear-pending-output)
      (when has-output
        ;; Only the first line can have started on an earlier connection.
        (if-let* ((newline (and previous (not (eq previous origin))
                                (string-search "\n" output))))
            (progn
              (emacsvox-comint--read-output (substring output 0 (1+ newline)) previous)
              (emacsvox-comint--read-output (substring output (1+ newline))))
          (emacsvox-comint--read-output output previous)))
      (emacsvox-comint--wait-for-question)
      (when prompt
        (emacsvox-comint--at-origin
         (and previous (< (length output) prefix-size) previous)
         (lambda ()
           (let ((facts (emacsvox-comint-facts 'command-prompt 'command-prompt-ready)))
             (if read-prompt
                 (emacsvox-comint--submit prompt facts 'notification 'item)
               (emacsvox-comint--present-feedback facts 'notification 'item #'ignore)))))))))

(defun emacsvox-comint--flush-pending-output ()
  "Present and clear any final non-newline process output."
  (let ((origin emacsvox-comint--pending-origin)
        (output (unless (emacsvox-comint--pending-clipped-p)
                  (emacsvox-comint--check-pending-masks
                   (emacsvox-comint--pending-output-text)
                   emacsvox-comint--pending-start (point-max)))))
    (emacsvox-comint--discard-interrupted-output)
    (when (and output (emacsvox-comint--automatic-feedback-p))
      (emacsvox-comint--read-output output origin))))

(defun emacsvox-comint--process-terminal-p (process)
  "Return non-nil when PROCESS has reached a terminal status."
  (memq (process-status process) '(exit signal closed failed)))

(defun emacsvox-comint--present-process-exit (process)
  "Flush pending output and announce the exit of PROCESS in its buffer."
  (emacsvox-comint--flush-pending-output)
  (when (emacsvox-comint--automatic-feedback-p)
    (let* ((status (process-status process))
           (exit-status (and (memq status '(exit signal))
                             (process-exit-status process)))
           (normal (or (eq status 'closed)
                       (and (eq status 'exit) (zerop exit-status)))))
      (emacsvox-comint--present-feedback
       (emacsvox-comint-facts
        'command-interaction 'command-process-exited 'process-exit
        (when (integerp exit-status)
          (list :command-exit-status exit-status)))
       'notification
       (if normal 'close-object 'warn-user)
       #'ignore))))

(defun emacsvox-comint--handle-process-exit (process _event)
  "Flush and announce one terminal event for PROCESS."
  (when
      (and
       (emacsvox-comint--process-terminal-p process)
       (not (process-get process 'emacsvox-comint-exit-presented)))
    (process-put process 'emacsvox-comint-exit-presented t)
    (when-let* ((buffer (process-buffer process))
                ((buffer-live-p buffer)))
      (emacsvox-comint--call-in-output-buffer
       buffer #'emacsvox-comint--present-process-exit process))))

(defun emacsvox-comint-install-process-sentinel ()
  "Wrap the current Comint process sentinel with aural lifecycle handling."
  (when-let* ((process (get-buffer-process (current-buffer))))
    (let ((sentinel (process-sentinel process))
          (installed
           (process-get process 'emacsvox-comint-sentinel-wrapper)))
      (unless (and installed (eq sentinel installed))
        (let ((previous sentinel)
              wrapper)
          (setq
           wrapper
           (lambda (proc event)
             (condition-case error-data
                 (emacsvox-comint--handle-process-exit proc event)
               (error
                (message
                 "Emacsvox Comint process feedback failed: %s"
                 (error-message-string error-data))))
             (when previous (funcall previous proc event))))
          (process-put process 'emacsvox-comint-sentinel-wrapper wrapper)
          (set-process-sentinel process wrapper))))))

(defun emacsvox-comint--inserted-output (process start)
  "Return normalized output inserted for PROCESS since marker START."
  (when-let* ((buffer (process-buffer process))
              ((buffer-live-p buffer))
              ((eq buffer (marker-buffer start)))
              (process-mark (process-mark process))
              ((eq buffer (marker-buffer process-mark))))
    (with-current-buffer buffer
      (let ((beginning (marker-position start))
            (end (marker-position process-mark)))
        ;; Comint widens for insertion.  A missed write or a clipped
        ;; prefix leaves no reliable way to check the whole line's marks.
        (if (not (<= (point-min) beginning end (point-max)))
            (progn (emacsvox-comint--discard-interrupted-output) nil)
          (when (emacsvox-comint--pending-clipped-p)
            (emacsvox-comint--discard-interrupted-output))
          (emacsvox-aural-source-substring beginning end))))))

;;;###autoload
(defun emacsvox-comint-speech-setup ()
  "Speech setup."
  (emacsvox-comint-enable-aural-context)
  (when emacsvox-use-header-line
    (setq
     header-line-format
     '((:eval
        (mapconcat
         #'identity
         (delq
          nil
          (list
           (format-time-string emacsvox-speak-time-brief-format)
           (propertize (buffer-name) 'personality voice-annotate)
           (abbreviate-file-name default-directory)
           (when (ems--comint-autospeak)
             (propertize "Autospeak" 'personality voice-lighten))
           (when (> (length (window-list)) 1)
             (format "%s windows" (length (window-list))))))
         " ")))))
  (tts-apply-punctuation-mode-policy)
  (emacsvox-pronounce-add-dictionary-entry
   'comint-mode
   emacsvox-pronounce-uuid-pattern
   (cons 're-search-forward
         'emacsvox-pronounce-uuid))
  (emacsvox-pronounce-add-dictionary-entry
   'comint-mode
   emacsvox-pronounce-sha-checksum-pattern
   (cons 're-search-forward
         'emacsvox-pronounce-sha-checksum))
  (emacsvox-pronounce-add-dictionary-entry
   'comint-mode
   emacsvox-pronounce-date-mm-dd-yyyy-pattern
   (cons 're-search-forward
         'emacsvox-pronounce-mm-dd-yyyy-date))
  (emacsvox-pronounce-add-dictionary-entry
   'comint-mode
   emacsvox-pronounce-date-yyyy-mm-dd-pattern
   (cons 're-search-forward
         'emacsvox-pronounce-yyyy-mm-dd-date))
  (emacsvox-pronounce-add-dictionary-entry
   'comint-mode
   emacsvox-pronounce-rfc-3339-datetime-pattern
   (cons 're-search-forward
         'emacsvox-pronounce-decode-rfc-3339-datetime))
  (emacsvox-pronounce-refresh-pronunciations))

(add-hook 'comint-mode-hook 'emacsvox-comint-speech-setup)
(add-hook 'comint-exec-hook #'emacsvox-comint-install-process-sentinel)
(add-hook 'shell-mode-hook #'emacsvox-comint-install-process-sentinel)

;;;  Advice comint:

(defun emacsvox-comint--clear-output (original args start end)
  "Use ORIGINAL and ARGS to clear the result from START to END.
Comint reinserts the prompt through its output filter.  Keep that and
the flush notice out of automatic speech."
  (let ((emacsvox-comint-autospeak nil)
        (inhibit-read-only t)
        (partial (not (eq (char-before end) ?\n))))
    (if (and (not partial) (= start comint-last-input-end))
        (apply original args)
      ;; Comint copies whole lines, including a previous flush notice.
      ;; Give it the prompt on a line of its own and perform the copy once.
      (when (car args) (copy-region-as-kill start end))
      (atomic-change-group
        (when partial (delete-region start end))
        (funcall original nil)))))

(defun emacsvox--advice-comint-delete-output-around (original &rest args)
  "Call ORIGINAL with ARGS and confirm one interactive transcript change."
  (let* ((process (and (ems-interactive-p 'comint-delete-output)
                       (get-buffer-process (current-buffer))))
         ;; Comint reinserts the prompt.  A clipped prompt can move part
         ;; of the result into the draft even when the result is visible.
         (clipped (and process (buffer-narrowed-p)
                       (marker-position comint-last-input-end)
                       (not (<= (point-min) comint-last-input-end
                                (process-mark process) (point-max)))))
         (range (and process (not clipped) (emacsvox-comint--output-range t))))
    (cond
     ((not process) (apply original args))
     (range
      (prog1 (emacsvox-comint--clear-output original args (car range) (cdr range))
        (setq emacsvox--output-flush-start (copy-marker comint-last-input-end))
        (emacsvox-comint--submit
         "Output cleared"
         (emacsvox-comint-facts 'command-interaction 'object-changed 'delete-output)
         'state-change 'delete-object)))
     (t
      (emacsvox-comint--submit
       (if clipped "Widen to clear output" "No output")
       (emacsvox-comint-facts 'command-interaction 'operation-failed 'delete-output)
       'state-change)
      nil))))

(advice-add
 'comint-delete-output :around
 #'emacsvox--advice-comint-delete-output-around
 '((name . emacsvox)))

(cl-loop
 for target in
 '(comint-history-isearch-backward
   comint-history-isearch-backward-regexp)
 for function =
 (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(progn
     (defun ,function (&rest _)
       "Cue and speak after an interactive Comint history search."
       (when (ems-interactive-p ',target)
         (save-excursion
           (comint-bol-or-process-mark)
           (emacsvox-comint--present-line-feedback
            (emacsvox-comint-facts
             'command-input 'focus-entered 'history-navigation
             '(:command-input-origin history))
            'navigation 'select-object 'before 1))))
     (advice-add
      ',target :after #',function '((name . emacsvox))))))

(defun emacsvox--advice-comint-clear-buffer-around (original &rest args)
  "Confirm a clear only when ORIGINAL removes text with ARGS."
  (let ((size (buffer-size)))
    (prog1 (apply original args)
      (when (and (ems-interactive-p 'comint-clear-buffer) (< (buffer-size) size))
        (emacsvox-comint--present-line-feedback
         (emacsvox-comint-facts 'command-interaction 'object-changed 'clear-buffer)
         'state-change 'delete-object 'before)))))

(advice-add
 'comint-clear-buffer :around
 #'emacsvox--advice-comint-clear-buffer-around
 '((name . emacsvox)))

(defvar emacsvox-comint--expanding nil
  "While inserting a magic space, either pending or expanded.")
(defvar emacsvox--message-presenter)
(defvar emacsvox-word-echo)
(defvar emacsvox-character-echo)
(declare-function emacsvox--announce-new-message "emacsvox-advice-messages" (text))

(defun emacsvox-comint--expansion-feedback (original arguments space)
  "Call ORIGINAL with ARGUMENTS and read an expanded input once.
When SPACE is non-nil, Comint inserts spaces after the expansion.
Leave ordinary spaces to the normal typing echo."
  (let* ((emacsvox-comint--expanding (and space 'pending))
         (emacsvox-word-echo emacsvox-word-echo)
         (emacsvox-character-echo emacsvox-character-echo)
         (outer (bound-and-true-p emacsvox--message-presenter))
         failure
         (emacsvox--message-presenter
          (lambda (args text)
            (cond
             ((and (stringp (car args)) (string-prefix-p "History item:" (car args))) t)
             ((member (car args) '("Not found" "Absolute reference cannot be expanded"
                                   "Relative reference exceeds input history size"))
              (setq failure text)
              (when (and space emacsvox-speak-messages (not inhibit-message))
                (setq emacsvox-word-echo nil emacsvox-character-echo nil))
              t)
             (outer (funcall outer args text)))))
         (result (apply original arguments)))
    (cond
     (failure
      (when (and emacsvox-speak-messages (not inhibit-message))
        (emacsvox--announce-new-message failure)))
     ((if space (eq emacsvox-comint--expanding 'expanded) result)
      (emacsvox-comint--present-feedback
       (emacsvox-comint-facts
        'command-input 'object-changed 'completion
        '(:command-input-origin completion))
       'edit 'complete #'emacsvox-speak-region
       (comint-line-beginning-position) (point))))
    result))

(defun emacsvox-comint--expand-history (original &rest arguments)
  "Use the result of ORIGINAL with ARGUMENTS even on equal-length edits."
  (cond
   ((eq emacsvox-comint--expanding 'pending)
    (let ((result (apply original arguments)))
      (when result
        ;; Suppress typing echo for the space after the expanded input.
        (setq emacsvox-comint--expanding 'expanded
              emacsvox-word-echo nil emacsvox-character-echo nil))
      result))
   ((ems-interactive-p 'comint-replace-by-expanded-history)
    (emacsvox-comint--expansion-feedback original arguments nil))
   (t (apply original arguments))))

(advice-add 'comint-replace-by-expanded-history :around
            #'emacsvox-comint--expand-history '((name . emacsvox)))

(defun emacsvox--advice-comint-magic-space-around
    (original argument)
  "Call ORIGINAL once with ARGUMENT, then speak its interactive result."
  (if (ems-interactive-p 'comint-magic-space)
      (emacsvox-comint--expansion-feedback original (list argument) t)
    (funcall original argument)))

(advice-add
 'comint-magic-space :around
 #'emacsvox--advice-comint-magic-space-around
 '((name . emacsvox)))

(defun emacsvox--advice-comint-insert-previous-argument-around
    (original index)
  "Call ORIGINAL with INDEX and read the argument that Comint inserted."
  (if (not (ems-interactive-p 'comint-insert-previous-argument))
      (funcall original index)
    (prog1 (funcall original index)
      ;; Cycling replaces the earlier argument.  Its old end may now
      ;; be past the end of the buffer.
      (let* ((start comint-insert-previous-argument-last-start-pos)
             (text (and start (< start (point))
                        (emacsvox-aural-source-substring start (point))))
             (found (and text (not (string-blank-p text)))))
        (emacsvox-aural-submit
         (if found text "No such argument")
         :module (emacsvox-comint--module) :occasion (if found 'edit 'navigation)
         :facts (if found
                    (emacsvox-comint-facts
                     'command-input 'object-changed 'insert-argument
                     '(:command-input-origin previous-argument))
                  (emacsvox-comint-facts 'command-interaction 'operation-failed 'insert-argument))
         :compatibility-actions
         (when found (list (emacsvox-aural-compatibility-icon 'yank-object 'after)))
         :delivery-policy 'replaceable :replacement-key 'comint-insert-previous-argument
         :interruption-policy 'lane)))))

(advice-add
 'comint-insert-previous-argument :around
 #'emacsvox--advice-comint-insert-previous-argument-around
 '((name . emacsvox)))

;; Customize comint:

(add-hook 'comint-output-filter-functions
          'comint-truncate-buffer)
(when (locate-library "ansi-color")
  (autoload 'ansi-color-for-comint-mode-on "ansi-color" nil t)
  (add-hook 'comint-mode-hook 'ansi-color-for-comint-mode-on))
(add-hook 'comint-output-filter-functions 'comint-strip-ctrl-m)
(add-hook 'comint-output-filter-functions 'comint-watch-for-password-prompt)
(voice-setup-add-map
 '(
   (comint-highlight-prompt voice-lighten-extra)
   (comint-highlight-input voice-bolden-medium)))

(cl-loop
 for mode in
 '(conf-space-mode conf-unix-mode conf-mode)
 do
 (emacsvox-pronounce-add-dictionary-entry
  mode
  emacsvox-pronounce-uuid-pattern
  (cons 're-search-forward
        'emacsvox-pronounce-uuid)))

(defun emacsvox--advice-shell-dirstack-message-around
    (original &rest arguments)
  "Call ORIGINAL once with ARGUMENTS while silencing its messages."
  (ems-with-messages-silenced
   (apply original arguments)))

(advice-add
 'shell-dirstack-message :around
 #'emacsvox--advice-shell-dirstack-message-around
 '((name . emacsvox)))

(defun emacsvox-comint--input-deleted (removed)
  "Describe the command input REMOVED in a Comint buffer."
  (let ((facts (emacsvox-comint-facts
                'command-input 'object-changed nil '(:edit-operation deletion)))
        (text (emacsvox--deletion-text removed)))
    (if text
        (emacsvox-comint--submit text facts 'edit)
      (emacsvox-aural-submit-actions
       :module (emacsvox-comint--module) :facts facts :occasion 'edit))))

(defun emacsvox--advice-comint-delchar-or-maybe-eof-around (original &rest args)
  "Report the edit made by ORIGINAL with ARGS, respecting key remapping."
  (cond
   ((not (eq ems--interactive-fn-name 'comint-delchar-or-maybe-eof))
    (apply original args))
   ;; Emacs 31 calls the global binding interactively.  Let that command
   ;; handle the key, including any remapping to a different operation.
   ((>= emacs-major-version 31)
    (let ((emacsvox--character-deletion-presenter
           (cons (current-buffer) #'emacsvox-comint--input-deleted)))
      (apply original args)))
   ((and (eobp)
         (when-let* ((process (get-buffer-process (current-buffer))))
           (= (point) (marker-position (process-mark process)))))
    (apply original args))
   (t
    (emacsvox--deletion-around
     'comint-delchar-or-maybe-eof original args nil #'emacsvox-comint--input-deleted))))

(advice-add
 'comint-delchar-or-maybe-eof :around
 #'emacsvox--advice-comint-delchar-or-maybe-eof-around
 '((name . emacsvox)))

(defun emacsvox--advice-comint-send-eof-after (&rest _)
  "Confirm a successful EOF from either interactive Comint command."
  (when (or (ems-interactive-p 'comint-send-eof)
            (ems-interactive-p 'comint-delchar-or-maybe-eof))
    (let ((text "Sent EOF to process"))
      (let ((emacsvox-speak-messages nil)) (message "%s" text))
      (when (and emacsvox-speak-messages (not inhibit-message))
        (emacsvox-comint--submit
         text (emacsvox-comint-facts
               'command-interaction 'command-process-signalled 'send-eof)
         'state-change 'key)))))

(advice-add
 'comint-send-eof :after
 #'emacsvox--advice-comint-send-eof-after
 '((name . emacsvox)))

(defun emacsvox--advice-comint-accumulate-after (&rest _)
  "Confirm the line just finished by an interactive Comint accumulation."
  (when (and (ems-interactive-p 'comint-accumulate) (eq (char-before) ?\n))
    (save-excursion
      (goto-char (1- (point)))
      ;; A single input field may span several physical lines.
      (goto-char (max (pos-bol) (min (point) (comint-line-beginning-position))))
      (emacsvox-comint--present-line-feedback
       (if (when-let* ((process (get-buffer-process (current-buffer))))
             (< (point) (process-mark process)))
           (emacsvox-comint-facts 'command-interaction 'object-changed 'accumulate)
         (emacsvox-comint-facts
          'command-input 'object-changed 'accumulate
          '(:command-input-origin accumulated)))
       'edit 'select-object 'before 1))))

(advice-add
 'comint-accumulate :after
 #'emacsvox--advice-comint-accumulate-after
 '((name . emacsvox)))

(defun emacsvox-comint--move-input (target original &rest args)
  "Read TARGET's destination when ORIGINAL moves point with ARGS."
  (let ((start (point)))
    (prog1 (apply original args)
      (when (and (ems-interactive-p target) (/= start (point)))
        (if (memq target '(comint-previous-prompt comint-next-prompt))
            (emacsvox-comint--present-line-feedback
             (emacsvox-comint-facts 'command-prompt 'focus-entered 'prompt-navigation)
             'navigation 'item 'before (unless (eolp) 1))
          (let ((emacsvox-show-point t)
                (boundary (eq target 'comint-bol-or-process-mark)))
            (emacsvox-comint--present-line-feedback
             (emacsvox-comint-facts
              'command-input 'focus-entered
              (if boundary 'input-boundary 'command-navigation)
              '(:command-input-origin current))
             'navigation (if boundary 'select-object 'item) 'before)))))))

(dolist (target '(shell-forward-command shell-backward-command
                  comint-bol-or-process-mark comint-previous-prompt comint-next-prompt))
  (advice-add target :around (apply-partially #'emacsvox-comint--move-input target)
              '((name . emacsvox))))

(defun emacsvox-comint--next-prompt-change ()
  "Find a Shell prompt assignment in the accessible command.
Leave point before the value and match group 1 on the variable.
Skip quoted and escaped command separators in ordinary arguments."
  (let ((case-fold-search nil))
    (catch 'found
      (while (re-search-forward
              (rx (or (seq "\\" anything)
                      (seq "'" (* (not "'")) (opt "'"))
                      (seq "\"" (* (or (not (any "\"\\")) (seq "\\" anything))) (opt "\""))
                      (seq (or bol ";" "&&" "||") (* blank)
                           (opt (or "builtin" "command") (+ blank))
                           (or (seq (opt (seq (or "export" "declare" "typeset") (+ blank)
                                              (opt "-" (+ alpha) (+ blank))))
                                    (group-n 1 (or "PS1" "PROMPT_COMMAND") (opt "+") "="))
                               (seq "printf" (+ blank) "-v" (+ blank)
                                    (group-n 1 (or "PS1" "PROMPT_COMMAND")) (+ blank))))))
              nil t)
        (when (match-beginning 1) (throw 'found t))))))

(defun emacsvox-comint--repeated-prompt-p (prompt)
  "Check that PROMPT also preceded the command whose output will be cleared.
A changed shell prompt can still end with the old prompt."
  (when-let* ((input (marker-position comint-last-input-start))
              (begin (- input (length prompt)))
              ((>= begin (point-min))))
    (and (equal prompt (buffer-substring-no-properties begin input))
         (not (and (derived-mode-p 'shell-mode)
                   (save-match-data
                     (save-excursion
                       (save-restriction
                         (narrow-to-region input comint-last-input-end)
                         (goto-char input)
                         (emacsvox-comint--next-prompt-change)))))))))

(defun emacsvox-comint--output-end (start &optional clearing)
  "Find the last output boundary at or after START, excluding a known prompt.
When CLEARING, keep an uncertain final line as Comint does."
  (when-let* ((marker (if-let* ((process (get-buffer-process (current-buffer))))
                          (process-mark process)
                        (cdr comint-last-prompt)))
              (end (marker-position marker))
              ((< start end)))
    ;; Comint highlights even unfinished output as a prompt.  Apply the
    ;; same prompt recognition as autospeak to just the final line.
    (save-excursion
      (save-restriction
        (widen)
        (goto-char end)
        (forward-line 0)
        (let* ((tail (max start (point)))
               (split (emacsvox-comint--split-final-prompt
                       (buffer-substring-no-properties tail end))))
          (cond
           ((and split (or (not clearing) (string-empty-p (car split))
                           (emacsvox-comint--repeated-prompt-p (cdr split))))
            (+ tail (length (car split))))
           (clearing tail)
           (t end)))))))

(defun emacsvox-comint--output-range (&optional clearing)
  "Return accessible result bounds for review or CLEARING, or nil if empty."
  (when-let* ((input-end (marker-position comint-last-input-end))
              (output-end (emacsvox-comint--output-end input-end clearing))
              (start (max (point-min)
                          (save-restriction
                            (widen)
                            (emacsvox--command-output-start input-end output-end))))
              (end (min output-end (point-max)))
              ((< start end)))
    (cons start end)))

(defun emacsvox--advice-comint-show-output-after (&rest _)
  "Read the latest result without including the command, prompt or draft."
  ;; The mark records where review started.  With prompt regexps point
  ;; can be on the command itself.
  (when (ems-interactive-p 'comint-show-output)
    (if-let* ((range (emacsvox-comint--output-range)))
        (let ((emacsvox-show-point t)
              (emacsvox-aural-source-annotation-functions
               (cons #'emacsvox-comint--output-text
                     emacsvox-aural-source-annotation-functions)))
          (emacsvox-comint--call-with-aural-presentation
           (emacsvox-comint-facts
            'command-output 'focus-entered 'output-navigation)
           'navigation #'emacsvox--review-command-output (car range) (cdr range)))
      (emacsvox-comint--submit
       "No output"
       (emacsvox-comint-facts 'command-interaction 'operation-failed 'output-navigation)
       'navigation))))

(advice-add
 'comint-show-output :after
 #'emacsvox--advice-comint-show-output-after
 '((name . emacsvox)))

(defun emacsvox--advice-comint-show-maximum-output-after (&rest _)
  "Cue and speak after showing maximum Comint output."
  (when (ems-interactive-p 'comint-show-maximum-output)
    (let ((emacsvox-show-point t))
      (emacsvox-comint--present-line-feedback
       (emacsvox-comint-facts
        'command-output 'focus-entered 'output-navigation)
       'navigation 'scroll 'before))))

(advice-add
 'comint-show-maximum-output :after
 #'emacsvox--advice-comint-show-maximum-output-after
 '((name . emacsvox)))

(defun emacsvox--advice-comint-copy-old-input-after (&rest _)
  "Read only the input copied in front of the current draft."
  (when-let* (((ems-interactive-p 'comint-copy-old-input))
              (process (get-buffer-process (current-buffer)))
              (start (marker-position (process-mark process)))
              ((< start (point))))
    (emacsvox-comint--submit
     (emacsvox-aural-source-substring start (point))
     (emacsvox-comint-facts 'command-input 'object-changed 'copy-input
                            '(:command-input-origin copied))
     'edit 'yank-object)))

(advice-add
 'comint-copy-old-input :after
 #'emacsvox--advice-comint-copy-old-input-after
 '((name . emacsvox)))

(defun emacsvox--advice-comint-output-filter-around
    (original process output)
  "Call ORIGINAL once, then present normalized logical PROCESS output."
  (let* ((buffer (ignore-errors (process-buffer process)))
         (start
          (and
           (buffer-live-p buffer)
           (ignore-errors (copy-marker (process-mark process))))))
    (unwind-protect
        (let ((result (funcall original process output)))
          (when-let* ((text
                       (and start
                            (ignore-errors
                              (emacsvox-comint--inserted-output
                               process start)))))
            (emacsvox-comint--call-in-output-buffer
             (marker-buffer start) #'emacsvox-comint--present-process-output
             text output start))
          result)
      (when start (set-marker start nil)))))

(advice-add
 'comint-output-filter :around
 #'emacsvox--advice-comint-output-filter-around
 '((name . emacsvox)))

(defun emacsvox-comint--select-visible-completion (buffer)
  "Select and return the first visible completion candidate in BUFFER."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let* ((window (get-buffer-window buffer))
             (position
              (if (window-live-p window)
                  (window-start window)
                (point-min)))
             (limit (point-max)))
        (goto-char position)
        (unless (get-text-property (point) 'completion--string)
          (while
              (and
               (< (point) limit)
               (not (get-text-property (point) 'completion--string)))
            (goto-char
             (or
              (next-single-property-change
               (point) 'completion--string nil limit)
              limit))))
        (emacsvox-speak-completion--candidate (point))))))

(defun emacsvox--advice-comint-dynamic-list-completions-around
    (original completions &optional common-substring)
  "Call ORIGINAL once without its blocking key read, then speak a candidate.
The stock implementation continues to own sorting, highlighting, repeated
scrolling, completion metadata, and window configuration."
  (let ((sorted (sort (copy-sequence completions) #'string-lessp))
        result)
    (ems-with-messages-silenced
     (let ((completion-setup-hook
            (remq
             #'emacsvox-completion-setup-hook completion-setup-hook))
           unread-command-events)
       (cl-letf (((symbol-function 'read-key-sequence)
                  (lambda (&rest _) [emacsvox-comint-nonblocking])))
         (setq result
               (funcall original completions common-substring)))))
    (when-let* ((buffer (get-buffer "*Completions*"))
                (completion
                 (or
                  (emacsvox-comint--select-visible-completion buffer)
                  (car sorted))))
      (with-current-buffer buffer
        (setq-local comint-displayed-dynamic-completions sorted))
      (emacsvox-comint--submit
       completion
       (emacsvox-comint-facts
        'command-interaction 'focus-entered 'completion)
       'navigation 'help))
    result))

(advice-add
 'comint-dynamic-list-completions :around
 #'emacsvox--advice-comint-dynamic-list-completions-around
 '((name . emacsvox)))

(defun emacsvox-comint--read-draft (reader)
  "Keep explicit speech properties on input returned by READER.
A custom reader can supply different text.  Only copy marks from
a matching source field."
  (let* ((start (save-match-data (comint-line-beginning-position)))
         (text (funcall reader))
         (end (+ start (length text))))
    (if (and (stringp text) (<= (point-min) start end (point-max)))
        (emacsvox--protect-choice-text text start end)
      text)))

(defun emacsvox-comint--save-draft (original &rest args)
  "Call ORIGINAL with ARGS, preserving speech marks when Comint copies input."
  (let* ((reader comint-get-old-input)
         (comint-get-old-input
          (lambda ()
            (let ((comint-get-old-input reader))
              (emacsvox-comint--read-draft reader)))))
    (apply original args)))

;; History navigation and copying previous input use the same reader.
(dolist (command '(comint-previous-matching-input comint-goto-input comint-copy-old-input))
  (advice-add command :around #'emacsvox-comint--save-draft
              '((name . emacsvox-comint-draft))))

(defun emacsvox-comint--resubmit (original &rest args)
  "Keep marks when ORIGINAL uses the old input reader for Return with ARGS."
  (if (comint-after-pmark-p)
      (apply original args)
    (apply #'emacsvox-comint--save-draft original args)))

(advice-add 'comint-send-input :around #'emacsvox-comint--resubmit
            '((name . emacsvox-comint-draft)))

(defun emacsvox-comint--history-facts ()
  "Describe the result of cycling through input or returning to the draft."
  (emacsvox-comint-facts
   'command-input 'focus-entered 'history-navigation
   (if comint-input-ring-index
       '(:command-input-origin history)
     '(:command-input-origin current))))

(defun emacsvox-comint--present-history (target)
  "Read the result of TARGET, including any input beyond point."
  (let* ((missing (and (eq target 'comint-get-next-from-history)
                       (null comint-save-input-ring-index)))
         (match (memq target '(comint-next-matching-input-from-input
                               comint-previous-matching-input-from-input)))
         (input
          (unless missing
            ;; Use the same bounds as `comint-delete-input'.  A prefix
            ;; search can leave point inside the first of several lines.
            (emacsvox-aural-source-substring
             (or (marker-position comint-accum-marker)
                 (process-mark (get-buffer-process (current-buffer))))
             (point-max))))
         (text (cond (missing "No previous history command")
                     (comint-input-ring-index input)
                     ((string-empty-p input) "Input restored")
                     (t (concat "Input restored\n" input))))
         (options
          (list :module (emacsvox-comint--module) :occasion 'navigation
                :facts (if missing
                           (emacsvox-comint-facts
                            'command-interaction 'operation-failed 'history-navigation)
                         (emacsvox-comint--history-facts))
                :compatibility-actions
                (unless missing
                  (list (emacsvox-aural-compatibility-icon
                         (if match 'select-object 'item) 'before)))
                :delivery-policy 'replaceable :replacement-key 'comint-history
                :interruption-policy 'lane)))
    ;; A regexp can select an empty ring entry while the draft is saved.
    (if (string-empty-p text)
        (apply #'emacsvox-aural-submit-actions options)
      (apply #'emacsvox-aural-submit text options))))

(defun emacsvox-comint--call-history (target original arguments)
  "Run ORIGINAL with ARGUMENTS and present the result of TARGET once."
  (let ((message-function (symbol-function 'message)))
    (prog1
        (cl-letf
            (((symbol-function 'message)
              (lambda (format-string &rest args)
                (cond
                 ((equal format-string "History item: %d")
                  (ems-with-messages-silenced
                   (apply message-function format-string args)))
                 ((member format-string '("Input restored" "No previous history command"))
                  (let ((emacsvox-speak-messages nil))
                    (apply message-function format-string args)))
                 (t (apply message-function format-string args))))))
          (apply original arguments))
      (if (memq target '(comint-next-input comint-next-matching-input
                         comint-previous-input comint-previous-matching-input))
          (tts-with-punctuations 'all (emacsvox-comint--present-history target))
        (emacsvox-comint--present-history target)))))

(cl-loop
 for target in
 '(comint-next-input
   comint-next-matching-input
   comint-previous-input
   comint-previous-matching-input
   comint-next-matching-input-from-input
   comint-previous-matching-input-from-input
   comint-get-next-from-history
   comint-restore-input)
 for function =
 (intern (format "emacsvox--advice-%s-around" target))
 do
 (eval
  `(progn
     (defun ,function (original &rest arguments)
       "Call ORIGINAL with ARGUMENTS and present interactive history input."
       (if (and (ems-interactive-p ',target)
                (or (not (eq ',target 'comint-restore-input))
                    comint-input-ring-index))
           (emacsvox-comint--call-history ',target original arguments)
         (apply original arguments)))
     (advice-add
      ',target :around #',function '((name . emacsvox))))))

(defun emacsvox-comint--check-prompt-change ()
  "Stop matching the old prompt after a Shell prompt assignment.
A quoted PS1 can separate a new prompt from output on the same line.
Only match a literal suffix that fits the buffer's prompt pattern.
Otherwise learn the next recognized prompt."
  (when (and (derived-mode-p 'shell-mode)
             (marker-position comint-last-input-start)
             (marker-position comint-last-input-end))
    (save-match-data
      (save-excursion
        (save-restriction
          (widen)
          (narrow-to-region comint-last-input-start comint-last-input-end)
          (goto-char (point-min))
          (let ((case-fold-search nil))
            (while (emacsvox-comint--next-prompt-change)
              (setq emacsvox-comint--prompt-directory-width nil
                    emacsvox-comint--last-prompt
                    (and (member (match-string 1) '("PS1=" "PS1"))
                         (looking-at (rx (group (any "'\""))
                                         (group (* (not (any "'\"\\\n"))))
                                         (backref 1) (* blank) (or eol ";")))
                         (let ((prompt (emacsvox-aural-source-substring
                                        (match-beginning 2) (match-end 2))))
                           (and (emacsvox-comint--full-prompt-match-p prompt)
                                (emacsvox-comint--prompt-copy prompt))))))))))))

(defun emacsvox--advice-comint-send-input-after (&rest _)
  "Flush speech and cue an interactively submitted Comint input."
  (emacsvox-comint--check-prompt-change)
  (setq emacsvox-comint--prompt-awaiting-padding nil
        emacsvox-comint--read-next-prompt nil)
  (when (ems-interactive-p 'comint-send-input)
    (setq emacsvox-comint--read-next-prompt
          (and (derived-mode-p 'shell-mode) (emacsvox-comint--automatic-feedback-p)))
    (tts-stop 'all)
    (emacsvox-comint--present-feedback
     (emacsvox-comint-facts
      'command-input 'command-submitted 'submit
      '(:command-input-origin current))
     'state-change 'more #'ignore)))

(advice-add
 'comint-send-input :after
 #'emacsvox--advice-comint-send-input-after
 '((name . emacsvox)))

(defun emacsvox--advice-comint-dynamic-list-input-ring-around (original)
  "Call ORIGINAL with an accessible nonblocking history presentation."
  (if (not (ems-interactive-p 'comint-dynamic-list-input-ring))
      (funcall original)
    (if
        (or (not (ring-p comint-input-ring))
            (ring-empty-p comint-input-ring))
        (message "No history")
      (let ((source-buffer (current-buffer))
            (first-history (ring-ref comint-input-ring 0))
            result)
        (ems-with-messages-silenced
         (let ((completion-setup-hook
                (remq
                 #'emacsvox-completion-setup-hook completion-setup-hook))
               unread-command-events)
           (cl-letf (((symbol-function 'read-event)
                      (lambda (&rest _) 'emacsvox-comint-nonblocking)))
             (setq result
                   (save-current-buffer (funcall original))))))
        (when-let* ((history-buffer (get-buffer " *Input History*"))
                    (entry (emacsvox-comint--select-visible-completion history-buffer)))
          (setq first-history entry))
        (with-current-buffer source-buffer
          (emacsvox-comint--submit
           first-history
           (emacsvox-comint-facts
            'command-input 'focus-entered 'history-navigation
            '(:command-input-origin history))
           'navigation 'help))
        result))))

(advice-add
 'comint-dynamic-list-input-ring :around
 #'emacsvox--advice-comint-dynamic-list-input-ring-around
 '((name . emacsvox)))

(cl-loop
 for (target announcement) in
 '((comint-quit-subjob "Sent quit signal to subjob ")
   (comint-stop-subjob "Stopped the subjob")
   (comint-interrupt-subjob "Interrupted the subjob"))
 for function =
 (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(progn
     (defun ,function (&rest _)
       "Report an interactive signal sent to a Comint subjob."
       (when (ems-interactive-p ',target)
         (emacsvox-comint--call-with-aural-presentation
          (emacsvox-comint-facts
           'command-interaction 'command-process-signalled 'signal)
          'state-change #'message ,announcement)))
     (advice-add
      ',target :after #',function '((name . emacsvox))))))

(defun emacsvox--advice-comint-kill-input-around (original &rest args)
  "Confirm the input that ORIGINAL removed with ARGS."
  (emacsvox--deletion-around
   'comint-kill-input original args nil
   (lambda (removed)
     (emacsvox-comint--call-with-aural-presentation
      (emacsvox-comint-facts
       'command-input 'object-changed 'kill-input
       '(:command-input-origin current))
      'edit #'emacsvox-aural--submit-passage removed 'delete-object))))

(advice-add
 'comint-kill-input :around
 #'emacsvox--advice-comint-kill-input-around
 '((name . emacsvox)))

(defun emacsvox--advice-comint-dynamic-list-filename-completions-after
    (&rest _)
  "Speak filename completions displayed by an interactive Comint command."
  (when (ems-interactive-p 'comint-dynamic-list-filename-completions)
    (emacsvox-comint--call-with-aural-presentation
     (emacsvox-comint-facts
      'command-interaction 'focus-entered 'completion)
     'navigation #'emacsvox-speak-completions-if-available)))

(advice-add
 'comint-dynamic-list-filename-completions :after
 #'emacsvox--advice-comint-dynamic-list-filename-completions-after
 '((name . emacsvox)))

;;; Shell command completion:

(defcustom emacsvox-shell-complete-windows-commands nil
  "Include Windows drive directories in WSL shell command-name completion.
The default omits these directories from command lookup to avoid long
pauses scanning Windows files.  The shell's PATH and ordinary program
execution are unchanged, as is explicit filename completion.
This option affects only local Shell buffers under GNU/Linux with Windows
drive mounts.  Set it to t to restore Windows command-name candidates."
  :group 'emacsvox
  :type 'boolean)

(defun emacsvox-shell--windows-mounts ()
  "Return Windows drive mount directories from the local mount table.
Recognize both WSL's drvfs and its 9p transport, including custom mount
locations.  Return nil if the mount table cannot be read."
  (condition-case nil
      (with-temp-buffer
        (insert-file-contents "/proc/mounts")
        (cl-loop
         for line in (split-string (buffer-string) "\n" t)
         for fields = (split-string line)
         for type = (nth 2 fields)
         when (or (equal type "drvfs")
                  (and (equal type "9p")
                       (string-match-p
                        "\\(?:\\`\\|[,;]\\)aname=drvfs\\(?:[,;]\\|\\'\\)"
                        (or (nth 3 fields) ""))))
         collect
         (file-name-as-directory
          (replace-regexp-in-string
           "\\\\\\([0-7]\\{3\\}\\)"
           (lambda (escape)
             (string (string-to-number (substring escape 1) 8)))
           (nth 1 fields) t t))))
    (file-error nil)))

(defun emacsvox--advice-shell-command-completion-data-around
    (original &rest arguments)
  "Call ORIGINAL with ARGUMENTS using the selected shell completion path.
Only command-name lookup excludes Windows mounts; do not change the shell
environment or retain a filtered `exec-path' outside this call."
  (if-let* (((not emacsvox-shell-complete-windows-commands))
            ((eq system-type 'gnu/linux))
            ((derived-mode-p 'shell-mode))
            ((not (file-remote-p default-directory)))
            (mounts (emacsvox-shell--windows-mounts)))
      (let ((exec-path
             ;; Shell excludes the final exec-directory entry itself.  Keep
             ;; that slot even when Emacs is installed on a Windows drive.
             (append
              (cl-remove-if
               (lambda (directory)
                 (let ((expanded
                        (file-name-as-directory
                         (expand-file-name (or directory ".")))))
                   (cl-some (lambda (mount)
                              (string-prefix-p mount expanded))
                            mounts)))
               (butlast exec-path))
              (last exec-path))))
        (apply original arguments))
    (apply original arguments)))

(advice-add
 'shell--command-completion-data :around
 #'emacsvox--advice-shell-command-completion-data-around
 '((name . emacsvox)))

;;; dirtrack-procfs:

(declare-function shell-dirtrack-mode "shell" (&optional arg))
;; Directory tracking for shell buffers on  systems that have  /proc
;; Adapted from Emacs Wiki:
(defun emacsvox-shell--procfs-directory ()
  "Return the local shell process directory reported by procfs, or nil."
  (when
      (and
       (derived-mode-p 'shell-mode)
       (not (file-remote-p default-directory)))
    (when-let* ((process (get-buffer-process (current-buffer)))
                ((process-live-p process))
                (pid (process-id process))
                ((integerp pid))
                (path (format "/proc/%d/cwd" pid))
                ((file-symlink-p path))
                (directory (ignore-errors (file-truename path)))
                ((file-directory-p directory)))
      (file-name-as-directory directory))))

(defun emacsvox-shell-dirtrack-procfs (&optional output)
  "Update `default-directory' from procfs and return OUTPUT unchanged.
This is called when the logical output assembler recognizes a complete prompt,
so prompts split across process chunks still update the directory."
  (prog1 output
    (when-let* ((directory (emacsvox-shell--procfs-directory))
                ((not
                  (file-equal-p
                   directory (expand-file-name default-directory)))))
      (condition-case nil
          (cd directory)
        (file-error nil)))))

(defun emacsvox-shell--procfs-dirtrack-available-p ()
  "Return non-nil when procfs tracking can serve the current shell."
  (and
   (derived-mode-p 'shell-mode)
   (not (file-remote-p default-directory))
   (file-directory-p "/proc")
   (emacsvox-shell--procfs-directory)))

(define-minor-mode dirtrack-procfs-mode
  "Toggle procfs-based directory tracking (Dirtrack-Procfs mode).
With a prefix argument ARG, enable Dirtrack-Procfs mode if ARG is
positive, and disable it otherwise. If called from Lisp, enable
the mode if ARG is omitted or nil.

This is an alternative to `shell-dirtrack-mode' which works by
examining the shell process's current directory with procfs. It
only works on systems that have a /proc filesystem that looks
like Linux's; specifically, /proc/PID/cwd should be a symlink to
process PID's current working directory.

Turning on Dirtrack-Procfs mode automatically turns off
Shell-Dirtrack mode; turning it off does not re-enable it.  Remote shells and
shells without a live local procfs entry retain Shell-Dirtrack mode."
  :init-value nil
  :lighter ""
  :keymap nil
  (when dirtrack-procfs-mode
    (if (emacsvox-shell--procfs-dirtrack-available-p)
        (shell-dirtrack-mode 0)
      (setq dirtrack-procfs-mode nil))))

(defun emacsvox-shell-maybe-enable-dirtrack-procfs ()
  "Enable procfs tracking when it is safe for the current local shell."
  (when (emacsvox-shell--procfs-dirtrack-available-p)
    (dirtrack-procfs-mode 1)))

(when (file-exists-p "/proc")
  (add-hook 'shell-mode-hook #'emacsvox-shell-maybe-enable-dirtrack-procfs))

;;; zoxide:
;;; Inspired by zoxide.el
(defconst emacsvox-comint-zoxide (executable-find "zoxide")
  "Zoxide Executable")
;;;###autoload
(defun emacsvox-zoxide (q)
  "Query zoxide  and launch dired.
Shell Utility zoxide --- implemented in Rust --- lets you jump to
directories that are used often. "
  (interactive "sZoxide:")
  (if-let*
      ((z emacsvox-comint-zoxide)
       (target
        (with-temp-buffer; match found here if process returns 0
          (if (= 0 (call-process z nil t nil "query" q))
              (string-trim (buffer-string))))))
      (funcall-interactively #'dired  target)
    (unless z (error "Install zoxide"))
    (unless target (error "No Match"))))

(provide 'emacsvox-wizards)
(provide 'emacsvox-comint)

;;; emacsvox-comint.el ends here

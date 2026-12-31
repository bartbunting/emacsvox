;;; emacsvox-advice-messages.el --- Core message and error feedback   -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1995, 1996, 1997 by T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, Speech, Advice, Spoken output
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

;; Message filtering and duplicate suppression, progress, Eldoc and errors.
;; Caches and filter configuration stay with their feedback functions.  The
;; facade retains advice installation, Eldoc hooks and error-handler selection.

;;; Code:

(require 'cl-lib)
(require 'emacsvox-preamble)
(require 'emacsvox-input-protection)
(require 'emacsvox-aural-submission)

(defvar emacsvox-last-message nil
  "Last output from `message'.")

(defvar ems--lazy-msg-time (current-time)
  "Time message was spoken")

(defcustom emacsvox-speak-messages-filter
  '("Decrypting" "psession"  "auto saving")
  "List of strings used to filter spoken messages."
  :type '(repeat :tag "Filtered Strings"
                 (string :tag "String" ))
  :set
  #'(lambda (sym val)
      (set-default sym val ) ; turn list into a pattern to use
      (setq ems--message-filter (regexp-opt val)))
  :group 'emacsvox-speak)

(defvar ems--message-filter)

(defun emacsvox--spoken-process-status (text)
  "Return the speakable part of TEXT when message feedback is enabled."
  (when (and emacsvox-speak-messages (not inhibit-message))
    (let ((copy (string-trim (emacsvox-aural--feedback-copy text t))))
      (unless (or (string-empty-p copy)
                  (and (bound-and-true-p ems--message-filter)
                       (string-match-p ems--message-filter copy)))
        copy))))

(defun emacsvox--report-process-start (text module &optional facts)
  "Confirm a started process with TEXT and a progress cue for MODULE and FACTS."
  (condition-case err
      (let* ((status (let ((emacsvox-speak-messages nil)) (message "%s" text)))
             (spoken (emacsvox--spoken-process-status status))
             (args (list :module module :occasion 'state-change :lane 'main
                         :facts (append facts '(:events (operation-started)))
                         :compatibility-actions
                         (list (emacsvox-aural-compatibility-icon 'progress)))))
        (if spoken
            (progn
              (setq emacsvox-last-message (emacsvox-aural--replay-copy spoken))
              (apply #'emacsvox-aural-submit spoken args))
          (apply #'emacsvox-aural-submit-actions args)))
    (error
     (emacsvox-aural-diagnostic-log-event
      'message-feedback-error :outcome 'operation-started :condition (car err)))))

(defun emacsvox--advice-shell-command-around (original command &rest args)
  "Confirm an interactive background COMMAND after ORIGINAL accepts ARGS.
Emacs sets up the output buffer's mode once it has started the process.
Leave the window choice, process filter and exit message to Emacs."
  (let ((target ems--interactive-fn-name))
    (if (not (and (memq target '(shell-command async-shell-command
                                 project-shell-command project-async-shell-command
                                 projectile-run-shell-command-in-root
                                 projectile-run-async-shell-command-in-root))
                  (string-match-p (rx "&" (* (any " \t")) string-end) command)))
        (apply original command args)
      (let ((mode async-shell-command-mode) job)
        (prog1
            (let ((async-shell-command-mode
                   (lambda ()
                     (setq job (get-buffer-process (current-buffer)))
                     (let ((async-shell-command-mode mode)) (funcall mode)))))
              (apply original command args))
          (when (and (processp job) (process-live-p job) (ems-interactive-p target))
            (emacsvox--report-process-start
             "Asynchronous shell command started" 'core)))))))

(defun emacsvox--message-lane-ready-p (_)
  "Check startup readiness on the lane selected by `tts-notify-apply'."
  (let ((lane tts-speaker-process))
    (cond
     ((not (processp lane)) (not tts--initializing))
     ((emacsvox-aural-delivery-pending-p lane) nil)
     ((process-get lane 'omnivox-library-accepted-registration) t)
     (t (not (and (fboundp 'omnivox--process-supports-p)
                  (omnivox--process-supports-p lane "logical_voice_registration")))))))

(defvar emacsvox--message-leading-icon nil
  "Icon to include before the key cue of the next echo-area announcement.
Bind this for a single message.  If the message is filtered out, the
caller can still play the icon separately.")

(defun emacsvox--announce-message (text &optional echo-area)
  "Announce TEXT when its notification lane is ready.
For ECHO-AREA messages, play the key cue, speak all punctuation and use
the existing Emacs message log."
  (condition-case err
      (when (tts-notify-apply #'emacsvox--message-lane-ready-p nil)
        ;; Suppress a recursive copy while speaking.  Remember the message
        ;; afterward because `tts-notify' updates the cache before delivery.
        (let ((emacsvox-last-message text))
          (if echo-area
              (tts-with-punctuations 'all
                (emacsvox-aural-submit
                 text :module 'core :occasion 'notification :lane 'notification
                 :delivery-policy (if tts-stop-immediately 'urgent 'ordered)
                 :interruption-policy (if tts-stop-immediately 'lane 'none)
                 :compatibility-actions
                 (prog1
                     (mapcar #'emacsvox-aural-compatibility-icon
                             (delq nil (list emacsvox--message-leading-icon 'key)))
                   (setq emacsvox--message-leading-icon nil))))
            (tts-notify text)))
        (setq emacsvox-last-message (emacsvox-aural--replay-copy text)))
    (error
     (let ((emacsvox-speak-messages nil))
       (emacsvox-aural-diagnostic-log-event
        'message-feedback-error :condition (car err)
        :error-message (emacsvox-aural--feedback-error-text err))))))

(defun emacsvox--advice-momentary-string-display-around
    (original &rest arguments)
  "Call ORIGINAL quietly after speaking its string and exit character."
  (let ((string (nth 0 arguments))
        (exit-character (nth 2 arguments)))
    (ems-with-messages-silenced
      (emacsvox--announce-message
       (format "%s Press %s to exit" string
               (if exit-character
                   (format "%c" exit-character)
                 "space")))
      (apply original arguments))))

(defvar emacsvox--quiet-progress-text nil
  "Progress message or list of messages already covered by the current command.")

(defun emacsvox--quiet-progress-p (reporter)
  "Whether REPORTER already has feedback from its calling command."
  (and emacsvox--quiet-progress-text
       (consp reporter)
       (member (if (fboundp 'progress-reporter-text)
                   (progress-reporter-text reporter)
                 ;; Emacs 30 has the same slot but no accessor.
                 (aref (cdr reporter) 3))
               (ensure-list emacsvox--quiet-progress-text))))

(defun emacsvox--advice-progress-reporter-do-update-around
    (original &rest arguments)
  "Quietly run ORIGINAL with ARGUMENTS and cue a progress update."
  (let (result)
    (ems-with-messages-silenced
     (setq result (apply original arguments)))
    (when (and result (not (emacsvox--quiet-progress-p (car arguments))))
      (emacsvox-icon 'progress))
    result))

(defun emacsvox--advice-progress-reporter-done-after (&optional reporter &rest _)
  "Cue completion unless another command handles REPORTER."
  (unless (emacsvox--quiet-progress-p reporter)
    (emacsvox-icon 'time)))

(defun emacsvox--announce-new-message (text)
  "Present TEXT once, respecting visibility, filters and the prompt cache."
  (when-let* ((copy (emacsvox-aural--feedback-copy
                     text (not (emacsvox-aural--password-input-start))))
              (output (string-trim copy)))
    (unless (or (string-empty-p output)
                (string= output (string-trim (or emacsvox-last-message "")))
                (string-match-p ems--message-filter output))
      (emacsvox--announce-message output t))))

(defvar emacsvox--message-presenter nil
  "Temporary presenter for an operation's own echo-area result.
Called with the message arguments and result.  Return non-nil only when
the operation owns the announcement.")

(defun emacsvox--advice-map-y-or-n-p-around (original &rest arguments)
  "Read the questions from ORIGINAL with ARGUMENTS, skipping the old echo.
After the last question Emacs restores the previous message without
logging it.  This can repeat a previous build result before a new job."
  (let* ((old (current-message))
         (presenter emacsvox--message-presenter)
         (emacsvox--message-presenter
          (lambda (args text)
            (or (and old (null message-log-max)
                     (equal (car args) "%s") (equal (cadr args) old))
                (and presenter (funcall presenter args text))))))
    (apply original arguments)))

(defun emacsvox--message-around (original arguments)
  "Call ORIGINAL with ARGUMENTS and speak a new echo-area message."
  (let ((result (apply original arguments)))
    ;; Minibuffer messages have their own display hooks.  Their old overlays
    ;; can still contain text after Emacs has replaced or cleared them.
    (unless (and emacsvox--message-presenter
                 (funcall emacsvox--message-presenter arguments result))
      (when (and emacsvox-speak-messages (not inhibit-message))
        (emacsvox--announce-new-message (current-message))))
    result))

(defun emacsvox--mark-status-quote (copy word kind)
  "Restore KIND on occurrences of the nonempty WORD in status COPY.
Keep any stronger concealment from a password field description."
  (let ((mark 'emacsvox-aural--password-source)
        (pos 0) start)
    (while (setq start (string-search word copy pos))
      (setq pos (+ start (length word)))
      (while (setq start (text-property-any start pos mark nil copy))
        (let ((limit (next-single-property-change start mark copy pos)))
          (put-text-property start limit mark kind copy)
          (setq start limit))))))

(defun emacsvox--minibuffer-status (text)
  "Return TEXT for live inline feedback, retaining marks on quoted input.
A visible status has its own display even beside a folded prefix.
Some callers build it from the plain minibuffer contents.  Restore
marks on runs that occur in the status without modifying the prompt."
  (let ((beg (minibuffer-prompt-end)) (end (point-max)))
    (when (and (stringp text) (not (emacsvox-aural--concealed-input-p beg end)))
      (if (not (emacsvox-aural--masked-completion-p beg end))
          text
        (let* ((source (emacsvox-aural-source-substring beg end))
               (mask (emacsvox-aural--mask-passwords source))
               (prop 'emacsvox-aural--masked-password)
               (copy (copy-sequence text))
               (to 0) from)
          (while (setq from (text-property-not-all to (length mask) prop nil mask))
            (setq to (next-single-property-change from prop mask (length mask)))
            (emacsvox--mark-status-quote
             copy (substring-no-properties source from to) (get-text-property from prop mask)))
          copy)))))

(defvar emacsvox--minibuffer-completion-status nil
  "Input buffer and last inline status while a completion owns the feedback.")

(defun emacsvox--advice-minibuffer-message-around
    (original &rest arguments)
  "Call ORIGINAL and speak a new minibuffer message."
  (prog1 (apply original arguments)
    ;; Outside the minibuffer Emacs delegates to `message'.  Inside it the
    ;; transient overlay may already have been removed when Emacs returns.
    (let ((capture (eq (car emacsvox--minibuffer-completion-status) (current-buffer))))
      (when-let* (((or capture (and emacsvox-speak-messages (not inhibit-message))))
                  ((minibufferp (current-buffer) t))
                  (text (emacsvox--minibuffer-status
                         (if (cdr arguments)
                             (apply #'format-message
                                    (emacsvox--protect-message-format
                                     (car arguments) (cdr arguments))
                                    (cdr arguments))
                           (car arguments)))))
        (if capture
            (setcdr emacsvox--minibuffer-completion-status text)
          (emacsvox--announce-new-message text))))))

(defun emacsvox--advice-set-minibuffer-message-around
    (original &rest arguments)
  "Call ORIGINAL and speak a newly set minibuffer message."
  (let ((displayed (apply original arguments)))
    ;; A nil result leaves the key echo for Emacs to display in the echo
    ;; area.  Keyboard echoes bypass the ordinary Lisp `message' advice.
    (when (and (or displayed
                   (and emacsvox-frame-speech--prefix-echo
                        (eq (car arguments) emacsvox-frame-speech--prefix-echo)))
               emacsvox-speak-messages (not inhibit-message))
      (when-let* ((text (if (minibufferp (current-buffer) t)
                            (emacsvox--minibuffer-status (car arguments))
                          (car arguments))))
        (emacsvox--announce-new-message text)))
    displayed))

(defun emacsvox--logged-message-offset (text)
  "Find the last log entry and return the first surviving offset in TEXT.
Emacs can truncate the leading lines of TEXT or append a repetition count."
  (goto-char (point-max))
  (unless (bobp)
    (let ((missing (- (forward-line (- (1+ (cl-count ?\n text))))))
          (offset 0))
      (dotimes (_ missing)
        (setq offset (1+ (string-search "\n" text offset))))
      (let ((end (+ (point) (- (length text) offset))))
        (when (and (<= end (point-max))
                   (equal (substring text offset)
                          (buffer-substring-no-properties (point) end)))
          offset)))))

;; Only the voice and redaction mark belong on Emacs's plain log entry.
(defun emacsvox--restore-log-properties (text offset)
  "Restore marks and voices from TEXT at point, starting at surviving OFFSET."
  (let ((base (- (point) offset)))
    (with-silent-modifications
      (pcase-dolist (`(,start ,end ,props) (object-intervals text))
        (when (> end offset)
          (let* ((from (+ base (max offset start))) (to (+ base end))
                 (mask (if (equal (plist-get (plist-get props 'eww-form) :type) "password")
                           'concealed
                         (plist-get props 'emacsvox-aural--password-source)))
                 (mirror (plist-get props 'emacsvox--overlay-personality))
                 (voice (plist-get props 'personality)))
            (when mask
              (put-text-property from to 'emacsvox-aural--password-source mask))
            (when (and (consp mirror) (equal (car mirror) voice))
              (setq voice (cdr mirror)))
            (when voice (put-text-property from to 'personality voice))))))))

(defun emacsvox--protect-logged-message (text)
  "Restore explicit masks and voices that Emacs strips when logging TEXT.
Match only the new entry, allowing for a repetition count at the end.
Keep the characters and omit all form data from the markings.
Messages has its own visibility.  The cached announcement keeps the
original view of the echo area."
  (let ((limit (length text)))
    (when (or (emacsvox-aural--marked-string-p text)
              (text-property-not-all 0 limit 'personality nil text))
      (setq text (emacsvox-aural--mark-visible-secrets text))
      (with-current-buffer (messages-buffer)
        (save-restriction
          (widen)
          (save-excursion
            (when-let* ((offset (emacsvox--logged-message-offset text)))
              (emacsvox--restore-log-properties text offset))))))))

(defvar emacsvox--private-completion-source)

(defvar emacsvox--marked-cursor-report nil)

(defun emacsvox--protect-message-format (control args)
  "Mark conversions in CONTROL that print private data from ARGS.
Emacs copies properties on the directive to the rendered text.  Plain
%s preserves a string's own properties, but %S prints them as text and
both conversions discard protection on strings inside containers."
  (let ((start 0) (index 0) copy
        (private (or (eq (current-buffer) (bound-and-true-p emacsvox--private-completion-source))
                     (and (minibufferp (current-buffer) t)
                          (emacsvox-aural--masked-input-p)))))
    ;; The character, numeric codes and display name come from a
    ;; single marked letter.  Its position is independent of the text.
    (when (and emacsvox--marked-cursor-report (string-prefix-p "Char: " control))
      (setq copy (copy-sequence control))
      (put-text-property 6 (or (string-search " point=" control) (length control))
                         'emacsvox-aural--password-source 'hidden copy))
    (save-match-data
      (while (string-match "%\\(?:\\([0-9]+\\)\\$\\)?[-+ #0-9.]*\\(.\\)" control start)
        (setq start (match-end 0))
        (let ((conversion (aref control (match-beginning 2))))
          (unless (eq conversion ?%)
            (setq index (if (match-beginning 1)
                            (string-to-number (match-string 1 control))
                          (1+ index)))
            (let ((value (nth (1- index) args)))
              (when (or (and private (memq conversion '(?s ?S ?c)))
                        (and (or (eq conversion ?S)
                                 (and (eq conversion ?s) (not (stringp value))))
                             (save-match-data
                               (emacsvox-aural--private-printed-value-p
                                value (eq conversion ?s)))))
                (unless copy (setq copy (copy-sequence control)))
                (put-text-property
                 (match-beginning 0) start 'emacsvox-aural--password-source
                 (save-match-data
                   (if (and private (emacsvox-aural--concealed-input-p))
                       'concealed-text
                     (emacsvox-aural--printed-mask value (eq conversion ?s))))
                 copy)))))))
    (or copy control)))

(defvar emacsvox--replacement-status nil
  "While replacing, `pending' or the count and final message from Emacs.")

(defun emacsvox--advice-message-around (original &rest arguments)
  "Call ORIGINAL and speak a new message."
  ;; Dabbrev names the buffer it searched.  The new word has its own masks.
  (when (and (equal (car arguments) "Expansion found in `%s'")
             (stringp (cadr arguments)))
    (setq arguments (cons (car arguments)
                          (cons (emacsvox--protect-buffer-name (cadr arguments))
                                (cddr arguments)))))
  (when (and (cdr arguments) (stringp (car arguments)))
    (setq arguments (cons (emacsvox--protect-message-format
                           (car arguments) (cdr arguments))
                          (cdr arguments))))
  (let ((result (emacsvox--message-around original arguments)))
    ;; Keep the count after undo and skips even while prompts are silent.
    (when (and (eq emacsvox--replacement-status 'pending)
               (integerp (cadr arguments)) (stringp result)
               (member (car arguments)
                       '("Replaced %d occurrence%s" "Replaced %d occurrences%s")))
      (setq emacsvox--replacement-status (cons (cadr arguments) result)))
    (when (and message-log-max (stringp result))
      (emacsvox--protect-logged-message
       (or (and (minibufferp (current-buffer) t) (emacsvox--minibuffer-status result))
           result)))
    result))

(defun emacsvox--line-report-around (command original arguments)
  "Speak the report returned by ORIGINAL when COMMAND is requested interactively."
  (if (ems-interactive-p command)
      (let* ((emacsvox-speak-messages nil)
             (report (apply original arguments)))
        (setq emacsvox-last-message report)
        (emacsvox-aural-submit report :occasion 'navigation)
        report)
    (apply original arguments)))

(defun emacsvox--advice-what-line-around (original &rest arguments)
  "Speak the current line number, including the narrowed line number."
  (emacsvox--line-report-around 'what-line original arguments))

(defun emacsvox--advice-count-lines-page-around (original &rest arguments)
  "Speak the page line count and the counts before and after point."
  (emacsvox--line-report-around 'count-lines-page original arguments))

(defun emacsvox--advice-display-message-or-buffer-around
    (original &rest arguments)
  "Let `message' read a short notice and announce a buffer shown by ORIGINAL.
Pass ARGUMENTS through and return the original result."
  ;; Looking at the echo area again repeats a redacted notice or
  ;; replays an unrelated message when Emacs displayed a window.
  (let* ((result (apply original arguments))
         (name (cond
                ((and (window-live-p result) emacsvox-speak-messages
                      (not inhibit-message))
                 (emacsvox-aural--spoken-buffer-name (window-buffer result)))
                ((bufferp result)
                 (or (nth 1 arguments) (emacsvox-aural--spoken-buffer-name result))))))
    (when name
      (emacsvox--announce-message (format "Displayed message in buffer  %s" name)))
    result))

(defvar emacsvox--last-docs nil
  "Last docs considered in `emacsvox-speak-eldoc'.")

(defvar emacsvox--eldoc-presenter nil
  "Function to reserve an explicit ElDoc reading for the current command.")

(defun emacsvox-speak-eldoc (docs interactive)
  "Speak eldoc.  Intended for `eldoc-display-functions'."
  (unless (and interactive emacsvox--eldoc-presenter
               (funcall emacsvox--eldoc-presenter docs))
    (with-current-buffer (get-buffer-create " *emacsvox-eldoc*")
      (erase-buffer)
      (insert (mapconcat #'car docs "\n"))
      (unless (equal docs emacsvox--last-docs)
        (emacsvox-icon 'doc))
      (when interactive (tts-notify (buffer-string)))))
  (setq emacsvox--last-docs docs))

(declare-function emacsvox-speak--present-physical-line "emacsvox-speak")

(defun emacsvox--present-diagnostic-line (module diagnostic new-doc)
  "Read MODULE's DIAGNOSTIC then the line, keeping the cue for NEW-DOC."
  (let ((cue (list (emacsvox-aural-compatibility-icon 'large-movement))))
    ;; Keep the diagnostic even when the destination uses only a line tone.
    (when diagnostic
      (when new-doc
        (push (emacsvox-aural-compatibility-icon 'doc) cue))
      (setq emacsvox-last-message (emacsvox-aural--replay-copy diagnostic))
      (tts-with-punctuations 'all
        (emacsvox-aural-submit
         diagnostic :module module :occasion 'navigation
         :compatibility-actions cue))
      (setq cue nil))
    (emacsvox-aural-call-with-submission
     #'emacsvox-speak--present-physical-line
     :arguments (list nil cue) :module module :occasion 'navigation
     :facts '(:events (focus-entered))
     :delivery-policy (when diagnostic 'ordered)
     :interruption-policy (when diagnostic 'none))))

(defun emacsvox--navigate-diagnostic (module original args property &optional origin)
  "Visit MODULE's diagnostic with ORIGINAL and ARGS.
PROPERTY identifies the overlay at the destination.  Keep its echoed
message or explicit ElDoc reading from ORIGIN with the line."
  (let* ((outer emacsvox--message-presenter)
         (prior emacsvox--eldoc-presenter)
         diagnostic new-doc
         (doc-presenter
          (if (not origin) prior
            (lambda (docs)
              (or (and prior (funcall prior docs))
                  (when (cl-some (lambda (doc) (eq (plist-get (cdr doc) :origin) origin))
                                 docs)
                    ;; Explicit ElDoc readings also work with messages off.
                    (setq diagnostic (mapconcat #'car docs "\n")
                          new-doc (not (equal docs emacsvox--last-docs)))
                    t)))))
         (presenter
          (lambda (arguments result)
            (or (and outer (funcall outer arguments result))
                (when (and property (equal (car arguments) "%s")
                           (get-char-property (point) property)
                           (stringp result))
                  (when (and emacsvox-speak-messages (not inhibit-message)
                             (not (and (bound-and-true-p ems--message-filter)
                                       (string-match-p ems--message-filter result))))
                    (let ((text (emacsvox-aural--feedback-copy result t)))
                      (unless (string-blank-p text) (setq diagnostic text))))
                  t)))))
    (prog1 (let ((emacsvox--message-presenter presenter)
                 (emacsvox--eldoc-presenter doc-presenter))
             (apply original args))
      (emacsvox--present-diagnostic-line module diagnostic new-doc))))

(defun emacsvox--eldoc-echo-around (original docs interactive)
  "Display DOCS with ORIGINAL, leaving an explicit reading uninterrupted.
When INTERACTIVE, ElDoc runs the speech and display hooks with the
same list.  Keep a different echo, such as one naming the symbol."
  (if (not (and interactive docs (eq docs emacsvox--last-docs)))
      (funcall original docs interactive)
    (let* ((outer emacsvox--message-presenter)
           (emacsvox--message-presenter
            (lambda (args result)
              (or (and (equal (car args) "%s") (stringp result)
                       ;; A shortened echo must not replace the full reading.
                       (string-prefix-p result (mapconcat #'car docs "\n")))
                  (and outer (funcall outer args result))))))
      (funcall original docs interactive))))

(defvar ange-ftp-last-percent)

(defun emacsvox--advice-ange-ftp-process-handle-hash-around
    (original &rest arguments)
  "Call ORIGINAL quietly, speak FTP progress, and preserve its result."
  (let (result)
    (ems-with-messages-silenced
      (setq result (apply original arguments))
      (emacsvox-icon 'progress)
      (tts-speak (format " %s percent" ange-ftp-last-percent)))
    result))

(defvar ems--last-error-msg nil
  "Cache last error message.")

(defvar ems--lazy-error-time (current-time)
  "Time error was spoken")

(declare-function emacsvox--mark-printed-value "emacsvox-advice-editing"
                  (start end value &optional sensitive))

(defun emacsvox--marked-command-error (data)
  "Keep marked string arguments in the displayed error for DATA.
The error printer can drop a filename's properties or quote the
argument.  Restore verified spans, and redact the whole report
from records if the printer changed the marked text."
  (let ((text (error-message-string data)))
    (require 'emacsvox-advice-editing)
    (with-temp-buffer
      (insert text)
      (dolist (value (cdr data))
        (when (emacsvox-aural--private-printed-value-p value)
          (emacsvox--mark-printed-value (point-min) (point-max) value)))
      (buffer-string))))

(defun emacsvox--format-command-error (data)
  "Read the visible details of DATA using the string’s own marks."
  (let ((detail (cadr data)))
    (cond
     ;; Printing a styled search pattern as Lisp exposes property names and values.
     ((and (eq (car data) 'search-failed) (stringp detail) (null (cddr data)))
      (concat (error-message-string '(search-failed)) ": "
              (emacsvox--quoted-choice (emacsvox-aural--replay-copy detail t))))
     ;; A quit can include a progress report.  Avoid reading quotation
     ;; marks around the report as part of the error.
     ((and (stringp detail) (null (cddr data))
           (memq 'quit (get (car data) 'error-conditions)))
      (concat (error-message-string (list (car data))) ", "
              (emacsvox-aural--replay-copy detail t)))
     ((and (memq (car data) '(user-error error)) (stringp detail) (null (cddr data)))
      (emacsvox-aural--replay-copy detail t))
     ((and (cl-some #'emacsvox-aural--marked-string-p (cdr data))
           (not (emacsvox-aural--private-printed-value-p data nil t)))
      (emacsvox--marked-command-error data))
     (t (emacsvox-aural--format-error-text data)))))

(defun emacsvox--error-keeps-input-mark-p (text)
  "Check that TEXT quotes the marked span at point once, fully marked.
A mark on another word can survive when the input loses its mark.
Limit the search in the source buffer to the length of the report."
  (when (emacsvox-aural--marked-string-p text)
    (let ((start (point)) (end (point)) (limit (length text)))
      (while (and (<= (- end start) limit) (emacsvox-aural--marked-at-p (1- start)))
        (cl-decf start))
      (while (and (<= (- end start) limit) (emacsvox-aural--marked-at-p end))
        (cl-incf end))
      (when (< 0 (- end start) (1+ limit))
        (let* ((word (buffer-substring-no-properties start end))
               (pos (string-search word text))
               (key (downcase word)) (folded (downcase text)))
          (and pos (equal pos (string-search key folded))
               (not (string-search key folded (1+ pos)))
               (not (text-property-any
                     pos (+ pos (length word)) 'emacsvox-aural--masked-password nil
                     (emacsvox-aural--mask-passwords text)))))))))

(defun emacsvox--command-error-text (data)
  "Keep visible command error DATA readable and mark it for redaction."
  (if (and (cdr data) (emacsvox-aural--concealed-input-p))
      "Command failed in hidden input"
    (let ((text (emacsvox--format-command-error data)))
      (cond
       ((string-empty-p text) "Command failed")
       ;; An error can quote marked input after stripping its
       ;; properties.  Redact the report if the span is uncertain.
       ((and (cdr data) (emacsvox-aural--masked-input-p)
             (not (emacsvox--error-keeps-input-mark-p text)))
        (propertize text 'emacsvox-aural--password-source 'hidden))
       (t text)))))

(defvar-local emacsvox--navigation-boundary-messages nil
  "Additional motions with their own boundary messages in this buffer.
Each entry is (COMMAND BEGINNING END).  Only beginning-of-buffer and
end-of-buffer errors from COMMAND use these messages.")

(defvar-local emacsvox--last-navigation-boundary nil
  "Last buffer edge, motion, prefix, window, input count and time.")

(defun emacsvox--repeat-navigation-boundary-p (edge)
  "Remember EDGE and return non-nil for a rapid repeat of the same motion.
Point can change as a streaming buffer grows under a held key.  Compare
consecutive input commands instead of buffer positions."
  (let ((previous emacsvox--last-navigation-boundary)
        (key (list edge this-command current-prefix-arg (selected-window)))
        (now (float-time)))
    (setq emacsvox--last-navigation-boundary (list key num-input-keys now))
    (and (not current-prefix-arg)
         (equal (car previous) key)
         (= (1+ (cadr previous)) num-input-keys)
         (<= 0 (- now (caddr previous)) 0.5))))

(defun emacsvox--present-command-error (data)
  "Display and present command error DATA as one bounded transaction."
  (let* ((condition (car-safe data))
         (quit-p (memq 'quit (get condition 'error-conditions)))
         (labels (alist-get this-command emacsvox--navigation-boundary-messages))
         (edge (and (memq condition '(end-of-buffer beginning-of-buffer))
                    (or labels
                        (memq this-command
                              '(right-char left-char forward-char backward-char
                                next-line previous-line next-logical-line previous-logical-line
                                scroll-up-command scroll-down-command)))
                    condition))
         (text (if (and labels edge)
                   (if (eq edge 'end-of-buffer) (cadr labels) (car labels))
                 (emacsvox--command-error-text data)))
         (content (propertize text 'face 'error))
         (facts
          (unless quit-p
            '(:events (operation-failed)))))
    (setq emacsvox-last-message (emacsvox-aural--replay-copy text))
    (let ((emacsvox-speak-messages nil))
      (message "%s" content))
    (unless (and edge (emacsvox--repeat-navigation-boundary-p edge))
      (condition-case nil
          (emacsvox-aural-submit
           content
           :facts facts
           :module (or (and edge (bound-and-true-p emacsvox-aural-module)) 'core)
           :occasion (if edge 'navigation 'notification)
           :lane (if edge 'main 'notification)
           :delivery-policy (if (or edge quit-p) 'replaceable 'urgent)
           :replacement-key (cond (quit-p 'command-quit) (edge 'speaker))
           :compatibility-actions
           (list (emacsvox-aural-compatibility-icon 'warn-user)))
        (error
         ;; Error reporting must remain usable if native presentation fails.
         (ignore-errors
           (if edge (tts-speak content) (tts-notify content 'dont-log))))))))

(defun emacsvox-error-handler (data _ _)
  "Display and present command error DATA."
  (emacsvox--present-command-error data))

(defconst ems--error-limit 1.0
  "Seconds used to rate-limit error messages.")

(defun emacsvox-fancy-error-handler (data _ caller)
  "Custom error handler."
  (let* ((m (emacsvox--command-error-text data))
         (saved (emacsvox-aural--replay-copy m))
         (fn (if caller (symbol-name caller) "")))
    (when                               ; speak conditionally
        (and
         (not (string= ems--last-error-msg saved)) ; dont repeat
         (< ems--error-limit               ; rate limit
            (float-time (time-subtract (current-time) ems--lazy-msg-time))))
      (setq ems--last-error-msg saved
            ems--lazy-error-time (current-time))
      (emacsvox-icon 'warn-user)
      (message "%s%s"
               (propertize
                (if (string-match "^ad-Advice" fn) (substring fn 10) fn)
                'personality 'voice-bolden)
               m))))

(defun emacsvox--silence-messages-around (original &rest arguments)
  "Call ORIGINAL with ARGUMENTS while silencing messages."
  (ems-with-messages-silenced
    (apply original arguments)))

(provide 'emacsvox-advice-messages)

;;; emacsvox-advice-messages.el ends here

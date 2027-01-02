;;; emacsvox-speak-status.el --- Buffer and system status speech -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Spoken Output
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

;; Buffer and system status speech.
;; The core speech facade retains activation in its established order.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'seq)
(require 'tts-speak)
(require 'emacsvox-speak-time)
(require 'emacsvox-speak-windows)

(defvar emacsvox-comint-autospeak)
(defvar emacsvox-last-message)
(defvar emacsvox--message-leading-icon)
(defvar emacsvox--message-presenter)
(defvar emacsvox-speak-messages)
(declare-function emacsvox-icon "emacsvox-sounds" (icon))
(declare-function which-function "which-func" ())

(defvar emacsvox-wpctl (executable-find "wpctl")
  "Location of wpctl.
Normally defined by `emacsvox-preamble'; this fallback also lets the
speech library load independently during native compilation.")
;;; Helper: Wifi ESSId:

(defsubst ems--get-essid ()
  "Return active Wifi ESSId"
  (string-trim (shell-command-to-string "iwgetid --raw")))

;;; Helper: Speak Frame Title

(defun emacsvox-speak--styled-text (text)
  "Keep each run of speech properties in styled title TEXT.
Within :propertize, Emacs applies the first character's properties to
the whole string.  Give it separate strings, keeping each %-escape intact."
  (if (not (and (next-property-change 0 text)
                (or (emacsvox-aural--marked-string-p text)
                    (text-property-not-all 0 (length text) 'personality nil text))))
      text
    (let ((start 0) (size (length text)) parts)
      (save-match-data
        (while (< start size)
          (let* ((end (next-property-change start text size))
                 (escape (cl-position ?% text :start start :end end)))
            (when escape
              (setq end (if (and (= escape start)
                                 (string-match (rx "%" (* (any "0-9")) anychar) text start))
                            (match-end 0)
                          (if (= escape start) size escape))))
            (let ((part (substring text start end)))
              ;; A mark inside a format code covers the expanded field.
              (when (next-property-change 0 part)
                (dolist (prop '(secret emacsvox-aural--password-source
                                emacsvox--overlay-secret personality))
                  (when-let* ((pos (text-property-not-all 0 (length part) prop nil part)))
                    (put-text-property 0 (length part) prop (get-text-property pos prop part)
                                       part))))
              (push part parts))
            (setq start end))))
      (nreverse parts))))

(defun emacsvox-speak--title-format (form &optional styled parents)
  "Preserve marks in styled strings of FORM without evaluating Lisp.
STYLED means that a surrounding field supplies properties.  PARENTS
tracks nested forms so a circular reference cannot recurse forever."
  (cond
   ((stringp form) (if styled (emacsvox-speak--styled-text form) form))
   ((or (not (consp form)) (eq (car form) :eval) (memq form parents)
        (not (proper-list-p form))) form)
   ((eq (car form) :propertize)
    (cons :propertize
          (cons (emacsvox-speak--title-format (cadr form) t (cons form parents))
                (cddr form))))
   (t
    (let ((path (cons form parents)))
      (mapcar (lambda (item) (emacsvox-speak--title-format item styled path)) form)))))

(defun emacsvox-speak--format-frame-title (&optional window)
  "Format the current buffer's title for WINDOW without losing its properties."
  ;; Emacs 30 needs a face to distinguish adjacent %b fields in plain
  ;; formats.  Supplying one for :propertize drops masks and voices.
  (let ((plain (or (stringp frame-title-format)
                   (and (proper-list-p frame-title-format)
                        (seq-every-p #'stringp frame-title-format)))))
    (format-mode-line (emacsvox-speak--title-format frame-title-format)
                      (and plain 'default) window (current-buffer))))

(defun emacsvox-speak--frame-title (frame)
  "Return FRAME's visible title with redaction marks intact."
  (let* ((window (frame-selected-window frame))
         (buffer (window-buffer window))
         (automatic (and (display-graphic-p frame)
                         (not (frame-parameter frame 'explicit-name))))
         ;; Before redisplay the frame name can still refer to a closed
         ;; buffer.  After redisplay it lacks the title's text properties.
         (title (if automatic
                    (with-current-buffer buffer
                      (emacsvox-speak--format-frame-title window))
                  (frame-parameter frame 'name))))
    (with-current-buffer (or (and (not automatic) (get-buffer title)) buffer)
      ;; A frame title can itself mark the name.  Protect its other
      ;; copies in the mode line and the source label before submission.
      (when automatic (emacsvox-speak--remember-frame-title title))
      (emacsvox-aural--feedback-copy (emacsvox-speak--format-status title t) t))))

(defsubst emacsvox-speak-frame-title ()
  "Speak Frame Title"
  (tts-speak (emacsvox-speak--frame-title (selected-frame))))

;;;  compute percentage into the buffer:

(defsubst emacsvox-get-current-percentage-into-buffer ()
  "Return the rounded percentage of accessible text before point."
  (let ((total (- (point-max) (point-min))))
    (/ (+ (* 100 (- (point) (point-min))) (/ total 2)) (max total 1))))

(defun emacsvox-speak--position-percentage ()
  "Report the percentage without rounding an interior point to an endpoint."
  (let ((percent (emacsvox-get-current-percentage-into-buffer)))
    (cond ((and (zerop percent) (not (bobp))) "less than 1%")
          ((and (= 100 percent) (not (eobp))) "over 99%")
          (t (format "%d%%" percent)))))

(defun emacsvox-speak--percentage-description (percent)
  "Format PERCENT for a spoken position notification."
  (propertize
   (cond ((= 0 percent) " top ")
         ((= 100 percent) " bottom ")
         (t (format " %d%% " percent)))
   'personality 'voice-monotone-extra))

(defun emacsvox-get-current-percentage-verbosely ()
  "Describe point within the accessible part of the buffer."
  (cond ((bobp) (emacsvox-speak--percentage-description 0))
        ((eobp) (emacsvox-speak--percentage-description 100))
        (t (propertize (format " %s " (emacsvox-speak--position-percentage))
                       'personality 'voice-monotone-extra))))

;;;  mail check

(defcustom emacsvox-mail-spool-file
  (expand-file-name
   (user-login-name)
   (if (boundp 'rmail-spool-directory)
       rmail-spool-directory
     "/usr/spool/mail/"))
  "Mail spool file examined  to alert you about newly
arrived mail."
  :type '(choice
          (const :tag "None" nil)
          (file :tag "Mail drop location"))
  :group 'emacsvox)

(defsubst emacsvox-get-file-size (filename)
  "Return file size for file FILENAME."
  (or (nth 7 (file-attributes filename)) 0))

(defvar emacsvox-mail-last-alerted-time (list 0 0)
  "Least  significant 16 digits of the time when mail alert was last issued. ")

(defun emacsvox-mail-get-last-mail-arrival-time (f)
  "Return time when mail  last arrived."
  (if (file-exists-p f)
      (nth 5 (file-attributes f))
    0))

(defcustom emacsvox-mail-alert-interval 300
  "Interval in seconds between mail alerts for the same pending
  message."
  :type 'integer
  :group 'emacsvox)

(defun emacsvox-mail-alert-user-p (f)
  "Predicate to check if we need to play an alert for the specified spool."
  (let* ((mod-time (emacsvox-mail-get-last-mail-arrival-time f))
         (size (emacsvox-get-file-size f))
         (result
          (and (> size 0)
               (or
                (null emacsvox-mail-last-alerted-time)
                (time-less-p emacsvox-mail-last-alerted-time mod-time)
                (time-less-p            ;unattended mail
                 (time-add emacsvox-mail-last-alerted-time
                           (list 0 emacsvox-mail-alert-interval))
                 (current-time))))))
    (when result
      (setq emacsvox-mail-last-alerted-time (current-time)))
    result))

(defun emacsvox-mail-alert-user ()
  "Alerts user about the arrival of new mail."

  (when (and emacsvox-mail-spool-file
             (emacsvox-mail-alert-user-p emacsvox-mail-spool-file))
    (emacsvox-icon 'new-mail)))

(defvar-local emacsvox-mail-alert t
  " If t, emacsvox will alert you about newly arrived mail
with an auditory icon when
displaying the mode line.
You can use command
`emacsvox-toggle-mail-alert' bound to
\\[emacsvox-toggle-mail-alert] to set this option. ")

(ems-generate-switcher 'emacsvox-toggle-mail-alert
                       'emacsvox-mail-alert
                       "Toggle state of  Emacsvox  mail alert.
Interactive PREFIX arg means toggle  the global default value, and then set the
current local  value to the result.
Turning on this option results in Emacsvox producing an auditory icon
indicating the arrival  of new mail when displaying the mode line.")

;;;  Mode line info collectors

(defsubst emacsvox-get-voicefied-recursion-info (level)
  "Return voicefied version of this recursive-depth level."
  (cond
   ((zerop level) nil)
   (t
    (propertize
     (format " Recursive Edit %d " level) 'personality 'voice-smoothen))))

(defsubst emacsvox-get-voicefied-frame-info (frame)
  "Return voicefied version of this frame name."
  (when (cdr (frame-list))
    (let ((title (emacsvox-speak--frame-title frame)))
      (unless (or (string-empty-p title)
                  (and (not (frame-parameter frame 'explicit-name))
                       (equal title (emacsvox-aural--spoken-buffer-name
                                     (window-buffer (frame-selected-window frame))))))
        (let ((text (concat " " title " ")) (start 0))
          (while (< start (length text))
            (let ((end (next-property-change start text (length text))))
              (unless (or (get-text-property start 'personality text)
                          (emacsvox-aural--string-style
                           text start (emacsvox-aural--string-face-snapshot text start)))
                (put-text-property start end 'personality 'voice-lighten-extra text))
              (setq start end)))
          text)))))

;;;   Speak mode line information

;; compute current line number
(defsubst emacsvox-get-current-line-number ()
  (line-number-at-pos nil t))

(defun emacsvox-speak--hidden-function-source-p (name)
  "Restore source marks to NAME and report any visually hidden parts.
Providers such as Python can include an enclosing class even when the
buffer is narrowed to a method.  Check those qualifiers from inside out."
  (save-restriction
    (widen)
    (let* ((case-fold-search nil)
           (bounds (ignore-errors (bounds-of-thing-at-point 'defun)))
           (limit (cdr bounds))
           (offset (1+ (length name)))
           (parts (if (derived-mode-p 'python-base-mode 'python-mode)
                      (reverse (split-string name "\\." t))
                    (list name))))
      (when bounds (goto-char (car bounds)))
      (cl-some
       (lambda (part)
         (let* ((symbol (regexp-opt (list part) 'symbols))
                (found (or (and limit (or (re-search-forward symbol limit t)
                                          (search-forward part limit t)))
                           (re-search-backward symbol nil t)
                           (and (not bounds) (re-search-forward symbol nil t)))))
           (setq limit nil offset (- offset (length part) 1))
           (when found
             (goto-char (match-beginning 0))
             (let ((source (emacsvox-aural--feedback-copy
                            (emacsvox-aural-source-substring (point) (match-end 0)) t)))
               (if (not (equal part source)) t
                 (dolist (property '(emacsvox-aural--password-source personality))
                   (pcase-dolist (`(,from ,to ,props) (object-intervals source))
                     (when-let* ((value (plist-get props property)))
                       (put-text-property (+ offset from) (+ offset to) property value name))))
                 nil)))))
       parts))))

(defun emacsvox-speak--function-name ()
  "Return the current function name, `hidden' for a concealed name, or nil.
Some `which-function' providers return plain text even when the source
name is covered by an overlay.  Check the definition before quoting it."
  (require 'which-func)
  (save-excursion
    (save-match-data
      (when-let* ((name (which-function))
                  ((stringp name)) ((not (string-empty-p name)))
                  (name (copy-sequence name)))
        (if (or (not (equal name (emacsvox-aural--feedback-copy name t)))
                (emacsvox-speak--hidden-function-source-p name))
            'hidden
          name)))))

(defun emacsvox-speak--echo-result (module text facts occasion &optional icon)
  "Report TEXT for MODULE with FACTS and OCCASION.
Keep ICON on the main speaker.  When it also handles notifications,
queue the icon after the stop or play it alone if the message is filtered."
  (let ((emacsvox--message-leading-icon
         (and icon (not tts-quiet) (eq tts-speaker-process (tts-notify-process))
              icon)))
    (cl-flet ((play-cue ()
                (emacsvox-aural-call-with-submission
                 #'emacsvox-icon :arguments (list icon)
                 :module module :occasion occasion :facts facts)))
      (when (and icon (not emacsvox--message-leading-icon)) (play-cue))
      (prog1
          (emacsvox-aural-call-with-submission
           #'message :arguments (list "%s" text)
           :module module :occasion occasion :facts facts :lane 'notification
           :delivery-policy (if tts-stop-immediately 'urgent 'ordered)
           :interruption-policy (if tts-stop-immediately 'lane 'none))
        (when emacsvox--message-leading-icon (play-cue))))))

(defun emacsvox-speak--status-report (text requested &optional notify)
  "Display TEXT and speak each REQUESTED inspection once.
With NOTIFY, keep the notification speaker and its usual key cue.
Automatic notices still follow the message preference and duplicate filter."
  (if (not requested) (message "%s" text)
    (let ((key (and notify emacsvox-speak-messages (not inhibit-message)))
          (emacsvox-speak-messages nil))
      (message "%s" text)
      (setq emacsvox-last-message (emacsvox-aural--feedback-copy text))
      (tts-with-punctuations 'all
        (emacsvox-aural-submit
         text :module (or emacsvox-aural-module 'core) :occasion 'inspection
         :lane (when notify 'notification)
         :compatibility-actions (when key (list (emacsvox-aural-compatibility-icon 'key)))
         :delivery-policy 'replaceable :replacement-key 'speaker
         :interruption-policy (or emacsvox-aural-submission-interruption-policy 'lane))))
    text))

(defun emacsvox-speak-which-function ()
  "Speak the current function name without enabling Which Function mode."
  (interactive)
  (emacsvox-speak--status-report
   (pcase (emacsvox-speak--function-name)
     ('hidden "Hidden function name")
     ('nil "Not inside a function.")
     (name name))
   (called-interactively-p 'interactive)))

(defun emacsvox-speak-buffer-info ()
  "Speak buffer information."
  (let ((lines (count-lines (point-min) (point-max)))
        (characters (- (point-max) (point-min))))
    (emacsvox-speak--status-report
     (format "Buffer has %d line%s and %d character%s%s"
             lines (if (= lines 1) "" "s")
             characters (if (= characters 1) "" "s")
             (if (buffer-narrowed-p) " with narrowing in effect" ""))
     t)))

(defsubst ems--comint-autospeak nil
  "Predicate to test if comint autospeak applies."
  (and (bound-and-true-p emacsvox-comint-autospeak)
       (or (derived-mode-p 'comint-mode) (eq 'vterm-mode major-mode))))

(defun emacsvox-speak--format-status (form &optional literal)
  "Keep the title's masks on each buffer name in status FORM.
With LITERAL, FORM is already text.  A status can contain the whole
name, or just the title or author as a separate field."
  (let* ((protected (not (equal (buffer-name) (emacsvox-aural--feedback-buffer-name))))
         (name (and protected (car emacsvox-aural--protected-source-name)))
         ;; Giving Emacs 30 a face keeps even adjacent %b expansions in
         ;; distinct intervals.  Preserve all explicit voices and faces.
         (text (if literal form
                 (format-mode-line (emacsvox-speak--title-format form) (and name 'default)))))
    (when (and name (equal name (buffer-name)))
      (let ((property 'emacsvox-aural--password-source)
            (copies (cl-loop for (from to) in (object-intervals text)
                             when (and (= (- to from) (length name))
                                       (equal name (substring text from to)))
                             collect from))
            (case-fold-search nil) (end 0) start)
        (when literal (setq text (copy-sequence text)))
        (save-match-data
          (while (setq start (text-property-not-all end (length name) property nil name))
            (setq end (next-single-property-change start property name (length name)))
            (let ((pattern
                   (rx (or bos (not (any alnum "_")))
                       (or (group (literal name))
                           (group (literal (substring name start end))))
                       (or eos (not (any alnum "_")))))
                  (kind (get-text-property start property name))
                  (pos 0))
              (dolist (from copies)
                (put-text-property (+ from start) (+ from end) property kind text))
              (while (string-match pattern text pos)
                (let ((at (if (match-beginning 1) (+ (match-beginning 1) start)
                            (match-beginning 2))))
                  (put-text-property at (+ at (- end start)) property kind text))
                (setq pos (or (match-end 1) (match-end 2)))))))))
    text))

(defun emacsvox-speak--status-field (form &optional literal)
  "Lowercase visible FORM, keeping voices and redaction marks.
With LITERAL, FORM is already text.  Emacs can drop properties when
changing the case of a multibyte string, or change its length."
  (let* ((text (emacsvox-aural--feedback-copy (emacsvox-speak--format-status form literal) t))
         (runs (object-intervals text)))
    (if (not runs) (downcase text)
      (mapconcat
       (pcase-lambda (`(,start ,end ,props))
         (let ((part (downcase (substring-no-properties text start end))))
           (when props (set-text-properties 0 (length part) props part))
           part))
       runs))))

(defun emacsvox-speak--join-status-fields (&rest fields)
  "Separate populated FIELDS even when they share a voice."
  (string-join (seq-remove #'string-empty-p (delq nil fields)) " "))

(defvar emacsvox-speak--destination-started nil
  "Non-nil once a destination announcement has stopped previous speech.")

(defvar emacsvox-speak--prepared-destination nil
  "Destination text prepared before the first sound is recorded.")

(defvar emacsvox-speak--window-context nil
  "Position to include in the status spoken by a window command.")

(defun emacsvox-speak--with-window-position (text)
  "Prefix TEXT with the selected window's position during window navigation."
  (if emacsvox-speak--window-context
      (emacsvox-speak--join-status-fields emacsvox-speak--window-context text)
    text))

(defconst emacsvox-speak--header-separator "[[:space:]|:–—]"
  "Boundary between the buffer name and other header fields.")

(defun emacsvox-speak--header-name-pattern (name &optional protected-name)
  "Match NAME as a whole field, capturing its text in group one.
For a marked phrase in PROTECTED-NAME also accept filename separators
and extensions, or the outer stars and number of a special buffer."
  (let* ((separator
          (concat emacsvox-speak--header-separator
                  ;; Denote uses these to separate the date, title,
                  ;; keywords and signature. Leave public headers alone.
                  (when protected-name "\\|[-_]\\|==\\|@@")))
         (suffix (rx "*" (? "<" (+ digit) ">") string-end))
         (special (and protected-name (string-prefix-p "*" protected-name)
                       (string-match-p suffix protected-name))))
    (concat "\\(?:\\`\\|" separator (when special "\\|\\`[*]")
            "\\)\\(" (regexp-quote name) "\\)\\(?:\\'\\|" separator
            (when protected-name "\\|[.]")
            (when special (concat "\\|" suffix)) "\\)")))

(defun emacsvox-speak--protected-title-fields (name header masked)
  "Separate protected fields of NAME from accompanying HEADER text.
MASKED is the position-preserving password copy of HEADER.  Return
the marked name and remaining detail, or nil without a whole field."
  (let ((property 'emacsvox-aural--masked-password)
        (trim (concat emacsvox-speak--header-separator "+"))
        (length (length header)) (pos 0) (kept 0) start parts)
    (while (setq start (text-property-not-all pos length property nil masked))
      (setq pos (next-single-property-change start property masked length))
      (when-let* ((marked (emacsvox-speak--name-with-header-field
                           name (substring header start pos))))
        (setq name marked)
        (push (string-trim (substring header kept start) trim trim) parts)
        (setq kept pos)))
    (when parts
      (push (string-trim-left (substring header kept) trim) parts)
      (cons name (apply #'emacsvox-speak--join-status-fields (nreverse parts))))))

(defun emacsvox-speak--protect-header-names (header)
  "Keep explicit masks on every complete copy of the buffer name in HEADER."
  (let ((masked (emacsvox-aural--mask-passwords header)))
    (when (text-property-not-all 0 (length masked) 'emacsvox-aural--masked-password
                                 nil masked)
      (let* ((name (buffer-name))
             (pattern (emacsvox-speak--header-name-pattern name))
             (case-fold-search nil) (pos 0) starts field-mask)
        (save-match-data
          (while (string-match pattern header pos)
            (push (match-beginning 1) starts)
            (setq pos (match-end 1))))
        (when-let* ((fields (and starts (emacsvox-speak--protected-title-fields
                                         name header masked))))
          (setq field-mask (emacsvox-aural--mask-passwords (car fields))))
        (when (or field-mask (cdr starts))
          ;; Masks preserve character positions.  Merge their coverage before
          ;; replacing them with words, even when different parts are marked.
          (setq header (copy-sequence header))
          (dotimes (offset (length name))
            (when-let* ((kind
                         (or (and field-mask
                                  (get-text-property
                                   offset 'emacsvox-aural--masked-password field-mask))
                             (seq-some
                              (lambda (start)
                                (get-text-property (+ start offset)
                                                   'emacsvox-aural--masked-password masked))
                              starts))))
              (dolist (start starts)
                (let ((at (+ start offset)))
                  (put-text-property at (1+ at) 'emacsvox-aural--password-source
                                     kind header)))))))))
  header)

(defun emacsvox-speak--formatted-header ()
  "Keep a literal header's text properties even without redisplay."
  (emacsvox-speak--protect-header-names
   (if (and (stringp header-line-format) (not (string-search "%" header-line-format)))
       header-line-format
     (format-mode-line (emacsvox-speak--title-format header-line-format)
                       nil nil (current-buffer)))))

(defun emacsvox-speak--destination-text ()
  "Return the protected buffer name and distinct header detail for a move.
The caller supplies the event and its cue, and owns interruption."
  (if header-line-format
      (emacsvox-speak--destination-header (emacsvox-speak--formatted-header))
    (propertize (emacsvox-aural--spoken-buffer-name nil 'voice-lighten-medium)
                emacsvox-aural-object-property 'destination-buffer)))

(defun emacsvox-speak--destination (icon &optional all)
  "Stop previous speech, play ICON and read the selected buffer's status.
With ALL also interrupt notifications.  A stop after ICON can discard
the sound before the server starts it.  A nil ICON reviews unchanged status."
  (tts-stop all)
  (let ((emacsvox-speak--destination-started t)
        (tts-stop-immediately nil)
        (emacsvox-aural-submission-module
         (or emacsvox-aural-submission-module emacsvox-aural-module 'core))
        (emacsvox-aural-submission-occasion
         (or emacsvox-aural-submission-occasion
             (cond ((null icon) 'inspection)
                   ((memq icon '(select-object tick-tick)) 'navigation)
                   (t 'state-change)))))
    (with-current-buffer (window-buffer)
      (let ((emacsvox-speak--prepared-destination
             (when header-line-format
               (emacsvox-speak--destination-text))))
        (when icon (emacsvox-icon icon))
        (emacsvox-speak-mode-line)))))

(defun emacsvox-speak--file-visit (module visit misses destination)
  "Report an interactive file search for MODULE and return the result of VISIT.
MISSES lists the messages returned by a failed search.  Otherwise call
DESTINATION with the result to find the window to announce, if any."
  (let* ((outer (bound-and-true-p emacsvox--message-presenter))
         (result
          (let ((emacsvox--message-presenter
                 (lambda (args value)
                   (or (member value misses)
                       (and outer (funcall outer args value))))))
            (funcall visit))))
    (if (member result misses)
        (emacsvox-aural-submit
         result :module module :occasion 'state-change
         :facts '(:events (operation-failed)) :interruption-policy 'lane)
      (when-let* ((window (funcall destination result))
                  ((window-live-p window)))
        (with-selected-window window
          (tts-stop 'all)
          (emacsvox-aural-submit
           (emacsvox-speak--destination-text)
           :module module :occasion 'navigation :facts '(:events (focus-entered))
           :compatibility-actions (list (emacsvox-aural-compatibility-icon 'open-object))
           :interruption-policy 'none))))
    result))

(defun emacsvox-speak--window-destination (icon &optional split action)
  "Announce the selected window and its usual status with ICON.
After a SPLIT or another ACTION, name the result before the position."
  (let* ((position (emacsvox-speak--window-position))
         (prefix (if split (and position "Split") action))
         (label (cond (prefix (string-join (delq nil (list prefix position)) ", "))
                      (position (concat (upcase (substring position 0 1)) (substring position 1)))))
         (emacsvox-speak--window-context
          (when label (propertize label 'personality 'voice-annotate))))
    (emacsvox-speak--destination icon)))

(defun emacsvox-speak-mode-line (&optional buffer-info)
  "Speak the mode-line.
Speaks header-line if that is set when called non-interactively.
Interactive prefix arg speaks buffer info."
  (interactive "P")
  (with-current-buffer (window-buffer (selected-window))
    (unless emacsvox-speak--destination-started (tts-stop))
    (force-mode-line-update)
    (when
        (or
         (bound-and-true-p outline-minor-mode) (bound-and-true-p folding-mode))
      (emacsvox-icon 'ellipses))
    (when (and visual-line-mode (not global-visual-line-mode))
      (emacsvox-icon 'visual-line-local))
    (when emacsvox-mail-alert (emacsvox-mail-alert-user))
    (when (and mode-line-process
               (> (length (format-mode-line mode-line-process)) 0))
      (emacsvox-icon 'process-active))
    (cond
     ((and header-line-format (not (called-interactively-p 'interactive)))
      ;; Only a separate notification speaker still needs a stop.
      (let ((tts-stop-immediately
             (and tts-stop-immediately
                  (not (eq tts-speaker-process (tts-notify-process))))))
        (emacsvox-speak-header-line)))
     (buffer-info
      (let ((emacsvox-aural-submission-interruption-policy 'none))
        (emacsvox-speak-buffer-info)))
     (t                                 ; main branch
      ;; Speech has already stopped before the destination and status cues.
      (let ((tts-stop-immediately nil)
            (emacsvox-aural-submission-module
             (or emacsvox-aural-submission-module emacsvox-aural-module 'core))
            (emacsvox-aural-submission-occasion
             (or emacsvox-aural-submission-occasion
                 (and (called-interactively-p 'interactive) 'inspection)))
            (global-info (emacsvox-speak--status-field global-mode-string))
            (window-count (length (window-list)))
            (autospeak
             (when (ems--comint-autospeak)
               (propertize "Autospeak" 'personality 'voice-lighten)))
            (vc-state
             (when (and vc-mode (buffer-file-name))
               (vc-state (buffer-file-name))))
            (frame-info (unless (stringp mode-line-format)
                          (emacsvox-get-voicefied-frame-info (selected-frame))))
            (recursion-info
             (emacsvox-get-voicefied-recursion-info (recursion-depth)))
            (dir-info
             (when (or (eq major-mode 'shell-mode)
                       (eq major-mode 'comint-mode))
               (abbreviate-file-name default-directory))))
        (when-let* ((cue (emacsvox-speak--window-cue)))
          (emacsvox-icon cue))
        (setq window-count ;;; int->string
              (when (> window-count 1) (number-to-string window-count)))
        (cond
         ((stringp mode-line-format)
          ;; Literal text needs no redisplay.  In batch Emacs,
          ;; `format-mode-line' returns an empty string even for a literal.
          (tts-speak
           (emacsvox-speak--with-window-position
            (emacsvox-speak--status-field mode-line-format
                                          (not (string-search "%" mode-line-format))))))
         (t                             ;process modeline
          (unless (zerop (length global-info))
            (put-text-property
             0 (length global-info) 'personality 'voice-bolden-medium
             global-info))
;;; avoid pathological case
          (unless (and buffer-read-only (buffer-modified-p))
            (when (and buffer-file-name (buffer-modified-p))
              (emacsvox-icon 'modified-object))
            (when buffer-read-only
              (emacsvox-icon 'unmodified-object)))
          (tts-with-punctuations
           'all
           (tts-speak
            (emacsvox-speak--join-status-fields
             emacsvox-speak--window-context
             autospeak
             dir-info
             (emacsvox-aural--spoken-buffer-name nil 'voice-lighten-medium)
             (string-trim (emacsvox-get-current-percentage-verbosely))
             (when window-count
               (propertize window-count 'personality 'voice-smoothen))
             (when vc-mode
               (propertize (emacsvox-speak--status-field vc-mode t) 'personality 'voice-smoothen))
             (when vc-state (format "%s" vc-state))
             (when line-number-mode
               (format "line %d" (emacsvox-get-current-line-number)))
             (when column-number-mode
               (format "column %d" (current-column)))
             (propertize
              (emacsvox-speak--status-field mode-name)
              'personality 'voice-animate)
             global-info frame-info recursion-info))))))))))

(defun emacsvox-return-mode-line ()
  "Debug tool: return visually displayed mode-line as a string."
  (substring-no-properties
   (emacsvox-aural--feedback-copy
    (emacsvox-speak--format-status mode-line-format))))

(defun emacsvox-return-minor-mode-line ()
  "Debug tool: return visually displayed minor-mode-line as a string."
  (substring-no-properties
   (emacsvox-aural--feedback-copy
    (emacsvox-speak--format-status minor-mode-alist))))

(defun emacsvox-speak-current-buffer-name ()
  "Speak name of current buffer."
  (tts-with-punctuations 'all
    (tts-speak (emacsvox-aural--spoken-buffer-name))))

(defconst ems--vol-cmd
  (when emacsvox-wpctl "wpctl get-volume @DEFAULT_AUDIO_SINK@")
  "Shell pipeline for getting volume.")

(defsubst ems--show-current-volume ()
  "volume display in minor-mode-line"

  (propertize
   (format " %s " (string-trim (shell-command-to-string ems--vol-cmd)))
   'personality 'voice-bolden))

(defvar emacsvox-speak-show-volume nil
  "Temporarily turned on when speaking minor-mode line.")

(defun emacsvox-speak-minor-mode-line (&optional log-msg)
  "Speak the minor mode-information.
Optional interactive prefix arg `log-msg' logs spoken info to
*Messages*."
  (interactive "P")

  (let* ((emacsvox-speak-show-volume ems--vol-cmd)
         (info (emacsvox-speak--format-status minor-mode-alist)))
    (when log-msg (ems--log-message info))
    (tts-with-punctuations 'some
                           (tts-speak  info))))

(defvar-local emacsvox-speak--visited-path nil
  "A copy of the visited path with the speech marks from its source.")

(defun emacsvox-speak--copy-path-masks (target source offset)
  "Keep marks from SOURCE on a copy of TARGET starting at OFFSET.
Preserve stronger concealment on the destination."
  (let ((property 'emacsvox-aural--password-source) copy)
    (pcase-dolist (`(,start ,end ,props) (object-intervals source))
      (when-let* ((kind (plist-get props property)))
        (unless copy (setq copy (copy-sequence target)))
        (cl-loop for i from (+ offset start) below (+ offset end)
                 unless (memq (get-text-property i property copy) '(concealed concealed-text))
                 do (put-text-property i (1+ i) property kind copy))))
    (or copy target)))

(defun emacsvox-speak--protect-path (path &optional basename)
  "Keep marks from the visit and the buffer title on a copy of PATH.
With BASENAME return just the last component, or the root directory itself."
  (let* ((trimmed (directory-file-name path))
         (base (file-name-nondirectory trimmed))
         (offset (- (length trimmed) (length base))))
    (when (and (equal path buffer-file-name) (equal path emacsvox-speak--visited-path))
      (setq path (emacsvox-speak--copy-path-masks path emacsvox-speak--visited-path 0)))
    ;; The filename functions strip properties.  Slice the original
    ;; string to retain its own masks and voices.
    (when (and basename (not (string-empty-p base)))
      (setq path (substring path offset (length trimmed))
            offset 0))
    (when-let* (((equal base (buffer-name)))
                (name (emacsvox-aural--source-name nil t)))
      (setq path (emacsvox-speak--copy-path-masks path name offset)))
    path))

(defun emacsvox-speak-buffer-filename (&optional filename)
  "Speak name of file being visited in current buffer.
Speak default directory if invoked in a dired buffer, or when the
buffer is not visiting any file.  Interactive prefix arg
`filename' speaks only the final path component.  The result is
put in the kill ring for convenience."
  (interactive "P")
  (let ((tts-caps t)
        (location (or (buffer-file-name) default-directory)))
    (unless (and (stringp location) (not (string-empty-p location)))
      (user-error "No file or directory for this buffer"))
    (setq location (emacsvox-speak--protect-path location filename))
    (kill-new location)
    (tts-with-punctuations
      (if (string-match-p "[[:alnum:]]" location) tts-punctuation-mode 'all)
      (emacsvox-aural-submit
       location :module (or emacsvox-aural-module 'core) :occasion 'inspection
       :facts (if (buffer-file-name)
                  '(:role filesystem-entry)
                '(:role filesystem-entry :entry-kind directory))))))

;;;  Speak header-line

(defvar emacsvox-use-header-line t
  "Use default header line defined  by Emacsvox for buffers that
dont customize the header.")

(defvar emacsvox-header-line-format
  '((:eval (buffer-name)))
  "Default header-line-format defined by Emacsvox.
Displays name of current buffer.")

(defun emacsvox-speak--name-with-header-field (name header)
  "Return NAME with the formatting of HEADER when it is a whole field.
An ebook name, for example, can contain both the title and the author.
Keep the header's protection on every matching field."
  (let* ((field (string-trim header))
         ;; Accept spaces around a protected phrase, and let that same
         ;; phrase clear its own mask.  An unrelated public status word
         ;; still needs an explicit field separator.
         (phrase
          (or (text-property-not-all
               0 (length field) 'emacsvox-aural--masked-password nil
               (emacsvox-aural--mask-passwords field))
              (cl-loop for (from to props) in (object-intervals name)
                       thereis (and (plist-get props 'emacsvox-aural--password-source)
                                    (equal field (substring name from to))))))
         (pattern (if phrase (emacsvox-speak--header-name-pattern field name)
                    (concat "\\(?:\\`\\|[|:–—][ \t]*\\)\\(" (regexp-quote field)
                            "\\)\\(?:[ \t]*[|:–—]\\|\\'\\)")))
         (pos 0) parts)
    (unless (string-empty-p field)
      (save-match-data
        (while (string-match pattern name pos)
          (push (substring name pos (match-beginning 1)) parts)
          (push field parts)
          (setq pos (match-end 1))))
      (when parts
        (push (substring name pos) parts)
        (apply #'concat (nreverse parts))))))

(defun emacsvox-speak--name-with-title-masks (source)
  "Keep the explicit masks on SOURCE without retaining form or display data."
  (let ((name (substring-no-properties source))
        (masked (emacsvox-aural--mask-passwords source))
        (property 'emacsvox-aural--masked-password)
        (end 0) start)
    (while (setq start (text-property-not-all end (length name) property nil masked))
      (setq end (next-single-property-change start property masked (length name)))
      (put-text-property start end 'emacsvox-aural--password-source
                         (get-text-property start property masked) name))
    name))

(defvar-local emacsvox-speak--header-name nil
  "Buffer name with the protection supplied by the header.")

(defvar-local emacsvox-speak--frame-name nil
  "Buffer name with the protection supplied by the frame title.")

(defun emacsvox-speak--title-parts (header prior)
  "Separate the name, remaining detail and matching label in HEADER.
Only a field shown in this title can replace its mask from PRIOR."
  (let* ((name (buffer-name))
         ;; Keep marks on the buffer name independent of a title's lifetime.
         (base (if (equal name prior) prior (substring-no-properties name)))
         (case-fold-search nil)
         (pattern (emacsvox-speak--header-name-pattern name))
         (trim (concat emacsvox-speak--header-separator "+"))
         (pos 0) label parts)
    (save-match-data
      (while (string-match pattern header pos)
        (let ((start (match-beginning 1)) (end (match-end 1)))
          ;; A formatted %b can carry a mask absent from `buffer-name'.
          (unless label (setq label (substring header start end)))
          (push (string-trim (substring header pos start) trim trim) parts)
          (setq pos end))))
    (push (if label (string-trim-left (substring header pos) trim) header) parts)
    (unless label
      (when-let* ((name-with-header
                   (emacsvox-speak--name-with-header-field base header)))
        (setq label name-with-header parts nil)))
    (let* ((rest (apply #'emacsvox-speak--join-status-fields (nreverse parts)))
           (fields (and (not (string-empty-p rest))
                        (emacsvox-speak--protected-title-fields
                         (or label base) rest (emacsvox-aural--mask-passwords rest))))
           (source (or (car fields) label base)))
      (list source (or (cdr fields) rest) label))))

(defvar-local emacsvox-speak--direct-name nil
  "Last buffer name with masks supplied directly by its text properties.")

(defun emacsvox-speak--name-masks (name)
  "Return a copy of NAME carrying just its explicit masks, or nil."
  (when (or (text-properties-at 0 name) (next-property-change 0 name))
    (let ((masked (emacsvox-speak--name-with-title-masks name)))
      (when (text-property-not-all 0 (length name) 'emacsvox-aural--password-source nil masked)
        masked))))

(defun emacsvox-speak--remember-name (source)
  "Combine the header's SOURCE with masks from the buffer name and frame."
  (setq emacsvox-speak--direct-name (emacsvox-speak--name-masks (buffer-name)))
  (dolist (masks (list emacsvox-speak--frame-name emacsvox-speak--direct-name))
    (when (equal source masks)
      (setq source (copy-sequence source))
      (pcase-dolist (`(,from ,to ,props) (object-intervals masks))
        (when props (add-text-properties from to props source)))))
  (let ((title (emacsvox-aural--feedback-copy source)))
    (setq emacsvox-aural--protected-source-name
          (unless (equal title (buffer-name))
            (cons (emacsvox-speak--name-with-title-masks source)
                  (substring-no-properties title))))
    (emacsvox-aural--feedback-copy source t)))

(defun emacsvox-speak--marked-components (text path)
  "Keep marks from PATH on complete components of TEXT.
Emacs can add a directory in angle brackets to distinguish two files."
  (let ((case-fold-search nil))
    (save-match-data
      (dolist (part (split-string path "/" t))
        (when (emacsvox-aural--marked-string-p part)
          (let ((start 0)
                (pattern (rx (or bos (any "/<|")) (group (literal part))
                             (or eos (any "/<>|")))))
            (while (string-match pattern text start)
              (setq start (match-end 1)
                    text (emacsvox-speak--copy-path-masks text part (match-beginning 1))))))))
    text))

(defun emacsvox-speak--prepare-visited-title (title)
  "Protect TITLE after Emacs disambiguates or changes a visited file name."
  (when emacsvox-speak--visited-path
    (if (equal buffer-file-name emacsvox-speak--visited-path)
        (let* ((previous (car emacsvox-aural--protected-source-name))
               (base (if (equal previous title) previous title))
               (marked (emacsvox-speak--marked-components base emacsvox-speak--visited-path)))
          (unless (equal-including-properties base marked)
            (emacsvox-speak--remember-name marked)))
      (setq emacsvox-speak--visited-path nil)
      (emacsvox-speak--remember-name
       (if (equal title emacsvox-speak--header-name) emacsvox-speak--header-name title)))))

(defun emacsvox-speak--remember-visited-path (source)
  "Retain marks from SOURCE for the visited file and its buffer title.
Leave the actual file name and buffer name alone."
  (when (and buffer-file-name (emacsvox-aural--marked-string-p source)
             (equal (expand-file-name source) buffer-file-name))
    (let ((path (emacsvox-speak--name-with-title-masks source)))
      (unless (equal path buffer-file-name)
        ;; Normalization can drop a dot or a parent directory.
        (setq path (emacsvox-speak--marked-components buffer-file-name path)))
      (setq emacsvox-speak--visited-path
            (if (equal path emacsvox-speak--visited-path)
                (emacsvox-speak--copy-path-masks path emacsvox-speak--visited-path 0)
              path))
      (add-function :after (local 'emacsvox-aural--prepare-source-name-function)
                    #'emacsvox-speak--prepare-visited-title))))

(defun emacsvox-speak--remember-frame-title (title)
  "Update only the name fields protected by the frame TITLE."
  (when (or emacsvox-speak--frame-name
            (text-property-not-all 0 (length title) 'emacsvox-aural--masked-password
                                   nil (emacsvox-aural--mask-passwords title)))
    (let ((source (car (emacsvox-speak--title-parts
                        (emacsvox-speak--protect-header-names title)
                        emacsvox-speak--frame-name))))
      (setq emacsvox-speak--frame-name
            (unless (equal source (emacsvox-aural--feedback-copy source))
              (emacsvox-speak--name-with-title-masks source)))
      (emacsvox-speak--remember-name
       (if (equal (buffer-name) emacsvox-speak--header-name)
           emacsvox-speak--header-name
         (buffer-name))))))

(defun emacsvox-speak--destination-header (header)
  "Put the buffer name before HEADER once and remember its protection."
  (pcase-let* ((`(,source ,rest ,label)
                (emacsvox-speak--title-parts header emacsvox-speak--header-name))
               (detail (string-trim (emacsvox-aural--feedback-copy rest t)))
               (title (emacsvox-speak--remember-name source)))
    (setq emacsvox-speak--header-name (emacsvox-speak--name-with-title-masks source))
    (unless (string-empty-p detail)
      ;; The header cue belongs with its content, after the name.
      (put-text-property 0 (length detail) emacsvox-aural-object-property
                         'destination-header detail)
      (unless (get-text-property 0 'auditory-icon detail)
        (put-text-property 0 1 'auditory-icon 'item detail)))
    (setq title (emacsvox-aural--voice-buffer-name
                 title (unless label 'voice-lighten-medium)))
    (concat
     (propertize (if (or (string-empty-p title) (string-empty-p detail))
                     title (concat title " "))
                 emacsvox-aural-object-property 'destination-buffer)
     detail)))

(defvar-local emacsvox-speak--checked-frame-title nil
  "Name and literal frame title already checked for protection.")

(defvar-local emacsvox-speak--checked-header nil
  "Name and header already checked for source label protection.")

(defun emacsvox-speak--literal-header-field-p (field)
  "Can FIELD be formatted without evaluating Lisp or expanding variables?"
  (or (stringp field)
      (and (eq (car-safe field) :propertize) (stringp (car-safe (cdr field))))))

(defun emacsvox-speak--copy-header-field (field)
  "Remember a literal FIELD even if its text or properties change in place."
  (if (stringp field)
      (copy-sequence field)
    (let ((copy (copy-sequence field)))
      (setcar (cdr copy) (copy-sequence (cadr copy)))
      copy)))

(defun emacsvox-speak--literal-title-copy (form)
  "Copy FORM only if its fields can be formatted without evaluating Lisp."
  (cond
   ((emacsvox-speak--literal-header-field-p form)
    (emacsvox-speak--copy-header-field form))
   ((and (proper-list-p form) (seq-every-p #'emacsvox-speak--literal-header-field-p form))
    (mapcar #'emacsvox-speak--copy-header-field form))))

(defun emacsvox-speak--prepare-source-name (name)
  "Protect NAME even if the first command reads text before either title.
Check literal fields here.  Read dynamic titles only during review."
  (unless (equal-including-properties emacsvox-speak--direct-name
                                      (emacsvox-speak--name-masks name))
    (emacsvox-speak--remember-name
     (if (equal name emacsvox-speak--header-name)
         emacsvox-speak--header-name
       (substring-no-properties name))))
  (when (and header-line-format
             (not (and (equal name (car emacsvox-speak--checked-header))
                       (equal-including-properties header-line-format
                                                   (cdr emacsvox-speak--checked-header)))))
    (let ((snapshot (emacsvox-speak--literal-title-copy header-line-format)))
      (setq emacsvox-speak--checked-header (when snapshot (cons name snapshot)))
      (when snapshot
        (save-match-data
          (emacsvox-speak--destination-header (emacsvox-speak--formatted-header))))))
  ;; The normal frame format starts with the symbol multiple-frames.
  (when (and (or (stringp frame-title-format) (consp (car-safe frame-title-format))
                 (eq (car-safe frame-title-format) :propertize))
             (not (and (equal name (car emacsvox-speak--checked-frame-title))
                       (equal-including-properties frame-title-format
                                                   (cdr emacsvox-speak--checked-frame-title)))))
    (let ((snapshot (emacsvox-speak--literal-title-copy frame-title-format)))
      (setq emacsvox-speak--checked-frame-title (when snapshot (cons name snapshot)))
      (when snapshot
        (save-match-data
          (emacsvox-speak--remember-frame-title
           (emacsvox-speak--format-frame-title)))))))

(setq emacsvox-aural--prepare-source-name-function #'emacsvox-speak--prepare-source-name)

(defvar emacsvox-speak--header-leading-icon nil
  "Optional cue or list of cues to play before the header's item sound.")

(defun emacsvox-speak--notify-header (header icons)
  "Keep ICONS with HEADER on a shared speaker.
With separate speakers the sounds stay on the main speaker."
  (if (or (not icons) tts-quiet (not tts-speaker-process)
          (not (eq tts-speaker-process (tts-notify-process))))
      (progn (mapc #'emacsvox-icon icons) (tts-notify header))
    (let ((emacsvox-aural-submission-interruption-policy
           (or emacsvox-aural-submission-interruption-policy
               (if tts-stop-immediately 'lane 'none))))
      (emacsvox-aural-submit-notification
       header :module emacsvox-aural-submission-module
       :occasion emacsvox-aural-submission-occasion
       :delivery-policy (if tts-stop-immediately 'urgent 'ordered)
       :compatibility-actions (mapcar #'emacsvox-aural-compatibility-icon icons)))
    header))

(defun emacsvox-speak--brief-buffer-status ()
  "Return the protected buffer name and the configured short time."
  (emacsvox-speak--join-status-fields
   (emacsvox-aural--spoken-buffer-name nil 'voice-smoothen)
   (string-trim (format-time-string emacsvox-speak-time-brief-format))))

(defun emacsvox-speak-header-line ()
  "Read the header.
When you check an empty header, report the buffer name and time."
  (interactive)
  (let ((emacsvox-aural-submission-module
         (or emacsvox-aural-submission-module emacsvox-aural-module 'core))
        (emacsvox-aural-submission-occasion
         (or emacsvox-aural-submission-occasion
             (if (called-interactively-p 'any) 'inspection 'notification))))
    (if header-line-format
        (let* ((header (unless emacsvox-speak--prepared-destination
                         (emacsvox-speak--formatted-header)))
               ;; Capture header protection before recording the item sound.
               (destination (or emacsvox-speak--prepared-destination
                                (emacsvox-speak--destination-header header)))
               (cue (emacsvox-speak--window-cue)))
          (if emacsvox-speak--destination-started
              (progn
                (when cue (emacsvox-icon cue))
                (tts-speak (emacsvox-speak--with-window-position destination)))
            (emacsvox-speak--notify-header
             (if (and (called-interactively-p 'any)
                      (string-blank-p (emacsvox-aural--feedback-copy header t)))
                 (emacsvox-speak--brief-buffer-status)
               header)
             (append (when cue (list cue))
                     (ensure-list emacsvox-speak--header-leading-icon)
                     '(item)))))
      (emacsvox-speak--notify-header
       (emacsvox-speak--brief-buffer-status)
       (ensure-list emacsvox-speak--header-leading-icon)))))

(defun emacsvox-toggle-header-line ()
  "Toggle Emacsvox's default header line."
  (interactive)
  (if header-line-format
      (setq header-line-format nil)
    (setq header-line-format emacsvox-header-line-format))
  (emacsvox-icon (if header-line-format 'on 'off))
  (message "Turned %s default header line."
           (if header-line-format 'on 'off)))

(defvar emacsvox-battery-prev nil
  "Last battery update with a known alarm state.")

(defun emacsvox-speak--battery-state (data)
  "Return `critical', `normal' or nil for an incomplete battery update DATA."
  (let* ((line (alist-get ?L data))
         (status (alist-get ?B data))
         (level (alist-get ?p data))
         (charge (and (stringp level)
                      (string-match-p (rx bos (+ digit) (? "." (+ digit)) eos) level)
                      (string-to-number level))))
    (cond
     ((or (member line '("AC" "connected"))
          (and (stringp line) (string-prefix-p "on-line" line))
          (member status '("Charging" "charging"))
          (and charge (<= 10 charge 100)))
      'normal)
     ((and charge (< charge 10)
           (or (member line '("off-line" "BAT" "Battery" "disconnected"))
               (member status '("Discharging" "discharging"))))
      'critical))))

(defun emacsvox-battery-alarm (data)
  "Cue the first battery update DATA below ten percent on battery power.
Charging or reaching ten percent enables the next warning."
  (when-let* ((state (emacsvox-speak--battery-state data)))
    (let ((previous (emacsvox-speak--battery-state emacsvox-battery-prev)))
      (setq emacsvox-battery-prev (copy-tree data))
      (when (and (eq state 'critical) (not (eq previous 'critical)))
        (let ((emacsvox-aural-submission-module 'core)
              (emacsvox-aural-submission-occasion 'notification))
          (emacsvox-icon 'battery-low))))))
;;; Network Utils:

(defun ems--get-ip-address (dev)
  "get the IP-address for device DEV "
  (setq dev
        (or
         dev
         (completing-read "Dev: " (ems--get-active-network-interfaces) nil t)))
  (format-network-address (car (network-interface-info dev)) 'omit-port))

(defun ems--get-active-network-interfaces ()
  "Return  names of active network interfaces.
Filters out loopback for convenience."
  (when (fboundp 'network-interface-list)
    (seq-remove #'(lambda (d) ( string= d "lo") )
                (seq-uniq (mapcar #'car (network-interface-list))))))

(defun emacsvox-speak-net-id ()
  "Shows active network interfaces in the echo area.
 The address is also copied to the kill ring for convenient yanking."
  (interactive)
  (kill-new
   (message
    "%s: %s"
    (ems--get-essid)
    (ems--get-ip-address(cl-first  (ems--get-active-network-interfaces))))))

(provide 'emacsvox-speak-status)

;;; emacsvox-speak-status.el ends here

;;; emacsvox-advice-help.el --- Core Help and key-description feedback -*- lexical-binding: t; -*-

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

;; Core Help and key-description feedback.
;; Load through `emacsvox-advice'.  The facade owns activation.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'emacsvox-preamble)
(require 'emacsvox-aural-submission)

(defun emacsvox--advice-help-do-xref-after (&rest _)
  "Speak the Help reference just selected."
  (emacsvox-speak-line)
  (emacsvox-icon 'item))

(defun emacsvox--advice-help-xref-go-back-after (&rest _)
  "Speak the Help reference reached by moving backward."
  (emacsvox-speak-line))

(defun emacsvox--advice-help-xref-go-forward-after (&rest _)
  "Speak the Help reference reached by moving forward."
  (emacsvox-speak-line))

(defun emacsvox--advice-help-window-display-message-around
    (original &rest arguments)
  "Call ORIGINAL with Help window messages silenced."
  (ems-with-messages-silenced (apply original arguments)))

(defvar emacsvox-last-message)

(defun emacsvox--masked-character-label (position)
  "Describe the protection at POSITION without identifying the character."
  (let ((kind (get-char-property position 'emacsvox-aural--password-source)))
    (cond ((or emacsvox-aural--private-completions (eq kind 'completion))
           "hidden completion")
          ((or (invisible-p position) (eq kind 'hidden)) "Hidden text")
          (t "hidden password"))))

(defun emacsvox--brief-help-message (original arguments)
  "Run ORIGINAL with ARGUMENTS for each explicit echo-area inspection.
Respect message settings without reopening a previous Help page."
  (let (result spoken)
    (let ((emacsvox-last-message nil))
      (setq result (emacsvox-aural-call-with-submission
                    original :arguments arguments :module 'core :occasion 'inspection
                    :lane 'notification
                    :delivery-policy (if tts-stop-immediately 'urgent 'ordered)
                    :interruption-policy (if tts-stop-immediately 'lane 'none))
            spoken emacsvox-last-message))
    (when spoken (setq emacsvox-last-message spoken))
    result))

(defun emacsvox--advice-describe-current-coding-system-briefly-around
    (original &rest arguments)
  "Leave the source selected when ORIGINAL reports coding systems briefly."
  (if (ems-interactive-p 'describe-current-coding-system-briefly)
      (emacsvox--brief-help-message original arguments)
    (apply original arguments)))

(defun emacsvox--character-report-around (command original arguments)
  "Run ORIGINAL with ARGUMENTS and protect COMMAND's automatic feedback.
Check the source before Help takes focus.  Character details include the
code point, nearby display text and even masked widget properties."
  (cond
   ((not (ems-interactive-p command)) (apply original arguments))
   ((or (emacsvox-aural--password-at-p (point))
        (get-char-property (point) 'secret)
        ;; Property inspection can explain why a fold is active without
        ;; announcing the code point underneath it.
        (and (not (eq command 'describe-text-properties)) (invisible-p (point))))
    (let* ((label (emacsvox--masked-character-label (point)))
           (cursor (eq command 'what-cursor-position))
           (mask-echo (and cursor (or (emacsvox-aural--password-at-p (point))
                                      (get-char-property (point) 'secret))))
           (report (if cursor
                       (format "%s, point %d, column %d" label (point) (current-column))
                     label)))
      (prog1
          ;; The native echo can include several characters of a password.
          (let ((emacsvox-speak-messages nil)
                (inhibit-message (or inhibit-message mask-echo))
                (message-log-max nil))
            (apply original arguments))
        (when mask-echo
          (let ((emacsvox-speak-messages nil) (message-log-max nil))
            (message "%s" report)))
        (tts-notify report))))
   ((eq command 'what-cursor-position) (apply original arguments))
   ((and (eq command 'describe-text-properties)
         (not (text-properties-at (point))) (not (overlays-at (point))))
    ;; Emacs reports plain text in the echo area and leaves Help untouched.
    ;; Keep message filters, but allow each deliberate check to speak.
    (emacsvox--brief-help-message original arguments))
   (t (prog1 (apply original arguments) (emacsvox-speak-help)))))

(defun emacsvox--advice-what-cursor-position-around (original &rest arguments)
  "Keep masked characters out of cursor reports."
  (emacsvox--character-report-around 'what-cursor-position original arguments))

(defun emacsvox--masked-character-help (position source direct)
  "Display safe details for POSITION in SOURCE, respecting a DIRECT request."
  ;; Unicode names, encodings and input methods all identify the character.
  ;; Keep the position and the property report.  Prepare both before
  ;; replacing Help, since the source can itself be a Help page.
  (let* ((label (with-current-buffer source (emacsvox--masked-character-label position)))
         (report (with-temp-buffer
                   (insert (format "Position %d, %s.\n" position label))
                   (let ((output (current-buffer)))
                     (with-current-buffer source (describe-text-properties position output)))
                   (buffer-string))))
    (help-setup-xref (list 'describe-char position source) direct)
    (with-help-window (help-buffer)
      (with-current-buffer standard-output
        (insert report)
        (setq buffer-read-only t)))))

(defun emacsvox--advice-describe-char-around (original &rest arguments)
  "Read character Help without printing a password character or its codes."
  (let* ((position (car arguments))
         (source (if (buffer-live-p (cadr arguments)) (cadr arguments) (current-buffer)))
         (direct (called-interactively-p 'interactive)))
    (when (with-current-buffer source
            (and (integer-or-marker-p position)
                 (<= (point-min) position) (< position (point-max))
                 (or (emacsvox-aural--password-at-p position)
                     (get-char-property position 'secret))))
      (setq original
            (lambda (&rest _)
              (emacsvox--masked-character-help position source direct))))
    (emacsvox--character-report-around 'describe-char original arguments)))

(declare-function emacsvox--protect-default-copies "emacsvox-advice-input"
                  (value copies &optional choice partial keep-folds))

(defun emacsvox--help-property-value (property value)
  "Return VALUE fit for display when Help describes PROPERTY."
  (setq value (emacsvox-aural--field-property-copy property value))
  (cond
   ;; A widget keeps the actual character in `secret'.  EWW stores the
   ;; same password in two properties, even on the padding of a field.
   ((or (eq property 'secret)
        (and (memq property '(field eww-form))
             (consp value)
             (or (equal (plist-get value :type) "password")
                 (and (widgetp value) (widget-get value :secret)))))
    "hidden password")
   ((emacsvox-aural--private-printed-value-p value)
    (emacsvox-aural--feedback-argument value))
   (t value)))

(defun emacsvox--advice-describe-text-properties-around (original &rest arguments)
  "Protect character and button details while Emacs builds property Help."
  ;; Protect the copies before Emacs prints them or creates a Show button
  ;; that can send the value to another buffer.
  (cl-letf* ((source (get-buffer (or (nth 2 arguments) (current-buffer))))
             (browse (symbol-function 'describe-text-widget))
             ((symbol-function 'describe-text-widget)
              (lambda (widget)
                ;; The generated browse button captures its widget.
                (when (and (consp widget) (widget-get widget :secret))
                  (setq widget (copy-sequence widget))
                  (widget-put widget :value "hidden password"))
                (funcall browse widget)))
             (describe (symbol-function 'describe-property-list))
             ((symbol-function 'describe-property-list)
              (lambda (properties)
                (funcall describe
                         (with-current-buffer source
                           (cl-loop for (key value) on properties by #'cddr
                                    collect key
                                    collect (emacsvox--help-property-value key value))))))
             (label (symbol-function 'button-label))
             ((symbol-function 'button-label)
              (lambda (button)
                (let ((text (funcall label button)))
                  (when (and (eq source (current-buffer))
                             (or (integer-or-marker-p button) (overlayp button)))
                    (emacsvox--protect-default-copies
                     text (list (button-start button)) text nil t))
                  (emacsvox-aural--describe-passwords text)))))
    (emacsvox--character-report-around 'describe-text-properties original arguments)))

(defun emacsvox--protect-variable-help-value (original start end variable value buffer)
  "Use BUFFER's privacy rules for each printed VALUE of VARIABLE.
Emacs supplies START and END for the current, global and original
values separately.  Keep editing the real value through ORIGINAL."
  (when-let* ((safe
               (with-current-buffer buffer
                 (cond
                  ((get variable 'emacsvox-sensitive)
                   (if (or (null value) (equal value "")) "Unset" "Configured"))
                  ((emacsvox-aural--private-printed-value-p value)
                   (let ((text (emacsvox-aural--feedback-argument value)))
                     (prin1-to-string (if (string-empty-p text) "hidden text" text))))))))
    (goto-char start)
    (skip-chars-forward " \n" end)
    (delete-region (point) end)
    (insert safe)
    (setq end (point)))
  (funcall original start end variable value buffer))

(defun emacsvox--protect-variable-help-title (variable)
  "Protect the name of the buffer with a local binding of VARIABLE."
  (when (and (local-variable-p variable) (buffer-live-p standard-output))
    (let ((name (buffer-name))
          (label (emacsvox-aural--feedback-buffer-name)))
      (unless (equal name label)
        (with-current-buffer standard-output
          (save-excursion
            (goto-char (point-min))
            (let ((case-fold-search nil))
              (when (search-forward (concat "\nLocal in buffer " name "; ") nil t)
                (replace-match (concat "\nLocal in buffer " label "; ") t t)))))))))

(defun emacsvox--describe-key-filter-return (target result)
  "Announce interactive key help and return RESULT unchanged.
TARGET identifies the key-description command."
  (when (ems-interactive-p target)
    (if result (emacsvox-icon 'help)
      (emacsvox-speak-help)))
  result)

(defun emacsvox--advice-describe-key-filter-return (result)
  "Announce interactive `describe-key' help and return RESULT."
  (emacsvox--describe-key-filter-return 'describe-key result))

(defun emacsvox--advice-describe-keymap-filter-return (result)
  "Announce interactive `describe-keymap' help and return RESULT."
  (emacsvox--describe-key-filter-return 'describe-keymap result))

(defvar emacsvox--help-char-helpbuf " *Char Help*"
  "This is hard-coded in subr.el")

(defun emacsvox--advice-help-form-show-after (&rest _)
  "Speak displayed help form."
  (when (buffer-live-p (get-buffer emacsvox--help-char-helpbuf))
    (with-current-buffer emacsvox--help-char-helpbuf
      (goto-char (point-min))
      (emacsvox-speak-buffer))))

(defun emacsvox--key-event-description (key &optional literal-punctuation)
  "Name a single printed KEY, including each modifier in order.
Keep LITERAL-PUNCTUATION in character choice prompts."
  (let ((case-fold-search nil) parts)
    (while (and (> (length key) 2) (string-match-p "\\`[ACHMSs]-" key))
      (push (pcase (aref key 0)
              (?A "alt") (?C "control") (?H "hyper") (?M "meta")
              (?S "shift") (?s "super"))
            parts)
      (setq key (substring key 2)))
    (push
     (cond
      ((equal key "RET") "return")
      ((equal key "SPC") "space")
      ((equal key "ESC") "escape")
      ((equal key "TAB") "tab")
      ((equal key "DEL") "delete")
      ((equal key "<deletechar>") "delete char")
      ((equal key "<backtab>") "back tab")
      ((string-match-p "\\`<.+>\\'" key)
       (replace-regexp-in-string "-" " " (substring key 1 -1) t t))
      ((and (not literal-punctuation) (equal key ";")) "semicolon")
      ((or (string-match-p "\\`[A-Z]\\'" key)
           (and (not literal-punctuation) (length= key 1)
                (< (aref key 0) 128) (string-match-p "[[:punct:]]" key)))
       (string-trim (tts-char-to-speech (aref key 0))))
      (t key))
     parts)
    (string-join (nreverse parts) " ")))

(defun ems-canonicalize-key-description (desc)
  "Change key description to a speech-friendly form."
  (let ((case-fold-search nil))
    ;; Terminals can spell modifiers with the C-x @ prefix.
    (setq desc
          (replace-regexp-in-string
           "\\bC-x @ [has]\\b"
           (lambda (prefix)
             (pcase prefix
               ("C-x @ h" "hyper") ("C-x @ a" "alt") ("C-x @ s" "super")))
           desc t t))
    (mapconcat #'emacsvox--key-event-description (split-string desc) " ")))

(defun emacsvox--speak-key-binding (text)
  "Present TEXT as one explicit inspection of a key binding."
  (when (and (stringp text) (not (string-empty-p text)))
    (emacsvox-aural-submit
     text :module 'core :occasion 'inspection
     :facts '(:role field :field-kind key-binding)
     :interruption-policy (if tts-stop-immediately 'lane 'none))))

(defun emacsvox--spoken-help-keys (keys)
  "Apply the Help key face to the complete spoken names of KEYS."
  (propertize (ems-canonicalize-key-description keys) 'face 'help-key-binding))

(defun emacsvox--brief-key-description (text)
  "Expand the keys in TEXT without changing the command name.
Emacs marks both the effective and the untranslated sequences."
  (let ((start 0) (limit (length text)) parts)
    (while (< start limit)
      (let* ((end (next-single-property-change start 'face text limit))
             (part (substring text start end)))
        (push (if (eq 'help-key-binding (get-text-property start 'face text))
                  (emacsvox--spoken-help-keys part)
                part)
              parts)
        (setq start end)))
    (apply #'concat (nreverse parts))))

(defun emacsvox--advice-describe-key-briefly-around
    (original &rest arguments)
  "Call ORIGINAL once and speak an interactive key description."
  (if (ems-interactive-p 'describe-key-briefly)
      (let* ((emacsvox-speak-messages nil)
             (target (nth 2 arguments))
             (buffer (if (buffer-live-p target) target (current-buffer)))
             (start (and (cadr arguments) (with-current-buffer buffer (point))))
             (result (apply original arguments))
             ;; With a prefix Emacs inserts the description and returns nil.
             (text (if (and start (buffer-live-p buffer))
                       (with-current-buffer buffer
                         (when (< start (point))
                           (emacsvox-aural--feedback-copy
                            (emacsvox-aural-source-substring start (point)))))
                     result)))
        (when (stringp text)
          (emacsvox--speak-key-binding (emacsvox--brief-key-description text)))
        result)
    (apply original arguments)))

(defun emacsvox--where-is-description (answer insert)
  "Expand key sequences in the printed ANSWER from `where-is'.
With INSERT, keys appear in parentheses or in an extended command.
`princ' drops the key faces, so leave unfamiliar output intact."
  (let ((case-fold-search nil))
    (mapconcat
     (lambda (line)
       (cond
        ((string-match (if insert " (\\(.+\\))\\'" " is on \\(.+\\)\\'") line)
         (replace-match
          (save-match-data
            (mapconcat #'emacsvox--spoken-help-keys
                       (split-string (match-string 1 line) ", ") ", "))
          t t line 1))
        ((and insert (string-match "\\(?:\\`\\| \\)\\(M-x \\(.+\\) RET\\)\\'" line))
         (replace-match (concat (emacsvox--spoken-help-keys "M-x") " "
                                (match-string 2 line) " "
                                (emacsvox--spoken-help-keys "RET"))
                        t t line 1))
        (t line)))
     (split-string answer ";\n") ";\n")))

(defun emacsvox--advice-where-is-around (original &rest arguments)
  "Read the actual bindings printed or inserted by ORIGINAL with ARGUMENTS."
  (if (not (ems-interactive-p 'where-is))
      (apply original arguments)
    (let ((insert (cadr arguments)) (start (point)) answer result)
      ;; Only Emacs knows the complete set of aliases and remappings.
      (if insert
          (progn
            (setq result (apply original arguments))
            (when (< start (point))
              (setq answer (emacsvox-aural--feedback-copy
                            (emacsvox-aural-source-substring start (point))))))
        (setq answer (with-output-to-string
                       (setq result (apply original arguments))))
        (princ answer))
      (when answer
        (emacsvox--speak-key-binding (emacsvox--where-is-description answer insert)))
      result)))

(provide 'emacsvox-advice-help)
;;; emacsvox-advice-help.el ends here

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
(require 'emacsvox-input-protection)
(require 'emacsvox-aural-submission)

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
          ((or (emacsvox-aural--hidden-at-p position) (eq kind 'hidden)) "Hidden text")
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

(defvar emacsvox--marked-cursor-report nil
  "Non-nil while describing the codes of a marked, visible character.")

(defun emacsvox--character-report-around (command original arguments)
  "Run ORIGINAL with ARGUMENTS and protect COMMAND's automatic feedback.
Check the source before Help takes focus.  Character details include the
code point, nearby display text and even masked widget properties."
  (cond
   ((not (ems-interactive-p command)) (apply original arguments))
   ((or (emacsvox-aural--concealed-at-p (point))
        ;; Property inspection can explain why a fold is active without
        ;; announcing the code point underneath it.
        (and (not (eq command 'describe-text-properties))
             (emacsvox-aural--hidden-at-p (point))))
    (let* ((label (emacsvox--masked-character-label (point)))
           (cursor (eq command 'what-cursor-position))
           (mask-echo (and cursor (emacsvox-aural--concealed-at-p (point))))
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
   ((eq command 'what-cursor-position)
    (let ((emacsvox--marked-cursor-report (emacsvox-aural--marked-at-p (point))))
      (apply original arguments)))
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
    (pcase (with-current-buffer source
             (when (and (integer-or-marker-p position)
                        (<= (point-min) position) (< position (point-max)))
               (cond ((emacsvox-aural--concealed-at-p position) 'concealed)
                     ((emacsvox-aural--marked-at-p position) 'marked))))
      ('concealed
       (setq original
             (lambda (&rest _)
               (emacsvox--masked-character-help position source direct))))
      ('marked
       ;; Names, glyphs and character encodings all identify the letter.
       ;; Keep the actual display and protect subsequent reviews too.
       (let ((describe original) (output (help-buffer)))
         (setq original
               (lambda (&rest args)
                 (prog1 (apply describe args)
                   (when-let* ((buffer (get-buffer output)))
                     (with-current-buffer buffer
                       (with-silent-modifications
                         (put-text-property
                          (point-min) (point-max)
                          'emacsvox-aural--password-source 'hidden))))))))))
    (emacsvox--character-report-around 'describe-char original arguments)))

(defun emacsvox--help-property-value (property value remember)
  "Prepare PROPERTY's VALUE for Help and REMEMBER the marks for EWW fields."
  (setq value (emacsvox-aural--field-property-copy property value remember))
  (cond
   ;; A widget keeps the actual character in `secret'.  EWW stores the
   ;; same password in two properties, even on the padding of a field.
   ((or (eq property 'secret)
        (and (memq property '(field eww-form))
             (consp value)
             (or (equal (plist-get value :type) "password")
                 (and (widgetp value) (widget-get value :secret)))))
    "hidden password")
   ((emacsvox-aural--private-printed-value-p value nil t)
    (emacsvox-aural--feedback-argument value))
   (t value)))

(defun emacsvox--help-value-action (action value source)
  "Carry the marks of SOURCE when ACTION prints VALUE in another buffer."
  (lambda (&rest args)
    ;; The Show button may use either the echo area or a separate window.
    ;; In both cases pp writes the result to a buffer before displaying it.
    (let ((print-value (symbol-function 'pp)))
      (cl-letf (((symbol-function 'pp)
                 (lambda (form &optional stream)
                   (prog1 (funcall print-value form stream)
                     (when (and (eq form value) (buffer-live-p (or stream standard-output)))
                       (with-current-buffer (or stream standard-output)
                         (emacsvox--mark-printed-value (point-min) (point-max) source)))))))
        (apply action args)))))

(defun emacsvox--help-insert-value (original value source &rest arguments)
  "Keep SOURCE's marks on VALUE printed by ORIGINAL, including on Show."
  (let ((start (point)))
    (prog1 (apply original value arguments)
      (when (or (and (stringp source)
                     (text-property-not-all 0 (length source) 'personality nil source))
                (emacsvox-aural--private-printed-value-p source))
        (if-let* ((button (button-at start))
                  ((equal "[Show]" (button-label button)))
                  (action (button-get button 'action)))
            (button-put button 'action (emacsvox--help-value-action action value source))
          (emacsvox--mark-printed-value start (point) source))))))

(defun emacsvox--advice-describe-text-properties-around (original &rest arguments)
  "Protect character and button details while Emacs builds property Help."
  (require 'pp)
  (cl-letf* ((source (get-buffer (or (nth 2 arguments) (current-buffer))))
             (fields nil)
             (print-value (symbol-function 'pp-insert-short-sexp))
             ((symbol-function 'pp-insert-short-sexp)
              (lambda (value &rest args)
                (apply #'emacsvox--help-insert-value print-value value
                       (or (cdr (assq value fields)) value) args)))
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
                                    collect (emacsvox--help-property-value
                                             key value
                                             (lambda (text) (push (cons value text) fields))))))))
             (label (symbol-function 'button-label))
             ((symbol-function 'button-label)
              (lambda (button)
                (let ((text (funcall label button)))
                  (when (and (eq source (current-buffer))
                             (or (integer-or-marker-p button) (overlayp button)))
                    (emacsvox--protect-default-copies
                     text (list (button-start button)) text))
                  (emacsvox-aural--describe-passwords text t)))))
    (emacsvox--character-report-around 'describe-text-properties original arguments)))

(declare-function emacsvox--mark-printed-value "emacsvox-advice-editing"
                  (start end value &optional sensitive))

(defun emacsvox--help-printed-text (text value &optional sensitive)
  "Keep speech marks and explicit voices on VALUE as printed in TEXT.
SENSITIVE applies to the entire setting, including its saved form."
  (if (not (and (stringp text)
                (or sensitive
                    (and (stringp value)
                         (text-property-not-all 0 (length value) 'personality nil value))
                    (emacsvox-aural--private-printed-value-p value))))
      text
    (with-temp-buffer
      (let ((inhibit-read-only t))
        (insert text)
        (emacsvox--mark-printed-value (point-min) (point-max) value sensitive)
        (buffer-string)))))

(defun emacsvox--help-safe-value (value)
  "Keep concealed fields out of literal and rendered views of VALUE."
  (if (emacsvox-aural--private-printed-value-p value nil t)
      (emacsvox-aural--feedback-argument value)
    value))

;;; Help links, pages and Apropos results

(declare-function emacsvox-speak--echo-result "emacsvox-speak-status"
                  (module text facts occasion &optional icon))
(declare-function emacsvox-speak--destination "emacsvox-speak-status"
                  (icon &optional all))
(declare-function emacsvox--present-code-line "emacsvox-advice-editing"
                  (module icon &optional phase))

(defun emacsvox--view-messages (window)
  "Report where an interactive Messages request displayed WINDOW and return it."
  (when (and (ems-interactive-p 'view-echo-area-messages)
             (window-live-p window)
             (eq (window-buffer window) (messages-buffer)))
    (emacsvox-speak--echo-result
     'help (if (eq window (selected-window))
               "Displayed messages in this window."
             "Displayed messages in other window.")
     nil 'navigation 'open-object))
  window)

(defun emacsvox--help-page-state (name)
  "Identify the last contents of the buffer called NAME, if any."
  (when-let* ((buffer (get-buffer name)))
    (cons buffer (buffer-chars-modified-tick buffer))))

(defun emacsvox--help-page-window (name previous)
  "Return the window showing a new page called NAME since PREVIOUS."
  (when-let* ((state (emacsvox--help-page-state name))
              ((not (equal state previous)))
              ((> (buffer-size (car state)) 0)))
    (get-buffer-window (car state) 'visible)))

(defun emacsvox--help-xref-line (window &optional link)
  "Read the destination in WINDOW without moving focus.
For a LINK, use the item cue in place of the generic button confirmation."
  (when (window-live-p window)
    (with-selected-window window
      (if (or (ems-interactive-p 'push-button) link)
          (emacsvox--present-code-line 'help 'item)
        (emacsvox-speak-line)))))

(defun emacsvox--help-history-after (buffer)
  "Read the position restored in BUFFER by a history key or button."
  (emacsvox--help-xref-line (get-buffer-window buffer 'visible)))

(defun emacsvox--help-source-position (result)
  "Read the definition at RESULT when Help found its location.
A failed lookup can still open a file and return a message.
The command from outside Help restores its original current buffer."
  (when (and (integer-or-marker-p result) (= result (window-point)))
    (with-current-buffer (window-buffer)
      (save-excursion
        (goto-char result)
        (emacsvox--present-code-line 'help 'open-object)))))

(defun emacsvox--help-source (target result)
  "Report the source location returned by TARGET and preserve RESULT."
  (when (ems-interactive-p target)
    (emacsvox--help-source-position result))
  result)

(defun emacsvox--help-description (target original &rest args)
  "Read the Help page displayed by TARGET with ARGS.
If ORIGINAL reports a missing font or display table instead, leave
the message and focus alone even when another page is available."
  (if (not (ems-interactive-p target)) (apply original args)
    (let ((before (emacsvox--help-page-state "*Help*")))
      (prog1 (apply original args)
        (when (emacsvox--help-page-window "*Help*" before)
          (emacsvox-speak-help))))))

(defun emacsvox--help-xref (original pos function args)
  "Read the page or source line reached by the Help link at POS.
ORIGINAL calls FUNCTION with ARGS.  The history functions report
their own restored position, including when called through a link."
  (let* ((name (if (derived-mode-p 'help-mode) (buffer-name) "*Help*"))
         (before (emacsvox--help-page-state name))
         (window (selected-window)) (buffer (window-buffer)) (start (window-point))
         (result (funcall original pos function args)))
    (cond
     ((eq function 'help-function-def--button-function)
      (ems-interactive-p 'push-button)
      (emacsvox--help-source-position result))
     ((not (memq function '(help-xref-go-back help-xref-go-forward)))
      (emacsvox--help-xref-line
       (or (emacsvox--help-page-window name before)
           (when (or (not (eq window (selected-window)))
                     (not (eq buffer (window-buffer)))
                     (/= start (window-point)))
             (selected-window)))
       t)))
    result))

(defun emacsvox--help-page-move (original &rest args)
  "Read a page reached by ORIGINAL with ARGS, or the end of Help."
  (let ((start (point)))
    (prog1 (apply original args)
      (when (and (or (ems-interactive-p 'help-goto-next-page)
                     (ems-interactive-p 'help-goto-previous-page))
                 (/= start (point)))
        (if (eobp)
            (emacsvox-aural-submit
             "No next page" :module 'help :occasion 'navigation
             :facts '(:events (operation-failed)))
          (emacsvox--present-code-line 'help 'scroll))))))

(defun emacsvox--apropos-search (target original &rest arguments)
  "Announce the page actually displayed by TARGET.
A search with no matches can leave an older page on display.
Following a link can open Help, another library or a settings page.
Preserve ORIGINAL's return value and ARGUMENTS."
  (if (not (ems-interactive-p target))
      (apply original arguments)
    (let* ((follow (eq target 'apropos-follow))
           (before (emacsvox--help-page-state "*Apropos*"))
           (help (and follow (emacsvox--help-page-state "*Help*")))
           (window (selected-window))
           (buffer (current-buffer)))
      (prog1 (apply original arguments)
        (let ((result (emacsvox--help-page-window "*Apropos*" before)))
          (cond
           ((and follow (emacsvox--help-page-window "*Help*" help))
            (emacsvox-speak-help))
           (result
            (if (eq result (selected-window))
                (emacsvox-speak--destination 'help)
              (emacsvox-speak--echo-result
               'apropos "Displayed Apropos in other window." nil 'navigation 'help)))
           ((and follow (or (not (eq window (selected-window)))
                            (not (eq buffer (current-buffer)))))
            (emacsvox-speak--destination 'select-object))))))))

(defun emacsvox--apropos-move (target original &rest arguments)
  "Read the symbol reached by TARGET or the end of its list.
Pass ARGUMENTS to ORIGINAL and leave its return value intact."
  (let ((start (point)))
    (prog1 (apply original arguments)
      (when (and (ems-interactive-p target) (/= (point) start))
        (if (eq (face-at-point) 'apropos-symbol)
            (emacsvox--present-code-line 'apropos 'item)
          (emacsvox-aural-submit
           (if (eq target 'apropos-next-symbol) "No next symbol" "No previous symbol")
           :module 'apropos :occasion 'navigation :facts '(:events (operation-failed))))))))

;;; Apropos values

(defun emacsvox--apropos-printed (text value sensitive)
  "Keep marks on VALUE in TEXT, including a SENSITIVE option.
A literal copy of a password field can expose its original contents."
  (let ((safe (emacsvox--help-safe-value value)))
    (emacsvox--help-printed-text
     (if (eq value safe) text (prin1-to-string safe)) safe sensitive)))

(defvar apropos--current)
(defvar apropos-accumulator)

(defun emacsvox--apropos-values (&rest _)
  "Protect matching values in the search buffer before Apropos prints them.
Only visit the matches, after scoring and before changing buffers.
The function and variable occupy separate slots in each result."
  (when (memq (car-safe apropos--current) '(apropos-value apropos-local-value))
    (save-match-data
      (let ((print-escape-newlines t))
        (dolist (entry apropos-accumulator)
          (let ((symbol (car entry)))
            (when (and (nth 2 entry) (fboundp symbol))
              (setf (nth 2 entry)
                    (emacsvox--apropos-printed (nth 2 entry) (symbol-function symbol) nil)))
            (when (and (nth 3 entry) (boundp symbol))
              (let ((value (symbol-value symbol)))
                ;; Apropos skips the newest entry in these histories.
                (when (memq symbol '(command-history minibuffer-history))
                  (setq value (cdr value)))
                (setf (nth 3 entry)
                      (emacsvox--apropos-printed
                       (nth 3 entry) value (get symbol 'emacsvox-sensitive)))))))))))

(defun emacsvox--apropos-excerpt (item _index type _keys)
  "Protect ITEM's variable preview and its button before the next TYPE.
Apropos prints this extra line even for an ordinary name search.
Both supported versions insert it just before the group description."
  (when (and (eq type 'apropos-group) (boundp (car item)) (bolp))
    (save-excursion
      (save-match-data
        (let ((end (1- (point))))
          (forward-line -1)
          (when (looking-at "  Value: ")
            (goto-char (match-end 0))
            (let* ((symbol (car item))
                   (value (symbol-value symbol))
                   (print-escape-newlines t)
                   (text (prin1-to-string value))
                   (marked (emacsvox--apropos-printed
                            text value (get symbol 'emacsvox-sensitive))))
              (unless (eq text marked)
                (let ((short (truncate-string-to-width
                              marked (- (window-width) 20) nil nil t)))
                  (delete-region (point) end)
                  (insert short)
                  (unless (equal short marked)
                    (buttonize-region (1- (point)) (point)
                                      (lambda (_) (message "Value: %s" marked)))))))))))))

(defun emacsvox--apropos-plist (original symbol separator &optional compare)
  "Protect the properties of SYMBOL that ORIGINAL prints with SEPARATOR.
COMPARE can skip any property.  Match each printed key at the start of
the next entry so a value containing SEPARATOR cannot shift later marks."
  (when-let* ((text (funcall original symbol separator compare)))
    (save-match-data
      (let ((pairs (symbol-plist symbol)) (pos 0) (last 0) pieces
            (sensitive (get symbol 'emacsvox-sensitive)))
        (while (and pairs (< pos (length text)))
          (let* ((key (pop pairs)) (value (pop pairs))
                 (prefix (format "%s " key)))
            (when (eq pos (string-search prefix text pos))
              (let* ((start (+ pos (length prefix)))
                     (printed (format "%S" value))
                     (end (+ start (length printed))))
                (when (eq start (string-search printed text start))
                  (push (substring text last start) pieces)
                  (push (emacsvox--apropos-printed
                         (substring text start end) value
                         (and sensitive (memq key '(standard-value saved-value
                                                    customized-value theme-value))))
                        pieces)
                  (setq last end pos (+ end (length separator))))))))
        (if (= last (length text))
            (apply #'concat (nreverse pieces))
          ;; The printer may abbreviate an object differently on a second pass.
          (emacsvox--apropos-printed text (symbol-plist symbol) sensitive))))))

(defun emacsvox--protect-variable-help-value (original start end variable value buffer)
  "Use BUFFER's privacy rules for each printed VALUE of VARIABLE.
Emacs supplies START and END for the current, global and original
values separately.  Keep editing the real value through ORIGINAL."
  (if (with-current-buffer buffer
        (emacsvox-aural--private-printed-value-p value nil t))
      (progn
        (goto-char start)
        (skip-chars-forward " \n" end)
        (delete-region (point) end)
        (insert (prin1-to-string (emacsvox-aural--feedback-argument value)))
        (setq end (point)))
    (emacsvox--mark-printed-value start end value (get variable 'emacsvox-sensitive)))
  (funcall original start end variable value buffer))

(defun emacsvox--protect-variable-help-title (variable)
  "Protect the name of the buffer with a local binding of VARIABLE."
  (when (and (local-variable-p variable) (buffer-live-p standard-output))
    (let ((name (buffer-name))
          (label (emacsvox-aural--spoken-buffer-name)))
      (when (emacsvox-aural--marked-string-p label)
        (with-current-buffer standard-output
          (save-excursion
            (goto-char (point-min))
            (let ((case-fold-search nil))
              (when (search-forward (concat "\nLocal in buffer " name "; ") nil t)
                (emacsvox--mark-printed-value
                 (- (point) 2 (length name)) (- (point) 2) label)))))))))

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

(defun emacsvox--help-form (original &rest args)
  "Read only a new character Help page displayed by ORIGINAL with ARGS."
  (let ((before (emacsvox--help-page-state emacsvox--help-char-helpbuf)))
    (prog1 (apply original args)
      (when-let* ((window (emacsvox--help-page-window emacsvox--help-char-helpbuf before)))
        (with-selected-window window
          (save-excursion
            (goto-char (point-min))
            (emacsvox-speak-buffer)))))))

(defun emacsvox--spoken-key-part (source name)
  "Keep SOURCE's explicit voice and recording marks on its spoken NAME."
  (if (eq source name) name
    (let ((marked (emacsvox-aural--marked-string-p source)) voice)
      ;; Several printed characters can expand into a single spoken key.
      (dolist (span (object-intervals source))
        (let ((part (plist-get (nth 2 span) 'personality)))
          (when (or (null voice) (emacsvox-aural-voice-inaudible-p part))
            (setq voice part))))
      (when (or marked voice)
        (setq name (copy-sequence name))
        (when marked
          (put-text-property 0 (length name) 'emacsvox-aural--password-source
                             (emacsvox-aural--printed-mask source t) name))
        (when voice (put-text-property 0 (length name) 'personality voice name)))
      name)))

(defun emacsvox--key-event-description (key &optional literal-punctuation)
  "Name a single printed KEY, including each modifier in order.
Keep LITERAL-PUNCTUATION in character choice prompts."
  (let ((case-fold-search nil) parts)
    (while (and (> (length key) 2) (string-match-p "\\`[ACHMSs]-" key))
      (push (emacsvox--spoken-key-part
             (substring key 0 2)
             (pcase (aref key 0)
               (?A "alt") (?C "control") (?H "hyper") (?M "meta")
               (?S "shift") (?s "super")))
            parts)
      (setq key (substring key 2)))
    (push
     (emacsvox--spoken-key-part
      key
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
       (t key)))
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
             (emacsvox--spoken-key-part
              prefix (pcase prefix
                       ("C-x @ h" "hyper") ("C-x @ a" "alt") ("C-x @ s" "super"))))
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
                            (emacsvox-aural-source-substring start (point)) t)))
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
         (let ((keys (match-string 1 line)))
           (replace-match
            (save-match-data
              (concat (emacsvox--spoken-help-keys (substring keys 0 3)) " "
                      (match-string 2 line) " "
                      (emacsvox--spoken-help-keys (substring keys -3))))
            t t line 1)))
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
                            (emacsvox-aural-source-substring start (point)) t))))
        (setq answer (with-output-to-string
                       (setq result (apply original arguments))))
        (princ answer))
      (when answer
        (emacsvox--speak-key-binding (emacsvox--where-is-description answer insert)))
      result)))

(provide 'emacsvox-advice-help)
;;; emacsvox-advice-help.el ends here

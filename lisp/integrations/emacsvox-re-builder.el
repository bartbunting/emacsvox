;;; emacsvox-re-builder.el --- re-builder  -*- lexical-binding: t; -*-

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

;; Speech-enable re-builder.
;; Will be used to advantage in efficiently setting up outline
;; regexp wizards


;;  required modules
;;; Code:

(require 'emacsvox-preamble)
(require 'emacsvox-input-protection)
(require 're-builder)
(require 'emacsvox-advice-editing)
(require 'emacsvox-advice-search)

;;;  Map faces to personalities 
(voice-setup-add-map
 '(
   (reb-match-0 voice-overlay-0)
   (reb-match-1 voice-overlay-1)
   (reb-match-2 voice-overlay-2)
   (reb-match-3 voice-overlay-3)))

(defvar-local emacsvox-re-builder--marks nil
  "Printed forms and protected offsets of the target's current expression.
Keep only positions here.  Putting properties on `reb-regexp' itself
changes what the Lisp printer inserts and copies.")

(defun emacsvox-re-builder--source-marks ()
  "Return explicit masks for the expression just accepted by RE Builder."
  (let* ((mask (string-trim (emacsvox-aural--source-masks (point-min) (point-max))))
         (end 0) start ranges)
    (while (setq start (text-property-not-all end (length mask)
                                             'emacsvox-aural--masked-password nil mask))
      (setq end (next-single-property-change
                 start 'emacsvox-aural--masked-password mask (length mask)))
      (push (cons start end) ranges))
    (when ranges
      (let ((raw (string-trim (buffer-substring-no-properties (point-min) (point-max))))
            (value (reb-target-value 'reb-regexp))
            forms)
        (when (eq reb-re-syntax 'rx) (push 'rx forms))
        (when (stringp value)
          (when (equal raw (prin1-to-string value)) (push 'read forms))
          (when (equal raw (concat "\"" value "\"")) (push 'string forms)))
        (list forms (length mask) ranges)))))

(defun emacsvox-re-builder--remember-marks (&rest _)
  "Keep the protection of the last expression that parsed successfully."
  (save-match-data
    (let ((marks (emacsvox-re-builder--source-marks)))
      (with-current-buffer reb-target-buffer
        (setq emacsvox-re-builder--marks marks)))))

(advice-add 'reb-update-regexp :after #'emacsvox-re-builder--remember-marks)

(defun emacsvox-re-builder--protect (marks syntax start end &optional text)
  "Apply MARKS for SYNTAX to START through END in TEXT or the buffer.
A change of syntax or quoting may move characters.  If the original
offsets no longer apply, protect the converted expression as a unit."
  (when marks
    (dolist (range (if (and (memq syntax (car marks)) (= (- end start) (cadr marks)))
                       (caddr marks)
                     (list (cons 0 (- end start)))))
      (let ((from (+ start (car range))) (to (+ start (cdr range))))
        (put-text-property from to 'emacsvox-aural--password-source t text)
        (emacsvox--overlay-nonsticky from to '(emacsvox-aural--password-source) text)))))

(defun emacsvox-re-builder--check-overlays (&rest _)
  "Refresh masks applied since RE Builder parsed a valid pattern."
  (when (and (buffer-live-p reb-target-buffer) (string-empty-p reb-valid-string))
    (emacsvox-re-builder--remember-marks)))

(advice-add 'reb-quit :before #'emacsvox-re-builder--check-overlays)
(advice-add 'reb-kill-buffer :before #'emacsvox-re-builder--check-overlays)

(defun emacsvox-re-builder--insert-around (original)
  "Restore masks when ORIGINAL reinserts the saved expression."
  (let ((marks (reb-target-value 'emacsvox-re-builder--marks))
        (start (point)))
    (prog1 (funcall original)
      (when marks
        (with-silent-modifications
          (save-excursion
            (skip-chars-backward " \t\r\n" start)
            (let ((end (point)))
              (goto-char start)
              (skip-chars-forward " \t\r\n" end)
              (emacsvox-re-builder--protect marks reb-re-syntax (point) end))))))))

(advice-add 'reb-insert-regexp :around #'emacsvox-re-builder--insert-around)

(defun emacsvox-re-builder--copy-around (original)
  "Protect the printed string ORIGINAL hands to both the kill ring and Messages."
  (let* ((transform kill-transform-function)
         (kill-transform-function
          (lambda (text)
            (let ((kill-transform-function transform)
                  (marks (reb-target-value 'emacsvox-re-builder--marks)))
              (emacsvox-re-builder--protect marks 'read 0 (length text) text)
              (cond ((not transform) text)
                    ((not marks) (funcall transform text))
                    (t (emacsvox--filter-kill
                        0 (length text) (lambda () (funcall transform text)) text)))))))
    (if (not (ems-interactive-p 'reb-copy))
        (funcall original)
      ;; RE Builder confirms its input even if a filter changed or
      ;; declined it.  Defer that notice until we know what Emacs saved.
      (let* ((notify (symbol-function 'message))
             (notice "Copied regexp `%s' to kill-ring")
             (outcome
              (cl-letf (((symbol-function 'message)
                         (lambda (format-string &rest args)
                           (if (equal format-string notice)
                               (apply #'format-message format-string args)
                             (apply notify format-string args)))))
                (emacsvox--observe-copy original nil nil 'declined)))
             (saved (cdr outcome)))
        (when saved
          (let ((emacsvox-speak-messages nil))
            (if (stringp saved) (message notice saved)
              (message "Nothing copied")))
          (emacsvox--present-copy 're-builder saved))
        (car outcome)))))

(advice-add 'reb-copy :around #'emacsvox-re-builder--copy-around)

;;;  Speech-enable interactive commands.

(defvar emacsvox--message-presenter)
(defvar emacsvox-re-builder--opening nil)

(defun emacsvox-re-builder--count-p (arguments)
  "Recognise the count message from `reb-update-overlays' in ARGUMENTS."
  (equal (car arguments) "%s %smatch%s%s"))

(defun emacsvox--advice-re-builder-around (original)
  "Read the editor that ORIGINAL opens, ignoring intermediate match counts."
  (if (or (not (or (ems-interactive-p 're-builder) (ems-interactive-p 'regexp-builder)))
          (and (equal (buffer-name) reb-buffer) (reb-mode-buffer-p)))
      (funcall original)
    (let* ((emacsvox-re-builder--opening t)
           (outer (bound-and-true-p emacsvox--message-presenter))
           (emacsvox--message-presenter
            (lambda (args result)
              (or (emacsvox-re-builder--count-p args) (and outer (funcall outer args result))))))
      (prog1 (funcall original)
        (when (and (equal (buffer-name) reb-buffer) (reb-mode-buffer-p))
          (let ((emacsvox-aural-submission-module 're-builder)
                (emacsvox-aural-submission-facts '(:events (focus-entered))))
            (emacsvox-speak--present-physical-line
             nil (list (emacsvox-aural-compatibility-icon 'open-object))
             '(re-builder pattern))))))))

(advice-add 're-builder :around #'emacsvox--advice-re-builder-around)

(defun emacsvox--advice-reb-quit-after (&rest _)
  "speak."
  (when (ems-interactive-p 'reb-quit)
    (emacsvox-icon 'close-object)))

(advice-add 'reb-quit :after
            #'emacsvox--advice-reb-quit-after)

(declare-function emacsvox-speak--present-physical-line "emacsvox-speak"
                  (&optional arg compatibility-actions object hint lead-in))

(defun emacsvox-re-builder--match-mask (marks)
  "Recover literal expression offsets from the editor's quoted MARKS."
  (when marks
    (or (and (memq 'string (car marks)) (stringp reb-regexp)
             (= (+ 2 (length reb-regexp)) (cadr marks))
             (let ((text (copy-sequence reb-regexp)))
               (dolist (span (caddr marks))
                 (emacsvox-search--hide-span text (max 0 (1- (car span)))
                                             (min (length text) (1- (cdr span)))))
               (emacsvox-search--result-mask text)))
        t)))

(defun emacsvox-re-builder--present-match (start end private)
  "Present START through END and redact PRIVATE query text in records."
  (let ((emacsvox-show-point t)
        (emacsvox-speak--reading-transform-function
         (emacsvox-search--reading-filter (emacsvox-re-builder--match-mask private)))
        (emacsvox-aural-submission-module 're-builder)
        (emacsvox-aural-submission-occasion 'navigation)
        (emacsvox-aural-submission-facts '(:events (focus-entered)))
        (object (list 're-builder 'match start))
        (actions (list (emacsvox-aural-compatibility-icon 'large-movement))))
    (save-excursion
      (when (and (< start end) (= end (point)) (bolp)) (backward-char))
      (emacsvox-speak--present-physical-line nil actions object))))

(defun emacsvox-re-builder--show-around (original subexp &optional pause)
  "Follow a successful interactive match shown by ORIGINAL.
Next and previous request PAUSE for the chosen SUBEXP.  Automatic
updates also show a match, without requesting a pause."
  (if (not (and pause (or (ems-interactive-p 'reb-next-match)
                          (ems-interactive-p 'reb-prev-match))))
      (funcall original subexp pause)
    (let ((start (match-beginning subexp)) (end (match-end subexp))
          (target reb-target-buffer) (window reb-target-window))
      ;; RE Builder has already selected the target window.
      (when-let* ((editor (get-buffer reb-buffer)))
        (with-current-buffer editor (emacsvox-re-builder--check-overlays)))
      (prog1 (funcall original subexp pause)
        (when (and start end (window-live-p window)
                   (eq (window-buffer window) target)
                   (= (window-point window) end))
          (with-selected-window window
            (save-match-data
              (emacsvox-re-builder--present-match start end emacsvox-re-builder--marks))))))))

(advice-add 'reb-show-subexp :around #'emacsvox-re-builder--show-around)

(defun emacsvox--advice-reb-toggle-case-after (&rest _)
  "Speak."
  (when (ems-interactive-p 'reb-toggle-case)
    (with-current-buffer reb-target-buffer
      (emacsvox-icon (if case-fold-search 'on 'off)))))

(advice-add 'reb-toggle-case :after
            #'emacsvox--advice-reb-toggle-case-after)

(defun emacsvox-re-builder--step (original)
  "Repeat a boundary reported by ORIGINAL even with messages off.
Successful steps already have the position supplied by `reb-show-subexp'."
  (let ((command ems--interactive-fn-name))
    (if (not (memq command '(reb-prev-match reb-next-match)))
        (funcall original)
      (let* ((outer (bound-and-true-p emacsvox--message-presenter))
             missing
             (emacsvox--message-presenter
              (lambda (args result)
                (if (equal (car args) "No more matches")
                    (setq missing t)
                  (and outer (funcall outer args result))))))
        (prog1 (funcall original)
          (when (and missing (ems-interactive-p command))
            (emacsvox-aural-submit
             "No more matches" :module 're-builder :occasion 'navigation
             :facts '(:events (operation-failed)))))))))

(advice-add 'reb-next-match :around #'emacsvox-re-builder--step)
(advice-add 'reb-prev-match :around #'emacsvox-re-builder--step)

(defun emacsvox--advice-reb-enter-subexp-mode-after (&rest _)
  "speak."
  (when (ems-interactive-p 'reb-enter-subexp-mode)
    (emacsvox-icon 'open-object)))

(advice-add 'reb-enter-subexp-mode :after
            #'emacsvox--advice-reb-enter-subexp-mode-after)

(defun emacsvox--advice-reb-quit-subexp-mode-after (&rest _)
  "speak."
  (when (ems-interactive-p 'reb-quit-subexp-mode)
    (emacsvox-icon 'close-object)))

(advice-add 'reb-quit-subexp-mode :after
            #'emacsvox--advice-reb-quit-subexp-mode-after)

(defun emacsvox-re-builder--cue-matches (&rest _)
  "Keep match cues after typing, forcing an update or choosing a group."
  (when (buffer-live-p reb-target-buffer)
    (with-current-buffer reb-target-buffer
      (dolist (overlay reb-overlays)
        (overlay-put overlay 'auditory-icon 'item)))))

(advice-add 'reb-update-overlays :after #'emacsvox-re-builder--cue-matches)

(defun emacsvox--advice-reb-auto-update-around (original &rest arguments)
  "Read the count or first invalid expression after ORIGINAL edits with ARGUMENTS.
An incomplete expression can produce no message at all.  The last line
of Messages can belong to another command or include a repeat counter."
  (let* ((outer (bound-and-true-p emacsvox--message-presenter))
         (was-valid (string-empty-p reb-valid-string))
         count
         (emacsvox--message-presenter
          (lambda (args result)
            (if (emacsvox-re-builder--count-p args)
                (setq count result)
              (and outer (funcall outer args result))))))
    (prog1 (apply original arguments)
      (when-let* (((not emacsvox-re-builder--opening))
                  (text (if (string-empty-p reb-valid-string)
                            count
                          (and was-valid "Invalid regexp"))))
        (emacsvox-aural-submit
         (propertize text emacsvox-aural-object-property '(re-builder matches))
         :module 're-builder :occasion 'state-change
         :facts (if (string-empty-p reb-valid-string)
                    '(:events (state-changed))
                  '(:events (operation-failed)))
         :delivery-policy 'replaceable :replacement-key 'speaker
         :interruption-policy (if tts-stop-immediately 'lane 'none))))))

(advice-add 'reb-auto-update :around #'emacsvox--advice-reb-auto-update-around)

(provide 'emacsvox-re-builder)

;;; emacsvox-re-builder.el ends here

;;; emacsvox-calc.el --- Speech enable Calc   -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, calculator, accessibility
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
;; Read the top stack entry after an interactive calculation.  A keyboard
;; macro announces its final result once.  Use Calc's one-line notation
;; for expressions such as stacked fractions.
;;; Code:

;;  required modules
(require 'emacsvox-preamble)
(require 'emacsvox-input-protection)
(require 'calc)

;;; Speak Calc results

(defvar emacsvox-calc--running nil
  "Non-nil while the outer Calc command owns result feedback.")

(defun emacsvox-calc--stack-buffer ()
  "Return the stack Calc would use, without creating one."
  (unless calc-embedded-info
    (let ((buffer (cond ((derived-mode-p 'calc-mode) (current-buffer))
                        (calc-main-buffer calc-main-buffer)
                        (t (get-buffer "*Calculator*")))))
      (when (and (buffer-live-p buffer)
                 (with-current-buffer buffer (derived-mode-p 'calc-mode)))
        buffer))))

(defun emacsvox-calc--result ()
  "Read the whole top entry, including a vertically displayed expression."
  (save-excursion
    (calc-cursor-stack-index 1)
    (let* ((start (point))
           (end (progn (calc-cursor-stack-index 0) (1- (point))))
           (text (emacsvox-aural-source-substring start end)))
      ;; Calc uses this flat notation for the trail.  Keep the displayed
      ;; source when rearranging it could discard speech or privacy marks.
      (if (or (not (string-search "\n" text))
              (emacsvox-aural--marked-string-p text)
              (text-property-not-all 0 (length text) 'personality nil text)
              (text-property-not-all 0 (length text)
                                     emacsvox-aural-source-invisible-property nil text))
          text
        (condition-case nil
            (math-format-flat-expr (calc-top 1 'full) 0)
          (error text))))))

(defun emacsvox-calc--present (buffer icon)
  "Present the result in stack BUFFER with ICON."
  (with-current-buffer buffer
    (tts-with-punctuations 'all
      (emacsvox-aural-submit
       (if (zerop (calc-stack-size)) "Stack empty" (emacsvox-calc--result))
       :module 'calc :occasion 'inspection
       :interruption-policy (if tts-stop-immediately 'lane 'none)
       :compatibility-actions (list (emacsvox-aural-compatibility-icon icon))))))

(declare-function emacsvox-speak--destination "emacsvox-speak-status")

(defconst emacsvox-calc--window-commands
  '(calc full-calc calc-same-interface calc-quit calc-keypad calc-big-or-small))

(defun emacsvox-calc--window (original &rest args)
  "Report a Calc window selected or dismissed by ORIGINAL with ARGS."
  (let ((command ems--interactive-fn-name))
    (if (not (and (memq command emacsvox-calc--window-commands)
                  (ems-interactive-p command)))
        (apply original args)
      (let* ((from (window-buffer))
             (stack (emacsvox-calc--stack-buffer))
             (visible (and stack (get-buffer-window stack)))
             (emacsvox-speak-messages nil)
             (emacsvox-aural-submission-module 'calc))
        (prog1 (apply original args)
          (with-current-buffer (window-buffer)
            (let ((closed (and visible (not (get-buffer-window stack)))))
              (cond
               ((and (not (eq from (current-buffer))) (derived-mode-p 'calc-mode))
                (emacsvox-calc--present
                 (current-buffer) (if closed 'close-object 'open-object)))
               (closed (emacsvox-speak--destination 'close-object))
               ((and (not (eq from (current-buffer))) (derived-mode-p 'calc-keypad-mode))
                (emacsvox-speak--destination 'open-object))))))))))

;; The dispatcher calls the chosen command interactively, including Quit.
(dolist (command emacsvox-calc--window-commands)
  (advice-add command :around #'emacsvox-calc--window))

(defun emacsvox-calc--run (original args icon)
  "Run ORIGINAL with ARGS once and use ICON for its final stack change."
  (let* ((emacsvox-calc--running t)
         (buffer (and icon (emacsvox-calc--stack-buffer)))
         (tick (and buffer (buffer-chars-modified-tick buffer)))
         (emacsvox-speak-messages nil))
    (prog1 (apply original args)
      (when (and (buffer-live-p buffer)
                 (/= tick (buffer-chars-modified-tick buffer)))
        (emacsvox-calc--present buffer icon)))))

(defun emacsvox--advice-calc-call-last-kbd-macro-around (original &rest args)
  "Present the final result of an interactive Calc keyboard macro."
  (emacsvox-calc--run
   original args
   (and (not emacsvox-calc--running)
        (ems-interactive-p 'calc-call-last-kbd-macro) 'task-done)))

(with-eval-after-load 'calc-prog
  (advice-add 'calc-call-last-kbd-macro :around
              #'emacsvox--advice-calc-call-last-kbd-macro-around))

(defun emacsvox--advice-calc-do-around (original &rest args)
  "Read the stack changed by an interactive calculation."
  (let ((command ems--interactive-fn-name))
    (emacsvox-calc--run
     original args
     (and (not emacsvox-calc--running)
          (symbolp command)
          (or (memq command '(calcDigit-start quick-calc))
              (string-prefix-p "calc-" (symbol-name command)))
          'select-object))))

(advice-add 'calc-do :around #'emacsvox--advice-calc-do-around)

;;; Copies on the stack and in the trail

(defvar-local emacsvox-calc--marks nil
  "Speech marks keyed by the stack entry while Calc retains it.")

(defun emacsvox-calc--copy-marks (start end &optional previous)
  "Keep protection and mutes from START to END and any PREVIOUS result."
  (let ((private (emacsvox-aural--word-protection start end))
        (old (plist-get previous 'emacsvox-aural--password-source))
        (mute (plist-get previous 'personality)))
    (when (or (eq old 'concealed-text) (not private)) (setq private old))
    (while (and (< start end) (not mute))
      (when (or (emacsvox-aural-voice-inaudible-p (get-char-property start 'personality))
                (emacsvox-aural-voice-inaudible-p (get-text-property start 'personality)))
        (setq mute t))
      (setq start (next-char-property-change start end)))
    (append (and private (list 'emacsvox-aural--password-source private))
            (and mute '(personality inaudible)))))

(defun emacsvox-calc--mark (start end marks &optional string)
  "Apply MARKS to START through END in STRING or the current buffer."
  (with-silent-modifications
    (add-text-properties start end marks string)
    (emacsvox--overlay-nonsticky
     start end '(emacsvox-aural--password-source personality) string)))

(defun emacsvox-calc--format (original entry)
  "Restore marks for ENTRY when ORIGINAL redraws the stack."
  (let ((text (funcall original entry)))
    (if-let* ((marks (and emacsvox-calc--marks (gethash entry emacsvox-calc--marks)))
              (copy (copy-sequence text)))
        (progn (emacsvox-calc--mark 0 (length copy) marks copy) copy)
      text)))

(advice-add 'math-format-stack-value :around #'emacsvox-calc--format)

(defun emacsvox-calc--mark-entry (level marks)
  "Keep MARKS on the new stack entry at LEVEL across redraws."
  (unless emacsvox-calc--marks
    (setq emacsvox-calc--marks (make-hash-table :test #'eq :weakness 'key)))
  (puthash (calc-top level 'entry) marks emacsvox-calc--marks)
  ;; Macros render their new entries only at the end.
  (unless calc-executing-macro
    (save-excursion
      (calc-cursor-stack-index level)
      (let ((start (point)))
        (calc-cursor-stack-index (1- level))
        (emacsvox-calc--mark start (1- (point)) marks)))))

(defvar emacsvox-calc--copying nil
  "Order in which a stack command will push the values it reads.")
(defvar emacsvox-calc--copies nil
  "Speech marks of entries read by the current stack command.")
(defvar emacsvox-calc--macro-sources nil
  "Speech marks by original entry while a macro defers display updates.")
(defvar emacsvox-calc--answer-marks nil
  "Speech marks from the current input and the values being combined.")

(defun emacsvox-calc--group (count level)
  "Return marks for COUNT entries from LEVEL, deepest entry first."
  (let ((entries (nthcdr (+ calc-stack-top level -1) calc-stack)) group)
    (save-excursion
      (unless calc-executing-macro (calc-cursor-stack-index (1- level)))
      (dotimes (_ count)
        (let ((entry (pop entries)))
          (push (if calc-executing-macro
                    (or (and emacsvox-calc--marks (gethash entry emacsvox-calc--marks))
                        (cdr (assq entry emacsvox-calc--macro-sources)))
                  (let ((end (1- (point))))
                    (forward-line (- (nth 1 entry)))
                    (emacsvox-calc--copy-marks (point) end)))
                group))))
    group))

(defun emacsvox-calc--remember (&optional count level selection)
  "Capture marks for COUNT entries from LEVEL in Calc's list order."
  ;; A second read with SELECTION set to full only records undo data.
  (when (and emacsvox-calc--copying (null selection))
    (setq emacsvox-calc--copies
          (nconc emacsvox-calc--copies (emacsvox-calc--group (or count 1) (or level 1))))))

(defun emacsvox-calc--combine (count level)
  "Keep the strongest protection of COUNT operands from LEVEL."
  (let ((private (plist-get emacsvox-calc--answer-marks 'emacsvox-aural--password-source))
        (mute (plist-get emacsvox-calc--answer-marks 'personality)))
    (dolist (marks (emacsvox-calc--group count level))
      (let ((kind (plist-get marks 'emacsvox-aural--password-source)))
        (when (or (not private) (eq kind 'concealed-text)) (setq private kind)))
      (when (plist-get marks 'personality) (setq mute 'inaudible)))
    (append (and private (list 'emacsvox-aural--password-source private))
            (and mute '(personality inaudible)))))

(defun emacsvox-calc--calculate (original count prefix values &rest args)
  "Preserve the marks of COUNT operands in the VALUES recorded with PREFIX.
Leave invalid indices for ORIGINAL to report with ARGS."
  (let* ((level (or (car args) 1))
         (emacsvox-calc--answer-marks
          (if (and (derived-mode-p 'calc-mode) (integerp count) (> count 0)
                   (integerp level) (> level 0) (<= (+ count level -1) (calc-stack-size)))
              (emacsvox-calc--combine count level)
            emacsvox-calc--answer-marks)))
    (apply original count prefix values args)))

(advice-add 'calc-pop-push-record-list :around #'emacsvox-calc--calculate)

(defvar-local emacsvox-calc--undo-marks nil
  "Speech marks for lists of values retained by Calc's undo records.")

(defvar emacsvox-calc--macro-marks nil
  "Marks in the original stack before a Calc macro updates it.")

(defun emacsvox-calc--mark-trail (marks &optional start)
  "Apply MARKS to newly appended trail values, most recent first.
Stop at START if the macro wrote fewer lines than the stack contains."
  (when (buffer-live-p calc-trail-buffer)
    (with-current-buffer calc-trail-buffer
      (save-excursion
        (goto-char (point-max))
        (while (and marks (> (point) (or start (point-min))))
          (forward-line -1)
          (when-let* ((properties (pop marks)))
            (emacsvox-calc--mark (min (+ (point) 5) (pos-eol)) (pos-eol) properties)))))))

(defun emacsvox-calc--before-macro (original &rest args)
  "Remember the stack ORIGINAL will use for its undo records with ARGS."
  (if (or calc-executing-macro (< (prefix-numeric-value (cadr args)) 0)
          (not (derived-mode-p 'calc-mode)))
      (apply original args)
    ;; The macro's undo list includes Calc's insertion row.  Calc records
    ;; it after the stack changes, while the buffer still has its old text.
    (let* ((emacsvox-calc--macro-marks
            (let ((calc-stack-top 0))
              (nreverse (emacsvox-calc--group (length calc-stack) 1))))
           (emacsvox-calc--macro-sources
            (and (cl-some #'identity emacsvox-calc--macro-marks)
                 (cl-mapcar #'cons calc-stack emacsvox-calc--macro-marks)))
           (start (if (buffer-live-p calc-trail-buffer)
                      (with-current-buffer calc-trail-buffer (point-max)) 1)))
      (unwind-protect (apply original args)
        (when emacsvox-calc--marks
          (emacsvox-calc--mark-trail
           (mapcar (lambda (entry) (gethash entry emacsvox-calc--marks))
                   (nthcdr calc-stack-top calc-stack))
           start))))))

(with-eval-after-load 'calc-prog
  (advice-add 'calc-execute-kbd-macro :around #'emacsvox-calc--before-macro))

(defun emacsvox-calc--record-undo (record)
  "Remember the marks before Calc removes the entries in RECORD."
  (when (and (eq (car record) 'pop) (derived-mode-p 'calc-mode))
    (let* ((values (nth 2 record))
           (level (- (nth 1 record) calc-stack-top))
           (marks (if (> level 0)
                      (nreverse (emacsvox-calc--group (length values) level))
                    (take (length values) emacsvox-calc--macro-marks))))
      (when (cl-some #'identity marks)
        (unless emacsvox-calc--undo-marks
          (setq emacsvox-calc--undo-marks (make-hash-table :test #'eq :weakness 'key)))
        (puthash values marks emacsvox-calc--undo-marks)))))

(defun emacsvox-calc--undo-properties (values)
  "Return the marks of the undo VALUES still present.
Last Arguments removes Calc's insertion row from macro records."
  (when-let* ((marks (and emacsvox-calc--undo-marks
                          (gethash values emacsvox-calc--undo-marks))))
    (last marks (length values))))

(defun emacsvox-calc--restore (values &optional level _selections)
  "Protect the new entries after Calc pushes VALUES at LEVEL."
  (let ((marks
         (if (and emacsvox-calc--copies
                  (= (length values) (length emacsvox-calc--copies)))
             (prog1 (if (eq emacsvox-calc--copying 'reverse)
                        emacsvox-calc--copies (nreverse emacsvox-calc--copies))
               (setq emacsvox-calc--copies nil))
           (or (emacsvox-calc--undo-properties values)
               (and emacsvox-calc--answer-marks
                    (make-list (length values) emacsvox-calc--answer-marks))))))
    (cl-loop for properties in marks for index from (or level 1)
             when properties do (emacsvox-calc--mark-entry index properties))))

(advice-add 'calc-top-list :after #'emacsvox-calc--remember)
(advice-add 'calc-record-undo :before #'emacsvox-calc--record-undo)
(advice-add 'calc-push-list :after #'emacsvox-calc--restore)

(defun emacsvox-calc--record (&rest _)
  "Keep marks on the new trail line when Calc records a result."
  (when (and emacsvox-calc--answer-marks (not calc-executing-macro))
    (emacsvox-calc--mark-trail (list emacsvox-calc--answer-marks))))

(advice-add 'calc-record :after #'emacsvox-calc--record)

(defun emacsvox-calc--last-args (_count prefix values &rest _)
  "Protect the trail when Last Arguments records VALUES with PREFIX."
  (when (equal prefix "larg")
    (emacsvox-calc--mark-trail (emacsvox-calc--undo-properties values))))

(advice-add 'calc-pop-push-record-list :after #'emacsvox-calc--last-args)

(defun emacsvox-calc--duplicate (original count)
  "Keep marks on entries duplicated by ORIGINAL with COUNT."
  (let ((emacsvox-calc--copying 'normal) (emacsvox-calc--copies nil))
    (funcall original count)))

(defun emacsvox-calc--roll (original arg)
  "Keep marks when ORIGINAL rolls the stack or reverses it with zero ARG."
  (let ((emacsvox-calc--copying (if (eq arg 0) 'reverse 'normal))
        (emacsvox-calc--copies nil))
    (funcall original arg)))

(advice-add 'calc-enter :around #'emacsvox-calc--duplicate)
(with-eval-after-load 'calc-misc
  (dolist (command '(calc-roll-up calc-roll-down))
    (advice-add command :around #'emacsvox-calc--roll)))

(defun emacsvox-calc--trail-yank (original arg)
  "Preserve the selected trail value when ORIGINAL pushes it with ARG."
  (let ((emacsvox-calc--answer-marks
         (when-let* (((markerp calc-trail-pointer))
                     (trail (marker-buffer calc-trail-pointer)))
           (with-current-buffer trail
             (save-excursion
               (goto-char calc-trail-pointer)
               (when arg (forward-line (- (prefix-numeric-value arg))))
               (emacsvox-calc--copy-marks (min (+ 5 (pos-bol)) (pos-eol)) (pos-eol)))))))
    (funcall original arg)))

(with-eval-after-load 'calc-trail
  (advice-add 'calc-trail-yank :around #'emacsvox-calc--trail-yank))

(defvar calc-alg-entry-history)

(defun emacsvox-calc--entry (original &rest args)
  "Carry marked numbers and expressions entered through ORIGINAL with ARGS."
  (let* ((stack (emacsvox-calc--stack-buffer))
         (depth (1+ (minibuffer-depth)))
         (emacsvox-calc--answer-marks emacsvox-calc--answer-marks)
         history entered
         (minibuffer-exit-hook
          (cons
           (lambda ()
             (when (and (= (minibuffer-depth) depth)
                        (or (eq minibuffer-history-variable 'calc-alg-entry-history)
                            (eq (current-local-map) calc-digit-map)))
               (setq entered (minibuffer-contents-no-properties)
                     history minibuffer-history-variable
                     emacsvox-calc--answer-marks
                     (emacsvox-calc--copy-marks
                      (minibuffer-prompt-end) (point-max) emacsvox-calc--answer-marks))
               ;; Calc may print an expression using the value of $ before
               ;; it removes that operand from the stack.
               (when (and (buffer-live-p stack) (string-search "$" entered))
                 (with-current-buffer stack
                   (let ((used (or (bound-and-true-p calc-dollar-used) 0)))
                     (setq emacsvox-calc--answer-marks
                           (emacsvox-calc--combine
                            (if (> used 0) (min used (calc-stack-size)) (calc-stack-size)) 1)))))))
           minibuffer-exit-hook)))
    (prog1 (apply original args)
      (when (and emacsvox-calc--answer-marks history (boundp history)
                 (consp (symbol-value history)) (equal (car (symbol-value history)) entered))
        (setcar (symbol-value history)
                (emacsvox-calc--marked-copy entered emacsvox-calc--answer-marks))))))

(advice-add 'calcDigit-start :around #'emacsvox-calc--entry)
(with-eval-after-load 'calc-aent
  (advice-add 'calc-alg-entry :around #'emacsvox-calc--entry))

;;; Quick Calc

(defvar emacsvox--message-presenter)
(defvar calc-quick-calc-history)
(declare-function emacsvox--protect-logged-message "emacsvox-advice-messages" (text))

(defvar emacsvox-calc--quick-marks (make-hash-table :test #'eq :weakness 'key)
  "Marks on previous Quick Calc results available through the dollar key.")

(defun emacsvox-calc--marked-copy (text marks)
  "Return TEXT with MARKS on a private copy if needed."
  (if (not marks) text
    (let ((copy (copy-sequence text)))
      (emacsvox-calc--mark 0 (length copy) marks copy)
      copy)))

(defun emacsvox-calc--quick (original &rest args)
  "Read the short result of interactive Quick Calc after ORIGINAL with ARGS."
  (if (derived-mode-p 'calc-mode)
      ;; In Calc this command pushes an ordinary stack entry.
      (apply original args)
    (let* ((requested (ems-interactive-p 'quick-calc))
           (source (current-buffer)) (depth (1+ (minibuffer-depth)))
           (previous (gethash calc-quick-prev-results emacsvox-calc--quick-marks))
           (outer (bound-and-true-p emacsvox--message-presenter))
           (transform kill-transform-function)
           entered marks display answer start
           (minibuffer-exit-hook
            (cons (lambda ()
                    (when (and (= depth (minibuffer-depth))
                               (eq minibuffer-history-variable 'calc-quick-calc-history))
                      (setq entered (minibuffer-contents-no-properties)
                            marks (emacsvox-calc--copy-marks
                                   (minibuffer-prompt-end) (point-max)
                                   (and (string-search "$" entered) previous)))))
                  minibuffer-exit-hook))
           (emacsvox--message-presenter
            (lambda (arguments text)
              (if (not (and (< (minibuffer-depth) depth) (derived-mode-p 'calc-mode)
                            (equal (car arguments) "Result: %s")))
                  (and outer (funcall outer arguments text))
                (setq display (emacsvox-calc--marked-copy (cadr arguments) marks)
                      start (and (buffer-live-p source) (with-current-buffer source (point))))
                (when marks
                  (puthash calc-quick-prev-results marks emacsvox-calc--quick-marks)
                  (when (and entered (equal (car calc-quick-calc-history) entered))
                    (setcar calc-quick-calc-history
                            (emacsvox-calc--marked-copy entered marks)))
                  (when message-log-max
                    (emacsvox--protect-logged-message (concat "Result: " display))))
                t)))
           ;; Calc offers its short result to the kill ring after printing
           ;; a longer message.  A filter may change or decline the copy.
           (kill-transform-function
            (lambda (text)
              (let ((kill-transform-function transform))
                (when (and display (not answer))
                  (setq text (emacsvox-calc--marked-copy text marks)
                        answer text))
                (cond ((not transform) text)
                      ((not (and marks (eq text answer))) (funcall transform text))
                      (t (emacsvox--filter-kill
                          0 (length text) (lambda () (funcall transform text)) text)))))))
      (prog1 (apply original args)
        (when display
          (when (and (not answer) start (eq source (current-buffer)) (< start (point)))
            (when marks (emacsvox-calc--mark start (point) marks))
            (setq answer (emacsvox-aural-source-substring start (point))))
          (when requested
            (tts-with-punctuations 'all
              (emacsvox-aural-submit
               (or answer display) :module 'calc :occasion 'inspection
               :interruption-policy 'lane))))))))

(advice-add 'quick-calc :around #'emacsvox-calc--quick)

;;; Trail commands

(declare-function emacsvox-speak--present-physical-line "emacsvox-speak")

(defconst emacsvox-calc--trail-commands
  '(calc-trail-here calc-trail-display calc-trail-in calc-trail-out
    calc-trail-next calc-trail-previous calc-trail-first calc-trail-last
    calc-trail-forward calc-trail-backward calc-trail-isearch-forward
    calc-trail-isearch-backward calc-trail-marker calc-trail-kill))

(defun emacsvox-calc--trail-window ()
  "Return a window showing this stack's trail."
  (and (buffer-live-p calc-trail-buffer) (get-buffer-window calc-trail-buffer)))

(defun emacsvox-calc--trail-row (icon &optional cursor)
  "Read the selected trail line with ICON, using point for a CURSOR move."
  (when (buffer-live-p calc-trail-buffer)
    (with-current-buffer calc-trail-buffer
      (if (zerop (buffer-size))
          (emacsvox-icon icon)
        (save-excursion
          (unless cursor (goto-char calc-trail-pointer))
          (when (eobp) (forward-line -1))
          (let ((emacsvox-aural-submission-module 'calc))
            (tts-with-punctuations 'all
              (emacsvox-speak--present-physical-line
               nil (list (emacsvox-aural-compatibility-icon icon))))))))))

(defun emacsvox-calc--trail (original &rest args)
  "Report the actual trail change after ORIGINAL returns with ARGS."
  (let ((command ems--interactive-fn-name))
    (if (not (and (not emacsvox-calc--running)
                  (memq command emacsvox-calc--trail-commands)
                  (ems-interactive-p command)))
        (apply original args)
      (let ((window (selected-window))
            (visible (emacsvox-calc--trail-window))
            (old (and (markerp calc-trail-pointer) (marker-position calc-trail-pointer)))
            (tick (and (buffer-live-p calc-trail-buffer)
                       (buffer-chars-modified-tick calc-trail-buffer)))
            (emacsvox-calc--running t))
        (prog1 (apply original args)
          (pcase command
            ('calc-trail-display
             (let ((shown (emacsvox-calc--trail-window)))
               (unless (eq visible shown)
                 (emacsvox-icon (if shown 'open-object 'close-object)))))
            ('calc-trail-in
             (when (and (not (eq window (selected-window))) (derived-mode-p 'calc-trail-mode))
               (emacsvox-calc--trail-row 'select-object t)))
            ('calc-trail-out
             (when (and (not (eq window (selected-window))) (derived-mode-p 'calc-mode))
               (emacsvox-calc--present (current-buffer) 'select-object)))
            ((or 'calc-trail-marker 'calc-trail-kill)
             (when (and (buffer-live-p calc-trail-buffer)
                        (not (equal tick (buffer-chars-modified-tick calc-trail-buffer))))
               (emacsvox-calc--trail-row
                (if (eq command 'calc-trail-kill) 'delete-object 'modified-object))))
            (_
             (when (and (markerp calc-trail-pointer)
                        (marker-buffer calc-trail-pointer)
                        (or (eq command 'calc-trail-here)
                            (not (equal old (marker-position calc-trail-pointer)))))
               (emacsvox-calc--trail-row 'select-object)))))))))

(dolist (command emacsvox-calc--trail-commands)
  (advice-add command :around #'emacsvox-calc--trail))

(provide 'emacsvox-calc)

;;; emacsvox-calc.el ends here

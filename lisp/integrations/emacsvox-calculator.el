;;; emacsvox-calculator.el --- Extend calculator -*- lexical-binding: t; -*-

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

;; Speech enable desktop calculator 

;;; Code:

;;; Dependencies and declarations:

(require 'emacsvox-preamble)
(require 'emacsvox-advice-editing)
(require 'emacsvox-input-protection)
(require 'calculator)
(require 'register)

;;;   helpers 

(defun emacsvox-calculator-summarize ()
  "Summarize state of the calculator"
  (emacsvox-speak-line))

;;;   advice interactive commands 

(declare-function emacsvox-speak--destination "emacsvox-speak-status")
(defvar emacsvox--message-presenter)
(defvar emacsvox-calculator--opening nil
  "Non-nil until Calculator displays its first prompt.")

(defun emacsvox--advice-calculator-around (original &rest args)
  "Announce Calculator when ORIGINAL opens its window with ARGS.
In electric mode, wait for the original window to return before
announcing the destination."
  (if (not (ems-interactive-p 'calculator))
      (apply original args)
    (let* ((emacsvox-calculator--opening t)
           (electric (if calculator-restart-other-mode
                         (not calculator-electric-mode) calculator-electric-mode))
           (outer (bound-and-true-p emacsvox--message-presenter))
           (emacsvox--message-presenter
            (lambda (arguments text)
              (or (equal (car arguments) "Hit `?' For a quick help screen.")
                  (and outer (funcall outer arguments text))))))
      (prog1
          (let ((header-line-format nil))
            (if (not electric)
                (apply original args)
              (let ((reader (symbol-function 'emacsvox--read-key-prompt))
                    (emacsvox-aural-submission-delivery-policy 'ordered))
                (cl-letf (((symbol-function 'emacsvox--read-key-prompt)
                           (lambda (prompt)
                             (unless (and (not prompt) (eq calculator-buffer (current-buffer)))
                               (funcall reader prompt)))))
                  (apply original args)))))
        (when (and electric (not emacsvox-calculator--opening)
                   (not (buffer-live-p calculator-buffer)))
          (emacsvox-speak--destination 'close-object))))))

(advice-add
 'calculator :around #'emacsvox--advice-calculator-around
 '((name . emacsvox--advice-calculator-around)))

(declare-function emacsvox-post-self-insert-hook "emacsvox-speak-characters")

;;; Numeric conversions discard text properties.  A stack entry, saved
;;; slot or register has a stable identity even if two numbers are equal.

(defvar emacsvox-calculator--entries (make-hash-table :test #'eq :weakness 'key)
  "Speech marks retained while Calculator holds the matching entry.")

(defun emacsvox-calculator--combine (left right)
  "Combine protection and mutes from LEFT and RIGHT."
  (cond
   ((not left) right)
   ((not right) left)
   (t
    (let* ((property 'emacsvox-aural--password-source)
           (a (plist-get left property)) (b (plist-get right property))
           (kind (if (eq a 'concealed-text) a (or b a))))
      (append (and kind (list property kind))
              (and (or (plist-get left 'personality) (plist-get right 'personality))
                   '(personality inaudible)))))))

(defun emacsvox-calculator--marks (text)
  "Extract only the protection and explicit mute of TEXT."
  (when text
    (append
     (when (emacsvox-aural--marked-string-p text)
       (list 'emacsvox-aural--password-source (emacsvox-aural--printed-mask text t)))
     (when (cl-loop for (_ _ props) in (object-intervals text)
                    for voice = (plist-get props 'personality)
                    for mirror = (plist-get props 'emacsvox--overlay-personality)
                    thereis (or (emacsvox-aural-voice-inaudible-p voice)
                                (and (consp mirror) (equal (car mirror) voice)
                                     (emacsvox-aural-voice-inaudible-p (cdr mirror)))))
       '(personality inaudible)))))

(defun emacsvox-calculator--marked (text marks)
  "Return TEXT with MARKS, leaving the original string alone."
  (if (not (and text marks)) text
    (let ((copy (copy-sequence text)))
      (add-text-properties 0 (length copy) marks copy)
      (emacsvox--overlay-nonsticky
       0 (length copy) '(personality emacsvox-aural--password-source) copy)
      copy)))

(defun emacsvox-calculator--collect (entries &optional until)
  "Combine marks on ENTRIES up to the shared tail UNTIL."
  (let (marks)
    (while (and entries (not (eq entries until)))
      (setq marks (emacsvox-calculator--combine marks (gethash entries emacsvox-calculator--entries))
            entries (cdr entries)))
    marks))

(defun emacsvox-calculator--push (original)
  "Retain input marks when ORIGINAL converts the typed value to a number."
  (let ((marks (emacsvox-calculator--marks calculator-curnum)))
    ;; An overlay added since the last redraw is absent from the number.
    (when (eq calculator-buffer (current-buffer))
      (let* ((end (point-max))
             (start (if calculator-curnum
                        (max (point-min) (- end (length calculator-curnum) 1))
                      (point-min)))
             (display (emacsvox-calculator--marks (emacsvox-aural-source-substring start end))))
        (cond
         (calculator-curnum (setq marks (emacsvox-calculator--combine marks display)))
         ((and display calculator-stack (not (emacsvox-calculator--collect calculator-stack)))
          (puthash calculator-stack display emacsvox-calculator--entries)))))
    (prog1 (funcall original)
      (when (and marks calculator-stack)
        (puthash calculator-stack marks emacsvox-calculator--entries)))))

(advice-add 'calculator-push-curnum :around #'emacsvox-calculator--push)

(defun emacsvox-calculator--reduce (original precedence)
  "Protect the value ORIGINAL derives from operands at PRECEDENCE."
  (let* ((last calculator-last-opXY)
         (result (funcall original precedence)))
    (when result
      (let ((marks (emacsvox-calculator--collect calculator-stack (cdr result))))
        (pcase (and (consp (car calculator-stack)) (cadar calculator-stack))
          ((or 'avg 'tot)
           (setq marks (emacsvox-calculator--combine
                        marks (emacsvox-calculator--collect calculator-saved-list))))
          ((or 'repR 'repL)
           (setq marks (emacsvox-calculator--combine
                        marks (gethash last emacsvox-calculator--entries)))))
        (when marks
          (puthash result marks emacsvox-calculator--entries)
          (when (and calculator-last-opXY (not (eq last calculator-last-opXY)))
            (puthash calculator-last-opXY marks emacsvox-calculator--entries)))))
    result))

(advice-add 'calculator-reduce-stack-once :around #'emacsvox-calculator--reduce)

(defvar emacsvox-calculator--incoming nil
  "Marks supplied by the current paste or register recall.")

(defun emacsvox-calculator--input (original &rest args)
  "Capture speech marks when ORIGINAL pastes a single number with ARGS."
  (let ((emacsvox-calculator--incoming nil)
        (convert (symbol-function 'calculator-string-to-number)))
    (cl-letf (((symbol-function 'calculator-string-to-number)
               (lambda (text)
                 (setq emacsvox-calculator--incoming (emacsvox-calculator--marks text))
                 (funcall convert text))))
      (apply original args))))

(advice-add 'calculator-paste :around #'emacsvox-calculator--input)

(defvar emacsvox-calculator--recalling nil
  "Non-nil while Calculator selects a saved value.")

(defun emacsvox-calculator--recall (original &rest args)
  "Distinguish ORIGINAL selecting a saved number from computing an equal number.
Pass ARGS through unchanged."
  (let ((emacsvox-calculator--recalling t)) (apply original args)))

(advice-add 'calculator-saved-move :around #'emacsvox-calculator--recall)
(advice-add 'calculator-clear :around #'emacsvox-calculator--recall)

(defun emacsvox-calculator--display ()
  "Restore marks before Calculator combines the formatted stack and input."
  (when calculator-curnum
    (setq calculator-curnum
          (emacsvox-calculator--marked
           calculator-curnum (or emacsvox-calculator--incoming
                                 (emacsvox-calculator--marks calculator-curnum)))))
  (when (and calculator-stack calculator-display-fragile
             (or calculator-add-saved emacsvox-calculator--recalling))
    (when-let* ((slot (nthcdr calculator-saved-ptr calculator-saved-list))
                (source (if calculator-add-saved calculator-stack slot))
                (marks (gethash source emacsvox-calculator--entries)))
      (puthash (if calculator-add-saved slot calculator-stack)
               marks emacsvox-calculator--entries)))
  (when-let* ((marks (and calculator-stack-display
                          (emacsvox-calculator--collect calculator-stack))))
    (setcdr calculator-stack-display
            (emacsvox-calculator--marked (cdr calculator-stack-display) marks))))

(advice-add 'calculator-get-display :before #'emacsvox-calculator--display)

(defun emacsvox-calculator--value ()
  "Read the formatted expression without the prompt and cursor."
  (let ((text (string-trim-right (concat (cdr calculator-stack-display) calculator-curnum))))
    (unless (string-empty-p text)
      (save-excursion
        (goto-char (point-max))
        (when (memq (char-before) '(?_ ??)) (backward-char))
        (skip-chars-backward " ")
        (let ((start (- (point) (length text))))
          (if (and (>= start (point-min))
                   (equal text (buffer-substring-no-properties start (point))))
              (emacsvox-aural-source-substring start (point))
            ;; Calculator clips the left side of long numbers to fit the window.
            (emacsvox--filter-kill (point-min) (point) (lambda () text))))))))

(defun emacsvox-calculator--present (icon &optional label)
  "Read the current expression once with ICON and optional LABEL."
  (let* ((value (emacsvox-calculator--value))
         (text (if (and label value) (concat label "  " value) (or label value))))
    (if text
        (tts-with-punctuations 'all
          (emacsvox-aural-submit
           text :module 'calculator :occasion 'inspection
           :compatibility-actions (when icon (list (emacsvox-aural-compatibility-icon icon)))
           :interruption-policy 'lane
           :delivery-policy (when calculator-electric-mode 'ordered)))
      (when icon (emacsvox-icon icon)))))

(defun emacsvox-calculator--type (target original args)
  "Echo input accepted by ORIGINAL with ARGS, or the result of TARGET."
  (let ((tick (buffer-chars-modified-tick)) (stack calculator-stack))
    (prog1 (apply original args)
      (when (and (eq calculator-buffer (current-buffer))
                 (/= tick (buffer-chars-modified-tick)))
        (cond
         ((or (eq target 'calculator-close-paren)
              (and (eq target 'calculator-op-or-exp) (not calculator-curnum)
                   stack (<= (length calculator-stack) (length stack))))
          (emacsvox-calculator--present 'select-object))
         (t
          ;; Calculator rewrites the whole read-only display.  Point can
          ;; move backwards, or stay still when a digit replaces zero.
          (save-excursion
            (skip-chars-backward " ")
            (when (> (point) (point-min))
              (let ((last-command-event (char-before)) (buffer-read-only nil))
                (emacsvox-post-self-insert-hook))))))))))

(defmacro emacsvox-calculator--define-insertion-advice (target)
  "Define direct around advice that speaks text inserted by TARGET."
  (let ((function
         (intern (format "emacsvox--advice-%s-around" target))))
    `(progn
       (defun ,function (orig-fun &rest args)
         ,(format "Speak text inserted by `%s'." target)
         (if (ems-interactive-p ',target)
             (emacsvox-calculator--type ',target orig-fun args)
           (apply orig-fun args)))
       (advice-add
        ',target :around #',function
        '((name . ,function))))))

(dolist
    (target
     '(calculator-digit
       calculator-decimal
       calculator-exp
       calculator-op-or-exp
       calculator-open-paren
       calculator-close-paren))
  (eval `(emacsvox-calculator--define-insertion-advice ,target)))

(defun emacsvox-calculator--operate (target icon original args)
  "Present the result of TARGET with ICON when ORIGINAL accepts ARGS."
  (let ((tick (and (eq calculator-buffer (current-buffer)) (buffer-chars-modified-tick)))
        (stack calculator-stack) (input calculator-curnum)
        (index calculator-saved-ptr)
        ;; A save or deletion in the middle can change the list in place.
        (size (and (memq target '(calculator-save-on-list calculator-clear calculator-clear-saved))
                   (length calculator-saved-list))))
    (prog1 (apply original args)
      (when (and tick (eq calculator-buffer (current-buffer))
                 (/= tick (buffer-chars-modified-tick))
                 (pcase target
                   ((or 'calculator-save-on-list 'calculator-clear-saved)
                    (/= size (length calculator-saved-list)))
                   ((or 'calculator-clear 'calculator-saved-up 'calculator-saved-down
                        'calculator-saved-move)
                    (or (not (equal input calculator-curnum))
                        (not (equal stack calculator-stack))
                        (/= index calculator-saved-ptr)
                        (and size (/= size (length calculator-saved-list)))))
                   (_ t)))
        (emacsvox-calculator--present icon)))))

(defmacro emacsvox-calculator--define-selection-advice (target icon)
  "Announce the result of TARGET with ICON."
  (let ((function (intern (format "emacsvox--advice-%s-around" target))))
    `(progn
       (defun ,function (orig-fun &rest args)
         ,(format "Summarize the calculator after `%s'." target)
         (if (ems-interactive-p ',target)
             (emacsvox-calculator--operate ',target ',icon orig-fun args)
           (apply orig-fun args)))
       (advice-add ',target :around #',function '((name . ,function))))))

(dolist (spec '((calculator-op select-object)
                (calculator-enter select-object)
                (calculator-saved-up select-object)
                (calculator-saved-down select-object)
                (calculator-saved-move select-object)
                (calculator-save-on-list save-object)
                (calculator-clear-saved delete-object)
                (calculator-clear delete-object)
                (calculator-paste yank-object)
                (calculator-get-register yank-object)))
  (eval `(emacsvox-calculator--define-selection-advice ,@spec)))

(defun emacsvox-calculator--register-message (args)
  "Keep speech marks on the new register entry and its message in ARGS."
  (if (not (equal (car args) "[%c] := %S")) args
    (let* ((entry (assq (cadr args) calculator-registers))
           (marks (and (numberp (cdr entry))
                       (gethash calculator-stack emacsvox-calculator--entries))))
      (when entry
        (if marks (puthash entry marks emacsvox-calculator--entries)
          (remhash entry emacsvox-calculator--entries)))
      (cons (emacsvox-calculator--marked (car args) marks) (cdr args)))))

(advice-add 'calculator-message :filter-args #'emacsvox-calculator--register-message)

(defun emacsvox--advice-calculator-set-register-around (original register)
  "Announce the number ORIGINAL actually stored in REGISTER."
  (let* ((requested (ems-interactive-p 'calculator-set-register))
         (outer (bound-and-true-p emacsvox--message-presenter))
         (emacsvox--message-presenter
          (lambda (args text)
            (or (equal (car args) "[%c] := %S") (and outer (funcall outer args text))))))
    (prog1 (funcall original register)
      (when (and requested (eq calculator-buffer (current-buffer))
                 (numberp (cdr (assq register calculator-registers))))
        (emacsvox-calculator--present
         'save-object (format "Register %s" (single-key-description register)))))))

(advice-add 'calculator-set-register :around #'emacsvox--advice-calculator-set-register-around)

(defun emacsvox-calculator--register-input (original register)
  "Restore marks on the number ORIGINAL retrieves from REGISTER."
  (let ((emacsvox-calculator--incoming
         (gethash (assq register calculator-registers) emacsvox-calculator--entries)))
    (funcall original register)))

(advice-add 'calculator-get-register :around #'emacsvox-calculator--register-input)

(defun emacsvox-calculator--preview (original prompt)
  "Keep Calculator's register marks while ORIGINAL reads a key with PROMPT."
  (let* ((reader register--read-with-preview-function)
         (register--read-with-preview-function
          (lambda (&rest args)
            (let* ((preview register-preview-function)
                   (register-preview-function
                    (lambda (entry)
                      (emacsvox-calculator--marked
                       (funcall preview entry) (gethash entry emacsvox-calculator--entries)))))
              (apply reader args)))))
    (funcall original prompt)))

(advice-add 'calculator-register-read-with-preview :around #'emacsvox-calculator--preview)

(defun emacsvox-calculator--removed (before number)
  "Identify the digit or stack entry removed from BEFORE.
NUMBER is the input that was still being typed."
  (when before
    (let* ((previous (replace-regexp-in-string " \\[[0-9/]+\\]\\'" "" before))
           (after (emacsvox-calculator--value))
           (removed (cond
                     ((and number (not (string-empty-p previous)))
                      (substring previous -1))
                     ((and after (string-prefix-p (concat after " ") previous))
                      (substring previous (1+ (length after))))
                     (t previous))))
      (emacsvox--deletion-text (emacsvox-aural--mask-passwords removed)))))

(defun emacsvox--advice-calculator-backspace-around (original &rest args)
  "Report only a digit or stack entry actually removed by ORIGINAL with ARGS."
  (if (not (ems-interactive-p 'calculator-backspace))
      (apply original args)
    (let ((number calculator-curnum) (stack calculator-stack)
          (before (and (eq calculator-buffer (current-buffer))
                       (emacsvox-calculator--value))))
      (prog1 (apply original args)
        (when (and (eq calculator-buffer (current-buffer))
                   (or (not (equal number calculator-curnum))
                       (not (eq stack calculator-stack))))
          (if-let* ((text (emacsvox-calculator--removed before number)))
              (emacsvox-aural-submit
               text :module 'calculator :occasion 'edit :facts '(:edit-operation deletion)
               :interruption-policy 'lane :delivery-policy (when calculator-electric-mode 'ordered))
            (emacsvox-speak-edit-operation 'deletion)))))))

(advice-add
 'calculator-backspace :around
 #'emacsvox--advice-calculator-backspace-around
 '((name . emacsvox--advice-calculator-backspace-around)))

(defun emacsvox--advice-calculator-copy-around (original &rest arguments)
  "Present the number ORIGINAL copied, using its actual display format."
  (if (not (eq ems--interactive-fn-name 'calculator-copy))
      (apply original arguments)
    (pcase-let ((`(,result . ,saved)
                 (emacsvox--observe-copy original arguments t 'declined)))
      (when (and (ems-interactive-p 'calculator-copy) saved)
        (emacsvox--present-copy 'calculator saved))
      result)))

(advice-add
 'calculator-copy :around #'emacsvox--advice-calculator-copy-around
 '((name . emacsvox--advice-calculator-copy-around)))

(defun emacsvox--advice-calculator-quit-around (original &rest args)
  "Report a Calculator buffer actually dismissed by ORIGINAL with ARGS."
  (let ((command ems--interactive-fn-name))
    (if (not (and (memq command '(calculator-quit calculator-save-and-quit))
                  (ems-interactive-p command)))
        (apply original args)
      (let ((buffer (and (buffer-live-p calculator-buffer) calculator-buffer)))
        (prog1 (let ((emacsvox-speak-messages nil)) (apply original args))
          (when (and buffer (not (buffer-live-p buffer))
                     (not calculator-electric-mode))
            (emacsvox-speak--destination 'close-object)))))))

(advice-add 'calculator-quit :around #'emacsvox--advice-calculator-quit-around)

(defconst emacsvox-calculator--settings
  '(calculator-radix-mode calculator-radix-input-mode calculator-radix-output-mode
    calculator-dec/deg-mode calculator-rotate-displayer calculator-rotate-displayer-back
    calculator-displayer-prev calculator-displayer-next)
  "Commands that change the interpretation or presentation of numbers.")

(defun emacsvox-calculator--base (radix)
  "Return the spoken name of RADIX."
  (pcase radix ('bin "Binary") ('oct "Octal") ('hex "Hexadecimal") (_ "Decimal")))

(defun emacsvox-calculator--settings-state ()
  "Capture Calculator's display settings before and after a command."
  (list calculator-input-radix calculator-output-radix calculator-deg
        (car calculator-displayers) calculator-number-digits calculator-eng-extra
        calculator-radix-grouping-mode calculator-radix-grouping-digits))

(defun emacsvox-calculator--setting (target old)
  "Describe the setting changed by TARGET from OLD."
  (pcase target
    ('calculator-radix-input-mode
     (concat "Input " (emacsvox-calculator--base calculator-input-radix)))
    ('calculator-radix-output-mode
     (concat "Output " (emacsvox-calculator--base calculator-output-radix)))
    ('calculator-radix-mode (emacsvox-calculator--base calculator-output-radix))
    ('calculator-dec/deg-mode
     (cond ((or (nth 0 old) (nth 1 old)) "Decimal")
           (calculator-deg "Degrees")
           (t "Radians")))
    ((or 'calculator-rotate-displayer 'calculator-rotate-displayer-back)
     (cond ((not calculator-output-radix)
            (if (eq (caar calculator-displayers) 'calculator-eng-display)
                "Engineering notation" (cadar calculator-displayers)))
           (calculator-radix-grouping-mode "Digit grouping on")
           (t "Digit grouping off")))
    (_ (cond (calculator-output-radix
              (format "%d digits per group" calculator-radix-grouping-digits))
             ((/= calculator-number-digits (nth 4 old))
              (format "%d decimal %s" calculator-number-digits
                      (if (= calculator-number-digits 1) "place" "places")))))))

(defun emacsvox-calculator--setting-around (original &rest args)
  "Describe the final display once after ORIGINAL changes a setting with ARGS."
  (let ((command ems--interactive-fn-name))
    (if (not (and (memq command emacsvox-calculator--settings)
                  (ems-interactive-p command)))
        (apply original args)
      (let* ((before (emacsvox-calculator--settings-state))
             (outer (bound-and-true-p emacsvox--message-presenter))
             (emacsvox--message-presenter
              (lambda (arguments text)
                (or (member (car arguments) '("Using %s." "Digit grouping mode %s."))
                    (and outer (funcall outer arguments text))))))
        (prog1 (apply original args)
          (when (and (eq calculator-buffer (current-buffer))
                     (not (equal before (emacsvox-calculator--settings-state))))
            (emacsvox-calculator--present nil (emacsvox-calculator--setting command before))))))))

(dolist (command emacsvox-calculator--settings)
  (advice-add command :around #'emacsvox-calculator--setting-around))

(defun emacsvox--advice-calculator-update-display-after (&rest _)
  "Announce the first display and leave calculation updates to their commands."
  (when (and emacsvox-calculator--opening (eq calculator-buffer (current-buffer)))
    (setq emacsvox-calculator--opening nil)
    (emacsvox-aural-submit
     "Welcome to the pocket calculator." :module 'calculator :occasion 'navigation
     :compatibility-actions (list (emacsvox-aural-compatibility-icon 'open-object))
     :delivery-policy 'ordered :interruption-policy 'lane)))

(advice-add
 'calculator-update-display :after
 #'emacsvox--advice-calculator-update-display-after
 '((name . emacsvox--advice-calculator-update-display-after)))

;;;   keys 
(cl-declaim (special calculator-mode-map))
(when (boundp 'calculator-mode-map)
  (define-key calculator-mode-map "k" 'calculator-copy)
  (define-key calculator-mode-map "p" 'calculator-paste)
  (define-key calculator-mode-map "\d" 'calculator-backspace)
  )

(provide 'emacsvox-calculator)

;;; emacsvox-calculator.el ends here

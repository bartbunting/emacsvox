;;; emacsvox-elpy.el --- Speech-enable ELPY -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2007, 2011, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop elpy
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
;; ELPY ==  Emacs Lisp Python IDE
;; Speech-enables all aspects of elpy.

;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-python)

(declare-function emacsvox-speak--destination-text "emacsvox-speak-status" ())
(declare-function emacsvox--navigate-diagnostic "emacsvox-advice-messages")
(declare-function emacsvox--protect-symbol-copies "emacsvox-advice-completion")
(defvar emacsvox--message-presenter)
(defvar python-dotty-syntax-table)

;;;  Advice Interactive Commands:

(defconst emacsvox-elpy--submission-targets
  '(elpy-shell-send-statement-and-step elpy-shell-send-region-or-buffer)
  "Commands that can return without sending any Python input.")

(defconst emacsvox-elpy--step-targets
  '(elpy-shell-send-statement-and-step elpy-shell-send-top-statement-and-step
    elpy-shell-send-group-and-step elpy-shell-send-codecell-and-step
    elpy-shell-send-region-or-buffer-and-step)
  "Entry points that identify a source region before echoing the code.")

(defvar emacsvox-elpy--source nil
  "Source buffer and bounds while Elpy prepares a shell submission.")

(defconst emacsvox-elpy--started-targets
  (append '(elpy-check elpy-rgrep-symbol)
          emacsvox-elpy--submission-targets)
  "Elpy commands that start checking, searching, or code execution.")

(defconst emacsvox-elpy--completed-targets
  '(elpy-autopep8-fix-code
    elpy-set-project-root elpy-set-project-variable elpy-set-test-runner
    elpy-use-cpython elpy-use-ipython
    elpy-importmagic-add-import elpy-importmagic-fixup)
  "Elpy commands whose synchronous operation has completed.")

(defconst emacsvox-elpy--destination-targets
  '(elpy-config elpy-shell-switch-to-buffer elpy-shell-switch-to-shell
    elpy-shell-switch-to-buffer-in-current-window
    elpy-shell-switch-to-shell-in-current-window
    elpy-find-file)
  "Elpy commands that select a different buffer or interface.")

(defconst emacsvox-elpy--task-targets
  (append emacsvox-elpy--started-targets emacsvox-elpy--completed-targets)
  "Elpy operation commands, retained for compatibility with integrations.")

(defun emacsvox-elpy--submit-text
    (text facts occasion &optional icon)
  "Submit Elpy TEXT under FACTS and OCCASION with optional ICON."
  (emacsvox-aural-submit
   text
   :facts facts
   :module 'python
   :occasion occasion
   :compatibility-actions
   (when icon
     (list (emacsvox-aural-compatibility-icon icon)))))

(defun emacsvox-elpy--submit-message
    (text facts occasion &optional icon)
  "Display and natively present Elpy TEXT."
  (let ((emacsvox-speak-messages nil))
    (message "%s" text))
  (emacsvox-elpy--submit-text text facts occasion icon))

(defun emacsvox-elpy--present-operation (target outcome)
  "Present Elpy operation TARGET with OUTCOME and current buffer context."
  (emacsvox-elpy--submit-text
   (emacsvox-aural--spoken-buffer-name nil 'voice-lighten-medium)
   (emacsvox-python--operation-facts target outcome)
   'state-change))

(defun emacsvox-elpy--submit (target original &rest args)
  "Confirm interactive TARGET only if ORIGINAL with ARGS sent code."
  (let ((emacsvox-elpy--source
         (if (and (eq target 'elpy-shell-send-statement-and-step)
                  (eq (car emacsvox-elpy--source) (current-buffer)))
             emacsvox-elpy--source
           (list (current-buffer)))))
    (if (not (and (memq target emacsvox-elpy--submission-targets)
                  (ems-interactive-p target)))
        (apply original args)
      (let ((send (symbol-function 'python-shell-send-string)) sent)
        (cl-letf (((symbol-function 'python-shell-send-string)
                   (lambda (code &rest options)
                     (prog1 (apply send code options)
                       (when (and (eq (current-buffer) (car emacsvox-elpy--source))
                                  (not (string-blank-p code)))
                         (setq sent t))))))
          (prog1 (apply original args)
            (when sent (emacsvox-elpy--present-operation target 'started))))))))

(defun emacsvox-elpy--echo-line (line end)
  "Keep marks from point through END on matching code in LINE."
  (let* ((body (string-trim line))
         (source (buffer-substring-no-properties (point) end))
         (offset (and (not (string-empty-p body))
                      (equal (string-trim source) body)
                      (string-search body source))))
    (if (not offset) line
      (let ((beg (+ (point) offset))
            (prefix (string-search body line)))
        (concat (substring line 0 prefix)
                (emacsvox-python--status-copy body beg (+ beg (length body)))
                (substring line (+ prefix (length body))))))))

(defun emacsvox-elpy--echo (original code &rest options)
  "Protect only the copy of CODE that ORIGINAL echoes with OPTIONS.
Python pads code to keep traceback line numbers.  Match the lines before
Elpy dedents, abbreviates and inserts continuation prompts."
  (when (and (eq (car emacsvox-elpy--source) (current-buffer))
             (cdr emacsvox-elpy--source))
    (pcase-let ((`(,_ ,start ,end) emacsvox-elpy--source))
      (save-excursion
        (save-match-data
          (goto-char start)
          (let* ((lines (split-string code "\n"))
                 (tail (nthcdr (1- (line-number-at-pos)) lines)))
            ;; A wrapper on the first line cannot replace a padding line.
            (when (and (eq tail lines) (equal (car tail) "if True:")
                       (not (looking-at-p "if True:$")))
              (setq tail (cdr tail)))
            (while (and tail (< (point) end))
              (setcar tail (emacsvox-elpy--echo-line (car tail) (min end (pos-eol))))
              (forward-line 1)
              (setq tail (cdr tail)))
            (setq code (string-join lines "\n")))))))
  (apply original code options))

(defun emacsvox-elpy--quote-input (original start end)
  "Keep source marks on the first line ORIGINAL quotes from START to END."
  (let ((source (current-buffer)) (notify (symbol-function 'message))
        ;; For a whole buffer Python reports the actual first line, skipping
        ;; leading newlines.  Leave Elpy's preliminary echo on screen.
        (whole (and (not (use-region-p))
                    (memq ems--interactive-fn-name
                          '(elpy-shell-send-region-or-buffer-and-step
                            elpy-shell-send-buffer-and-step))))
        (nested (equal (cdr emacsvox-elpy--source) (list start end))))
    (when (eq (car emacsvox-elpy--source) source)
      ;; Python widens before sending the whole buffer.
      (setcdr emacsvox-elpy--source
              (if whole
                  (save-restriction (widen) (list (point-min) (point-max)))
                (list start end))))
    (cl-letf (((symbol-function 'message)
               (lambda (control &rest values)
                 (if (not (and (eq source (current-buffer))
                               (member control '("Sent: %s" "Sent: %s..."))
                               (stringp (car values))))
                     (apply notify control values)
                   (let ((emacsvox-speak-messages
                          (and (not whole) (not nested) emacsvox-speak-messages)))
                     (save-excursion
                       (goto-char start)
                       (skip-chars-forward " \t\r" (min end (pos-eol)))
                       (let ((limit (min end (+ (point) (length (car values))))))
                         (funcall notify control
                                  (emacsvox-python--status-copy
                                   (car values) (point) limit)))))))))
      (funcall original start end))))

(cl-loop
 for target in emacsvox-elpy--task-targets
 for advice-function =
 (intern (format "emacsvox--advice-%s-after" target))
 unless (memq target emacsvox-elpy--submission-targets)
 do
 (eval
  `(defun ,advice-function (&rest _)
     ,(format "Present the result of `%s'." target)
     (when (ems-interactive-p ',target)
       (emacsvox-elpy--present-operation
        ',target
        ,(if (memq target emacsvox-elpy--started-targets)
             ''started
           ''completed))))))

(cl-loop
 for target in emacsvox-elpy--destination-targets
 for advice-function =
 (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(defun ,advice-function (&rest _)
     ,(format "Present the destination selected by `%s'." target)
     (when (ems-interactive-p ',target)
       (emacsvox-elpy--submit-text
        (emacsvox-speak--destination-text)
        '(:role code-construct
          :events (focus-entered)
          :syntax-role destination)
        'navigation 'open-object)))))

(defun emacsvox--advice-elpy-enable-after (&rest _)
  "Report enabling Elpy."
  (when (ems-interactive-p 'elpy-enable)
    (emacsvox-elpy--submit-message
     "Enabled Elpy"
     '(:role code-operation
       :events (state-changed)
       :code-operation-kind elpy-enable)
     'state-change 'on)))

(defun emacsvox--advice-elpy-disable-after (&rest _)
  "Report disabling Elpy."
  (when (ems-interactive-p 'elpy-disable)
    (emacsvox-elpy--submit-message
     "Disabled Elpy"
     '(:role code-operation
       :events (state-changed)
       :code-operation-kind elpy-disable)
     'state-change 'off)))

(defun emacsvox-elpy--identifier ()
  "Keep the speech marks on the dotted name Elpy looks up at point."
  (with-syntax-table python-dotty-syntax-table
    (when-let* ((range (bounds-of-thing-at-point 'symbol)))
      (emacsvox--protect-choice-text
       (buffer-substring-no-properties (car range) (cdr range))
       (car range) (cdr range)))))

(defun emacsvox-elpy--documentation (original &rest args)
  "Keep marks on the name in the Help window shown by ORIGINAL with ARGS."
  (if (not (ems-interactive-p 'elpy-doc))
      (apply original args)
    (let ((doc (symbol-function 'elpy-rpc-get-docstring))
          (pydoc (symbol-function 'elpy-rpc-get-pydoc-documentation))
          name)
      ;; Elpy can retry from the enclosing call, then prompt for a name.
      (cl-letf (((symbol-function 'elpy-rpc-get-docstring)
                 (lambda (&rest options)
                   (setq name (emacsvox-elpy--identifier))
                   (apply doc options)))
                ((symbol-function 'elpy-rpc-get-pydoc-documentation)
                 (lambda (input &rest options)
                   (let ((source (emacsvox-elpy--identifier)))
                     (setq name
                           (if (and (equal input source)
                                    (not (emacsvox-aural--marked-string-p input)))
                               source input)))
                   (apply pydoc input options))))
        (prog1 (apply original args)
          (when-let* ((window (get-buffer-window "*Python Doc*")))
            (let ((selected (eq window (selected-window))))
              (with-selected-window window
                (when (stringp name)
                  (emacsvox--protect-symbol-copies name (point-min) (point-max))
                  (when-let* ((leaf (car (last (split-string name "\\." t))))
                              ((not (equal name leaf))))
                    (emacsvox--protect-symbol-copies leaf (point-min) (point-max))))
                (emacsvox-elpy--submit-text
                 (if selected (emacsvox-speak--destination-text)
                   "Displayed help in other window")
                 '(:role code-construct :events (focus-entered)
                   :syntax-role documentation)
                 'navigation 'help)))))))))

(defun emacsvox-elpy--definitions (original &rest args)
  "Read the result of ORIGINAL with ARGS without Elpy's internal regexp."
  (if (not (ems-interactive-p 'elpy-occur-definitions))
      (apply original args)
    (let* (count
           (outer emacsvox--message-presenter)
           (emacsvox--message-presenter
            (lambda (arguments result)
              (or (and outer (funcall outer arguments result))
                  (when (equal (car arguments) "Searched %d %s%s; %s %s%s")
                    (when (and emacsvox-speak-messages (not inhibit-message)
                               (stringp result)
                               (not (and (bound-and-true-p ems--message-filter)
                                         (string-match-p ems--message-filter result))))
                      (setq count (format "%s %s" (nth 4 arguments) (nth 5 arguments))))
                    t)))))
      (prog1 (apply original args)
        (with-current-buffer (window-buffer)
          (when (or count (derived-mode-p 'occur-mode))
            (emacsvox-elpy--submit-text
             (string-join (delq nil (list (emacsvox-speak--destination-text) count)) " ")
             '(:role code-construct :events (focus-entered) :syntax-role destination)
             'navigation (when (derived-mode-p 'occur-mode) 'open-object))))))))

(defconst emacsvox-elpy--navigation-targets
  '(elpy-flymake-next-error elpy-flymake-previous-error
    elpy-goto-definition elpy-goto-definition-other-window
    elpy-goto-assignment elpy-goto-assignment-other-window
    elpy-nav-backward-block elpy-nav-backward-indent
    elpy-nav-expand-to-indentation elpy-nav-forward-block
    elpy-nav-forward-indent)
  "Elpy commands that navigate among source constructs.")

(defconst emacsvox-elpy--edit-targets
  '(elpy-nav-indent-shift-left elpy-nav-indent-shift-right
    elpy-open-and-indent-line-below elpy-open-and-indent-line-above
    elpy-nav-move-line-or-region-down elpy-nav-move-line-or-region-up)
  "Elpy commands that edit indentation or source structure.")

(defconst emacsvox-elpy--movement-targets
  (append emacsvox-elpy--navigation-targets emacsvox-elpy--edit-targets)
  "Elpy movement and edit targets retained for compatibility.")

(defun emacsvox-elpy--selection ()
  "Report the size of the block selected by indentation."
  (when (and (mark t) (/= (point) (mark t)))
    (let ((lines (count-lines (point) (mark t))))
      (emacsvox-elpy--submit-message
       (format "Marked block containing %d line%s" lines (if (= lines 1) "" "s"))
       '(:role code-construct :events (code-selection-created) :syntax-role block)
       'state-change))))

(defun emacsvox-elpy--move (target original &rest args)
  "Run ORIGINAL with ARGS and describe the result of interactive TARGET."
  (cond
   ((not (ems-interactive-p target)) (apply original args))
   ((memq target '(elpy-flymake-next-error elpy-flymake-previous-error))
    (emacsvox--navigate-diagnostic 'flymake original args 'flymake-diagnostic))
   (t
    (let ((buffer (current-buffer)) (window (selected-window)) (start (point))
          (tick (buffer-chars-modified-tick))
          (count (prefix-numeric-value current-prefix-arg)))
      (prog1 (apply original args)
        (cond
         ((eq target 'elpy-nav-expand-to-indentation)
          (emacsvox-elpy--selection))
         ((memq target emacsvox-elpy--navigation-targets)
          (unless (and (eq buffer (current-buffer)) (eq window (selected-window))
                       (= start (point)))
            (emacsvox-python--present-current-line
             '(:role code-construct :events (focus-entered)
               :syntax-role construct :code-navigation-kind elpy)
             'navigation)))
         ((= tick (buffer-chars-modified-tick)))
         ((memq target '(elpy-nav-indent-shift-left elpy-nav-indent-shift-right))
          ;; A zero prefix can rewrite identical whitespace.
          (unless (zerop count)
            (emacsvox-python--present-current-line
             (emacsvox-python--edit-facts
              (if (or (< count 0) (eq target 'elpy-nav-indent-shift-left))
                  'shift-left 'shift-right)
              'block)
             'edit)))
         ((or (/= start (point))
              (memq target '(elpy-open-and-indent-line-above
                             elpy-open-and-indent-line-below)))
          (emacsvox-python--present-current-line
           (emacsvox-python--edit-facts 'elpy-structural 'block) 'edit))))))))

(defconst emacsvox-elpy--removed-targets
  '(elpy-shell-send-current-statement)
  "Obsolete Elpy command names removed during migration.")

(defconst emacsvox-elpy--advice-targets
  (append emacsvox-elpy--task-targets
          emacsvox-elpy--destination-targets
          (remq 'elpy-shell-send-statement-and-step emacsvox-elpy--step-targets)
          '(elpy-enable elpy-disable elpy-doc elpy-occur-definitions
            elpy-shell--flash-and-message-region
            elpy-shell--python-shell-send-string-echo-advice)
          emacsvox-elpy--movement-targets)
  "Current Elpy targets that receive native advice.")

(defun emacsvox-elpy--install-advice ()
  "Install native advice after the optional Elpy package loads."
  (dolist (target emacsvox-elpy--advice-targets)
    (let* ((around (cond
                    ((eq target 'elpy-doc) #'emacsvox-elpy--documentation)
                    ((eq target 'elpy-occur-definitions) #'emacsvox-elpy--definitions)
                    ((memq target emacsvox-elpy--movement-targets)
                     (apply-partially #'emacsvox-elpy--move target))
                    ((or (memq target emacsvox-elpy--submission-targets)
                         (memq target emacsvox-elpy--step-targets))
                     (apply-partially #'emacsvox-elpy--submit target))
                    ((eq target 'elpy-shell--python-shell-send-string-echo-advice)
                     #'emacsvox-elpy--echo)
                    ((eq target 'elpy-shell--flash-and-message-region)
                     #'emacsvox-elpy--quote-input)))
           (function
            (or around (intern (format "emacsvox--advice-%s-after" target)))))
      (when (and (fboundp target)
                 (not (advice-member-p 'emacsvox target)))
        (advice-add target (if around :around :after)
                    function '((name . emacsvox)))))))

(with-eval-after-load 'elpy
  (emacsvox-elpy--install-advice))

(provide 'emacsvox-elpy)

;;; emacsvox-elpy.el ends here

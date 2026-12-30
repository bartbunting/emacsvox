;;; emacsvox-cider.el --- Speech-enable CIDER -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2007, 2011, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop, cider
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
;; Speech-Enable CIDER --- Clojure IDE

;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-input-protection)
(defvar cider-repl-use-pretty-printing)
(defvar cider-repl-input-start-mark)
(defvar cider-repl-input-history)
(defvar cider-repl-history-pattern)

;;;  Map Faces:

(voice-setup-add-map
 '(
   (cider-debug-code-overlay-face voice-monotone-extra)
   (cider-debug-prompt-face voice-animate)
   (cider-deprecated-face voice-monotone-extra)
   (cider-docview-emphasis-face voice-lighten)
   (cider-docview-literal-face voice-monotone-medium)
   (cider-docview-strong-face voice-monotone-medium)
   (cider-enlightened-face voice-lighten)
   (cider-enlightened-local-face voice-lighten-extra)
   (cider-error-highlight-face voice-animate)
   (cider-fragile-button-face voice-annotate)
   (cider-instrumented-face voice-monotone-medium)
   (cider-repl-input-face voice-animate)
   (cider-repl-prompt-face voice-annotate)
   (cider-repl-result-face voice-bolden)
   (cider-repl-stderr-face voice-animate)
   (cider-repl-stdout-face voice-bolden-medium)
   (cider-result-overlay-face voice-bolden)
   (cider-stacktrace-error-class-face voice-animate)
   (cider-stacktrace-error-message-face voice-animate-extra)
   (cider-stacktrace-face voice-bolden)
   (cider-stacktrace-filter-hidden-face voice-smoothen)
   (cider-stacktrace-filter-shown-face voice-bolden-and-animate)
   (cider-stacktrace-fn-face voice-bolden)
   (cider-stacktrace-ns-face voice-smoothen)
   (cider-stacktrace-promoted-button-face voice-animate)
   (cider-stacktrace-suppressed-button-face voice-smoothen-extra)
   (cider-test-error-face voice-animate)
   (cider-test-failure-face voice-animate-extra)
   (cider-test-success-face voice-bolden-medium)
   (cider-traced-face voice-bolden)
   (cider-warning-highlight-face voice-animate-extra)
   ))

;;; Advice:

(defvar emacsvox-cider--advice nil
  "Current CIDER targets and their native advice functions.")

(defun emacsvox-cider--input-start ()
  "Return the start of accessible input in the current REPL."
  (when (and (markerp cider-repl-input-start-mark)
             (eq (marker-buffer cider-repl-input-start-mark) (current-buffer))
             (<= (point-min) cider-repl-input-start-mark (point-max)))
    (marker-position cider-repl-input-start-mark)))

(defun emacsvox-cider--remember-input (text)
  "Keep speech marks on TEXT in the in-memory history, including duplicates."
  (when-let* ((entry (car cider-repl-input-history))
              ((equal entry text))
              (start (emacsvox-cider--input-start))
              (copy (emacsvox--protect-choice-text entry start (point-max)))
              ((not (eq entry copy))))
    (setq cider-repl-input-history (cons copy (cdr cider-repl-input-history)))))

(defun emacsvox-cider--history-pattern (pattern)
  "Protect a literal input prefix quoted in CIDER's history status."
  (if (or (not (stringp pattern)) (eq pattern cider-repl-history-pattern)
          (not (emacsvox-cider--input-start))
          (< (point) cider-repl-input-start-mark))
      pattern
    (let* ((start cider-repl-input-start-mark)
           (raw (buffer-substring-no-properties start (point)))
           (prefix (emacsvox--protect-choice-text raw start (point))))
      (if (or (eq prefix raw) (not (equal pattern (concat "^" (regexp-quote raw)))))
          pattern
        ;; Quoting a metacharacter drops text properties and shifts all
        ;; subsequent ranges.  Quote each run with its own speech marks.
        (concat (propertize "^" 'emacsvox-cider--prefix-length (length raw))
                (mapconcat
                 (pcase-lambda (`(,from ,to ,props))
                   (apply #'propertize (regexp-quote (substring raw from to)) props))
                 (object-intervals prefix) ""))))))

(defun emacsvox-cider--recall-prefix (args)
  "Keep the marked search prefix when ARGS replaces the current input."
  (if-let* ((pattern cider-repl-history-pattern)
            ((not (string-empty-p pattern)))
            (size (get-text-property 0 'emacsvox-cider--prefix-length pattern))
            (text (car args))
            ((<= size (length text)))
            (start (emacsvox-cider--input-start))
            ((<= (+ start size) (point-max)))
            (prefix (substring text 0 size))
            ((equal pattern (concat "^" (regexp-quote prefix)))))
      (cons (concat (emacsvox--protect-choice-text prefix start (+ start size))
                    (substring text size))
            (cdr args))
    args))

(dolist (entry '((cider-repl--add-to-input-history :after emacsvox-cider--remember-input)
                 (cider-repl-history-pattern :filter-return emacsvox-cider--history-pattern)
                 (cider-repl--replace-input :filter-args emacsvox-cider--recall-prefix)))
  (push entry emacsvox-cider--advice))

(defun emacsvox-cider--register-after-group (targets feedback)
  "Define and register after advice for TARGETS using FEEDBACK."
  (dolist (target targets)
    (let ((advice-function
           (intern (format "emacsvox--advice-%s-after" target))))
      (eval
       `(defun ,advice-function (&rest _)
          ,(format "Provide speech feedback after `%s'." target)
          (when (ems-interactive-p ',target)
            (,feedback))))
      (push (list target :after advice-function)
            emacsvox-cider--advice))))

(defun emacsvox-cider--open-feedback ()
  "Speak the mode line after opening a CIDER view."
  (emacsvox-speak-mode-line)
  (emacsvox-icon 'open-object))

(defconst emacsvox-cider--open-targets
  '(cider-selector
    cider-scratch
    cider-switch-to-last-clojure-buffer
    cider-switch-to-repl-buffer
    cider-apropos
    cider-apropos-documentation
    cider-apropos-documentation-select
    cider-apropos-select
    cider-connect-clj
    cider-connect-cljs
    cider-connect-clj&cljs)
  "CIDER commands that open a buffer, view, or connection.")
(emacsvox-cider--register-after-group
 emacsvox-cider--open-targets #'emacsvox-cider--open-feedback)

(defun emacsvox-cider--task-done-feedback ()
  "Confirm completion of a CIDER operation."
  (emacsvox-icon 'task-done))

(defconst emacsvox-cider--task-done-targets
  '(cider-format-buffer
    cider-format-region
    cider-format-edn-region
    cider-format-edn-buffer
    cider-undef
    cider-eval-defun-at-point
    cider-eval-defun-to-comment
    cider-eval-file
    cider-eval-last-sexp
    cider-eval-last-sexp-and-replace
    cider-eval-last-sexp-to-repl
    cider-eval-ns-form
    cider-eval-print-last-sexp
    cider-eval-buffer
    cider-eval-region
    cider-eval-sexp-at-point)
  "CIDER formatting and evaluation commands.")
(emacsvox-cider--register-after-group
 emacsvox-cider--task-done-targets #'emacsvox-cider--task-done-feedback)

(defun emacsvox-cider--browse-feedback ()
  "Speak the selected line in a CIDER browser."
  (with-current-buffer (window-buffer (selected-window))
    (emacsvox-icon 'open-object)
    (emacsvox-speak-line)))

(defconst emacsvox-cider--browse-targets
  '(cider-browse-instrumented-defs
    cider-browse-ns
    cider-browse-ns-all
    cider-browse-ns-operate-at-point
    cider-browse-ns-doc-at-point
    cider-classpath-operate-on-point
    cider-browse-ns-find-at-point
    cider-classpath
    cider-doc)
  "CIDER browsing commands.")
(emacsvox-cider--register-after-group
 emacsvox-cider--browse-targets #'emacsvox-cider--browse-feedback)

(declare-function emacsvox-speak--present-physical-line "emacsvox-speak")
(defvar emacsvox--message-presenter)

(defun emacsvox-cider--present-line (icon)
  "Read the CIDER destination together with ICON."
  (emacsvox-aural-call-with-submission
   #'emacsvox-speak--present-physical-line
   :arguments (list nil (list (emacsvox-aural-compatibility-icon icon)))
   :module 'cider :occasion 'navigation :facts '(:events (focus-entered))))

(defun emacsvox-cider--move (target icon original &rest arguments)
  "Read the destination of TARGET with ICON when ORIGINAL moves point."
  (let ((start (point)) (buffer (current-buffer)))
    (prog1 (apply original arguments)
      (when (and (ems-interactive-p target)
                 (or (not (eq buffer (current-buffer))) (/= start (point))))
        (emacsvox-cider--present-line icon)))))

(dolist (group '((large-movement cider-repl-previous-prompt cider-repl-next-prompt
                                cider-repl-end-of-defun cider-repl-beginning-of-defun)
                 (select-object cider-inspector-next-inspectable-object
                                cider-inspector-previous-inspectable-object
                                cider-stacktrace-next-cause cider-stacktrace-previous-cause)))
  (dolist (target (cdr group))
    (push (list target :around (apply-partially #'emacsvox-cider--move target (car group)))
          emacsvox-cider--advice)))

(defun emacsvox-cider--history (target original &rest arguments)
  "Read all the input recalled by TARGET and leave boundary messages intact."
  (if (not (ems-interactive-p target))
      (apply original arguments)
    (let* ((tick (buffer-chars-modified-tick))
           (outer (bound-and-true-p emacsvox--message-presenter))
           (emacsvox--message-presenter
            (lambda (args result)
              (or (and (equal (car args) "%s%s") (stringp result)
                       (string-prefix-p "History item: " result))
                  (and outer (funcall outer args result))))))
      (prog1 (apply original arguments)
        (when-let* (((/= tick (buffer-chars-modified-tick)))
                    (start (emacsvox-cider--input-start)))
          (emacsvox-aural-submit
           (emacsvox-aural-source-substring start (point-max))
           :module 'cider :occasion 'navigation :facts '(:events (focus-entered))
           :compatibility-actions (list (emacsvox-aural-compatibility-icon 'large-movement))
           :delivery-policy 'replaceable :replacement-key 'cider-history
           :interruption-policy 'lane))))))

(dolist (target '(cider-repl-previous-matching-input cider-repl-previous-input
                  cider-repl-next-matching-input cider-repl-next-input
                  cider-repl-forward-input cider-repl-backward-input))
  (push (list target :around (apply-partially #'emacsvox-cider--history target))
        emacsvox-cider--advice))

(defvar cider-repl-output-start)
(defvar cider-repl-output-end)
(defvar cider-repl-prompt-start-mark)

(defun emacsvox-cider--return (target original &rest arguments)
  "Limit feedback for TARGET to the input or result changed by ORIGINAL."
  (let ((start (and (ems-interactive-p target) (emacsvox-cider--input-start)))
        (position (point)))
    (prog1 (apply original arguments)
      (when-let* (start (current (emacsvox-cider--input-start)))
        (cond
         ;; Return also recalls old input or indents an unfinished form.
         ;; Leave CIDER's incomplete input message audible.
         ((= current start)
          (cond ((< position start) (emacsvox-cider--present-line 'select-object))
                ((or (not emacsvox-speak-messages) inhibit-message)
                 (emacsvox-speak-line))))
         ;; CIDER marks the output independently of font locking and
         ;; advances the input marker again when the next prompt arrives.
         ((and (<= start cider-repl-output-start)
               (< cider-repl-output-start cider-repl-output-end)
               (<= cider-repl-output-end current))
          (emacsvox-aural-submit
           (emacsvox-aural-source-substring cider-repl-output-start cider-repl-output-end)
           :module 'cider :occasion 'navigation
           :compatibility-actions (list (emacsvox-aural-compatibility-icon 'close-object 'after))))
         ((>= cider-repl-prompt-start-mark start)
          (emacsvox-cider--present-line 'close-object))
         (t (emacsvox-icon 'close-object)))))))

(dolist (target '(cider-repl-return cider-repl-closing-return))
  (push (list target :around (apply-partially #'emacsvox-cider--return target))
        emacsvox-cider--advice))

(defun emacsvox-cider--delete-feedback ()
  "Confirm deletion of CIDER output or input."
  (emacsvox-icon 'delete-object))

(defconst emacsvox-cider--delete-targets
  '(cider-clear-compilation-highlights
    cider-repl-kill-input
    cider-scratch-reset
    cider-repl-clear-buffer
    cider-find-and-clear-repl-output
    cider-repl-clear-help-banner
    cider-repl-clear-output)
  "CIDER commands that clear input, output, or highlighting.")
(emacsvox-cider--register-after-group
 emacsvox-cider--delete-targets #'emacsvox-cider--delete-feedback)

(defun emacsvox-cider--line-selection-feedback ()
  "Speak the current line and confirm selection."
  (emacsvox-speak-line)
  (emacsvox-icon 'select-object))

(defconst emacsvox-cider--line-selection-targets
  '(cider-repl-tab
    cider-repl-indent-and-complete-symbol
    cider-repl-newline-and-indent
    cider-repl-bol-mark
    cider-repl-set-ns)
  "CIDER REPL commands that select or modify the current line.")
(emacsvox-cider--register-after-group
 emacsvox-cider--line-selection-targets
 #'emacsvox-cider--line-selection-feedback)

(defun emacsvox-cider--switch-feedback ()
  "Speak after switching to another CIDER REPL."
  (emacsvox-speak-mode-line)
  (emacsvox-icon 'select-object))
(emacsvox-cider--register-after-group
 '(cider-repl-switch-to-other) #'emacsvox-cider--switch-feedback)

(defun emacsvox-cider--pretty-printing-feedback ()
  "Report the current CIDER REPL pretty-printing state."
  (emacsvox-icon (if cider-repl-use-pretty-printing 'on 'off))
  (message "Turned %s pretty printing."
           (if cider-repl-use-pretty-printing 'on 'off)))
(emacsvox-cider--register-after-group
 '(cider-repl-toggle-pretty-printing)
 #'emacsvox-cider--pretty-printing-feedback)

(defun emacsvox-cider--line-feedback ()
  "Speak the current line."
  (emacsvox-speak-line))
(emacsvox-cider--register-after-group
 '(cider-find-var cider-find-resource cider-find-ns)
 #'emacsvox-cider--line-feedback)

(defun emacsvox-cider--close-view-feedback ()
  "Speak after closing a CIDER popup."
  (with-current-buffer (window-buffer (selected-window))
    (emacsvox-icon 'close-object)
    (emacsvox-speak-mode-line)))
(emacsvox-cider--register-after-group
 '(cider-popup-buffer-quit-function cider-popup-buffer-quit)
 #'emacsvox-cider--close-view-feedback)

(defun emacsvox-cider--close-session-feedback ()
  "Confirm that a CIDER REPL session closed."
  (emacsvox-icon 'close-object)
  (message "Closed REPL session"))
(emacsvox-cider--register-after-group
 '(cider-quit) #'emacsvox-cider--close-session-feedback)

(defun emacsvox-cider--close-ancillary-feedback ()
  "Confirm that CIDER ancillary buffers closed."
  (emacsvox-icon 'close-object)
  (message "Closed ancillary buffers"))
(emacsvox-cider--register-after-group
 '(cider-close-ancillary-buffers)
 #'emacsvox-cider--close-ancillary-feedback)

(defun emacsvox-cider--describe-feedback ()
  "Confirm display of CIDER connection information."
  (emacsvox-icon 'open-object)
  (message "Displayed in other window."))
(emacsvox-cider--register-after-group
 '(cider-describe-nrepl-session cider-describe-connection)
 #'emacsvox-cider--describe-feedback)

(defun emacsvox-cider--debug-feedback ()
  "Speak the current CIDER debugger line."
  (emacsvox-speak-line)
  (emacsvox-icon 'button))
(emacsvox-cider--register-after-group
 '(cider-debug-defun-at-point
   cider-debug-move-here
   cider-debug-toggle-locals)
 #'emacsvox-cider--debug-feedback)

(defun emacsvox-cider--insert-feedback ()
  "Speak text inserted into the CIDER REPL."
  (emacsvox-speak-line)
  (emacsvox-icon 'yank-object))
(emacsvox-cider--register-after-group
 '(cider-insert-defun-in-repl
   cider-insert-last-sexp-in-repl
   cider-insert-ns-form-in-repl
   cider-insert-region-in-repl
   cider-insert-sexp-at-point-in-repl)
 #'emacsvox-cider--insert-feedback)

(defun emacsvox-cider--inspect-feedback ()
  "Speak after opening or refreshing the CIDER inspector."
  (emacsvox-icon 'open-object)
  (emacsvox-speak-mode-line))
(emacsvox-cider--register-after-group
 '(cider-inspector-refresh
   cider-inspect
   cider-inspect-defun-at-point
   cider-inspect-expr
   cider-inspect-last-result
   cider-inspect-last-sexp
   cider-inspect-sexp-at-point
   cider-inspector-pop)
 #'emacsvox-cider--inspect-feedback)

(defun emacsvox-cider--inspect-navigation-feedback ()
  "Speak after navigating the CIDER inspector or stacktrace."
  (emacsvox-cider--present-line 'select-object))
(emacsvox-cider--register-after-group
 '(cider-inspector-next-page
   cider-inspector-operate-on-click
   cider-inspector-operate-on-point
   cider-inspector-prev-page
   cider-stacktrace-cycle-current-cause
   cider-stacktrace-cycle-all-causes
   cider-stacktrace-cycle-cause-1
   cider-stacktrace-cycle-cause-2
   cider-stacktrace-cycle-cause-3
   cider-stacktrace-cycle-cause-4
   cider-stacktrace-cycle-cause-5
   cider-stacktrace-jump)
 #'emacsvox-cider--inspect-navigation-feedback)

(defun emacsvox-cider--install-advice ()
  "Install advice for functions present in current CIDER."
  (dolist (entry emacsvox-cider--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target where function '((name . emacsvox)))))))

(dolist (feature
         '(cider cider-apropos cider-browse-ns cider-classpath cider-connection
           cider-debug cider-doc cider-eval cider-format cider-inspector
           cider-mode cider-popup cider-repl cider-scratch cider-selector
           cider-stacktrace))
  (eval-after-load feature #'emacsvox-cider--install-advice))

(provide 'emacsvox-cider)

;;; emacsvox-cider.el ends here

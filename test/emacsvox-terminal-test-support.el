;;; emacsvox-terminal-test-support.el --- Replay terminal interactions  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Commentary:

;; Each emulator supplies its own live buffer, renderer and input path.
;; Only the reader clock and the expected speech and keys are shared.

;;; Code:

(require 'cl-lib)
(require 'ert)

(defun emacsvox-terminal-test--check-outcome (result)
  "Check a terminal reader RESULT before presentation can discard it."
  (when result
    (let ((items (plist-get result :results)))
      (pcase (plist-get result :outcome)
        ((or 'waiting 'quiet) (should-not items))
        ('results
         (should (consp items))
         (pcase-dolist (`(,type ,reason ,value) items)
           (should (and reason (symbolp reason)))
           (should
            (pcase type
              ((or 'prompt 'line) (stringp value))
              ((or 'output 'rows) (and (consp value) (cl-every #'stringp value)))
              ('selection
               (or (stringp value) (stringp (plist-get value :text))
                   (and (consp (plist-get value :rows))
                        (cl-every #'stringp (plist-get value :rows)))))))))
        (_ (ert-fail (list 'unknown-reader-outcome result))))))
  result)

(defun emacsvox-terminal-test--replay (steps render key paste take-input)
  "Run STEPS in the selected terminal.
RENDER writes a chunk of application output.  KEY delivers one event.
PASTE sends text through the terminal's paste encoder.
TAKE-INPUT returns and clears the bytes delivered to the application.
Advance reader timers explicitly in milliseconds.  Check speech, icons
and input since the last corresponding expectation.  Functions can
change the environment between updates."
  (let ((clock (symbol-function 'float-time))
        (schedule (symbol-function 'run-at-time))
        (cancel (symbol-function 'cancel-timer))
        (resolve (symbol-function 'emacsvox-eat--resolve-activity))
        (now (float-time))
        timers speech icons)
    (cl-letf (((symbol-function 'emacsvox-eat--resolve-activity)
               (lambda (screen) (emacsvox-terminal-test--check-outcome (funcall resolve screen))))
              ((symbol-function 'float-time)
               (lambda (&optional time) (if time (funcall clock time) now)))
              ((symbol-function 'run-at-time)
               (lambda (delay repeat fn &rest args)
                 (if (and (numberp delay) (not repeat) (symbolp fn)
                          (string-prefix-p "emacsvox-eat--" (symbol-name fn)))
                     (let ((timer (timer-create)))
                       (push (list timer (+ now delay) fn args) timers)
                       timer)
                   (apply schedule delay repeat fn args))))
              ((symbol-function 'cancel-timer)
               (lambda (timer)
                 (if (assq timer timers)
                     (setq timers (assq-delete-all timer timers))
                   (funcall cancel timer))))
              ((symbol-function 'tts-stop) #'ignore)
              ((symbol-function 'emacsvox-icon)
               (lambda (icon &rest _) (push icon icons)))
              ((symbol-function 'emacsvox-speak-this-char)
               (lambda (char) (push char speech)))
              ((symbol-function 'emacsvox-speak-edit-operation)
               (lambda (operation) (push operation speech)))
              ((symbol-function 'emacsvox-aural-submit)
               (lambda (text &rest args)
                 (when (eq (plist-get args :module) 'eat)
                   (dolist (action (plist-get args :compatibility-actions))
                     (push (emacsvox-aural-compatibility-action-value action) icons))
                   (push text speech))))
              ((symbol-function 'emacsvox-aural-submit-actions)
               (lambda (&rest args)
                 (when (eq (plist-get args :module) 'eat)
                   (push (pcase (plist-get args :occasion)
                           ('continuous 'ready)
                           ('navigation 'blank)
                           ('notification 'bell)
                           (other other))
                         speech)))))
      (unwind-protect
          (dolist (step steps)
            (ert-info ((format "Replay step %S" step))
              (pcase step
                ((pred stringp)
                 (funcall render step))
                (`(:key ,event) (funcall key event))
                (`(:paste ,text) (funcall paste text))
                (`(:wait ,ms)
                 (let ((end (+ now (/ ms 1000.0))))
                   (while (and timers
                               (progn
                                 (setq timers (sort timers :key #'cadr))
                                 (<= (cadar timers) end)))
                     (pcase-let ((`(,_ ,time ,fn ,args) (pop timers)))
                       (setq now time)
                       (apply fn args)))
                   (setq now end)))
                (`(:speech . ,expected)
                 (should (equal (reverse speech) expected))
                 (setq speech nil))
                (`(:icons . ,expected)
                 (should (equal (reverse icons) expected))
                 (setq icons nil))
                (`(:sent ,expected)
                 (should (equal (funcall take-input) expected)))
                ((pred functionp) (funcall step))
                (_ (error "Unknown replay step %S" step)))))
        (emacsvox-eat--clear-transient-state)))))

(provide 'emacsvox-terminal-test-support)
;;; emacsvox-terminal-test-support.el ends here

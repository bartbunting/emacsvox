;;; emacsvox-terminal-test-support.el --- Replay terminal interactions  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Commentary:

;; Each emulator supplies its own live buffer, renderer and input path.
;; Share the reader clock, sample displays, expected speech and keys.

;;; Code:

(require 'cl-lib)
(require 'ert)

(defun emacsvox-terminal-test--pane (layout active other &optional second)
  "Draw row lists ACTIVE and OTHER in LAYOUT with the cursor after ACTIVE.
SECOND selects the bottom or right region.  Each region has five rows."
  (let* ((vertical (memq layout '(tmux-v screen-v)))
         (gnu (memq layout '(screen-h screen-v)))
         (width (if vertical 20 41))
         (top (if second other active))
         (bottom (if second active other))
         (bar (if gnu "\e[7m \e[m" "│"))
         (caption (lambda (title) (concat "\e[7m" (format "%-41s" title) "\e[m")))
         (rows
          (if vertical
              (cl-loop for i below 5
                       collect (concat (format "%-20s" (or (nth i top) "")) bar
                                       (or (nth i bottom) "")))
            (append (seq-take (append top (make-list 5 "")) 5)
                    (list (if gnu (funcall caption "   0 shell") (make-string 41 ?─)))
                    (seq-take (append bottom (make-list 5 "")) 5))))
         (status (funcall caption
                          (cond ((not gnu) "[0] 0:bash*")
                                (vertical "   0 shell              1 shell")
                                (t "   1 shell")))))
    (concat (cl-loop for line in (append rows (list status))
                     for n from 1 concat (format "\e[%d;1H\e[2K%s" n line))
            (format "\e[%d;%dH" (+ (length active) (if (and second (not vertical)) 6 0))
                    (+ 1 (string-width (car (last active)))
                       (if (and second vertical) (1+ width) 0))))))

(defun emacsvox-terminal-test--history-messages (recall expected status)
  "Run RECALL and check the spoken input EXPECTED and visible STATUS."
  (require 'emacsvox-advice)
  (let ((emacsvox-speak-messages t)
        (emacsvox-last-message nil)
        (ems--message-filter "\\`unrelated filtered message\\'")
        (inhibit-message nil)
        (last-command nil)
        message-text spoken notifications)
    (cl-letf (((symbol-function 'current-message)
               (lambda () message-text))
              ((symbol-function 'message)
               (lambda (format-string &rest arguments)
                 (emacsvox--message-around
                  (lambda ()
                    (setq message-text
                          (apply #'format-message format-string arguments)))
                  nil)))
              ((symbol-function 'emacsvox-icon) #'ignore)
              ((symbol-function 'tts-notify)
               (lambda (text &rest _) (push text notifications)))
              ((symbol-function 'emacsvox-aural-submit)
               (lambda (content &rest options)
                 (if (eq (plist-get options :lane) 'notification)
                     (push content notifications)
                   (push content spoken)))))
      (funcall recall)
      (should (equal (nreverse spoken) expected))
      (should-not notifications)
      (should (equal message-text status))
      (message "unrelated filtered message")
      (should-not notifications)
      (message "Unrelated message")
      (should (equal notifications '("Unrelated message"))))))

(defun emacsvox-terminal-test--check-exits (launch)
  "Run short commands with LAUNCH in one selected terminal.
Check speech order, cues and exit metadata, including a final partial row."
  (let ((emacsvox-eat-autospeak t)
        (emacsvox-eat-verbosity 'normal)
        events)
    (cl-letf (((symbol-function 'emacsvox-terminal--submit)
               (lambda (text facts occasion &optional icon &rest _)
                 (push (list text occasion icon
                             (plist-get facts :command-exit-status))
                       events))))
      (dolist (code '(7 0 143))
        (ert-info ((format "Child exit %d" code))
          (setq events nil)
          (let ((proc (funcall launch (format "printf 'final %d'; exit %d" code code)))
                (deadline (+ (float-time) 5)))
            (unwind-protect
                (progn
                  ;; A short-lived child can exit before Emacs runs its
                  ;; sentinel and delivers the last row and notification.
                  (while (and (or (process-live-p proc)
                                  (not (eq (cadar events) 'notification)))
                              (< (float-time) deadline))
                    (accept-process-output nil .02))
                  (should-not (process-live-p proc))
                  (should-not emacsvox-terminal--quiescence-timer)
                  (should
                   (equal (reverse events)
                          (append
                           (unless (= code 7)
                             '(("Terminal process restarted" state-change open-object nil)))
                           (list (list (format "final %d" code) 'continuous nil nil)
                                 (list (if (zerop code) "Terminal process exited"
                                         (format "Terminal process exited with status %d" code))
                                       'notification (if (zerop code) 'close-object 'warn-user)
                                       code)))))
                  (should-not emacsvox-terminal--active-process))
              (when (process-live-p proc) (delete-process proc)))))))))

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

(defun emacsvox-terminal-test--key-with-redraw (key event render chunk)
  "Send EVENT through KEY and RENDER CHUNK before the send returns."
  (let ((deliver (symbol-function 'emacsvox-terminal--deliver-input)) drawn)
    (cl-letf (((symbol-function 'emacsvox-terminal--deliver-input)
               (lambda (count input send)
                 (funcall deliver count input
                          (lambda ()
                            (prog1 (funcall send)
                              (funcall render chunk)
                              (setq drawn t)))))))
      (funcall key event))
    (should drawn)))

(defun emacsvox-terminal-test--replay (steps render key paste take-input
                                            &optional resize password)
  "Run STEPS in the selected terminal.
RENDER writes a chunk of application output.  KEY delivers one event.
PASTE sends text through the terminal's paste encoder.
TAKE-INPUT returns and clears the bytes delivered to the application.
RESIZE changes the actual grid.  PASSWORD submits a synthetic value
through the emulator's protected input path.
An :away step renders a chunk while another buffer has focus.
An optional chunk after a :key event arrives during its delivery.
Advance reader timers explicitly in milliseconds.  Check speech, icons
and input since the last corresponding expectation.  Functions can
change the environment between updates."
  (let ((clock (symbol-function 'float-time))
        (schedule (symbol-function 'run-at-time))
        (cancel (symbol-function 'cancel-timer))
        (resolve (symbol-function 'emacsvox-terminal--resolve-activity))
        (now (float-time))
        timers speech icons)
    (cl-letf (((symbol-function 'emacsvox-terminal--resolve-activity)
               (lambda (screen) (emacsvox-terminal-test--check-outcome (funcall resolve screen))))
              ((symbol-function 'float-time)
               (lambda (&optional time) (if time (funcall clock time) now)))
              ((symbol-function 'run-at-time)
               (lambda (delay repeat fn &rest args)
                 (if (and (numberp delay) (not repeat) (symbolp fn)
                          (string-prefix-p "emacsvox-terminal--" (symbol-name fn)))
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
                 (when (eq (plist-get args :module) 'terminal)
                   (dolist (action (plist-get args :compatibility-actions))
                     (push (emacsvox-aural-compatibility-action-value action) icons))
                   (push text speech))))
              ((symbol-function 'emacsvox-aural-submit-actions)
               (lambda (&rest args)
                 (when (eq (plist-get args :module) 'terminal)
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
                (`(:away ,text)
                 (let ((source (current-buffer)))
                   (save-window-excursion
                     (switch-to-buffer "*scratch*")
                     (with-current-buffer source
                       (emacsvox-terminal--check-foreground)
                       (funcall render text)))))
                (`(:key ,event) (funcall key event))
                (`(:key ,event ,chunk) (emacsvox-terminal-test--key-with-redraw key event render chunk))
                (`(:paste ,text) (funcall paste text))
                (`(:resize ,width ,height) (funcall resize width height))
                (`(:password ,dummy) (funcall password dummy))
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
        (emacsvox-terminal--clear-transient-state)))))

(provide 'emacsvox-terminal-test-support)
;;; emacsvox-terminal-test-support.el ends here

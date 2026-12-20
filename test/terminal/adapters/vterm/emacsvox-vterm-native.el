;;; emacsvox-vterm-native.el --- Exercise a third terminal adapter  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Commentary:

;; Batch experiment on synthetic displays only.  Use Vterm's native
;; module, filter, keyboard map and encoders.  Only the exit test starts
;; a shell.  Never install the adapter in an interactive terminal.
;; The fixture recognises a small set of known control sequences.

;;; Code:

(unless noninteractive (error "Use the batch terminal test runner"))

(require 'ert)
(require 'cl-lib)
(require 'vterm-module)
(require 'vterm)
(require 'emacsvox-vterm)
(require 'emacsvox-terminal)
(require 'emacsvox-terminal-scenarios)

(defvar-local emacsvox-vterm-test--size nil)
(defvar-local emacsvox-vterm-test--alternate nil)
(defvar-local emacsvox-vterm-test--blocked nil)
(defvar emacsvox-vterm-test--painting nil)

(defun emacsvox-vterm-test--cursor ()
  "Locate the live cursor without moving the review position."
  (unless (or emacsvox-vterm-test--blocked vterm-copy-mode)
    (vterm--get-cursor-point)))

(defun emacsvox-vterm-test--following ()
  "Check whether the selected window follows the live cursor."
  (when-let* ((cursor (emacsvox-vterm-test--cursor)))
    (= cursor (window-point (selected-window)))))

(defun emacsvox-vterm-test--capture ()
  "Capture rendered rows and styles, excluding scrollback and the final newline."
  (when-let* ((cursor (emacsvox-vterm-test--cursor))
              (size emacsvox-vterm-test--size)
              (start (save-excursion (goto-char (point-max)) (forward-line (- (cdr size))) (point)))
              (end (1- (point-max)))
              ((and (>= end (point-min)) (eq (char-after end) ?\n)))
              (coords (emacsvox-terminal--cursor-coordinates cursor start end)))
    (emacsvox-terminal--snapshot
     start end cursor coords size
     (if cursor-type :block :invisible) emacsvox-vterm-test--alternate nil nil)))

(defun emacsvox-vterm-test--paste-bounds ()
  "Locate the rows up to the live cursor."
  (when-let* ((cursor (emacsvox-vterm-test--cursor))
              (begin (plist-get emacsvox-terminal--screen-snapshot :display-beginning))
              ((<= (point-min) begin cursor (point-max))))
    (list (point-min) begin cursor)))

(defconst emacsvox-vterm-test--adapter
  '(:name "Vterm" :owns-buffer always :live emacsvox-vterm-test--cursor
          :cursor emacsvox-vterm-test--cursor :cursor-end identity
          :following emacsvox-vterm-test--following
          :alternate (lambda () emacsvox-vterm-test--alternate)
          :capture emacsvox-vterm-test--capture
          :wrap (lambda (pos _width) (get-text-property pos 'vterm-line-wrap))
          :replaces-rows t :paste-bounds emacsvox-vterm-test--paste-bounds)
  "Private adapter for a test buffer.")

(defun emacsvox-vterm-test--observe-control (_term bytes)
  "Observe BYTES split by Vterm's filter, before they reach the grid.
The module does not expose cell concealment or alternate screen flags.
Accept only the controls in our synthetic transcripts.  Discard pending
speech and the retained display on any other escape, including SGR 8."
  (when (and (emacsvox-terminal--attached-p emacsvox-vterm-test--adapter)
             (not emacsvox-vterm-test--blocked))
    (let ((case-fold-search nil))
      (cond
       ((member bytes '("\e[?1049h" "\e[?1049l"))
        (setq emacsvox-vterm-test--alternate (string-suffix-p "h" bytes)))
       ((and (string-match-p (rx (or "\e" (in "\x80-\x9f"))) bytes)
             (not (string-match-p
                   (rx bos "\e[" (or (seq (* (in "0-9;")) (in "HJK")) "6n"
                                     (seq (or "" "0" "1" "7" "30;43") "m")
                                     (seq "?" (or "25" "2004") (in "hl"))) eos)
                   bytes)))
        (setq emacsvox-vterm-test--blocked t)
        (emacsvox-terminal--cancel-process))))))

(defun emacsvox-vterm-test--paint (&rest _)
  "Observe only completed repaints of the selected test grid."
  (when-let* (((emacsvox-terminal--attached-p emacsvox-vterm-test--adapter))
              (cursor (emacsvox-vterm-test--cursor)))
    (emacsvox-terminal--observe-redraw
     cursor (car emacsvox-vterm-test--size) emacsvox-vterm-test--alternate)
    (emacsvox-terminal--update)))

(defun emacsvox-vterm-test--key (original &rest args)
  "Observe a delivered key, excluding terminal replies and paste."
  (if (or (not (emacsvox-terminal--attached-p emacsvox-vterm-test--adapter))
          emacsvox-vterm-test--painting emacsvox-vterm-test--blocked vterm-copy-mode
          (not (memq this-command
                     '(vterm--self-insert vterm-send-tab vterm-send-return
                       vterm-send-up vterm-send-down vterm-send-left vterm-send-right))))
      (apply original args)
    (emacsvox-terminal--deliver-input 1 last-command-event (lambda () (apply original args)))))

(defun emacsvox-vterm-test--owns-redraw (&rest _)
  "Leave the ordinary Vterm reader active outside this test terminal."
  (emacsvox-terminal--attached-p emacsvox-vterm-test--adapter))

(defconst emacsvox-vterm-test--advice
  '((emacsvox--advice-vterm--redraw-after :before-until emacsvox-vterm-test--owns-redraw)
    (vterm--write-input :before emacsvox-vterm-test--observe-control)
    (vterm--redraw :after emacsvox-vterm-test--paint)
    (vterm--flush-output :around emacsvox-vterm-test--key)
    (vterm-send-return :around emacsvox-vterm-test--key))
  "Temporary entry points.  Return writes directly to the process.")

(defun emacsvox-vterm-test--render (text)
  "Send TEXT through Vterm's filter and let it paint synchronously."
  (let ((vterm-timer-delay nil) (emacsvox-vterm-test--painting t))
    (vterm--filter vterm--process (encode-coding-string text 'utf-8))))

(defun emacsvox-vterm-test--resize (width height)
  "Resize the actual grid to WIDTH and HEIGHT."
  (setq emacsvox-vterm-test--size (cons width height))
  (let ((inhibit-read-only t)) (vterm--set-size vterm--term height width))
  (emacsvox-vterm-test--paint))

(defun emacsvox-vterm-test--password (text)
  "Simulate an explicit protected send of TEXT.
Vterm itself supplies no such detection in this trial."
  (emacsvox-terminal--clear-sensitive-screen-state)
  (emacsvox-terminal--forget-input-echo 'protected)
  (emacsvox-terminal--anchor (pos-bol))
  (vterm-send-string text)
  (vterm-send-return))

(defun emacsvox-vterm-test--begin (width height)
  "Attach to the new terminal of WIDTH columns and HEIGHT rows."
  (setq emacsvox-vterm-test--size (cons width height))
  (emacsvox-terminal--setup emacsvox-vterm-test--adapter)
  (emacsvox-terminal--begin-process
   vterm--process
   (lambda ()
     (emacsvox-terminal--anchor (point-min))
     (emacsvox-terminal--publish-views
      (emacsvox-terminal--snapshot
       (point-min) (point-min) (point-min) '(0 . 0) emacsvox-vterm-test--size :unknown nil nil nil)
      nil))))

(defun emacsvox-vterm-test--with-grid (test)
  "Run TEST with temporary advice and a disposable selected buffer."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (unwind-protect
          (progn
            (dolist (entry emacsvox-vterm-test--advice) (apply #'advice-add entry))
            (funcall test))
        (dolist (entry emacsvox-vterm-test--advice)
          (advice-remove (car entry) (nth 2 entry)))
        (when (emacsvox-terminal--attached-p emacsvox-vterm-test--adapter)
          (emacsvox-terminal--cancel-process))
        (when (timerp vterm--redraw-timer) (cancel-timer vterm--redraw-timer))
        (when (process-live-p vterm--process) (delete-process vterm--process))))))

(defun emacsvox-vterm-test--replay (width height steps)
  "Run STEPS on a WIDTH by HEIGHT terminal using a pipe in place of a shell."
  (emacsvox-vterm-test--with-grid
   (lambda ()
     (setq major-mode 'vterm-mode)
     (use-local-map vterm-mode-map)
     (let ((send (symbol-function 'process-send-string))
           (pipe (make-pipe-process :name "vterm-test" :buffer (current-buffer) :noquery t))
           (vterm-timer-delay 0)
           (inhibit-read-only t)
           sent)
       (setq vterm--process pipe
             vterm--term (vterm--new height width 128 nil nil nil nil nil))
       (emacsvox-vterm-test--begin width height)
       (cl-letf (((symbol-function 'process-send-string)
                  (lambda (process text)
                    (if (eq process pipe)
                        (push (copy-sequence text) sent)
                      (funcall send process text)))))
         (emacsvox-terminal-test--replay
          steps #'emacsvox-vterm-test--render
          (lambda (key) (execute-kbd-macro (vector key)))
          (lambda (text) (emacsvox-terminal--prepare-paste text) (vterm-send-string text t))
          (lambda () (prog1 (apply #'concat (nreverse sent)) (setq sent nil)))
          #'emacsvox-vterm-test--resize #'emacsvox-vterm-test--password))))))

(defun emacsvox-vterm-test--exit (buffer _event)
  "Flush queued output in BUFFER before reporting the real process status."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (emacsvox-terminal--attached-p emacsvox-vterm-test--adapter)
        (when (timerp vterm--redraw-timer)
          (cancel-timer vterm--redraw-timer)
          (vterm--delayed-redraw buffer))
        (emacsvox-terminal--finish-process vterm--process)))))

(ert-deftest emacsvox-vterm-native-process-exit ()
  "A real Vterm child leaves a partial row before a nonzero exit."
  (skip-unless (and (executable-find "sh") (executable-find "stty")))
  (emacsvox-vterm-test--with-grid
   (lambda ()
     (let* ((vterm-shell "/bin/sh -c 'printf final; exit 7'")
            (vterm-timer-delay 30)
            (vterm-kill-buffer-on-exit nil)
            queued
            (vterm-exit-functions
             (list (lambda (buf event)
                     (setq queued (timerp (buffer-local-value 'vterm--redraw-timer buf)))
                     (emacsvox-vterm-test--exit buf event))))
            (deadline (+ (float-time) 5)) events)
       (cl-letf (((symbol-function 'emacsvox-terminal--submit)
                  (lambda (text _facts _occasion &optional cue &rest _)
                    (push (list text cue) events))))
         (vterm-mode)
         (emacsvox-vterm-test--begin
          (max vterm-min-window-width (- (window-max-chars-per-line) (vterm--get-margin-width)))
          (window-body-height))
         (while (and (process-live-p vterm--process) (< (float-time) deadline))
           (accept-process-output nil .02))
         (should-not (process-live-p vterm--process))
         (should queued)
         (should-not vterm--redraw-timer)
         (should-not emacsvox-terminal--active-process)
         (should (equal (reverse events)
                        '(("final" nil) ("Terminal process exited with status 7" warn-user)))))))))

(emacsvox-terminal-test--define-suite emacsvox-vterm-native #'emacsvox-vterm-test--replay)

(ert-deftest emacsvox-vterm-native-unknown-display ()
  "An unhandled rendition cancels a pending question before it speaks."
  (emacsvox-vterm-test--replay
   48 7
   '("host$ " (:wait 100) (:speech "host$ ")
     "\e[?1049h\e[Hhost$ \e[7;1H[0] 0:work*\e[1;7H"
     (:wait 150) (:speech "Terminal application screen entered")
     (:key ?\C-b) (:key ?x) (:sent "\C-bx")
     "\e[7;1H\e[30;43mkill-pane 0? (y/n)" (:wait 10)
     "\e[" "8mSAMPLE\e[28m" "\e[3;1Hvisible" (:wait 1600) (:speech)
     (lambda ()
       (should emacsvox-vterm-test--blocked)
       (should-not (or emacsvox-terminal--screen-snapshot emacsvox-terminal--outer-screen
                       emacsvox-terminal--quiescence-timer))
       ;; The native buffer remains available for inspection.
       (should (string-search "visible" (buffer-string)))))))

(ert-deftest emacsvox-vterm-native-delivery ()
  "Recognise Return separately and ignore a terminal cursor report."
  (let ((deliver (symbol-function 'emacsvox-terminal--deliver-input)) events)
    (cl-letf (((symbol-function 'emacsvox-terminal--deliver-input)
               (lambda (count event send)
                 (push event events)
                 (funcall deliver count event send))))
      (emacsvox-vterm-test--replay
       48 7
       '("host$ " (:wait 120) (:speech "host$ ")
         (:key ?a) "a" (:wait 100) (:sent "a")
         "\e[6n" (:sent "\e[1;8R")
         (:key ?\r) (:sent "\r")))
      (should (equal (reverse events) '(?a ?\r))))))

(ert-deftest emacsvox-vterm-native-one-owner ()
  "Keep the ordinary speaker in another Vterm buffer during a replay."
  (let (spoken)
    (cl-letf (((symbol-function 'emacsvox-speak-line)
               (lambda (&rest _) (push (buffer-string) spoken))))
      (emacsvox-vterm-test--replay
       48 7
       (list "host$ " '(:wait 100) '(:speech "host$ ")
             (lambda ()
               (should-not spoken)
               (with-temp-buffer
                 (setq major-mode 'vterm-mode)
                 (let ((inhibit-read-only t) (vterm-timer-delay nil))
                   (setq vterm--term (vterm--new 5 40 128 nil nil nil nil nil))
                   (vterm--write-input vterm--term "ordinary")
                   (vterm--update vterm--term)))
               (should (equal (mapcar #'string-trim spoken) '("ordinary"))))))
      (should-not (advice-member-p #'emacsvox-vterm-test--owns-redraw
                                   'emacsvox--advice-vterm--redraw-after))
      (should (advice-member-p #'emacsvox--advice-vterm--redraw-after 'vterm--redraw))
      (should-not (or (featurep 'eat) (featurep 'emacsvox-eat)
                      (featurep 'ghostel) (featurep 'emacsvox-ghostel))))))

(provide 'emacsvox-vterm-native)
;;; emacsvox-vterm-native.el ends here

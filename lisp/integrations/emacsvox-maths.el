;;; emacsvox-maths.el --- Audio-Formatted Maths  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2007, 2011, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: tv.raman.tv, zorkov
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop maths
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
;; @subsection Setup 
;; Do not try what follows until you have read  js/node/README.org
;; and successfully set up nvm (Node Version Manager) as described there.
;; @subsection Technical Overview 
;; Spoken mathematics on the emacsvox audio desktop. Use a NodeJS
;; based speech-rule-engine for Mathematics as the backend for
;; processing mathematical markup. The result of this processing is
;; an annotated S-expression that is rendered via Emacsvox's speech
;; facilities. Annotations follow Aural CSS as implemented in
;; Emacsvox, This allows us to map these expressions to aural
;; properties supported by specific TTS engines. 
;; 
;; Start  the server/client: M-x emacsvox-maths-start. Once the server
;; and client are started, you can browse any number of math
;; expressions using the emacsvox-maths-navigator defined in module
;; @xref{emacsvox-maths} as described below.
;; 
;; Note: In general, once everything is configured correctly, using
;; the maths navigator automatically starts the server and
;; client. Invoke the Navigator using @kbd{s-spc} --- this is the <windows>
;; key on Linux laptops.
;; Linux. Now you can use these keys:
;; @itemize
;; @item  Show Output <o> Switch to output buffer and quit Maths Navigator
;; @item Enter: <SPC>
;; Enter a LaTeX expression.
;; @item Smart-Enter: <enter> Enter the guessed expression with no prompting.
;; @item Alt-Text <a> Process alt-text
;; under point as LaTeX.
;; @item Down <down> Move down a level.
;; @item
;; Up <up> Move up a level.
;; @item Left <left> Move left.
;; @item Right
;; <right> Move right.
;; @item Exit <any other key> Exit
;; navigator.
;; 
;; 
;; @end itemize
;; The current expression is spoken after
;; each of the above commands. It is also displayed in a special
;; buffer *Spoken Math*. That buffer holds all previously generated
;; output, And Emacs commands forward-page and backward-page can be
;; used to move through each chunk of output.

;;; Code:

;;; Forward variable declarations:

(defvar emacsvox-maths)
(defvar emacsvox-maths-inferior-program)
(defvar emacsvox-maths-server-program)
(defvar texmathp-why)
(declare-function texmathp "ext:texmathp" ())
(declare-function nvm--installed-versions "ext:nvm" ())
(declare-function nvm-use "ext:nvm" (version &optional callback))

;;   Required modules:
(require 'emacsvox-preamble)
(eval-when-compile (require 'cl-lib))
(require 'comint)
(eval-when-compile (require 'derived))
(require 'nvm "nvm" 'no-error)

;;;  Customizations And Variables:
(defconst emacsvox-maths-node (executable-find "node") "Node
executable")

(defvar emacsvox-maths-inferior-program
  (cond
   ((and (locate-library "nvm")
         (nvm--installed-versions))
    (let ((v (car (sort (mapcar #'car (nvm--installed-versions)) #'string>))))
      (nvm-use v)
      emacsvox-maths-node))
   ;; The fallback below  --- /usr/bin/node e.g. on Ubuntu/Debian  is old.
   (emacsvox-maths-node emacsvox-maths-node) 
   (t  nil))
  "Location of `node' executable.  Make sure the environment in which
Emacs is launched finds the right installation of node.  M-x
package-install nvm makes it easier to have Emacs find the right node
install.")

(cl-defstruct emacsvox-maths
  server-buffer ; comint buffer
  server-process ; node process handle
  client-buffer ; network socket stream
  client-process ; network connection
  input  ; LaTeX we send
  output ; where output is displayed
  pause ; pending pause to add
  result
  )

(defvar emacsvox-maths nil
  "Structure holding all runtime context.")

;;;  Parser Setup:

(defvar emacsvox-maths-handler-table (make-hash-table :test #'eq)
  "Map of handlers for parsing Maths Server output.")
(defun emacsvox-maths-handler-set (name handler)
  "Set up handler for name `name'."
  
  (puthash name handler emacsvox-maths-handler-table))

(defun emacsvox-maths-handler-get (name)
  "Return handler  for name `name'.
Throw error if no handler defined."
  
  (or (gethash name emacsvox-maths-handler-table)
      (error "No handler defined for %s" name)))

;;;  Handlers:

;; All handlers are called with the body of the unit being parsed.
;; Handlers process input and render to output buffer
;; Except for the pause handler that merely records the pause,
;; Leaving it to the next text handler to consume that pause.

;; Helper: Handle plain strings

(defun emacsvox-maths-handle-string (string)
  "Handle plain, unannotated string."
  
  (with-current-buffer (emacsvox-maths-output emacsvox-maths)
    (let ((start (point)))
      (insert (format "%s\n" string))
      (emacsvox-maths-apply-pause start))))

(defun emacsvox-maths-parse (sexp)
  "Top-level parser dispatch.
If sexp is a string, return it.
Otherwise, Examine head of sexp, and applies associated handler to the tail."
  (cond
   ((stringp sexp)
    (emacsvox-maths-handle-string sexp))
   (t
    (cl-assert  (listp sexp) t "%s is not a list." sexp)
    (let ((handler (emacsvox-maths-handler-get(car sexp))))
      (cl-assert (fboundp handler) t "%s is not  a function.")
      (funcall handler (cdr sexp))))))

(defvar emacsvox-maths--reply-marks nil
  "Speech marks belonging to the reply being rendered.")

(defun emacsvox-maths--output-buffer ()
  "Return this session's output, reopening it after a buffer kill."
  (let ((buffer (emacsvox-maths-output emacsvox-maths)))
    (if (buffer-live-p buffer) buffer
      (setf (emacsvox-maths-output emacsvox-maths) (emacsvox-maths-setup-output)))))

(defun emacsvox-maths--part (part)
  "Render one PART of a reply into the current page."
  (if (eq (car-safe part) 'exp)
      (mapc #'emacsvox-maths--part (cdr part))
    (emacsvox-maths-parse part)))

(defun emacsvox-maths-handle-exp (contents)
  "Handle top-level exp returned from Maths Server."
  (with-current-buffer (emacsvox-maths--output-buffer)
    (let ((inhibit-read-only t)
          (start (point-max)))
      (goto-char start)
      (setf (emacsvox-maths-pause emacsvox-maths) nil)
      (atomic-change-group
        (mapc #'emacsvox-maths--part contents)
        (when (> (point) start)
          (when emacsvox-maths--reply-marks
            (add-text-properties start (point) emacsvox-maths--reply-marks))
          (insert "\f")))
      (unless (= (point) start)
        (goto-char start)
        (when-let* ((window (display-buffer (current-buffer))))
          (set-window-point window start))
        (tts-with-punctuations 'some
          (emacsvox-speak-region start (1- (point-max))))))))

(defun emacsvox-maths-acss (acss-alist)
  "Return ACSS voice corresponding to acss-alist."
  (let-alist acss-alist
    (voice-from-acss
     (make-acss
      :average-pitch  .average-pitch
      :pitch-range .pitch-range
      :stress .stress
      :richness .richness))))

;; Helper: Apply pause and consume:

(defun emacsvox-maths-apply-pause (start)
  "Apply pause."
  
  (let ((pause (emacsvox-maths-pause emacsvox-maths)))
    (when pause
      (save-excursion
        (goto-char start)
        (skip-syntax-forward " ")
        (put-text-property
         (point) (1+ (point))
         'pause pause))
      (setf (emacsvox-maths-pause emacsvox-maths) nil))))

(defun emacsvox-maths-handle-text (contents)
  "Handle body of annotated text from Maths Server.
Expected: ((acss) string)."
  
  (cl-assert (listp contents) t "%s is not a list. " contents)
  (let ((acss (cl-first contents))
        (string (cl-second contents))
        (start nil))
    (with-current-buffer  (emacsvox-maths-output emacsvox-maths)
      (setq start (goto-char (point-max)))
      (insert (format "%s\n" string))
      (put-text-property
       start (point)
       'personality (emacsvox-maths-acss acss))
      (emacsvox-maths-apply-pause start))))

(defun emacsvox-maths-handle-pause (ms)
  "Handle Pause value."
  
  (cl-assert (numberp ms) t "%s is not a number. " ms)
  (cond
   ((null (emacsvox-maths-pause emacsvox-maths))
    (setf (emacsvox-maths-pause emacsvox-maths) ms))
   ((numberp (emacsvox-maths-pause emacsvox-maths))
    (cl-incf (emacsvox-maths-pause emacsvox-maths) ms))
   (t (error "Invalid pause %s set earlier."
             (emacsvox-maths-pause emacsvox-maths)))))

(defun emacsvox-maths-handle-error (contents)
  "Display error message."
  (tts-notify
   (pcase (car contents)
     ((or "38" "UP") "Top of tree")
     ((or "39" "RIGHT") "Last node at this level")
     ((or "40" "DOWN") "Bottom of tree")
     ((or "37" "LEFT") "First node at this level")
     (msg msg))))

(defun emacsvox-maths-handle-parse-error (contents)
  "Display parse-error message."
  (message "%s" contents))

(defun emacsvox-maths-handle-welcome (contents)
  "Handle welcome message."
  (message "%s" contents))

;;;  Map Handlers:

(cl-loop
 for f in
 '(exp pause text error welcome parse-error)
 do
 (emacsvox-maths-handler-set
  f
  (intern (format "emacsvox-maths-handle-%s"  (symbol-name f)))))

;;;  Process Filter:

(defun emacsvox-maths-read-output ()
  "Parse and return one complete chunk of output. Throws an error on an
incomplete parse, that is expected to be caught by the caller."
   ;;; return first sexp and move point
  (emacsvox-maths-parse (read (current-buffer))))

(defvar-local emacsvox-maths--requests nil
  "Requests in the client buffer, starting with the one awaiting a reply.")

(defvar-local emacsvox-maths--expression nil
  "Non-nil for a submitted expression, with its speech marks in the tail.")

(defun emacsvox-maths--send-first (process)
  "Send the next request to PROCESS and retain only its speech marks."
  (let ((entry (car emacsvox-maths--requests)))
    (when entry
      (let ((request (car entry)))
        (setcar entry nil)
        (condition-case err
            (process-send-string process request)
          (error
           (setq emacsvox-maths--requests nil)
           (signal (car err) (cdr err))))))))

(defun emacsvox-maths--marks (text)
  "Retain speech protection and explicit mutes when TEXT is reformatted."
  (when (stringp text)
    (append
     (when (emacsvox-aural--marked-string-p text)
       (list 'emacsvox-aural--password-source (emacsvox-aural--printed-mask text t)))
     (when (cl-loop for (_ _ props) in (object-intervals text)
                    for voice = (plist-get props 'personality)
                    for mirror = (plist-get props 'emacsvox--overlay-personality)
                    thereis (or (emacsvox-aural-voice-inaudible-p voice)
                                (and (consp mirror) (equal voice (car mirror))
                                     (emacsvox-aural-voice-inaudible-p (cdr mirror)))))
       '(personality inaudible)))))

(defun emacsvox-maths--send (command &optional input)
  "Send COMMAND in order, keeping the speech marks of its own INPUT.
The server reads one request at a time.  Commands sent together can
arrive as one TeX expression."
  (unless emacsvox-maths
    (user-error "Enter an expression first with M-x emacsvox-maths-enter"))
  (unless (emacsvox-maths--running-p)
    (user-error "Maths disconnected. Enter the expression again with M-x emacsvox-maths-enter"))
  (let* ((process (emacsvox-maths-client-process emacsvox-maths))
         (marks (emacsvox-maths--marks input)))
    (with-current-buffer (process-buffer process)
      (unless (or input emacsvox-maths--expression)
        (user-error "Enter an expression first with M-x emacsvox-maths-enter"))
      (let ((entry (list (cons (substring-no-properties command)
                               (if input marks (cdr emacsvox-maths--expression))))))
        (if emacsvox-maths--requests
            (setq emacsvox-maths--requests (nconc emacsvox-maths--requests entry))
          (setq emacsvox-maths--requests entry)
          (emacsvox-maths--send-first process))
        (when input (setq emacsvox-maths--expression (cons t marks)))))))

(defun emacsvox-maths--receive (process reply)
  "Consume one complete REPLY from PROCESS before sending the next request."
  (let* ((entry (and (not (eq (car-safe reply) 'welcome)) (car emacsvox-maths--requests)))
         (emacsvox-maths--reply-marks (cdr entry)))
    (unwind-protect
        (setf (emacsvox-maths-result emacsvox-maths) (emacsvox-maths-parse reply))
      (when entry
        (pop emacsvox-maths--requests)
        (emacsvox-maths--send-first process)))))

(defun emacsvox-maths-process-filter (proc string)
  "Handle process output from Node math-server.
All complete chunks of output are consumed. Partial output is
left for next run."
  (when (and emacsvox-maths (eq proc (emacsvox-maths-client-process emacsvox-maths))
             (buffer-live-p (process-buffer proc)))
    (with-current-buffer (process-buffer proc)
      (let ((moving (= (point) (process-mark proc))))
        (save-excursion
          (goto-char (process-mark proc))
          (insert string)
          (set-marker (process-mark proc) (point))
          (goto-char (point-min))
          (catch 'partial
            (while (not (eobp))
              (skip-chars-forward " \t\r\n")
              (delete-region (point-min) (point))
              (unless (eobp)
                (let ((reply (condition-case nil
                                 (read (current-buffer))
                               (end-of-file (throw 'partial nil)))))
                  ;; A rendering error must not replay this value with
                  ;; the next request's marks.
                  (delete-region (point-min) (point))
                  (emacsvox-maths--receive proc reply))))))
        (when moving (goto-char (process-mark proc)))))))

;;;  Setup:

(defvar emacsvox-maths-server-program
  (expand-file-name "../js/node/math-server.js" emacsvox-lisp-directory)
  "NodeJS implementation of math-server.")
(declare-function emacsvox--report-process-start "emacsvox-advice-messages" (text module &optional facts))

(defun emacsvox-maths--await-server (process)
  "Confirm that PROCESS owns the listening socket before connecting."
  (let ((deadline (+ (float-time) 5)) status)
    (while (and (not status) (process-live-p process) (< (float-time) deadline))
      (accept-process-output process 0.1 nil t)
      (with-current-buffer (process-buffer process)
        (save-excursion
          (goto-char (point-min))
          (when (re-search-forward
                 (regexp-opt '("Math server running at port 5000" "EADDRINUSE"
                               "Cannot find module" "MODULE_NOT_FOUND")) nil t)
            (setq status (match-string-no-properties 0))))))
    (cond
     ((equal status "EADDRINUSE")
      (user-error "Maths port 5000 is busy. Close the other Maths server before restarting"))
     ((member status '("Cannot find module" "MODULE_NOT_FOUND"))
      (user-error "Maths needs its Node packages. Run npm ci in js/node and restart Maths"))
     ((not (and (process-live-p process) (equal status "Math server running at port 5000")))
      (user-error "Maths did not start. Check the Node installation and run M-x emacsvox-maths-restart")))))

(defun emacsvox-maths--connect ()
  "Start the local Maths helper and connect only after it is listening."
  (let ((server (generate-new-buffer "*Server-Maths*"))
        (stream (generate-new-buffer "*Client-Math*"))
        (process-environment (copy-sequence process-environment))
        process client connected)
    (unwind-protect
        (progn
          (setenv "EMACSVOX_MATHS_LOCAL" "1")
          (make-comint-in-buffer "Server-Maths" server emacsvox-maths-inferior-program nil
                                 emacsvox-maths-server-program)
          (setq process (get-buffer-process server))
          (emacsvox-maths--await-server process)
          (setq client (open-network-stream "Client-Math" stream "127.0.0.1" 5000))
          (set-process-filter client #'emacsvox-maths-process-filter)
          (setq emacsvox-maths
                (make-emacsvox-maths
                 :output (emacsvox-maths-setup-output)
                 :server-buffer server :server-process process
                 :client-process client :client-buffer stream))
          (setq connected t))
      (unless connected
        (dolist (buffer (list stream server))
          (when (buffer-live-p buffer)
            (when-let* ((proc (get-buffer-process buffer))) (delete-process proc))
            (kill-buffer buffer)))))))

(defun emacsvox-maths--running-p ()
  "Return non-nil if both ends of the current session are live."
  (and emacsvox-maths
       (processp (emacsvox-maths-server-process emacsvox-maths))
       (processp (emacsvox-maths-client-process emacsvox-maths))
       (process-live-p (emacsvox-maths-server-process emacsvox-maths))
       (process-live-p (emacsvox-maths-client-process emacsvox-maths))
       (buffer-live-p (process-buffer (emacsvox-maths-client-process emacsvox-maths)))))

;;;###autoload
(defun emacsvox-maths-start ()
  "Start Maths server bridge."
  (interactive)
  (unless (emacsvox-maths--running-p)
    (unless (and emacsvox-maths-inferior-program (executable-find emacsvox-maths-inferior-program))
      (user-error "Maths needs Node.js. Put node on your executable path and restart Emacs"))
    (unless (and (file-regular-p emacsvox-maths-server-program)
                 (file-readable-p emacsvox-maths-server-program))
      (user-error "Maths needs math-server.js. Check emacsvox-maths-server-program"))
    (when emacsvox-maths (emacsvox-maths-shutdown))
    (let ((command ems--interactive-fn-name))
      (emacsvox-maths--connect)
      (when (and (memq command '(emacsvox-maths-start emacsvox-maths-restart))
                 (emacsvox-maths--running-p) (ems-interactive-p command))
        (emacsvox--report-process-start "Started Maths server and client." 'maths)))))

(defun emacsvox-maths-shutdown ()
  "Shutdown client and server processes."
  (interactive)
  (when emacsvox-maths
    (let ((session emacsvox-maths))
      (setq emacsvox-maths nil)
      (dolist (process (list (emacsvox-maths-client-process session)
                             (emacsvox-maths-server-process session)))
        (when (and (processp process) (process-live-p process)) (delete-process process)))
      (dolist (buffer (list (emacsvox-maths-server-buffer session)
                            (emacsvox-maths-client-buffer session)))
        (when (buffer-live-p buffer) (kill-buffer buffer)))
      (when (ems-interactive-p 'emacsvox-maths-shutdown)
        (message "Shutdown Maths server and client.")))))

(defun emacsvox-maths-flush-output ()
  "Flush client buffer if things go out of sync."
  (interactive)
  (unless (emacsvox-maths--running-p)
    (user-error "Maths is not running. Use M-x emacsvox-maths-start first"))
  (with-current-buffer (process-buffer (emacsvox-maths-client-process emacsvox-maths))
    (unless (zerop (buffer-size))
      (erase-buffer)
      (when (ems-interactive-p 'emacsvox-maths-flush-output)
        (message "Flushed client buffer.")))))

(defun emacsvox-maths-ensure-server ()
  "Start up Maths Server bridge if not already running."
  
  (unless (emacsvox-maths--running-p) (emacsvox-maths-start)))

(defun emacsvox-maths-restart ()
  "Restart Node math-server if running. Otherwise starts a new one."
  (interactive)
  (emacsvox-maths-shutdown)
  (emacsvox-maths-start))

;;;  Navigators:

(declare-function calc-locate-cursor-element "calc-yank" (pt))
(declare-function calc-cursor-stack-index "calc" (&optional index))
(declare-function calc-stack-size "calc" ())

(defun emacsvox-maths-guess-calc ()
  "Guess expression to speak in calc buffers.
Set calc-language to tex to use this feature."
  (cl-assert (eq major-mode 'calc-mode) nil "This is not a Calc buffer.")
  (require 'calc-yank)
  (save-excursion
    (let ((level (max 1 (calc-locate-cursor-element (point)))))
      (when (<= level (calc-stack-size))
        (calc-cursor-stack-index level)
        (when (looking-at "[ \t]*[0-9]+:[ \t]+")
          (goto-char (match-end 0)))
        (let ((begin (point)))
          (calc-cursor-stack-index (1- level))
          (string-trim (emacsvox-aural-source-substring begin (point))))))))

;; Guess expression from sage

(declare-function emacsvox-sage-get-output-as-latex "emacsvox-sage" nil)

(defun emacsvox-maths-guess-sage ()
  "Guess expression to speak in sage-mode buffers."
  (cl-assert
   (eq major-mode 'sage-shell:sage-mode) nil "This is not a Sage buffer.")
  (sit-for 0.1)
  (emacsvox-sage-get-output-as-latex))

;; Helper: Guess current math expression from TeX/LaTeX

(defun emacsvox-maths--tex-end (closing)
  "Find CLOSING outside comments and escaped TeX characters."
  (catch 'found
    (while (search-forward closing nil t)
      (let ((pos (- (point) (length closing))))
        (unless (save-excursion
                  (goto-char pos)
                  (or (nth 4 (syntax-ppss))
                      (cl-oddp (skip-chars-backward "\\\\"))))
          (throw 'found pos))))))

(defun emacsvox-maths-guess-tex ()
  "Extract math content around point."
  (cl-assert (require 'texmathp) nil "Install package auctex to get texmathp")
  (save-excursion
    (save-match-data
      (when (texmathp)
        (let* ((delimiter (car texmathp-why)) (start (cdr texmathp-why))
               (close (pcase delimiter
                        ((or "$" "$$") delimiter)
                        ("\\(" "\\)") ("\\[" "\\]")))
               (environment (and (not close) (stringp delimiter)
                                 (format "\\begin{%s}" delimiter)))
               (open (if close delimiter environment)))
          (when (and open start (<= (point-min) start (point-max)))
            (goto-char start)
            (when (looking-at-p (regexp-quote open))
              (forward-char (length open))
              (let* ((begin (point))
                     (end (emacsvox-maths--tex-end
                           (or close (format "\\end{%s}" delimiter)))))
                (when end
                  ;; An alignment needs its environment to interpret & and \\.
                  (if (or close (member delimiter '("equation" "equation*" "displaymath" "math")))
                      (emacsvox-aural-source-substring begin end)
                    (emacsvox-aural-source-substring start (point))))))))))))

(defun emacsvox-maths--alt ()
  "Return alt text with the speech marks of the image at point."
  (when-let* ((alt (get-text-property (point) 'shr-alt))
              ((and (stringp alt) (not (string-blank-p alt))
                    (not (equal alt "No image under point")))))
    (let* ((start (previous-single-property-change (1+ (point)) 'shr-alt nil (point-min)))
           (end (next-single-property-change (point) 'shr-alt nil (point-max)))
           (source (emacsvox-aural-source-substring start end))
           (marks (emacsvox-maths--marks (concat source alt))))
      (if marks (apply #'propertize alt marks) alt))))

(defun emacsvox-maths-guess-input ()
  "Examine current mode, text around point etc. to guess Math content to read."
  
  (unless emacsvox-maths (emacsvox-maths-start))
  (setf
   (emacsvox-maths-input emacsvox-maths)
   (cond
    ((eq major-mode 'calc-mode)
     (emacsvox-maths-guess-calc))
    ((eq major-mode 'sage-shell:sage-mode)
     (emacsvox-maths-guess-sage))
    ((and (derived-mode-p 'tex-mode 'plain-tex-mode 'latex-mode 'ams-tex-mode 'TeX-mode 'LaTeX-mode)
          (require 'texmathp nil t))
     (emacsvox-maths-guess-tex))
    ((derived-mode-p 'eww-mode) (emacsvox-maths--alt))
    (t
     (read-from-minibuffer
      "Maths: " nil nil nil nil
      (when mark-active (buffer-substring (region-beginning)(region-end))))))))

;;;###autoload
(defun emacsvox-maths-enter-guess ()
  "Send the guessed  LaTeX expression to Maths server. "
  (interactive)
  
  (let ((input (emacsvox-maths-guess-input)))
    (unless (and input (not (string-blank-p input)))
      (user-error "No expression here. Move inside one or use M-x emacsvox-maths-enter"))
    (emacsvox-maths-enter input)))

;;;###autoload
(defun emacsvox-maths-enter (latex)
  "Send a LaTeX expression to Maths server,
 guess  based on context. "
  (interactive (list (emacsvox-maths-guess-input)))
  
  (when (or (null latex) (string= "" latex))
    (setq latex (read-from-minibuffer "Enter expression:")))
  (when (string-blank-p latex) (user-error "Enter a nonempty Maths expression"))
  (emacsvox-maths-ensure-server)
  (emacsvox-maths--send (format "enter: %s" latex) latex)
  (setf (emacsvox-maths-input emacsvox-maths) latex))

(cl-loop
 for move in
 '("left" "right" "up" "down" "root" "depth")
 do
 (eval
  `(defun ,(intern (format "emacsvox-maths-%s" move)) ()
     ,(format "Move %s in current Math expression. (auto-generated)" move)
     (interactive)
     
     (emacsvox-maths--send ,(format "%s:\n" move)))))

;;;  Output: spoken-math mode:

(define-derived-mode emacsvox-maths-spoken-mode special-mode
  "Spoken Math On The Complete Audio Desktop"
  "Special mode for interacting with Spoken Math.

This mode is used by the special buffer that displays spoken math
returned from the Node server.
This mode is similar to Emacs' `view-mode'.
see the key-binding list at the end of this description.
Emacs online help facility to look up help on these commands.

\\{emacsvox-maths-spoken-mode-map}"
  (goto-char (point-min))
  (setq header-line-format "Spoken Math")
  (modify-syntax-entry 10 ">"))
(cl-declaim (special emacsvox-maths-spoken-mode-map))
(cl-loop
 for b in
 '(
   ("[" backward-page)
   ("]" forward-page)
   ("j" emacsvox-maths-down)
   ("k" emacsvox-maths-up)
   ("h" emacsvox-maths-left)
   ("l" emacsvox-maths-right)
   )
 do
 (emacsvox-keymap-update emacsvox-maths-spoken-mode-map b))

(defun emacsvox-maths-setup-output ()
  "Set up output buffer for displaying spoken math."
  (let ((buffer (get-buffer "*Spoken Math*")))
    (if (and buffer (with-current-buffer buffer (derived-mode-p 'emacsvox-maths-spoken-mode)))
        buffer
      (with-current-buffer (generate-new-buffer "*Spoken Math*")
        (emacsvox-maths-spoken-mode)
        (current-buffer)))))

(declare-function emacsvox-speak--destination "emacsvox-speak-status" (icon &optional all))

(defun emacsvox-maths-switch-to-output ()
  "Switch to output buffer."
  (interactive)
  (let ((before (selected-window)) (buffer (current-buffer))
        (output (if emacsvox-maths (emacsvox-maths--output-buffer)
                  (get-buffer "*Spoken Math*"))))
    (unless (and output (with-current-buffer output (derived-mode-p 'emacsvox-maths-spoken-mode)))
      (user-error "No Maths output. Enter an expression with M-x emacsvox-maths-enter"))
    (prog1 (pop-to-buffer output)
      (when (and (ems-interactive-p 'emacsvox-maths-switch-to-output)
                 (or (not (eq before (selected-window))) (not (eq buffer (current-buffer)))))
        (emacsvox-speak--destination 'select-object)))))

;;;  Helpers:

(defun emacsvox-maths-speak-alt ()
  "Speak alt text as Maths.
For use on Wikipedia pages  for example."
  (interactive)
  (if-let* (((derived-mode-p 'eww-mode)) (alt (emacsvox-maths--alt)))
      (emacsvox-maths-enter alt)
    (user-error "Move to an image with alternative text in EWW first")))

;;;  Advice Preview:

(defun emacsvox--advice-preview-at-point-after (&rest _)
  "Also preview using speech."
  (when
      (and (ems-interactive-p 'preview-at-point) emacsvox-maths
           (process-live-p
            (emacsvox-maths-client-process emacsvox-maths)))
    (let
        ((preview-state
          (mapcar #'(lambda (o) (overlay-get o 'preview-state))
                  (overlays-at (point)))))
      (when-let* (((cl-some #'identity preview-state))
                  (latex (emacsvox-maths-guess-tex))
                  ((not (string-blank-p latex))))
        (emacsvox-maths-enter latex)))))

(defconst emacsvox-maths--advice
  '((preview-at-point :after emacsvox--advice-preview-at-point-after))
  "Current Maths integration targets and their native advice functions.")

(defun emacsvox-maths--install-advice ()
  "Install native advice for loaded preview commands."
  (dolist (entry emacsvox-maths--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target where function '((name . emacsvox-maths)))))))

(with-eval-after-load 'preview
  (emacsvox-maths--install-advice))

(emacsvox-maths--install-advice)

(provide 'emacsvox-maths)

;;; emacsvox-maths.el ends here

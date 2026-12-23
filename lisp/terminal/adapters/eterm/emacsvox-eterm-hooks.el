;;; emacsvox-eterm-hooks.el --- Observe Emacs Term processes  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Bart Bunting
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Bart Bunting <bart@ursys.com.au>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, Audio Desktop, terminals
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

;; Observe Term's process buffer at its own redraw boundary.  The
;; terminal reader owns collection, speech, input privacy and timers.

;;; Code:

(require 'emacsvox-terminal)
(require 'emacsvox-terminal-line-feedback)
(require 'emacsvox-eterm-pointer)

(defvar term-home-marker)
(defvar term-pending-delete-marker)
(defvar term-buffer-maximum-size)
(defvar term-width)
(defvar term-height)
(defvar emacsvox-eterm-autospeak)

(defvar-local emacsvox-eterm--private-echo nil
  "Overlay covering a possible private echo until the next hard break.")

(defun emacsvox-eterm--end-private-echo ()
  "Keep existing cells protected until Term replaces or trims them."
  (when emacsvox-eterm--private-echo
    (overlay-put emacsvox-eterm--private-echo 'evaporate t)
    (setq emacsvox-eterm--private-echo nil)))

(defun emacsvox-eterm--cover-private-echo ()
  "Conceal a delayed echo through soft wraps, stopping before the reply.
Term normally removes an echo at the line break.  It can only match a
single physical line.  Compare the count of pending echoes without
reading or retaining their contents.  Return the start of the reply
only when Term removed the entire echo and its newline."
  (when-let* ((cover emacsvox-eterm--private-echo)
              (start (overlay-start cover))
              (cursor (emacsvox-eterm--cursor)))
    (if (< (length term-kill-echo-list) (overlay-get cover 'pending))
        (prog1 (and (= start (overlay-end cover)) start)
          (emacsvox-eterm--end-private-echo))
      (save-excursion
        (goto-char cursor)
        (let ((end (min (pos-eol) (emacsvox-eterm--display-end))))
          (goto-char start)
          (when (< start end)
            (let ((break (emacsvox-terminal--forward-output-line end nil)))
              (move-overlay cover start (if break (1- (point)) end))
              (when break (emacsvox-eterm--end-private-echo)))))))))

(defun emacsvox-eterm--seed-display ()
  "Start comparisons at the process display, leaving old scrollback alone."
  (let ((views (emacsvox-terminal--layout-views (emacsvox-terminal--capture-screen))))
    (emacsvox-terminal--publish-views (plist-get views :active) (plist-get views :outer))))

(defun emacsvox-eterm--display-controls ()
  "Remember display requests for the same child across a Term mode reset."
  (when (and (emacsvox-terminal--attached-p emacsvox-eterm--adapter)
             emacsvox-terminal--active-process)
    (cons emacsvox-terminal--active-process (emacsvox-eterm--save-controls))))

(defun emacsvox-eterm--start (&optional late controls)
  "Begin observing the current child, optionally attaching LATE.
Restore CONTROLS only when they came from this process."
  (when-let* ((process (get-buffer-process (current-buffer)))
              ((or (zerop emacsvox-terminal--generation)
                   (not (eq process emacsvox-terminal--active-process)))))
    (emacsvox-eterm--end-private-echo)
    (emacsvox-eterm--reset-display late (and (eq process (car controls)) (cdr controls)))
    (emacsvox-terminal--begin-process process #'emacsvox-eterm--seed-display late)))

(defun emacsvox-eterm--setup (controls)
  "Install process observation in a Term buffer with prior CONTROLS."
  (emacsvox-terminal--use-terminal-speech)
  (emacsvox-terminal--setup emacsvox-eterm--adapter)
  (emacsvox-terminal--set-autospeak
   (and emacsvox-eterm-autospeak emacsvox-terminal-autospeak) 'emacsvox-eterm-autospeak)
  (add-hook 'term-exec-hook #'emacsvox-eterm--start nil t)
  (emacsvox-eterm--start t controls))


(defun emacsvox-eterm--exiting (process _message)
  "Finish PROCESS before Term drops the cursor and inserts an exit notice."
  (when (and (memq (process-status process) '(exit signal))
             (buffer-live-p (process-buffer process)))
    (with-current-buffer (process-buffer process)
      (when (emacsvox-terminal--attached-p emacsvox-eterm--adapter)
        (emacsvox-terminal--finish-process process)))))

(defun emacsvox-eterm--invisible (original &rest arguments)
  "Pass ARGUMENTS to ORIGINAL with observation disabled in the target buffer."
  (let ((buffer (if-let* ((process (nth 1 arguments)))
                    (process-buffer process) (current-buffer))))
    (if (and (buffer-live-p buffer)
             (with-current-buffer buffer (emacsvox-terminal--attached-p emacsvox-eterm--adapter)))
        (with-current-buffer buffer
          (let ((start (copy-marker (emacsvox-eterm--cursor)))
                (generation emacsvox-terminal--generation)
                (count (length term-kill-echo-list)))
            (unwind-protect
                (prog1 (emacsvox-terminal--protect-input
                        (lambda () (apply original arguments))
                        (and (ems-interactive-p 'term-send-invisible)
                             #'emacsvox-terminal--present-protected-input))
                  (when (and (= generation emacsvox-terminal--generation) (marker-buffer start))
                    (emacsvox-eterm--end-private-echo)
                    (setq emacsvox-eterm--private-echo (make-overlay start start))
                    (overlay-put emacsvox-eterm--private-echo 'emacsvox-terminal--concealed t)
                    (overlay-put emacsvox-eterm--private-echo 'pending (1+ count))
                    (emacsvox-eterm--cover-private-echo)))
              (set-marker start nil))))
      (apply original arguments))))

(defun emacsvox-eterm--begin-render ()
  "Record the last rendered boundary before Term processes output.
Term removes the submitted local copy at the next write, then the
program can echo the line.  Start at the mark preceding that copy."
  (let ((pending (marker-position term-pending-delete-marker)))
    (emacsvox-terminal--remember-exit-position)
    (emacsvox-terminal--begin-append
     term-home-marker (or pending (emacsvox-eterm--cursor))
     (or pending (emacsvox-eterm--display-end))
     (cons term-width term-height) (emacsvox-eterm--alternate-p))))

(defun emacsvox-eterm--end-render (before)
  "Collect output after the write begun at BEFORE and publish the new grid."
  (let ((cursor (emacsvox-eterm--cursor)))
    (emacsvox-eterm--follow-cursor cursor)
    (when-let* ((reply (emacsvox-eterm--cover-private-echo))
                ((emacsvox-terminal--protected-row-p))
                ((= reply (plist-get before :anchor)))
                ((<= reply cursor)))
      ;; Term consumed the newline along with the echo.  The following
      ;; reply can therefore start partway through the prompt row.
      (emacsvox-terminal--resume-redraw reply)
      (setf (plist-get before :cursor) reply))
    (emacsvox-terminal--observe-append
     before (point-min) term-home-marker cursor (emacsvox-eterm--display-end)
     (cons term-width term-height) (emacsvox-eterm--alternate-p))
    (emacsvox-terminal--update)))

(defun emacsvox-eterm--observation-failed ()
  "Discard an incomplete observation without logging program text."
  (emacsvox-terminal--append-failed)
  (emacsvox-terminal--cancel-quiescence)
  (emacsvox-aural-diagnostic-log-event
   'eterm-output-observation :decision 'discarded :reason 'observation-error
   :generation emacsvox-terminal--generation :terminal-id emacsvox-terminal--id))

(defun emacsvox-eterm--write (original process output before)
  "Observe scrollback trimming while ORIGINAL renders PROCESS's OUTPUT.
Term removes complete lines from the start of the buffer before the
filter returns.  Adjust BEFORE only for an observed prefix deletion."
  (if (not (and before (> term-buffer-maximum-size 0)))
      (funcall original process output)
    (let* ((buffer (current-buffer))
           (trimmed 0) pending resume
           (before-change-functions
            (cons (lambda (start end)
                    (when (and (< start end) (eq buffer (current-buffer)) (= start (point-min)))
                      (setq pending (- end start)
                            resume (emacsvox-terminal--prepare-result-trim end))))
                  before-change-functions))
           (after-change-functions
            (cons (lambda (start end old)
                    (when (and pending (eq buffer (current-buffer)))
                      (when (and (= start end (point-min)) (= pending old))
                        (cl-incf trimmed old)
                        (when resume (funcall resume)))
                      (setq pending nil resume nil)))
                  after-change-functions)))
      (prog1 (funcall original process output)
        (when (> trimmed 0)
          (emacsvox-terminal--trim-append before trimmed))))))

(defun emacsvox-eterm--render (original process output)
  "Observe OUTPUT in PROCESS's buffer around one call to ORIGINAL."
  ;; A start file can deliver output before the exec hook runs.
  (unless (eq process emacsvox-terminal--active-process) (emacsvox-eterm--start))
  (let* ((generation emacsvox-terminal--generation)
         ;; This marker advances through the program's write and stops
         ;; before any local draft that Term set aside.
         (limit (and (term-in-line-mode) (copy-marker (process-mark process) t)))
         events
         (before (condition-case nil
                     (progn
                       (setq events (emacsvox-eterm--observe-controls output))
                       (emacsvox-eterm--begin-render))
                   (error (emacsvox-eterm--observation-failed) nil))))
    (unwind-protect
        (prog1 (emacsvox-eterm--write original process output before)
          (when (and before (= generation emacsvox-terminal--generation)
                     (eq process emacsvox-terminal--active-process))
            (condition-case nil
                (progn
                  ;; Term has already rung its configured bell.  Observe it
                  ;; before deciding whether a pending edit was confirmed.
                  (when (and (memq 'bell events) (not (emacsvox-terminal--protected-row-p)))
                    (emacsvox-terminal--bell))
                  (when limit
                    (emacsvox-eterm--join-draft limit (memq 'erase-line events))
                    (emacsvox-eterm--remember-lower-grid limit))
                  (emacsvox-eterm--end-render before))
              (error (emacsvox-eterm--observation-failed)))))
      (when limit (set-marker limit nil))
      (when before (set-marker (plist-get before :anchor) nil)))))

(defun emacsvox--advice-term-emulate-terminal-around (original process output)
  "Let Term render OUTPUT from PROCESS once, then update its shared reader."
  (when (process-live-p process)
    (let ((buffer (process-buffer process)))
      (if (not (buffer-live-p buffer))
          (funcall original process output)
        (with-current-buffer buffer
          (if (and (emacsvox-terminal--attached-p emacsvox-eterm--adapter)
                   (eq process (get-buffer-process buffer))
                   (not emacsvox-terminal--secure-input-active-p))
              (prog1
                  (save-restriction
                    (widen)
                    (emacsvox-eterm--render original process output))
                (emacsvox-terminal--restore-draft-restriction))
            (funcall original process output)))))))

(defun emacsvox-eterm--handle-control-p (process params command)
  "Allow Term to handle COMMAND with PARAMS from PROCESS.
Emacs 30 reads the private query CSI ? 996 n from tmux as CSI 0 n.
Its cursor reply can leave a stray R in shell input.  Ignore that
form while preserving genuine cursor queries, CSI 6 n."
  (not (and (eq command ?n) (equal params '(0))
            (eq process emacsvox-terminal--active-process)
            (emacsvox-terminal--attached-p emacsvox-eterm--adapter))))

(defun emacsvox-eterm--install-hooks ()
  "Observe Term output, process exit and hidden input."
  (emacsvox-eterm--install-display)
  ;; Emacs 31 recognises and ignores unsupported private queries itself.
  (when (< emacs-major-version 31)
    (advice-add 'term-handle-ansi-escape :before-while #'emacsvox-eterm--handle-control-p))
  (advice-add 'term-emulate-terminal :around #'emacsvox--advice-term-emulate-terminal-around)
  (advice-add 'term-sentinel :before #'emacsvox-eterm--exiting)
  (advice-add 'term-send-invisible :around #'emacsvox-eterm--invisible))

(provide 'emacsvox-eterm-hooks)
;;; emacsvox-eterm-hooks.el ends here

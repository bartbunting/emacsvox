;;; emacsvox-ghostel.el --- Speech access to Ghostel terminals  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Emacsvox contributors
;; Maintainer: Emacsvox contributors
;; Keywords: accessibility, terminals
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
;;
;; Follow the rendered cursor and shell marks in Ghostel.  Each keyboard
;; command still sends its own input.  The terminal readers share speech
;; settings, application profiles, multiplexer feedback and screen review
;; with EAT.  Loading this adapter never starts a terminal or installs its
;; native module.

;;; Code:

(require 'emacsvox-ghostel-input)

(defvar ghostel-password-prompt-functions)
(defvar ghostel-program-status)
(defvar ghostel-status-inhibit-notify)
(defvar emacsvox-speak-messages)
(defvar ghostel--pending-redraw)
(defvar ghostel--redraw-timer)
(defvar ghostel--process)
(defvar ghostel--term-cols)
(defvar ghostel--term-rows)
(declare-function ghostel-alt-screen-p "ghostel" ())
(declare-function ghostel-status-app "ghostel-status" (id &optional records))
(declare-function ghostel-status-reporting-p "ghostel-status" ())

(defun emacsvox-ghostel--seed-display ()
  "Establish an empty baseline for a new terminal in this buffer."
  (emacsvox-ghostel--reset-display)
  (emacsvox-terminal--anchor (point-min))
  (emacsvox-terminal--publish-views
   (emacsvox-terminal--snapshot
    (point-min) (point-min) (point-min) '(0 . 0)
    (cons ghostel--term-cols ghostel--term-rows) :unknown nil nil nil)
   nil))

(defun emacsvox-ghostel--start ()
  "Seed the terminal before spawn, deferring feedback until it succeeds."
  (emacsvox-terminal--begin-process :pending #'emacsvox-ghostel--seed-display))

(defun emacsvox-ghostel--bridge (buffer)
  "Begin a new session for the process-free terminal in BUFFER."
  (with-current-buffer buffer
    (when emacsvox-ghostel--active
      (emacsvox-terminal--begin-process nil #'emacsvox-ghostel--seed-display)))
  buffer)

(defun emacsvox-ghostel--end-bridge ()
  "Cancel pending feedback when a bridged terminal becomes read-only."
  (when emacsvox-ghostel--active (emacsvox-terminal--cancel-process)))

(defun emacsvox-ghostel--pipe-result (event)
  "Decode the child result in EVENT when the native event pipe closes.
The pipe always closes normally.  A native signal and a numeric exit
of 128 plus that signal are indistinguishable."
  (save-match-data
    (let ((case-fold-search nil))
      (cond
       ((member event '("finished\n" "finished")) '(exit . 0))
       ((and (stringp event)
             (string-match (rx bos "exited abnormally with code "
                               (group (in "1-9") (* (in "0-9"))) (? "\n") eos) event))
        (cons 'exit (string-to-number (match-string 1 event))))
       (t '(unknown))))))

(defun emacsvox-ghostel--event-pipe-p (process)
  "Whether PROCESS carries events from a native child."
  (and process (eq (process-type process) 'pipe)))

(defun emacsvox-ghostel--exit (buffer event)
  "Finish the child in BUFFER using its status or the native pipe EVENT."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when-let* ((process (bound-and-true-p ghostel--process))
                  ((and emacsvox-ghostel--active (not (process-live-p process)))))
        (emacsvox-terminal--confirm-process process)
        (emacsvox-terminal--finish-process
         process (when (emacsvox-ghostel--event-pipe-p process)
                   (emacsvox-ghostel--pipe-result event)))))))

(defun emacsvox-ghostel--current-task ()
  "Prefer a waiting task or a new result to progress from its parent."
  (let ((root (assoc "" ghostel-program-status))
        (latest (car ghostel-program-status)))
    (or (seq-find (lambda (item) (eq (plist-get (cdr item) :state) 'blocked))
                  ghostel-program-status)
        (and (memq (plist-get (cdr latest) :state) '(done error)) latest)
        (and (not (eq (plist-get (cdr root) :state) 'idle)) root)
        (seq-find (lambda (item) (not (eq (plist-get (cdr item) :state) 'idle)))
                  ghostel-program-status))))

(defun emacsvox-ghostel--program-change (id old new)
  "Observe the change from OLD to NEW for Ghostel task ID."
  (when emacsvox-ghostel--active
    (emacsvox-terminal--check-origin)
    (cond
     ((emacsvox-ghostel--protected-p) (emacsvox-terminal--clear-program))
     ;; A focused Ghostel acknowledges a result immediately.  The root
     ;; becomes idle, then the prompt removes that idle record.  Keep the
     ;; result for speech and review until the next command starts.
     ((and (equal id (plist-get emacsvox-terminal--program :id))
           (memq (plist-get new :state) '(idle nil))
           (or (memq (plist-get old :state) '(done error))
               (and (null new) (emacsvox-terminal--program-result-p emacsvox-ghostel--status))))
      nil)
     (t
      (let* ((entry (emacsvox-ghostel--current-task))
             (record (copy-sequence (cdr entry))))
        (when (and entry (not (string-empty-p (car entry)))
                   (not (plist-get record :app)) (fboundp 'ghostel-status-app))
          (setq record (plist-put record :app (ghostel-status-app (car entry)))))
        ;; OSC 9;4 can say that progress paused without requesting input.
        (when (and (eq (plist-get record :state) 'blocked)
                   (fboundp 'ghostel-status-reporting-p) (not (ghostel-status-reporting-p)))
          (setq record (plist-put record :kind 'paused)))
        (emacsvox-terminal--program-update
         (car entry) record (bound-and-true-p ghostel-status-inhibit-notify)))))))

(defun emacsvox-ghostel--notify (original &rest arguments)
  "Let ORIGINAL show desktop notifications without echoing background text.
Ghostel can fall back to displaying ARGUMENTS in the echo area.  Leave
the display and desktop backend intact while the reader owns speech."
  (if (and emacsvox-ghostel--active
           (or (eq (plist-get emacsvox-terminal--program :source) 'report)
               (not (emacsvox-terminal--foreground-p))))
      (let ((emacsvox-speak-messages nil)) (apply original arguments))
    (apply original arguments)))

(defun emacsvox-ghostel--after-redraw (buffer &optional _force)
  "Observe BUFFER only after its native paint and cursor anchoring finish."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (and emacsvox-ghostel--active (not ghostel--pending-redraw))
        (emacsvox-terminal--confirm-process (bound-and-true-p ghostel--process))
        (save-excursion
          (save-restriction
            (widen)
            (when-let* ((cursor (emacsvox-ghostel--cursor)))
              (emacsvox-terminal--check-origin)
              (cond
               ((and (emacsvox-ghostel--protected-p) ghostel-password-prompt-functions)
                ;; Ghostel owns the password question.  Resume at the
                ;; first reply row, keeping the question in scrollback.
                (emacsvox-terminal--cancel-quiescence)
                (emacsvox-terminal--clear-program)
                (emacsvox-terminal--forget-input-echo 'protected)
                (emacsvox-terminal--anchor-input-row cursor))
               ((not (emacsvox-ghostel--blank-resize-p cursor))
                (emacsvox-ghostel--observe-output cursor)
                (emacsvox-terminal--update))))))))))

(defun emacsvox-ghostel--marked (kind _status)
  "Join a deferred shell mark of KIND to an already painted prompt.
An Emacs process or bridge can paint immediately, then report OSC 133
on the next event loop turn.  The native PTY delivers marks before
requesting a paint, so its current screen can still show the old prompt."
  (when (and emacsvox-ghostel--active (equal kind "A"))
    (emacsvox-ghostel--prompt-started)
    (unless (or ghostel--pending-redraw ghostel--redraw-timer
                (emacsvox-ghostel--event-pipe-p ghostel--process))
      (emacsvox-ghostel--after-redraw (current-buffer)))))

(defun emacsvox-ghostel--setup ()
  "Attach the shared terminal readers to one Ghostel buffer."
  (emacsvox-terminal--setup emacsvox-ghostel--adapter)
  (setq-local emacsvox-ghostel--active t
              emacsvox-aural-module 'eat
              emacsvox-aural-source-transform-function #'emacsvox-terminal--speech-text)
  (add-hook 'ghostel-pre-spawn-hook #'emacsvox-ghostel--start nil t)
  (add-hook 'ghostel-bell-functions #'emacsvox-terminal--bell 90 t)
  (add-hook 'ghostel-program-status-functions #'emacsvox-ghostel--program-change nil t)
  (add-hook 'ghostel-command-start-functions #'emacsvox-ghostel--started nil t)
  (add-hook 'ghostel-command-finish-functions #'emacsvox-ghostel--finished nil t)
  (add-hook 'ghostel-exit-functions #'emacsvox-ghostel--exit nil t))

(defun emacsvox-ghostel--install ()
  "Register only after Ghostel loads, including pre-existing terminals."
  (emacsvox-ghostel--install-input)
  (add-hook 'ghostel-mode-hook #'emacsvox-ghostel--setup)
  (when (fboundp 'ghostel-default-notify)
    (advice-add 'ghostel-default-notify :around #'emacsvox-ghostel--notify))
  (advice-add 'ghostel-make-terminal :filter-return #'emacsvox-ghostel--bridge)
  (advice-add 'ghostel-end-terminal :after #'emacsvox-ghostel--end-bridge)
  (advice-add 'ghostel--redraw-now :after #'emacsvox-ghostel--after-redraw)
  (advice-add 'ghostel--osc133-marker :after #'emacsvox-ghostel--marked)

  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (and (derived-mode-p 'ghostel-mode) (not emacsvox-ghostel--active))
        (emacsvox-ghostel--setup)
        ;; Make review available immediately without speaking old output.
        (when (bound-and-true-p ghostel-program-status)
          (let ((ghostel-status-inhibit-notify t))
            (emacsvox-ghostel--program-change nil nil nil)))
        (when-let* ((cursor (emacsvox-ghostel--cursor))
                    ((not (emacsvox-ghostel--protected-p))))
          (emacsvox-ghostel--observe-prompt (emacsvox-ghostel--prompt-bounds cursor) nil)
          (emacsvox-terminal--anchor cursor)
          (emacsvox-terminal--publish-views (emacsvox-terminal--capture-screen) nil))))))

(with-eval-after-load 'ghostel (emacsvox-ghostel--install))

(provide 'emacsvox-ghostel)
;;; emacsvox-ghostel.el ends here

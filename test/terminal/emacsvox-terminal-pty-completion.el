;;; emacsvox-terminal-pty-completion.el --- Tab in real line editors  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Bart Bunting
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Commentary:

;; Use private executable names so shell completion works independently
;; of installed tools.  Supply CORFU_DIR to include the graphical picker.

;;; Code:

(require 'emacsvox-advice-completion)
(require 'emacsvox-advice-editing)
(require 'emacsvox-speak-completion)
(defvar global-corfu-modes)
(defvar ghostel-line-mode-completion-at-point-functions)

(defun emacsvox-terminal-pty--move-draft ()
  "Print a notice and another prompt above the pending input."
  (let ((notice "\r\nnotice\r\nwork$ "))
    (pcase-exhaustive (getenv "EMACSVOX_TEST_TERMINAL")
      ("eterm" (term-emulate-terminal (get-buffer-process (current-buffer)) notice))
      ("eat" (let ((eat--pending-output-chunks (list notice)))
               (eat--process-output-queue (current-buffer))))
      ("ghostel" (ghostel-write-output notice)
       (ghostel--redraw-now (current-buffer) t)))))

(defun emacsvox-terminal-pty--complete-during-output (stage)
  "Move the draft during STAGE and check which provider completes the word."
  (insert "texin")
  (setq emacsvox-terminal-pty--events nil)
  (let* ((calls 0)
         (complete (lambda ()
                     (let ((start (point-min)) (end (point)))
                       (when (= 1 (cl-incf calls))
                         (emacsvox-terminal-pty--move-draft))
                       (should (equal (buffer-string) "texin"))
                       (when (eq stage 'read)
                         (buffer-substring-no-properties start end))
                       (unless (eq stage 'no-match)
                         (list start end '("texindex"))))))
         (fallback (lambda ()
                     (should (eq stage 'no-match))
                     (list (point-min) (point) '("texindex"))))
         (completion-at-point-functions (list complete fallback #'comint-completion-at-point))
         (ghostel-line-mode-completion-at-point-functions (list complete fallback)))
    (execute-kbd-macro (kbd "TAB"))
    (should (= calls (if (eq stage 'no-match) 1 2))))
  (should (string-match-p "notice\nwork\\$ texindex" (buffer-string)))
  (should (equal (mapcar #'cadr emacsvox-terminal-pty--events) '("texindex")))
  (should (string-suffix-p "Line mode. Tab completed the input"
                           (emacsvox-terminal--explain-view)))
  (delete-region (car (emacsvox-terminal--draft-at-point)) (point)))

(defun emacsvox-terminal-pty--moving-draft ()
  "Keep filtering and select a candidate after output moves the draft."
  (let* ((moved nil)
         (redraw
          (lambda ()
            (when (and completion-in-region-mode (not moved))
              (setq moved t)
              (emacsvox-terminal-pty--move-draft)))))
    (insert "evx")
    (setq emacsvox-terminal-pty--events nil)
    (unwind-protect
        (progn
          (add-hook 'post-command-hook redraw 95 t)
          (execute-kbd-macro (kbd "TAB - <down> <return>")))
      (remove-hook 'post-command-hook redraw t))
    (should moved)
    (should-not completion-in-region-mode)
    (should (member "evx-second, 2 of 2" (mapcar #'cadr emacsvox-terminal-pty--events)))
    (let ((start (car (emacsvox-terminal--draft-at-point))))
      (should (equal (buffer-substring-no-properties start (point)) "evx-second "))
      (delete-region start (point)))))

(defun emacsvox-terminal-pty--line-completion ()
  "Complete a command, then choose between two commands if Corfu is on."
  (let ((shell-tab (key-binding (kbd "TAB")))
        (term (derived-mode-p 'term-mode))
        (initial-corfu (bound-and-true-p corfu-mode))
        (exec-path (cons default-directory exec-path)))
    (dolist (name '("evx-first" "evx-second" "evxother"))
      (write-region "#!/bin/sh\nexit 0\n" nil name nil 'silent)
      (set-file-modes name #o700))
    (setenv "PATH" (concat default-directory path-separator (getenv "PATH")))
    (execute-kbd-macro (kbd (if term "C-c C-j" "C-c C-l")))
    (let ((start (point)))
      (insert "evx-f")
      (setq emacsvox-terminal-pty--events nil)
      (execute-kbd-macro (kbd "TAB"))
      (should (equal (buffer-substring-no-properties start (point)) "evx-first "))
      (should (equal (mapcar #'cadr emacsvox-terminal-pty--events) '("evx-first ")))
      (should (string-suffix-p "Line mode. Tab completed the input"
                               (emacsvox-terminal--explain-view)))
      (delete-region start (point))
      (when term
        (dolist (input '("" "evx-no-match"))
          (insert input)
          (let ((before (point)))
            (execute-kbd-macro (kbd "TAB"))
            (should-not completion-in-region-mode)
            (should (string-suffix-p (if (string-empty-p input)
                                         "Line mode. Tab ran indentation"
                                       "Line mode. No match. Tab ran indentation")
                                     (emacsvox-terminal--explain-view)))
            (should (string-match-p "\\`[ \t]+\\'" (buffer-substring before (point)))))
          (delete-region start (point))))
      (dolist (stage '(read return no-match))
        (emacsvox-terminal-pty--complete-during-output stage))
      (when (bound-and-true-p global-corfu-mode)
        (setq start (point))
        (let ((return (lookup-key corfu-map [return])))
          (dolist (key '("<return>" "RET"))
            (insert "evx-")
            (setq emacsvox-terminal-pty--events nil)
            (execute-kbd-macro (kbd "TAB <down>"))
            ;; Corfu can catch a display error and keep accepting keys.
            (should (frame-live-p corfu--frame))
            (should (frame-visible-p corfu--frame))
            (should (string-suffix-p "Line mode. Tab opened Corfu"
                                     (emacsvox-terminal--explain-view)))
            (execute-kbd-macro (kbd key))
            (should-not completion-in-region-mode)
            (should (equal (buffer-substring-no-properties start (point)) "evx-second "))
            (should (member "evx-second, 2 of 2" (mapcar #'cadr emacsvox-terminal-pty--events)))
            (delete-region start (point)))
          (should (eq return (lookup-key corfu-map [return])))
          (emacsvox-terminal-pty--moving-draft)
          (insert "evx-")
          (execute-kbd-macro (kbd (if term "TAB C-c C-k" "TAB C-c C-j")))
          (should-not completion-in-region-mode)
          (should (eq shell-tab (key-binding (kbd "TAB"))))
          (should (eq initial-corfu corfu-mode)))))))

(defun emacsvox-terminal-pty--check-corfu-preferences ()
  "Respect a local interface, mode exclusions and explicit Corfu toggles."
  (with-temp-buffer
    (rename-buffer "*read-only draft*" t)
    (let ((buffer-read-only t)) (global-corfu-mode-enable-in-buffer))
    (cl-flet ((complete () (emacsvox-terminal--complete-draft (lambda () corfu-mode))))
      (let ((global-corfu-modes nil)) (should-not (complete)))
      (setq-local completion-in-region-function #'ignore)
      (should-not (complete))
      (kill-local-variable 'completion-in-region-function)
      (dotimes (_ 2)
        (should (complete))
        (emacsvox-terminal--finish-draft)
        (should-not corfu-mode))
      (should (complete))
      (corfu-mode 1)
      (emacsvox-terminal--finish-draft)
      (should corfu-mode)
      ;; An independent completion may have taken over the same buffer.
      (save-window-excursion
        (switch-to-buffer (current-buffer))
        (insert "ev")
        (let ((completion-at-point-functions
               (list (lambda () (list (point-min) (point) '("eval" "event"))))))
          (unwind-protect
              (progn
                (completion-at-point)
                (should completion-in-region-mode)
                (emacsvox-terminal--finish-draft)
                (should completion-in-region-mode))
            (when completion-in-region-mode (corfu-quit)))))
      (corfu-mode -1)
      (should-not (complete)))))

(defun emacsvox-terminal-pty--test-completion ()
  "Use the normal interactive speech advice during this test only."
  (let* ((advice #'emacsvox--advice-completion-at-point-around)
         (installed (advice-member-p advice 'completion-at-point)))
    (unwind-protect
        (progn
          (unless installed (advice-add 'completion-at-point :around advice))
          (emacsvox-terminal-pty--run 'direct 'line-completion))
      (unless installed (advice-remove 'completion-at-point advice)))))

(ert-deftest emacsvox-terminal-pty-direct-line-completion ()
  (emacsvox-terminal-pty--test-completion))

(unless (string-empty-p (or (getenv "CORFU_DIR") ""))
  (ert-deftest emacsvox-terminal-pty-direct-line-completion-corfu ()
    (let* ((directory (expand-file-name (getenv "CORFU_DIR")))
           (load-path (cons directory load-path)))
      (require 'corfu)
      (emacsvox-terminal-test--check-load 'corfu-mode directory)
      (require 'emacsvox-corfu)
      (unwind-protect
          (progn
            (global-corfu-mode 1)
            (emacsvox-terminal-pty--check-corfu-preferences)
            (emacsvox-terminal-pty--test-completion))
        (global-corfu-mode -1)))))

(provide 'emacsvox-terminal-pty-completion)
;;; emacsvox-terminal-pty-completion.el ends here

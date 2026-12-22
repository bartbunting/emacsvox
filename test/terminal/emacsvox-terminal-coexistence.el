;;; emacsvox-terminal-coexistence.el --- Switch between terminal packages  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Commentary:

;; The terminal runner starts a fresh Emacs for each pair and order.  Load
;; the second buffer with a live display and pending speech in the first.
;; Use actual mode hooks and renderers with synthetic output and no shell.

;;; Code:

(require 'ert)
(require 'emacsvox)
(require 'emacsvox-terminal-test-support)

(defvar emacsvox-terminal-test--pair nil)

(defun emacsvox-terminal-test--package-feature (adapter)
  "Return the Emacs package that loads ADAPTER."
  (if (eq adapter 'eterm) 'term adapter))

(defun emacsvox-terminal-test--prepare-pair (order)
  "Register both package adapters and load the first package in ORDER."
  (setq emacsvox-terminal-test--pair (mapcar #'intern order))
  (dolist (adapter emacsvox-terminal-test--pair)
    (let ((name (symbol-name (emacsvox-terminal-test--package-feature adapter))))
      (emacsvox-package-setup (or (assoc name emacsvox-packages-to-prepare)
                                  (error "Missing terminal registration for %s" name)))))
  (require (emacsvox-terminal-test--package-feature (car emacsvox-terminal-test--pair))))

(defun emacsvox-terminal-test--open (package buffer)
  "Open PACKAGE in BUFFER using its own display and mode hooks."
  (require (emacsvox-terminal-test--package-feature package))
  (switch-to-buffer buffer)
  (pcase package
    ('eat
     (eat-mode)
     (setq-local buffer-read-only nil
                 eat-terminal (eat-term-make buffer (point-min)))
     (eat-semi-char-mode)
     (eat-term-resize eat-terminal 40 8))
    ('eterm
     (term-mode)
     (let ((process (make-pipe-process :name "term-replay" :buffer buffer
                                       :noquery t :coding 'no-conversion)))
       (set-marker (process-mark process) (point))
       (term-char-mode)
       (term-reset-size 8 40)
       (run-hooks 'term-exec-hook))
     (should (eq (key-binding (kbd "C-t .")) 'emacsvox-eterm-pointer-to-cursor))
     (should (= 1 (cl-count #'emacsvox-eterm--start term-exec-hook))))
    ('ghostel (ghostel-make-terminal buffer :size '(40 . 8) :send #'ignore)))
  (let* ((setup (pcase-exhaustive package
                  ('eat 'emacsvox-eat-mode-setup)
                  ('eterm 'emacsvox-eterm--setup)
                  ('ghostel 'emacsvox-ghostel--setup)))
         (path (symbol-file setup 'defun))
         (dir (expand-file-name (format "terminal/adapters/%s/" package)
                                emacsvox-terminal-test--lisp)))
    (should (and path (file-in-directory-p path dir) (string-suffix-p ".elc" path))))
  (should (equal (emacsvox-terminal--name)
                 (pcase-exhaustive package ('eat "EAT") ('eterm "Term") ('ghostel "Ghostel"))))
  (should (eq (key-binding (kbd "C-e q g d")) 'emacsvox-terminal-define-region))
  (should (eq (key-binding (kbd "C-e q w")) 'emacsvox-eat-describe-layout))
  (should (eq (key-binding (kbd "C-e q o")) 'emacsvox-terminal-review-output))
  (setq-local emacsvox-eat-prompt-feedback 'text))

(defun emacsvox-terminal-test--paint (text)
  "Deliver TEXT through the selected terminal's ordinary update hook."
  (pcase major-mode
    ('eat-mode
     ;; The queue also moves point to follow the live cursor.
     (setq eat--pending-output-chunks (list text))
     (eat--process-output-queue (current-buffer)))
    ('term-mode
     ;; Use the alternate-screen sequence specified by eterm-color.
     (term-emulate-terminal
      (get-buffer-process (current-buffer))
      (encode-coding-string (string-replace "\e[?1049h" "\e7\e[47h" text) 'utf-8 t)))
    ('ghostel-mode
     (ghostel-write-output (encode-coding-string text 'utf-8))
     (ghostel--redraw-now (current-buffer)))
    (_ (ert-fail (list 'unexpected-mode major-mode)))))

(defun emacsvox-terminal-test--select (buffer)
  "Select BUFFER and process the change even without graphical redisplay."
  (switch-to-buffer buffer)
  (if noninteractive
      (run-hook-with-args 'window-selection-change-functions (selected-window))
    (redisplay t)))

(defun emacsvox-terminal-test--freeze (source)
  "Open the screen review for SOURCE using its effective key binding."
  (emacsvox-terminal-test--select source)
  (let ((command (key-binding (kbd "C-e q r"))))
    (should (eq command 'emacsvox-eat-review-screen))
    (call-interactively command))
  (should (derived-mode-p 'emacsvox-eat-review-mode))
  (should (eq emacsvox-terminal-review--source-buffer source))
  (current-buffer))

(ert-deftest emacsvox-terminal-coexistence ()
  "Keep a pending prompt, editor profile, verbosity and review with their owner."
  (pcase-let* ((`(,first ,second) emacsvox-terminal-test--pair)
               (editor (generate-new-buffer "*terminal editor*"))
               (shell (generate-new-buffer "*terminal shell*"))
               (editor-view nil) (shell-view nil))
    (save-window-excursion
      (unwind-protect
          (progn
            (emacsvox-terminal-test--open first editor)
            (if (and (eq first 'eat) (eq second 'eterm) (featurep 'term))
                ;; EAT 0.9.4 requires term.el for its colour faces.  The
                ;; registered Term adapter loads but must leave EAT alone.
                (progn
                  (should (featurep 'emacsvox-eterm))
                  (should-not (local-variable-p 'emacsvox-eterm-pointer)))
              (should-not (featurep (emacsvox-terminal-test--package-feature second)))
              (should-not (featurep (intern (format "emacsvox-%s" second)))))
            (emacsvox-terminal-test--replay
             (list
              "old$ "
              (lambda ()
                (should (timerp emacsvox-terminal--quiescence-timer))
                (emacsvox-terminal-test--open second shell)
                (emacsvox-terminal-test--select shell))
              "lab$ " '(:wait 200) '(:speech "lab$ ")
              ;; Switch back before the original timer can fire.  Testing
              ;; focus only at delivery time would now read the old prompt.
              "\r\nlate$ "
              (lambda ()
                (should (timerp emacsvox-terminal--quiescence-timer))
                (emacsvox-terminal-test--select editor)
                (emacsvox-terminal-test--select shell))
              '(:wait 200) '(:speech)
              (lambda ()
                (setq-local emacsvox-eat-verbosity 'terse)
                (emacsvox-terminal-test--select editor)
                (should-not emacsvox-terminal--quiescence-timer))
              (concat "\e[?1049h\e[H GNU nano 8.7   demo.txt\e[2;1HAlpha beta"
                      "\e[7;1H^G Help  ^O Write Out\e[8;1H^X Exit  ^R Read File\e[2;1H")
              '(:wait 200) '(:speech "Nano. demo.txt. Alpha beta")
              (lambda ()
                (setq-local emacsvox-eat-verbosity 'verbose)
                (emacsvox-terminal-test--select shell)
                (should (eq emacsvox-eat-application-profile 'terminal))
                (should (eq emacsvox-eat-verbosity 'terse))
                (should (string-prefix-p "lab$ " (plist-get (emacsvox-terminal--capture-screen) :text)))
                (emacsvox-terminal-test--select editor)
                (should (eq emacsvox-eat-application-profile 'nano))
                (should (eq emacsvox-eat-verbosity 'verbose))
                (should (equal (emacsvox-terminal--active-review-text) "Alpha beta")))
              '(:wait 1000) '(:speech)
              ;; Freeze both views before replay teardown clears the snapshots.
              (lambda ()
                ;; Number 1 refers to different cells in the two terminals.
                (emacsvox-terminal--record-region 1 '(0 . 1) '(4 . 1))
                (with-current-buffer shell
                  (should-error (emacsvox-terminal--region 1) :type 'user-error)
                  (emacsvox-terminal--record-region 1 '(0 . 0) '(3 . 0)))
                (setq editor-view (emacsvox-terminal-test--freeze editor)
                      shell-view (emacsvox-terminal-test--freeze shell))
                (pcase-dolist (`(,review ,package ,grid)
                               (list (list editor-view first 'alternate)
                                     (list shell-view second 'main)))
                  (with-current-buffer review
                    (let* ((view emacsvox-terminal-review--snapshot)
                           (evidence (plist-get view :capabilities)))
                      (should (eq (emacsvox-terminal--screen-kind view) grid))
                      (should (eq (plist-get evidence :concealment)
                                  (if (eq package 'ghostel) 'unavailable 'colours)))
                      (should (equal (emacsvox-terminal--read-region-rows 1)
                                     (if (eq grid 'main) '("lab$") '("Alpha")))))))
                (should-not
                 (equal (buffer-local-value 'emacsvox-terminal-review--navigation-delivery-key editor-view)
                        (buffer-local-value 'emacsvox-terminal-review--navigation-delivery-key shell-view)))
                (with-current-buffer editor-view
                  (should (string-search "Alpha beta" (buffer-string)))
                  (should-not (string-search "lab$" (buffer-string))))
                (emacsvox-terminal-test--select editor)))
             #'emacsvox-terminal-test--paint nil nil nil)
            (when (memq 'eat emacsvox-terminal-test--pair)
              (should (= 1 (cl-count #'emacsvox-eat-mode-setup eat-mode-hook))))
            (when (memq 'ghostel emacsvox-terminal-test--pair)
              (should (= 1 (cl-count #'emacsvox-ghostel--setup ghostel-mode-hook))))
            (should (= 1 (cl-count (symbol-file 'emacsvox-terminal--setup 'defun)
                                   load-history :key #'car :test #'equal)))
            ;; Clearing the editor's state must leave the shell review usable.
            (should (buffer-live-p shell-view))
            (with-current-buffer shell-view
              (should (string-search "lab$" (buffer-string)))
              (should-not (string-search "Alpha beta" (buffer-string)))))
        (dolist (buffer (list editor-view shell-view editor shell))
          (when (buffer-live-p buffer)
            (with-current-buffer buffer
              (pcase major-mode
                ('eat-mode (let ((inhibit-read-only t)) (eat-term-delete eat-terminal)))
                ('term-mode (when-let* ((process (get-buffer-process buffer))) (delete-process process)))
                ('ghostel-mode (ghostel-end-terminal))))
            (kill-buffer buffer)))))))

(provide 'emacsvox-terminal-coexistence)
;;; emacsvox-terminal-coexistence.el ends here

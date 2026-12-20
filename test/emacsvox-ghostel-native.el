;;; emacsvox-ghostel-native.el --- Check the real Ghostel display  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Commentary:
;; Run this standalone test in a fresh batch Emacs with the Emacsvox
;; preamble, Ghostel and its native module on the load path.  It starts
;; no shell and captures submissions before they reach the speech server.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'emacsvox-ghostel)
(defvar ghostel-module-auto-install)
(let ((ghostel-module-auto-install nil))
  (require 'ghostel))

(defun emacsvox-ghostel-test--render (text)
  "Render TEXT through the real bridge, then settle any speech burst."
  (ghostel-write-output (encode-coding-string text 'utf-8))
  ;; Run the normal timer callback now.  Forcing a paint would bypass
  ;; synchronized output, letting half a frame reach the reader.
  (ghostel--redraw-now (current-buffer))
  ;; Dispatch Ghostel's deferred shell notifications after the paint.
  (accept-process-output nil 0.01)
  (when (timerp emacsvox-eat--quiescence-timer)
    (cancel-timer emacsvox-eat--quiescence-timer)
    (emacsvox-eat--finish-quiescence
     (current-buffer) emacsvox-eat--generation emacsvox-eat--update-serial)))

(ert-deftest emacsvox-ghostel-native-bridge ()
  "Follow real shell marks, keys, synchronized frames and grid changes."
  (should (fboundp 'ghostel--new))
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let ((prompt "\e]133;A\aLab$ \e]133;B\a")
            (emacsvox-eat-autospeak t)
            (emacsvox-eat-prompt-feedback 'text)
            (emacsvox-eat-verbosity 'normal)
            sent speech)
        (cl-letf (((symbol-function 'emacsvox-eat--submit)
                   (lambda (text &rest _) (push text speech))))
          (ghostel-make-terminal (current-buffer) :size '(54 . 8)
                                 :send (lambda (bytes) (push bytes sent)))
          (emacsvox-ghostel-test--render prompt)
          (should (equal speech '("Lab$ ")))
          (setq sent nil speech nil)
          (execute-kbd-macro (kbd "x"))
          (emacsvox-ghostel-test--render "x")
          (execute-kbd-macro (kbd "C-q C-e RET"))
          (should (equal (apply #'concat (reverse sent)) "x\C-e\r"))
          (setq speech nil sent nil)
          (emacsvox-ghostel-test--render "\e[?2026h\r\n\e]133;C\apartial")
          (should-not speech)
          (emacsvox-ghostel-test--render
           (concat " result\r\n\e]133;D;0\a" prompt "\e[?2026l"))
          (should (equal (reverse speech) '("partial result" "Lab$ ")))
          (setq speech nil)
          (emacsvox-ghostel-test--render
           (concat "clear\r\n\e]133;C\a\e[2J\e[H\e]133;D;0\a" prompt))
          (should (equal speech '("Lab$ ")))
          (setq speech nil)
          (emacsvox-ghostel-test--render
           (concat "false\r\n\e]133;C\a\e]133;D;1\a" prompt))
          (should (equal (reverse speech) '("Shell command failed" "Lab$ ")))
          ;; Bash repeats the status on empty Return, without a start mark.
          (setq speech nil)
          (emacsvox-ghostel-test--render (concat "\r\n\e]133;D;1\a" prompt))
          (should (equal speech '("Lab$ ")))
          (emacsvox-ghostel-test--render "\e[?1049h\e[2J\e[H\e[?25lTitle\r\nRow")
          (should (plist-get emacsvox-eat--screen-snapshot :alternate-screen))
          (should (eq :invisible (plist-get emacsvox-eat--screen-snapshot :cursor-type)))
          (execute-kbd-macro (kbd "C-e q l"))
          (should (string-suffix-p "Row" (car speech)))
          (should-not sent)
          (ghostel-set-size '(48 . 10))
          (should (equal '(48 . 10) (plist-get emacsvox-eat--screen-snapshot :size)))
          (ghostel-end-terminal)
          (setq speech nil)
          (ghostel-make-terminal (current-buffer) :size '(40 . 8) :send #'ignore)
          (emacsvox-ghostel-test--render "new session\r\n\e]133;A\anew$ \e]133;B\a")
          (should (equal (reverse speech) '("new session" "new$ ")))
          (ghostel-line-mode)
          (setq speech nil)
          (emacsvox-ghostel-test--render
           (concat "again\r\n\e]133;C\aline\r\nline\r\n\e]133;D;0\a" prompt))
          (ghostel-force-redraw)
          (ghostel-semi-char-mode)
          (emacsvox-ghostel-test--render "")
          (should (equal (reverse speech) '("line\nline" "Lab$ ")))
          (ghostel-end-terminal)
          (should-not (or (featurep 'eat) (featurep 'emacsvox-eat))))))))

(ert-deftest emacsvox-ghostel-native-finder ()
  "Recognize a styled query and follow the selected result in a native grid."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let ((emacsvox-eat-autospeak t) (emacsvox-eat-verbosity 'normal) speech)
        (cl-letf (((symbol-function 'emacsvox-eat--submit)
                   (lambda (text &rest _) (push text speech))))
          (ghostel-make-terminal (current-buffer) :size '(40 . 7) :send #'ignore)
          (emacsvox-ghostel-test--render "host$ pick")
          (execute-kbd-macro (kbd "RET"))
          (setq speech nil)
          (emacsvox-ghostel-test--render
           (concat "\r\n\e[?1049h\e[3;1H▌ beta\r\n▌ \e[7malpha\e[m"
                   "\r\n  2/2 ────────────\r\n\e[1m>\e[m "))
          (should (equal speech '("alpha, 2 matches")))
          (execute-kbd-macro (kbd "<up>"))
          (emacsvox-ghostel-test--render
           "\e[3;1H▌ \e[7mbeta\e[m\r\n▌ alpha\e[6;3H")
          (should (equal (reverse speech) '("alpha, 2 matches" "beta")))
          (ghostel-end-terminal))))))

(ert-deftest emacsvox-ghostel-native-top ()
  "Follow top on the main grid without reading the whole changing screen."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let ((emacsvox-eat-autospeak t) (emacsvox-eat-verbosity 'normal) speech)
        (cl-letf (((symbol-function 'emacsvox-eat--submit)
                   (lambda (text &rest _) (push text speech))))
          (ghostel-make-terminal (current-buffer) :size '(48 . 6) :send #'ignore)
          (emacsvox-ghostel-test--render "host$ top")
          (execute-kbd-macro (kbd "RET"))
          (setq speech nil)
          (emacsvox-ghostel-test--render
           (concat "\r\n\e[?25l\e[Htop - 09:18:24 up 2 days\e[K\r\n"
                   "Tasks: 30 total, 1 running\r\n\r\n"
                   "\e[7m    PID  %CPU %MEM COMMAND\e[m\r\n"
                   "     42 124.5  0.4 /bin/one arg\r\n     26   1.2  0.5 two"))
          (should (equal speech '("Top, 30 tasks, 1 running. one, PID 42, CPU 124.5 percent, memory 0.4 percent")))
          (setq speech nil)
          (emacsvox-ghostel-test--render "\e[5;1H     42   4.3  0.4 /bin/one arg\e[6;1H")
          (should-not speech)
          (execute-kbd-macro (kbd "<down>"))
          (emacsvox-ghostel-test--render "\e[5;1H     26   1.2  0.5 two\e[K\e[6;1H\e[K")
          (should (equal speech '("two, PID 26, CPU 1.2 percent, memory 0.5 percent")))
          (ghostel-end-terminal))))))

(provide 'emacsvox-ghostel-native)
;;; emacsvox-ghostel-native.el ends here

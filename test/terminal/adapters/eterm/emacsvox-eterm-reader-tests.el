;;; emacsvox-eterm-reader-tests.el --- Read Emacs Term with the shared engine  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Code:

(require 'emacsvox-eterm)
(require 'emacsvox-terminal-test-support)

(defun emacsvox-eterm-test--replay (width height steps)
  "Render STEPS through Term's filter on a WIDTH by HEIGHT display."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (term-mode)
      (let ((process (make-pipe-process :name "eterm-replay" :buffer (current-buffer)
                                        :noquery t :coding 'no-conversion))
            (send (symbol-function 'process-send-string))
            (eof (symbol-function 'process-send-eof))
            (term-scroll-snap-to-bottom nil)
            (emacsvox-speak-messages nil)
            sent)
        (unwind-protect
            (progn
              (set-marker (process-mark process) (point))
              (term-char-mode)
              (term-reset-size height width)
              (run-hooks 'term-exec-hook)
              (cl-letf (((symbol-function 'process-send-string)
                         (lambda (child text)
                           (if (eq child process) (push (copy-sequence text) sent)
                             (funcall send child text))))
                        ;; Record Term's EOF request without closing the test pipe.
                        ((symbol-function 'process-send-eof)
                         (lambda (&optional child)
                           (if (eq (or child (get-buffer-process (current-buffer))) process)
                               (push "\C-d" sent)
                             (funcall eof child))))
                        ((symbol-function 'emacsvox-eterm--observation-failed)
                         (lambda () (ert-fail "Term observation failed"))))
                (emacsvox-terminal-test--replay
                 steps (lambda (text)
                         (term-emulate-terminal process (encode-coding-string text 'utf-8 t)))
                 (lambda (event) (execute-kbd-macro (vector event)))
                 (lambda (text)
                   (let ((this-command 'term--xterm-paste))
                     (term--xterm-paste (list 'xterm-paste text))))
                 (lambda () (prog1 (apply #'concat (reverse sent)) (setq sent nil)))
                 (lambda (cols rows) (term-reset-size rows cols))
                 (lambda (text) (term-send-invisible text process)))))
          (delete-process process))))))

(ert-deftest emacsvox-eterm-private-query-keeps-shell-input-intact ()
  "Only a cursor query should send a cursor report to the program."
  (emacsvox-eterm-test--replay
   32 6
   (list "\e[47h\e[H\e[?2004h\e[?2031h\e[?996n" '(:sent "")
         "host$ " '(:wait 180) "\e[?99" "6n" '(:key ?f) '(:sent "f")
         "\e[6n" '(:sent "\e[1;7R"))))

(ert-deftest emacsvox-eterm-live-and-shared-regions ()
  "Read a region through either prefix and monitor it without sending keys."
  (emacsvox-eterm-test--replay
   32 6
   (list "A one\r\nB sky\r\nhost$ " '(:wait 200) '(:speech "A one\nB sky\nhost$ ")
         (lambda ()
           (let ((cursor (point)))
             (set-marker emacsvox-eterm-pointer (+ 2 (point-min)))
             (execute-kbd-macro (kbd "C-t m"))
             (set-marker emacsvox-eterm-pointer (+ 4 (point-min)))
             (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) nil)))
               (emacsvox-eterm-define-window 1))
             (should (= cursor (point))))
           (execute-kbd-macro (kbd "C-e q g 1"))
           (emacsvox-terminal-define-region 2 2 3 2 5)
           (execute-kbd-macro (kbd "C-t 2"))
           (execute-kbd-macro (kbd "C-t A"))
           (emacsvox-terminal-set-focus-region 2)
           (should (eql 1 emacsvox-eterm-filter-window))
           (should (eql 2 emacsvox-eterm-focus-window)))
         '(:speech "Region 1. Row 1, column 3 to row 1, column 5" "one"
                   "Region 2. Row 2, column 3 to row 2, column 5" "sky"
                   "Filter region 1" "Focus region 2")
         "\e[2;3Hsea\e[3;7H" '(:wait 200) '(:speech)
         "\e[1;3Htwo\e[3;7H" '(:wait 200) '(:speech "sea")
         (lambda ()
           (emacsvox-eterm-set-focus-window t)
           (emacsvox-eterm-set-filter-window t)
           (should-not (emacsvox-terminal--monitoring-regions-p)))
         '(:speech "Focus off" "Filter off") '(:sent ""))))

(ert-deftest emacsvox-eterm-concealed-copies ()
  "Remove hidden cells from speech, review and both kinds of copy."
  (let ((kill-ring nil) (kill-ring-yank-pointer nil) (register-alist nil)
        (interprogram-cut-function nil) (interprogram-paste-function nil))
    (emacsvox-eterm-test--replay
     32 6
     (list "a\e[8msam" '(:wait 10) "ple\e[0m b" '(:wait 210) '(:speech "a       b")
           (lambda ()
             (should-not (string-search "sample" (prin1-to-string (emacsvox-terminal--retained-display))))
             (emacsvox-eterm-record-window 1 '(0 . 0) '(8 . 0))
             (emacsvox-terminal-copy-region 1)
             (should (equal (car kill-ring) "a       b"))
             (set-marker emacsvox-eterm-marker (point-min))
             (set-marker emacsvox-eterm-pointer (point-max))
             (emacsvox-eterm-copy-region-to-register ?a)
             (emacsvox-eterm-kill-ring-save-region)
             (should (equal (get-register ?a) "a       b"))
             (should (equal (car kill-ring) "a       b"))
             (set-marker emacsvox-eterm-pointer (point-min))
             (should-not (emacsvox-eterm--find-text "sample" 1))
             (should (emacsvox-eterm--find-text "b" 1))
             (should-not (emacsvox-eterm--find-text "sample" -1))
             (execute-kbd-macro (kbd "C-t 1")))
           '(:speech "Copied region 1" "a       b") '(:sent "")))))

(ert-deftest emacsvox-eterm-history-counter-does-not-compete-with-input ()
  "Keep Term's position visible and read the selected command exactly once."
  (emacsvox-eterm-test--replay
   48 6
   (list "work$ " '(:wait 200) '(:speech "work$ ")
         (lambda ()
           (term-line-mode)
           (setq-local term-input-ring (make-ring 8))
           (ring-insert term-input-ring "older command")
           (ring-insert term-input-ring "newer command")
           (emacsvox-terminal-test--history-messages
            (lambda () (execute-kbd-macro (kbd "M-p M-p M-n")))
            '("newer command" "older command" "newer command")
            "History item: 1"))
         '(:sent ""))))

(ert-deftest emacsvox-eterm-history-reads-only-the-editable-command ()
  "Speak each selected command once, including all lines and excluding the prompt."
  (emacsvox-eterm-test--replay
   48 6
   (list "work$ " '(:wait 200) '(:speech "work$ ")
         (lambda ()
           (term-line-mode)
           (setq-local term-input-ring (make-ring 8))
           (ring-insert term-input-ring "echo first\necho second")
           (ring-insert term-input-ring "ls")
           (execute-kbd-macro (kbd "M-p")))
         '(:speech "ls")
         (lambda () (execute-kbd-macro (kbd "M-p")))
         '(:speech "echo first\necho second")
         (lambda () (execute-kbd-macro (kbd "M-n")))
         '(:speech "ls")
         (lambda ()
           (let ((emacsvox-terminal--output-skip-row-p 'protected))
             (execute-kbd-macro (kbd "M-p"))))
         '(:speech) '(:sent ""))))

(ert-deftest emacsvox-eterm-line-output-preserves-the-draft ()
  "Read the incoming line exactly once, leaving local input in place."
  (emacsvox-eterm-test--replay
   32 6
   (list "host$ " '(:wait 200) '(:speech "host$ ")
         (lambda () (term-line-mode) (insert "draft"))
         "\r\nnew " '(:wait 5) "line\r\n" '(:wait 240) '(:speech "new line")
         (lambda ()
           (should (string-suffix-p "draft" (buffer-string)))
           (should-not (string-search "draft" (plist-get (emacsvox-terminal--retained-display) :text))))
         '(:sent ""))))

(ert-deftest emacsvox-eterm-backspace-does-not-erase-a-cell ()
  "A terminal backspace moves the cursor but does not delete the cell."
  (emacsvox-eterm-test--replay
   32 6
   (list "host$ ab" '(:wait 200) '(:speech "host$ ab")
         (lambda ()
           (let ((last-command-event 'backspace))
             (term-emulate-terminal (get-buffer-process (current-buffer)) "\b"))
           (should (equal (buffer-string) "host$ ab"))
           (should (= (char-after) ?b)))
         '(:wait 240) '(:speech) '(:sent ""))))

(ert-deftest emacsvox-eterm-private-send-hides-delayed-echo ()
  "Do not expose a delayed private response through review or live copy."
  (emacsvox-eterm-test--replay
   32 6
   (list "Login> " '(:wait 200) '(:speech "Login> ")
         '(:password "sample 42%") '(:sent "sample 42%\n")
         "sample " '(:wait 200) '(:speech)
         (lambda ()
           (should-not (emacsvox-terminal--retained-display))
           (should-error (emacsvox-eterm--marked-text) :type 'user-error))
         "42%\r\n\r\nWelcome\r\nhost$ " '(:wait 240) '(:speech "Welcome\nhost$ ")
         (lambda ()
           (let ((screen (emacsvox-terminal--retained-display)))
             (should (string-search "Welcome" (plist-get screen :text)))
             (should-not (string-search "sample" (prin1-to-string screen)))
             (should-not (emacsvox-terminal--result-views))))
         '(:sent ""))))

(ert-deftest emacsvox-eterm-live-pointer-and-autospeak ()
  "Keep live review stationary and resume at the current cursor on request."
  (emacsvox-eterm-test--replay
   32 6
   (list "host$ " '(:wait 200) '(:speech "host$ ")
         (lambda ()
           (execute-kbd-macro (kbd "C-t q"))
           (should emacsvox-eterm-review-p)
           (should (eq (key-binding "l") 'emacsvox-eterm-speak-pointer-line))
           (set-marker emacsvox-eterm-pointer (point-min)))
         "\r\nquiet\r\n" '(:wait 200) '(:speech)
         (lambda ()
           (should (= (point-min) emacsvox-eterm-pointer))
           (execute-kbd-macro "q")
           (should-not emacsvox-eterm-review-p)
           (setq emacsvox-eterm-pointer-mode nil))
         "new\r\n" '(:wait 200) '(:speech "new")
         (lambda ()
           (should (= (emacsvox-eterm--cursor) emacsvox-eterm-pointer))
           (execute-kbd-macro (kbd "C-t C-q"))
           (should-not emacsvox-eterm-autospeak)
           (should-not emacsvox-eat-autospeak))
         '(:speech "Terminal automatic feedback disabled")
         "muted\r\n" '(:wait 200) '(:speech)
         (lambda () (execute-kbd-macro (kbd "C-t C-q")))
         "fresh\r\n" '(:wait 200) '(:speech "Terminal automatic feedback enabled" "fresh")
         '(:sent ""))))

(ert-deftest emacsvox-eterm-autospeak-default-is-local-to-term ()
  "Keep both toggles in step without changing other adapters' defaults."
  (let ((term-default (default-value 'emacsvox-eterm-autospeak))
        (shared-default (default-value 'emacsvox-eat-autospeak)))
    (unwind-protect
        (progn
          (emacsvox-eterm-test--replay
           32 6
           (list (lambda ()
                   (emacsvox-eat-toggle-autospeak 0)
                   (should-not emacsvox-eterm-autospeak)
                   (emacsvox-eat-toggle-autospeak 1)
                   (should emacsvox-eterm-autospeak)
                   (emacsvox-toggle-eterm-autospeak t)
                   (should-not (default-value 'emacsvox-eterm-autospeak))
                   (should (eq shared-default (default-value 'emacsvox-eat-autospeak))))))
          (emacsvox-eterm-test--replay 32 6 '("silent$ " (:wait 200) (:speech))))
      (setq-default emacsvox-eterm-autospeak term-default))))

(ert-deftest emacsvox-eterm-private-input-wraps-and-scrolls ()
  "Never copy or retain a private echo across physical line boundaries."
  ;; The first echo chunk exactly fills width 12.
  (dolist (width '(11 12 16 32))
    (ert-info ((format "Width %d" width))
      (let ((kill-ring nil) (kill-ring-yank-pointer nil)
            (interprogram-cut-function nil) (interprogram-paste-function nil))
        (emacsvox-eterm-test--replay
         width 3
         (list "Login> " '(:wait 200) '(:speech "Login> ")
               '(:password "abcdefghi123456789") '(:sent "abcdefghi123456789\n")
               "abcde" '(:wait 200) "fghi123456789" '(:wait 200) '(:speech)
               (lambda ()
                 (should-not (emacsvox-terminal--retained-display))
                 (should-not (string-search "abc" (emacsvox-aural-source-substring
                                                   (point-min) (point-max)))))
               "\r\nWelcome\r\n" '(:wait 200) '(:speech "Welcome")
               "next\r\n" '(:wait 200) '(:speech "next")
               (lambda ()
                 (let ((view (emacsvox-terminal--retained-display)))
                   (should-not (string-search "789" (prin1-to-string view)))
                   (should (string-search "Welcome" (plist-get view :text))))
                 (set-marker emacsvox-eterm-marker (point-min))
                 (set-marker emacsvox-eterm-pointer (point-max))
                 (emacsvox-eterm-kill-ring-save-region)
                 (should (string-match-p "Welcome\nnext" (car kill-ring)))
                 (should-not (string-match-p "abc\\|fgh\\|123\\|789" (car (split-string (car kill-ring) "Welcome")))))))))))

(ert-deftest emacsvox-eterm-private-input-without-echo ()
  "A non-echoed private send must leave the reply audible."
  (emacsvox-eterm-test--replay
   24 6
   (list "Login> " '(:wait 200) '(:speech "Login> ")
         '(:password "sample") '(:sent "sample\n")
         "\r\nWelcome\r\n" '(:wait 200) '(:speech "Welcome")
         "next\r\n" '(:wait 200) '(:speech "next"))))

(ert-deftest emacsvox-eterm-live-review-preserves-character-redraws ()
  "Term must not treat rows below the cursor as a local draft during review."
  (emacsvox-eterm-test--replay
   25 6
   (list (lambda () (setq-local emacsvox-eat-autospeak nil))
         "old text\r\nmore data\r\nhost$ \e[1;1H" '(:wait 180)
         (lambda ()
           (execute-kbd-macro (kbd "C-t q"))
           (should (term-in-char-mode))
           (should (eq (key-binding (kbd "C-e q r")) 'emacsvox-eat-review-screen)))
         "\e[2;1Hsome more\e[1;1H" '(:wait 220)
         (lambda ()
           (should (equal '("old text" "some more" "host$ ")
                          (plist-get (emacsvox-terminal--retained-display) :rows)))
           (execute-kbd-macro "q")
           (should-not emacsvox-eterm-review-p)
           (should (eq (key-binding "q") 'term-send-raw))
           (execute-kbd-macro (kbd "C-t q"))
           (term-line-mode)
           (should-not emacsvox-eterm-review-p)
           (should (term-in-line-mode)))
         '(:sent ""))))

(ert-deftest emacsvox-eterm-keyboard-edits ()
  "Read confirmed edits, including Term's final row terminator after erase."
  (dolist (delete '((4 . "\C-d") (delete . "\e[3~")))
    (emacsvox-eterm-test--replay
     32 6
     (list "host$ abc" '(:wait 200) '(:speech "host$ abc")
           '(:key left) "\b" '(:wait 100) '(:speech "c")
           (list :key (car delete)) "\e[K" '(:wait 120) '(:speech deletion ?c)
           '(:key 127) "\b\e[K" '(:wait 120) '(:speech deletion ?b)
           '(:key ?\r) "\r\nreply\r\nhost$ " '(:wait 200) '(:speech "reply\nhost$ ")
           (list :sent (concat "\eOD" (cdr delete) "\177\r"))))))

(ert-deftest emacsvox-eterm-line-submission ()
  "Speak the reply once after sending the local draft with a newline."
  (emacsvox-eterm-test--replay
   32 6
   (list "host$ " '(:wait 200) '(:speech "host$ ")
         (lambda () (term-line-mode) (insert "pwd"))
         '(:key 13) '(:sent "pwd\n")
         "pwd\r\n/tmp\r\nhost$ " '(:wait 200) '(:speech "/tmp\nhost$ "))))

(ert-deftest emacsvox-eterm-custom-line-sender ()
  "Let Term select and call its own input sender once."
  (let (delivered)
    (emacsvox-eterm-test--replay
     32 6
     (list "host$ " '(:wait 200) '(:speech "host$ ")
           (lambda ()
             (term-line-mode)
             (insert "pwd")
             (let ((term-input-sender
                    (lambda (proc input)
                      (should (eq proc (get-buffer-process (current-buffer))))
                      (push input delivered)
                      (term-send-string proc (concat "run " input "\n"))
                      'sent)))
               (should (eq 'sent (term-send-input)))
               (should (equal delivered '("pwd")))))
           '(:sent "run pwd\n")
           "run pwd\r\n/tmp\r\nhost$ " '(:wait 200) '(:speech "/tmp\nhost$ ")))))

(ert-deftest emacsvox-eterm-paste-and-reply ()
  "Announce one paste and keep its multiline echo out of the reply."
  (emacsvox-eterm-test--replay
   32 6
   '("host$ " (:wait 200) (:speech "host$ ")
     (:paste "first\nsecond") (:sent "first\nsecond") (:speech "Pasted terminal input")
     "first\r\nsecond" (:wait 150) (:speech)
     (:key ?\r) (:sent "\r")
     "\r\nanswer\r\n" (:wait 400) (:speech "answer"))))

(ert-deftest emacsvox-eterm-paste-stays-in-its-session ()
  "Only confirm a successful paste at the original speech destination."
  (emacsvox-eterm-test--replay
   32 6
   (list "host$ " '(:wait 200) '(:speech "host$ ")
         (lambda ()
           (let ((this-command 'term-paste) (destination 'first))
             (cl-letf (((symbol-function 'emacsvox-frame-speech-endpoint)
                        (lambda () destination))
                       ((symbol-function 'process-send-string)
                        (lambda (_proc _text) (setq destination 'second))))
               (term-send-raw-string "sample"))))
         '(:speech))))

(ert-deftest emacsvox-eterm-failed-and-programmatic-sends ()
  "Preserve send errors and never infer a keystroke from arbitrary output."
  (emacsvox-eterm-test--replay
   32 6
   (list "host$ abc" '(:wait 200) '(:speech "host$ abc")
         (lambda ()
           (let ((calls 0) (this-command 'term-send-raw) (last-command-event 127))
             (cl-letf (((symbol-function 'process-send-string)
                        (lambda (_proc _text) (cl-incf calls) (user-error "Send failed"))))
               (should-error (term-send-raw-string "\177") :type 'user-error)
               (should (= calls 1))))
           (let ((this-command 'ignore) (last-command-event 127))
             (term-send-raw-string "\177")))
         "\b\e[K" '(:wait 500) '(:speech) '(:sent "\177"))))

(ert-deftest emacsvox-eterm-private-echo-after-scrollback-trim ()
  "A wrap must stay protected when Term trims before the delayed echo."
  (emacsvox-eterm-test--replay
   12 3
   (list "1\r\n2\r\n3\r\n4\r\nLogin> " '(:wait 200) '(:speech "1\n2\n3\n4\nLogin> ")
         '(:password "abcdefghi123456789") '(:sent "abcdefghi123456789\n")
         (lambda () (setq-local term-buffer-maximum-size 3))
         "abcde" '(:wait 150)
         (lambda () (should (string-prefix-p "2\n" (buffer-string))))
         "fghi123456789" '(:wait 200) '(:speech)
         (lambda ()
           (should-not (string-search "fgh" (emacsvox-aural-source-substring
                                             (point-min) (point-max))))
           (should-not (string-search "fgh" (prin1-to-string
                                             (emacsvox-terminal--retained-display)))))
         "\r\nWelcome\r\n" '(:wait 200) '(:speech "Welcome")
         "next\r\n" '(:wait 200) '(:speech "next"))))

(ert-deftest emacsvox-eterm-output-after-scrollback-trims ()
  "Follow new rows through repeated trims and ignore an earlier repaint."
  (emacsvox-eterm-test--replay
   16 3
   (list (lambda () (setq-local term-buffer-maximum-size 3))
         "1\r\n2\r\n3\r\n" '(:wait 200) '(:speech "1\n2\n3")
         "4\r\n" '(:wait 200) '(:speech "4")
         "5-" '(:wait 5) "ok\r\n6\r\n" '(:wait 200) '(:speech "5-ok\n6")
         "\e[1;1Hredraw\e[K\e[3;1H" '(:wait 250) '(:speech)
         "done\r\n" '(:wait 250) '(:speech "done"))))

(ert-deftest emacsvox-eterm-result-after-scrollback-trim ()
  "Review the reply only if its boundary survived the whole write."
  (dolist (rewrite '(nil t))
    (emacsvox-eterm-test--replay
     16 4
     (list (lambda () (setq-local term-buffer-maximum-size 3))
           "1\r\n2\r\n3\r\nhost$ task" '(:wait 150) '(:key 13) '(:sent "\r")
           (concat (when rewrite "\e[3;1HX\e[4;11H") "\r\nanswer\r\nhost$ ") '(:wait 300)
           (lambda ()
             (let ((view (car (emacsvox-terminal--result-views))))
               (should-not (plist-get view :running))
               (should (equal (if rewrite '(nil) '("answer")) (plist-get view :rows)))))))))

(ert-deftest emacsvox-eterm-mode-keys ()
  "Announce each explicit mode change once and keep the keys local."
  (emacsvox-eterm-test--replay
   32 6
   (list "host$ " '(:wait 150) '(:speech "host$ ")
         (lambda () (execute-kbd-macro (kbd "C-c C-j")) (should (term-in-line-mode)))
         '(:speech "Line input mode") '(:icons button)
         (lambda () (execute-kbd-macro (kbd "C-c C-k")) (should (term-in-char-mode)))
         '(:speech "Character input mode") '(:icons button) '(:sent ""))))

(ert-deftest emacsvox-eterm-switch-with-draft ()
  "Character mode sends the draft.  Only Return starts a command result."
  (emacsvox-eterm-test--replay
   32 6
   (list "host$ " '(:wait 200) '(:speech "host$ ")
         (lambda () (term-line-mode) (insert "echo draft") (term-char-mode))
         '(:sent "echo draft") "echo draft" '(:wait 180) '(:speech)
         (lambda () (should-not (emacsvox-terminal--result-views)))
         '(:key 13) '(:sent "\r") "\r\ndraft\r\nhost$ " '(:wait 200)
         '(:speech "draft\nhost$ ")
         (lambda ()
           (should (equal '("draft") (plist-get (car (emacsvox-terminal--result-views)) :rows)))))))

(ert-deftest emacsvox-eterm-line-mode-prompt-redraw ()
  "Repainting the prompt must never add a newline to the unsent command."
  (dolist (draft '("texi" "\nintentional" "echo first\necho next"))
    (emacsvox-eterm-test--replay
     42 6
     (list "host$ " '(:wait 200)
           (lambda () (term-line-mode) (insert draft))
           "\r\e[K\rhost$ " "\r\e[" "K" "\rhost$ "
           "\r" "\e" "[" "K\rhost$ "
           (lambda ()
             (should (equal draft (buffer-substring-no-properties (emacsvox-eterm--cursor) (point))))
             (term-send-input))
           (list :sent (concat draft "\n"))))))

(ert-deftest emacsvox-eterm-line-mode-edits-during-redraw ()
  "Only unedited cells of a split prompt can belong to the erase command."
  (dolist (position '(start inside end))
    (emacsvox-eterm-test--replay
     42 6
     (list "host$ " '(:wait 200)
           (lambda () (term-line-mode) (insert "draft"))
           "\r\e["
           (lambda ()
             (save-excursion
               (goto-char (pcase position ('start 1) ('inside 3) ('end 7)))
               (insert "recent ")))
           "K\rhost$ "
           (lambda ()
             (let ((input (buffer-substring-no-properties (emacsvox-eterm--cursor) (point))))
               (should (string-search "recent " input))
               (should (string-suffix-p "draft" input))
               (when (eq position 'end) (should (equal input "recent draft")))))
           '(:sent "")))))

(ert-deftest emacsvox-eterm-line-mode-indent-at-prompt ()
  "Never let indentation turn whitespace from the prompt into input."
  (emacsvox-eterm-test--replay
   32 6
   (list "host$ " '(:wait 200)
         (lambda ()
           (term-line-mode)
           (let ((start (point)) (indent-line-function #'tab-to-tab-stop))
             (execute-kbd-macro (kbd "TAB"))
             (should (> (point) start))
             (should (= start (emacsvox-eterm--cursor)))
             (should (equal (buffer-substring-no-properties (point-min) start) "host$ "))
             (delete-region start (point))
             (insert "echo hello")
             (term-send-input)))
         '(:sent "echo hello\n"))))

(ert-deftest emacsvox-eterm-line-mode-indent-after-output ()
  "Indent the original draft on a miss, even if its prompt moved."
  (dolist (output '("" "\r\e[K\rhost$ " "\r\nnotice\r\nwork$ "))
    (emacsvox-eterm-test--replay
     48 6
     (list "host$ " '(:wait 200)
           (lambda ()
             (term-line-mode)
             (insert "evx-missing")
             (let ((completion-at-point-functions
                    (list (lambda ()
                            (unless (string-empty-p output)
                              (term-emulate-terminal (get-buffer-process (current-buffer)) output))
                            nil)
                          #'comint-completion-at-point))
                   (comint-dynamic-complete-functions nil)
                   (indent-line-function
                    (lambda ()
                      (should (equal (buffer-string) "evx-missing"))
                      (insert "  "))))
               (execute-kbd-macro (kbd "TAB")))
             (should (equal (buffer-substring-no-properties (emacsvox-eterm--cursor) (point))
                            "evx-missing  "))
             (term-send-input))
           '(:sent "evx-missing  \n")))))

(ert-deftest emacsvox-eterm-line-mode-completion-preserves-provider-edit ()
  "A provider can replace input directly and still return nil."
  (emacsvox-eterm-test--replay
   48 6
   (list "host$ " '(:wait 200)
         (lambda ()
           (term-line-mode)
           (insert "teXin")
           (let ((completion-at-point-functions
                  (list (lambda ()
                          (delete-region (point-min) (point))
                          (insert "texin"))
                        #'comint-completion-at-point))
                 (comint-dynamic-complete-functions nil)
                 (indent-line-function (lambda () (ert-fail "Indented a provider edit"))))
             (execute-kbd-macro (kbd "TAB")))
           (should (string-suffix-p "Line mode. Tab completed the input"
                                    (emacsvox-terminal--explain-view)))
           (term-send-input))
         '(:sent "texin\n"))))

(ert-deftest emacsvox-eterm-line-mode-completion ()
  "Send raw Tab to the shell and complete only local input above a status row."
  (let ((term-mode-map (make-sparse-keymap)))
    (define-key term-mode-map "\t" #'ignore)
    (emacsvox-eterm-setup-keys)
    (should (eq (lookup-key term-mode-map "\t") #'ignore)))
  (emacsvox-eterm-test--replay
   32 6
   (list "host$ " '(:wait 200) '(:key 9) '(:sent "\t")
         "\e7\e[47h\e[6;1H[0] 0:shell*\e[Hhost$ " '(:wait 180)
         (lambda ()
           (term-line-mode)
           (insert "texin")
           (let* (seen
                  (completion-at-point-functions '(comint-completion-at-point))
                  (comint-dynamic-complete-functions
                   (list (lambda () (push (buffer-string) seen) (lambda () t)))))
             (execute-kbd-macro (kbd "TAB"))
             (should (equal seen '("texin")))
             (let ((emacsvox-terminal--secure-input-active-p t))
               (execute-kbd-macro (kbd "TAB")))
             (should (equal seen '("texin")))))
         '(:sent ""))))

(ert-deftest emacsvox-eterm-line-mode-status ()
  "Read the latest status below local input and keep a reply with its pane."
  (emacsvox-eterm-test--replay
   32 6
   (list "lab$ tmux" '(:wait 200) '(:key 13) '(:sent "\r")
         "\e7\e[47h\e[6;1H[0] 0:shell*\e[Hhost$ " '(:wait 180)
         (lambda ()
           (term-line-mode)
           (insert "echo line")
           (should (equal '("host$ " "" "" "" "" "[0] 0:shell*")
                          (plist-get (emacsvox-terminal--capture-screen) :rows)))
           (term-send-input))
         '(:sent "echo line\n") "echo line\r\nline\r\nhost$ " '(:wait 250)
         (lambda ()
           (should (equal '("line") (plist-get (car (emacsvox-terminal--result-views)) :rows)))
           (insert "private draft"))
         "\e[6;1H[0] 1:work**\e[3;7H" '(:wait 210)
         (lambda ()
           (should (equal '("host$ echo line" "line" "host$ " "" "" "[0] 1:work**")
                          (plist-get (emacsvox-terminal--capture-screen) :rows)))
           (should (string-search "private draft" (buffer-string)))
           ;; Editing the rendered tail makes it unsafe to reuse.
           (save-excursion
             (goto-char term-home-marker)
             (search-forward "work")
             (insert "local edit"))
           (should-not (string-search "local edit" (prin1-to-string (emacsvox-terminal--capture-screen))))))))

(ert-deftest emacsvox-eterm-bell-after-deletion ()
  "A bell can be the only reply to a deletion.  Limit repeated alerts."
  (let ((ring-bell-function #'ignore))
    (emacsvox-eterm-test--replay
     32 6
     (list "host$ " '(:wait 200) '(:speech "host$ ")
           '(:key ?\C-d) '(:sent "\C-d") "\a" '(:wait 100) '(:speech bell)
           "\a" '(:wait 600) '(:speech)
           "\a\a" '(:wait 200) '(:speech bell) '(:sent "")))))

(ert-deftest emacsvox-eterm-bell-and-title-terminator ()
  "Report a bell only where Term itself treats the byte as a bell."
  ;; Emacs 30 displays the escape as text and rings its bell.  With
  ;; OSC support Term consumes the whole title, even across writes.
  (let ((ring-bell-function #'ignore)
        (result (if (boundp 'term-osc-handlers) '(:speech) '(:speech bell))))
    (dolist (title '(("\e]0;work" "\a") ("\e]0;build\a")))
      (emacsvox-eterm-test--replay
       32 6 (append '("host$ " (:wait 200) (:speech "host$ "))
                    title (list result '(:sent "")))))))

(ert-deftest emacsvox-eterm-prompt-after-padded-row ()
  "Read a prompt over cursor padding, with or without another hard break."
  (dolist (reply '("host$ " "\r\nfresh  \r\nhost$ "))
    (ert-info ((format "Reply %S" reply))
      (emacsvox-eterm-test--replay
       32 6
       (list "host$ fields" '(:wait 200) '(:speech "host$ fields") '(:key 13)
             "\r\nA one\r\nB sky\r\n" '(:wait 250) '(:speech "A one\nB sky")
             ;; Returning to column five pads the empty row.  A carriage
             ;; return then moves the cursor over those unprinted cells.
             "\e[1A\rB sea\e[1B\r" '(:wait 180) '(:speech)
             reply '(:wait 200)
             (if (string-prefix-p "\r" reply)
                 '(:speech "fresh  \nhost$ ") '(:speech "host$ "))
             '(:sent "\r"))))))

(ert-deftest emacsvox-eterm-reinitialise-same-process ()
  "Keep observed cursor visibility when ansi-term starts Term mode twice."
  (dolist (hidden '(nil t))
    (emacsvox-eterm-test--replay
     32 6
     (list (if hidden "\e[?25l" "") '(:wait 150)
           (lambda ()
             ;; After term-exec, ansi-term calls both mode functions again.
             (term-mode)
             (term-char-mode))
           "\e7\e[47h\e[Hready" '(:wait 180)
           (lambda ()
             (let ((view (emacsvox-terminal--capture-screen)))
               (should (eq t (plist-get view :alternate-screen)))
               (should (eq (if hidden :invisible :box) (plist-get view :cursor-type)))
               (should-not (plist-get view :review-only))))
           '(:sent "")))))

(ert-deftest emacsvox-eterm-review-keeps-raw-prefix-local ()
  "Opening either review must not exchange Term and global recovery keys."
  (emacsvox-eterm-test--replay
   48 7
   (list "host$ task" '(:wait 150) '(:key 13) '(:sent "\r")
         "\r\nhello\r\nhost$ " '(:wait 250)
         (lambda ()
           (let ((source (current-buffer)))
             (execute-kbd-macro (kbd "C-c C-u C-e q o"))
             (should (derived-mode-p 'emacsvox-terminal-output-review-mode))
             (should (string-search "hello" (buffer-string)))
             (execute-kbd-macro (kbd "q"))
             (should (eq (current-buffer) source))
             (execute-kbd-macro (kbd "C-e C-e"))
             (execute-kbd-macro (kbd "C-e q r"))
             (should (derived-mode-p 'emacsvox-eat-review-mode))
             (execute-kbd-macro (kbd "q"))
             (should (eq (current-buffer) source))
             (execute-kbd-macro (kbd "C-e C-e"))))
         '(:sent "\C-e\C-e"))))

(ert-deftest emacsvox-eterm-live-pointer-edges ()
  "Report a blocked move without repeating a row or moving either cursor."
  (emacsvox-eterm-test--replay
   32 6
   (list "one\r\ntwo\r\nthree" '(:wait 200) '(:speech "one\ntwo\nthree")
         (lambda ()
           (let ((cursor (point)))
             (cl-letf (((symbol-function 'emacsvox-speak-line)
                        (lambda (&rest _) (ert-fail "Reread the boundary line"))))
               (set-marker emacsvox-eterm-pointer (1+ term-home-marker))
               (execute-kbd-macro (kbd "C-t p"))
               (should (= emacsvox-eterm-pointer (1+ term-home-marker)))
               (set-marker emacsvox-eterm-pointer (point-max))
               (execute-kbd-macro (kbd "C-t q"))
               (execute-kbd-macro "n")
               (execute-kbd-macro "q")
               (should (= emacsvox-eterm-pointer (point-max))))
             (should (= cursor (point) (emacsvox-eterm--cursor)))))
         '(:speech "Top of screen" "Bottom of screen") '(:sent ""))))

(ert-deftest emacsvox-eterm-live-pointer-prefix ()
  "Use Term's universal prefix to move by four lines in either direction."
  (emacsvox-eterm-test--replay
   32 8
   (list "a\r\nb\r\nc\r\nd\r\ne\r\nf" '(:wait 200) '(:speech "a\nb\nc\nd\ne\nf")
         (lambda ()
           (let ((cursor (point)) lines)
             (set-marker emacsvox-eterm-pointer (point-max))
             (cl-letf (((symbol-function 'emacsvox-speak-line)
                        (lambda (&rest _) (push (char-after) lines))))
               (execute-kbd-macro (kbd "C-c C-u C-t p"))
               (execute-kbd-macro (kbd "C-c C-u C-t n")))
             (should (equal (nreverse lines) '(?b ?f)))
             (should (= cursor (point) (emacsvox-eterm--cursor)))))
         '(:sent ""))))

(ert-deftest emacsvox-eterm-live-highlight-navigation ()
  "Follow changes in rendered highlighting without moving the program cursor."
  (emacsvox-eterm-test--replay
   40 6
   (list "ab\r\nxy\e[31mr\e[31mr\e[32mgg\e[0mzz" '(:wait 200)
         (lambda ()
           (let ((cursor (point)) lines)
             (set-marker emacsvox-eterm-pointer (point-min))
             (cl-letf (((symbol-function 'emacsvox-speak-line)
                        (lambda (&rest _) (push (point) lines))))
               (execute-kbd-macro (kbd "C-t h"))
               (should (= 6 emacsvox-eterm-pointer))
               (emacsvox-eterm-pointer-to-next-color-change 2)
               (should (= 10 emacsvox-eterm-pointer))
               (execute-kbd-macro (kbd "C-t H"))
               (execute-kbd-macro (kbd "C-t H"))
               (execute-kbd-macro (kbd "C-t H")))
             (should (equal (nreverse lines) '(6 10 8 6)))
             (should (= 6 emacsvox-eterm-pointer))
             (should (= cursor (point) (emacsvox-eterm--cursor)))))
         '(:sent ""))))

(provide 'emacsvox-eterm-reader-tests)
;;; emacsvox-eterm-reader-tests.el ends here

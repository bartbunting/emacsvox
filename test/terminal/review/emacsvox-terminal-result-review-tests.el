;;; emacsvox-terminal-result-review-tests.el --- Explore recent command output  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Code:

(require 'emacsvox-eat-test-support)

(ert-deftest emacsvox-eat-results-speak-and-browse ()
  "Read one result, then move and search in a read-only buffer."
  (let (source browser)
    (emacsvox-eat-test--replay
     48 10
     (list (lambda ()
             (setq source (current-buffer))
             (setq-local emacsvox-eat-autospeak nil)
             (execute-kbd-macro (kbd "C-e q o")))
           '(:speech "No command output recorded here")
           "host$ task" '(:wait 120) '(:key 13) "\r\none\r\nline two\r\nhost$ " '(:wait 140)
           "next" '(:wait 120) '(:key 13) "\r\nthree\r\nhost$ " '(:wait 140)
           "unsent draft" '(:wait 100)
           (lambda ()
             (let ((start (point)))
               (execute-kbd-macro (kbd "C-e q o"))
               (should (= start (point)))
               (should (eq (current-buffer) source))))
           '(:speech "three")
           (lambda ()
             (execute-kbd-macro (kbd "C-u C-e q o"))
             (setq browser (current-buffer))
             (should (derived-mode-p 'emacsvox-terminal-output-review-mode))
             (should (and buffer-read-only (eq buffer-undo-list t) (not buffer-file-name)))
             (should (looking-at "three"))
             (should (equal (buffer-string) "Result 1 of 2\none\nline two\nResult 2 of 2\nthree\n"))
             (should (eq (key-binding (kbd "C-s")) 'isearch-forward))
             (should (eq (key-binding (kbd "C-r")) 'isearch-backward)))
           '(:speech "Output review. Result 2 of 2. three")
           (lambda ()
             (execute-kbd-macro (kbd "M-p"))
             (should (looking-at "one"))
             (execute-kbd-macro (kbd "C-e q o")))
           '(:speech "Result 1 of 2. one" "one\nline two")
           (lambda ()
             (execute-kbd-macro (kbd "M-p"))
             (should (looking-at "one"))
             (execute-kbd-macro (kbd "M-n"))
             (should (looking-at "three"))
             (execute-kbd-macro (kbd "M-n")))
           '(:speech "Oldest result" "Result 2 of 2. three" "Newest result")
           (lambda ()
             (search-backward "line two")
             (execute-kbd-macro (kbd "M-n"))
             (should (looking-at "three"))
             (execute-kbd-macro (kbd "q"))
             (should-not (buffer-live-p browser))
             (should (eq (current-buffer) source))
             (should (string-suffix-p "unsent draft" (buffer-string))))
           '(:speech "Result 2 of 2. three" "Output review closed")
           '(:icons open-object close-object)
           '(:sent "\r\r")))))

(ert-deftest emacsvox-eat-results-review-during-output ()
  "Freeze a running result while the live terminal collects more lines."
  (let (review)
    (emacsvox-eat-test--replay
     48 7
     (list (lambda () (setq-local emacsvox-eat-autospeak nil))
           "host$ task" '(:wait 100) '(:key 13) "\r\nbegin\r\n" '(:wait 120)
           (lambda ()
             (execute-kbd-macro (kbd "C-e q o"))
             (save-window-excursion
               (execute-kbd-macro (kbd "C-u C-e q o"))
               (setq review (current-buffer))))
           '(:speech "No final prompt detected yet. begin"
                     "Output review. Result 1 of 1. No final prompt detected yet. begin")
           '(:away "later\r\nhost$ ") '(:wait 150)
           (lambda ()
             (with-current-buffer review
               (should (looking-at "begin"))
               (should-not (string-match-p "later" (buffer-string))))
             (execute-kbd-macro (kbd "C-e q o")))
           '(:speech "begin\nlater")
           (lambda () (emacsvox-terminal--clear-transient-state) (should-not (buffer-live-p review)))
           '(:sent "\r")))))

(ert-deftest emacsvox-eat-results-review-from-frozen-screen ()
  "Keep both reviews with the source terminal and protect them together."
  (let (frozen review)
    (emacsvox-eat-test--replay
     48 8
     (list (lambda () (setq-local emacsvox-eat-autospeak nil))
           "host$ demo" '(:wait 100) '(:key 13) "\r\none\r\nhost$ " '(:wait 160)
           (lambda ()
             (save-window-excursion
               (execute-kbd-macro (kbd "C-e q r"))
               (setq frozen (current-buffer))))
           "more" '(:wait 100) '(:key 13) "\r\ntwo\r\nhost$ " '(:wait 160)
           (lambda ()
             (save-window-excursion
               (switch-to-buffer frozen)
               (execute-kbd-macro (kbd "C-u C-e q o"))
               (should (looking-at "one"))
               (should-not (string-match-p "two" (buffer-string)))
               (execute-kbd-macro (kbd "q"))
               (should (eq frozen (current-buffer)))
               (execute-kbd-macro (kbd "C-u C-e q o"))
               (setq review (current-buffer)))
             (should (and (buffer-live-p frozen) (buffer-live-p review))))
           '(:password "sample")
           (lambda ()
             (should-not (buffer-live-p frozen))
             (should-not (buffer-live-p review))
             (should-not (emacsvox-terminal--result-views)))))))

(ert-deftest emacsvox-eat-results-review-omissions ()
  "Distinguish silence, gaps, size limits and the limit on one utterance."
  (let ((emacsvox-terminal--result-line-limit 4) (emacsvox-terminal--maximum-review-lines 2))
    (emacsvox-eat-test--replay
     40 8
     (list (lambda () (setq-local emacsvox-eat-autospeak nil))
           "host$ quiet" '(:wait 110) '(:key 13) "\r\nhost$ " '(:wait 150)
           (lambda () (execute-kbd-macro (kbd "C-e q o")))
           '(:speech "No command output")
           "more" '(:wait 100) '(:key 13) "\r\n1\r\n2\r\n3\r\n4\r\n5\r\nhost$ " '(:wait 150)
           (lambda () (execute-kbd-macro (kbd "C-e q o")))
           '(:speech "Earlier output omitted. 2\n3\n2 additional retained rows not spoken")
           (lambda ()
             (execute-kbd-macro (kbd "C-u C-e q o"))
             (should (search-forward "2\n3\n4\n5" nil t))
             (execute-kbd-macro (kbd "q")))
           '(:speech "Output review. Result 2 of 2. Earlier output omitted. 2" "Output review closed"))))
  (emacsvox-eat-test--replay
   40 6
   (list (lambda () (setq-local emacsvox-eat-autospeak nil))
         "\e[?1049h\e[6;1H[lab] 0:sh*\e[H\e[1;5rhost$ demo" '(:wait 130) '(:key 13)
         "\r\n1\r\n2\r\n3\r\n4\r\n5\r\nhost$ " '(:wait 180)
         (lambda () (execute-kbd-macro (kbd "C-e q o")))
         '(:speech "Some output was missed\n2\n3\n4\n5")
         (lambda ()
           (execute-kbd-macro (kbd "C-u C-e q o"))
           (should (looking-at "2\n3\n4\n5"))
           (forward-line -1)
           (should (looking-at "Some output was missed"))
           (execute-kbd-macro (kbd "q")))
         '(:speech "Output review. Result 1 of 1. Incomplete output. 2"
                   "Output review closed"))))

(provide 'emacsvox-terminal-result-review-tests)
;;; emacsvox-terminal-result-review-tests.el ends here

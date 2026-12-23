;;; emacsvox-terminal-completion-tests.el --- Shell and terminal completion  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Code:

(require 'emacsvox-eat-test-support)

(ert-deftest emacsvox-eat-speaks-same-line-directory-completion ()
  "A quiesced terminal completion speaks its final path component."
  (with-temp-buffer
    (let ((eat-terminal (emacsvox-eat-test--make-terminal))
          submissions)
      (unwind-protect
          (progn
            (eat-term-resize eat-terminal 30 4)
            (eat-term-process-output eat-terminal "$ ~/sr")
            (eat-term-redisplay eat-terminal)
            (emacsvox-terminal--capture-completion
             (eat-term-display-cursor eat-terminal))
            (let ((old
                   (plist-get emacsvox-terminal--completion-snapshot :screen)))
              (eat-term-process-output eat-terminal "\r$ ~/src/")
              (eat-term-redisplay eat-terminal)
              (let* ((new (emacsvox-terminal--capture-screen))
                     (diff (emacsvox-terminal--screen-diff old new)))
                (cl-letf (((symbol-function 'emacsvox-aural-submit)
                           (lambda (content &rest arguments)
                             (push (list content arguments) submissions))))
                  (emacsvox-terminal--screen-quiesced diff new))))
            (should-not emacsvox-terminal--completion-snapshot)
            (should-not emacsvox-terminal--completion-timer)
            (should (equal (caar submissions) "src/"))
            (should
             (equal (plist-get (cadar submissions) :facts)
                    '(:role candidate
                      :events (completion-input-updated)))))
        (emacsvox-terminal--cancel-completion)
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-autospeak-off-preserves-requested-completion ()
  "An explicit terminal completion remains spoken with autospeak off."
  (let ((emacsvox-eat-autospeak nil))
    (funcall (ert-test-body
              (ert-get-test 'emacsvox-eat-speaks-same-line-directory-completion)))))

(ert-deftest emacsvox-eat-multiline-completion-defers-to-quiesced-output ()
  "A candidate listing does not trigger arbitrary immediate cursor speech."
  (with-temp-buffer
    (insert "$ ~/sr")
    (emacsvox-terminal--attach emacsvox-eat--adapter)
    (let ((eat-terminal 'terminal)
          events)
      (cl-letf (((symbol-function 'emacsvox-eat--live-p) #'always)
                ((symbol-function 'eat-term-display-cursor)
                 (lambda (_terminal) (point-marker)))
                ((symbol-function 'emacsvox-terminal--capture-screen)
                 (lambda () '(:generation 0 :rows ("$ ~/sr"))))
                ((symbol-function 'emacsvox-terminal--observe-screen) #'ignore)
                ((symbol-function 'emacsvox-terminal--selected-buffer-p)
                 (lambda () t))
                ((symbol-function 'tts-speak)
                 (lambda (text) (push (list 'speak text) events)))
                ((symbol-function 'emacsvox-speak-line)
                 (lambda () (push '(line) events)))
                ((symbol-function 'emacsvox-speak-this-char)
                 (lambda (char) (push (list 'char char) events))))
        (emacsvox--advice-eat-self-input-before 1 ?\t)
        (erase-buffer)
        (insert "src/ source/\n$ ~/src/")
        (emacsvox-eat-update-hook))
      (should emacsvox-terminal--completion-snapshot)
      (should (timerp emacsvox-terminal--completion-timer))
      (should-not events)
      (emacsvox-terminal--cancel-completion))))

(ert-deftest emacsvox-eat-alternate-inline-completion ()
  "Read a field extended by Tab at a shell prompt, without the prompt."
  (let ((enable (lambda () (setq emacsvox-terminal--alternate-screen-editing t)))
        (tab (lambda () (eat-self-input 1 ?\t))))
    (should (equal (emacsvox-eat-test--alternate-output
                    "host$ cd sr" enable tab "c/")
                   '("src/")))
    (should (equal (emacsvox-eat-test--alternate-output
                    "host$ cd ~/sr" enable tab "c/")
                   '("src/")))
    (should-not (emacsvox-eat-test--alternate-output "host$ cd sr" tab "c/"))
    (should-not (emacsvox-eat-test--alternate-output "Search: sr" enable tab "c/"))
    (should-not (emacsvox-eat-test--alternate-output
                 "host$ cd sr" enable tab "\e[6;1H[updated]\e[1;12H"))
    (should-not (emacsvox-eat-test--alternate-output
                 "host$ cd sr" enable tab "\r\nanother row"))))

(ert-deftest emacsvox-eat-alternate-screen-tab-records-navigation-not-completion ()
  "Tab on an application screen is navigation, not shell completion."
  (with-temp-buffer
    (emacsvox-terminal--attach emacsvox-eat--adapter)
    (let ((eat-terminal 'terminal)
          (emacsvox-terminal--generation 4)
          (emacsvox-terminal--screen-snapshot
           '(:generation 4 :alternate-screen t
             :cursor-row 2 :cursor-column 7)))
      (cl-letf (((symbol-function 'emacsvox-eat--live-p) #'always))
        (emacsvox--advice-eat-self-input-before 1 'tab))
      (should-not emacsvox-terminal--completion-snapshot)
      (should-not emacsvox-terminal--recent-input)
      (should
       (equal
        (plist-get emacsvox-terminal--recent-navigation-intent :direction)
        'forward))
      (should
       (= (plist-get emacsvox-terminal--recent-navigation-intent :generation) 4))
      (should
       (= (plist-get emacsvox-terminal--recent-navigation-intent :cursor-row) 2))
      (should-not
       (plist-member emacsvox-terminal--recent-navigation-intent :event)))))

(ert-deftest emacsvox-eat-navigation-intents-merge-only-one-direction ()
  "A mixed navigation burst is marked ambiguous instead of misclassified."
  (with-temp-buffer
    (let ((emacsvox-terminal--generation 2)
          (up (list :generation 2 :direction 'up
                    :deadline (+ (float-time) 1) :count 1))
          (later-up (list :generation 2 :direction 'up
                          :deadline (+ (float-time) 2) :count 1))
          (down (list :generation 2 :direction 'down
                      :deadline (+ (float-time) 2) :count 1)))
      (emacsvox-terminal--merge-pending-navigation-intent up)
      (emacsvox-terminal--merge-pending-navigation-intent later-up)
      (should
       (= (plist-get emacsvox-terminal--pending-navigation-intent :count) 2))
      (emacsvox-terminal--merge-pending-navigation-intent down)
      (should
       (plist-get emacsvox-terminal--pending-navigation-intent :ambiguous)))))

(ert-deftest emacsvox-eat-quiescence-carries-current-navigation-intent ()
  "Quiescence passes normalized navigation to classification exactly once."
  (with-temp-buffer
    (let ((emacsvox-terminal--generation 5)
          (emacsvox-terminal--update-serial 8)
          (emacsvox-terminal--quiescence-timer t)
          (emacsvox-terminal--pending-screen-baseline
           '(:generation 5 :text "One" :rows ("One")))
          (emacsvox-terminal--pending-screen-diff '(:changes (style cursor)))
          (emacsvox-terminal--screen-snapshot
           '(:generation 5 :text "Two" :rows ("Two")))
          (emacsvox-terminal--pending-navigation-intent
           (list :generation 5 :direction 'down
                 :deadline (+ (float-time) 1) :count 1))
          delivered-diff)
      (cl-letf (((symbol-function 'emacsvox-terminal--selected-buffer-p)
                 (lambda () t))
                ((symbol-function 'emacsvox-terminal--following-live-p)
                 (lambda () t))
                ((symbol-function 'emacsvox-terminal--likely-focus-change)
                 (lambda (old new _diff navigation)
                   (should
                    (equal (plist-get old :text) "One"))
                   (should
                    (equal (plist-get new :text) "Two"))
                   (should
                    (eq (plist-get navigation :direction) 'down))
                   '(:kind highlight :text "Two")))
                ((symbol-function 'emacsvox-terminal--screen-quiesced)
                 (lambda (diff _snapshot _burst _policy) (setq delivered-diff diff))))
        (emacsvox-terminal--finish-quiescence (current-buffer) 5 8))
      (should
       (equal
        (plist-get (plist-get delivered-diff :navigation) :direction)
        'down))
      (let ((focus (plist-get delivered-diff :likely-focus)))
        (should (eq (plist-get focus :kind) 'highlight))
        (should (equal (plist-get focus :text) "Two"))
        (should (= (plist-get focus :screen-serial) 8))
        (should (numberp (plist-get focus :observed-at))))
      (should-not emacsvox-terminal--pending-navigation-intent)
      (should-not emacsvox-terminal--quiescence-timer))))

(ert-deftest emacsvox-eat-terminal-tab-does-not-require-private-mode-state ()
  "Any Tab delivered by `eat-self-input' starts terminal completion tracking."
  (with-temp-buffer
    (emacsvox-terminal--attach emacsvox-eat--adapter)
    (let ((eat-terminal 'terminal)
          captured-cursor)
      (cl-letf (((symbol-function 'emacsvox-eat--live-p) #'always)
                ((symbol-function 'eat-term-display-cursor)
                 (lambda (_terminal) 'cursor))
                ((symbol-function 'emacsvox-terminal--capture-completion)
                 (lambda (cursor) (setq captured-cursor cursor))))
        (emacsvox--advice-eat-self-input-before 1 'tab))
      (should (eq captured-cursor 'cursor)))))

(ert-deftest emacsvox-eat-completion-captures-bounded-public-screen-state ()
  "Pre-Tab state includes generation, deadline, cursor facts, and screen data."
  (with-temp-buffer
    (let ((eat-terminal (emacsvox-eat-test--make-terminal))
          (emacsvox-terminal--generation 6))
      (unwind-protect
          (progn
            (eat-term-resize eat-terminal 30 4)
            (eat-term-process-output eat-terminal "$ ~/sr")
            (eat-term-redisplay eat-terminal)
            (emacsvox-terminal--capture-completion
             (eat-term-display-cursor eat-terminal))
            (let* ((transaction emacsvox-terminal--completion-snapshot)
                   (screen (plist-get transaction :screen)))
              (should (= (plist-get transaction :generation) 6))
              (should (eq screen (emacsvox-terminal--current-completion-screen)))
              (should
               (= (- (plist-get transaction :deadline)
                     (plist-get transaction :started-at))
                  emacsvox-terminal--completion-timeout))
              (should (equal (plist-get screen :rows) '("$ ~/sr")))
              (should (= (plist-get screen :cursor-row) 0))
              (should (= (plist-get screen :cursor-column) 6))
              (should (integerp (plist-get screen :display-beginning)))
              (should (integerp (plist-get screen :display-end)))
              (should (timerp emacsvox-terminal--completion-timer))))
        (emacsvox-terminal--cancel-completion)
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-completion-survives-compatible-intermediate-update ()
  "Keep the original prompt across a resize and claim its expansion once."
  (with-temp-buffer
    (let ((emacsvox-terminal--generation 2)
          (old (emacsvox-eat-test--screen "$ ~/sr" 30 2))
          (resized (emacsvox-eat-test--screen "$ ~/sr" 40 2))
          (new (emacsvox-eat-test--screen "$ ~/src/" 40 2)))
      (emacsvox-terminal--begin-completion old)
      (should-not (emacsvox-terminal--completion-response old))
      (should-not (emacsvox-terminal--completion-response resized))
      (should (eq old (emacsvox-terminal--current-completion-screen)))
      (should (equal (emacsvox-terminal--completion-response new)
                     '(inline completion "src/")))
      (should-not (emacsvox-terminal--completion-pending-p))
      (should-not (emacsvox-terminal--completion-response new)))))

(ert-deftest emacsvox-eat-inline-completion-is-screen-based-and-path-aware ()
  "Inline labels handle wrapping, quoting, escapes, Unicode, and punctuation."
  (dolist
      (case
       '(("$ ~/sr" "$ ~/src/" 30 "src/")
         ("$ git pul" "$ git pull " 30 "pull")
         ("$ cat alpha" "$ cat alpha\\ beta " 30 "alpha\\ beta")
         ("$ cat \"alpha b" "$ cat \"alpha beta\" "
          30 "$ cat \"alpha beta\"")
         ("$ cat caf" "$ cat café " 30 "café") ; codespell:ignore caf
         ("$ cat foo" "$ cat foo\\(bar\\) " 30 "foo\\(bar\\)")
         ("$ cat semi" "$ cat semi\\;colon " 30 "semi\\;colon")
         ("$ pick foo" "$ pick bar" 30 "bar")
         ("$ cmd | gi" "$ cmd | git " 30 "git")
         ("$ 123~/sr" "$ 123~/src\n/" 10 "src/")))
    (pcase-let ((`(,old-text ,new-text ,width ,expected) case))
      (let* ((old (emacsvox-eat-test--screen old-text width))
             (new (emacsvox-eat-test--screen new-text width))
             (result (emacsvox-terminal--completion-change old new)))
        (should (equal (plist-get result :text) expected))
        (should (plist-get (plist-get result :diff) :user-input))))))

(ert-deftest emacsvox-eat-inline-completion-rejects-output-and-unsafe-state ()
  "Candidate rows, shorter replacements, alternate screens, and generations fail closed."
  (let* ((old (emacsvox-eat-test--screen "$ git pu" 30 2))
         (candidate-and-expansion
          (emacsvox-eat-test--screen "pull  push\n$ git pul" 30 2))
         (shorter (emacsvox-eat-test--screen "$ git p" 30 2))
         (alternate (copy-tree (emacsvox-eat-test--screen "$ git pull" 30 2)))
         (replacement (emacsvox-eat-test--screen "$ git pull" 30 3)))
    (setf (plist-get alternate :alternate-screen) t)
    (let ((change (emacsvox-terminal--completion-change old candidate-and-expansion)))
      (should (plist-get change :candidates))
      (should-not (plist-get change :text)))
    (should-not (emacsvox-terminal--completion-change old shorter))
    (should-not (emacsvox-terminal--completion-change old alternate))
    (should-not (emacsvox-terminal--completion-change old replacement))))

(ert-deftest emacsvox-eat-completion-output-preserves-columns-and-help-rows ()
  "Bash columns and router descriptions remain ordered screen rows."
  (dolist
      (case
       '(("$ git pu"
          "$ git pu\npull    push\n$ git pu"
          ("pull    push") items ("pull" "push"))
         ("router# sh"
          "router# sh\nshow      Display system information\nshutdown  Halt the device\nrouter# sh"
          ("show      Display system information"
           "shutdown  Halt the device") rows nil)))
    (pcase-let ((`(,old-text ,new-text ,expected ,layout ,items) case))
      (let* ((change (emacsvox-terminal--completion-change
                      (emacsvox-eat-test--screen old-text 80)
                      (emacsvox-eat-test--screen new-text 80)))
             (result (plist-get change :candidates)))
        (should (equal (plist-get result :rows) expected))
        (should (= (plist-get result :row-count) (length expected)))
        (should (eq (plist-get result :layout) layout))
        (should (equal (plist-get result :items) items))
        (should (eq (plist-get result :confidence) 'anchored))))))

(ert-deftest emacsvox-eat-inline-completion-does-not-reclassify-history ()
  "Unchanged rows above an inline redraw are not completion candidates."
  (let* ((old (emacsvox-eat-test--screen "history\n$ git pul" 80))
         (new (emacsvox-eat-test--screen "history\n$ git pull " 80))
         (change (emacsvox-terminal--completion-change old new)))
    (should (equal (plist-get change :text) "pull"))
    (should-not (plist-get change :candidates))))

(ert-deftest emacsvox-eat-completion-output-aligns-scroll-and-fails-closed ()
  "Retained history is removed; a lost old anchor is explicitly uncertain."
  (let* ((old
          (emacsvox-eat-test--screen
           "history one\nhistory two\n$ git pu" 80))
         (scrolled
          (emacsvox-eat-test--screen
           "history two\n$ git pu\npull\npush\n$ git pu" 80))
         (unanchored
          (emacsvox-eat-test--screen
           "candidate one\ncandidate two\n$ git pu" 80))
         (scrolled-result (plist-get (emacsvox-terminal--completion-change old scrolled) :candidates))
         (unanchored-result (plist-get (emacsvox-terminal--completion-change old unanchored) :candidates)))
    (should (equal (plist-get scrolled-result :rows) '("pull" "push")))
    (should (eq (plist-get scrolled-result :confidence) 'anchored))
    (should
     (equal (plist-get unanchored-result :rows)
            '("candidate one" "candidate two")))
    (should (eq (plist-get unanchored-result :confidence) 'unanchored))))

(ert-deftest emacsvox-eat-completion-output-waits-for-redrawn-input ()
  "Partial candidate chunks do not end the completion transaction."
  (with-temp-buffer
    (let ((emacsvox-terminal--generation 1)
          (old (emacsvox-eat-test--screen "$ git pu" 80))
          (partial (emacsvox-eat-test--screen "$ git pu\npull    push" 80))
          (final (emacsvox-eat-test--screen "$ git pu\npull    push\n$ git pu" 80)))
      (emacsvox-terminal--begin-completion old)
      (should-not (emacsvox-terminal--completion-response partial))
      (should (eq old (emacsvox-terminal--current-completion-screen)))
      (let ((response (emacsvox-terminal--completion-response final)))
        (should (eq (car response) 'candidates))
        (should (equal (plist-get (nth 2 response) :rows) '("pull    push")))
        (dolist (key '(:old-input :new-input :diff :signature))
          (should-not (plist-member (nth 2 response) key))
          (should-not (plist-member (emacsvox-terminal--retained-completion) key))))
      (should-not (emacsvox-terminal--completion-pending-p))
      (should-not (emacsvox-terminal--completion-response final)))))

(ert-deftest emacsvox-eat-real-split-candidate-output-waits-for-prompt ()
  "Real EAT candidate chunks classify only after the input is redrawn."
  (with-temp-buffer
    (let ((eat-terminal (emacsvox-eat-test--make-terminal)))
      (unwind-protect
          (progn
            (eat-term-resize eat-terminal 40 6)
            (eat-term-process-output eat-terminal "$ git pu")
            (eat-term-redisplay eat-terminal)
            (let ((old (emacsvox-terminal--capture-screen)))
              (eat-term-process-output eat-terminal "\r\npull")
              (eat-term-redisplay eat-terminal)
              (should-not (emacsvox-terminal--completion-change old (emacsvox-terminal--capture-screen)))
              (eat-term-process-output
               eat-terminal "    push\r\n$ git pu")
              (eat-term-redisplay eat-terminal)
              (let* ((change (emacsvox-terminal--completion-change old (emacsvox-terminal--capture-screen)))
                     (result (plist-get change :candidates)))
                (should (equal (plist-get result :rows)
                               '("pull    push")))
                (should (eq (plist-get result :confidence) 'anchored)))))
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-bash-readline-unique-ambiguous-and-repeated-tab ()
  "A disposable Bash PTY drives inline, list, bell, and repeat transactions."
  (skip-unless (executable-find "bash"))
  (let ((buffer (generate-new-buffer " *emacsvox-eat-bash*"))
        process submissions bells)
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer buffer)
          (cl-letf (((symbol-function 'emacsvox-aural-submit)
                     (lambda (content &rest arguments)
                       (push (list content arguments) submissions)))
                    ((symbol-function 'ding)
                     (lambda (&rest _) (push 'bell bells))))
            (unwind-protect
                (progn
                  (eat-mode)
                  (let ((process-environment
                         (cons "INPUTRC=/dev/null" process-environment)))
                    (eat-exec
                     buffer "emacsvox-eat-bash" (executable-find "bash") nil
                     '("--noprofile" "--norc" "-i")))
                  (setq process (get-buffer-process buffer))
                  (eat-semi-char-mode)
                  (should
                   (emacsvox-eat-test--wait-until
                    process
                    (lambda ()
                      (string-match-p
                       "bash-[^ ]+[$#] "
                       (emacsvox-eat-test--screen-text)))))
                  (eat-term-send-string
                   eat-terminal
                   (concat
                    "PS1='EATTEST> '; PROMPT_COMMAND=; "
                    "_eat_git() { COMPREPLY=( $(compgen -W 'pull push' -- "
                    "\"${COMP_WORDS[COMP_CWORD]}\") ); }; "
                    "complete -F _eat_git git; "
                    "bind 'set page-completions off'\n"))
                  (should
                   (emacsvox-eat-test--wait-until
                    process
                    (lambda ()
                      (string-suffix-p
                       "EATTEST> " (emacsvox-eat-test--screen-text)))))

                  ;; Unique programmable completion.
                  (eat-term-send-string eat-terminal "git pul")
                  (should
                   (emacsvox-eat-test--wait-until
                    process
                    (lambda ()
                      (string-suffix-p
                       "EATTEST> git pul"
                       (emacsvox-eat-test--screen-text)))))
                  (setq submissions nil bells nil)
                  (eat-self-input 1 'tab)
                  (should
                   (emacsvox-eat-test--wait-until
                    process
                    (lambda ()
                      (string-suffix-p
                       "EATTEST> git pull "
                       (emacsvox-eat-test--screen-text)))))
                  (should
                   (emacsvox-eat-test--wait-until
                    process
                    (lambda ()
                      (and (null emacsvox-terminal--completion-snapshot)
                           (null emacsvox-terminal--quiescence-timer)))))
                  (should
                   (cl-find-if
                    (lambda (submission)
                      (and (equal (car submission) "pull")
                           (equal
                            (plist-get (cadr submission) :facts)
                            '(:role candidate
                              :events (completion-input-updated)))))
                    submissions))

                  ;; Ambiguous completion needs a second Tab to display rows.
                  (eat-term-send-string eat-terminal (concat "\C-u" "git pu"))
                  (should
                   (emacsvox-eat-test--wait-until
                    process
                    (lambda ()
                      (string-suffix-p
                       "EATTEST> git pu"
                       (emacsvox-eat-test--screen-text)))))
                  (setq submissions nil bells nil
                        emacsvox-terminal--last-completion-output nil)
                  (eat-self-input 1 'tab)
                  (emacsvox-eat-test--wait-until
                   process (lambda () bells) 0.4)
                  (eat-self-input 1 'tab)
                  (should
                   (emacsvox-eat-test--wait-until
                    process
                    (lambda () emacsvox-terminal--last-completion-output)))
                  (should bells)
                  (should
                   (equal
                    (plist-get emacsvox-terminal--last-completion-output :items)
                    '("pull" "push")))
                  (should
                   (cl-find-if
                    (lambda (submission)
                      (string-prefix-p "2 candidates\n" (car submission)))
                    submissions))

                  ;; Repeating the same display reports its count only.
                  (setq submissions nil)
                  (eat-self-input 1 'tab)
                  (unless
                      (emacsvox-eat-test--wait-until
                       process
                       (lambda ()
                         (cl-find-if
                          (lambda (submission)
                            (equal (car submission) "Same 2 candidates"))
                          submissions))
                       0.4)
                    (eat-self-input 1 'tab))
                  (should
                   (emacsvox-eat-test--wait-until
                    process
                    (lambda ()
                      (cl-find-if
                       (lambda (submission)
                         (equal (car submission) "Same 2 candidates"))
                       submissions)))))
              (emacsvox-eat-test--stop-process process))))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest emacsvox-eat-bash-readline-files-preserve-visible-spelling ()
  "Real file completion handles spaces, Unicode, punctuation, and directories."
  (skip-unless (executable-find "bash"))
  (let ((buffer (generate-new-buffer " *emacsvox-eat-bash-files*"))
        (directory (make-temp-file "emacsvox-eat-files-" t))
        process submissions)
    (unwind-protect
        (progn
          (dolist (name '("alpha beta" "café" "foo(bar)" "semi;colon"))
            (write-region "" nil (expand-file-name name directory) nil 'silent))
          (make-directory (expand-file-name "srcunique" directory))
          (save-window-excursion
            (switch-to-buffer buffer)
            (cl-letf (((symbol-function 'emacsvox-aural-submit)
                       (lambda (content &rest arguments)
                         (push (list content arguments) submissions)))
                      ((symbol-function 'ding) #'ignore))
              (unwind-protect
                  (progn
                    (eat-mode)
                    (let ((process-environment
                           (cons "INPUTRC=/dev/null" process-environment)))
                      (eat-exec
                       buffer "emacsvox-eat-bash-files"
                       (executable-find "bash") nil
                       '("--noprofile" "--norc" "-i")))
                    (setq process (get-buffer-process buffer))
                    (eat-semi-char-mode)
                    (should
                     (emacsvox-eat-test--wait-until
                      process
                      (lambda ()
                        (string-match-p
                         "bash-[^ ]+[$#] "
                         (emacsvox-eat-test--screen-text)))))
                    (eat-term-send-string
                     eat-terminal
                     (format
                      "PS1='EATFILE> '; PROMPT_COMMAND=; cd -- %s\n"
                      (shell-quote-argument directory)))
                    (should
                     (emacsvox-eat-test--wait-until
                      process
                      (lambda ()
                        (string-suffix-p
                         "EATFILE> " (emacsvox-eat-test--screen-text)))))
                    (cl-labels
                        ((complete
                          (input expected)
                          (eat-term-send-string
                           eat-terminal (concat "\C-u" input))
                          (should
                           (emacsvox-eat-test--wait-until
                            process
                            (lambda ()
                              (string-suffix-p
                               (concat "EATFILE> " input)
                               (emacsvox-eat-test--screen-text)))))
                          (setq submissions nil)
                          (eat-self-input 1 'tab)
                          (should
                           (emacsvox-eat-test--wait-until
                            process
                            (lambda ()
                              (cl-find-if
                               (lambda (submission)
                                 (and (equal (car submission) expected)
                                      (equal
                                       (plist-get
                                        (cadr submission) :facts)
                                       '(:role candidate
                                         :events
                                         (completion-input-updated)))))
                               submissions))))))
                      (complete "cat alpha" "alpha\\ beta")
                      (complete "cat caf" "café") ; codespell:ignore caf
                      (complete "cat foo" "foo\\(bar\\)")
                      (complete "cat semi" "semi\\;colon")
                      (complete "cd srcu" "srcunique/")))
                (emacsvox-eat-test--stop-process process)))))
      (when (buffer-live-p buffer) (kill-buffer buffer))
      (when (file-directory-p directory) (delete-directory directory t)))))

(ert-deftest emacsvox-eat-router-help-fixture-coalesces-delayed-rows-and-bell ()
  "A local raw-terminal fixture models delayed router help without networking."
  (skip-unless (executable-find "python3"))
  (let ((buffer (generate-new-buffer " *emacsvox-eat-router*"))
        (script
         (concat
          "import os,sys,time,tty\n"
          "tty.setraw(0)\n"
          "sys.stdout.write('router# sh'); sys.stdout.flush()\n"
          "while True:\n"
          " c=os.read(0,1)\n"
          " if c==b'\\t':\n"
          "  sys.stdout.write('\\r\\nshow      Display system information\\r\\n'); sys.stdout.flush()\n"
          "  time.sleep(0.08)\n"
          "  sys.stdout.write('shutdown  Halt the device\\a\\r\\nrouter# sh'); sys.stdout.flush()\n"
          " elif c in (b'\\x03',b'\\x04'):\n"
          "  break\n"))
        process submissions bells)
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer buffer)
          (cl-letf (((symbol-function 'emacsvox-aural-submit)
                     (lambda (content &rest arguments)
                       (push (list content arguments) submissions)))
                    ((symbol-function 'ding)
                     (lambda (&rest _) (push 'bell bells))))
            (unwind-protect
                (progn
                  (eat-mode)
                  (eat-exec
                   buffer "emacsvox-eat-router"
                   (executable-find "python3") nil
                   (list "-u" "-c" script))
                  (setq process (get-buffer-process buffer))
                  (eat-semi-char-mode)
                  (should
                   (emacsvox-eat-test--wait-until
                    process
                    (lambda ()
                      (equal (emacsvox-eat-test--screen-text)
                             "router# sh"))))
                  (setq submissions nil bells nil)
                  (eat-self-input 1 'tab)
                  (should
                   (emacsvox-eat-test--wait-until
                    process
                    (lambda () emacsvox-terminal--last-completion-output)))
                  (should
                   (equal
                    (plist-get emacsvox-terminal--last-completion-output :rows)
                    '("show      Display system information"
                      "shutdown  Halt the device")))
                  (should
                   (eq (plist-get
                        emacsvox-terminal--last-completion-output :layout)
                       'rows))
                  (should bells)
                  (let ((candidate-submissions
                         (cl-remove-if-not
                          (lambda (submission)
                            (eq (plist-get
                                 (cadr submission) :occasion)
                                'state-change))
                          submissions)))
                    (should (= (length candidate-submissions) 1))
                    (should
                     (equal
                      (caar candidate-submissions)
                      (concat
                       "2 completion rows\n"
                       "show      Display system information\n"
                       "shutdown  Halt the device")))))
              (emacsvox-eat-test--stop-process process))))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest emacsvox-eat-partial-candidate-rows-do-not-speak-twice ()
  "A completed partial row waits silently for the redrawn completion input."
  (with-temp-buffer
    (let* ((emacsvox-terminal--generation 1)
           (old (emacsvox-eat-test--screen "$ git pu" 80))
           (partial
            (emacsvox-eat-test--screen "$ git pu\npull    push\n" 80))
           (final
            (emacsvox-eat-test--screen
             "$ git pu\npull    push\n$ git pu" 80))
           submissions)
      (emacsvox-terminal--begin-completion old)
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (lambda (&rest arguments) (push arguments submissions))))
        (emacsvox-terminal--screen-quiesced
         (emacsvox-terminal--screen-diff old partial) partial)
        (should-not submissions)
        (should (emacsvox-terminal--completion-pending-p))
        (emacsvox-terminal--screen-quiesced
         (emacsvox-terminal--screen-diff partial final) final))
      (should (= (length submissions) 1))
      (should (equal (caar submissions) "2 candidates\npull\npush"))
      (should-not (emacsvox-terminal--completion-pending-p)))))

(ert-deftest emacsvox-eat-candidate-output-is-semantic-retained-and-singular ()
  "Completion rows replace ordinary output speech and remain reviewable."
  (with-temp-buffer
    (let* ((emacsvox-terminal--generation 1)
           (old (emacsvox-eat-test--screen "$ git pu" 80))
           (new
            (emacsvox-eat-test--screen
             "$ git pu\npull    push\n$ git pu" 80))
           (diff (emacsvox-terminal--screen-diff old new))
           submissions)
      (emacsvox-terminal--begin-completion old)
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (lambda (content &rest arguments)
                   (push (list content arguments) submissions))))
        (emacsvox-terminal--screen-quiesced diff new))
      (should (= (length submissions) 1))
      (should (equal (caar submissions) "2 candidates\npull\npush"))
      (should
       (equal (plist-get (cadar submissions) :facts)
              '(:role candidate :events (operation-completed))))
      (should-not (emacsvox-terminal--completion-pending-p))
      (should
       (equal (plist-get (emacsvox-terminal--retained-completion) :rows)
              '("pull    push")))
      (should
       (eq (plist-get (emacsvox-terminal--retained-completion) :confidence)
           'anchored)))))


(ert-deftest emacsvox-eat-completion-presentation-counts-without-inventing-items ()
  "Candidate cells get item counts; descriptive output keeps row counts."
  (let ((candidates
         '(:rows ("pull    push") :row-count 1
           :items ("pull" "push") :item-count 2 :layout items
           :confidence anchored))
        (help
         '(:rows ("show      Display system information"
                  "shutdown  Halt the device")
           :row-count 2 :items nil :item-count nil :layout rows
           :confidence anchored))
        (uncertain
         '(:rows ("pull" "push") :row-count 2
           :items ("pull" "push") :item-count 2 :layout items
           :confidence unanchored))
        submissions)
    (cl-letf (((symbol-function 'emacsvox-aural-submit)
               (lambda (content &rest _) (push content submissions))))
      (emacsvox-terminal--present-completion-output candidates)
      (emacsvox-terminal--present-completion-output help)
      (emacsvox-terminal--present-completion-output uncertain))
    (should
     (equal
      (nreverse submissions)
      '("2 candidates\npull\npush"
        "2 completion rows\nshow      Display system information\nshutdown  Halt the device"
        "At least 2 visible candidates\npull\npush")))))

(ert-deftest emacsvox-eat-completion-presentation-bounds-large-item-lists ()
  "A large inferred list announces its count, subset, and truncation."
  (let* ((items
          (mapcar (lambda (number) (format "candidate-%02d" number))
                  (number-sequence 1 12)))
         (completion
          (list :rows items :row-count 12 :items items :item-count 12
                :layout 'items :confidence 'anchored))
         submission)
    (cl-letf (((symbol-function 'emacsvox-aural-submit)
               (lambda (content &rest _) (setq submission content))))
      (emacsvox-terminal--present-completion-output completion))
    (should
     (equal
      submission
      (concat
       "12 candidates\n"
       (string-join (emacsvox-terminal--list-slice items 0 8) "\n")
       "\n4 additional candidates not spoken")))
    (should (= (length (plist-get completion :rows)) 12))))

(ert-deftest emacsvox-eat-real-overflowing-list-reports-a-visible-lower-bound ()
  "A list that scrolls away its anchor does not claim a false total count."
  (with-temp-buffer
    (let ((eat-terminal (emacsvox-eat-test--make-terminal)))
      (unwind-protect
          (progn
            (eat-term-resize eat-terminal 40 6)
            (eat-term-process-output eat-terminal "$ c")
            (eat-term-redisplay eat-terminal)
            (let ((old (emacsvox-terminal--capture-screen)))
              (eat-term-process-output
               eat-terminal
               (concat
                "\r\n"
                (mapconcat
                 (lambda (number) (format "candidate-%02d" number))
                 (number-sequence 1 20) "\r\n")
                "\r\n$ c"))
              (eat-term-redisplay eat-terminal)
              (let* ((change (emacsvox-terminal--completion-change old (emacsvox-terminal--capture-screen)))
                     (result (plist-get change :candidates)))
                (should (eq (plist-get result :confidence) 'unanchored))
                (should (= (plist-get result :item-count) 5))
                (should
                 (equal (emacsvox-terminal--completion-count-text result)
                        "At least 5 visible candidates")))))
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-repeated-completion-output-is-deduplicated ()
  "Reflowed candidates get a short announcement and retain the new rows."
  (with-temp-buffer
    (let ((emacsvox-terminal--generation 1)
          (prompt (emacsvox-eat-test--screen "$ git pu" 80))
          submissions)
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (lambda (content &rest _) (push content submissions))))
        (dolist (rows '("pull    push   " "pull\npush"))
          (emacsvox-terminal--begin-completion prompt)
          (let* ((new (emacsvox-eat-test--screen (concat "$ git pu\n" rows "\n$ git pu") 80))
                 (response (emacsvox-terminal--completion-response new)))
            (emacsvox-terminal--deliver-response response)
            (should
             (string-suffix-p
              (if (cdr submissions)
                  "Tab went to the program. Same list, only the count selected for speech"
                "Tab went to the program. Completion list selected for speech")
              (emacsvox-terminal--explain-view))))))
      (should (equal (nreverse submissions) '("2 candidates\npull\npush" "Same 2 candidates")))
      (let ((retained (emacsvox-terminal--retained-completion)))
        (should (equal (plist-get retained :rows) '("pull" "push")))
        (should-not (plist-member retained :repeated))))))

(ert-deftest emacsvox-eat-completion-includes-the-last-column ()
  "Read the whole rendered field even when a completion exactly fills a row."
  (dolist (case '(("$ 12~/sr" "c/" "src/")
                  ("$ git pul" "l" "pull")
                  ("$ pick a" "界" "a界")
                  ("$ 1234~/sr" "c/" "src/")))
    (pcase-let ((`(,initial ,suffix ,expected) case))
      (with-temp-buffer
        (let ((eat-terminal (emacsvox-eat-test--make-terminal))
              spoken)
          (unwind-protect
              (cl-letf (((symbol-function 'emacsvox-terminal--submit)
                         (lambda (text &rest _) (push text spoken))))
                (eat-term-resize eat-terminal 10 4)
                (eat-term-process-output eat-terminal initial)
                (eat-term-redisplay eat-terminal)
                (emacsvox-terminal--capture-completion (eat-term-display-cursor eat-terminal))
                (let ((old (plist-get emacsvox-terminal--completion-snapshot :screen)))
                  (eat-term-process-output eat-terminal suffix)
                  (eat-term-redisplay eat-terminal)
                  (let ((new (emacsvox-terminal--capture-screen)))
                    (emacsvox-terminal--screen-quiesced (emacsvox-terminal--screen-diff old new) new)))
                (ert-info ((format "Completing %S with %S" initial suffix))
                  (should (equal spoken (list expected)))))
            (emacsvox-terminal--cancel-completion)
            (eat-term-delete eat-terminal)))))))

(ert-deftest emacsvox-eat-real-wrapped-inline-completion-is-one-result ()
  "Public EAT rows reconstruct a completion that crosses a visual wrap."
  (with-temp-buffer
    (let ((eat-terminal (emacsvox-eat-test--make-terminal)))
      (unwind-protect
          (progn
            (eat-term-resize eat-terminal 10 4)
            (eat-term-process-output eat-terminal "$ 123~/sr")
            (eat-term-redisplay eat-terminal)
            (let ((old (emacsvox-terminal--capture-screen)))
              (eat-term-process-output eat-terminal "\r$ 123~/src/")
              (eat-term-redisplay eat-terminal)
              (let* ((new (emacsvox-terminal--capture-screen))
                     (result
                      (emacsvox-terminal--completion-change old new)))
                (should (equal (plist-get new :rows)
                               '("$ 123~/src" "/")))
                (should (equal (plist-get result :text) "src/")))))
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-completion-timeout-requires-current-timer-and-generation ()
  "A late callback cannot expire another Tab, even at the same prompt."
  (with-temp-buffer
    (let ((emacsvox-terminal--generation 3)
          (emacsvox-terminal--last-decision 'completion-pending)
          (screen (emacsvox-eat-test--screen "$ git pu" 80 3)))
      (emacsvox-terminal--begin-completion screen)
      (let ((first emacsvox-terminal--completion-timer))
        (emacsvox-terminal--begin-completion screen)
        (let ((second emacsvox-terminal--completion-timer))
          (apply (timer--function first) (timer--args first))
          (should (eq second emacsvox-terminal--completion-timer))
          (let ((emacsvox-terminal--generation 4))
            (apply (timer--function second) (timer--args second)))
          (should (eq screen (emacsvox-terminal--current-completion-screen)))
          (should (eq 'completion-pending (emacsvox-terminal--decision-reason)))
          (apply (timer--function second) (timer--args second))))
      (should (eq 'completion-unconfirmed (emacsvox-terminal--decision-reason)))
      (should-not (emacsvox-terminal--completion-pending-p))
      (should-not emacsvox-terminal--completion-timer))))

(ert-deftest emacsvox-eat-completion-deadline-before-timer ()
  "Report the same deadline when review or a redraw runs before the timer."
  (dolist (check '(emacsvox-terminal--completion-current-p emacsvox-eat-explain-speech))
    (emacsvox-eat-test--replay
     40 6
     (list "\e[?1049h\e[6;1H[0] 0:bash*\e[Hhost$ cd sr"
           '(:wait 100) '(:speech) '(:key ?\t)
           (lambda ()
             (should emacsvox-terminal--completion-timer)
             (emacsvox-terminal--disarm 'emacsvox-terminal--completion-timer))
           '(:wait 2200) check
           (lambda ()
             (should (eq 'completion-unconfirmed (emacsvox-terminal--decision-reason))))
           '(:sent "\t")))))

(provide 'emacsvox-terminal-completion-tests)
;;; emacsvox-terminal-completion-tests.el ends here

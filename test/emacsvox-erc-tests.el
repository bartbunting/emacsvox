;;; emacsvox-erc-tests.el --- ERC advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated ERC advice.

;;; Code:

(require 'ert)
(require 'erc)
(require 'emacsvox-test-speech)

(let ((module
       (expand-file-name
        "../lisp/integrations/emacsvox-erc.el"
        (file-name-directory (or load-file-name buffer-file-name)))))
  ;; Exercise source even when a compiled integration module exists.
  (load module nil nil))

(ert-deftest emacsvox-erc-advice-is-directly-registered ()
  "ERC advice is attached to current Emacs 31 entry points."
  (dolist
      (entry
       '((erc-mode :after emacsvox--advice-erc-mode-after)
         (erc-select :after emacsvox--advice-erc-select-after)
         (erc-send-current-line
          :around emacsvox--advice-erc-send-current-line-around)
         (erc-insert-line :around emacsvox--advice-erc-insert-line-around)
         (erc-parse-server-response
          :around emacsvox--advice-erc-parse-server-response-around)))
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp target))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-erc-does-not-recreate-removed-commands ()
  "Loading the integration leaves removed ERC entry points undefined."
  (dolist
      (target
       '(erc-send-paragraph
         erc-display-line-buffer
         erc-parse-line-from-server))
    (should-not (fboundp target))))

(ert-deftest emacsvox-erc-key-bindings-use-a-real-prefix ()
  "The ERC local map retains all Emacsvox commands under `C-c'."
  (should
   (eq
    (lookup-key erc-mode-map (kbd "C-c SPC"))
    'emacsvox-erc-toggle-speak-all-participants))
  (should
   (eq
    (lookup-key erc-mode-map (kbd "C-c m"))
    'emacsvox-erc-toggle-my-monitor))
  (should
   (eq
    (lookup-key erc-mode-map (kbd "C-c C-m"))
    'emacsvox-erc-toggle-room-monitor)))

(ert-deftest emacsvox-erc-mode-enables-voice-lock ()
  "Entering ERC refreshes pronunciations and enables voice lock."
  (let ((voice-lock-mode nil)
        refreshed)
    (cl-letf (((symbol-function
                'emacsvox-pronounce-refresh-pronunciations)
               (lambda () (setq refreshed t))))
      (emacsvox--advice-erc-mode-after))
    (should refreshed)
    (should voice-lock-mode)))

(ert-deftest emacsvox-erc-command-feedback-is-target-aware ()
  "Only an accepted interactive input gets a cue, even in a disconnected room."
  (with-temp-buffer
    (let ((erc-mode-hook nil) (erc-modules nil))
      (erc-mode)
      (erc--initialize-markers (point) nil))
    (let* ((erc-warn-about-blank-lines nil)
           (erc-accidental-paste-threshold-seconds nil)
           cues accepted
           (erc-send-completed-hook
            (list (lambda (line) (push line accepted)))))
      (cl-letf (((symbol-function 'emacsvox-icon) (lambda (cue) (push cue cues)))
                ;; Leave validation and completion to ERC.  Never contact a server.
                ((symbol-function 'erc--send-input-lines) #'ignore))
        (call-interactively #'erc-send-current-line)
        (should-not cues)
        (should-not accepted)
        (insert "/help")
        (call-interactively #'erc-send-current-line)
        (should (equal accepted '("/help")))
        (should (equal cues '(select-object)))
        (insert "/help")
        (erc-send-current-line)
        (should (equal accepted '("/help" "/help")))
        (should (equal cues '(select-object)))))))

(ert-deftest emacsvox-erc-inserted-monitored-message-is-spoken ()
  "A monitored inserted message is announced once in its ERC buffer."
  (with-temp-buffer
    (let ((erc-mode-hook nil) (erc-modules nil))
      (erc-mode)
      (erc--initialize-markers (point) nil))
    (setq-local emacsvox-erc-room-monitor t)
    (setq-local emacsvox-erc-monitor-my-messages t)
    (setq-local emacsvox-erc-speak-all-participants t)
    (let (events)
      (cl-letf (((symbol-function 'emacsvox-icon)
                 (lambda (icon) (push (list 'icon icon) events)))
                ((symbol-function 'message)
                 (lambda (format-string &rest arguments)
                   (push
                    (list 'message
                          (apply #'format format-string arguments)
                          emacsvox-speak-messages)
                    events)))
                ((symbol-function 'tts-speak)
                 (lambda (text) (push (list 'speak text) events))))
        (erc-insert-line "<Alex> hello" (current-buffer)))
      (should
       (equal
        (nreverse events)
        '((icon progress)
          (message "<Alex> hello" nil)
          (speak "<Alex> hello")))))))

(ert-deftest emacsvox-erc-unmonitored-message-is-quiet ()
  "An inserted message is quiet when room monitoring is disabled."
  (with-temp-buffer
    (let ((erc-mode-hook nil) (erc-modules nil))
      (erc-mode)
      (erc--initialize-markers (point) nil))
    (setq-local emacsvox-erc-room-monitor nil)
    (setq-local emacsvox-erc-monitor-my-messages t)
    (setq-local emacsvox-erc-speak-all-participants t)
    (let (events)
      (cl-letf (((symbol-function 'emacsvox-icon)
                 (lambda (&rest arguments) (push arguments events)))
                ((symbol-function 'tts-speak)
                 (lambda (&rest arguments) (push arguments events))))
        (erc-insert-line "<Alex> hello" (current-buffer)))
      (should-not events))))

(ert-deftest emacsvox-erc-server-parser-runs-once-quietly ()
  "The current ERC parser is called once with message speech silenced."
  (let ((calls 0))
    (should
     (eq
      'result
      (emacsvox--advice-erc-parse-server-response-around
       (lambda (&rest arguments)
         (setq calls (1+ calls))
         (should (equal arguments '(process "PING")))
         (should-not emacsvox-speak-messages)
         'result)
       'process "PING")))
    (should (= calls 1))))

(ert-deftest emacsvox-erc-monitors-only-the-accepted-line ()
  "Exercise ERC filtering, replacement and masking before speech and replay."
  (let* ((tts-speaker-process (make-pipe-process :name "erc-test" :noquery t))
         (tts-notify-process tts-speaker-process) (tts-program "log-null") (tts-quiet nil)
         (emacsvox-use-icons nil) (emacsvox-speak-messages nil)
         (emacsvox-aural-presentation-history-limit 10)
         (erc-mode-hook nil) (erc-modules nil) (erc-insert-done-hook nil)
         (erc-insert-pre-hook nil) (erc-insert-modify-hook nil))
    (unwind-protect
        (dolist (kind '(reject replace secret hidden normal))
          (with-temp-buffer
            (erc-mode)
            (erc--initialize-markers (point) nil)
            (setq-local emacsvox-erc-room-monitor t
                        emacsvox-erc-speak-all-participants t
                        emacsvox-erc-monitor-my-messages t)
            (pcase kind
              ('reject (setq-local erc-insert-pre-hook
                                   (list (lambda (_) (setq erc-insert-this nil)))))
              ((or 'replace 'secret 'hidden)
               (setq-local erc-insert-modify-hook
                           (list
                            (lambda ()
                              (goto-char (point-min))
                              (search-forward "Internal")
                              (pcase kind
                                ('replace (replace-match "Public"))
                                ('secret (put-text-property (match-beginning 0) (match-end 0)
                                                            'secret t))
                                ('hidden (overlay-put
                                          (make-overlay (match-beginning 0) (match-end 0))
                                          'invisible t))))))))
            (let ((emacsvox-aural-presentation-history nil)
                  (emacsvox-aural-diagnostic-log-file (make-temp-file "erc-log"))
                  packets cues messages)
              (unwind-protect
                  (ert-info ((symbol-name kind))
                    (cl-letf (((symbol-function 'tts-voice-reset-code) (lambda () ""))
                              ((symbol-function 'tts--protocol-queue-text)
                               (lambda (text &rest _) (push text packets)))
                              ((symbol-function 'emacsvox-icon) (lambda (icon) (push icon cues)))
                              ((symbol-function 'message)
                               (lambda (control &rest args)
                                 (when control (push (apply #'format control args) messages)))))
                      (erc-insert-line "<Sender> Internal text" (current-buffer))
                      (emacsvox-aural-flush-pending-deliveries tts-speaker-process))
                    (if (eq kind 'reject)
                        (progn
                          (should-not (string-search "Internal" (buffer-string)))
                          (should-not (or packets cues messages emacsvox-aural-presentation-history)))
                      (should packets)
                      (should (equal cues '(progress)))
                      (should (string-search "Sender" (car messages)))
                      (should (string-search "Sender" (format "%S" packets)))
                      (should emacsvox-aural-presentation-history))
                    (when (eq kind 'replace)
                      (should (string-search "Public" (format "%S" packets))))
                    (if (memq kind '(normal secret))
                        (should (string-search "Internal" (format "%S" packets)))
                      (should-not (string-search "Internal" (format "%S" packets))))
                    (unless (eq kind 'normal)
                      (should-not (string-search
                                   "Internal"
                                   (format "%S" (list messages emacsvox-aural-presentation-history))))
                      (with-temp-buffer
                        (insert-file-contents emacsvox-aural-diagnostic-log-file)
                        (should-not (string-search "Internal" (buffer-string))))))
                (delete-file emacsvox-aural-diagnostic-log-file)))))
      (delete-process tts-speaker-process))))

(ert-deftest emacsvox-erc-speaks-only-the-enabled-participants-and-mentions ()
  "Monitor selected speakers and literal nicknames independently in one room."
  (let ((erc-mode-hook nil) (erc-modules nil)
        (erc-insert-pre-hook nil) (erc-insert-modify-hook nil)
        (erc-insert-post-hook nil) (erc-insert-done-hook nil))
    (with-temp-buffer
      (erc-mode)
      (erc--initialize-markers (point) nil)
      (setq-local emacsvox-erc-room-monitor t
                  emacsvox-erc-people-to-monitor '("<Alex>"))
      (dolist (sample '(("" t nil "<Blair> unrelated" nil)
                        ("Test" t nil "<Blair> Testimony" nil)
                        ("Test" t nil "<Test> other people" nil)
                        ("Test" t nil "<Blair> @test, hello" t)
                        ("Guest[" t nil "<Blair> Guest[: hello" t)
                        ("Guest[" t nil "<Blair> other people" nil)
                        ("" nil nil "<Alex> hello" t)
                        ("" nil nil "<@Alex> hello" t)
                        ("" nil nil "* Alex smiles" t)
                        ("Blair" t nil "* Blair smiles" nil)
                        ("Blair" t nil "* Chris waves to Blair" t)
                        ("Test" nil nil "<Blair> Test: hello" nil)
                        ("Test" nil t "<Blair> unrelated" t)
                        ("Test" t t "<Alex> Test: hello" t)))
        (pcase-let ((`(,nick ,mine ,all ,line ,wanted) sample))
          (setq-local emacsvox-erc-my-nick nick
                      emacsvox-erc-monitor-my-messages mine
                      emacsvox-erc-speak-all-participants all)
          (let (spoken cues)
            (ert-info ((format "%S" sample))
              (cl-letf (((symbol-function 'emacsvox-icon) (lambda (icon) (push icon cues)))
                        ((symbol-function 'message) #'ignore)
                        ((symbol-function 'tts-speak) (lambda (text) (push text spoken))))
                (erc-insert-line line (current-buffer)))
              (should (equal spoken (when wanted (list line))))
              (should (equal cues (when wanted '(progress)))))))))))

(ert-deftest emacsvox-erc-notice-setting-controls-monitoring-and-preserves-manual-reading ()
  "Use actual ERC insertions, including errors and unhighlighted notices."
  (let* ((tts-speaker-process (make-pipe-process :name "erc-notice" :noquery t))
         (tts-notify-process tts-speaker-process) (tts-program "log-null") (tts-quiet nil)
         (emacsvox-use-icons nil) (emacsvox-speak-messages t)
         (erc-mode-hook nil) (erc-modules nil) (erc-minibuffer-notice t)
         (erc-insert-pre-hook nil) (erc-insert-post-hook nil)
         (erc-insert-done-hook nil) (erc-insert-modify-hook nil)
         (emacsvox-aural-presentation-history-limit 20))
    (unwind-protect
        (dolist (style '(all prefix nil))
          (dolist (ignore '(t nil))
            (dolist (kind '(notice direct decorated (t notice error) (notice error) error chat))
              (ert-info ((format "Highlight %s, ignore %s, kind %s" style ignore kind))
                (with-temp-buffer
                  (erc-mode)
                  (erc--initialize-markers (point) nil)
                  (setq-local erc-notice-highlight-type style
                              erc-notice-prefix "Status "
                              emacsvox-erc-room-monitor t
                              emacsvox-erc-speak-all-participants t
                              emacsvox-erc-ignore-notices ignore)
                  (let ((silent (and ignore (memq kind '(notice direct))))
                        (emacsvox-aural-presentation-history nil)
                        (msg (copy-sequence "SampleUpdate")) (emacsvox-last-message nil) packets cues)
                    (cl-letf (((symbol-function 'tts-voice-reset-code) (lambda () ""))
                              ((symbol-function 'emacsvox-icon)
                               (lambda (cue) (when (eq cue 'progress) (push cue cues))))
                              ((symbol-function 'tts--protocol-queue-text)
                               (lambda (text) (push text packets))))
                      (pcase kind
                        ('direct (erc-insert-line (erc-make-notice msg) (current-buffer)))
                        ('decorated (erc-insert-line (erc-highlight-error (erc-make-notice msg))
                                                     (current-buffer)))
                        ('chat (erc-display-message nil nil (current-buffer)
                                                    (concat "<Alex> " msg)))
                        (_ (erc-display-message nil kind (current-buffer) msg)))
                      (emacsvox-aural-flush-pending-deliveries tts-speaker-process)
                      (if silent
                          (progn (should-not packets) (should-not cues)
                                 (should-not emacsvox-aural-presentation-history))
                        (should (= 2 (length (split-string
                                              (apply #'concat (reverse packets)) msg))))
                        (should (equal cues '(progress))))
                      (goto-char (point-min))
                      (search-forward msg)
                      (setq packets nil)
                      (emacsvox-speak-line)
                      (emacsvox-aural-flush-pending-deliveries tts-speaker-process)
                      (should (string-search msg (apply #'concat (reverse packets)))))))))))
      (delete-process tts-speaker-process))))

(ert-deftest emacsvox-erc-identifies-the-speaker-separately-from-a-mention ()
  "Use ERC's nickname even with timestamps, status prefixes and display names."
  (let ((erc-mode-hook nil) (erc-modules nil))
    (with-temp-buffer
      (erc-mode)
      (dolist (name '("Alex" "<ALEX>" "<@Alex>"))
        (dolist (line (list "<Alex>" "<+Alex> says <Blair>" "* Alex smiles"
                            (concat "[12:00] <@" (erc--speakerize-nick "Alex" "A Lee")
                                    "> has 3 < 5")
                            (concat "* " (erc--speakerize-nick "Alex") " smiles")))
          (setq-local emacsvox-erc-people-to-monitor (list name)
                      emacsvox-erc-my-nick "Alex"
                      emacsvox-erc-monitor-my-messages t)
          (should (equal (emacsvox-erc-compute-message line (current-buffer)) line))
          (setq-local emacsvox-erc-people-to-monitor nil)
          (should-not (emacsvox-erc-compute-message line (current-buffer)))))
      (should (emacsvox-erc-compute-message "* Alex mentions Alex" (current-buffer)))
      (should (emacsvox-erc-compute-message "* Blair waves to Alex" (current-buffer)))
      (should-not (emacsvox-erc-compute-message "* Blair waves to Alexia" (current-buffer))))))

(ert-deftest emacsvox-erc-monitor-changes-and-repeats ()
  "Offer the original sender and confirm only real changes with a sound."
  (let ((erc-mode-hook nil) (erc-modules nil) (emacsvox-speak-messages nil))
    (with-temp-buffer
      (erc-mode)
      (let ((inhibit-read-only t))
        (insert "<Alex> one <Tag> and three < five"))
      (cl-letf (((symbol-function 'read-from-minibuffer)
                 (lambda (_ initial &rest _) initial)))
        (should (equal (emacsvox-erc-read-person "Add") "<Alex>")))
      (dolist (test '(("C-c C-a" "Alex" "Monitoring Alex" "select-object" 1)
                      ("C-c C-a" "<@ALEX>" "Already monitored" nil 1)
                      ("C-c C-d" "<+Alex>" "Stopped monitoring Alex" "delete-object" 0)
                      ("C-c C-d" "Alex" "Not monitored" nil 0)))
        (pcase-let ((`(,key ,name ,words ,icon ,count) test))
          (cl-letf (((symbol-function 'emacsvox-erc-read-person)
                     (lambda (_) name)))
            (let ((text (car (emacsvox-test--command-output (key-binding (kbd key))))))
              (should (= count (length emacsvox-erc-people-to-monitor)))
              (should (= 1 (1- (length (split-string text words)))))
              (if icon (should (string-search icon text))
                (should-not (string-match-p "select-object\\|delete-object" text))))))))))

(ert-deftest emacsvox-erc-monitor-keeps-visible-names-out-of-records ()
  "A read-only line can supply an editable name with its speech marks."
  (skip-unless (display-graphic-p))
  (let ((erc-mode-hook nil) (erc-modules nil) (minibuffer-history nil)
        (emacsvox-speak-messages t) (unread-command-events nil))
    (save-window-excursion
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (erc-mode)
        (erc--initialize-markers (point) nil)
        (let ((inhibit-read-only t))
          (insert "<@" (propertize (erc--speakerize-nick "Plum") 'read-only t 'secret t)
                  "> message <Tag>"))
        (let ((out (minibuffer-with-setup-hook
                       (lambda () (setq unread-command-events (append (kbd "RET") '(7))))
                     (emacsvox-test--command-output #'emacsvox-erc-add-name-to-monitor))))
          (should (equal emacsvox-erc-people-to-monitor '("<Plum>")))
          (should (string-search "Monitoring Plum" (car out)))
          (emacsvox-test--check-live-only out "Plum"))))))

(provide 'emacsvox-erc-tests)
;;; emacsvox-erc-tests.el ends here

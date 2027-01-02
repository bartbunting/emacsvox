;;; emacsvox-sage-tests.el --- Sage advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'package)
(require 'emacsvox-preamble)
(package-initialize)
(mapc #'require '(sage-shell-mode sage-shell-blocks))

(defvar emacsvox-test--sage-load-icons nil
  "Auditory icons attempted while loading the Sage integration.")

(let (load-icons)
  (cl-letf
      (((symbol-function 'emacsvox-icon)
        (lambda (icon)
          (push icon load-icons))))
    (load
     (expand-file-name
      "../lisp/integrations/emacsvox-sage.el"
      (file-name-directory (or load-file-name buffer-file-name)))
     nil nil))
  (setq
   emacsvox-test--sage-load-icons
   (nreverse load-icons)))

(ert-deftest emacsvox-sage-load-is-audio-hermetic ()
  "Loading the Sage integration does not produce user feedback."
  (should-not emacsvox-test--sage-load-icons))

(ert-deftest emacsvox-sage-advice-is-current-and-direct ()
  "Current Sage targets use native advice directly."
  (dolist (entry emacsvox-sage--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp target))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-sage-delete-reports-the-actual-input-edit ()
  "Check deletion, a zero count and a backward deletion at the end of input."
  (require 'emacsvox-test-speech)
  (pcase-dolist (`(,count ,position ,expected ,speech)
                 '((0 2 "Blue" nil) (2 2 "Be" "lu") (-1 5 "Blu" "e")
                   (-1 3 "Bue" "l") (1 3 "Ble" "u")))
    (with-temp-buffer
      (insert "Blue")
      (goto-char position)
      (when (equal speech "u") (overlay-put (make-overlay 3 4) 'secret ?*))
      (let ((facts (emacsvox-test--check-deletion
                    'sage 'sage-shell:delchar-or-maybe-eof count expected speech)))
        (when speech
          (should (eq 'command-input (plist-get facts :role)))
          (should (eq 'repl (plist-get facts :command-interaction-kind))))))))

(ert-deftest emacsvox-sage-eof-follows-the-send ()
  "Confirm EOF only when Sage sends it.  Leave unsubmitted input alone."
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (dolist (case '(sent direct quiet direct-quiet failed direct-failed unsent busy))
      (ert-info ((symbol-name case))
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (comint-mode)
          (insert "sage: ")
          (let* ((process (make-pipe-process :name "sage-test" :noquery t
                                             :buffer (current-buffer)))
                 (comint-redirect-completed (not (eq case 'busy)))
                 (comint-input-sender #'ignore) (comint-input-filter #'ignore)
                 (sage-shell:process-buffer (current-buffer))
                 (emacsvox-speak-messages (not (memq case '(quiet direct-quiet))))
                 (inhibit-message nil)
                 (emacsvox-last-message nil)
                 (failed (memq case '(failed direct-failed)))
                 (command (if (memq case '(direct direct-quiet direct-failed))
                              'sage-shell:send-eof
                            'sage-shell:delchar-or-maybe-eof))
                 sent)
            (unwind-protect
                (progn
                  (set-marker (process-mark process) (point))
                  (when (eq case 'unsent) (insert "Draft"))
                  (cl-letf (((symbol-function 'process-send-eof)
                             (lambda ()
                               (when failed (error "Closed pipe"))
                               (setq sent t))))
                    (if (or failed (memq case '(busy unsent)))
                        (let ((out
                               (emacsvox-test--command-output
                                (lambda ()
                                  (interactive)
                                  (should-error (call-interactively command)
                                                :type (if failed
                                                          'error 'end-of-buffer))))))
                          (should-not (cadr out))
                          (should-not sent))
                      (let* ((out (emacsvox-test--command-output command))
                             (wire (car out)) (presented (cadr out)))
                        (should sent)
                        (should-not (string-match-p "^t " wire))
                        (if (memq case '(quiet direct-quiet)) (should-not presented)
                          (should (string-search "Sent EOF" wire))
                          (should (= 1 (length presented)))
                          (let ((facts (emacsvox-aural-concrete-plan-facts (car presented))))
                            (should (eq 'send-eof (plist-get facts :command-operation)))
                            (should (equal '(command-process-signalled)
                                           (plist-get facts :events)))))))))
              (delete-process process))))))))

(ert-deftest emacsvox-sage-copy-reports-the-process-output ()
  "Check a real Sage copy from a synthetic process with and without a prefix."
  (require 'emacsvox-test-speech)
  (with-temp-buffer
    (comint-mode)
    (insert "sage: print()\n")
    (setq-local comint-last-input-end (copy-marker (point)))
    (insert "First Reed Last\nsage: ")
    (let* ((process (make-pipe-process :name "sage-test" :buffer (current-buffer)
                                       :noquery t))
           (sage-shell:process-buffer (current-buffer))
           (sage-shell:use-prompt-toolkit nil)
           (command 'sage-shell:copy-previous-output-to-kill-ring)
           (expected "First Reed Last"))
      (unwind-protect
          (progn
            (set-marker (process-mark process) (point))
            (let ((wire (car (emacsvox-test--check-copy 'sage command expected 2))))
              (should (string-search "q {First Reed Last " wire)))
            (emacsvox-test--check-copy 'sage command nil)
            (goto-char (point-min))
            (search-forward "Reed")
            (overlay-put (make-overlay (- (point) 4) (point)) 'secret ?*)
            ;; An editor buffer can ask to copy output from a separate shell.
            (with-temp-buffer
              (let ((out (emacsvox-test--check-copy 'sage command expected)))
                (should (string-search "First" (car out)))
                (should (string-search "Last" (car out)))
                (emacsvox-test--check-live-only out "Reed")))
            (let ((sage-shell:process-buffer nil) (kill-ring (list "Older"))
                  (interprogram-paste-function (lambda () (ert-fail "Clipboard read"))))
              (should-not (cadr (emacsvox-test--command-output command)))
              (should (equal kill-ring '("Older")))))
        (delete-process process)))))

(defun emacsvox-test--with-sage (action)
  "Call ACTION with a Sage shell and its pipe, without starting Sage."
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      ;; Sage enables read-only prompts globally.  Keep this shell isolated.
      (let ((sage-shell:input-history-cache-file nil)
            (comint-prompt-read-only t))
        (sage-shell-mode))
      (insert "sage: old\n")
      (setq-local comint-prompt-read-only t
                  sage-shell:use-prompt-toolkit nil
                  sage-shell:output-filter-finished-hook nil
                  sage-shell:output-finished-p t
                  comint-input-sender #'ignore
                  comint-last-input-end (copy-marker (point)))
      (insert "Previous result\nsage: ")
      (let ((proc (make-pipe-process :name "sage-test" :noquery t
                                     :buffer (current-buffer))))
        (unwind-protect
            (progn
              (set-marker (process-mark proc) (point))
              (funcall action (current-buffer) proc))
          (delete-process proc))))))

(ert-deftest emacsvox-sage-blocks-and-shell-visit ()
  "Read block moves and the actual prompt once, including a negative count."
  (emacsvox-test--with-sage
   (lambda (shell _proc)
     (with-temp-buffer
       (switch-to-buffer (current-buffer))
       (setq-local sage-shell:process-buffer shell)
       (insert "### First\n123\n### Second\n456\n")
       (goto-char (point-min))
       (should-not (cadr (emacsvox-test--command-output 'sage-shell-blocks:backward)))
       (let ((out (emacsvox-test--command-output 'sage-shell-blocks:backward -1)))
         (should (looking-at "### Second"))
         (should (string-search "Second" (car out)))
         (should (= 1 (length (cadr out)))))
       (let ((out (emacsvox-test--command-output 'sage-shell-edit:pop-to-process-buffer)))
         (should (eq shell (window-buffer)))
         (should (string-search "sage:" (car out)))
         (should-not (string-search "task-done" (car out))))))))

(ert-deftest emacsvox-sage-output-list-and-deletion ()
  "Follow result selection and do not confirm empty deletions."
  (emacsvox-test--with-sage
   (lambda (_shell _proc)
     (let ((out (emacsvox-test--command-output 'sage-shell:delete-output)))
       (should (string-search "delete-object" (car out)))
       (should (= 1 (length (cadr out))))
       (let ((facts (emacsvox-aural-concrete-plan-facts (caadr out))))
         (should (eq 'delete-output (plist-get facts :command-operation)))
         (should (eq 'deletion (plist-get facts :edit-operation))))
       (should (string-search "sage:" (car out)))
       (should-not (string-search "Previous" (buffer-string))))
     (should-not (cadr (emacsvox-test--command-output 'sage-shell:delete-output)))
     (let ((sage-shell:list-outputs-buffer (generate-new-buffer " *sage outputs*")))
       (unwind-protect
           (progn
             (setq-local sage-shell:-inputs-outputs-cached
                         '("In [1]: First\nOut[1]: 1\n" "\nIn [2]: Second\nOut[2]: 2\n"))
             (let ((out (emacsvox-test--command-output 'sage-shell:list-outputs)))
               (should (eq (window-buffer) sage-shell:list-outputs-buffer))
               (should (string-search "First" (car out))))
             (with-current-buffer (window-buffer)
               (save-excursion
                 (search-forward "Second")
                 (overlay-put (make-overlay (- (point) 6) (point)) 'secret t))
               (let ((out (emacsvox-test--command-output 'sage-shell:output-forward 5)))
                 (should (looking-at "In .2.: Second"))
                 (should (= 1 (length (cadr out))))
                 (emacsvox-test--check-live-only out "Second"))
               (should-not (cadr (emacsvox-test--command-output 'sage-shell:output-forward)))
               (should (string-search
                        "First" (car (emacsvox-test--command-output 'sage-shell:output-backward))))))
         (kill-buffer sage-shell:list-outputs-buffer))))))

(defun emacsvox-test--sage-reply (process text)
  "Pass TEXT to Sage's filter for PROCESS and capture its feedback."
  (emacsvox-test--command-output
   (lambda () (interactive) (sage-shell:output-filter process text))))

(ert-deftest emacsvox-sage-read-completed-replies ()
  "Read a split result once, with its source marks and without its prompt."
  (dolist (command '(sage-shell:send-input sage-shell-edit:send-line*))
    (emacsvox-test--with-sage
     (lambda (shell process)
       (with-temp-buffer
         (if (eq command 'sage-shell:send-input) (switch-to-buffer shell)
           (switch-to-buffer (current-buffer))
           (sage-shell:sage-mode)
           (setq-local sage-shell:process-buffer shell))
         (insert "123")
         (let ((emacsvox-word-echo t) (last-command-event ?\n))
           (cl-letf (((symbol-function 'accept-process-output)
                      (lambda (&rest _) (ert-fail "Blocked while reading Sage"))))
             (should-not (cadr (emacsvox-test--command-output command)))))
         (should-not (cadr (emacsvox-test--sage-reply process "Start Pears Muted")))
         (with-current-buffer shell
           (setq-local voice-lock-mode t)
           (save-excursion
             (goto-char (point-max))
             (search-backward "Pears")
             (overlay-put (make-overlay (point) (+ 5 (point))) 'secret t)
             (search-forward "Muted")
             (overlay-put (make-overlay (- (point) 5) (point)) 'personality 'inaudible)))
         (let* ((out (emacsvox-test--sage-reply process " End\r\nsage: "))
                (wire (car out)))
           (should (string-search (if (eq command 'sage-shell:send-input)
                                      "close-object" "task-done") wire))
           (should (string-search "Start" wire))
           (should (string-search "End" wire))
           (should-not (string-match-p "Previous\\|Muted\\|sage:" wire))
           (should (= 1 (length (cadr out))))
           (emacsvox-test--check-live-only out "Pears"))
         (let ((out (emacsvox-test--command-output 'emacsvox-sage-speak-output)))
           (should-not (string-search "Muted" (car out)))
           (emacsvox-test--check-live-only out "Pears"))
         (should-not (cadr (emacsvox-test--sage-reply process "sage: "))))))))

(ert-deftest emacsvox-sage-ignore-stale-and-unsent-input ()
  "Stay quiet without a shell or file, after leaving, or on a later input."
  (require 'emacsvox-test-speech)
  (with-temp-buffer
    (cl-letf (((symbol-function 'accept-process-output)
               (lambda (&rest _) (ert-fail "Blocked without Sage"))))
      (should-not (cadr (emacsvox-test--command-output 'sage-shell:send-input))))
    (should-not (cadr (emacsvox-test--command-output 'sage-shell-edit:load-current-file))))
  (dolist (case '(hidden replaced draft automatic))
    (emacsvox-test--with-sage
     (lambda (shell process)
       (with-temp-buffer
         (switch-to-buffer (current-buffer))
         (setq-local sage-shell:process-buffer shell)
         (insert "123")
         (if (eq case 'automatic) (sage-shell-edit:send-line*)
           (should-not (cadr (emacsvox-test--command-output 'sage-shell-edit:send-line*))))
         (pcase case
           ('hidden (switch-to-buffer (get-buffer "*scratch*")))
           ('replaced (switch-to-buffer shell) (insert "456") (sage-shell:send-input))
           ('draft (with-current-buffer shell (goto-char (point-max)) (insert "Draft"))))
         (should-not (cadr (emacsvox-test--sage-reply process "Answer\r\nsage: "))))))))

(ert-deftest emacsvox-sage-pasted-input ()
  "Read the response to a pasted block after the final line."
  (emacsvox-test--with-sage
   (lambda (_shell proc)
     (insert "123\n456")
     (should-not (cadr (emacsvox-test--command-output 'sage-shell:send-input)))
     (dotimes (_ 3)
       (should-not (cadr (emacsvox-test--sage-reply proc ":"))))
     (let ((out (emacsvox-test--sage-reply proc "Result\r\nsage: ")))
       (should (string-search "Result" (car out)))
       (should (= 1 (length (cadr out))))))))

(ert-deftest emacsvox-sage-help-selection-and-history ()
  "Read just the selected page and preserve marked names across history."
  (emacsvox-test--with-sage
   (lambda (shell _process)
     (let* ((sage-shell-help:help-buffer-name (generate-new-buffer-name " *Sage Help*"))
            (sage-shell-help:help-contents-list nil)
            (sage-shell-help:help-contents-list-index 0)
            (emacsvox-speak-messages nil)
            (name "Pears")
            (sage-shell:help-completion-function
             (lambda () (sage-shell-help:describe-symbol name))))
       (unwind-protect
           (cl-letf (((symbol-function 'sage-shell:send-command-to-string)
                      (lambda (command &rest _)
                        (cond
                         ((string-search "print_source_line" command) "3")
                         ((equal name "Missing") "Object `Missing` not found.")
                         (t (format "Help for %s and details\n" name))))))
             (insert name)
             ;; The page is already in history when the name acquires a mark.
             (let ((out (emacsvox-test--command-output 'sage-shell:help)))
               (should (string-search "Help for Pears" (car out)))
               (should-not (string-search "Previous" (car out)))
               (should (= 1 (length (cadr out)))))
             (switch-to-buffer shell)
             (overlay-put (make-overlay (- (point) 5) (point)) 'secret t)
             (emacsvox-test--check-live-only (emacsvox-test--command-output 'sage-shell:help)
                                             "Pears")
             (switch-to-buffer shell)
             (setq name "Missing")
             (insert " Missing")
             (overlay-put (make-overlay (- (point) 7) (point)) 'secret t)
             (let* ((emacsvox-speak-messages t) (inhibit-message nil)
                    (emacsvox-last-message nil)
                    (out (emacsvox-test--command-output 'sage-shell:help)))
               (should-not (string-match-p "Previous\\|Pears" (car out)))
               (when (display-graphic-p) (emacsvox-test--check-live-only out "Missing"))
               (with-current-buffer (messages-buffer)
                 (save-excursion
                   (goto-char (point-max))
                   (search-backward "Object Missing not found.")
                   (should (emacsvox-aural--marked-at-p (+ 7 (point)))))))
             (setq name "Next")
             (let ((out (emacsvox-test--command-output 'sage-shell:help)))
               (should (string-search "Help for Next" (car out))))
             (with-current-buffer (window-buffer)
               (should (derived-mode-p 'sage-shell:help-mode))
               (search-forward "[back]")
               (backward-char)
               (emacsvox-test--check-live-only
                (emacsvox-test--command-output 'push-button) "Pears")
               (should-not (cadr (emacsvox-test--command-output
                                  'sage-shell-help:backward-history 0)))
               (should (string-search
                        "Help for Next" (car (emacsvox-test--command-output
                                              'sage-shell-help:forward-history))))))
         (when-let* ((page (get-buffer sage-shell-help:help-buffer-name)))
           (kill-buffer page)))))))

(ert-deftest emacsvox-sage-next-input ()
  "Use the same feedback in both directions, including a marked draft."
  (require 'emacsvox-comint)
  (emacsvox-test--with-sage
   (lambda (_shell process)
     (let ((comint-input-ring (make-ring 3)))
       (ring-insert comint-input-ring "Older")
       (ring-insert comint-input-ring "Newer")
       (erase-buffer)
       (sage-shell:output-filter process "sage: ")
       (insert "Draft")
       (overlay-put (make-overlay (- (point) 5) (point)) 'secret t)
       (let ((next (key-binding (kbd "M-n"))) (previous (key-binding (kbd "M-p"))))
         (should (eq next 'sage-shell:next-input))
         (should-not (cadr (emacsvox-test--command-output next)))
         (should (string-search "Older" (car (emacsvox-test--command-output previous 2))))
         (let ((out (emacsvox-test--command-output next)))
           (should (= 1 (length (cadr out))))
           (should (string-search "Newer" (car out)))
           (should (string-search "/item." (car out))))
         (let ((out (emacsvox-test--command-output next)))
           (should (string-search "Input restored" (car out)))
           (emacsvox-test--check-live-only out "Draft"))
         (setq-local sage-shell:input-ring-index 0)
         (should (string-search "Newer" (car (emacsvox-test--command-output next)))))))))

(ert-deftest emacsvox-sage-run-or-visit ()
  "Distinguish launching, visiting and staying in the same Sage process."
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (let ((source (current-buffer)) (sage-shell:use-prompt-toolkit nil)
          (sage-shell:input-history-cache-file nil) (comint-prompt-read-only t)
          (shell (generate-new-buffer " *sage run*")) process)
      (unwind-protect
          (cl-letf (((symbol-function 'sage-shell:read-command) (lambda () "sage"))
                    ((symbol-function 'sage-shell:shell-buffer-name)
                     (lambda (&rest _) (buffer-name shell)))
                    ((symbol-function 'sage-shell:start-sage-process)
                     (lambda (_cmd buf)
                       (setq process (make-pipe-process :name "sage-run-test" :buffer buf
                                                        :noquery t)))))
            (let ((wire (car (emacsvox-test--command-output 'sage-shell:run-new-sage))))
              (should (process-live-p process))
              (should (string-search "/progress." wire))
              (should-not (string-search "/task-done." wire)))
            (should-not (cadr (emacsvox-test--command-output 'sage-shell:run-sage)))
            (switch-to-buffer source)
            (let ((wire (car (emacsvox-test--command-output 'sage-shell:run-sage))))
              (should (string-search "/open-object." wire))
              (should-not (string-search "/progress." wire))))
        (when process (delete-process process))
        (kill-buffer shell)))))

(ert-deftest emacsvox-sage-tex-load-waits-for-sage ()
  "Keep the load result ahead of the cue on a shared speaker."
  (emacsvox-test--with-sage
   (lambda (shell process)
     (setq-local emacsvox-speak-messages t)
     (with-temp-buffer
       (switch-to-buffer (current-buffer))
       (setq-local sage-shell:process-buffer shell)
       (let* ((buffer-file-name (expand-file-name "example.tex"))
              (inhibit-message nil) (emacsvox-speak-messages t)
              (sent (emacsvox-test--command-output 'sage-shell-sagetex:load-current-file)))
         (should-not (string-search "/task-done." (car sent)))
         (let ((wire (car (emacsvox-test--sage-reply process "sage: "))))
           (should (string-search "/task-done." wire))
           (when (display-graphic-p)
             (let ((result (string-search "Done" wire)))
               (should result)
               (should-not (string-match "^s$" wire result))))))))))

(ert-deftest emacsvox-sage-tex-requests-wait-for-start ()
  "Follow the deferred launch, ignoring an invalid file and unrelated jobs."
  (emacsvox-test--with-sage
   (lambda (shell _process)
     (with-temp-buffer
       (switch-to-buffer (current-buffer))
       (setq-local sage-shell:process-buffer shell)
       (let ((emacsvox-speak-messages nil) (deferred:queue nil) jobs buffers)
         (dolist (command '(sage-shell-sagetex:compile-current-file
                            sage-shell-sagetex:load-current-file
                            sage-shell-sagetex:run-latex-and-load-current-file))
           (should-not (cadr (emacsvox-test--command-output command))))
         (let ((buffer-file-name (expand-file-name "example.tex"))
               (sage-shell-sagetex:pre-latex-command "tex")
               (emacsvox-speak-messages t) (inhibit-message nil))
           (unwind-protect
               (cl-letf (((symbol-function 'deferred:schedule-worker) #'ignore)
                         ((symbol-function 'start-process)
                          (lambda (name buf &rest _)
                            (let ((process (make-pipe-process :name name :buffer buf :noquery t)))
                              (push (process-buffer process) buffers)
                              (push process jobs)
                              process))))
                 (should-not (cadr (emacsvox-test--command-output 'sage-shell-sagetex:compile-current-file)))
                 (should-not jobs)
                 ;; A separate request can have exactly the same command text.
                 (deferred:process (sage-shell:TeX-shell) (sage-shell:TeX-shell-command-option)
                                   (sage-shell-sagetex:pre-command buffer-file-name))
                 (let ((out (emacsvox-test--command-output
                             (lambda () (interactive) (deferred:flush-queue!)))))
                   (should (= 2 (length jobs)))
                   (should (= 1 (length (cadr out))))
                   (should (string-search "Launched compilation" (car out)))
                   (should (string-search "/progress." (car out)))
                   (should-not (string-search "/task-done." (car out)))))
             (dolist (proc jobs)
               (set-process-sentinel proc #'ignore)
               (delete-process proc))
             (mapc #'kill-buffer buffers))))))))

(provide 'emacsvox-sage-tests)
;;; emacsvox-sage-tests.el ends here

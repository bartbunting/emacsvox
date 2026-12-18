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
                   (-1 3 "Bue" "l") (1 3 "Ble" "dot")))
    (with-temp-buffer
      (insert "Blue")
      (goto-char position)
      (when (equal speech "dot") (overlay-put (make-overlay 3 4) 'secret ?*))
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
                (dolist (text (cons (car out) (cddr out)))
                  (should-not (string-search "Reed" text)))))
            (let ((sage-shell:process-buffer nil) (kill-ring (list "Older"))
                  (interprogram-paste-function (lambda () (ert-fail "Clipboard read"))))
              (should-not (cadr (emacsvox-test--command-output command)))
              (should (equal kill-ring '("Older")))))
        (delete-process process)))))

(provide 'emacsvox-sage-tests)
;;; emacsvox-sage-tests.el ends here

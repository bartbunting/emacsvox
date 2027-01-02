;;; emacsvox-gptel-tests.el --- GPTel advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'cl-lib)
(require 'ert)
(require 'package)
(package-initialize)
(require 'gptel)
(require 'gptel-transient)
(load (expand-file-name "../lisp/integrations/emacsvox-gptel.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-gptel-advice-is-current-and-direct ()
  "Current GPTel targets use native advice directly."
  (dolist (entry emacsvox-gptel--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp target))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-gptel-feedback-is-target-aware ()
  "Only the matching interactive GPTel command produces feedback."
  (let ((ems--interactive-fn-name 'gptel-menu)
        (gptel-model "test-model")
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'tts-speak)
               (lambda (text) (push (list 'speak text) events))))
      (emacsvox-gptel--send #'ignore)
      (emacsvox--advice-gptel-menu-after))
    (should
     (equal (nreverse events)
            '((icon open-object)
              (speak "gptel menu, model test-model"))))))

(ert-deftest emacsvox-gptel-speech-keeps-response-marks ()
  "Read visible answers and keep marked words out of the notification log."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let ((voice-lock-mode t)
            (emacsvox-notifications-buffer (generate-new-buffer " *gptel notifications*"))
            (emacsvox-gptel--responses (make-hash-table :test #'eq))
            (emacsvox-last-message nil)
            (feature-check (symbol-function 'featurep))
            piper spoken)
        (cl-letf (((symbol-function 'featurep)
                   (lambda (feature &optional subfeature)
                     (if (eq feature 'pip) piper
                       (funcall feature-check feature subfeature))))
                  ((symbol-function 'pip-speak) (lambda (text) (setq spoken text))))
          (unwind-protect
              (progn
                (insert "Question\n")
                (let ((beg (point)))
                  (insert "Apple Pears Mute Fold Apricots Cherry")
                  (overlay-put (make-overlay (+ beg 6) (+ beg 11)) 'secret t)
                  (put-text-property (+ beg 12) (+ beg 16) 'personality 'inaudible)
                  (overlay-put (make-overlay (+ beg 17) (+ beg 21)) 'invisible t)
                  (put-text-property (+ beg 22) (+ beg 30)
                                     'emacsvox-aural--password-source 'concealed)
                  (dolist (command (list (lambda () (interactive)
                                           (emacsvox-gptel-post-response beg (point-max)))
                                         #'emacsvox-gptel-speak-response))
                    (let* ((out (emacsvox-test--command-output command))
                           (wire (car out)))
                      (should (and (string-search "Apple" wire) (string-search "Cherry" wire)))
                      (should-not (string-match-p "Question\\|Mute\\|Fold\\|Apricots" wire))
                      (emacsvox-test--check-live-only out "Pears")
                      (should-not (string-search "Pears" (prin1-to-string emacsvox-last-message)))))
                  (with-current-buffer emacsvox-notifications-buffer
                    (should (string-search "Cherry" (buffer-string)))
                    (should-not (string-match-p "Pears\\|Apricots\\|Fold" (buffer-string))))
                  (setq piper t)
                  (emacsvox-test--command-output
                   (lambda () (interactive) (emacsvox-gptel-post-response beg (point-max))))
                  (should (string-search "Pears" spoken))
                  (should-not (string-match-p "Mute\\|Fold\\|Apricots" spoken))))
            (kill-buffer emacsvox-notifications-buffer)))))))

(ert-deftest emacsvox-gptel-rereads-only-the-remaining-response ()
  "Keep drafts outside either edge, honour narrowing and handle deletion."
  (let ((emacsvox-gptel--responses (make-hash-table :test #'eq))
        (emacsvox-speak-messages nil))
    (cl-labels ((read-answer ()
                  (let ((before (point)) (buffer (current-buffer))
                        (wire (car (emacsvox-test--command-output
                                    #'emacsvox-gptel-speak-response))))
                    (should (eq buffer (current-buffer)))
                    (should (= before (point)))
                    wire)))
      (with-temp-buffer
        (insert "Prompt\n")
        (let ((start (point)))
          (insert "Apple Pears")
          (cl-letf (((symbol-function 'emacsvox-pip) #'ignore))
            (emacsvox-test--command-output
             (lambda () (interactive) (emacsvox-gptel-post-response start (point-max))))
            ;; An empty callback after a failed request is not another answer.
            (let ((out (emacsvox-test--command-output
                        (lambda ()
                          (interactive)
                          (emacsvox-gptel-post-response (point) (point))
                          (emacsvox-gptel-post-response (make-marker) nil)))))
              (should-not (cadr out))))
          (insert " Draft")
          (goto-char start)
          (insert "New question ")
          (let ((beg (point)))
            (goto-char (point-min))
            (insert "Intro ")
            (cl-incf beg 6)
            (let ((wire (with-temp-buffer (read-answer))))
              (should (string-search "Apple Pears" wire))
              (should-not (string-match-p "Prompt\\|Draft\\|question" wire)))
            (save-restriction
              (narrow-to-region (+ beg 6) (point-max))
              (let ((wire (read-answer)))
                (should (string-search "Pears" wire))
                (should-not (string-match-p "Apple\\|Draft" wire))))
            (save-restriction
              (narrow-to-region (point-min) beg)
              (should-not (string-match-p "Apple\\|Prompt\\|question" (read-answer))))
            (delete-region beg (+ beg 11))
            (goto-char beg)
            (insert "Unrelated")
            (should-not (string-match-p "Draft\\|Unrelated\\|question" (read-answer))))))
      (should-not (string-match-p "Apple\\|Pears\\|Draft" (read-answer))))))

(ert-deftest emacsvox-gptel-cancel-and-error-preserve-the-last-answer ()
  "A partial answer can reach the same hook as a completed response."
  (require 'gptel-openai)
  (dolist (case '(missing abort error))
    (save-window-excursion
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (insert "Apple\nPartial")
        (let* ((gptel--known-backends nil)
               (gptel-backend (gptel-make-openai "Example" :host "example.invalid"))
               (emacsvox-speak-messages t) (inhibit-message nil)
               (emacsvox-gptel--responses (make-hash-table :test #'eq))
               (info (list :buffer (current-buffer) :position (copy-marker 7)
                           :tracking-marker (point-marker) :status "503" :error "Unavailable"))
               (fsm (gptel-make-fsm :info info :handlers gptel-send--handlers))
               cancelled ran spoke
               (gptel--request-alist
                (unless (eq case 'missing)
                  (list (cons 'test (cons fsm (lambda () (setq cancelled t)))))))
               (gptel-post-response-functions
                (list #'emacsvox-gptel-post-response
                      (lambda (&rest _) (setq ran t)))))
          (puthash 'desktop (cons (copy-marker 1 t) (copy-marker 6)) emacsvox-gptel--responses)
          (cl-letf (((symbol-function 'emacsvox-pip) (lambda (text) (setq spoke text))))
            (let* ((out (emacsvox-test--command-output
                         (if (eq case 'error)
                             (lambda () (interactive) (gptel--handle-error fsm))
                           #'gptel-abort)))
                   (wire (car out)))
              (should (eq cancelled (eq case 'abort)))
              (should (eq ran (not (eq case 'missing))))
              (should-not spoke)
              (should-not (string-match-p "task-done\\|Stopped gptel" wire))
              (if cancelled
                  (should (string-search "Aborted LLM request" wire))
                (should-not (string-search "Aborted" wire)))
              (let ((review (car (emacsvox-test--command-output
                                  #'emacsvox-gptel-speak-response))))
                (should (string-search "Apple" review))
                (should-not (string-search "Partial" review))))))))))

(ert-deftest emacsvox-gptel-send-waits-for-the-first-dispatch ()
  "Distinguish menu entry and delayed preparation from an actual send."
  (require 'gptel-openai)
  (dolist (case '(menu send suffix delayed lisp))
    (with-temp-buffer
      (insert "Fruit")
      (let* ((gptel--known-backends nil)
             (gptel-backend (gptel-make-openai
                             "Garden" :host "example.invalid" :key "test" :models '(orchard)))
             (gptel-model 'orchard)
             (gptel-use-curl nil) (gptel-system-prompt nil)
             (gptel-post-request-hook nil) (gptel-context nil)
             (emacsvox-speak-messages t) (inhibit-message nil)
             resume requests
             (gptel-prompt-transform-functions
              (when (eq case 'delayed)
                (list (lambda (next _fsm) (setq resume next))))))
        (cl-letf (((symbol-function 'gptel--url-get-response)
                   (lambda (fsm) (push fsm requests)))
                  ((symbol-function 'gptel-curl-get-response)
                   (lambda (fsm) (push fsm requests)))
                  ((symbol-function 'transient-setup) #'ignore)
                  ((symbol-function 'transient-args) #'ignore))
          (let ((wire (car (emacsvox-test--command-output
                            (pcase case
                              ('suffix #'gptel--suffix-send)
                              ('lisp (lambda () (interactive) (gptel-send)))
                              (_ #'gptel-send))
                            (when (eq case 'menu) '(4))))))
            (when (eq case 'menu)
              (should (string-search "gptel menu" wire))
              (should-not requests))
            (when (eq case 'delayed)
              (should-not requests)
              (should-not (string-match-p "Sending prompt\\|Querying" wire))
              (setq wire (car (emacsvox-test--command-output
                               (lambda () (interactive) (funcall resume))))))
            (if (memq case '(menu lisp))
                (should-not (string-search "Sending prompt" wire))
              (should (= (length requests) 1))
              (should (= 2 (length (split-string wire "Sending prompt to Garden"))))
              (should-not (string-search "Querying" wire))
              ;; Tool calls can send a second request in the same exchange.
              (let ((again (emacsvox-test--command-output
                            (lambda ()
                              (interactive)
                              (gptel--fsm-transition (car requests) 'WAIT)))))
                (should (= (length requests) 2))
                (should-not (string-search "Sending prompt" (car again)))))))))))

(ert-deftest emacsvox-gptel-replies-stay-on-the-starting-connection ()
  "Keep independent last replies and drop speech after a reconnection."
  (require 'emacsvox-frame-speech)
  (require 'gptel-openai)
  (with-temp-buffer
    (let* ((frame (selected-frame))
           (desktop (make-pipe-process :name "desktop" :noquery t))
           (attached (make-pipe-process :name "attached" :noquery t))
           (tts-speaker-process desktop) (tts-notify-process nil)
           (tts-program "log-null") (tts-quiet nil)
           (emacsvox-play-program nil) (emacsvox-use-icons t)
           (emacsvox-speak-messages nil)
           (emacsvox-aural--pending-deliveries (make-hash-table :test #'equal))
           (emacsvox-aural-presentation-history nil)
           (emacsvox-gptel--responses (make-hash-table :test #'eq))
           (gptel--known-backends nil)
           (gptel-backend (gptel-make-openai
                           "Garden" :host "example.invalid" :key "test" :models '(orchard)))
           (gptel-model 'orchard)
           (gptel-use-curl nil) (gptel-system-prompt nil)
           (gptel-prompt-transform-functions nil) (gptel-context nil)
           (gptel-post-request-hook nil)
           (gptel-post-stream-hook '(emacsvox-gptel-stream-hook))
           (gptel-post-response-functions '(emacsvox-gptel-post-response))
           packets request)
      (unwind-protect
          (cl-letf (((symbol-function 'tts-voice-reset-code) (lambda () ""))
                    ((symbol-function 'emacsvox-log-notification) #'ignore)
                    ((symbol-function 'emacsvox-pip) #'tts-notify)
                    ((symbol-function 'process-send-string)
                     (lambda (proc text) (push (cons proc text) packets)))
                    ((symbol-function 'gptel--url-get-response)
                     (lambda (fsm) (setq request fsm)))
                    ((symbol-function 'gptel-curl-get-response)
                     (lambda (fsm) (setq request fsm))))
            (cl-labels
                ((send (owner)
                   (goto-char (point-max))
                   (insert "\nFruit")
                   (if owner
                       (emacsvox-frame-speech-call owner #'call-interactively #'gptel-send)
                     (emacsvox-frame-speech-call nil #'gptel-send))
                   (setq packets nil))
                 (receive (owner word)
                   (emacsvox-frame-speech-call owner #'gptel-curl--stream-insert-response
                                               (copy-sequence word) (gptel-fsm-info request))
                   (emacsvox-frame-speech-call owner #'gptel--handle-post-insert request))
                 (destinations (word)
                   (dolist (worker (list desktop attached))
                     (emacsvox-aural-flush-pending-deliveries worker))
                   (cl-loop for (worker . text) in packets
                            when (string-search word text) collect worker)))
              (let ((origin (emacsvox-frame-speech-attach frame attached)))
                (send origin)
                (receive nil "Pears")
                (should (equal (destinations "tick-tick") (list attached)))
                (should (equal (destinations "Pears") (list attached)))
                (send nil)
                (receive origin "Apple")
                (should (equal (destinations "Apple") (list desktop)))
                (setq packets nil)
                (emacsvox-frame-speech-call origin #'emacsvox-gptel-speak-response)
                (should (equal (destinations "Pears") (list attached)))
                (send origin)
                (emacsvox-frame-speech-detach frame)
                (setq origin (emacsvox-frame-speech-attach frame attached))
                (receive nil "Cherry")
                (should (string-search "Cherry" (buffer-string)))
                (emacsvox-frame-speech-call origin #'emacsvox-gptel-speak-response)
                (emacsvox-frame-speech-call nil #'emacsvox-gptel-speak-response)
                (should-not (destinations "Cherry"))
                (should-not (destinations "Pears"))
                (should-not (destinations "tick-tick"))
                (should (equal (destinations "Apple") (list desktop))))))
        (emacsvox-frame-speech-detach frame)
        (delete-process desktop)
        (delete-process attached)))))

(provide 'emacsvox-gptel-tests)
;;; emacsvox-gptel-tests.el ends here

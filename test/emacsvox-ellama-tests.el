;;; emacsvox-ellama-tests.el --- Ellama advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'package)
(package-initialize)
(require 'ellama)
(require 'ellama-context)
(require 'llm-fake)
(require 'org)
(load (expand-file-name "../lisp/integrations/emacsvox-ellama.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-ellama-advice-is-current-and-direct ()
  "Current Ellama targets use native advice directly."
  (dolist (target emacsvox-ellama--advice-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (should (fboundp target))
      (should (advice-member-p function target))))
  (dolist (target emacsvox-ellama--removed-targets)
    (should-not (fboundp target))))

(ert-deftest emacsvox-ellama-request-feedback-is-target-aware ()
  "Wait for a real request and keep Lisp, retries and no-ops quiet."
  (let (events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push icon events)))
              ((symbol-function 'tts-speak)
               (lambda (text) (push text events))))
      (let ((ems--interactive-fn-name 'ellama-ask-line))
        (emacsvox-ellama--submitted nil)
        (should-not events)
        (emacsvox-ellama--submitted 'request)
        (emacsvox-ellama--submitted 'retry))
      (let ((ems--interactive-fn-name 'forward-char))
        (emacsvox-ellama--submitted 'request)))
    (should (equal (nreverse events) '(select-object "Calling LLM")))))

(ert-deftest emacsvox-ellama-chat-done-speaks-text-argument ()
  "Ellama completion feedback uses the callback's text argument."
  (let (events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push icon events)))
              ((symbol-function 'tts-speak)
               (lambda (text) (push text events))))
      (emacsvox--advice-ellama-chat-done-after "answer"))
    (should (equal (nreverse events) '(item "answer")))))

(defmacro emacsvox-ellama-test--with-chat (&rest body)
  "Run BODY with real Ellama callbacks and a local, delayed provider."
  (declare (indent 0))
  `(save-window-excursion
     (with-temp-buffer
       (switch-to-buffer (current-buffer))
       (let ((ellama-provider (make-llm-fake))
             ;; Ellama also opens an internal Org buffer for each request.
             (org-mode-hook (remove #'emacsvox-org-mode-setup org-mode-hook))
             (ellama-response-process-method 'streaming)
             (ellama--current-session nil)
             (ellama--current-session-id nil)
             (ellama-context-ephemeral nil)
             (ellama-context-global nil)
             (ellama-spinner-enabled nil)
             (ellama-session-auto-save nil)
             (ellama-session-auto-compact-enabled nil)
             (ellama-session-hide-org-quotes nil)
             (ellama-output-remove-reasoning nil)
             (ellama-chat-done-callback nil)
             (ellama-fill-paragraphs nil)
             (emacsvox-speak-messages nil)
             (voice-lock-mode t)
             partial finish fail)
         (cl-letf (((symbol-function 'llm-chat-streaming)
                    (lambda (_provider _prompt chunk done error-callback &optional _multi)
                      (setq partial chunk finish done fail error-callback)
                      'request)))
           ,@body)))))

(ert-deftest emacsvox-ellama-read-displayed-answer ()
  "Read marked and filtered output once, preserving all completion callbacks."
  (emacsvox-ellama-test--with-chat
    (insert "Request\n\nDraft")
    (backward-char 5)
    (let* ((calls 0) (text "Apple Pears Fold Mute RawOnly")
           (reasoning "Private thoughts")
           (ellama-chat-done-callback
            (lambda (raw)
              (should (equal text raw))
              (save-excursion
                (goto-char (point-min))
                (dolist (entry '(("Pears" secret t) ("Fold" invisible t)
                                 ("Mute" personality inaudible)))
                  (search-forward (car entry))
                  (overlay-put (make-overlay (- (point) (length (car entry))) (point))
                               (nth 1 entry) (nth 2 entry))))))
           received)
      (ellama-stream "Request"
                     :filter (lambda (s)
                               (cl-incf calls)
                               (string-replace "RawOnly" "Displayed" s))
                     :on-done (list #'ellama-chat-done (lambda (s) (setq received s))))
      (funcall partial (list :text "Apple" :reasoning reasoning))
      (let* ((out (emacsvox-test--command-output
                   (lambda () (interactive)
                     (with-temp-buffer
                       (funcall finish (list :text text :reasoning reasoning))))))
             (wire (car out)))
        (should (equal received text))
        (should (= 2 calls))
        (should (and (string-search "Apple" wire) (string-search "Displayed" wire)))
        (should-not (string-match-p
                     "Private\\|Fold\\|Mute\\|RawOnly\\|Draft\\|Request\\|User" wire))
        (emacsvox-test--check-live-only out "Pears")))))

(ert-deftest emacsvox-ellama-completion-must-match-the-displayed-answer ()
  "Accept a filled reply, and stay quiet for a missing or edited answer."
  (dolist (case '(filled empty edited deleted))
    (emacsvox-ellama-test--with-chat
      (insert "Question\n\n")
      (let* ((fill-column 16)
             (ellama-fill-paragraphs (eq case 'filled))
             (ellama-chat-done-callback (when (eq case 'deleted) (lambda (_) (erase-buffer))))
             (text (if (eq case 'empty) "" "Apple Pears and plenty more fruit")))
        (ellama-stream "Question" :on-done #'ellama-chat-done)
        (when (eq case 'edited)
          (funcall partial '(:text "Apple"))
          (goto-char (point-max))
          (insert "Draft"))
        (let ((wire (car (emacsvox-test--command-output
                          (lambda () (interactive) (funcall finish (list :text text)))))))
          (if (eq case 'filled)
              (should (and (string-search "Apple" wire) (string-search "fruit" wire)))
            (should-not (string-match-p "item\\.ogg\\|Apple\\|Draft" wire))))))))

(ert-deftest emacsvox-ellama-replies-use-the-request-connection ()
  "Keep chat and error callbacks on their original speech connection."
  (require 'emacsvox-frame-speech)
  (emacsvox-ellama-test--with-chat
    (let* ((frame (selected-frame))
           (desktop (make-pipe-process :name "desktop" :noquery t))
           (attached (make-pipe-process :name "attached" :noquery t))
           (tts-speaker-process desktop) (tts-notify-process nil)
           (tts-program "log-null") (tts-quiet nil)
           (emacsvox-play-program nil) (emacsvox-use-icons t)
           (emacsvox-aural--pending-deliveries (make-hash-table :test #'equal))
           (emacsvox-aural-presentation-history nil)
           (origin (emacsvox-frame-speech-attach frame attached))
           packets)
      (unwind-protect
          (cl-letf (((symbol-function 'tts-voice-reset-code) (lambda () ""))
                    ((symbol-function 'process-send-string)
                     (lambda (proc text) (push (cons proc text) packets))))
            (cl-labels
                ((reply (from to word &optional errorp disconnect)
                   (goto-char (point-max))
                   (insert "\nQuestion\n\n")
                   (emacsvox-frame-speech-call
                    from #'ellama-stream "Question"
                    :on-done #'ellama-chat-done :on-error #'tts-speak)
                   (when disconnect
                     (emacsvox-frame-speech-detach frame)
                     (setq origin (emacsvox-frame-speech-attach frame attached)))
                   (setq packets nil)
                   (if errorp
                       (emacsvox-frame-speech-call to fail 'error word)
                     (emacsvox-frame-speech-call to finish (list :text word)))
                   (dolist (proc (list desktop attached))
                     (emacsvox-aural-flush-pending-deliveries proc))
                   (cl-loop for (proc . text) in packets
                            when (string-search word text) collect proc)))
              (should (equal (reply origin nil "Pears") (list attached)))
              (should (equal (reply nil origin "Peach") (list desktop)))
              (should (equal (reply origin nil "Problem" t) (list attached)))
              (should-not (reply origin nil "Cherries" nil t))
              (should (string-search "Cherries" (buffer-string)))
              (should-not (reply origin nil "Failure" t t))))
        (emacsvox-frame-speech-detach frame)
        (delete-process desktop)
        (delete-process attached)))))

(ert-deftest emacsvox-ellama-confirms-only-real-interactive-submissions ()
  "Announce nested and direct requests once, leaving no-ops and Lisp quiet."
  (dolist (command '(ellama-make-list ellama-proofread ellama-chat-send-last-message
                     ellama-summarize-killring from-lisp))
    (emacsvox-ellama-test--with-chat
      (insert "Garden notes")
      (let* ((kill-ring (list ""))
             (interprogram-paste-function nil)
             (wire (car (emacsvox-test--command-output
                         (if (eq command 'from-lisp)
                             (lambda () (interactive) (ellama-make-list))
                           command)))))
        (if (memq command '(ellama-make-list ellama-proofread))
            (progn
              (should finish)
              (should (= 2 (length (split-string wire "Calling LLM")))))
          (should-not (string-search "Calling LLM" wire))
          (should (eq (eq command 'from-lisp) (not (null finish)))))
        (when finish (funcall finish '(:text "Fruit")))))))

(ert-deftest emacsvox-ellama-web-summary-preserves-the-clipboard ()
  "Discard the response privately and preserve normal cuts on error and success."
  (require 'url)
  (require 'shr)
  (dolist (case '(normal error))
    (with-temp-buffer
      (let* ((page (current-buffer))
             (ellama-summarization-provider (make-llm-fake))
             (last-command 'kill-region)
             (this-command 'ellama-summarize-webpage)
             (kill-ring (list "My copy"))
             (kill-ring-yank-pointer kill-ring)
             (cut (symbol-function 'kill-region))
             (select-enable-clipboard nil)
             (interprogram-paste-function nil)
             clipboard summary
             (interprogram-cut-function
              (lambda (text &rest _) (push (substring-no-properties text) clipboard))))
        (insert "HTTP/1.1 200 OK\r\nSet-Cookie: synthetic=Apricot\r\n\r\n"
                "<!DOCTYPE html><html><head><title>Fruit</title></head>"
                "<body><p>Peach</p></body></html>")
        (cl-letf (((symbol-function 'url-retrieve-synchronously) (lambda (&rest _) page))
                  ((symbol-function 'ellama-instant)
                   (lambda (prompt &rest _)
                     (setq summary prompt)
                     (when (eq case 'error) (error "No provider")))))
          (with-temp-buffer
            (setq-local kill-transform-function #'identity)
            (if (eq case 'error)
                (should-error (ellama-summarize-webpage "https://example.invalid"))
              (ellama-summarize-webpage "https://example.invalid"))))
        (should (string-search "Peach" summary))
        (should-not (string-match-p "Apricot\\|<html>" summary))
        (should (eq this-command 'ellama-summarize-webpage))
        (should (equal kill-ring '("My copy")))
        (should (eq kill-ring-yank-pointer kill-ring))
        (should-not clipboard)
        (should (eq cut (symbol-function 'kill-region)))
        (let ((last-command nil))
          (erase-buffer)
          (insert "Next")
          (kill-region (point-min) (point-max))
          (should (equal clipboard '("Next"))))))))

(ert-deftest emacsvox-ellama-rewrite-keeps-the-selected-words-private ()
  "Preserve masks and voices through streaming, reordering, case changes and undo."
  (dolist (case '(same list moved split changed))
    (emacsvox-ellama-test--with-chat
      (buffer-enable-undo)
      (insert "Prefix Apple Pears Mute Cherry Suffix")
      (let* ((transient-mark-mode t)
             (answer (pcase case
                       ('moved "Mute Cherry Apple Pears")
                       ('list "- Apple Pears Mute Cherry")
                       ('split "Apple PEARS Mute Cherry")
                       ('changed "Apple Peach Mute Cherry")
                       (_ "Apple Pears Mute Cherry"))))
        (goto-char (point-min))
        (search-forward "Pears")
        (if (memq case '(split changed))
            (put-text-property (- (point) 5) (point)
                               'emacsvox-aural--password-source 'concealed)
          (overlay-put (make-overlay (- (point) 5) (point)) 'secret t))
        (search-forward "Mute")
        (put-text-property (- (point) 4) (point) 'personality 'inaudible)
        (search-forward "Cherry")
        (undo-boundary)
        (set-mark 8)
        (activate-mark)
        (emacsvox-test--command-output #'ellama-make-list)
        (when (memq case '(split changed))
          (funcall partial '(:text "Apple Pe"))
          (let ((wire (car (emacsvox-test--command-output #'emacsvox-speak-line))))
            (should (string-search "hidden password" wire))
            (should-not (string-search "Pe" wire))))
        (funcall finish (list :text answer))
        (should (equal (buffer-string) (concat "Prefix " answer " Suffix")))
        (let* ((out (emacsvox-test--command-output #'emacsvox-speak-line))
               (wire (car out)))
          (should (and (string-search "Prefix" wire) (string-search "Cherry" wire)
                       (string-search "Suffix" wire)))
          (should-not (string-search "Mute" wire))
          (pcase case
            ('changed (should (string-search "Peach" wire)))
            ('split (should-not (string-search "PEARS" (prin1-to-string out)))
                    (should (string-search "hidden password" wire)))
            (_ (emacsvox-test--check-live-only out "Pears"))))
        (deactivate-mark)
        (undo-boundary)
        (undo-only 1)
        (should (equal (buffer-string) "Prefix Apple Pears Mute Cherry Suffix"))
        (let ((out (emacsvox-test--command-output #'emacsvox-speak-line)))
          (should-not (string-search "Mute" (car out)))
          (if (memq case '(split changed))
              (should (string-search "hidden password" (car out)))
            (emacsvox-test--check-live-only out "Pears")))))))

(ert-deftest emacsvox-ellama-rewrite-distinguishes-repeated-words ()
  "Keep the second occurrence marked without muting a public first occurrence."
  (emacsvox-ellama-test--with-chat
    (insert "Pears and Pears")
    (put-text-property (- (point) 5) (point) 'secret t)
    (emacsvox-test--command-output #'ellama-make-list)
    (funcall finish '(:text "- Pears and Pears"))
    (goto-char (point-min))
    (search-forward "Pears")
    (should-not (emacsvox-aural--marked-at-p (1- (point))))
    (search-forward "Pears")
    (should (emacsvox-aural--marked-at-p (1- (point))))))

(ert-deftest emacsvox-ellama-edit-cues-follow-a-completed-change ()
  "Report successful edits once, with no false success for a no-op or Lisp call."
  (dolist (case '(edit insert same empty from-lisp))
    (emacsvox-ellama-test--with-chat
      (insert "Apple Pears")
      (let* ((answer (pcase case ('same "Apple Pears") ('empty "") (_ "Cherry")))
             (command (pcase case
                        ('insert #'ellama-complete)
                        ('from-lisp (lambda () (interactive) (ellama-make-list)))
                        (_ #'ellama-make-list)))
             (sent (car (emacsvox-test--command-output command)))
             (completed (car (emacsvox-test--command-output
                              (lambda () (interactive) (funcall finish (list :text answer)))))))
        (should-not (string-search "task-done.ogg" sent))
        (if (memq case '(edit insert))
            (progn
              (should (string-search "Cherry" (buffer-string)))
              (should (= 2 (length (split-string completed "task-done\\.ogg")))))
          (should-not (string-search "task-done.ogg" completed)))))))

(ert-deftest emacsvox-ellama-completion-keeps-code-around-unmatched-delimiters ()
  "Leave the completion, both sides of the insertion and the mark intact."
  (dolist (command '(ellama-complete ellama-code-complete))
    (dolist (case '(before after quote generated closes balanced))
      (ert-info ((format "%s %s" command case))
        (emacsvox-ellama-test--with-chat
          (emacs-lisp-mode)
          (let ((ellama-coding-provider ellama-provider)
                (ellama-completion-provider ellama-provider)
                (prefix (pcase case ('before "Apple )Pear") ('closes "(progn ") (_ "Apple Pear")))
                (suffix (pcase case ('after " Suffix (Z") ('quote " \"Suffix") (_ " Suffix")))
                (answer (if (memq case '(generated closes)) "Plum)" "Plum"))
                (inhibit-message nil)
                (emacsvox-speak-messages t))
            (insert prefix suffix)
            (goto-char (1+ (length prefix)))
            (set-mark 2)
            (deactivate-mark)
            (emacsvox-test--command-output command)
            (let* ((start (point))
                   (old-mark (mark t))
                   (wire (car (emacsvox-test--command-output
                               (lambda () (interactive) (funcall finish (list :text answer)))))))
              (should (equal (buffer-string)
                             (concat prefix (and (eq command 'ellama-complete) " ") answer suffix)))
              (should (= (point) start))
              (should (= (mark t) old-mark))
              (if (memq case '(closes balanced))
                  (progn
                    (should (string-search "task-done.ogg" wire))
                    (should-not (string-search "Unmatched" wire)))
                (should-not (string-search "task-done.ogg" wire))
                (should (length= (split-string wire "Unmatched bracket or quote") 2))
                (should (string-search "Completion kept" wire))))))))))

(provide 'emacsvox-ellama-tests)
;;; emacsvox-ellama-tests.el ends here

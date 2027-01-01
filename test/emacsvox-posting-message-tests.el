;;; emacsvox-posting-message-tests.el --- Message integration tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated Message advice.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'ert-x)
(require 'message)
(require 'emacsvox-test-speech)

(let ((module
       (expand-file-name
        "../lisp/integrations/emacsvox-message.el"
        (file-name-directory (or load-file-name buffer-file-name)))))
  ;; Exercise source even when a compiled integration module exists.
  (load module nil nil))

(defconst emacsvox-test--posting-message-after-targets
  '(message-goto-to
    message-goto-summary
    message-goto-subject
    message-goto-cc
    message-goto-bcc
    message-goto-fcc
    message-goto-keywords
    message-goto-newsgroups
    message-goto-followup-to
    message-goto-reply-to
    message-goto-body
    message-beginning-of-line
    message-goto-distribution
    message-insert-citation-line
    message-insert-courtesy-copy
    message-goto-from
    message-goto-mail-followup-to
    message-newline-and-reformat
    message-setup-1)
  "Current Emacs 31 Message targets using direct after advice.")

(ert-deftest emacsvox-posting-message-advice-is-directly-registered ()
  "Message advice is attached directly to current Emacs 31 targets."
  (should
   (advice-member-p
    #'emacsvox--advice-message-send-around
    'message-send))
  (should (advice-member-p #'emacsvox--advice-message-goto-signature-filter-return
                           'message-goto-signature))
  (should (advice-member-p #'emacsvox--advice-message-insert-signature-around
                           'message-insert-signature))
  (should (advice-member-p #'emacsvox--advice-mml-attach-file-around
                           'mml-attach-file))
  (should (advice-member-p #'emacsvox--advice-mml-attach-buffer-around
                           'mml-attach-buffer))
  (dolist (target emacsvox-test--posting-message-after-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (should (fboundp target))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-posting-message-compose-status-is-informative ()
  "The on-demand compose report includes fields, attachments, and location."
  (with-temp-buffer
    (setq major-mode 'message-mode)
    (insert
     "From: Bart <bart@example.com>\n"
     "To: Della <della@example.com>\n"
     "Cc: Alex <alex@example.com>\n"
     "Subject: Status test\n"
     "--text follows this line--\n"
     "Body\n"
     "<#part type=\"text/plain\" filename=\"notes.txt\" "
     "disposition=attachment>\n"
     "<#/part>\n")
    (goto-char (point-max))
    (let (spoken options)
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (lambda (text &rest args) (setq spoken text options args))))
        (emacsvox-message-speak-compose-status))
      (should (eq (plist-get options :occasion) 'inspection))
      (should (eq (plist-get options :module) 'message))
      (should (equal (plist-get options :facts)
                     '(:role message :states (has-attachments))))
      (dolist (field '(("To Della" to) ("Subject Status" subject)
                       ("1 attachment" attachments)))
        (should (equal (get-text-property (string-match (car field) spoken)
                                          emacsvox-aural-facts-property spoken)
                       (list :role 'field :field-kind (cadr field)))))
      (should
       (equal
        spoken
        (concat
         "Compose message. From Bart <bart@example.com>. "
         "To Della <della@example.com>. Subject Status test. "
         "C C Alex <alex@example.com>. 1 attachment. "
         "Point is in the message body"))))))

(ert-deftest emacsvox-posting-message-compose-status-has-a-specific-key ()
  "Message mode exposes the on-demand compose report on a free key."
  (should
   (eq
    (lookup-key message-mode-map (kbd "C-c C-f C-p"))
    #'emacsvox-message-speak-compose-status)))

(ert-deftest emacsvox-posting-message-counts-attachment-parts-in-a-draft ()
  "Count buffer and file attachments once each and ignore inline content."
  (with-temp-buffer
    (setq major-mode 'message-mode)
    (insert "Subject: Sample\n" mail-header-separator "\n\n"
            "<#part filename=\"logo.png\" disposition=inline>\n<#/part>\n"
            "<#part type=\"text/plain\" description=\"filename=example\">\n")
    (should (zerop (emacsvox-message--attachment-count)))
    (insert "<#part type=\"text/plain\" buffer=demo.txt disposition=attachment>\n"
            "<#/part>\n")
    (should (= 1 (emacsvox-message--attachment-count)))
    (insert "<#part type=\"text/plain\"\n filename=\"two words.txt\" "
            "disposition=\"attachment\">\n<#/part>\n<#part type=")
    (let ((draft (buffer-string)))
      (should (= 2 (emacsvox-message--attachment-count)))
      (should (eobp))
      (should (equal (buffer-string) draft)))))

(ert-deftest emacsvox-posting-message-quote-depth-follows-the-body ()
  "Read the same depths when editing an excerpt or reviewing a whole draft."
  (with-temp-buffer
    (message-mode)
    (insert "Subject: Example\n > folded field\n" mail-header-separator
            "\nOpening\n> First\n> > Second\n>>> Third\n>>>> Fourth\n>>>>> Fifth\nReply")
    (font-lock-ensure)
    (set-buffer-modified-p nil)
    (let* ((before (buffer-string))
           (source (emacsvox-aural-source-substring (point-max) (point-min)))
           (prepared (emacsvox-aural-prepare-text
                      source nil (emacsvox-aural-capture-context nil 'navigation))))
      (dolist (case '(("First" 1 bolden-medium) ("Second" 2 lighten)
                      ("Third" 3 lighten-extra) ("Fourth" 4 smoothen)
                      ("Fifth" 5 smoothen) ("folded field") ("Opening") ("Reply")))
        (let* ((pos (string-search (car case) prepared))
               (plan (get-text-property pos emacsvox-aural-concrete-plan-property prepared))
               (facts (emacsvox-aural-concrete-plan-facts plan)))
          (ert-info ((car case))
            (should (equal (plist-get facts :level) (cadr case)))
            (when (cadr case)
              (should (eq (plist-get facts :message-part-kind) 'quotation))
              (should (eq (plist-get (emacsvox-aural-concrete-plan-context plan) :module)
                          'message))
              (should (eq (emacsvox-aural-concrete-content-voice-request
                           (emacsvox-aural-concrete-plan-content plan))
                          (nth 2 case)))))))
      (goto-char (point-min))
      (search-forward "Second")
      (save-restriction
        (narrow-to-region (- (point) 6) (point))
        (let ((word (emacsvox-aural-source-substring (point-min) (point-max))))
          (should (equal word "Second"))
          (should (equal 2 (plist-get (get-text-property 0 emacsvox-aural-facts-property word)
                                      :level)))))
      (should (equal-including-properties before (buffer-string))))))

(ert-deftest emacsvox-posting-message-visible-marked-quote-depth ()
  "Count visible quote markers even when that part of the reply is private."
  (dolist (kind '(property overlay concealed))
    (with-temp-buffer
      (let ((message-auto-save-directory nil)) (message-mode))
      (insert "Subject: Orchard\n" mail-header-separator "\n")
      (let* ((start (point))
             (end (progn (insert ">> Pears") (point)))
             (masked (eq kind 'concealed)))
        (font-lock-ensure)
        (pcase kind
          ('property (put-text-property start end 'secret t))
          ('overlay (overlay-put (make-overlay (1+ start) end) 'secret t))
          ('concealed (put-text-property (1+ start) (+ start 2)
                                         'emacsvox-aural--password-source 'concealed)))
        (set-buffer-modified-p nil)
        (goto-char start)
        (let* ((word (emacsvox-aural-source-substring (+ start 3) end))
               (plan (emacsvox-aural-concrete-plan-at 0 (emacsvox-aural-prepare-text word))))
          (should (equal (if masked 1 2)
                         (plist-get (emacsvox-aural-concrete-plan-facts plan) :level)))
          (should (eq (if masked 'bolden-medium 'lighten)
                      (emacsvox-aural-concrete-content-voice-request
                       (emacsvox-aural-concrete-plan-content plan))))
          (unless masked
            (emacsvox-test--check-live-only
             (emacsvox-test--command-output 'emacsvox-speak-line) "Pears"))
          (should-not (buffer-modified-p)))))))

(ert-deftest emacsvox-posting-message-speech-returns-to-the-draft-voice ()
  "Read a quoted line, its marked value and an ordinary reply in one draft."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (message-mode)
      (insert "Subject: Example\n" mail-header-separator "\n>> Quote MangoSample\nReply")
      (goto-char (point-min))
      (search-forward "MangoSample")
      (overlay-put (make-overlay (match-beginning 0) (point)) 'secret ?*)
      (set-buffer-modified-p nil)
      (let* ((tts-speaker-process (make-pipe-process :name "draft" :noquery t))
             (tts-notify-process tts-speaker-process)
             (tts-quiet nil) (tts-program "log-null") (emacsvox-use-icons nil)
             (emacsvox-aural-presentation-history nil)
             (emacsvox-aural-presentation-history-limit 10)
             packets)
        (unwind-protect
            (cl-letf (((symbol-function 'tts-voice-reset-code) (lambda () ""))
                      ((symbol-function 'tts--protocol-queue-text)
                       (lambda (text) (push text packets))))
              (dolist (case '(("Reply" default nil) ("Quote" lighten 2) ("Reply" default nil)))
                (goto-char (point-min))
                (search-forward (car case))
                (setq packets nil)
                (call-interactively #'emacsvox-speak-line)
                (emacsvox-aural-flush-pending-deliveries tts-speaker-process)
                (let* ((spoken (apply #'concat (reverse packets)))
                       (runs (emacsvox-aural-presentation-record-runs
                              (emacsvox-aural-last-presentation)))
                       (plan (caar runs)))
                  (should (string-search (car case) spoken))
                  (if (nth 2 case)
                      (should (string-search "MangoSample" spoken))
                    (should-not (string-search "MangoSample" spoken)))
                  (should-not (string-search "MangoSample" (format "%S" runs)))
                  (should (eq (plist-get (emacsvox-aural-concrete-plan-context plan) :module)
                              'message))
                  (should (equal (plist-get (emacsvox-aural-concrete-plan-facts plan) :level)
                                 (nth 2 case)))
                  (should (eq (emacsvox-aural-concrete-content-voice-request
                               (emacsvox-aural-concrete-plan-content plan))
                              (nth 1 case))))))
          (delete-process tts-speaker-process))))))

(ert-deftest emacsvox-posting-message-quote-voice-without-legacy-emphasis ()
  "Turning off Voice Lock keeps the quote level even on an emphasised word."
  (with-temp-buffer
    (message-mode)
    (insert "Subject: Example\n" mail-header-separator "\n>> Previous "
            (propertize "Strong" 'personality 'voice-animate) " reply")
    (goto-char (point-min))
    (search-forward "Strong")
    (set-buffer-modified-p nil)
    (dolist (enabled '(t nil))
      (let* ((voice-lock-mode enabled)
             (source (emacsvox-aural-source-substring (- (point) 6) (point)))
             (plan (emacsvox-aural-concrete-plan-at
                    0 (emacsvox-aural-prepare-text source))))
        (should (equal (plist-get (emacsvox-aural-concrete-plan-facts plan) :level) 2))
        (should (eq (emacsvox-aural-concrete-content-voice-request
                     (emacsvox-aural-concrete-plan-content plan))
                    (if enabled 'animate 'lighten)))))))

(defun emacsvox-test--posting-output (action)
  "Run ACTION and return speech, plans, feedback history and diagnostics."
  (let* ((speaker (make-pipe-process :name "posting" :noquery t))
         (tts-speaker-process speaker)
         (tts-notify-process nil)
         (tts-program "log-null")
         (tts-quiet nil)
         (tts-stop-immediately t)
         (tts-stopped-hook nil)
         (tts-handle-unicode nil)
         (tts-get-voice-command (lambda (_voice) ""))
         (emacsvox-play-program nil)
         (emacsvox-speak-messages nil)
         (emacsvox-aural-presentation-history nil)
         (emacsvox-aural-presentation-history-limit 20)
         (emacsvox-aural-diagnostic-log-file (make-temp-file "posting-log"))
         (emacsvox-aural--pending-deliveries (make-hash-table :test #'equal))
         writes plans
         (emacsvox-aural-plan-presented-hook
          (list (lambda (plan) (push plan plans)))))
    (unwind-protect
        (cl-letf (((symbol-function 'tts-voice-reset-code) (lambda () ""))
                  ((symbol-function 'process-send-string)
                   (lambda (target text)
                     (when (eq speaker target) (push text writes)))))
          (funcall action)
          (emacsvox-aural-flush-pending-deliveries speaker)
          (list (apply #'concat (nreverse writes)) (nreverse plans)
                emacsvox-aural-presentation-history
                (with-temp-buffer
                  (insert-file-contents emacsvox-aural-diagnostic-log-file)
                  (buffer-string))))
      (delete-process speaker)
      (delete-file emacsvox-aural-diagnostic-log-file))))

(ert-deftest emacsvox-posting-message-reviews-protected-header-values ()
  "Preserve header boundaries and mask private text before parsing a draft."
  (with-temp-buffer
    (message-mode)
    (setq-local buffer-file-name nil)
    (insert "From: " (propertize "PrivateSender" 'secret t) "\n"
            "To: One,\n    Two\nTo: Three\nCc: "
            (propertize "PrivateCopy" 'eww-form
                        '(:type "password" :value "PrivateCopy")) "\n"
            "Subject: Public PrivateSubject\n"
            "Bcc: Another\n" mail-header-separator "\nSubject: InBody\n")
    (goto-char (point-min))
    (search-forward "PrivateSubject")
    (overlay-put (make-overlay (match-beginning 0) (1+ (point))) 'secret t)
    (set-buffer-modified-p nil)
    (let ((draft (buffer-string)))
      (goto-char (point-max))
      (narrow-to-region (line-beginning-position 0) (point))
      (let* ((start (point-min))
             (result (emacsvox-test--posting-output
                      (key-binding (kbd "C-c C-f C-p"))))
             (wire (car result)))
        (should (and (eobp) (= start (point-min))))
        (should-not (string-match-p "PrivateCopy\\|InBody" (prin1-to-string result)))
        (emacsvox-test--check-live-only result "PrivateSender")
        (emacsvox-test--check-live-only result "PrivateSubject")
        (should (string-search "Public" wire))
        (should (string-search "From" wire))
        (should (string-search "hidden password" (prin1-to-string (nth 2 result))))
        (should (string-match-p "C C hidden password" wire))
        (should (string-match-p "To One" wire))
        (should (string-match-p "Two" wire))
        (should (string-match-p "Three" wire))
        (should-not (string-match-p "passwordBcc" wire)))
      (widen)
      (should (equal-including-properties draft (buffer-string)))
      (should-not (buffer-modified-p)))))

(ert-deftest emacsvox-posting-message-protects-send-hook-errors ()
  "Keep the original exception private even when Emacs prints its arguments."
  (with-temp-buffer
    (message-mode)
    (setq-local buffer-file-name nil)
    (setq-local message-kill-buffer-query nil)
    (insert "From: One <one@example.invalid>\nTo: Two <two@example.invalid>\n"
            "Subject: Test\n" mail-header-separator "\nBody\n")
    (let* ((secret (propertize "PrivateToken" 'secret t))
           (message-send-method-alist nil)
           (message-syntax-checks '((bogus-recipient . disabled)))
           (message-confirm-send nil)
           (message-send-hook
            (list (lambda () (signal 'wrong-type-argument (list 'integerp secret)))))
           caught
           (result
            (emacsvox-test--posting-output
             (lambda ()
               (setq caught (should-error (call-interactively #'message-send)
                                          :type 'wrong-type-argument))))))
      (should (eq (nth 2 caught) secret))
      (should (string-match-p "Send failed or incomplete" (car result)))
      (should (string-match-p "hidden password" (car result)))
      (should-not (string-match-p "PrivateToken" (prin1-to-string result))))))

(ert-deftest emacsvox-posting-message-accounts-for-partial-delivery ()
  "A failed second method does not undo a successful first method."
  (with-temp-buffer
    (message-mode)
    (setq-local buffer-file-name nil)
    (setq-local message-kill-buffer-query nil)
    (insert "From: One <one@example.invalid>\nTo: Two <two@example.invalid>\n"
            "Subject: Test\n" mail-header-separator "\nBody\n")
    (let* (methods
           (message-send-method-alist
            (list (list 'first #'always (lambda (_) (push 'first methods) t))
                  (list 'second #'always (lambda (_) (push 'second methods) nil))))
           (message-syntax-checks '((bogus-recipient . disabled)))
           (message-send-hook nil)
           (message-confirm-send nil)
           (result
            (emacsvox-test--posting-output
             (lambda ()
               (should-not (call-interactively #'message-send))))))
      (should (equal methods '(second first)))
      (should (string-match-p "Send failed or incomplete" (car result)))
      (should-not (string-match-p "Message was not sent" (car result))))))

(ert-deftest emacsvox-posting-message-speech-errors-preserve-delivery ()
  "Losing a spoken status cannot change the action, its result or its error."
  (dolist (failure '("Sending message" "Message sent" "Send failed" "Send interrupted"))
    (let ((prepare (symbol-function 'emacsvox-aural-prepare-text))
          attempted broken caught result)
      (cl-letf (((symbol-function 'emacsvox-aural-prepare-text)
                 (lambda (text &rest args)
                   (if (string-prefix-p failure text)
                       (progn (setq broken t) (error "No speech"))
                     (apply prepare text args)))))
        (setq result
              (emacsvox-test--posting-output
               (lambda ()
                 (condition-case err
                     (setq caught
                           (emacsvox--advice-message-send-around
                            (lambda ()
                              (setq attempted t)
                              (pcase failure
                                ("Send interrupted" (signal 'quit nil))
                                ("Send failed" (error "Delivery error"))
                                (_ 'sent)))))
                   ((error quit) (setq caught err)))))))
      (should broken)
      (should attempted)
      (should (equal caught
                     (pcase failure
                       ("Send interrupted" '(quit))
                       ("Send failed" '(error "Delivery error"))
                       (_ 'sent))))
      (should-not (string-match-p "No speech" (car result))))))

(defun emacsvox-test--posting-sequence (wire)
  "Extract stops, sound names and speech from the protocol in WIRE."
  (let (items)
    (dolist (line (split-string wire "\n" t))
      (cond
       ((equal line "s") (push 'stop items))
       ((string-match "^[ap] .*?/\\([^/]+\\)\\.ogg" line)
        (push (intern (match-string 1 line)) items))
       ((string-match "^q {\\(.*\\)}$" line)
        (push (string-trim (match-string 1 line)) items))))
    (nreverse items)))

(ert-deftest emacsvox-posting-message-send-announces-success ()
  "Both statuses survive as separate operations, each with one leading sound."
  (with-temp-buffer
    (message-mode)
    (setq-local buffer-file-name nil)
    (setq-local message-kill-buffer-query nil)
    (setq-local emacsvox-use-icons t)
    (insert "From: One <one@example.invalid>\nTo: Two <two@example.invalid>\n"
            "Subject: Test\n" mail-header-separator "\nBody\n")
    (let* (called
           (message-send-method-alist
            (list (list 'test #'always (lambda (arg) (push arg called) t))))
           (message-syntax-checks '((bogus-recipient . disabled)))
           (message-send-hook nil)
           (message-sent-hook nil)
           (message-send-actions nil)
           (message-confirm-send nil)
           (message-inhibit-ecomplete t)
           (message-buffer-list nil)
           (message-send-rename-function #'ignore)
           (result (emacsvox-test--posting-output
                    (lambda ()
                      (let ((emacsvox-speak-messages t)
                            (emacsvox-last-message nil)
                            (tts-notify-process tts-speaker-process))
                        (should (funcall-interactively #'message-send '(4)))))))
           (plans (cadr result)))
      (should (equal called '((4))))
      (should (equal (emacsvox-test--posting-sequence (car result))
                     '(stop progress "Sending message" stop task-done "Message sent")))
      (should (= 2 (length (nth 2 result))))
      (should (= 2 (length plans)))
      (cl-mapc
       (lambda (event plan)
         (let ((facts (emacsvox-aural-concrete-plan-facts plan))
               (context (emacsvox-aural-concrete-plan-context plan)))
           (should (eq 'message (plist-get context :module)))
           (should (eq 'state-change (plist-get context :occasion)))
           (should (eq 'message (plist-get facts :role)))
           (should (memq event (plist-get facts :events)))))
       '(operation-started operation-completed) plans))))

(ert-deftest emacsvox-posting-message-send-reports-incomplete-errors ()
  "Preserve delivery errors and quits, with an audible warning before each."
  (dolist (data '((error "SMTP unavailable") (quit)))
    (let ((emacsvox-use-icons t) caught result)
      (setq result
            (emacsvox-test--posting-output
             (lambda ()
               (condition-case err
                   (emacsvox--advice-message-send-around
                    (lambda () (signal (car data) (cdr data))))
                 ((error quit) (setq caught err))))))
      (should (equal data caught))
      (let ((items (emacsvox-test--posting-sequence (car result))))
        (should (equal (seq-take items 5)
                       '(stop progress "Sending message" stop warn-user)))
        (should (cl-every #'stringp (nthcdr 5 items))))
      (should (string-match-p (if (eq 'quit (car data))
                                  "Delivery status unknown" "SMTP unavailable")
                              (car result)))
      (should (memq 'operation-failed
                    (plist-get (emacsvox-aural-concrete-plan-facts
                                (car (last (cadr result))))
                               :events))))))

(ert-deftest emacsvox-posting-message-send-keeps-distinct-echoes ()
  "Own only the duplicate echo messages while the draft is being sent."
  (skip-unless (display-graphic-p))
  (with-temp-buffer
    (message-mode)
    (setq-local emacsvox-use-icons t)
    (let ((result
           (emacsvox-test--posting-output
            (lambda ()
              (let ((emacsvox-speak-messages t)
                    (emacsvox-last-message nil)
                    (tts-notify-process tts-speaker-process))
                (emacsvox--advice-message-send-around
                 (lambda ()
                   (message "Sending...")
                   (message "Delivery scheduled")
                   (message "Sending...done")
                   t)))))))
      (should (equal (emacsvox-test--posting-sequence (car result))
                     '(stop progress "Sending message"
                            stop key "Delivery scheduled"
                            stop task-done "Message sent"))))))

(ert-deftest emacsvox-posting-message-reports-signature-insertion ()
  "An interactive request can insert a footer or leave the draft unchanged."
  (dolist (add '(t nil))
    (with-temp-buffer
      (let ((message-auto-save-directory nil)) (message-mode))
      (insert "Subject: Test\n" mail-header-separator "\nBody\n")
      (let* ((message-signature (lambda () (and add "PrivateFooter\n")))
             (message-signature-file nil)
             (message-log-max t)
             (before (buffer-string))
             (start (with-current-buffer (messages-buffer)
                      (copy-marker (point-max))))
             (result
              (emacsvox-test--posting-output
               (lambda ()
                 (let ((emacsvox-last-message nil)
                       (emacsvox-speak-messages t)
                       (tts-notify-process tts-speaker-process))
                   (call-interactively (key-binding (kbd "C-c C-w")))))))
             (expected (if add "Signature inserted" "No signature inserted")))
        (if add
            (should (string-suffix-p "PrivateFooter\n" (buffer-string)))
          (should (equal before (buffer-string))))
        (should (equal expected
                       (with-current-buffer (messages-buffer)
                         (string-trim
                          (buffer-substring-no-properties start (point-max))))))
        (when (display-graphic-p)
          (should (string-match-p expected (car result)))
          (let ((facts (emacsvox-aural-concrete-plan-facts (car (last (cadr result))))))
            (should (eq 'body (plist-get facts :message-part-kind)))
            (should (eq add (and (memq 'operation-completed (plist-get facts :events)) t)))))
        (should-not (string-match-p "PrivateFooter\\|Signed the article"
                                    (prin1-to-string result)))))))

(ert-deftest emacsvox-posting-message-line-start-follows-point ()
  "C-a alternates between the line and its field, including continued headers."
  (with-temp-buffer
    (let ((message-auto-save-directory nil)) (message-mode))
    (setq-local emacsvox-use-icons t)
    (insert "Subject: A title\nTo: One,\n    Two\n"
            mail-header-separator "\nBody here\n")
    (goto-char (point-min))
    (end-of-line)
    (let ((message-beginning-of-line t)
          (visual-line-mode nil)
          (command (key-binding (kbd "C-a"))))
      (pcase-dolist
          (`(,prefix ,line ,column ,label ,kind)
           '((1 1 9 "Beginning of field value" header)
             (1 1 0 "Beginning of line" header)
             (1 1 9 "Beginning of field value" header)
             (3 3 0 "Beginning of line" header)
             (1 3 4 "Beginning of continuation" header)
             (3 5 0 "Beginning of line" body)
             (-1 3 0 "Beginning of line" header)))
        (let* ((result (emacsvox-test--posting-output
                        (lambda () (funcall-interactively command prefix))))
               (plan (car (cadr result))))
          (should (= line (line-number-at-pos)))
          (should (= column (current-column)))
          (should (equal (emacsvox-test--posting-sequence (car result))
                         (list 'stop 'select-object label)))
          (should (eq kind (plist-get (emacsvox-aural-concrete-plan-facts plan)
                                      :message-part-kind)))
          (should (eq 'navigation (plist-get (emacsvox-aural-concrete-plan-context plan)
                                             :occasion)))))
      (setq message-beginning-of-line nil)
      (goto-char (point-min))
      (end-of-line)
      (should (equal (emacsvox-test--posting-sequence
                      (car (emacsvox-test--posting-output
                            (lambda () (call-interactively command)))))
                     '(stop select-object "Beginning of line")))
      (should (bolp)))))

(ert-deftest emacsvox-posting-message-line-start-in-a-wrapped-body ()
  "Distinguish a screen line from the start of a paragraph under visual wrapping."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let ((message-auto-save-directory nil)) (message-mode))
      (visual-line-mode 1)
      (setq-local emacsvox-use-icons t)
      (insert "Subject: Wrapped\n" mail-header-separator "\n")
      (let ((start (point)))
        (insert (apply #'concat (make-list (window-body-width) "one two three ")))
        (goto-char start)
        (set-window-start nil (point-min))
        (redisplay t)
        (should (= 1 (vertical-motion 1)))
        (let ((second (point)))
          (should (> second start))
          (forward-char 3)
          (let ((output
                 (emacsvox-test--posting-output
                  (lambda () (call-interactively #'message-beginning-of-line)))))
            (should (= second (point)))
            (should (equal (emacsvox-test--posting-sequence (car output))
                           '(stop select-object "Beginning of screen line")))))))))

(ert-deftest emacsvox-posting-message-setup-announces-composition ()
  "Keep the opening cue, status and actual destination line in order."
  (dolist (empty '(t nil))
    (with-temp-buffer
      (let ((message-auto-save-directory nil)) (message-mode))
      (setq-local emacsvox-use-icons t)
      (let* ((message-required-mail-headers nil)
             (message-required-headers nil)
             (message-signature nil)
             (message-signature-file nil)
             (message-setup-hook nil)
             (message-default-headers nil)
             (message-default-mail-headers nil)
             (message-this-is-mail t)
             (result
              (emacsvox-test--posting-output
               (lambda ()
                 (message-setup-1
                  (list (cons 'To "Two <two@example.invalid>")
                        (cons 'Subject (if empty "" "Test")))))))
             (items (emacsvox-test--posting-sequence (car result)))
             (plans (cadr result))
             (opening (emacsvox-aural-concrete-plan-facts (car plans)))
             (destination (emacsvox-aural-concrete-plan-facts (car (last plans)))))
        (should (eq empty (message-point-in-header-p)))
        (should (equal (seq-take items 3) '(stop open-object "Compose message")))
        (should-not (memq 'stop (nthcdr 1 items)))
        (should (eq 'compose (plist-get opening :mail-view-kind)))
        (should (memq 'mail-view-opened (plist-get opening :events)))
        (should (eq (if empty 'header 'body)
                    (plist-get destination :message-part-kind)))
        (if empty
            (should (member "Subject:" items))
          (should (eq 'empty (plist-get destination :line-condition)))
          (should (string-match-p "^t [0-9]" (car result))))))))

(ert-deftest emacsvox-posting-message-notmuch-reply-at-point ()
  "Read the attribution Notmuch inserts after Message prepares the draft."
  (skip-unless (require 'notmuch-mua nil t))
  (ert-with-temp-directory directory
    (let ((message-directory directory)
          (message-auto-save-directory nil)
          (message-signature nil)
          (message-citation-line-function #'message-insert-citation-line)
          (message-cite-style nil)
          (message-cite-reply-position 'below)
          (message-setup-hook nil)
          (notmuch-mua-user-agent-function nil)
          (notmuch-mua-cite-function #'message-cite-original)
          (notmuch-message-replied-tags nil)
          (notmuch-show-process-crypto nil)
          (user-mail-address "reader@example.invalid")
          (user-full-name "Test Reader"))
      (with-temp-buffer
        (cl-letf (((symbol-function 'notmuch-call-notmuch-sexp)
                   (lambda (&rest _)
                     '(:reply-headers
                       (:From "Reader <reader@example.invalid>"
                        :To "Chris North <chris@example.invalid>"
                        :Subject "Re: Notes")
                       :original
                       (:headers (:From "Chris North <chris@example.invalid>"
                                  :Date "Thu, 15 Oct 2026 12:42:28 +0200")))))
                  ((symbol-function 'notmuch-mua-pop-to-buffer)
                   (lambda (&rest _) (notmuch-message-mode)))
                  ((symbol-function 'notmuch-address-setup) #'ignore)
                  ((symbol-function 'notmuch-fcc-header-setup) #'ignore)
                  ((symbol-function 'notmuch-mua-maybe-set-window-dedicated) #'ignore)
                  ((symbol-function 'notmuch-show-insert-body)
                   (lambda (&rest _) (insert "Only in the quotation.\n"))))
          (pcase-let* ((`(,wire ,plans ,history ,log)
                        (emacsvox-test--posting-output
                         (lambda () (notmuch-mua-new-reply "id:example"))))
                       (items (emacsvox-test--posting-sequence wire))
                       (facts (emacsvox-aural-concrete-plan-facts (car (last plans)))))
            (should (looking-at "Chris North <chris@example\\.invalid> writes:"))
            (should (equal (seq-take items 3) '(stop open-object "Compose message")))
            (should-not (seq-intersection '(open-object stop) (nthcdr 3 items)))
            (should (eq 'body (plist-get facts :message-part-kind)))
            (should (memq 'focus-entered (plist-get facts :events)))
            (should-not (plist-get facts :line-condition))
            (should (string-search "Chris North" wire))
            (should (string-search "chris@example.invalid" wire))
            (should-not (string-search "Only in the quotation" wire))
            (should (string-search "Chris North" (prin1-to-string history)))
            (should (string-search "Chris North" log))))))))

(ert-deftest emacsvox-posting-message-compose-mail-opens-once ()
  "Check the outer composition command and the actual Message setup together."
  (save-window-excursion
    (let ((mail-user-agent 'message-user-agent)
          (message-auto-save-directory nil)
          (compose-mail-user-agent-warnings nil)
          (message-signature nil)
          (message-setup-hook nil)
          (message-default-mail-headers nil)
          (message-default-headers nil)
          (user-full-name "Test Reader")
          (user-mail-address "reader@example.invalid")
          (before (buffer-list))
          (command (key-binding (kbd "C-x m"))))
      (should (eq command 'compose-mail))
      (unwind-protect
          (let* ((this-command command)
                 (result (emacsvox-test--posting-output
                          (lambda () (call-interactively command))))
                 (items (emacsvox-test--posting-sequence (car result)))
                 (plans (cadr result)))
            (should (derived-mode-p 'message-mode))
            (should (looking-back "^To: *" (line-beginning-position)))
            (should (equal items '(stop open-object "Compose message" "To:")))
            (should (equal (mapcar (lambda (plan)
                                     (plist-get (emacsvox-aural-concrete-plan-facts plan)
                                                :role))
                                   plans)
                           '(mail-view message-part))))
        (when (and (derived-mode-p 'message-mode)
                   (not (memq (current-buffer) before)))
          (set-buffer-modified-p nil)
          (kill-buffer (current-buffer)))))))

(ert-deftest emacsvox-posting-message-movement-feedback-is-target-aware ()
  "Only the requested header jump should cue and read the resulting field."
  (with-temp-buffer
    (let ((message-auto-save-directory nil)) (message-mode))
    (setq-local emacsvox-use-icons t)
    (insert "To: One,\n    Two\nSubject: Status " (propertize "PrivatePart" 'secret t)
            "\n" mail-header-separator "\nBody\n")
    (font-lock-ensure)
    (should (string-empty-p (car (emacsvox-test--posting-output #'message-goto-to))))
    (pcase-dolist
        (`(,key ,kind ,label ,empty)
         '(("C-c C-f C-s" subject "Status" nil)
           ("C-c C-f C-t" to "Two" nil)
           ("C-c C-f C-b" bcc "Bcc" t)
           ("C-c C-f C-r" reply-to "Reply-To" t)))
      (let* ((result (emacsvox-test--posting-output
                      (lambda () (call-interactively (key-binding (kbd key))))))
             (wire (car result))
             (items (emacsvox-test--posting-sequence wire)))
        (should (eolp))
        (should (string-match-p label wire))
        (should (equal (seq-take items 2) '(stop large-movement)))
        (should (cl-every #'stringp (nthcdr 2 items)))
        (if (eq kind 'subject)
            (emacsvox-test--check-live-only result "PrivatePart")
          (should-not (string-match-p "PrivatePart" (prin1-to-string result))))
        (should (= 1 (length (nth 2 result))))
        (should (cadr result))
        (dolist (plan (cadr result))
          (let ((facts (emacsvox-aural-concrete-plan-facts plan))
                (context (emacsvox-aural-concrete-plan-context plan)))
            (should (eq 'message (plist-get context :module)))
            (should (eq 'navigation (plist-get context :occasion)))
            (should (eq 'field (plist-get facts :role)))
            (should (eq kind (plist-get facts :field-kind)))
            (should (eq empty (and (memq 'empty (plist-get facts :states)) t)))))))))

(ert-deftest emacsvox-posting-message-attachment-is-confirmed ()
  "A protected directory must not hide the public name of the attachment."
  (with-temp-buffer
    (let ((message-auto-save-directory nil)) (message-mode))
    (insert "Subject: Test\n" mail-header-separator "\n")
    (setq-local emacsvox-use-icons t)
    (let* ((file (concat (propertize "PrivateFolder/" 'secret t) "status.txt"))
           (output (emacsvox-test--posting-output
                    (lambda () (mml-attach-file file "text/plain" nil "attachment")))))
      (should (string-match-p "Attached status.txt" (car output)))
      (should (equal (seq-take (emacsvox-test--posting-sequence (car output)) 2)
                     '(stop save-object)))
      (let ((facts (emacsvox-aural-concrete-plan-facts (car (cadr output)))))
        (should (eq 'attachment (plist-get facts :message-part-kind))))
      (should-not (string-match-p "PrivateFolder" (prin1-to-string output)))
      (should (= 1 (emacsvox-message--attachment-count))))))

(ert-deftest emacsvox-posting-message-protects-attachment-names ()
  "Keep the attachment name visible and protect only marked words in records."
  (dolist (source '(file buffer))
    (with-temp-buffer
      (let ((message-auto-save-directory nil)) (message-mode))
      (insert "Subject: Attachment\n" mail-header-separator "\nBody.\n")
      (let* ((mml-attach-file-at-the-end nil)
             (name (concat "Green Book-" (propertize "PrivateName" 'secret t) ".txt"))
             (target (if (eq source 'file) (concat "folder/" name) name))
             (action (if (eq source 'file) #'mml-attach-file #'mml-attach-buffer))
             (output (emacsvox-test--posting-output
                      (lambda ()
                        (let ((inhibit-modification-hooks (eq source 'file)))
                          (funcall-interactively action target "text/plain"
                                                 nil "attachment"))))))
        (should (= 1 (emacsvox-message--attachment-count)))
        (goto-char (point-min))
        (re-search-forward "^<#part ")
        (beginning-of-line)
        (let* ((tag (save-excursion (with-syntax-table mml-syntax-table (mml-read-tag))))
               (key (if (eq source 'file) 'filename 'buffer))
               (line (emacsvox-test--posting-output #'emacsvox-speak-line)))
          (should (equal target (alist-get key (cdr tag))))
          (should (string-match-p "Attached" (car output)))
          (should (string-match-p "text/plain" (car line)))
          (dolist (report (list output line))
            (emacsvox-test--check-live-only report "PrivateName")
            (should (string-search "Green Book" (prin1-to-string (cdr report))))))))))

(ert-deftest emacsvox-posting-message-protects-offscreen-attachment-notices ()
  "Check the extra Message echo when the inserted tag is below the window."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let ((message-auto-save-directory nil)) (message-mode))
      (insert "Subject: Attachment\n" mail-header-separator "\n"
              (make-string (+ 10 (window-body-height)) ?\n))
      (goto-char (point-min))
      (set-window-start nil (point))
      (redisplay t)
      (let* ((name (propertize "PrivateName.txt" 'eww-form
                               '(:type "password" :value "PrivateName")))
             (start (with-current-buffer (messages-buffer) (copy-marker (point-max))))
             (result
              (emacsvox-test--posting-output
               (lambda ()
                 (let ((emacsvox-speak-messages t)
                       (tts-notify-process tts-speaker-process))
                   (mml-attach-file name "text/plain" nil "attachment"))))))
        (should (bobp))
        (should (string-match-p "end of the message" (car result)))
        (should-not (string-match-p "PrivateName" (prin1-to-string result)))
        (with-current-buffer (messages-buffer)
          (should-not (string-match-p "PrivateName"
                                      (buffer-substring start (point-max)))))))))

(ert-deftest emacsvox-posting-message-protects-optional-attachment-fields ()
  "A quoted tag value carries the original characters without printed properties."
  (with-temp-buffer
    (let ((message-auto-save-directory nil)) (message-mode))
    (insert "Subject: Attachment\n" mail-header-separator "\nBody.\n")
    (let* ((description (propertize "Private description filename=other" 'secret t))
           (filename (propertize "Private download.txt" 'secret t))
           (output (emacsvox-test--posting-output
                    (lambda ()
                      (mml-attach-buffer "Notes" "text/plain" description
                                         "attachment" filename)))))
      (should (string-match-p "Attached buffer Notes" (car output)))
      (goto-char (point-min))
      (re-search-forward "^<#part ")
      (beginning-of-line)
      (let ((tag (save-excursion (with-syntax-table mml-syntax-table (mml-read-tag))))
            (line (emacsvox-test--posting-output #'emacsvox-speak-line)))
        (should (equal description (alist-get 'description (cdr tag))))
        (should (equal filename (alist-get 'filename (cdr tag))))
        (should (string-match-p "Notes" (car line)))
        (should-not (string-match-p "Private" (prin1-to-string output)))
        (emacsvox-test--check-live-only line "Private")))))

(ert-deftest emacsvox-posting-message-inline-content-matches-the-draft-summary ()
  "The confirmation identifies an inline part, with the sound before its name."
  (dolist (action '(mml-attach-file mml-attach-buffer))
    (with-temp-buffer
      (let ((message-auto-save-directory nil)) (message-mode))
      (setq-local emacsvox-use-icons t)
      (insert "Subject: Test\n" mail-header-separator "\nBody.\n")
      (let* ((mml-attach-file-at-the-end nil)
             (result (emacsvox-test--posting-output
                      (lambda ()
                        (funcall-interactively action "example.txt" "text/plain"
                                               nil "inline"))))
             (plan (car (cadr result)))
             (facts (emacsvox-aural-concrete-plan-facts plan))
             (context (emacsvox-aural-concrete-plan-context plan)))
        (should (zerop (emacsvox-message--attachment-count)))
        (should (string-match-p "inline" (car result)))
        (should-not (string-match-p "Attached" (car result)))
        (should (equal (seq-take (emacsvox-test--posting-sequence (car result)) 2)
                       '(stop save-object)))
        (should (eq 'message (plist-get context :module)))
        (should (eq 'state-change (plist-get context :occasion)))
        (should (eq 'mime-part (plist-get facts :message-part-kind)))
        (should (memq 'operation-completed (plist-get facts :events)))))))

(ert-deftest emacsvox-posting-message-body-and-format-feedback-differ ()
  "The notification must not interrupt the movement or formatting cue."
  (skip-unless (display-graphic-p))
  (pcase-dolist
      (`(,command ,cue ,occasion ,label)
       '((message-goto-body large-movement navigation "Beginning of message body")
         (message-newline-and-reformat fill-object state-change "newline and reformat")))
    (dolist (echo '(t nil filtered))
      (with-temp-buffer
        (let ((message-auto-save-directory nil)) (message-mode))
        (insert "Subject: Draft\n" mail-header-separator "\nBody of the message.\n")
        (goto-char (point-min))
        (when (eq command 'message-newline-and-reformat) (search-forward "Body"))
        (setq-local emacsvox-use-icons t)
        (let* ((result
                (emacsvox-test--posting-output
                 (lambda ()
                   (let ((emacsvox-speak-messages echo)
                         (emacsvox-last-message nil)
                         (ems--message-filter (if (eq echo 'filtered) label "never-match"))
                         (tts-notify-process tts-speaker-process))
                     (call-interactively command)))))
               (items (emacsvox-test--posting-sequence (car result))))
          (if (not (eq echo t))
              (should (equal items (list cue)))
            (should (equal items (list 'stop cue 'key label)))
            (should (= 1 (length (nth 2 result))))
            (let* ((plan (car (last (cadr result))))
                   (facts (emacsvox-aural-concrete-plan-facts plan))
                   (context (emacsvox-aural-concrete-plan-context plan)))
              (should (eq 'body (plist-get facts :message-part-kind)))
              (should (eq 'message (plist-get context :module)))
              (should (eq occasion (plist-get context :occasion))))))))))

(ert-deftest emacsvox-posting-message-distinguishes-filing-from-delivery ()
  "Check the final words against the mail and copy handlers that actually ran."
  (dolist (case '(file group both declined resent recipient late-recipient))
    (ert-info ((symbol-name case))
      (with-temp-buffer
        (message-mode)
        (setq-local buffer-file-name nil message-kill-buffer-query nil
                    emacsvox-use-icons t)
        (insert "From: One <one@example.invalid>\n"
                (if (memq case '(declined resent recipient)) "To: two@example.invalid\n" "")
                (if (eq case 'group) "" "Fcc: FilingTest\n")
                (if (memq case '(group both)) "Gcc: test.group\n" "")
                "Subject: Test\n" mail-header-separator "\nBody\n")
        (let* (files delivery
               (message-fcc-handler-function (lambda (file)
                                               (push (file-name-nondirectory file) files)))
               (message-send-method-alist
                '((news message-news-p message-send-via-news)
                  (mail message-mail-p message-send-via-mail)))
               (message-send-news-function #'message-send-news)
               (message-send-mail-real-function (lambda () (setq delivery t)))
               (message-sent-message-via (when (memq case '(declined resent)) '(mail)))
               (message-allow-no-recipients 'always)
               (message-syntax-checks '((bogus-recipient . disabled)))
               (message-send-hook
                (when (eq case 'late-recipient)
                  (list (lambda () (goto-char (point-min)) (insert "To: two@example.invalid\n")))))
               (message-sent-hook nil) (message-send-actions nil)
               (message-confirm-send nil) (message-inhibit-ecomplete t)
               (message-this-is-news nil) (message-this-is-mail nil)
               (message-buffer-list nil) (message-send-rename-function #'ignore)
               (result
                (emacsvox-test--posting-output
                 (lambda ()
                   (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) (eq case 'resent)))
                             ((symbol-function 'message-multi-smtp-send-mail)
                              (lambda () (ert-fail "Unexpected mail transport")))
                             ((symbol-function 'message-send-news)
                              (lambda (&rest _) (ert-fail "Unexpected news transport"))))
                     (should (call-interactively #'message-send)))))))
          (should (equal files (unless (eq case 'group) '("FilingTest"))))
          (should (eq delivery (and (memq case '(recipient resent late-recipient)) t)))
          (let* ((sequence (emacsvox-test--posting-sequence (car result)))
                 (plan (car (last (cadr result))))
                 (facts (emacsvox-aural-concrete-plan-facts plan)))
            (should (equal (plist-get facts :events) '(operation-completed)))
            (should (eq (plist-get facts :mail-action-kind) (unless delivery 'save)))
            (should (equal (memq 'task-done sequence)
                           (if delivery '(task-done "Message sent")
                             '(task-done "Copy only." "No message sent"))))))))))

(ert-deftest emacsvox-posting-message-reviews-destinations-without-blind-addresses ()
  "Report Bcc presence and news destinations in the actual compose summary."
  (dolist (kind '(blind news both empty))
    (with-temp-buffer
      (message-mode)
      (setq-local buffer-file-name nil)
      (insert "From: Writer <writer@example.invalid>\n"
              (if (eq kind 'both) "To: Public <visible@example.invalid>\n" "")
              (if (memq kind '(blind both))
                  "Bcc: BlindOne <one@example.invalid>,\n BlindTwo <two@example.invalid>\n"
                "Bcc: \n")
              (if (memq kind '(news both))
                  (concat "Newsgroups: example.public,\n "
                          (propertize "example.private" 'secret t) "\n")
                "")
              "Subject: Draft\n" mail-header-separator "\nBody")
      (set-buffer-modified-p nil)
      (let* ((before (buffer-string))
             (position (point))
             (result (emacsvox-test--posting-output (key-binding (kbd "C-c C-f C-p"))))
             (wire (car result))
             (plans (emacsvox-aural-presentation-record-effective-plans
                     (car (nth 2 result))))
             (kinds (mapcar (lambda (plan)
                              (plist-get (emacsvox-aural-concrete-plan-facts plan) :field-kind))
                            plans)))
        (should (= position (point)))
        (should (equal-including-properties before (buffer-string)))
        (should-not (buffer-modified-p))
        (should-not (string-match-p "BlindOne\\|BlindTwo\\|one@\\|two@"
                                    (prin1-to-string result)))
        (if (memq kind '(blind both))
            (progn (should (string-search "B C C present" wire))
                   (should (memq 'bcc kinds)))
          (should-not (memq 'bcc kinds)))
        (if (memq kind '(news both))
            (progn (should (string-search "Newsgroups example.public" wire))
                   (emacsvox-test--check-live-only result "example.private")
                   (should (memq 'newsgroups kinds)))
          (should-not (memq 'newsgroups kinds)))
        (when (eq kind 'both) (should (string-search "visible@" wire)))
        (if (eq kind 'empty)
            (should (string-search "No primary recipients" wire))
          (should-not (string-search "No primary recipients" wire)))))))

(ert-deftest emacsvox-posting-message-goto-signature-reports-the-actual-landing ()
  "Distinguish an absent separator from a signature at the end of a draft."
  (dolist (suffix '("" "\n" "\n-- \nWriter" "\n-- \n" "\n==\nWriter"))
    (with-temp-buffer
      (message-mode)
      (setq-local buffer-file-name nil)
      (insert "Subject: Test\n" mail-header-separator "\nEnd of draft" suffix)
      (goto-char (point-min))
      (let* ((message-signature-separator (if (string-search "==" suffix) "^==$" "^-- $"))
             (present (> (length suffix) 1))
             (emacsvox-use-icons t)
             landed
             (result (emacsvox-test--posting-output
                      (lambda ()
                        (setq landed (call-interactively (key-binding (kbd "C-c C-i")))))))
             (items (emacsvox-test--posting-sequence (car result))))
        (should (eq (not (null landed)) present))
        (should (equal (seq-take items 2) '(stop large-movement)))
        (if present
            (progn
              (should-not (string-search "No signature" (car result)))
              (when (string-search "Writer" suffix)
                (should (looking-at-p "Writer"))
                (should (string-search "Writer" (car result)))))
          (should (eobp))
          (should (equal (string-join (nthcdr 2 items) " ")
                         "No signature. End of message"))
          (should-not (string-search "End of draft" (car result)))
          (let ((context (emacsvox-aural-concrete-plan-context (car (cadr result)))))
            (should (eq 'message (plist-get context :module)))
            (should (eq 'navigation (plist-get context :occasion)))))
        (should (string-empty-p
                 (car (emacsvox-test--posting-output #'message-goto-signature))))))))

(ert-deftest emacsvox-posting-message-folded-field-jump-reads-label-and-current-line ()
  "Identify the field without repeating other recipients or recording a marked word."
  (with-temp-buffer
    (message-mode)
    (setq-local buffer-file-name nil)
    (insert "To: First,\n   Final\nCc: Another,\n\tLast "
            (propertize "PrivateAddress" 'secret t)
            "\nSubject: Simple\n" mail-header-separator "\nBody")
    (font-lock-ensure)
    (set-buffer-modified-p nil)
    (let ((emacsvox-use-icons t))
      (pcase-dolist
          (`(,command ,label ,value)
           '((message-goto-to "To:" "Final")
             (message-goto-cc "Cc:" "Last")
             (message-goto-subject "Subject:" "Simple")))
        (let* ((result (emacsvox-test--posting-output
                        (lambda () (call-interactively command))))
               (sequence (emacsvox-test--posting-sequence (car result)))
               (text (string-join (nthcdr 2 sequence) " ")))
          (should (eolp))
          (should-not (buffer-modified-p))
          (should (equal (seq-take sequence 2) '(stop large-movement)))
          (should (string-prefix-p label text))
          (should-not (string-search label text (length label)))
          (should (string-search value text))
          (should-not (string-match-p "Another\\|First" (prin1-to-string result)))
          (if (eq command 'message-goto-cc)
              (emacsvox-test--check-live-only result "PrivateAddress")
            (should-not (string-search "PrivateAddress" (prin1-to-string result)))))))))

(ert-deftest emacsvox-posting-message-custom-sender-with-copies ()
  "Claim delivery with Fcc or Gcc only if the sender recorded it."
  (dolist (case '(file group custom confirmed mail-only))
    (ert-info ((symbol-name case))
      (with-temp-buffer
        (message-mode)
        (setq-local buffer-file-name nil message-kill-buffer-query nil
                    emacsvox-use-icons t)
        (insert "From: One <one@example.invalid>\n"
                (if (memq case '(file group)) "" "To: two@example.invalid\n")
                (pcase case
                  ('group "Gcc: test.group\n")
                  ('mail-only "")
                  (_ "Fcc: FilingTest\n"))
                "Subject: Test\n" mail-header-separator "\nBody\n")
        (let* (files calls
               (message-fcc-handler-function
                (lambda (file) (push (file-name-nondirectory file) files)))
               (message-send-method-alist
                (list (list 'custom #'message-mail-p
                            (lambda (arg)
                              (push arg calls)
                              (when (eq case 'confirmed)
                                (push 'custom message-sent-message-via))
                              t))))
               (message-sent-message-via nil)
               (message-allow-no-recipients 'always)
               (message-syntax-checks '((bogus-recipient . disabled)))
               (message-send-hook nil) (message-sent-hook nil)
               (message-send-actions nil) (message-confirm-send nil)
               (message-this-is-mail nil) (message-inhibit-ecomplete t)
               (message-buffer-list nil) (message-send-rename-function #'ignore)
               (result (emacsvox-test--posting-output
                        (lambda () (should (funcall-interactively #'message-send '(4))))))
               (plan (car (last (cadr result))))
               (facts (emacsvox-aural-concrete-plan-facts plan)))
          (should (equal files (unless (memq case '(group mail-only)) '("FilingTest"))))
          (should (equal calls (unless (memq case '(file group)) '((4)))))
          (should (equal (emacsvox-test--posting-sequence (car result))
                         (list 'stop 'progress "Sending message" 'stop 'task-done
                               (if (memq case '(confirmed mail-only))
                                   "Message sent" "Processing complete"))))
          (should (equal (plist-get facts :events) '(operation-completed)))
          (should-not (plist-get facts :mail-action-kind)))))))

(ert-deftest emacsvox-posting-message-selected-quotation-preserves-its-depth ()
  "Read highlighted quotations in their own voices and keep inline emphasis."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (message-mode)
      (insert "Subject: Test\n" mail-header-separator "\n")
      (let ((start (point)) (transient-mark-mode t))
        (insert "> First link words\n>> Second PrivateValue\nMy reply")
        (font-lock-ensure)
        (goto-char start)
        (search-forward "link")
        (put-text-property (match-beginning 0) (point) 'face 'link)
        (search-forward "PrivateValue")
        (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)
        (set-buffer-modified-p nil)
        (goto-char start)
        (set-mark (point-max))
        (activate-mark)
        (redisplay t)
        (should (eq (get-char-property (point) 'face) 'region))
        (dolist (enabled '(t nil))
          (let* ((voice-lock-mode enabled)
                 (result (emacsvox-test--posting-output
                          (lambda () (call-interactively #'emacsvox-speak-region))))
                 (runs (cl-loop for record in (nth 2 result)
                                append (emacsvox-aural-presentation-record-runs record))))
            (emacsvox-test--check-live-only result "PrivateValue")
            (dolist (step `(("First" 1 bolden-medium) ("words" 1 bolden-medium)
                            ("link" 1 ,(if enabled 'link 'bolden-medium))
                            ("Second" 2 lighten)
                            ("My reply" nil ,(if enabled 'brighten 'default))))
              (ert-info ((format "Voice Lock %S, %s" enabled (car step)))
                (let* ((run (cl-find-if (lambda (row) (string-search (car step) (cadr row)))
                                        runs))
                       (plan (car (should run)))
                       (content (emacsvox-aural-concrete-plan-content plan))
                       (facts (emacsvox-aural-concrete-plan-facts plan)))
                  (should (eq (plist-get facts :level) (cadr step)))
                  (should (eq (emacsvox-aural-concrete-content-voice-request content)
                              (nth 2 step))))))))
        (let ((voice-lock-mode t)
              (emacsvox-aural-suppressed-personalities (make-hash-table :test #'equal)))
          (puthash (tts-get-voice-for-face 'region) t emacsvox-aural-suppressed-personalities)
          (let ((output (car (emacsvox-test--posting-output
                              (lambda () (call-interactively #'emacsvox-speak-region))))))
            (should-not (string-match-p (rx (or "First" "link" "Second" "My reply")) output))))
        (should mark-active)
        (should-not (buffer-modified-p))))))

(ert-deftest emacsvox-posting-message-subject-preserves-headers-and-marks ()
  "A replacement covers the entire folded Subject and retains both values."
  (skip-unless (display-graphic-p))
  (dolist (break '(" " "\n   " "\n\t " "\nSubject: "))
    (save-window-excursion
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (message-mode)
        (setq-local buffer-file-name nil message-kill-buffer-query nil voice-lock-mode t)
        (insert "To: team@example.invalid\nSubject: Re: " (propertize "Pears" 'secret t)
                break (propertize "Mute" 'personality 'inaudible) " subject\n"
                "Cc: other@example.invalid\n" mail-header-separator "\nHello\n")
        (let* ((original (buffer-string))
               (repeated (equal break "\nSubject: "))
               (select-enable-clipboard nil) (select-enable-primary nil)
               (interprogram-cut-function nil) (interprogram-paste-function nil)
               (kill-ring (list (concat (propertize "Peach" 'secret t) " New "
                                        (propertize "Still" 'personality 'inaudible))))
               (kill-ring-yank-pointer kill-ring)
               (minibuffer-history nil) (unread-command-events '(25 13)))
          (set-buffer-modified-p nil)
          (buffer-enable-undo)
          (let ((out (emacsvox-test--command-output #'message-change-subject)))
            (should (string-search "modified-object" (car out)))
            (dolist (speech (list out (emacsvox-test--command-output
                                       #'emacsvox-message-speak-compose-status)))
              (emacsvox-test--check-live-only speech "Peach")
              (emacsvox-test--check-live-only speech "Pears")
              (should-not (string-search "Mute" (car speech)))
              (should-not (string-search "Still" (car speech)))))
          (should-not (string-search "Peach" (emacsvox-aural--feedback-copy
                                               (car minibuffer-history))))
          (should (equal (buffer-string)
                         (concat "To: team@example.invalid\n"
                                 "Subject: Peach New Still (was: Pears"
                                 (if repeated ", " " ") "Mute subject)\n"
                                 (when repeated "Subject: Mute subject\n")
                                 "Cc: other@example.invalid\n" mail-header-separator "\nHello\n")))
          (undo-boundary)
          (undo 1)
          (should (equal original (buffer-string))))))))

(ert-deftest emacsvox-posting-message-declined-subject-leaves-a-folded-field-alone ()
  "Keep the continuation line and skip edit feedback on unchanged or empty input."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (message-mode)
      (setq-local buffer-file-name nil message-kill-buffer-query nil)
      (insert "Subject: Old\n  title\n" mail-header-separator "\nBody\n")
      (set-buffer-modified-p nil)
      (let ((original (buffer-string)) (minibuffer-history nil))
        (dolist (answer '("Old title" "" "   "))
          (let* ((unread-command-events (append answer '(13)))
                 (out (emacsvox-test--command-output #'message-change-subject)))
            (should-not (string-search "modified-object" (car out)))
            (should (equal original (buffer-string)))))
        (let ((unread-command-events '(7)))
          (should (eq 'cancel
                      (condition-case nil
                          (emacsvox-test--command-output #'message-change-subject)
                        (quit 'cancel))))
          (should (equal original (buffer-string))))))))

(ert-deftest emacsvox-posting-message-folded-to-replacement ()
  "Moving copies to To must not leave earlier recipients or expose a blind copy."
  (dolist (header '("Cc" "Bcc" nil))
    (dolist (first '(t nil))
      (with-temp-buffer
        (message-mode)
        (setq-local buffer-file-name nil message-kill-buffer-query nil voice-lock-mode t)
        (let ((copy (when header
                      (concat header ": " (propertize "Peach" 'secret t) " "
                              (propertize "Mute" 'personality 'inaudible)
                              " <copy@example.invalid>,\n  extra@example.invalid\n"))))
          (when (and copy first) (insert copy))
          (insert "To: earlier@example.invalid,\n  middle@example.invalid,\n  last@example.invalid\n")
          (when (and copy (not first)) (insert copy)))
        (insert "Subject: Example\n" mail-header-separator "\nBody\n")
        (set-buffer-modified-p nil)
        (buffer-enable-undo)
        (let* ((original (buffer-string))
               (wire (car (emacsvox-test--command-output #'message-reduce-to-to-cc))))
          (if (not header)
              (progn (should (equal original (buffer-string)))
                     (should-not (string-search "modified-object" wire)))
            (should (string-search "modified-object" wire))
            (should (string-search (if (equal header "Cc") "C C addresses" "B C C addresses")
                                   wire))
            (should-not (string-search "copy@example.invalid" wire))
            (should (equal (buffer-string)
                           (concat "To: Peach Mute <copy@example.invalid>, extra@example.invalid\n"
                                   "Subject: Example\n" mail-header-separator "\nBody\n")))
            (let ((out (emacsvox-test--command-output #'emacsvox-message-speak-compose-status)))
              (emacsvox-test--check-live-only out "Peach")
              (should-not (string-search "Mute" (car out))))
            (undo-boundary)
            (undo 1)
            (should (equal original (buffer-string)))))))))

(ert-deftest emacsvox-posting-message-list-only-ignores-forwarded-headers ()
  "A list address in the body must neither become a recipient nor disappear."
  (dolist (in-headers '(nil t))
    (with-temp-buffer
      (message-mode)
      (setq-local buffer-file-name nil message-kill-buffer-query nil)
      (let ((message-subscribed-address-file nil)
            (message-subscribed-addresses nil)
            (message-subscribed-address-functions nil)
            (message-subscribed-regexps '("@list\\.invalid"))
            (note "Forwarded note\nTo: quoted@list.invalid\nCc: other@example.invalid\nText\n"))
        (insert "To: person@example.invalid\nCc: "
                (if in-headers (propertize "team@list.invalid" 'secret t) "copy@example.invalid")
                "\nSubject: Test\n" mail-header-separator "\n" note)
        (let* ((before (buffer-string))
               (out (emacsvox-test--command-output #'message-to-list-only)))
          (should (eobp))
          (should (string-suffix-p note (buffer-string)))
          (should-not (string-search "quoted" (car out)))
          (if in-headers
              (progn
                (should (equal (message-field-value "To") "team@list.invalid"))
                (should-not (message-field-value "Cc"))
                (should (string-search "modified-object" (car out)))
                (emacsvox-test--check-live-only out "team@list.invalid")
                (emacsvox-test--check-live-only
                 (emacsvox-test--command-output #'emacsvox-message-speak-compose-status)
                 "team@list.invalid"))
            (should (equal before (buffer-string)))
            (should-not (string-search "modified-object" (car out)))))))))

(ert-deftest emacsvox-posting-message-reply-addresses-keep-source-marks ()
  "A protected name in the parent remains protected in the draft and on review."
  (dolist (command '(message-insert-to message-insert-wide-reply
                     message-widen-reply message-insert-newsgroups))
    (ert-info ((symbol-name command))
      (with-temp-buffer
        (insert "From: " (propertize "Peach" 'secret t) " "
                (propertize "Mute" 'personality 'inaudible) " <author@example.invalid>\n"
                "To: list@example.invalid\nNewsgroups: " (propertize "Peach" 'secret t)
                ".group\nSubject: Parent\n\nOriginal body\n")
        (let ((parent (current-buffer)))
          (with-temp-buffer
            (message-mode)
            (setq-local buffer-file-name nil message-kill-buffer-query nil
                        voice-lock-mode t message-reply-buffer parent)
            (insert "To: other@example.invalid\nSubject: Draft\n" mail-header-separator
                    "\nForwarded note\nTo: Peach Mute <author@example.invalid>\n"
                    "Newsgroups: Peach.group\n")
            (let ((message-dont-reply-to-names nil)
                  (message-use-mail-followup-to nil))
              (let ((out (emacsvox-test--command-output command)))
                (should (string-search "modified-object" (car out)))
                (should (= 1 (length (nth 1 out))))
                (emacsvox-test--check-live-only out "Peach")
                (should-not (string-search "Mute" (car out))))
              (let ((review (emacsvox-test--command-output
                             #'emacsvox-message-speak-compose-status)))
                (emacsvox-test--check-live-only review "Peach")
                (should-not (string-search "Mute" (car review))))
              (unless (eq command 'message-insert-newsgroups)
                (let* ((emacsvox-speak-messages t) (inhibit-message nil)
                       (again (emacsvox-test--command-output command)))
                  (should-not (string-search "modified-object" (car again)))
                  (should-not (string-search "Peach" (prin1-to-string (cdr again)))))))))))))

(ert-deftest emacsvox-posting-message-skipped-reply-keeps-point ()
  "A missing group or a request to omit copies leaves the draft alone."
  (with-temp-buffer
    (insert "Mail-Copies-To: never\nFrom: author@example.invalid\n\nBody\n")
    (let ((parent (current-buffer)))
      (with-temp-buffer
        (message-mode)
        (setq-local buffer-file-name nil message-kill-buffer-query nil
                    message-reply-buffer parent)
        (insert "Subject: Reply\n" mail-header-separator "\nBody\n")
        (let* ((before (buffer-string)) (start (point))
               (wire (car (emacsvox-test--command-output #'message-insert-to))))
          (should-not (string-search "modified-object" wire))
          (should-not (string-search "large-movement" wire))
          (should (= start (point)))
          (should-error (emacsvox-test--command-output #'message-insert-newsgroups))
          (should (= start (point)))
          (should (equal before (buffer-string))))))))

(ert-deftest emacsvox-posting-message-header-changes-only ()
  "Read the new importance or delivery preference when the field changes."
  (with-temp-buffer
    (message-mode)
    (setq-local buffer-file-name nil message-kill-buffer-query nil
                user-mail-address "author@example.invalid")
    (insert "From: " (propertize "Oranges" 'secret t) " <author@example.invalid>\n"
            "To: " (propertize "Plums" 'secret t) " <team@example.invalid>\n"
            "Subject: Test\n" mail-header-separator "\nBody\n")
    (dolist (word '("high" "low" "normal"))
      (let ((wire (car (emacsvox-test--command-output #'message-insert-or-toggle-importance))))
        (should (string-search (concat "Importance " word) wire))
        (should (string-search "modified-object" wire))))
    (dolist (cmd '(message-insert-importance-low message-insert-importance-high))
      (should (string-search "modified-object" (car (emacsvox-test--command-output cmd))))
      (should-not (string-search "modified-object" (car (emacsvox-test--command-output cmd)))))
    (pcase-dolist (`(,command ,word)
                   '((message-insert-disposition-notification-to "Oranges")
                     (message-generate-unsubscribed-mail-followup-to "Plums")))
      (emacsvox-test--check-live-only (emacsvox-test--command-output command) word)
      (should-not (string-search "modified-object"
                                 (car (emacsvox-test--command-output command)))))))

(ert-deftest emacsvox-posting-message-end-and-start-of-headers ()
  "Both jumps report the destination once, including from a narrowed body."
  (with-temp-buffer
    (message-mode)
    (setq-local buffer-file-name nil message-kill-buffer-query nil)
    (insert "Subject: " (propertize "Oranges" 'secret t) "\n"
            mail-header-separator "\nA reply\n")
    (let ((wire (car (emacsvox-test--command-output #'message-goto-eoh))))
      (should (looking-at-p (regexp-quote mail-header-separator)))
      (should (string-search "large-movement" wire)))
    (narrow-to-region (point) (point-max))
    (let ((out (emacsvox-test--command-output #'message-widen-and-recenter)))
      (should (= (point) 1))
      (should (string-search "large-movement" (car out)))
      (emacsvox-test--check-live-only out "Oranges"))))

(ert-deftest emacsvox-posting-message-fill-and-sort-once ()
  "Only an actual change should trigger sorting or filling feedback."
  (pcase-dolist (`(,cmd ,cue)
                 '((message-sort-headers "task-done")
                   (message-fill-paragraph "fill-object")
                   (fill-paragraph "fill-object")
                   (message-fill-yanked-message "fill-object")))
    (ert-info ((symbol-name cmd))
      (with-temp-buffer
        (message-mode)
        (setq-local buffer-file-name nil message-kill-buffer-query nil fill-column 25)
        (insert "Subject: Reply\nFrom: Author <author@example.invalid>\n"
                mail-header-separator "\n> one two three four\n> five six\n")
        (goto-char (point-min))
        (search-forward "one ")
        (let ((before (buffer-string))
              (first (emacsvox-test--command-output cmd)))
          (should-not (equal before (buffer-string)))
          (should (string-search cue (car first)))
          (should (= 1 (length (nth 1 first)))))
        (let ((before (buffer-string))
              (again (emacsvox-test--command-output cmd)))
          (should (equal before (buffer-string)))
          (should-not (string-search cue (car again))))))))

(ert-deftest emacsvox-posting-message-edit-feedback ()
  "Use the normal edit cues for draft cuts, marked text and line breaks."
  (pcase-dolist (`(,cmd ,start ,cue)
                 '((message-kill-address "To: " "delete-object")
                   (message-kill-to-signature "Hello " "delete-object")
                   (message-elide-region "Hello " "delete-object")
                   (message-mark-inserted-region "Hello " "modified-object")
                   (message-split-line "> One " "open-object")))
    (ert-info ((symbol-name cmd))
      (with-temp-buffer
        (message-mode)
        (setq-local buffer-file-name nil message-kill-buffer-query nil)
        (insert "To: " (propertize "Pears" 'secret t) " <pear@example.invalid>,\n"
                "   two@example.invalid\nSubject: Reply\n"
                mail-header-separator "\nHello world\n> One two\n\n-- \nWriter\n")
        (goto-char (point-min))
        (search-forward start)
        (when (memq cmd '(message-elide-region message-mark-inserted-region))
          (set-mark (point))
          (search-forward "One"))
        (let* ((interprogram-cut-function nil) (kill-ring nil)
               (before (buffer-string))
               (out (emacsvox-test--command-output cmd)))
          (should-not (equal before (buffer-string)))
          (should (string-search cue (car out)))
          (should (= 1 (length (nth 1 out))))
          (should-not (string-search "Pears" (prin1-to-string (cdr out))))
          (when (eq cmd 'message-kill-address)
            (should (equal (message-field-value "To") "two@example.invalid")))
          (should (string-suffix-p "-- \nWriter\n" (buffer-string))))))))

(ert-deftest emacsvox-posting-message-reviews-actual-expiry ()
  "Read the whole Expires field, including any date already in the draft."
  (with-temp-buffer
    (message-mode)
    (setq-local buffer-file-name nil message-kill-buffer-query nil)
    (insert "Expires: " (propertize "Earlier" 'secret t) "\nSubject: Reply\n"
            mail-header-separator "\nText\n")
    (let ((out (emacsvox-test--command-output #'message-insert-expires 3)))
      (should (string-search "modified-object" (car out)))
      (should (string-search "Expires" (car out)))
      (should (string-match-p "[0-9]\\{4\\}" (car out)))
      (when (string-search "Earlier" (message-field-value "Expires"))
        (emacsvox-test--check-live-only out "Earlier")))))

(ert-deftest emacsvox-posting-message-quotation-keeps-source-marks ()
  "Read attribution and quotation with the sender and body's speech marks."
  (dolist (format '(message-insert-citation-line message-insert-formatted-citation-line))
    (ert-info ((symbol-name format))
      (with-temp-buffer
        (insert "From: " (propertize "Peach" 'secret t) " "
                (propertize "Mute" 'personality 'inaudible) " <author@example.invalid>\n"
                "Date: Thu, 1 Jan 2026 12:00:00 +0000\nSubject: Parent\n\n"
                (propertize "Plums" 'secret t) " and "
                (propertize "Quiet" 'personality 'inaudible) " here.\n")
        (let ((parent (current-buffer)))
          (with-temp-buffer
            (message-mode)
            (setq-local buffer-file-name nil message-kill-buffer-query nil voice-lock-mode t
                        message-reply-buffer parent message-citation-line-function format
                        message-citation-line-format "On %Y, %N wrote:"
                        message-cite-function #'message-cite-original-without-signature)
            (insert "Subject: Reply\n" mail-header-separator "\nMy draft\n")
            (message-goto-body)
            (let ((out (emacsvox-test--command-output #'message-yank-original)))
              (should (string-search "yank-object" (car out)))
              (should (= (length (nth 1 out)) 1)))
            (message-goto-body)
            (pcase-dolist (`(,word ,silent) '(("Peach" "Mute") ("Plums" "Quiet")))
              (search-forward word)
              (beginning-of-line)
              (let ((out (emacsvox-test--command-output #'emacsvox-speak-line)))
                (emacsvox-test--check-live-only out word)
                (should-not (string-search silent (car out)))))))))))

(ert-deftest emacsvox-posting-message-citation-failure-and-undo ()
  "Keep the reply above the quotation after a failed hook or a single undo."
  (with-temp-buffer
    (insert "From: Writer <sender@example.invalid>\nSubject: Hello\n\nAn old message.\n")
    (let ((parent (current-buffer)))
      (with-temp-buffer
        (message-mode)
        (setq-local buffer-file-name nil message-kill-buffer-query nil
                    message-reply-buffer parent message-cite-reply-position 'above)
        (insert "Subject: Reply\n" mail-header-separator "\nMy draft\nMore text.\n")
        (message-goto-body)
        (set-mark (point-max))
        (buffer-enable-undo)
        (set-buffer-modified-p nil)
        (let ((before (buffer-string)) (start (point)) (end (mark)))
          (let ((message-cite-function nil))
            (should-not (string-search "yank-object"
                                       (car (emacsvox-test--command-output
                                             #'message-yank-original)))))
          (let ((message-cite-function (lambda () (error "Failed to quote"))))
            (should-error (emacsvox-test--command-output #'message-yank-original))
            (should (equal before (buffer-string)))
            (should-not (buffer-modified-p))
            (should (= start (point)))
            (should (= end (mark))))
          (let ((message-cite-function #'message-cite-original-without-signature))
            (emacsvox-test--command-output #'message-yank-original)
            (should (string-search "An old message" (buffer-string)))
            (should (string-search "My draft" (buffer-string)))
            (undo-boundary)
            (let ((last-command nil)) (undo 1))
            (should (equal before (buffer-string)))))))))

(ert-deftest emacsvox-posting-message-yank-buffer-once ()
  "Quoting a selected buffer also gives a single insertion cue."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (with-temp-buffer
      (rename-buffer "example-parent-for-insertion" t)
      (insert "From: Writer <writer@example.invalid>\nSubject: Test\n\nA quoted note.\n")
      (let ((name (buffer-name)))
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (message-mode)
          (setq-local buffer-file-name nil message-kill-buffer-query nil)
          (insert "Subject: Reply\n" mail-header-separator "\nMy reply\n")
          (message-goto-body)
          (let* ((unread-command-events (append name '(13)))
                 (out (emacsvox-test--command-output #'message-yank-buffer)))
            (should (string-search "A quoted note" (buffer-string)))
            (should (= 1 (cl-count 'yank-object
                                   (emacsvox-test--posting-sequence (car out)))))))))))

(ert-deftest emacsvox-posting-message-archive-prompt-protects-the-next-draft ()
  "Keep a protected reason in this draft and keep ordinary defaults reusable."
  (skip-unless (display-graphic-p))
  (dolist (protected '(t nil))
    (let ((message-archive-note "Regular")
          (minibuffer-history nil)
          (select-enable-clipboard nil) (select-enable-primary nil)
          (interprogram-cut-function nil) (interprogram-paste-function nil)
          (kill-ring (list (if protected
                               (concat (propertize "Peach" 'secret t) " "
                                       (propertize "Mute" 'personality 'inaudible) " ")
                             "General "))))
      (dolist (first '(t nil))
        (save-window-excursion
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (message-mode)
            (setq-local buffer-file-name nil message-kill-buffer-query nil voice-lock-mode t)
            (insert "Subject: Test\n" mail-header-separator "\nMy draft\n")
            (let* ((kill-ring-yank-pointer kill-ring)
                   (unread-command-events (when first '(1 25 13)))
                   (out (emacsvox-test--command-output
                         #'message-add-archive-header (when first '(4)))))
              (should (string-search "modified-object" (car out)))
              (should (string-search "X-No-Archive Yes" (car out)))
              (should (equal (message-field-value "X-No-Archive") "Yes"))
              (should-not (string-search "Peach" (prin1-to-string (cdr out)))))
            (goto-char (point-min))
            (cond
             ((not protected) (should (search-forward "General Regular" nil t)))
             (first
              (should-not (string-search "Peach"
                                         (emacsvox-aural--feedback-copy (car minibuffer-history))))
              (search-forward "Peach")
              (beginning-of-line)
              (let ((line (emacsvox-test--command-output #'emacsvox-speak-line)))
                (emacsvox-test--check-live-only line "Peach")
                (should-not (string-search "Mute" (car line)))))
             (t
              (should (search-forward "Regular" nil t))
              (should-not (string-search "Peach" (buffer-string)))))))))))

(ert-deftest emacsvox-posting-message-archive-uses-the-existing-header ()
  "An inserted note does not override a conflicting header."
  (with-temp-buffer
    (message-mode)
    (setq-local buffer-file-name nil message-kill-buffer-query nil)
    (insert "Subject: Reply\nX-No-Archive: No\n" mail-header-separator "\nDraft\n")
    (let* ((message-archive-note "An explanation")
           (out (emacsvox-test--command-output #'message-add-archive-header)))
      (should (string-search "X-No-Archive No" (car out)))
      (should-not (string-search "X-No-Archive Yes" (car out)))
      (let ((message-archive-note nil))
        (should-not (string-search "modified-object"
                                   (car (emacsvox-test--command-output
                                         #'message-add-archive-header)))))
      (let ((message-archive-header "Invalid") (before (buffer-string)))
        (should-error (emacsvox-test--command-output #'message-add-archive-header))
        (should (equal before (buffer-string)))))))

(ert-deftest emacsvox-posting-message-rename-keeps-the-recipient-private ()
  "Protect recipient names in the prompt, mode line and later draft feedback."
  (skip-unless (display-graphic-p))
  (dolist (prompt '(nil t))
    (save-window-excursion
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (message-mode)
        (setq-local buffer-file-name nil message-kill-buffer-query nil voice-lock-mode t)
        (insert "To: " (propertize "Pears" 'secret t) " <writer@example.invalid>\n"
                "Subject: Test\n" mail-header-separator "\nDraft\n")
        (let* ((select-enable-clipboard nil) (select-enable-primary nil)
               (interprogram-cut-function nil) (interprogram-paste-function nil)
               (kill-ring (list (concat (propertize "Plums" 'secret t) " ")))
               (kill-ring-yank-pointer kill-ring) (minibuffer-history nil)
               (unread-command-events (and prompt '(1 25 13)))
               (rename (emacsvox-test--command-output #'message-rename-buffer
                                                      (and prompt '(4)))))
          (dolist (out (list rename (emacsvox-test--command-output #'emacsvox-speak-mode-line)))
            (emacsvox-test--check-live-only out "Pears")
            (when prompt (emacsvox-test--check-live-only out "Plums")))
          (should-not (string-search "Pears" (emacsvox-aural--feedback-buffer-name)))
          (unless prompt
            (should-not (nth 1 (emacsvox-test--command-output #'message-rename-buffer)))))))))

(ert-deftest emacsvox-posting-message-query-can-keep-a-draft ()
  "Do not run close actions or forget the draft file when a query says no."
  (save-window-excursion
    ;; An ordinary buffer is needed because temporary buffers suppress kill hooks.
    (let ((draft (generate-new-buffer "example-draft"))
          (file (make-temp-name (expand-file-name "example-draft" temporary-file-directory)))
          calls closed)
      (unwind-protect
          (progn
            (switch-to-buffer draft)
            (message-mode)
            (setq-local buffer-file-name file buffer-auto-save-file-name nil
                        message-kill-buffer-query nil
                        message-kill-actions (list (lambda () (setq closed t)))
                        kill-buffer-query-functions (list (lambda () (push 'query calls) nil)))
            (insert "Subject: Test\n" mail-header-separator "\nUnsaved draft.\n")
            (let ((wire (car (emacsvox-test--command-output #'message-kill-buffer))))
              (should-not (string-search "close-object" wire))
              (should (eq (current-buffer) draft))
              (should (equal buffer-file-name file))
              (should (equal calls '(query)))
              (should-not closed))
            (setq-local kill-buffer-query-functions (list (lambda () (push 'allowed calls) t)))
            (let ((wire (car (emacsvox-test--command-output #'message-kill-buffer))))
              (should-not (buffer-live-p draft))
              (should closed)
              (should (equal calls '(allowed query)))
              (should (string-search "close-object" wire))))
        (when (buffer-live-p draft)
          (with-current-buffer draft
            (setq-local buffer-file-name nil kill-buffer-query-functions nil))
          (kill-buffer draft))))))

(ert-deftest emacsvox-posting-message-postpone-reviews-destination ()
  "A confirmed write before postponement reports the new buffer and save cue."
  (save-window-excursion
    (let* ((dir (make-temp-file "postpone" t))
           (file (expand-file-name "draft" dir)))
      (unwind-protect
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (message-mode)
            (setq-local buffer-file-name file message-kill-buffer-query nil
                        buffer-auto-save-file-name nil
                        message-postpone-actions nil message-return-action nil)
            (insert "Subject: Postpone\n" mail-header-separator "\nA draft.\n")
            (let ((draft (current-buffer))
                  (wire (car (emacsvox-test--command-output #'message-dont-send))))
              (should-not (eq (window-buffer) draft))
              (should (string-search "save-object" wire))
              (should-not (string-search "sent" wire))
              (with-temp-buffer
                (insert-file-contents file)
                (should (string-search "A draft." (buffer-string))))))
        (delete-directory dir t)))))

(ert-deftest emacsvox-posting-message-generated-titles-and-copied-headers ()
  "Retain masks before the first announcement and on later title and field review."
  (ert-with-temp-directory directory
    (let* ((mail-user-agent 'message-user-agent)
           (message-setup-hook nil) (message-default-mail-headers nil)
           (message-directory directory) (message-auto-save-directory nil)
           (message-signature nil) (message-default-headers nil)
           (message-dont-reply-to-names nil) (message-generate-new-buffers 'unsent)
           (user-mail-address "reader@example.invalid") (user-full-name "Test Reader")
           (author (concat (propertize "Peach" 'secret t) " "
                           (propertize "Mute" 'personality 'inaudible)
                           " <author@example.invalid>"))
           (subject (concat "Re: " (propertize "Pears" 'secret t) " subject"))
           (new (lambda () (interactive) (message-mail author subject))))
      (dolist (cmd (list new 'message-reply 'message-wide-reply 'message-followup 'message-forward))
        (ert-info ((if (eq cmd new) "New draft" (symbol-name cmd)))
          (save-window-excursion
            (with-temp-buffer
              (switch-to-buffer (current-buffer))
              (insert "From: " author "\nTo: " (propertize "Plum" 'secret t)
                      " <team@example.invalid>\nNewsgroups: " (propertize "Tart" 'secret t)
                      ".group\nSubject: " subject "\n\nBody\n")
              (let ((existing (buffer-list)))
                (unwind-protect
                    (let ((out (emacsvox-test--command-output cmd)))
                      (should (derived-mode-p 'message-mode))
                      (should-not (memq (current-buffer) existing))
                      (setq-local voice-lock-mode t)
                      (dolist (word '("Pears" "Peach" "Plum" "Tart"))
                        (should-not (string-search word (prin1-to-string (cdr out)))))
                      (unless (eq cmd 'message-forward)
                        (let ((title (emacsvox-test--command-output #'emacsvox-speak-mode-line)))
                          (emacsvox-test--check-live-only title "Peach")
                          (should-not (string-search "Mute" (car title)))))
                      (let ((summary (emacsvox-test--command-output
                                      #'emacsvox-message-speak-compose-status)))
                        (emacsvox-test--check-live-only summary "Pears")
                        (should-not (string-search "Mute" (car summary)))
                        (when (memq cmd '(message-wide-reply message-reply))
                          (emacsvox-test--check-live-only summary "Peach"))
                        (when (eq cmd 'message-wide-reply)
                          (emacsvox-test--check-live-only summary "Plum"))
                        (when (eq cmd 'message-followup)
                          (emacsvox-test--check-live-only summary "Tart"))))
                  (when (and (derived-mode-p 'message-mode)
                             (not (memq (current-buffer) existing)))
                    (setq-local buffer-file-name nil message-kill-buffer-query nil)
                    (set-buffer-modified-p nil)
                    (kill-buffer (current-buffer))))))))))))

(ert-deftest emacsvox-posting-message-deleting-outside-keeps-text-and-headers ()
  "Cancel a cut into the selection or a header and warn once without reading either."
  (dolist (target '("Recipient" "Subject" "Start" "Second" "Near" "Writer"))
    (dolist (reverse '(nil t))
      (ert-info ((format "Keep %s, reverse %s" target reverse))
        (with-temp-buffer
          (message-mode)
          (setq-local buffer-file-name nil message-kill-buffer-query nil)
          (insert "To: Recipient <to@example.invalid>\nSubject: Test\n"
                  mail-header-separator "\nStart here\nSecond line\n> Near the end\n-- \nWriter\n")
          (goto-char (point-min))
          (search-forward target)
          (put-text-property (match-beginning 0) (point) 'secret t)
          (set-mark (match-beginning 0))
          (when reverse (exchange-point-and-mark))
          (activate-mark)
          (set-buffer-modified-p nil)
          (let* ((before (buffer-string)) (where (point)) (anchor (mark))
                 (inhibit-modification-hooks (equal target "Second"))
                 (out (emacsvox-test--command-output
                       (lambda ()
                         (interactive)
                         (condition-case err
                             (call-interactively #'message-delete-not-region)
                           (user-error (emacsvox-error-handler
                                        err nil 'message-delete-not-region))))))
                 (wire (car out)))
            (should (= 1 (cl-count 'warn-user (emacsvox-test--posting-sequence wire))))
            (should (string-search (if (member target '("Recipient" "Subject"))
                                       "message header" "selected text") wire))
            (should-not (string-search "delete-object" wire))
            (should-not (string-search target wire))
            (should (equal-including-properties before (buffer-string)))
            (should-not (buffer-modified-p))
            (should (= where (point)))
            (should (= anchor (mark)))
            (should mark-active)))))))

(ert-deftest emacsvox-posting-message-deleting-outside-preserves-a-safe-cut ()
  "Retain the normal quotation prefix, body introduction, signature and Undo."
  (with-temp-buffer
    (message-mode)
    (setq-local buffer-file-name nil message-kill-buffer-query nil)
    (insert "Subject: Test\n" mail-header-separator
            "\nStart\n\n> Before\n> Keep " (propertize "Peach" 'secret t)
            " here\n> Later\n\n-- \nWriter\n")
    (goto-char (point-min))
    (search-forward "Peach")
    (set-mark (match-beginning 0))
    (activate-mark)
    (buffer-enable-undo)
    (let* ((before (buffer-string))
           (wire (car (emacsvox-test--command-output #'message-delete-not-region))))
      (should (= 1 (cl-count 'delete-object (emacsvox-test--posting-sequence wire))))
      (should-not (string-search "warn-user" wire))
      (should (equal (buffer-string)
                     (concat "Subject: Test\n" mail-header-separator
                             "\nStart\n\n>Peach\n\n-- \nWriter\n")))
      (undo-boundary)
      (deactivate-mark t)
      (let ((last-command nil)) (undo 1))
      (should (equal before (buffer-string))))))

(ert-deftest emacsvox-posting-message-resend-skips-temporary-draft ()
  "Report a resend once without reading the internal draft or recording the address."
  (dolist (fail '(nil t))
    (with-temp-buffer
      (insert "From: fruit@example.invalid\nTo: reader@example.invalid\n"
              "Subject: Apples\nMessage-Id: <first@example.invalid>\n\nA message\n")
      (let* ((source (current-buffer))
             (user-full-name "Reader") (user-mail-address "reader@example.invalid")
             (message-sent-hook nil) (message-setup-hook nil)
             (message-auto-save-directory nil)
             (address "PrivateName@example.invalid")
             temporary out)
        (unwind-protect
            (cl-letf (((symbol-function 'message-send-mail)
                       (lambda (&rest _)
                         (setq temporary (current-buffer))
                         (when fail (error "Transport unavailable"))
                         t)))
              (setq out
                    (emacsvox-test--posting-output
                     (lambda ()
                       (let ((emacsvox-speak-messages t) (inhibit-message nil))
                         (if fail
                             (should-error (funcall-interactively #'message-resend address))
                           (funcall-interactively #'message-resend address)))))))
          (when (and (buffer-live-p temporary) (not (eq source temporary)))
            (with-current-buffer temporary
              (setq-local buffer-file-name nil message-kill-buffer-query nil)
              (set-buffer-modified-p nil))
            (kill-buffer temporary)))
        (should temporary)
        (should (string-search "Sending message" (car out)))
        (should (string-search (if fail "Send failed" "Message sent") (car out)))
        (when fail (should-not (string-search "Message sent" (car out))))
        (should-not (string-search "Compose message" (car out)))
        (should-not (string-search "PrivateName" (prin1-to-string out)))))))

(provide 'emacsvox-posting-message-tests)
;;; emacsvox-posting-message-tests.el ends here

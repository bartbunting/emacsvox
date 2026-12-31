;;; emacsvox-rmail-tests.el --- Rmail advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated Rmail advice.

;;; Code:

(require 'ert)
(require 'emacsvox-test-speech)
(require 'rmail)
(require 'rmailkwd)

(let ((module
       (expand-file-name
        "../lisp/integrations/emacsvox-rmail.el"
        (file-name-directory (or load-file-name buffer-file-name)))))
  ;; Exercise source even when a compiled integration module exists.
  (load module nil nil))

(defconst emacsvox-test--rmail-after-targets
  '(rmail-quit
    rmail-bury
    rmail
    rmail-beginning-of-message
    rmail-first-message
    rmail-first-unseen-message
    rmail-last-message
    rmail-show-message)
  "Rmail targets using direct after advice.")

(defconst emacsvox-test--rmail-around-targets
  '(rmail-next-labeled-message
    rmail-previous-labeled-message)
  "Current Emacs 31 Rmail targets using direct around advice.")

(ert-deftest emacsvox-rmail-advice-is-directly-registered ()
  "Rmail advice is attached directly to current Emacs 31 targets."
  (dolist (target emacsvox-test--rmail-after-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (should (fboundp target))
      (should (fboundp function))
      (should (advice-member-p function target))))
  (dolist (target emacsvox-test--rmail-around-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-around" target))))
      (should (fboundp target))
      (should (fboundp function))
      (should (advice-member-p function target))))
  (dolist (target '(rmail-next-message rmail-previous-message
                    rmail-next-undeleted-message rmail-previous-undeleted-message))
    (should (advice-member-p #'emacsvox-rmail--step target)))
  (dolist (target '(rmail-delete-message rmail-delete-forward rmail-delete-backward
                    rmail-undelete-previous-message))
    (should (advice-member-p #'emacsvox-rmail--flag target))))

(ert-deftest emacsvox-rmail-steps-and-boundaries ()
  "Read a position once, including repeated attempts at an edge."
  (dolist (names '(("Apple" "Pear") nil))
    (emacsvox-rmail-test--folder
     names
     (lambda ()
       (when names (rmail-show-message 1))
       (dolist (messages '(t nil))
         (let ((emacsvox-speak-messages messages))
           (dolist (test '((rmail-previous-message 1 "First message")
                           (rmail-next-undeleted-message -1 "First message")
                           (rmail-next-undeleted-message 1 "Pear")
                           (rmail-next-undeleted-message 1 "Last message")
                           (rmail-previous-message -1 "Last message")
                           (rmail-previous-undeleted-message 1 "Apple")))
             (pcase-let* ((`(,command ,prefix ,expected) test)
                          (text (car (emacsvox-test--command-output command prefix))))
               (should (string-search (if names expected "No messages") text))
               (should-not (string-search "No following" text))
               (should-not (string-search "No previous" text))
               (should (equal (and (string-search "select-object" text) t)
                              (and names (member expected '("Pear" "Apple")) t)))))))))))

(ert-deftest emacsvox-rmail-flags-the-affected-message ()
  "Flag the old message, read its destination and keep label review separate."
  (emacsvox-rmail-test--folder
   '("Apple" "Pear" "Rose")
   (lambda ()
     (rmail-show-message 1)
     (let* ((labels #'emacsvox-rmail-speak-current-message-labels)
            (out (car (emacsvox-test--command-output #'rmail-delete-forward))))
       (should (string-search "mark-object" out))
       (should (< (string-search "Flagged for deletion Apple" out)
                  (string-search "Pear" out)))
       (should (rmail-message-deleted-p 1))
       (should (= 2 rmail-current-message))
       (should (string-search "No labels" (car (emacsvox-test--command-output labels))))
       (rmail-show-message 1)
       (let ((text (car (emacsvox-test--command-output labels))))
         (should (string-search "deleted" text))
         (should-not (string-search "1/3" text)))
       (rmail-show-message 2)
       (let ((text (car (emacsvox-test--command-output #'rmail-undelete-previous-message))))
         (should (string-search "deselect-object" text))
         (should (string-search "Restored" text))
         (should (string-search "Apple" text))
         (should-not (rmail-message-deleted-p 1)))
       (rmail-show-message 3)
       (let ((text (car (emacsvox-test--command-output #'rmail-delete-backward))))
         (should (< (string-search "Flagged for deletion Rose" text)
                    (string-search "Pear" text))))))))

(ert-deftest emacsvox-rmail-counts-only-actual-flag-changes ()
  "Repeated visits to the final message never inflate the count."
  (emacsvox-rmail-test--folder
   '("Apple" "Pear" "Rose")
   (lambda ()
     (rmail-show-message 1)
     (let ((text (car (emacsvox-test--command-output #'rmail-delete-forward 5))))
       (should (string-search "3 messages flagged for deletion" text))
       (should (= 1 (1- (length (split-string text "mark-object")))))
       (should (= 3 rmail-current-message)))
     (let ((text (car (emacsvox-test--command-output #'rmail-delete-forward))))
       (should-not (string-search "mark-object" text))
       (should (string-search "Last message" text)))
     (let ((text (car (emacsvox-test--command-output #'rmail-undelete-previous-message 2))))
       (should (string-search "2 messages restored" text))
       (should (string-search "Pear" text))
       (should (= 2 rmail-current-message)))
     (let ((err (should-error
                 (emacsvox-test--command-output #'rmail-undelete-previous-message 2))))
       (should (equal (error-message-string err)
                      "No previous deleted message, 1 restored"))
       (should-not (rmail-message-deleted-p 1))))))

(ert-deftest emacsvox-rmail-labeled-move-calls-original-once ()
  "A labeled-message move preserves its result and reports one move."
  (let ((ems--interactive-fn-name 'rmail-next-labeled-message)
        (rmail-current-message 3)
        (calls 0)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'emacsvox-rmail-summarize-message)
               (lambda (message) (push (list 'message message) events))))
      (should
       (eq
        'result
        (emacsvox--advice-rmail-next-labeled-message-around
         (lambda (&rest arguments)
           (setq calls (1+ calls)
                 rmail-current-message 4)
           (should (equal arguments '(1 "work")))
           'result)
         1 "work"))))
    (should (= calls 1))
    (should
     (equal
      (nreverse events)
      '((icon select-object) (message 4))))))

(ert-deftest emacsvox-rmail-labeled-miss-calls-original-once ()
  "A labeled-message miss produces one icon after one original call."
  (let ((ems--interactive-fn-name 'rmail-previous-labeled-message)
        (rmail-current-message 3)
        (calls 0)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push icon events)))
              ((symbol-function 'emacsvox-rmail-summarize-message)
               (lambda (&rest _) (push 'summary events))))
      (should
       (eq
        'result
        (emacsvox--advice-rmail-previous-labeled-message-around
         (lambda (&rest _)
           (setq calls (1+ calls))
           'result)
         -1 "work"))))
    (should (= calls 1))
    (should (equal events '(search-miss)))))

(ert-deftest emacsvox-rmail-noninteractive-labeled-move-is-silent ()
  "A noninteractive labeled-message move calls the original only once."
  (let ((ems--interactive-fn-name nil)
        (rmail-current-message 3)
        (calls 0)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (&rest _) (push 'icon events)))
              ((symbol-function 'emacsvox-rmail-summarize-message)
               (lambda (&rest _) (push 'summary events))))
      (should
       (eq
        'result
        (emacsvox--advice-rmail-next-labeled-message-around
         (lambda (&rest _)
           (setq calls (1+ calls)
                 rmail-current-message 4)
           'result)
         1 "work"))))
    (should (= calls 1))
    (should-not events)))

(defun emacsvox-rmail-test--folder (names function)
  "Call FUNCTION in a disposable Rmail file with messages for NAMES."
  (let* ((file (make-temp-file "rmail-test" nil ".mbox"))
         ;; An explicit secondary folder never fetches incoming mail.
         (rmail-file-name (concat file ".other"))
         (rmail-primary-inbox-list nil)
         (rmail-display-summary nil)
         (emacsvox-speak-messages nil))
    (unwind-protect
        (save-window-excursion
          (with-temp-file file
            (dolist (name names)
              (insert "From editor@example.invalid Mon Dec 21 14:00:00 2026\n"
                      "Date: Mon, 21 Dec 2026 14:00:00 +0000\n"
                      "From: " name " <editor@example.invalid>\n"
                      "To: team@example.invalid\n"
                      "Subject: =?UTF-8?Q?" name "_t=C3=A9st?= Fruit\n"
                      "  with Apricot\n"
                      "X-Test: Stored only\n"
                      "Message-ID: <" name "@example.invalid>\n\n"
                      "From: Body text\n\n")))
          (rmail file)
          (funcall function))
      (when-let* ((folder (find-buffer-visiting file)))
        (with-current-buffer folder
          (set-buffer-modified-p nil)
          (kill-buffer folder)))
      (delete-file file))))

(ert-deftest emacsvox-rmail-reads-the-displayed-message ()
  "Use decoded headers, count the displayed lines and leave the folder alone."
  (emacsvox-rmail-test--folder
   '("Apple" "Pear" "Rose")
   (lambda ()
     (rmail-show-message 1)
     (let* ((out (emacsvox-test--command-output #'rmail-next-undeleted-message))
            (text (car out)))
       (should (= rmail-current-message 2))
       (should (string-search "Pear" text))
       (should (string-search "team" text))
       (should (string-search "Apricot" text))
       (should-not (string-search "UTF-8" text))
       (should-not (string-search "Body text" text))
       (should (string-search (format "%d lines" (count-lines (point-min) (point-max))) text)))
     (let ((here (point)) (end (point-max)) (mode-line mode-line-process))
       (should (string-search "Apple" (emacsvox-rmail--summary 1)))
       (should (equal mode-line mode-line-process))
       (should (= here (point)))
       (should (= end (point-max)))
       (should (= rmail-current-message 2))))))

(ert-deftest emacsvox-rmail-keeps-the-visible-subject-and-its-speech-marks ()
  (emacsvox-rmail-test--folder
   '("Pear")
   (lambda ()
     (let ((voice-lock-mode t) (inhibit-read-only t))
       (goto-char (point-min))
       (search-forward "Fruit")
       (put-text-property (- (point) 5) (point) 'secret t)
       (search-forward "Apricot")
       (put-text-property (- (point) 7) (point) 'personality 'inaudible)
       (let ((out (emacsvox-test--command-output #'emacsvox-rmail-summarize-current-message)))
         (emacsvox-test--check-live-only out "Fruit")
         (should-not (string-search "Apricot" (car out)))
         (let ((flag (emacsvox-test--command-output #'rmail-delete-message)))
           (emacsvox-test--check-live-only flag "Fruit")
           (should-not (string-search "Apricot" (car flag)))))))))

(ert-deftest emacsvox-rmail-exit-reads-the-buffer-and-its-header ()
  (skip-unless (display-graphic-p))
  (require 'rmailsum)
  (dolist (command '(rmail-bury rmail-quit rmail-summary-quit))
    (let ((draft (generate-new-buffer "Rmail draft")))
      (unwind-protect
          (save-window-excursion
            (switch-to-buffer draft)
            (setq-local header-line-format
                        (concat "Review " (propertize "Oranges" 'secret t)))
            (emacsvox-rmail-test--folder
             '("Pear")
             (lambda ()
               (when (eq command 'rmail-summary-quit) (rmail-summary))
               (let* ((out (emacsvox-test--command-output command))
                      (wire (car out)))
                 (should (eq draft (current-buffer)))
                 (should (string-search (buffer-name draft) wire))
                 (should (string-search "Review" wire))
                 (emacsvox-test--check-live-only out "Oranges")))))
        (kill-buffer draft)))))

(ert-deftest emacsvox-rmail-search-protects-recall-and-reports-the-destination ()
  "Search in a folder and its summary with a marked term, a miss and history."
  (skip-unless (display-graphic-p))
  (require 'rmailsum)
  (dolist (summary '(nil t))
    (emacsvox-rmail-test--folder
     '("Apple" "Plum" "Peach")
     (lambda ()
       (rmail-show-message 1)
       (when summary (rmail-summary))
       (let* ((emacsvox-speak-messages t) (inhibit-message nil)
              (select-enable-clipboard nil) (select-enable-primary nil)
              (interprogram-cut-function nil) (interprogram-paste-function nil)
              (kill-ring (list (propertize "Peach" 'secret t)))
              (kill-ring-yank-pointer kill-ring)
              (rmail-search-last-regexp nil) (minibuffer-history nil)
              (forward (if summary 'rmail-summary-search 'rmail-search))
              (back (if summary 'rmail-summary-search-backward 'rmail-search-backwards)))
         (pcase-dolist (`(,command ,events ,position ,cue)
                        (list (list forward '(25 13) 3 "search-hit")
                              (list forward '(13) 3 "search-miss")
                              (list back (append "Plum" '(13)) 2 "search-hit")
                              (list forward (listify-key-sequence (kbd "M-p M-p RET"))
                                    3 "search-hit")))
           (let* ((unread-command-events events)
                  (out (emacsvox-test--command-output command))
                  (wire (car out)))
             (should (= position (buffer-local-value 'rmail-current-message rmail-buffer)))
             (should (string-search cue wire))
             (should-not (string-search "Rmail search for" wire))
             (emacsvox-test--check-live-only out "Peach")
             (unless (equal cue "search-miss")
               (should (string-search (format "%d of 3" position) wire)))))
         (should (equal rmail-search-last-regexp "Peach"))
         (should-not (string-search "Peach" (emacsvox-aural--feedback-copy
                                             rmail-search-last-regexp)))
         (should-not (string-search "Peach" (emacsvox-aural--feedback-copy
                                             (car minibuffer-history)))))))))

(ert-deftest emacsvox-rmail-search-reads-only-the-displayed-body ()
  "Read an actual body match.  Omit the stored line for a hidden header."
  (skip-unless (display-graphic-p))
  (emacsvox-rmail-test--folder
   '("Apple" "Plum" "Peach")
   (lambda ()
     (rmail-show-message 1)
     (let ((rmail-search-last-regexp nil) (minibuffer-history nil))
       (let* ((unread-command-events (append "Body" '(13)))
              (wire (car (emacsvox-test--command-output #'rmail-search))))
         (should (string-search "Body text" wire))
         (should (string-search "Plum" wire)))
       (let* ((unread-command-events (append "Stored" '(13)))
              (wire (car (emacsvox-test--command-output #'rmail-search))))
         (should (string-search "Peach" wire))
         (should-not (string-search "Stored only" wire))
         (should-not (string-search "Body text" wire))
         (should (= (point) (point-min))))))))

(ert-deftest emacsvox-rmail-follows-matching-subjects ()
  "Read the message actually reached when a requested match is missing."
  (emacsvox-rmail-test--folder
   '("Apple" "Plum" "Apple")
   (lambda ()
     (rmail-show-message 1)
     (let ((wire (car (emacsvox-test--command-output #'rmail-next-same-subject 2))))
       (should (= rmail-current-message 3))
       (should (string-search "3 of 3" wire))
       (should (string-search "select-object" wire)))
     (should-error (emacsvox-test--command-output #'rmail-next-same-subject))
     (should (string-search "1 of 3" (car (emacsvox-test--command-output
                                           #'rmail-previous-same-subject)))))))

(ert-deftest emacsvox-rmail-message-ends-preserve-focus ()
  "Read the message line at each end from the folder and its summary."
  (skip-unless (display-graphic-p))
  (require 'rmailsum)
  (emacsvox-rmail-test--folder
   '("Apple")
   (lambda ()
     (rmail-show-message 1)
     (dolist (summary '(nil t))
       (when summary (rmail-summary))
       (let* ((start (selected-window))
              (end (if summary 'rmail-summary-end-of-message 'rmail-end-of-message))
              (beg (if summary 'rmail-summary-beginning-of-message
                     'rmail-beginning-of-message))
              (wire (car (emacsvox-test--command-output end))))
         (should (eq start (selected-window)))
         (should (string-search "large-movement" wire))
         (should (string-search "Body text" wire))
         (should (with-current-buffer rmail-buffer (eobp)))
         (setq wire (car (emacsvox-test--command-output beg)))
         (should (eq start (selected-window)))
         (should (string-search (if summary "Body text" "Date") wire)))))))

(ert-deftest emacsvox-rmail-summary-keeps-display-marks ()
  "Keep a marked subject and an explicit mute on its row and filter defaults."
  (skip-unless (display-graphic-p))
  (require 'rmailsum)
  (dolist (command '(rmail-summary rmail-summary-by-topic rmail-summary-by-senders))
    (emacsvox-rmail-test--folder
     '("Apple" "Plum")
     (lambda ()
       (rmail-show-message 1)
       (let ((inhibit-read-only t) (voice-lock-mode t) (minibuffer-history nil)
             (unread-command-events (unless (eq command 'rmail-summary) '(13))))
         (goto-char (point-min))
         (dotimes (_ 2)
           (search-forward "Apple")
           (put-text-property (- (point) 5) (point) 'secret t))
         (search-forward "Apricot")
         (put-text-property (- (point) 7) (point) 'personality 'inaudible)
         (let ((out (emacsvox-test--command-output command)))
           (should (derived-mode-p 'rmail-summary-mode))
           (should (string-search "select-object" (car out)))
           (should-not (string-search "Apricot" (car out)))
           (emacsvox-test--check-live-only out "Apple"))
         (when (eq command 'rmail-summary)
           (forward-line 1)
           (should (string-search "Apricot" (car (emacsvox-test--command-output
                                                  #'emacsvox-speak-line))))))))))

(ert-deftest emacsvox-rmail-summary-retains-filter-marks ()
  "Keep marks in prompt history and the summary, including after refresh."
  (skip-unless (display-graphic-p))
  (require 'rmailsum)
  (dolist (command '(rmail-summary-by-regexp rmail-summary-by-topic
                     rmail-summary-by-senders rmail-summary-by-recipients
                     rmail-summary-by-labels))
    (emacsvox-rmail-test--folder
     '("Apple" "Peach")
     (lambda ()
       (rmail-show-message 1)
       (let* ((select-enable-clipboard nil) (select-enable-primary nil)
              (interprogram-cut-function nil) (interprogram-paste-function nil)
              (kill-ring (list (propertize "Peach" 'secret t)))
              (kill-ring-yank-pointer kill-ring)
              (minibuffer-history nil) (unread-command-events '(25 13))
              (emacsvox-speak-messages t) (inhibit-message nil)
              (out (emacsvox-test--command-output command)))
         (should-not (string-search "Computing summary" (car out)))
         (dolist (value (list (cadr rmail-summary-redo) (car minibuffer-history)))
           (should (equal value "Peach"))
           (should-not (string-search "Peach" (emacsvox-aural--feedback-copy value))))
         (if (eq command 'rmail-summary-by-labels)
             (progn
               (should (string-search "No messages" (car out)))
               (should-not (string-search "select-object" (car out))))
           (emacsvox-test--check-live-only out "Peach")
           (rmail-update-summary)
           (emacsvox-test--check-live-only
            (emacsvox-test--command-output #'emacsvox-speak-line) "Peach")))))))

(ert-deftest emacsvox-rmail-summary-steps-follow-the-selected-row ()
  "Read each selection once and distinguish a page turn from a message change."
  (skip-unless (display-graphic-p))
  (require 'rmailsum)
  (emacsvox-rmail-test--folder
   '("Apple" "Plum" "Peach")
   (lambda ()
     (rmail-show-message 1)
     (rmail-summary)
     (let ((rmail-summary-scroll-between-messages t) (voice-lock-mode t)
           (source (selected-window)))
       (save-excursion
         (goto-char (point-min))
         (search-forward "Plum")
         (overlay-put (make-overlay (- (point) 4) (point)) 'secret t)
         (search-forward "Apricot")
         (overlay-put (make-overlay (- (point) 7) (point)) 'personality 'inaudible))
       (redisplay t)
       (pcase-dolist (`(,key ,number ,word ,moved)
                      '(("p" 1 "First message") ("n" 2 "Plum" t) ("M-n" 3 "Peach" t)
                        ("SPC" 3 "Last message") ("DEL" 2 "Plum" t) ("<" 1 "Apple" t)
                        (">" 3 "Peach" t) ("M-p" 2 "Plum" t) ("RET" 2 "Plum")))
         (let* ((out (emacsvox-test--command-output
                      (lambda () (interactive) (execute-kbd-macro (kbd key)))))
                (wire (car out)))
           (should (eq source (selected-window)))
           (should (= (rmail-summary-msg-number) number))
           (should (= (buffer-local-value 'rmail-current-message rmail-buffer) number))
           (should (string-search word wire))
           (should (= (length (nth 1 out)) 1))
           (should (eq moved (and (string-search "select-object" wire) t)))
           (when (= number 2)
             (emacsvox-test--check-live-only out "Plum")
             (should-not (string-search "Apricot" wire)))))))))

(ert-deftest emacsvox-rmail-filtered-summary-misses ()
  "A missing number in a filtered list leaves the selection in place."
  (skip-unless (display-graphic-p))
  (require 'rmailsum)
  (emacsvox-rmail-test--folder
   '("Apple" "Plum" "Apple")
   (lambda ()
     (rmail-show-message 1)
     (rmail-summary-by-regexp "Apple")
     (let ((out (emacsvox-test--command-output #'rmail-summary-next-same-subject)))
       (should (string-search "Apple" (car out)))
       (should (= 3 (rmail-summary-msg-number))))
     (dolist (emacsvox-speak-messages '(t nil))
       (dolist (n '(2 17))
         (let ((out (emacsvox-test--command-output #'rmail-summary-goto-msg n)))
           (should (= 3 (rmail-summary-msg-number)))
           (should (string-search (format "Message %d not found" n) (car out)))
           (should (= 1 (length (nth 1 out))))
           (should-not (string-search "select-object" (car out)))))))))

(ert-deftest emacsvox-rmail-summary-scrolls-the-message-window ()
  "Page within a long message and keep the summary selected."
  (skip-unless (display-graphic-p))
  (require 'rmailsum)
  (emacsvox-rmail-test--folder
   '("Apple" "Plum")
   (lambda ()
     (rmail-show-message 1)
     (let ((inhibit-read-only t))
       (goto-char (point-max))
       (dotimes (i 100)
         (insert (format "Mail %02d " i) (propertize "Pear" 'secret t) " "
                 (propertize "Mute" 'personality 'inaudible) "\n"))
       (goto-char (point-min)))
     (setq-local voice-lock-mode t)
     (rmail-summary)
     (redisplay t)
     (let ((source (selected-window)) (target (get-buffer-window rmail-buffer)))
       (dolist (command '(rmail-summary-scroll-msg-up rmail-summary-scroll-msg-up
                          rmail-summary-scroll-msg-down))
         (let* ((start (window-start target))
                (out (emacsvox-test--command-output command 9)))
           (should (eq source (selected-window)))
           (should (/= (window-start target) start))
           (should (= 1 (rmail-summary-msg-number)))
           (should (string-search "scroll" (car out)))
           (should-not (string-search "Mute" (car out)))
           (emacsvox-test--check-live-only out "Pear")))))))

(ert-deftest emacsvox-rmail-empty-summary-preserves-the-folder ()
  "An empty filter has no message to delete, even with a message displayed."
  (require 'rmailsum)
  (emacsvox-rmail-test--folder
   '("Apple" "Plum")
   (lambda ()
     (rmail-show-message 2)
     (let ((file buffer-file-name)
           (rmail-confirm-expunge (lambda (&rest _) t)))
       (rmail-summary-by-regexp "Nothing matches this")
       (should (zerop (buffer-size)))
       (dolist (command '(rmail-summary-delete-forward rmail-summary-delete-backward))
         (let ((wire (car (emacsvox-test--command-output command))))
           (should (string-search "No messages" wire))
           (should-not (string-search "mark-object" wire))
           (with-current-buffer rmail-buffer
             (should (= 2 rmail-current-message))
             (should-not (rmail-message-deleted-p 2)))))
       (rmail-summary-expunge-and-save)
       (with-temp-buffer
         (insert-file-contents file)
         (should (search-forward "Apple" nil t))
         (should (search-forward "Plum" nil t)))))))

(ert-deftest emacsvox-rmail-summary-counts-actual-flags ()
  "Count changes in the folder and read the row reached in the summary."
  (require 'rmailsum)
  (emacsvox-rmail-test--folder
   '("Apple" "Plum" "Peach" "Lime" "Grape")
   (lambda ()
     (rmail-show-message 1)
     (rmail-summary)
     (pcase-dolist
         (`(,command ,prefix ,flags ,row ,feedback ,word ,cue)
          '((rmail-summary-delete-forward 1 " D    " 2
             "Message 1 flagged for deletion" "Plum" "mark-object")
            (rmail-summary-delete-forward 2 " DDD  " 4
             "2 messages flagged for deletion" "Lime" "mark-object")
            (rmail-summary-undelete 1 " DD   " 3 "Restored" "Peach" "deselect-object")
            (rmail-summary-undelete 4 " DD   " 5 "Grape" "Grape" "select-object")
            (rmail-summary-undelete-many nil "      " 5
             "2 messages restored" nil "deselect-object")
            (rmail-summary-delete-forward 9 "     D" 5
             "Flagged for deletion" "Grape" "mark-object")
            (rmail-summary-delete-forward 1 "     D" 5 "Last message" nil nil)))
       (let* ((out (emacsvox-test--command-output command prefix))
              (wire (car out)))
         (should (= 1 (length (nth 1 out))))
         (should (= row (rmail-summary-msg-number)))
         (should (equal flags (buffer-local-value 'rmail-deleted-vector rmail-buffer)))
         (should (string-search feedback wire))
         (when word (should (string-search word wire)))
         (dolist (sound '("mark-object" "deselect-object" "select-object"))
           (should (eq (and (equal cue sound) t)
                       (and (string-search (concat "/" sound ".ogg") wire) t)))))))))

(ert-deftest emacsvox-rmail-labels-protect-completion-and-display ()
  "Check labels in completion, history, both views and the saved mailbox."
  (skip-unless (display-graphic-p))
  (require 'rmailsum)
  (dolist (summary '(nil t))
    (emacsvox-rmail-test--folder
     '("Apple" "Plum")
     (lambda ()
       (rmail-show-message 1)
       (setq-local voice-lock-mode t)
       (when summary (rmail-summary))
       (let* ((rmail-label-obarray (obarray-make 47)) (rmail-last-label nil)
              (minibuffer-history nil) (voice-lock-mode t)
              (select-enable-clipboard nil) (select-enable-primary nil)
              (interprogram-cut-function nil) (interprogram-paste-function nil)
              (kill-ring (list (concat (propertize "Peach" 'secret t) "-"
                                       (propertize "Mute" 'personality 'inaudible))))
              (kill-ring-yank-pointer kill-ring)
              (add (if summary 'rmail-summary-add-label 'rmail-add-label))
              (remove (if summary 'rmail-summary-kill-label 'rmail-kill-label))
              (review (if summary 'rmail-summary-goto-msg
                        'emacsvox-rmail-speak-current-message-labels))
              (toggle (if summary 'rmail-summary-toggle-header 'rmail-toggle-header)))
         ;; The label may already have been interned before the paste.
         (when summary (rmail-make-label "peach-mute"))
         (pcase-dolist
             (`(,command ,keys ,cue)
              (list (list add "C-y RET" "mark-object") (list add "p TAB RET" nil)
                    (list add "M-p RET" nil) (list add "RET" nil) (list review nil nil)))
           (let* ((unread-command-events (and keys (listify-key-sequence (kbd keys))))
                  (out (emacsvox-test--command-output command))
                  (wire (car out)))
             (emacsvox-test--check-live-only out "peach")
             (should-not (string-match-p "mute" wire))
             (should-not (string-match-p "each-" (prin1-to-string (cdr out))))
             (should (eq (and cue t) (and (string-search "mark-object" wire) t)))
             (should-not (string-match-p "peach" (emacsvox-aural--feedback-copy
                                                  (car minibuffer-history))))))
         (with-current-buffer rmail-buffer
           (save-buffer)
           (let ((file buffer-file-name))
             (with-temp-buffer
               (insert-file-contents file)
               (should (re-search-forward "^X-RMAIL-KEYWORDS: peach-mute$" nil t)))))
         (should (string-search "Full headers" (car (emacsvox-test--command-output toggle))))
         (with-current-buffer rmail-buffer
           (save-excursion
             (goto-char (point-min))
             (search-forward "X-RMAIL-KEYWORDS:")
             (let ((out (emacsvox-test--command-output #'emacsvox-speak-line)))
               (emacsvox-test--check-live-only out "peach")
               (should-not (string-match-p "mute" (car out))))))
         (should (string-search "Normal headers" (car (emacsvox-test--command-output toggle))))
         (dolist (changed '(t nil))
           (let* ((unread-command-events '(13))
                  (out (emacsvox-test--command-output remove)))
             (emacsvox-test--check-live-only out "peach")
             (should-not (string-match-p "mute" (car out)))
             (should (eq changed (and (string-search "deselect-object" (car out)) t))))))))))

(ert-deftest emacsvox-rmail-empty-summary-has-no-label-target ()
  "Adding the deleted attribute must not affect a filtered-out message."
  (skip-unless (display-graphic-p))
  (require 'rmailsum)
  (emacsvox-rmail-test--folder
   '("Apple")
   (lambda ()
     (rmail-summary-by-regexp "No match")
     (let* ((rmail-last-label nil) (minibuffer-history nil)
            (unread-command-events (append "deleted" '(13)))
            (out (emacsvox-test--command-output #'rmail-summary-add-label)))
       (should (string-search "No messages" (car out)))
       (should-not (string-search "mark-object" (car out)))
       (with-current-buffer rmail-buffer
         (should-not (rmail-message-deleted-p 1)))))))

(ert-deftest emacsvox-rmail-header-feedback-requires-a-change ()
  (emacsvox-rmail-test--folder
   '("Plum")
   (lambda ()
     (rmail-toggle-header 1)
     (dolist (arg '(0 1))
       (let ((wire (car (emacsvox-test--command-output #'rmail-toggle-header arg))))
         (should (string-search (if (zerop arg) "/on.ogg" "/off.ogg") wire))
         (should (string-empty-p
                  (car (emacsvox-test--command-output #'rmail-toggle-header arg)))))))))

(ert-deftest emacsvox-rmail-expunge-distinguishes-a-write-from-a-removal ()
  "A declined expunge can still save pending flags.  Never confirm an idle save."
  (require 'rmailsum)
  (dolist (summary '(nil t))
    (emacsvox-rmail-test--folder
     '("Apple" "Pear" "Plum")
     (lambda ()
       (let* ((folder rmail-buffer) (file buffer-file-name)
              (save (if summary 'rmail-summary-expunge-and-save 'rmail-expunge-and-save))
              (allow nil) (rmail-confirm-expunge (lambda (&rest _) allow))
              (writes 0) (emacsvox-speak-messages t) (inhibit-message nil))
         (rmail-show-message 1)
         (rmail-delete-forward 2)
         (add-hook 'after-save-hook (lambda () (cl-incf writes)) nil t)
         (when summary (rmail-summary))
         (let ((wire (car (emacsvox-test--command-output save))))
           (should (= 1 writes))
           (should (= 3 (buffer-local-value 'rmail-total-messages folder)))
           (should (string-search "save-object" wire))
           (should-not (string-search "delete-object" wire))
           (should-not (string-search "expunged" wire)))
         ;; Summary refresh can reset the punctuation mode without speech.
         (should-not (nth 1 (emacsvox-test--command-output save)))
         (should (= 1 writes))
         (setq allow t)
         (let* ((out (emacsvox-test--command-output save))
                (wire (car out)))
           (should (= 2 writes))
           (should (= 1 (length (nth 1 out))))
           (should (string-search "save-object" wire))
           (should (string-search "delete-object" wire))
           (should (string-search "2 messages expunged" wire))
           (should (string-search "Plum" wire)))
         (with-temp-buffer
           (insert-file-contents file)
           (should-not (search-forward "Apple" nil t))
           (should (search-forward "Plum" nil t)))
         (should-not (nth 1 (emacsvox-test--command-output save)))
         (should (= 2 writes)))))))

(ert-deftest emacsvox-rmail-expunge-last-message ()
  "An empty folder has no destination message and may still be unsaved."
  (require 'rmailsum)
  (dolist (summary '(nil t))
    (emacsvox-rmail-test--folder
     '("Plum")
     (lambda ()
       (let ((rmail-confirm-expunge nil)
             (expunge (if summary 'rmail-summary-expunge 'rmail-expunge)))
         (rmail-delete-message)
         (when summary (rmail-summary))
         (let ((wire (car (emacsvox-test--command-output expunge))))
           (should (string-search "delete-object" wire))
           (should-not (string-search "save-object" wire))
           (should (string-search "1 message expunged" wire))
           (should (string-search "No messages" wire))))))))

(ert-deftest emacsvox-rmail-summary-wipe-returns-to-the-folder ()
  (skip-unless (display-graphic-p))
  (require 'rmailsum)
  (emacsvox-rmail-test--folder
   '("Apple" "Plum")
   (lambda ()
     (rmail-show-message 2)
     (rmail-summary)
     (let ((wire (car (emacsvox-test--command-output #'rmail-summary-wipe))))
       (should (eq (current-buffer) rmail-buffer))
       (should (string-search "close-object" wire))
       (should (string-search "Plum" wire))
       (should-not (string-search "Apple" wire))))))

(provide 'emacsvox-rmail-tests)
;;; emacsvox-rmail-tests.el ends here

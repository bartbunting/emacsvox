;;; emacsvox-mu4e-tests.el --- Mu4e advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'seq)
(require 'emacsvox-test-speech)

(defconst emacsvox-mu4e-test--available (require 'mu4e nil t)
  "Non-nil when the optional Mu4e system package is installed.")

(load (expand-file-name "../lisp/integrations/emacsvox-message.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)
(load (expand-file-name "../lisp/integrations/emacsvox-mu4e.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-mu4e-uses-generic-message-send-feedback ()
  "Mu4e relies on Message's low-level send feedback without duplication."
  (should
   (advice-member-p
    #'emacsvox--advice-message-send-around
    'message-send))
  (should-not
   (seq-find
    (lambda (entry)
      (eq (car entry) 'message-send-and-exit))
    emacsvox-mu4e--advice)))

(ert-deftest emacsvox-mu4e-advice-is-current-and-direct ()
  "Current Mu4e targets use native advice directly."
  (skip-unless emacsvox-mu4e-test--available)
  (mapc #'require '(mu4e-compose mu4e-headers mu4e-mark mu4e-search
                    mu4e-update mu4e-view))
  (emacsvox-mu4e--install-advice)
  (dolist (entry emacsvox-mu4e--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp target))
      (should (advice-member-p function target)))))

(defun emacsvox-mu4e-test--with-headers (layout action)
  "Run ACTION in a local headers list rendered by mu4e using LAYOUT."
  (unless (and emacsvox-mu4e-test--available
               (fboundp 'mu4e~headers-insert-header))
    (ert-skip "mu4e header renderer unavailable"))
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let ((mu4e-headers-buffer-name (buffer-name))
            (mu4e-headers-fields
             (list '(:from . 16) (cons :subject (unless (eq layout 'full) 11))))
            (mu4e-headers-precise-alignment (eq layout 'aligned))
            (mu4e-index-updated-hook nil)
            (emacsvox-speak-messages nil))
        (mu4e-headers-mode)
        (setq-local voice-lock-mode t mu4e-headers-open-after-move nil)
        (let ((inhibit-read-only t))
          (pcase-dolist (`(,id ,subject ,from)
                         '((1 "Apples" "Alex") (2 "Red Pears Mint" "Bella Banana Sweetly")
                           (3 nil "Claire")))
            (mu4e~headers-insert-header
             (list :docid id :subject subject
                   :from (list (list :name from :email "fruit@example.invalid"))
                   :date '(27442 23032) :maildir "/INBOX" :flags '(unread)
                   :message-id (format "synthetic%d@example.invalid" id))
             (point-max))))
        (goto-char (point-min))
        (funcall action)))))

(ert-deftest emacsvox-mu4e-header-summary-keeps-visible-speech-marks ()
  "Preserve row marks and read complete values even in short columns."
  (dolist (layout '(full short aligned))
    (ert-info ((format "Layout %s" layout))
      (emacsvox-mu4e-test--with-headers
       layout
       (lambda ()
         (save-excursion
           (let ((inhibit-read-only t))
             (search-forward "Bella")
             (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)
             (search-forward "Red")
             (overlay-put (make-overlay (match-beginning 0) (point)) 'invisible t)
             (search-forward "Pears")
             (add-text-properties (match-beginning 0) (point)
                                  '(secret t personality voice-animate))
             (when (eq layout 'full)
               (search-forward "Mint")
               (put-text-property (match-beginning 0) (point) 'personality 'inaudible))))
         (let* ((out (emacsvox-test--command-output 'mu4e-headers-next))
                (wire (car out)))
           (emacsvox-test--check-live-only out "Pears")
           (emacsvox-test--check-live-only out "Bella")
           (should-not (string-search "Red" wire))
           (should (string-search "Banana Sweetly" wire))
           (if (eq layout 'full)
               (should-not (string-search "Mint" wire))
             (should (string-search "Mint" wire)))
           (should-not (string-search "synthetic2@" (prin1-to-string (cdr out)))))
         (let ((wire (car (emacsvox-test--command-output 'mu4e-headers-next))))
           (should (string-search "No subject" wire))
           (should (string-search "Claire" wire))))))))

(ert-deftest emacsvox-mu4e-confirms-only-executed-marks ()
  "A refusal can clear marks without sending any requests."
  (emacsvox-mu4e-test--with-headers
   'full
   (lambda ()
     (setq-local mu4e--mark-map (make-hash-table))
     (let* (confirmed calls events
            (notify (lambda (mark _msg) (push mark events)))
            (flag (copy-sequence (cdr (assq 'flag mu4e-marks))))
            (action (lambda (docid &rest _) (push docid calls)))
            (mu4e-marks (cons (cons 'flag (plist-put flag :action action)) mu4e-marks)))
       (add-hook 'mu4e-mark-execute-pre-hook notify nil t)
       (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) confirmed)))
         (should-error (emacsvox-test--command-output 'mu4e-mark-execute-all)
                       :type 'user-error)
         (mu4e-mark-set 'flag)
         (let ((wire (car (emacsvox-test--command-output 'mu4e-mark-execute-all))))
           (should-not calls)
           (should-not events)
           (should-not (string-search "task-done" wire))
           (should-not (string-search "Executed all marks" wire)))
         (setq confirmed t)
         (goto-char (point-min))
         (mu4e-mark-set 'flag)
         (let ((wire (car (emacsvox-test--command-output 'mu4e-mark-execute-all))))
           (should (equal calls '(1)))
           (should (equal events '(flag)))
           (should (string-search "task-done" wire))
           (should (string-search "Executed all marks" wire)))
         (should (equal mu4e-mark-execute-pre-hook (list notify t))))))))

(ert-deftest emacsvox-mu4e-movement-uses-the-destination-header ()
  "Use the new header while the view still contains the previous message."
  (emacsvox-mu4e-test--with-headers
   'full
   (lambda ()
     (let ((headers (current-buffer)) (first (mu4e-message-at-point)))
       (should-not (string-search
                    "select-object" (car (emacsvox-test--command-output 'mu4e-headers-prev))))
       (save-excursion
         (let ((inhibit-read-only t))
           (search-forward "Pears")
           (put-text-property (match-beginning 0) (point) 'secret t)))
       (with-temp-buffer
         ;; Use mu4e's actual linked navigation without opening a mailbox
         ;; or installing the view's global Gnus advice.
         (setq-local major-mode 'mu4e-view-mode
                     mu4e-linked-headers-buffer headers
                     mu4e--view-message first)
         (switch-to-buffer (current-buffer))
         (let ((wire (car (emacsvox-test--command-output 'mu4e-view-headers-prev))))
           (should-not (string-search "select-object" wire))
           (should-not (string-search "Alex" wire)))
         (let ((out (emacsvox-test--command-output 'mu4e-view-headers-next)))
           (should (eq first (mu4e-message-at-point)))
           (with-current-buffer headers
             (should (eq 2 (plist-get (mu4e-message-at-point) :docid))))
           (should (string-search "select-object" (car out)))
           (should-not (string-search "Alex" (car out)))
           (should (string-search "Bella" (car out)))
           (emacsvox-test--check-live-only out "Pears")))))))

(ert-deftest emacsvox-mu4e-mark-requires-the-viewed-message-in-the-linked-list ()
  "Reattaching a missing message must not put a mark on the selected row."
  (emacsvox-mu4e-test--with-headers
   'full
   (lambda ()
     (let ((headers (current-buffer)) (first (mu4e-message-at-point))
           (mu4e-headers-advance-after-mark nil) (mu4e-split-view 'horizontal))
       (setq-local mu4e-headers-leave-behavior 'ignore)
       (mu4e-mark-set 'flag)
       (with-temp-buffer
         (setq-local major-mode 'mu4e-view-mode
                     mu4e-linked-headers-buffer headers
                     mu4e--view-message (list :docid 4 :message-id "other@example.invalid"))
         (switch-to-buffer (current-buffer))
         (dolist (cmd '(mu4e-view-mark-for-delete mu4e-view-mark-for-flag mu4e-view-unmark))
           (let ((err (should-error (emacsvox-test--command-output cmd) :type 'user-error)))
             (should (string-search "missing from the headers" (error-message-string err))))
           (with-current-buffer headers
             (should (eq (mu4e-message-at-point) first))
             (should (= 1 (mu4e-mark-marks-num)))
             (should (eq 'flag (car (gethash 1 mu4e--mark-map))))))
         ;; A new index can use an old number for another message.
         (setq-local mu4e--view-message (list :docid 1 :message-id "other@example.invalid"))
         (should-error (emacsvox-test--command-output 'mu4e-view-mark-for-delete)
                       :type 'user-error)
         ;; A matching message is safe even if the headers cursor moved.
         (setq-local mu4e--view-message first)
         (with-current-buffer headers (forward-line))
         (emacsvox-test--command-output 'mu4e-view-mark-for-delete)
         (with-current-buffer headers
           (should (eq 'delete (car (gethash 1 mu4e--mark-map))))
           (should-not (gethash 2 mu4e--mark-map))
           (mu4e-mark-unmark-all t)))))))

(provide 'emacsvox-mu4e-tests)
;;; emacsvox-mu4e-tests.el ends here

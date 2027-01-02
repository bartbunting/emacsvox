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

(ert-deftest emacsvox-mu4e-header-marks-identify-target-before-destination ()
  "Separate the pending action from navigation, including repeated marks."
  (emacsvox-mu4e-test--with-headers
   'full
   (lambda ()
     (setq-local mu4e-headers-leave-behavior 'ignore)
     (save-excursion
       (let ((inhibit-read-only t))
         (search-forward "Pears")
         (put-text-property (match-beginning 0) (point) 'secret t)))
     (let* ((mu4e-headers-advance-after-mark t)
            (out (emacsvox-test--command-output 'mu4e-headers-mark-for-delete))
            (wire (car out)))
       (should (= 1 (length (cadr out))))
       (should (eq 'delete (car (gethash 1 mu4e--mark-map))))
       (should (= 2 (plist-get (mu4e-message-at-point) :docid)))
       (should (string-search "delete-object" wire))
       (should (< (string-search "Marked for deletion Apples" wire)
                  (string-search "Pears" wire)))
       (emacsvox-test--check-live-only out "Pears")
       ;; An unmarked row can still advance to another message.
       (let ((moved (car (emacsvox-test--command-output 'mu4e-headers-mark-for-unmark))))
         (should (string-search "Claire" moved))
         (should (string-search "select-object" moved))
         (should-not (string-search "deselect-object" moved)))
       (goto-char (point-min))
       (forward-line)
       (let ((mu4e-headers-advance-after-mark nil))
         (emacsvox-test--check-live-only
          (emacsvox-test--command-output 'mu4e-headers-mark-for-flag) "Pears")
         (should-not (cadr (emacsvox-test--command-output 'mu4e-headers-mark-for-flag)))
         (let ((undo (emacsvox-test--command-output 'mu4e-headers-mark-for-unmark)))
           (should (string-search "deselect-object" (car undo)))
           (emacsvox-test--check-live-only undo "Pears")))
       (mu4e-mark-unmark-all t)))))

(ert-deftest emacsvox-mu4e-counts-only-changed-messages ()
  "Count changed rows in a region and report a single change by name."
  (emacsvox-mu4e-test--with-headers
   'full
   (lambda ()
     (setq-local mu4e-headers-leave-behavior 'ignore)
     (let ((mu4e-headers-advance-after-mark nil) (transient-mark-mode t))
       (save-excursion (forward-line 2) (push-mark (point) t t))
       (let ((mark-active t))
         (let ((out (emacsvox-test--command-output 'mu4e-headers-mark-for-delete)))
           (should (string-search "2 messages marked for deletion" (car out)))
           (should (= 1 (length (cadr out))))
           (should (= 2 (mu4e-mark-marks-num))))
         (let ((mark-active nil))
           (forward-line)
           (mu4e-mark-set 'unmark)
           (goto-char (point-min)))
         (let ((wire (car (emacsvox-test--command-output 'mu4e-headers-mark-for-delete))))
           (should (string-search "Pears" wire))
           (should-not (string-search "Apples" wire))))
       (mu4e-mark-unmark-all t)))))

(ert-deftest emacsvox-mu4e-view-marks-and-execution-use-the-headers ()
  "Report the affected message, then confirm a dispatched action once."
  (emacsvox-mu4e-test--with-headers
   'full
   (lambda ()
     (setq-local mu4e-headers-leave-behavior 'ignore)
     (let* ((headers (current-buffer)) (first (mu4e-message-at-point))
            (mu4e-headers-advance-after-mark t) (mu4e-split-view 'horizontal)
            calls
            (flag (copy-sequence (cdr (assq 'flag mu4e-marks))))
            (action (lambda (docid &rest _) (push docid calls)))
            (mu4e-marks (cons (cons 'flag (plist-put flag :action action)) mu4e-marks)))
       (with-temp-buffer
         (setq-local major-mode 'mu4e-view-mode
                     mu4e-linked-headers-buffer headers mu4e--view-message first)
         (switch-to-buffer (current-buffer))
         (let ((out (emacsvox-test--command-output 'mu4e-view-mark-for-flag)))
           (should (= 1 (length (cadr out))))
           (should (< (string-search "Apples" (car out)) (string-search "Pears" (car out)))))
         (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) t)))
           (let ((out (emacsvox-test--command-output 'mu4e-view-marked-execute)))
             (should (equal calls '(1)))
             (should (= 1 (length (cadr out))))
             (should (string-search "Executed all marks" (car out))))))))))

(ert-deftest emacsvox-mu4e-view-mark-keeps-header-privacy-in-both-buffers ()
  "Keep displayed marks when the message and its row have different fields."
  (emacsvox-mu4e-test--with-headers
   'full
   (lambda ()
     (setq-local mu4e-headers-leave-behavior 'ignore)
     (forward-line)
     (let ((headers (current-buffer)) (msg (mu4e-message-at-point))
           (mu4e-headers-advance-after-mark nil))
       (save-excursion
         (let ((inhibit-read-only t))
           (search-forward "Bella")
           (put-text-property (match-beginning 0) (point) 'secret t)
           (search-forward "Mint")
           (put-text-property (match-beginning 0) (point) 'personality 'inaudible)))
       (with-temp-buffer
         (insert "From: Bella Banana Sweetly <fruit@example.invalid>\nSubject: "
                 (propertize "Red Pears Mint" 'personality 'voice-bolden)
                 "\n\nBody.")
         (save-excursion
           (search-backward "Pears")
           (put-text-property (point) (+ (point) 5) 'secret t))
         (setq-local major-mode 'mu4e-view-mode voice-lock-mode t
                     mu4e-linked-headers-buffer headers mu4e--view-message msg)
         (switch-to-buffer (current-buffer))
         (let ((out (emacsvox-test--command-output 'mu4e-view-mark-for-delete)))
           (should-not (string-search "Mint" (car out)))
           (emacsvox-test--check-live-only out "Pears")
           (emacsvox-test--check-live-only out "Bella"))
         (narrow-to-region (pos-bol) (point-max))
         (emacsvox-test--check-live-only
          (emacsvox-test--command-output 'mu4e-view-mark-for-flag) "Pears")
         (with-current-buffer headers (mu4e-mark-unmark-all t)))))))

(ert-deftest emacsvox-mu4e-unread-thread-and-list-edges ()
  "Speak the destination or the list boundary once, with no stale sender."
  (emacsvox-mu4e-test--with-headers
   'full
   (lambda ()
     (let ((emacsvox-speak-messages t))
       (save-excursion
         (plist-put (mu4e-message-at-point) :meta '(:root t))
         (forward-line 2)
         (plist-put (mu4e-message-at-point) :meta '(:root t)))
       (pcase-dolist (`(,command ,phrase ,moved)
                      '((mu4e-headers-prev "First message" nil)
                        (mu4e-headers-prev-unread "No previous unread message" nil)
                        (mu4e-headers-prev-thread "First thread" nil)
                        (mu4e-headers-next-unread "Pears" t)
                        (mu4e-thread-goto-root "Apples" t)
                        (mu4e-headers-next-thread "Claire" t)
                        (mu4e-headers-next-thread "Last thread" nil)
                        (mu4e-headers-next-unread "No next unread message" nil)
                        (mu4e-headers-prev-thread "Apples" t)))
         (ert-info ((symbol-name command))
           (let* ((out (emacsvox-test--command-output command)) (wire (car out)))
             (should (= 1 (length (cadr out))))
             (should (string-search phrase wire))
             (should (eq moved (not (null (string-search "select-object" wire))))))))
       (let ((inhibit-read-only t))
         (goto-char (point-max))
         (insert (propertize "End of search results" 'intangible t)))
       (forward-line -1)
       (let ((wire (car (emacsvox-test--command-output 'mu4e-headers-next))))
         (should (string-search "End of search results" wire))
         (should-not (string-search "select-object" wire)))
       (let ((inhibit-read-only t))
         (erase-buffer)
         (insert (propertize "No matching messages found" 'intangible t)))
       (should (string-search "No matching messages found"
                              (car (emacsvox-test--command-output 'mu4e-headers-prev))))))))

(ert-deftest emacsvox-mu4e-unread-inside-a-fold-reads-the-count ()
  "Read the display in place of the hidden sender and subject."
  (emacsvox-mu4e-test--with-headers
   'full
   (lambda ()
     (let ((mu4e-thread-fold-unread t) (mu4e-thread-fold-single-children t))
       (save-excursion
         (plist-put (mu4e-message-at-point) :meta '(:root t))
         (forward-line 2)
         (plist-put (mu4e-message-at-point) :meta '(:root t)))
       (mu4e-thread-fold)
       (when (display-graphic-p) (redisplay t))
       (let ((out (emacsvox-test--command-output 'mu4e-headers-next-unread)))
         (should (mu4e-thread-message-folded-p))
         (should (string-search "1 hidden message" (car out)))
         (should (string-search "1 unread" (car out)))
         (should-not (string-search "Pears" (prin1-to-string out)))
         (should-not (string-search "Bella" (car out))))))))

(ert-deftest emacsvox-mu4e-switch-and-close-speak-the-selected-row ()
  "Read the destination of a switch or close.  A veto keeps the view open."
  (emacsvox-mu4e-test--with-headers
   'full
   (lambda ()
     (delete-other-windows)
     (let ((headers (current-buffer)) (mu4e-split-view 'horizontal)
           (first (mu4e-message-at-point))
           (view (generate-new-buffer " *mu4e-view-test*")))
       (unwind-protect
           (progn
             (forward-line)
             (with-current-buffer view
               (setq-local major-mode 'mu4e-view-mode
                           mu4e-linked-headers-buffer headers mu4e--view-message first))
             (set-window-buffer (split-window-below) view)
             (let ((wire (car (emacsvox-test--command-output 'mu4e-select-other-view))))
               (should (eq (window-buffer) view))
               (should (string-search "select-object" wire))
               (should (string-search "Apples" wire)))
             (let ((kill-buffer-query-functions (list (lambda () nil))))
               (should-not (cadr (emacsvox-test--command-output 'mu4e-view-quit)))
               (should (eq (window-buffer) view)))
             (let ((wire (car (emacsvox-test--command-output 'mu4e-view-quit))))
               (should (eq (window-buffer) headers))
               (should (string-search "close-object" wire))
               (should (string-search "Pears" wire))
               (should-not (string-search "Apples" wire))))
         (when (buffer-live-p view) (kill-buffer view)))))))

(ert-deftest emacsvox-mu4e-quiet-background-and-refused-quit ()
  "Review a live main buffer only when the command switches to it."
  (skip-unless emacsvox-mu4e-test--available)
  (save-window-excursion
    (with-temp-buffer
      (let ((main (current-buffer)) (mu4e-main-buffer-name (buffer-name))
            (mu4e--started t) (mu4e--initialized t) (mu4e-confirm-quit t))
        (setq-local major-mode 'mu4e-main-mode)
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (should-not (cadr (emacsvox-test--command-output 'mu4e '(4))))
          (let ((wire (car (emacsvox-test--command-output 'mu4e))))
            (should (eq (window-buffer) main))
            (should (string-search "open-object" wire)))
          (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) nil)))
            (should-not (cadr (emacsvox-test--command-output 'mu4e-quit)))
            (should (eq (window-buffer) main))))))))

(ert-deftest emacsvox-mu4e-mail-update-announces-a-new-process-once ()
  "An update that is already running must not sound like a second launch."
  (skip-unless emacsvox-mu4e-test--available)
  (with-temp-buffer
    (let ((mu4e--update-buffer nil) (mu4e-get-mail-command "true")
          (mu4e-update-pre-hook nil) (emacsvox-speak-messages nil) process)
      (unwind-protect
          (cl-letf (((symbol-function 'mu4e--update-mail-and-index-real)
                     (lambda (_)
                       (setq mu4e--update-buffer (current-buffer)
                             process (make-pipe-process :name "mu4e-test" :noquery t
                                                        :buffer mu4e--update-buffer)))))
            (let ((wire (car (emacsvox-test--command-output 'mu4e-update-mail-and-index))))
              (should (string-search "progress" wire))
              (should (string-search "Updating mail" wire)))
            (should-not (cadr (emacsvox-test--command-output 'mu4e-update-mail-and-index))))
        (when (processp process) (delete-process process))))))

(ert-deftest emacsvox-mu4e-thread-visibility-and-advance ()
  "Distinguish changed folds from movement and empty toggles."
  (emacsvox-mu4e-test--with-headers
   'full
   (lambda ()
     (let ((mu4e-thread-fold-unread t) (mu4e-thread-fold-single-children t))
       (save-excursion
         (plist-put (mu4e-message-at-point) :meta '(:root t))
         (forward-line 2)
         (plist-put (mu4e-message-at-point) :meta '(:root t)))
       (let ((out (emacsvox-test--command-output 'mu4e-thread-fold-toggle-goto-next)))
         (should (= 3 (plist-get (mu4e-message-at-point) :docid)))
         (should (= 1 (length (cadr out))))
         (should (string-search "close-object" (car out)))
         (should (string-search "Claire" (car out)))
         (should-not (string-search "Pears" (prin1-to-string out))))
       (should-not (cadr (emacsvox-test--command-output 'mu4e-thread-fold-toggle)))
       (goto-char (point-min))
       (let ((out (emacsvox-test--command-output 'mu4e-thread-fold-toggle)))
         (should (string-search "open-object" (car out)))
         (should-not (mu4e-thread-is-folded)))
       (let ((mu4e-thread-fold-unread nil))
         (let ((wire (car (emacsvox-test--command-output 'mu4e-thread-fold-toggle-goto-next))))
           (should (string-search "select-object" wire))
           (should (string-search "Claire" wire))
           (should-not (string-search "close-object" wire))))
       (let ((wire (car (emacsvox-test--command-output 'mu4e-thread-fold-toggle-all))))
         (should (string-search "close-object" wire)))
       (should-not (cadr (emacsvox-test--command-output 'mu4e-thread-fold-all)))
       (should (string-search "open-object"
                              (car (emacsvox-test--command-output 'mu4e-thread-unfold-all))))
       (should-not (cadr (emacsvox-test--command-output 'mu4e-thread-unfold-all)))))))

(ert-deftest emacsvox-mu4e-scroll-lines-pages-and-messages ()
  "Read exposed rows, pages and changes of selection from a message."
  (skip-unless (display-graphic-p))
  (emacsvox-mu4e-test--with-headers
   'full
   (lambda ()
     (let ((headers (current-buffer)) (first (mu4e-message-at-point))
           (mu4e-split-view 'horizontal) (scroll-margin 0) (scroll-error-top-bottom nil))
       (with-temp-buffer
         (setq-local major-mode 'mu4e-view-mode voice-lock-mode t
                     mu4e-linked-headers-buffer headers mu4e--view-message first)
         (switch-to-buffer (current-buffer))
         (message nil)
         (dotimes (i (* 4 (window-body-height))) (insert (format "Row %d fruit\n" i)))
         (goto-char (point-min))
         (set-window-start nil (point))
         (redisplay t)
         (let ((end (window-end nil t)))
           (put-text-property end (save-excursion (goto-char end) (pos-eol)) 'secret t)
           (let ((out (emacsvox-test--command-output 'mu4e-scroll-up)))
             (should (= 1 (length (cadr out))))
             (emacsvox-test--check-live-only
              out (save-excursion (goto-char end) (buffer-substring-no-properties end (pos-eol))))
             (should-not (string-search "Row 1 fruit" (car out)))))
         (let ((wire (car (emacsvox-test--command-output 'mu4e-scroll-down))))
           (should (string-search "Row 0 fruit" wire))
           (should-not (string-search "Row 1 fruit" wire)))
         (let ((wire (car (emacsvox-test--command-output 'mu4e-view-scroll-up-or-next))))
           (should (string-search "scroll" wire))
           (should (string-search (buffer-substring-no-properties
                                   (window-start) (save-excursion (goto-char (window-start)) (pos-eol)))
                                  wire))
           (should-not (string-search "Row 1 fruit" wire)))
         (erase-buffer)
         (insert "Short message")
         (goto-char (point-min))
         (set-window-start nil (point))
         (redisplay t)
         (let* ((mu4e-view-scroll-to-next nil)
                (out (emacsvox-test--command-output 'mu4e-view-scroll-up-or-next)))
           (should (string-search "End of message" (car out))))
         (let* ((mu4e-view-scroll-to-next t)
                (out (emacsvox-test--command-output 'mu4e-view-scroll-up-or-next)))
           (should (= 2 (with-current-buffer headers (plist-get (mu4e-message-at-point) :docid))))
           (should (= 1 (length (cadr out))))
           (should (string-search "Pears" (car out)))
           (should-not (string-search "Apples" (car out)))))))))

(ert-deftest emacsvox-mu4e-reply-inherits-marks-after-display ()
  "Wait for the finished reply and protect its fields and shortened title."
  (dolist (width '(48 15))
    (emacsvox-mu4e-test--with-headers
     'full
     (lambda ()
       (forward-line)
       (let* ((headers (current-buffer))
              (user-mail-address "reader@example.invalid")
              (user-full-name "Reader")
              (mu4e--draft-buffer-max-name-length width)
              (mu4e-compose-switch 'display-buffer)
              (mu4e-compose-crypto-policy nil)
              (mu4e-compose-signature-auto-include nil)
              (message-auto-save-directory nil)
              (message-kill-buffer-query nil)
              (message-cite-reply-position 'above)
              (path (make-temp-name (expand-file-name "mu-draft-" temporary-file-directory)))
              out title summary
              (text (concat "From: Bella Banana Sweetly <fruit@example.invalid>\n"
                            "To: reader@example.invalid\nSubject: Red Pears Mint\n"
                            "Date: Tue, 29 Dec 2026 06:00:01 +0000\n"
                            "Message-Id: <synthetic2@example.invalid>\n\nA message\n")))
         (save-excursion
           (let ((inhibit-read-only t))
             (search-forward "Bella")
             (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)
             (search-forward "Pears")
             (put-text-property (match-beginning 0) (point) 'secret t)))
         (cl-letf (((symbol-function 'mu4e--prepare-draft) #'ignore)
                   ((symbol-function 'mu4e-personal-addresses) (lambda (&rest _) (list user-mail-address)))
                   ((symbol-function 'mu4e--draft-message-path) (lambda (&rest _) path))
                   ((symbol-function 'mu4e--fcc-path) #'ignore)
                   ((symbol-function 'mu4e--decoded-message) (lambda (&rest _) text))
                   ((symbol-function 'mu4e--compose-cite) (lambda (_) "Bella Banana Sweetly writes:\n> A message\n")))
           (unwind-protect
               (progn
                 (setq out (emacsvox-test--command-output 'mu4e-compose-reply))
                 (should (derived-mode-p 'mu4e-compose-mode))
                 (should-not (buffer-modified-p))
                 (should (string-search "Compose reply" (car out)))
                 (should-not (string-search "Compose message" (car out)))
                 (should-not (string-search "Pears" (emacsvox-aural--feedback-buffer-name)))
                 (setq title (emacsvox-test--command-output 'emacsvox-speak-mode-line)
                       summary (emacsvox-test--command-output 'emacsvox-message-speak-compose-status))
                 (should (equal "Re: Red Pears Mint" (message-field-value "subject"))))
             (when (and (not (eq headers (current-buffer))) (derived-mode-p 'mu4e-compose-mode))
               (setq-local buffer-file-name nil message-kill-buffer-query nil)
               (set-buffer-modified-p nil)
               (let ((kill-buffer-hook nil)) (kill-buffer (current-buffer)))))
           ;; The live buffer reference itself prints the current title until closed.
           (dolist (report (list out title summary))
             (emacsvox-test--check-live-only report "Pears"))
           (emacsvox-test--check-live-only summary "Bella")))))))

(ert-deftest emacsvox-mu4e-search-reports-the-final-selection ()
  "Wait for the right query in the selected list, including empty results."
  (emacsvox-mu4e-test--with-headers
   'full
   (lambda ()
     (let* ((headers (current-buffer))
            (msg (save-excursion (forward-line) (mu4e-message-at-point)))
            (mu4e--search-query-past nil) (mu4e--search-query-future nil)
            (mu4e--search-last-query nil) (mu4e--search-msgid-target nil)
            (mu4e--search-view-target nil) (mu4e-headers-found-hook nil)
            (mu4e-search-hook nil) (mu4e-headers-leave-behavior 'ignore)
            (mu4e-search-threads nil) (mu4e-modeline-support nil)
            (query "subject:Fruit")
            (complete (lambda (expression count)
                        (let ((mu4e--server-query (list :query expression)))
                          (emacsvox-test--command-output
                           (lambda () (interactive) (mu4e~headers-found-handler count)))))))
       (cl-letf (((symbol-function 'mu4e--server-find) #'ignore)
                 ((symbol-function 'mu4e-search-read-query) (lambda (&rest _) query)))
         (should-not (cadr (emacsvox-test--command-output 'mu4e-search)))
         (setq query "subject:Seed")
         (should-not (cadr (emacsvox-test--command-output 'mu4e-search-edit)))
         (mu4e~headers-clear)
         (should-not (cadr (funcall complete "subject:Fruit" 0)))
         (mu4e~headers-clear)
         (let ((out (funcall complete query 0)))
           (should (= 1 (length (cadr out))))
           (should (string-search "No matching messages" (car out))))
         (should-not (cadr (emacsvox-test--command-output 'mu4e-search-prev)))
         (mu4e~headers-clear)
         (let ((inhibit-read-only t))
           (mu4e~headers-insert-header msg (point-min))
           (goto-char (point-min))
           (search-forward "Pears")
           (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t))
         (let* ((emacsvox-speak-messages t)
                (out (funcall complete "subject:Fruit" 1)))
           (should (= 1 (length (cadr out))))
           (emacsvox-test--check-live-only out "Pears")
           (should (string-search "Bella" (car out)))
           (should-not (string-search "Apples" (car out))))
         (emacsvox-test--command-output 'mu4e-search-next)
         (mu4e~headers-clear)
         (with-temp-buffer
           (switch-to-buffer (current-buffer))
           (with-current-buffer headers
             (should-not (cadr (funcall complete query 0)))))
         (switch-to-buffer headers)
         (mu4e~headers-clear)
         (should-not (cadr (funcall complete query 0))))))))

(provide 'emacsvox-mu4e-tests)
;;; emacsvox-mu4e-tests.el ends here

;;; emacsvox-newsticker-tests.el --- Newsticker advice tests -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'ert)
(require 'newsticker)
(require 'emacsvox-test-speech)
(load
 (expand-file-name "../lisp/integrations/emacsvox-newsticker.el"
                   (file-name-directory (or load-file-name buffer-file-name)))
 nil nil)

(defconst emacsvox-test--newsticker-silent-targets
  '(newsticker--cache-remove newsticker--get-news-by-url-callback
    newsticker-get-news newsticker--cache-save))

(defconst emacsvox-test--newsticker-navigation-targets
  '(newsticker-next-item newsticker-previous-item
    newsticker-next-new-item newsticker-previous-new-item
    newsticker-previous-feed newsticker-next-feed))

(ert-deftest emacsvox-newsticker-advice-is-directly-registered ()
  (dolist (target emacsvox-test--newsticker-silent-targets)
    (let ((function (intern (format "emacsvox--advice-%s-around" target))))
      (should (fboundp target))
      (should (advice-member-p function target))))
  (dolist (target emacsvox-test--newsticker-navigation-targets)
    (let ((function (intern (format "emacsvox--advice-%s-around" target))))
      (should (commandp target))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-newsticker-silent-operation-runs-once ()
  (let ((calls 0))
    (should
     (eq 'result
         (emacsvox--advice-newsticker-get-news-around
          (lambda (&rest args)
            (setq calls (1+ calls))
            (should (equal args '("feed")))
            (should-not emacsvox-speak-messages)
            'result)
          "feed")))
    (should (= calls 1))))

(ert-deftest emacsvox-newsticker-preserves-other-buffers ()
  "Keep unrelated drafts, files and their undo history intact on refresh."
  (skip-unless (not (get-buffer "*newsticker*")))
  (save-window-excursion
    (with-temp-buffer
      (rename-buffer "*newsticker*")
      (buffer-enable-undo)
      (insert "Draft")
      (let ((undo buffer-undo-list))
        (dolist (cmd '(newsticker-plainview newsticker-buffer-force-update
                       newsticker-buffer-update))
          (let ((err (should-error (call-interactively cmd) :type 'user-error)))
            (should (equal "Newsticker buffer in use" (error-message-string err))))
          (should (eq undo buffer-undo-list))
          (should (buffer-modified-p))
          (should (equal "Draft" (buffer-string)))))
      (newsticker-mode)
      (let ((buffer-file-name "example.txt"))
        (should-error (newsticker-buffer-update t) :type 'user-error)
        (should (equal "Draft" (buffer-string)))))))

(ert-deftest emacsvox-newsticker-feed-boundaries-and-article-wrapping ()
  "Keep normal refresh and wrapping while reporting empty and failed feed steps."
  (skip-unless (not (get-buffer "*newsticker*")))
  (let* ((newsticker-url-list-defaults nil)
         (newsticker-url-list '(("Orchard" "https://example.invalid/o")
                                ("Market" "https://example.invalid/m")))
         (newsticker--cache nil)
         (newsticker-heading-format "%l\n%t")
         (newsticker-item-format "%t")
         (newsticker-html-renderer nil)
         (newsticker-show-descriptions-of-new-items nil)
         (newsticker-hide-old-items-in-newsticker-buffer nil)
         (newsticker--buffer-uptodate-p nil)
         (emacsvox-speak-messages nil))
    (cl-labels
        ((row (title flag index)
           (list title "Details" "https://example.invalid/h" (current-time)
                 flag index nil nil nil))
         (step (command words &optional moved)
           (let* ((out (emacsvox-test--command-output command))
                  (wire (car out)))
             (should (string-search words wire))
             (should (= (if moved 1 0)
                        (1- (length (split-string wire "large-movement")))))
             out)))
      (save-window-excursion
        (unwind-protect
            (progn
              (newsticker-plainview)
              (step 'newsticker-next-feed "No feeds")
              (step 'newsticker-previous-feed "No feeds")
              (setq newsticker--cache
                    (list (list 'Orchard (row "Orchard" 'feed 0)
                                (row (concat "Apple " (propertize "Jam" 'secret t) " "
                                             (propertize "Peach" 'personality 'inaudible))
                                     'new 1))
                          (list 'Market (row "Market" 'feed 0) (row "Lemon" 'new 1))))
              (newsticker-buffer-force-update)
              (setq-local voice-lock-mode t)
              (step 'newsticker-previous-feed "First feed")
              (step 'newsticker-next-feed "Market" t)
              (step 'newsticker-next-feed "Last feed")
              (step 'newsticker-previous-feed "Orchard" t)
              (step 'newsticker-previous-item "Lemon" t)
              (let ((out (step 'newsticker-next-new-item "Apple" t)))
                (emacsvox-test--check-live-only out "Jam")
                (should-not (string-search "Peach" (car out)))))
          (when-let* ((buffer (get-buffer "*newsticker*")))
            (kill-buffer buffer)))))))

(ert-deftest emacsvox-newsticker-omits-removed-entry-points ()
  (dolist
      (target
       '(newsticker-callback-enter newsticker-retrieval-tick
         newsticker-get-news-with-delay))
    (should-not (fboundp target))))

(provide 'emacsvox-newsticker-tests)

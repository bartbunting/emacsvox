;;; emacsvox-webspace-tests.el --- Webspace reader tests -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'emacsvox-test-speech)
(require 'emacsvox-webspace)

(ert-deftest emacsvox-webspace-keeps-drafts-and-reuses-only-its-own-list ()
  "Opening or refreshing either list must preserve drafts and undo history."
  (save-window-excursion
    (dolist (command '(emacsvox-webspace-feed-reader
                       emacsvox-webspace-headlines-browse))
      (let* ((draft (generate-new-buffer " *reader draft*"))
             (name (buffer-name draft))
             (emacsvox-webspace-reader-buffer name)
             (emacsvox-webspace-headlines-buffer name)
             (emacsvox-feeds '(("Orchard" "https://example.invalid/feed" rss)))
             (titles (make-ring 2))
             (emacsvox-webspace-headlines (make-emacsvox-webspace-fs :titles titles))
             (emacsvox-speak-messages nil)
             first second third)
        (ring-insert titles '("Orchard" "https://example.invalid/story"))
        (unwind-protect
            (progn
              (with-current-buffer draft
                (text-mode)
                (buffer-enable-undo)
                (insert "Draft"))
              (emacsvox-test--command-output command)
              (setq first (current-buffer))
              (should-not (eq draft first))
              (should (search-forward "Orchard" nil t))
              (emacsvox-test--command-output command '(4))
              (should (eq (current-buffer) first))
              (with-current-buffer draft
                (should (eq major-mode 'text-mode))
                (should (equal "Draft" (buffer-string)))
                (should (buffer-modified-p))
                (should (consp buffer-undo-list)))
              (let ((inhibit-read-only t)) (insert "Unfinished"))
              (emacsvox-test--command-output command '(4))
              (setq second (current-buffer))
              (should-not (eq first second))
              (with-current-buffer first
                (should (string-search "Unfinished" (buffer-string))))
              (narrow-to-region 1 3)
              (emacsvox-test--command-output command '(4))
              (setq third (current-buffer))
              (should-not (eq second third))
              (should (with-current-buffer second (buffer-narrowed-p))))
          (dolist (buffer (list draft first second third))
            (when (buffer-live-p buffer) (kill-buffer buffer))))))))

(ert-deftest emacsvox-webspace-copies-the-saved-link-or-reports-refusal ()
  "Both lists speak only the saved address, with its marks and copy cue."
  (dolist (reader '(t nil))
    (with-temp-buffer
      (let* ((link (concat "https://example.invalid/" (propertize "Pears" 'secret t)
                           "/" (propertize "Mint" 'personality 'inaudible)))
             (item (list "Orchard" link))
             (emacsvox-speak-messages reader)
             (interprogram-cut-function nil) (interprogram-paste-function nil))
        (if reader (emacsvox-webspace-feed-reader-insert-button item)
          (emacsvox-webspace-headlines-insert-button item))
        (emacsvox-webspace-mode)
        (setq-local voice-lock-mode t)
        (goto-char (point-min))
        (dolist (filter '(plain shorter decline))
          (let* ((kill-ring (list "Earlier")) (kill-ring-yank-pointer kill-ring)
                 (kill-transform-function
                  (pcase filter
                    ('plain #'substring-no-properties)
                    ('shorter (lambda (_) "Plum"))
                    ('decline #'ignore)))
                 (out (emacsvox-test--command-output 'emacsvox-webspace-yank-link))
                 (speech (car out)))
            (should-not (string-search "Earlier" speech))
            (should-not (string-search "yank-object" speech))
            (if (eq filter 'decline)
                (progn
                  (should (equal kill-ring '("Earlier")))
                  (should (string-search "Nothing copied" speech))
                  (should-not (string-search "mark-object" speech)))
              (should (string-search "mark-object" speech))
              (if (eq filter 'shorter)
                  (progn (should (equal (car kill-ring) "Plum"))
                         (should (string-search "Plum" speech)))
                (should (equal (car kill-ring) link))
                (should (emacsvox-aural--marked-string-p (car kill-ring)))
                (should (eq (get-text-property (string-search "Mint" link)
                                               'personality (car kill-ring))
                            'inaudible))
                (should-not (string-search "Mint" speech))
                (emacsvox-test--check-live-only out "Pears")))))))))

(ert-deftest emacsvox-webspace-ticker-reads-the-first-fetch ()
  "The ticker has its own subscriptions and reads a fresh headline immediately."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (dolist (has-news '(nil t))
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (let* ((emacsvox-feeds nil)
               (emacsvox-webspace-feeds
                (list (copy-sequence "https://example.invalid/ticker")))
               (emacsvox-webspace-headlines nil)
               (headline (concat "Lemon " (propertize "Apricot" 'secret t)))
               (requests 0))
          (cl-letf (((symbol-function 'emacsvox-webspace-headlines-update)
                     (lambda () (interactive)))
                    ((symbol-function 'emacsvox-webspace-feed-titles)
                     (lambda (url)
                       (should (equal url (car emacsvox-webspace-feeds)))
                       (cl-incf requests)
                       (when has-news (list (list headline "https://example.invalid/item"))))))
            (let* ((out (emacsvox-test--command-output 'emacsvox-webspace-headlines))
                   (speech (car out))
                   (header (format-mode-line header-line-format)))
              (setq header-line-format nil)
              (should (= 1 requests))
              (should (= 1 (1- (length (split-string speech "progress")))))
              (if has-news
                  (progn
                    (should (equal header headline))
                    (should-not (string-search "No News" speech))
                    (emacsvox-test--check-live-only out "Apricot"))
                (should (equal header "No News Is Good News"))
                (should (string-search header speech))))))))))

(provide 'emacsvox-webspace-tests)
;;; emacsvox-webspace-tests.el ends here

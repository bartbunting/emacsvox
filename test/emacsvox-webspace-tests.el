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

(provide 'emacsvox-webspace-tests)
;;; emacsvox-webspace-tests.el ends here

;;; emacsvox-feeds-tests.el --- Feed archives and the reader -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'ert-x)
(require 'emacsvox-test-speech)
(require 'emacsvox-feeds)
(require 'emacsvox-eww)

(ert-deftest emacsvox-feeds-archive-respects-an-open-file ()
  "Decline a save over a draft and keep the editor open after a real save."
  (let* ((original ";; Orchard\n")
         (emacsvox-feeds-archive-file (make-temp-file "feeds-" nil ".el" original))
         (editor (find-file-noselect emacsvox-feeds-archive-file))
         (emacsvox-feeds '(("Apples" "https://example.invalid/feed" rss)))
         (emacsvox-speak-messages t)
         (emacsvox-last-message nil)
         (make-backup-files nil))
    (unwind-protect
        (progn
          (with-current-buffer editor (insert ";; Draft\n"))
          (let ((wire (car (emacsvox-test--command-output
                            #'emacsvox-feeds-archive-feeds))))
            (should-not (string-search "save-object" wire))
            (when (display-graphic-p)
              (should (string-search "has unsaved edits" wire))))
          (with-current-buffer editor
            (should (buffer-modified-p))
            (should (equal (buffer-string) (concat ";; Draft\n" original))))
          (with-temp-buffer
            (insert-file-contents emacsvox-feeds-archive-file)
            (should (equal original (buffer-string))))
          (with-current-buffer editor (revert-buffer t t))
          (should (string-search
                   "save-object"
                   (car (emacsvox-test--command-output #'emacsvox-feeds-archive-feeds))))
          (should (buffer-live-p editor))
          (should-not (buffer-modified-p editor))
          (with-temp-buffer
            (insert-file-contents emacsvox-feeds-archive-file)
            (should (equal emacsvox-feeds (read (current-buffer))))))
      (when (buffer-live-p editor)
        (with-current-buffer editor (set-buffer-modified-p nil))
        (kill-buffer editor))
      (delete-file emacsvox-feeds-archive-file))))

(ert-deftest emacsvox-feeds-restore-keeps-the-editor-and-refreshes-the-cache ()
  "Read the archive from the start without moving or closing its editor."
  (let* ((url "https://example.invalid/fresh")
         (old "https://example.invalid/old")
         (fresh (list "Fruit" url 'rss))
         (emacsvox-feeds-archive-file
          (make-temp-file "feeds-" nil ".el" (prin1-to-string (list fresh))))
         (editor (find-file-noselect emacsvox-feeds-archive-file))
         (emacsvox-feeds-feeds-table (make-hash-table :test #'equal))
         (emacsvox-feeds nil))
    (unwind-protect
        (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) nil)))
          (dolist (command '(emacsvox-feeds-fastload-feeds emacsvox-feeds-restore-feeds))
            (setq emacsvox-feeds (list (list "Old" old 'rss)))
            (clrhash emacsvox-feeds-feeds-table)
            (emacsvox-feeds-cache-feeds)
            (with-current-buffer editor
              (goto-char 3)
              (narrow-to-region (point) (point-max)))
            (call-interactively command)
            (should (equal emacsvox-feeds (list fresh)))
            (should (equal (emacsvox-feeds-added-p url) fresh))
            (should-not (emacsvox-feeds-added-p old))
            (with-current-buffer editor
              (should (= (point-min) (point) 3))
              (widen))))
      (when (buffer-live-p editor) (kill-buffer editor))
      (delete-file emacsvox-feeds-archive-file))))

(ert-deftest emacsvox-feeds-index-preserves-the-original-url ()
  "Index by plain URL without stripping marks used by the reader."
  (let* ((url (concat "https://example.invalid/"
                      (propertize "Pears" 'secret t)
                      (propertize "Mint" 'personality 'inaudible)))
         (feed (list "Orchard" url 'rss))
         (emacsvox-feeds-feeds-table (make-hash-table :test #'equal)))
    (emacsvox-feeds-cache-feeds (list feed))
    (let ((saved (cadr (emacsvox-feeds-added-p (substring-no-properties url)))))
      (should (get-text-property (string-search "Pears" saved) 'secret saved))
      (should (eq 'inaudible
                  (get-text-property (string-search "Mint" saved) 'personality saved))))))

(ert-deftest emacsvox-feeds-archive-round-trips-reader-marks ()
  "Keep explicit marks without saving references to the source buffer."
  (let* ((emacsvox-feeds-archive-file (make-temp-file "feeds-" nil ".el"))
         (emacsvox-feeds-feeds-table (make-hash-table :test #'equal))
         (url (concat (propertize "https://example.invalid/" 'origin (current-buffer))
                      (propertize "Pears" 'secret t)
                      (propertize "Mint" 'personality 'inaudible)))
         (emacsvox-feeds (list (list "Trees" url 'atom)
                               (list "Fruit" "https://example.invalid/feed" 'rss)))
         (make-backup-files nil))
    (unwind-protect
        (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) nil)))
          (emacsvox-test--command-output #'emacsvox-feeds-archive-feeds)
          (should (eq (get-text-property 0 'origin url) (current-buffer)))
          (setq emacsvox-feeds nil)
          (emacsvox-feeds-fastload-feeds)
          (should (equal (mapcar #'car emacsvox-feeds) '("Trees" "Fruit")))
          (let ((saved (cadr (emacsvox-feeds-added-p url))))
            (should (equal saved url))
            (should-not (get-text-property 0 'origin saved))
            (should-not (string-search "Pears" (emacsvox-aural--mask-passwords saved)))
            (should (eq 'inaudible
                        (get-text-property (string-search "Mint" saved) 'personality saved))))
          (emacsvox-feeds-restore-feeds)
          (should (equal (mapcar #'car emacsvox-feeds) '("Fruit" "Trees"))))
      (delete-file emacsvox-feeds-archive-file))))

(ert-deftest emacsvox-feeds-failed-response-leaves-other-pages-alone ()
  "A failed request or conversion cannot turn the next page into a feed."
  (let ((emacsvox-eww-post-hook nil)
        (emacsvox-speak-messages nil)
        (url "https://example.invalid/orchard")
        converted opened)
    (cl-letf (((symbol-function 'emacsvox-xslt-region)
               (lambda (&rest _) (setq converted t) (erase-buffer)))
              ((symbol-function 'browse-url-of-buffer)
               (lambda (&rest _) (setq opened t))))
      (with-temp-buffer
        (insert "HTTP/1.1 404 Not Found\n\nError")
        (emacsvox-feeds-render '(:error (error http 404)) url "rss" t)
        (should-not converted))
      (with-temp-buffer
        (should-error (emacsvox-feeds-render nil url "rss" t)
                      :type 'search-failed))
      (with-temp-buffer
        (insert "Content-Type: text/xml\n\n<rss/>")
        (emacsvox-feeds-render nil url "rss" t)
        (should converted))
      (should-not opened)
      (should-not emacsvox-eww-post-hook))))

(ert-deftest emacsvox-feeds-read-each-response-in-its-own-page ()
  "A different page can open before two feeds arrive in reverse order."
  (skip-unless (libxml-available-p))
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let* ((page (current-buffer))
             (other "https://example.invalid/other")
             (apple "https://example.invalid/apple")
             (pear "https://example.invalid/pear")
             (emacsvox-feeds (list (list "Apple" apple 'rss)
                                    (list "Pear" pear 'atom)))
             (emacsvox-eww-rename-buffer nil)
             (eww-auto-rename-buffer nil)
             (eww-mode-hook nil)
             (eww-after-render-hook '(emacsvox-eww-after-render-hook))
             (emacsvox-eww-post-hook nil)
             (emacsvox-speak-messages nil)
             pending events)
        (eww-mode)
        (cl-letf (((symbol-function 'emacsvox-icon)
                   (lambda (icon &rest _)
                     (when (eq icon 'open-object) (push 'open events))))
                  ((symbol-function 'emacsvox-aural--submit-passage)
                   (lambda (&rest _) (push (eww-current-url) events)))
                  ((symbol-function 'emacsvox-xslt-region)
                   (lambda (&rest _)
                     (erase-buffer)
                     (insert "<html><title>Fruit</title><body>Article</body></html>")))
                  ((symbol-function 'browse-url-of-buffer)
                   (lambda ()
                     (goto-char (point-min))
                     (insert "Content-Type: text/html; charset=utf-8\n\n")
                     (let ((content (current-buffer)))
                       (with-current-buffer page
                         (eww "file:///converted.html" nil content)))))
                  ((symbol-function 'url-retrieve)
                   (lambda (_url callback &optional args &rest _)
                     (push (lambda () (apply callback nil args)) pending))))
          (emacsvox-feeds-browse "Apple")
          (emacsvox-feeds-browse "Pear")
          (setq eww-data (list :url other :title "Guide"))
          (emacsvox-eww-after-render-hook)
          (should-not events)
          (should (equal (eww-current-url) other))
          (dolist (callback pending)
            (with-temp-buffer
              (insert "Content-Type: text/xml\n\n<rss/>")
              (funcall callback)))
          (should (equal (nreverse events) (list 'open pear 'open apple)))
          (should emacsvox-eww-feed)
          (should (equal emacsvox-eww-style emacsvox-rss-xsl))
          (let ((feed (copy-sequence eww-data)))
            (setq eww-data (list :url other :title "Guide"))
            (emacsvox-eww-after-render-hook)
            (should-not emacsvox-eww-feed)
            (should-not emacsvox-eww-style)
            (eww-restore-history
             (append (list :text "Article" :point 1) feed))
            (should (equal (eww-current-url) apple))
            (should emacsvox-eww-feed)
            (should (equal emacsvox-eww-style emacsvox-rss-xsl))))))))

(ert-deftest emacsvox-feeds-delayed-display-converts-the-feed-once ()
  "An external EWW reader gets the converted page and releases its file."
  (skip-unless (libxml-available-p))
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let ((page (current-buffer))
            (eww-retrieve-command '("delayed-reader"))
            (eww-mode-hook nil) (emacsvox-eww-rename-buffer nil)
            (emacsvox-eww-post-hook nil) (emacsvox-eww-pre-process-hook nil)
            (emacsvox-we-xsl-p t) (emacsvox-we-xsl-transform "other")
            (feed "https://example.invalid/orchard")
            file styles)
        (eww-mode)
        (cl-letf (((symbol-function 'browse-url-of-file)
                   (lambda (name)
                     (setq file name)
                     (with-current-buffer page
                       (setq-local eww-data
                                   (list :url (browse-url-file-url file) :title "")))))
                  ((symbol-function 'emacsvox-xslt-region)
                   (lambda (style &rest _)
                     (push style styles)
                     (erase-buffer)
                     (insert "<html><title>Fruit</title><body>Article</body></html>"))))
          (with-temp-buffer
            (insert "Content-Type: text/xml\n\n<rss/>")
            (emacsvox-feeds-render nil feed "rss" nil))
          (should (file-exists-p file))
          (should emacsvox-we-xsl-p)
          (should-not emacsvox-eww-post-hook)
          (with-temp-buffer
            (insert "Content-Type: text/html; charset=utf-8\n\n")
            (insert-file-contents file)
            (eww-render nil (browse-url-file-url file) nil page))
          (should (equal styles '("rss")))
          (should (equal feed (eww-current-url)))
          (should (string-search "Article" (buffer-string)))
          (should-not (file-exists-p file)))))))

(ert-deftest emacsvox-feeds-first-save-needs-no-directory-prompt ()
  "A fresh Emacsvox profile can save its feed list on exit."
  (require 'emacsvox-speak)
  (ert-with-temp-directory root
    (let* ((emacsvox-user-directory (expand-file-name ".emacsvox/" root))
           (file (expand-file-name "saved-feeds" emacsvox-user-directory))
           (emacsvox-feeds '(("Apples" "https://example.invalid/feed" rss)))
           (noninteractive nil))
      (cl-letf (((symbol-function 'y-or-n-p)
                 (lambda (prompt) (ert-fail prompt))))
        (should (eq t (emacsvox--persist-variable 'emacsvox-feeds file))))
      (should-not (find-buffer-visiting file))
      (with-temp-buffer
        (insert-file-contents file)
        (should (equal (read (current-buffer))
                       (list 'setq 'emacsvox-feeds (list 'quote emacsvox-feeds))))))))

(provide 'emacsvox-feeds-tests)
;;; emacsvox-feeds-tests.el ends here

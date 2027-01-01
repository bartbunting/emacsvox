;;; emacsvox-reading-dom-tests.el --- Reading DOM tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Regression coverage for Emacs 30.2 and newer DOM text extraction in reading clients.

;;; Code:

(require 'cl-lib)
(require 'ert)

(defconst emacsvox-test--reading-dom-root
  (expand-file-name
   "../"
   (file-name-directory (or load-file-name buffer-file-name)))
  "Emacsvox checkout root used by reading DOM tests.")

(dolist (module '("integrations/emacsvox-bookshare.el"
                  "integrations/emacsvox-epub.el"
                  "integrations/emacsvox-librivox.el"))
  (load
   (expand-file-name
    module
    (expand-file-name "lisp/" emacsvox-test--reading-dom-root))
   nil nil))

(defconst emacsvox-test--reading-dom-source-files
  '("lisp/integrations/emacsvox-bookshare.el"
    "lisp/integrations/emacsvox-epub.el"
    "lisp/integrations/emacsvox-eww.el"
    "lisp/integrations/emacsvox-librivox.el")
  "Source files migrated from obsolete DOM text APIs.")

(defun emacsvox-test--has-obsolete-dom-text-call-p (file)
  "Return non-nil when FILE uses obsolete dom-text or dom-texts."
  (with-temp-buffer
    (insert-file-contents
     (expand-file-name file emacsvox-test--reading-dom-root))
    ;; Use Lisp syntax without running speech hooks in the scan buffer.
    (delay-mode-hooks (emacs-lisp-mode))
    (goto-char (point-min))
    (catch 'found
      (while (re-search-forward "\\_<dom-texts?\\_>" nil t)
        (unless (save-excursion
                  (nth 8 (syntax-ppss (match-beginning 0))))
          (throw 'found t)))
      nil)))

(ert-deftest emacsvox-reading-dom-uses-supported-text-api ()
  "Reading clients contain no executable obsolete DOM text calls."
  (should-not
   (cl-remove-if-not
    #'emacsvox-test--has-obsolete-dom-text-call-p
    emacsvox-test--reading-dom-source-files)))

(ert-deftest emacsvox-reading-dom-fallback-preserves-text ()
  "Fallback keeps whitespace and order, ignores scripts/comments, and copies text."
  (let ((leaf (copy-sequence "single leaf")))
    (cl-letf (((symbol-function 'dom-inner-text) nil))
      (should (equal "" (emacsvox-dom-inner-text nil)))
      (should (equal " One\n two three "
                     (emacsvox-dom-inner-text
                      '(div nil " One\n" (b nil " two")
                            (script nil "hidden" (span nil "also hidden"))
                            (comment nil "hidden") " three "))))
      (let ((result (emacsvox-dom-inner-text `(p nil ,leaf))))
        (should (equal leaf result))
        (should-not (eq leaf result))))))

(ert-deftest emacsvox-reading-dom-fallback-matches-native ()
  "Compare the fallback with the native Emacs 31 implementation when available."
  (skip-unless (fboundp 'dom-inner-text))
  (dolist (node '(nil (p nil) (p nil "hello")
                 (div nil "one" (b nil "two") " three")
                 (p nil "a" (comment nil "hidden") (script nil "hidden") "b")
                 (script nil "root text") (comment nil "root comment")
                 (p nil (style nil "retained") (br nil) "\tend\n")))
    (let ((expected (dom-inner-text node)))
      (cl-letf (((symbol-function 'dom-inner-text) nil))
        (should (equal expected (emacsvox-dom-inner-text node)))))))

(ert-deftest emacsvox-xslt-works-before-web-editing-loads ()
  "Standalone XML commands can select a stylesheet and display the result."
  (cl-letf (((symbol-value 'emacsvox-we-xsl-transform))
            ((symbol-value 'emacsvox-we-xsl-p))
            ((symbol-function 'read-file-name)
             (lambda (_prompt directory default &rest _)
               (should-not default)
               (expand-file-name "test.xsl" directory))))
    (makunbound 'emacsvox-we-xsl-transform)
    (makunbound 'emacsvox-we-xsl-p)
    (should (equal (emacsvox-xslt-read) (emacsvox-xslt-get "test.xsl")))
    (should (eq 'displayed (emacsvox-xslt-without-xsl 'displayed)))
    (should-not (boundp 'emacsvox-we-xsl-p))))

(ert-deftest emacsvox-bookshare-dom-text-decodes-entities ()
  "Bookshare extracts and decodes XML metadata text."
  (should
   (equal
    (emacsvox-bookshare-dom-clean-text
     '(result nil (title nil "Fish &amp; Chips"))
     'title)
    "Fish & Chips")))

(ert-deftest emacsvox-epub-dom-text-populates-metadata ()
  "EPUB construction extracts title and author with the current DOM API."
  (skip-unless (libxml-available-p))
  (cl-letf (((symbol-function 'emacsvox-epub-do-ls)
             (lambda (&rest _)
               '("OPS/content.opf" "OPS/toc.ncx" "OPS/chapter.xhtml")))
            ((symbol-function 'emacsvox-epub-do-toc)
             (lambda (&rest _) "OPS/toc.ncx"))
            ((symbol-function 'emacsvox-epub-do-opf)
             (lambda (&rest _) "OPS/content.opf"))
            ;; Mock the process boundary, since the DOM helper is inlined
            ;; into byte-compiled callers.
            ((symbol-function 'emacsvox-epub--archive-output)
             (lambda (&rest _)
               (concat "<package><metadata><title>Accessible Emacs</title>"
                       "<creator>Ada Reader</creator></metadata></package>")))
            ((symbol-function 'emacsvox-epub-nav-files)
             (lambda (&rest _) nil)))
    (let ((epub (emacsvox-epub-make-epub "book.epub")))
      (should (equal (emacsvox-epub-title epub) "Accessible Emacs"))
      (should (equal (emacsvox-epub-author epub) "Ada Reader")))))

(ert-deftest emacsvox-librivox-search-handoff ()
  "Empty results and a browser handoff leave no pending actions in EWW."
  (require 'emacsvox-eww)
  (let ((emacsvox-curl "curl") (emacsvox-eww-post-hook nil)
        (emacsvox-speak-messages nil)
        books opened cues)
    (cl-letf (((symbol-function 'g-json-get-result)
               (lambda (_) (list (cons 'books books))))
              ((symbol-function 'emacsvox-icon)
               (lambda (icon &rest _) (push icon cues)))
              ((symbol-function 'browse-url-of-buffer)
               (lambda () (setq opened t))))
      (dolist (empty '(nil []))
        (setq books empty)
        (should-not (emacsvox-librivox-search-by-title "Missing"))
        (should-not opened)
        (should-not cues)
        (should-not emacsvox-eww-post-hook))
      (setq books [((title . "Orchard"))])
      (emacsvox-librivox-search-by-title "Orchard")
      (should opened)
      (should (equal cues '(task-done)))
      (should-not emacsvox-eww-post-hook)
      (cl-letf (((symbol-function 'browse-url-of-buffer)
                 (lambda () (error "Browser unavailable"))))
        (should-error (emacsvox-librivox-search-by-title "Orchard"))
        (should-not emacsvox-eww-post-hook)))))

(ert-deftest emacsvox-librivox-results-history ()
  "Read a search once and keep playback with its page through Back and Forward."
  (skip-unless (libxml-available-p))
  (require 'emacsvox-eww)
  (save-window-excursion
    (with-temp-buffer
      (let ((target (current-buffer)) (eww-mode-hook nil)
            (eww-auto-rename-buffer nil) (emacsvox-eww-rename-buffer nil)
            (emacsvox-eww-post-hook nil) (eww-retrieve-command nil)
            (emacsvox-curl "curl")
            (emacsvox-speak-messages nil) (tts-quiet t)
            (other (make-temp-file "librivox-other" nil ".html"
                                   "<html><body>Other</body></html>"))
            readings)
        (unwind-protect
            (cl-letf (((symbol-function 'g-json-get-result)
                       (lambda (_) '((books . [((title . "Orchard")
                                               (url_rss . "https://example.invalid/rss"))]))))
                      ((symbol-function 'browse-url)
                       (lambda (url &rest _)
                         (with-current-buffer target (eww-browse-url url))))
                      ((symbol-function 'emacsvox-aural--submit-passage)
                       (lambda (text &optional _icon) (push text readings))))
              (eww-mode)
              (switch-to-buffer target)
              (emacsvox-librivox-search-by-title "Pear")
              (should (string-search "Orchard" (car readings)))
              (should (eq emacsvox-we-url-executor #'emacsvox-librivox-play))
              (should-not emacsvox-eww-post-hook)
              (eww-open-file other)
              (should-not emacsvox-we-url-executor)
              (eww-back-url)
              (should (eq emacsvox-we-url-executor #'emacsvox-librivox-play))
              (eww-forward-url)
              (should-not emacsvox-we-url-executor)
              (should (length= readings 1)))
          (delete-file other))))))

(ert-deftest emacsvox-librivox-search-offset-and-genre ()
  "A title prefix requests the offset.  Each genre stays one query value."
  (let ((emacsvox-curl "curl") (current-prefix-arg '(4)) request shown)
    (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "Café"))
              ((symbol-function 'read-number) (lambda (&rest _) 20))
              ((symbol-function 'emacsvox-icon) #'ignore)
              ((symbol-function 'g-json-get-result)
               (lambda (command) (setq request command) '((books . [((title . "Book"))]))))
              ((symbol-function 'emacsvox-librivox--render)
               (lambda (title _ offset) (setq shown (list title offset)))))
      (call-interactively #'emacsvox-librivox-search-by-title)
      (should (equal shown '("Search: title=Café Offset: 20" 20)))
      (should (string-search (shell-quote-argument
                              (emacsvox-librivox-audiobooks-uri "title=Caf%C3%A9" 20)) ; codespell:ignore caf
                             request))
      (emacsvox-librivox-search-by-genre "Children's Books & Adventure")
      (should (string-search
               (shell-quote-argument
                (emacsvox-librivox-audiobooks-uri
                 "genre=Children%27s%20Books%20%26%20Adventure" 0))
               request)))))

(ert-deftest emacsvox-librivox-graphical-search-terms ()
  "Read visible query words without recording them or undoing explicit mutes."
  (skip-unless (and (display-graphic-p) (libxml-available-p)))
  (require 'emacsvox-eww)
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (dolist (cmd '(emacsvox-librivox-search-by-title
                   emacsvox-librivox-search-by-author
                   emacsvox-librivox-search-by-genre))
      (with-temp-buffer
        (let* ((target (current-buffer)) (eww-mode-hook nil)
               (emacsvox-curl "curl")
               (eww-auto-rename-buffer nil) (emacsvox-eww-rename-buffer t)
               (emacsvox-eww-post-hook nil) (eww-retrieve-command nil)
               (emacsvox-speak-messages nil)
               (wide (eq cmd 'emacsvox-librivox-search-by-genre))
               (eww-header-line-format (unless wide "%t"))
               (term (concat "Café & <Red> " (when wide (make-string 86 ?x)) " "
                             (propertize "Pears" 'secret t) " "
                             (propertize "Mint" 'personality 'inaudible))))
          (eww-mode)
          (switch-to-buffer target)
          (setq-local voice-lock-mode t)
          (cl-letf (((symbol-function 'g-json-get-result)
                     (lambda (_) '((books . [((title . "Example"))]))))
                    ((symbol-function 'browse-url)
                     (lambda (url &rest _)
                       (with-current-buffer target (eww-browse-url url)))))
            (let ((out (minibuffer-with-setup-hook
                           (lambda () (insert term) (setq unread-command-events (list ?\r)))
                         (emacsvox-test--command-output cmd))))
              (should (string-search "Example" (car out)))
              (should-not (string-search "Mint" (car out)))
              (should-not (string-search "Pears" (nth 2 out)))
              (should-not (string-search "Pears" (nth 3 out))))
            (should (string-search "Café & <Red>" (buffer-string)))
            (should (string-search "Pears" (buffer-name)))
            (should-not (string-search "Pears" (emacsvox-aural--feedback-buffer-name)))
            (goto-char (point-min))
            (search-forward "Pears")
            (dolist (command (if wide '(emacsvox-speak-line)
                               '(emacsvox-speak-line emacsvox-speak-header-line)))
              (let ((out (emacsvox-test--command-output command)))
                (should (string-search "Pears" (car out)))
                (should-not (string-search "Mint" (car out)))
                (should-not (string-search "Pears" (nth 2 out)))
                (should-not (string-search "Pears" (nth 3 out)))))))))))

(ert-deftest emacsvox-librivox-dom-text-names-playlist ()
  "Librivox derives a filesystem-safe playlist name from RSS text."
  (let ((rss
         (make-temp-file
          "emacsvox-librivox-" nil ".xml"
          "<rss><channel><title>Public Domain Book</title></channel></rss>"))
        (emacsvox-librivox-local-cache temporary-file-directory))
    (unwind-protect
        (cl-letf (((symbol-function 'emacsvox-librivox-ensure-cache)
                   #'ignore))
          (should
           (equal
            (file-name-nondirectory
             (emacsvox-librivox-get-m3u-name rss))
            "Public-Domain-Book.m3u")))
      (delete-file rss))))

(ert-deftest emacsvox-librivox-rss-keeps-visiting-buffer ()
  "Use the downloaded title without opening or closing a file in the editor."
  (skip-unless (libxml-available-p))
  (let* ((rss (make-temp-file "librivox-feed" nil ".rss"
                              "<rss><channel><title>Spring/Summer</title></channel></rss>"))
         (emacsvox-librivox-local-cache temporary-file-directory)
         (editor (find-file-noselect rss))
         (origin (window-buffer)))
    (unwind-protect
        (progn
          (with-current-buffer editor (goto-char (point-max)) (insert "Draft"))
          (should (equal (emacsvox-librivox-get-m3u-name rss)
                         (expand-file-name "Spring-Summer.m3u" temporary-file-directory)))
          (should (eq origin (window-buffer)))
          (should (buffer-live-p editor))
          (with-current-buffer editor
            (should (buffer-modified-p))
            (should (looking-back "Draft" (- (point) 5)))))
      (when (buffer-live-p editor)
        (with-current-buffer editor (set-buffer-modified-p nil))
        (kill-buffer editor))
      (delete-file rss))))

(ert-deftest emacsvox-librivox-opens-configured-cache ()
  "The directory command opens and identifies the configured playlist folder."
  (require 'emacsvox-test-speech)
  (let* ((emacsvox-user-directory (make-temp-file "librivox-folders" t))
         (emacsvox-librivox-local-cache (expand-file-name "Orchard" emacsvox-user-directory))
         (emacsvox-speak-messages nil) opened)
    (unwind-protect
        (save-window-excursion
          (make-directory (expand-file-name "librivox" emacsvox-user-directory))
          (make-directory emacsvox-librivox-local-cache)
          (let* ((unread-command-events (list ?d))
                 (out (emacsvox-test--command-output #'emacsvox-librivox)))
            (setq opened (window-buffer))
            (should (derived-mode-p 'dired-mode))
            (should (file-equal-p default-directory emacsvox-librivox-local-cache))
            (should (string-search "open-object" (car out)))
            (should (string-search "Orchard" (car out)))))
      (when (and (buffer-live-p opened)
                 (eq (buffer-local-value 'major-mode opened) 'dired-mode))
        (kill-buffer opened))
      (delete-directory emacsvox-user-directory t))))

(ert-deftest emacsvox-librivox-playlist-outcomes ()
  "Only play a successful conversion.  Leave an earlier playlist and edits intact."
  (skip-unless (and (libxml-available-p) (file-executable-p "/bin/sh")))
  (let* ((dir (make-temp-file "librivox files " t))
         (default-directory (file-name-as-directory dir))
         (temporary-file-directory default-directory)
         (emacsvox-librivox-local-cache (expand-file-name "My books"))
         (emacsvox-curl (expand-file-name "test download"))
         (emacsvox-xslt (expand-file-name "test convert"))
         (target (expand-file-name "Fruit-Bowl.m3u" emacsvox-librivox-local-cache))
         (url "https://example.invalid/feed?a=1&b=2")
         (track "https://example.invalid/first.mp3")
         editor plays)
    (unwind-protect
        (cl-labels
            ((program (script contents)
               (write-region (concat "#!/bin/sh\n" contents "\n") nil script nil 'quiet)
               (set-file-modes script #o700))
             (fails (reason)
               (let ((err (should-error (emacsvox-librivox-play url) :type 'user-error)))
                 (should (equal reason (error-message-string err))))
               (should-not plays)
               (check-cache "Earlier"))
             (check-cache (expected)
               (with-temp-buffer
                 (insert-file-contents target)
                 (should (equal expected (buffer-string))))
               (should-not (directory-files dir nil "\\.rss\\'"))
               (should-not (directory-files emacsvox-librivox-local-cache
                                            nil "^\\.librivox-"))))
          (make-directory emacsvox-librivox-local-cache)
          (write-region "Earlier" nil target nil 'quiet)
          (cl-letf (((symbol-function 'emacsvox-m-player)
                     (lambda (file kind) (push (list file kind) plays))))
            (program emacsvox-curl "exit 1")
            (program emacsvox-xslt (concat "echo " track))
            (fails "Could not download the LibriVox feed")
            (program emacsvox-curl
                     (concat "for value do :; done\n"
                             "test \"$value\" = '" url "' || exit 1\n"
                             "echo '<rss><channel><title>Fruit Bowl</title></channel></rss>'"))
            (program emacsvox-xslt "echo incomplete; exit 1")
            (fails "Could not convert the LibriVox feed")
            (program emacsvox-xslt "echo '  '")
            (fails "No playable tracks")
            (program emacsvox-xslt (concat "echo " track))
            (setq editor (find-file-noselect target))
            (with-current-buffer editor (goto-char (point-max)) (insert " draft"))
            (fails "Playlist has unsaved edits")
            (with-current-buffer editor
              (should (equal (buffer-string) "Earlier draft"))
              (should (buffer-modified-p))
              (set-buffer-modified-p nil))
            (kill-buffer editor)
            (should-not plays)
            (emacsvox-librivox-play url)
            (should (equal plays (list (list target 'playlist))))
            (check-cache (concat track "\n"))
            (when (eq system-type 'gnu/linux)
              (let ((linked (expand-file-name "saved.m3u")))
                (rename-file target linked)
                (make-symbolic-link linked target)
                (program emacsvox-xslt "echo another.mp3")
                (emacsvox-librivox-play url)
                (should (file-symlink-p target))
                (check-cache "another.mp3\n")))))
      (when (buffer-live-p editor)
        (with-current-buffer editor (set-buffer-modified-p nil))
        (kill-buffer editor))
      (delete-directory dir t))))

(defun emacsvox-test--bookshare-output (reader)
  "Run READER in an isolated library and collect speech and result text."
  (let* ((speaker (make-pipe-process :name "bookshare" :noquery t))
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
         (emacsvox-use-icons t)
         (emacsvox-aural--pending-deliveries (make-hash-table :test #'equal))
         (emacsvox-aural-presentation-history nil)
         (emacsvox-aural-presentation-history-limit 20)
         (emacsvox-aural-diagnostic-log-file (make-temp-file "bookshare-log"))
         (emacsvox-bookshare-directory (make-temp-file "bookshare" t))
         (emacsvox-bookshare-downloads-directory emacsvox-bookshare-directory)
         (emacsvox-bookshare-user-id "account@example.invalid")
         (emacsvox-bookshare-api-key "test-access-key")
         (emacsvox-bookshare-md5-cached-token "test-digest")
         (emacsvox-bookshare-last-action-uri nil)
         (emacsvox-bookshare-categories nil)
         (current-prefix-arg nil)
         writes plans
         (emacsvox-aural-plan-presented-hook
          (list (lambda (plan) (push plan plans)))))
    (unwind-protect
        (with-temp-buffer
          (emacsvox-bookshare-mode)
          (cl-letf (((symbol-function 'tts-voice-reset-code) (lambda () ""))
                    ((symbol-function 'process-send-string)
                     (lambda (target text)
                       (when (eq speaker target) (push text writes))))
                    ((symbol-function 'emacsvox-bookshare-get-result)
                     (lambda (_cmd) (ert-fail "Unexpected Bookshare request"))))
            (funcall reader)
            (emacsvox-aural-flush-pending-deliveries speaker)
            (list (apply #'concat (nreverse writes)) (nreverse plans)
                  (buffer-string) emacsvox-aural-presentation-history
                  (with-temp-buffer
                    (insert-file-contents emacsvox-aural-diagnostic-log-file)
                    (buffer-string)))))
      (delete-process speaker)
      (delete-file emacsvox-aural-diagnostic-log-file)
      (delete-directory emacsvox-bookshare-directory t))))

(ert-deftest emacsvox-bookshare-key-stays-out-of-results ()
  "Read status and messages without storing account details on the text."
  (dolist (request '(("reference/category/list" "" t)
                     ("book/searchFTS/title" "Harbour")))
    (let ((output
           (emacsvox-test--bookshare-output
            (lambda ()
              (let ((inhibit-read-only t))
                (erase-buffer)
                (setq emacsvox-bookshare-last-action-uri
                      (apply #'emacsvox-bookshare-rest-endpoint request))
                (emacsvox-bookshare-bookshare-handler
                 '(bookshare nil (messages nil (string nil "No matches"))
                             (status-code nil "200")))
                (goto-char (point-min))
                (emacsvox-speak-line))))))
      (dolist (record output)
        (let ((text (prin1-to-string record)))
          (should (string-match-p "No matches" text))
          (should-not (string-match-p "test-access-key\\|account" text))))
      (should (string-match-p "Status Code: 200" (nth 2 output)))
      (when (equal "Harbour" (cadr request))
        (should (string-match-p "title Harbour" (car output)))))))

(ert-deftest emacsvox-bookshare-key-after-cancelled-filter ()
  "After cancelling the category choice, plus pages the previous search."
  (let* (request
         (output
          (emacsvox-test--bookshare-output
           (lambda ()
             (setq emacsvox-bookshare-last-action-uri
                   (emacsvox-bookshare-rest-endpoint "book/searchFTS/title" "Bay"))
             (cl-letf (((symbol-function 'emacsvox-bookshare-get-result)
                        (lambda (cmd)
                          (setq request cmd)
                          (if (string-search "/reference/" cmd)
                              '(bookshare nil (result nil (name nil "Sample")))
                            '(bookshare nil (messages nil (string nil "Next page"))))))
                       ((symbol-function 'read-from-minibuffer)
                        (lambda (&rest _) "Harbour"))
                       ((symbol-function 'completing-read)
                        (lambda (_ categories &rest _)
                          (should (equal categories '("Sample")))
                          (signal 'quit nil))))
               (let ((last-input-event ?t) (current-prefix-arg '(4)))
                 (condition-case nil
                     (progn (call-interactively (key-binding "t"))
                            (ert-fail "Expected the category prompt"))
                   (quit nil)))
               (let ((last-input-event ?+))
                 (call-interactively (key-binding "+"))))))))
    (should (string-search "/title/Bay/page/2/for/account" request))
    (should (string-search "test-access-key" request))
    (should (string-search "Next page" (car output)))
    (should-not (string-search "test-access-key" (prin1-to-string output)))))

(defun emacsvox-test--bookshare-results ()
  "Render three titles with different availability and an expanded middle one."
  (make-directory (emacsvox-bookshare-generate-directory "Beta" "Snow Day") t)
  (write-region "Archive" nil
                (emacsvox-bookshare-generate-target "Gamma" "Night") nil 'quiet)
  (let ((inhibit-read-only t))
    (emacsvox-bookshare-bookshare-handler
     '(bookshare nil
       (book nil (list nil
                  (result nil (id nil "1") (title nil "Blue") (author nil "Alpha"))
                  (result nil (id nil "2") (title nil "Snow Day") (author nil "Beta"))
                  (result nil (id nil "3") (title nil "Night") (author nil "Gamma"))))))
    (goto-char (point-min))
    (search-forward "Snow Day")
    (end-of-line)
    (insert "\n" (propertize "    A short story" 'id "2" 'metadata t))
    (goto-char (point-min))))

(ert-deftest emacsvox-bookshare-result-navigation ()
  "Move by title across details, with one ordered cue and a stable book ID."
  (dolist (step '(("n" nil "1" "Blue" "select-object")
                  ("n" "Blue" "2" "Snow Day" "item")
                  ("n" "Snow" "3" "Night" "select-object")
                  ("M-n" "A short" "3" "Night" "select-object")
                  ("p" "Night" "2" "Snow Day" "item")
                  ("p" "By Beta" "1" "Blue" "select-object")
                  ("M-p" "Snow" "1" "Blue" "select-object")))
    (pcase-let* ((`(,key ,from ,id ,title ,cue) step)
                 (result
                  (emacsvox-test--bookshare-output
                   (lambda ()
                     (emacsvox-test--bookshare-results)
                     (when from (search-forward from))
                     (call-interactively (key-binding (kbd key)))
                     (should (bolp))
                     (should (equal id (emacsvox-bookshare-get-id))))))
                 (wire (car result))
                 (plan (car (cadr result)))
                 (context (emacsvox-aural-concrete-plan-context plan)))
      (should (string-match "^s$" wire))
      (should (string-match cue wire (match-end 0)))
      (should (string-match-p title wire (match-end 0)))
      (should (= 1 (cl-count-if
                    (lambda (line) (string-match-p "select-object\\|item\\.ogg" line))
                    (split-string wire "\n"))))
      (should (eq 'bookshare (plist-get context :module)))
      (should (eq 'navigation (plist-get context :occasion)))
      (should (equal (list 'bookshare-result id)
                     (emacsvox-aural-concrete-plan-object-id plan)))
      (should (memq 'focus-entered
                    (plist-get (emacsvox-aural-concrete-plan-facts plan) :events))))))

(ert-deftest emacsvox-bookshare-result-boundaries ()
  "An absent result leaves point and speech alone."
  (let ((result
         (emacsvox-test--bookshare-output
          (lambda ()
            (dolist (step '(("n") ("p") ("p" "Blue") ("n" "Night")))
              (when (cadr step)
                (unless (text-property-not-all (point-min) (point-max) 'id nil)
                  (emacsvox-test--bookshare-results))
                (search-forward (cadr step)))
              (let ((here (point)))
                (should-error (call-interactively (key-binding (car step)))
                              :type 'user-error)
                (should (= here (point)))))))))
    (should (string-empty-p (car result)))
    (should-not (cadr result))))

(ert-deftest emacsvox-bookshare-expand-once ()
  "Space keeps the search and the identity of the book throughout its details."
  (let* ((calls 0)
         (result
          (emacsvox-test--bookshare-output
           (lambda ()
             (let ((inhibit-read-only t))
               (emacsvox-bookshare-bookshare-handler
                '(bookshare nil (book nil (list nil
                                (result nil (id nil "1") (title nil "Harbour")
                                        (author nil "North"))
                                (result nil (id nil "2") (title nil "Lake")
                                        (author nil "South")))))))
             (goto-char (point-min))
             (setq emacsvox-bookshare-last-action-uri
                   (emacsvox-bookshare-rest-endpoint "book/browse/latest" ""))
             (let ((search emacsvox-bookshare-last-action-uri)
                   (command (key-binding " ")))
               (cl-letf (((symbol-function 'emacsvox-bookshare-get-result)
                          (lambda (request)
                            (cl-incf calls)
                            (should (string-search "/book/id/1/for/" request))
                            '(bookshare nil
                              (book nil
                               (metadata nil (summary nil "Winter reading")
                                         (download-format nil "daisy")))))))
                 (search-forward "Harbour")
                 (let ((title (point)))
                   (call-interactively command)
                   (let ((detail (point)))
                     (should (looking-at-p "    Summary:"))
                     (should (equal "1" (emacsvox-bookshare-get-id)))
                     (should (equal "Harbour" (emacsvox-bookshare-get-title)))
                     (call-interactively command)
                     (should (= detail (point))))
                   (search-forward "Winter")
                   (should (equal "North" (emacsvox-bookshare-get-author)))
                   (call-interactively command)
                   (goto-char title)
                   (call-interactively command)
                   (should (= title (point)))
                   (should (= calls 1))
                   (should (equal search emacsvox-bookshare-last-action-uri)))
                 (call-interactively (key-binding "n"))
                 (should (equal "2" (emacsvox-bookshare-get-id)))))))))
    (let* ((wire (car result))
           (plan (car (cadr result)))
           (context (emacsvox-aural-concrete-plan-context plan)))
      (should (string-match "^s$" wire))
      (should (string-match "open-object" wire (match-end 0)))
      (should (string-match "Winter reading" wire (match-end 0)))
      (should (string-match "daisy" wire (match-end 0)))
      (should (string-match "large-movement" wire (match-end 0)))
      (should-not (string-match-p "open-object" wire (match-end 0)))
      (should (eq 'bookshare (plist-get context :module)))
      (should (eq 'inspection (plist-get context :occasion)))
      (should (equal '(bookshare-result "1")
                     (emacsvox-aural-concrete-plan-object-id plan))))))

(ert-deftest emacsvox-bookshare-expand-failure ()
  "Reject a non-result and leave a failed expansion available to retry."
  (let ((result
         (emacsvox-test--bookshare-output
          (lambda ()
            (emacsvox-test--bookshare-results)
            (let ((command (key-binding " ")))
              (should-error (call-interactively command) :type 'user-error)
              (search-forward "Blue")
              (let ((before (buffer-string)) (here (point)))
                (cl-letf (((symbol-function 'emacsvox-bookshare-get-result)
                           (lambda (_request) nil)))
                  (should-error (call-interactively command))
                  (should (equal-including-properties before (buffer-string)))
                  (should (= here (point))))))))))
    (should-not (string-match-p "open-object\\|large-movement" (car result)))))

(ert-deftest emacsvox-bookshare-unpack-retries-after-failure ()
  "A rejected password leaves the archive and title available for retry."
  (skip-unless (and (executable-find "zip") (executable-find "unzip")))
  (emacsvox-test--bookshare-output
   (lambda ()
     (emacsvox-test--bookshare-results)
     (search-forward "Night")
     (let ((target (expand-file-name "Night story.zip" default-directory))
           (directory (emacsvox-bookshare-get-directory))
           (command (key-binding "U"))
           (password "invalid")
           (inhibit-read-only t)
           messages)
       (put-text-property (line-beginning-position) (line-end-position)
                          'target target)
       (write-region "A chapter" nil "story.xml" nil 'quiet)
       (should (equal 0 (call-process "zip" nil nil nil
                                      "-P" "example pass" target "story.xml")))
       (cl-letf (((symbol-function 'emacsvox-bookshare-get-auth-info)
                  (lambda () (cons "example" password)))
                 ((symbol-function 'message)
                  (lambda (format-string &rest args)
                    (when format-string
                      (push (apply #'format-message format-string args) messages)))))
         (should-error (call-interactively command) :type 'user-error)
         (should-not (file-exists-p directory))
         (should (file-exists-p target))
         (should (eq 'bold (get-text-property (point) 'face)))
         (should (eq 'select-object (get-text-property (point) 'auditory-icon)))
         (should-not (member "Unpacked content." messages))
         (setq password "example pass")
         (call-interactively command)
         (should (file-exists-p (expand-file-name "story.xml" directory)))
         (should (eq 'highlight (get-text-property (point) 'face)))
         (should (eq 'item (get-text-property (point) 'auditory-icon)))
         (should (= 1 (cl-count "Unpacked content." messages :test #'equal)))
         (should-error (call-interactively command))
         (should (file-exists-p (expand-file-name "story.xml" directory))))))))

(ert-deftest emacsvox-bookshare-braille-and-daisy ()
  "Download both formats without overwriting one or repeating completion."
  (dolist (order '(("B" "D") ("D" "B")))
    (let* (requests messages
           (output
            (emacsvox-test--bookshare-output
             (lambda ()
               (emacsvox-test--bookshare-results)
               (search-forward "Blue")
               (end-of-line)
               (cl-letf (((symbol-function 'emacsvox-bookshare-download-internal)
                          (lambda (url path)
                            (should (string-match "/1/version/\\([01]\\)/" url))
                            (let ((version (match-string 1 url)))
                              (push (cons version path) requests)
                              (write-region version nil path nil 'quiet))
                            0))
                         ((symbol-function 'message)
                          (lambda (fmt &rest args)
                            (when fmt (push (apply #'format fmt args) messages)))))
                 (dolist (key order)
                   (call-interactively (key-binding key)))
                 (should (= 2 (length requests)))
                 (should-not (equal (cdar requests) (cdadr requests)))
                 (dolist (request requests)
                   (should (equal (car request)
                                  (with-temp-buffer
                                    (insert-file-contents (cdr request))
                                    (buffer-string)))))
                 (should (eolp))
                 (beginning-of-line)
                 (should (equal (emacsvox-bookshare-get-target)
                                (cdr (assoc "1" requests)))))))))
      (should (= 2 (cl-count-if (lambda (text)
                                  (string-prefix-p "Downloaded content" text))
                                messages)))
      (should-not (seq-some (lambda (text) (string-prefix-p "Downloading" text))
                            messages))
      (should (= 2 (cl-count-if
                    (lambda (line) (string-match-p "task-done" line))
                    (split-string (car output) "\n")))))))

(ert-deftest emacsvox-bookshare-download-needs-a-result ()
  "Download keys do not attempt a request from a heading or a missing ID."
  (let ((result
         (emacsvox-test--bookshare-output
          (lambda ()
            (cl-letf (((symbol-function 'emacsvox-bookshare-download-internal)
                       (lambda (&rest _) (ert-fail "No book selected"))))
              (dolist (key '("D" "B" "3" "A"))
                (should-error (call-interactively (key-binding key)) :type 'user-error))
              (let ((inhibit-read-only t))
                (emacsvox-bookshare-result-handler
                 '(result nil (title nil "Unlisted") (author nil "North")))
                (beginning-of-line))
              (dolist (key '("D" "B" "3" "A"))
                (should-error (call-interactively (key-binding key)) :type 'user-error)))))))
    (should (string-empty-p (car result)))
    (should-not (cadr result))))

(ert-deftest emacsvox-bookshare-download-checks-the-response ()
  "Keep an error page or empty transfer out of the local library."
  (skip-unless (and emacsvox-curl (executable-find "zip")))
  (let ((output
         (emacsvox-test--bookshare-output
          (lambda ()
            (emacsvox-test--bookshare-results)
            (search-forward "Blue")
            (let* ((reply (expand-file-name "reply.zip"))
                   (target (emacsvox-bookshare-generate-target "Alpha" "Blue" "brf"))
                   (command (key-binding "B"))
                   (emacsvox-bookshare-curl-options " --silent --proto =file "))
              (cl-letf (((symbol-function 'emacsvox-bookshare-download-url)
                         (lambda (&rest _) (concat "file://" reply))))
                (dolist (contents '("Access denied" ""))
                  (write-region contents nil reply nil 'quiet)
                  (should-error (call-interactively command))
                  (should-not (file-exists-p target))
                  (should-not (get-text-property (point) 'auditory-icon)))
                (delete-file reply)
                (should-error (call-interactively command))
                (should-not (file-exists-p target))
                (write-region "Text" nil "book.brf" nil 'quiet)
                (should (equal 0 (call-process "zip" nil nil nil
                                               "-q" reply "book.brf")))
                (call-interactively command)
                (should (file-exists-p target))
                (cl-flet ((contents (file)
                             (with-temp-buffer
                               (insert-file-contents-literally file)
                               (buffer-string))))
                  (should (equal (contents reply) (contents target))))
                (should (eq 'bold (get-text-property (point) 'face)))))))))
    (should (= 1 (cl-count-if
                  (lambda (line) (string-match-p "task-done" line))
                  (split-string (car output) "\n"))))))

(ert-deftest emacsvox-bookshare-action-reads-the-first-result ()
  "Read the title itself when the reply starts with a list."
  (let* ((output
          (emacsvox-test--bookshare-output
           (lambda ()
             (let ((last-input-event ?l))
               (cl-letf (((symbol-function 'emacsvox-bookshare-get-result)
                          (lambda (_)
                            '(bookshare nil
                              (book nil (list nil
                                (result nil (id nil "31") (title nil "Lake")
                                        (author nil "Lee"))))))))
                 (call-interactively (key-binding "l"))
                 (should (equal "31" (emacsvox-bookshare-get-id))))))))
         (wire (car output))
         (plan (car (cadr output)))
         (context (emacsvox-aural-concrete-plan-context plan)))
    (should (string-match "^s$" wire))
    (should (string-match "task-done" wire (match-end 0)))
    (should (string-match-p "Lake .*Lee" wire (match-end 0)))
    (should (eq 'bookshare (plist-get context :module)))
    (should (eq 'state-change (plist-get context :occasion)))
    (should (memq 'operation-completed
                  (plist-get (emacsvox-aural-concrete-plan-facts plan) :events)))))

(ert-deftest emacsvox-bookshare-action-status ()
  "Report refused requests without a success cue or a second status message."
  (dolist (status '("403" "200"))
    (let* (messages
           (output
            (emacsvox-test--bookshare-output
             (lambda ()
               (let ((last-input-event ?l))
                 (setq emacsvox-bookshare-last-action-uri "previous")
                 (cl-letf (((symbol-function 'emacsvox-bookshare-get-result)
                            (lambda (_)
                              (list 'bookshare nil (list 'status-code nil status))))
                           ((symbol-function 'message)
                            (lambda (fmt &rest args)
                              (when fmt (push (apply #'format fmt args) messages)))))
                   (call-interactively (key-binding "l"))
                   (should (eq (equal status "403")
                               (equal "previous" emacsvox-bookshare-last-action-uri))))))))
           (events (plist-get (emacsvox-aural-concrete-plan-facts
                               (car (cadr output))) :events)))
      (should-not (seq-some (lambda (text) (string-search status text)) messages))
      (should (string-search status (car output)))
      (if (equal status "403")
          (progn (should (memq 'operation-failed events))
                 (should-not (string-search "task-done" (car output))))
        (should (memq 'operation-completed events))
        (should (string-search "task-done" (car output)))))))

(ert-deftest emacsvox-bookshare-action-failure ()
  "A failed request does not move point or append an empty page."
  (let ((result
         (emacsvox-test--bookshare-output
          (lambda ()
            (emacsvox-test--bookshare-results)
            (search-forward "Blue")
            (let ((last-input-event ?l)
                  (before (buffer-string))
                  (here (point)))
              (cl-letf (((symbol-function 'emacsvox-bookshare-get-result)
                         (lambda (_) '(error nil "No reply"))))
                (should-error (call-interactively (key-binding "l")))
                (should (= here (point)))
                (should (equal-including-properties before (buffer-string)))))))))
    (should-not (string-search "task-done" (car result)))))

(defun emacsvox-test--bookshare-render (reader)
  "Call READER with a sample directory and a local stand-in for xsltproc."
  (unless (and (executable-find "cat") (file-executable-p "/bin/sh"))
    (ert-skip "Needs a local shell and cat"))
  (let* ((directory (make-temp-file "bookshare-render" t))
         (default-directory (file-name-as-directory directory))
         (emacsvox-xslt (expand-file-name "transform"))
         (emacsvox-bookshare-html-to-text-command "cat")
         (emacsvox-eww-post-hook nil)
         (emacsvox-speak-messages nil)
         (tts-quiet t))
    (unwind-protect
        (progn
          (write-region "Input" nil "book.xml" nil 'quiet)
          (write-region "#!/bin/sh\nprintf '%s\\n' '<html><body>Sample book</body></html>'\n"
                        nil emacsvox-xslt nil 'quiet)
          (set-file-modes emacsvox-xslt #o700)
          (save-window-excursion
            (funcall reader directory)))
      (delete-directory directory t))))

(ert-deftest emacsvox-xslt-region-preview-keeps-the-draft-and-selection ()
  "Transform just the selection and leave the source intact on success and error."
  (emacsvox-test--bookshare-render
   (lambda (_directory)
     (write-region "#!/bin/sh\ncat\n" nil emacsvox-xslt nil 'quiet)
     (with-temp-buffer
       (buffer-enable-undo)
       (insert "Before\n<p>Red &amp; green</p>\nAfter")
       (goto-char (point-min))
       (forward-line)
       (push-mark (pos-eol) nil t)
       (let ((src (current-buffer)) (text (buffer-string))
             (here (point)) (there (mark)) (undo buffer-undo-list)
             (emacsvox-we-xsl-p t) preview)
         (dolist (modified '(nil t))
           (set-buffer-modified-p modified)
           (cl-letf (((symbol-function 'browse-url-of-buffer)
                      (lambda ()
                        (should-not (eq src (current-buffer)))
                        (should-not buffer-file-name)
                        (should-not emacsvox-we-xsl-p)
                        (setq preview (buffer-string)))))
             (emacsvox-xslt-view-region "example.xsl" there here t))
           (should (equal preview "<p>Red & green</p>"))
           (cl-letf (((symbol-function 'browse-url-of-buffer)
                      (lambda () (error "Browser unavailable"))))
             (should-error (emacsvox-xslt-view-region "example.xsl" here there)))
           (should (buffer-live-p src))
           (should (eq src (current-buffer)))
           (should (equal text (buffer-string)))
           (should (eq undo buffer-undo-list))
           (should (eq modified (buffer-modified-p)))
           (should (= here (point)))
           (should (= there (mark)))
           (should mark-active)
           (should emacsvox-we-xsl-p)
           (should-not emacsvox-eww-post-hook)))))))

(ert-deftest emacsvox-xslt-region-preview-avoids-an-existing-eww-buffer ()
  "Do not let EWW overwrite a draft with the default browser buffer name."
  (skip-unless (libxml-available-p))
  (skip-when (get-buffer "*eww*"))
  (require 'eww)
  (emacsvox-test--bookshare-render
   (lambda (_directory)
     (with-temp-buffer
       (rename-buffer "*eww*")
       (switch-to-buffer (current-buffer))
       (setq-local browse-url-new-window-flag nil)
       (insert "Unsaved selection")
       (let ((original (current-buffer)) (before (buffer-list))
             (eww-mode-hook nil) (eww-browse-url-new-window-is-tab nil)
             (browse-url-handlers nil) (eww-auto-rename-buffer nil)
             (emacsvox-eww-rename-buffer nil) preview)
         (unwind-protect
             (progn
               (emacsvox-xslt-view-region "example.xsl" (point-min) (point-max))
               (setq preview (window-buffer))
               (should (eq original (get-buffer "*eww*")))
               (should (equal (buffer-string) "Unsaved selection"))
               (should-not (memq preview before))
               (with-current-buffer preview
                 (should (derived-mode-p 'eww-mode))
                 (should (string-match-p "Sample[ \n]+book" (buffer-string)))))
           (when (and (buffer-live-p preview) (not (memq preview before)))
             (kill-buffer preview))))))))

(ert-deftest emacsvox-xslt-converters-return-independent-results ()
  "Do not replace another conversion, an edited result or an unrelated draft."
  (skip-when (get-buffer " *xslt result*"))
  (skip-unless (executable-find "curl"))
  (emacsvox-test--bookshare-render
   (lambda (_)
     (let ((draft (get-buffer-create " *xslt result*"))
           (url (browse-url-file-url (expand-file-name "book.xml")))
           (program (expand-file-name "Reader's converter"))
           results)
       (unwind-protect
           (progn
             (with-current-buffer draft (insert "Other work"))
             (copy-file emacsvox-xslt program)
             (let ((emacsvox-xslt program))
               (dolist (fn '(emacsvox-xslt-url emacsvox-xslt-xml-url))
                 (let ((result (funcall fn "Book's style.xsl" url)))
                   (should-not (eq draft result))
                   (should-not (memq result results))
                   (push result results)
                   (with-current-buffer result
                     (should (looking-at "<html>"))
                     (when (eq fn 'emacsvox-xslt-xml-url)
                       (should-not (string-search url (buffer-string))))
                     (insert "My notes\n"))))
               (dolist (result results)
                 (should (with-current-buffer result (string-prefix-p "My notes" (buffer-string)))))
               (should (equal "Other work" (with-current-buffer draft (buffer-string))))
               (let ((before (buffer-list)))
                 (cl-letf (((symbol-function 'shell-command-on-region)
                            (lambda (&rest _) (error "Interrupted"))))
                   (should-error (emacsvox-xslt-xml-url "style.xsl" url)))
                 (should-not (cl-find-if
                              (lambda (buf) (string-prefix-p " *xslt result*" (buffer-name buf)))
                              (seq-difference (buffer-list) before))))))
         (dolist (buf (cons draft results))
           (when (buffer-live-p buf) (kill-buffer buf))))))))

(ert-deftest emacsvox-xslt-preview-keeps-paths-together ()
  "Send a spaced or quoted filename to the converter as one argument."
  (emacsvox-test--bookshare-render
   (lambda (_)
     (let ((input (expand-file-name "Fruit's page.xml"))
           (style (expand-file-name "Table of contents.xsl"))
           (emacsvox-xslt (expand-file-name "Reader's converter"))
           shown)
       (with-temp-file input (insert "<page/>"))
       (with-temp-file emacsvox-xslt
         (insert "#!/bin/sh\nfor arg do printf '%s\\n' \"$arg\"; done\n"))
       (set-file-modes emacsvox-xslt #o700)
       (cl-letf (((symbol-function 'browse-url-of-buffer)
                  (lambda () (setq shown (split-string (buffer-string) "\n" t)))))
         (emacsvox-xslt-view-file style input)
         (should (equal (last shown 2) (list style input)))
         (with-temp-buffer
           (insert "<page/>")
           (emacsvox-xslt-view-region style (point-min) (point-max)))
         (should (equal (last shown 2) (list style "-"))))))))

(ert-deftest emacsvox-bookshare-extract-keeps-the-reader-with-its-page ()
  "Release the extract on failure and keep a delayed page file until rendering."
  (require 'emacsvox-eww)
  (dolist (outcome '(fail render close))
    (emacsvox-test--bookshare-render
     (lambda (directory)
       (let ((target (generate-new-buffer " *sample extract*"))
             (result (generate-new-buffer " *transformed extract*"))
             (eww-mode-hook nil) (emacsvox-eww-rename-buffer nil)
             (eww-retrieve-command '("delayed-reader"))
             (browse-url-temp-dir directory)
             (emacsvox-eww-post-hook (list #'ignore))
             file spoken)
         (unwind-protect
             (progn
               (switch-to-buffer target)
               (eww-mode)
               (with-current-buffer result (insert "<html><body>Extract</body></html>"))
               (cl-letf (((symbol-function 'emacsvox-bookshare-extract-xml)
                          (lambda (_) result))
                         ((symbol-function 'browse-url-of-file)
                          (lambda (path)
                            (setq file path)
                            (when (eq outcome 'fail) (error "Browser unavailable"))
                            (with-current-buffer target
                              (setq-local eww-data (list :url (browse-url-file-url path)
                                                         :title "Extract")))))
                         ((symbol-function 'emacsvox-aural--submit-passage)
                          (lambda (&rest _) (push (current-buffer) spoken))))
                 (if (eq outcome 'fail)
                     (should-error (emacsvox-bookshare-extract-and-view "file:///book#p"))
                   (emacsvox-bookshare-extract-and-view "file:///book#p"))
                 (should-not (buffer-live-p result))
                 (should (equal emacsvox-eww-post-hook (list #'ignore)))
                 (should-not spoken)
                 (unless (eq outcome 'fail)
                   (should (file-exists-p file))
                   (if (eq outcome 'close)
                       (kill-buffer target)
                     (with-current-buffer target (run-hooks 'eww-after-render-hook))
                     (should (equal spoken (list target)))))
                 (should-not (file-exists-p file))))
           (dolist (buf (list target result))
             (when (buffer-live-p buf) (kill-buffer buf)))))))))

(ert-deftest emacsvox-xslt-failures-do-not-open-or-replace-content ()
  "Reject missing, empty and partial conversions before touching the source."
  (require 'emacsvox-eww)
  (emacsvox-test--bookshare-render
   (lambda (_)
     (let ((converter emacsvox-xslt) (file (expand-file-name "book.xml"))
           (emacsvox-eww-post-hook (list #'ignore)) opened)
       (cl-letf (((symbol-function 'browse-url-of-buffer) (lambda () (setq opened t))))
         (dolist (case '(missing partial empty))
           (let ((emacsvox-xslt (unless (eq case 'missing) converter))
                 (reason (pcase case ('missing "xsltproc") ('partial "failed") (_ "no output"))))
             (write-region (if (eq case 'partial)
                               "#!/bin/sh\nprintf 'incomplete\\n'\nexit 4\n"
                             "#!/bin/sh\nprintf '  \\n'\n")
                           nil converter nil 'quiet)
             (with-temp-buffer
               (insert "Original document")
               (set-buffer-modified-p nil)
               (goto-char (point-min))
               (dolist (action (list (lambda () (emacsvox-xslt-view-file "test.xsl" file))
                                     (lambda () (emacsvox-xslt-view-xml "test.xsl" file))
                                     (lambda () (emacsvox-xslt-view-region "test.xsl" 1 (point-max)))
                                     (lambda () (emacsvox-xslt-region "test.xsl" 1 (point-max)))
                                     (lambda ()
                                       (let ((emacsvox-eww-pre-process-hook
                                              (list (emacsvox-xslt-make-xsl-transformer "test.xsl"))))
                                         (unwind-protect (emacsvox-eww-run-pre-process-hook)
                                           (should-not emacsvox-eww-pre-process-hook))))))
                 (let ((failure (should-error (funcall action) :type 'user-error)))
                   (should (string-search reason (error-message-string failure)))
                   (should-not opened)
                   (should (equal "Original document" (buffer-string)))
                   (should-not (buffer-modified-p))
                   (should (= (point) 1))
                   (should (equal emacsvox-eww-post-hook (list #'ignore)))))))))))))

(ert-deftest emacsvox-xslt-pipeline-stops-at-the-failed-stage ()
  "A later stage must not hide an error or leave a partial web filter."
  (require 'emacsvox-we)
  (require 'emacsvox-eww)
  (emacsvox-test--bookshare-render
   (lambda (_)
     (write-region (concat "#!/bin/sh\nfor arg do\n"
                           "  case \"$arg\" in bad.xsl) echo partial; exit 4;; esac\n"
                           "done\nprintf 'Converted\\n'\n")
                   nil emacsvox-xslt nil 'quiet)
     (dolist (bad '(0 1))
       (let* ((url "https://example.invalid/page")
              (specs (cl-loop for i from 0 to 1
                              collect (list (if (= i bad) "bad.xsl" "ok.xsl") "//p")))
              (emacsvox-eww-post-hook (list #'ignore))
              (emacsvox-we-filters-rename-buffer t)
              (emacsvox-eww-pre-process-hook nil)
              opened)
         (with-temp-buffer
           (insert "Header\n\nDocument")
           (goto-char 9)
           (cl-letf (((symbol-function 'emacsvox-eww--browse-with-transform)
                      (lambda (_url transform) (funcall transform))))
             (should-error (emacsvox-we-xslt-pipeline-filter specs url) :type 'user-error))
           (should (equal (buffer-string) "Header\n\nDocument"))
           (should (= (point) 9))
           (should (equal emacsvox-eww-post-hook (list #'ignore))))
         (cl-letf (((symbol-function 'url-retrieve-synchronously)
                    (lambda (_url)
                      (with-current-buffer (generate-new-buffer " *sample retrieval*")
                        (insert "Header\n\nDocument")
                        (current-buffer))))
                   ((symbol-function 'browse-url-of-buffer) (lambda () (setq opened t))))
           (should-error (emacsvox-xslt-pipeline-url specs url) :type 'user-error)
           (should-not opened)))))))

(ert-deftest emacsvox-bookshare-owned-render-buffers ()
  "Neither Bookshare reader can overwrite another buffer named Full Text."
  (skip-when (get-buffer "Full Text"))
  (dolist (reader '(emacsvox-bookshare-eww emacsvox-bookshare-fulltext))
    (emacsvox-test--bookshare-render
     (lambda (directory)
       (let ((original (generate-new-buffer "Full Text"))
             shown contents)
         (unwind-protect
             (progn
               (with-current-buffer original (insert "Other work"))
               (cl-letf (((symbol-function 'browse-url-of-buffer)
                          (lambda (&rest _) (setq contents (buffer-string))))
                         ((symbol-function 'emacsvox-icon) #'ignore)
                         ((symbol-function 'emacsvox-speak-mode-line) #'ignore))
                 (funcall reader directory)
                 (when (eq reader 'emacsvox-bookshare-fulltext)
                   (setq shown (current-buffer) contents (buffer-string))))
               (should (string-match-p "Sample book" contents))
               (should (eq original (get-buffer "Full Text")))
               (with-current-buffer original (should (equal "Other work" (buffer-string)))))
           (when (buffer-live-p shown) (kill-buffer shown))
           (when (buffer-live-p original) (kill-buffer original))))))))

(ert-deftest emacsvox-bookshare-failed-transform ()
  "An error from either converter cannot become the displayed book."
  (emacsvox-test--bookshare-render
   (lambda (directory)
     (let ((selected (window-buffer))
           (before (buffer-list))
           (transform emacsvox-xslt)
           (emacsvox-xslt (executable-find "false"))
           (emacsvox-eww-post-hook (list #'ignore)))
       (unwind-protect
           (cl-letf (((symbol-function 'browse-url-of-buffer)
                      (lambda (&rest _) (ert-fail "Unexpected page"))))
             (dolist (command '(emacsvox-bookshare-fulltext emacsvox-bookshare-eww))
               (should-error (funcall command directory) :type 'user-error)
               (should (eq selected (window-buffer)))
               (should (equal emacsvox-eww-post-hook (list #'ignore))))
             (let ((emacsvox-xslt transform)
                   (emacsvox-bookshare-html-to-text-command "false"))
               (should-error (emacsvox-bookshare-fulltext directory) :type 'user-error)
               (should (eq selected (window-buffer)))))
         (dolist (buffer (seq-difference (buffer-list) before))
           (when (string-prefix-p "Full Text" (buffer-name buffer))
             (kill-buffer buffer))))))))

(ert-deftest emacsvox-bookshare-spaced-stylesheet ()
  "Keep a stylesheet and input under a directory with spaces together."
  (emacsvox-test--bookshare-render
   (lambda (_)
     (let ((book (expand-file-name "Some Book"))
           contents)
       (make-directory book)
       (write-region "Style" nil (expand-file-name "daisyTransform.xsl" book) nil 'quiet)
       (write-region "Input" nil (expand-file-name "the book.xml" book) nil 'quiet)
       (write-region "#!/bin/sh\n[ \"$#\" = 4 ] && [ -f \"$3\" ] && cat \"$4\"\n"
                     nil emacsvox-xslt nil 'quiet)
       (cl-letf (((symbol-function 'browse-url-of-buffer)
                  (lambda (&rest _) (setq contents (buffer-string)))))
         (emacsvox-bookshare-eww book))
       (should (equal contents "Input"))))))

(ert-deftest emacsvox-bookshare-page-history ()
  "Leaving a DAISY book clears its identity.  Back restores the document."
  (skip-unless (libxml-available-p))
  (emacsvox-test--bookshare-render
   (lambda (directory)
     (with-temp-buffer
       (let ((target (current-buffer))
             (eww-mode-hook nil)
             (eww-auto-rename-buffer nil)
             (emacsvox-eww-rename-buffer nil)
             (previous default-directory)
             (book (expand-file-name "Library")))
         (make-directory book)
         (write-region "Book" nil (expand-file-name "book.xml" book) nil 'quiet)
         (eww-mode)
         (switch-to-buffer target)
         (cl-labels ((render (name)
                       (let ((data (generate-new-buffer " *daisy-test*")))
                         (with-current-buffer data
                           (insert "Content-Type: text/html; charset=utf-8\n\n"
                                   "<html><head><title>" name "</title></head>"
                                   "<body>" name "</body></html>")
                           (goto-char (point-min)))
                         (with-current-buffer target
                           (eww (concat "file:///tmp/" name ".html") nil data)))))
           (cl-letf (((symbol-function 'browse-url-of-buffer)
                      (lambda () (render "Book")))
                     ((symbol-function 'emacsvox-icon) #'ignore)
                     ((symbol-function 'emacsvox-speak-mode-line) #'ignore)
                     ((symbol-function 'emacsvox-speak-header-line) #'ignore))
             (emacsvox-bookshare-eww book)
             (should (equal emacsvox-bookshare-this-book book))
             (render "Other")
             (should-not emacsvox-bookshare-this-book)
             (should (equal previous default-directory))
             (eww-back-url)
             (should (equal emacsvox-bookshare-this-book book))
             (should (equal default-directory (file-name-as-directory book)))
             (should (string-match-p "Book" (buffer-string)))
             (should (emacsvox-eww-current-dom))
             (eww-forward-url)
             (should-not emacsvox-bookshare-this-book)
             (should (string-match-p "Other" (buffer-string))))))))))

(ert-deftest emacsvox-bookshare-failed-mark-does-not-follow-other-pages ()
  "Cancel a DAISY mark request even if conversion or the browser fails."
  (emacsvox-test--bookshare-render
   (lambda (directory)
     (let ((emacsvox-eww-marks (make-hash-table :test #'equal))
           (emacsvox-eww-post-hook (list #'ignore)))
       (puthash "Place" (make-emacsvox-eww-mark :type 'daisy :book directory :point 4)
                emacsvox-eww-marks)
       (let ((emacsvox-xslt (executable-find "false")))
         (should-error (emacsvox-eww-open-mark "Place") :type 'user-error)
         (should (equal emacsvox-eww-post-hook (list #'ignore))))
       (dolist (outcome '(error quit external))
         (cl-letf (((symbol-function 'browse-url-of-buffer)
                    (lambda ()
                      (pcase outcome
                        ('error (error "Browser failed"))
                        ('quit (signal 'quit nil))
                        ('external t)))))
           (condition-case nil
               (emacsvox-eww-open-mark "Place")
             ((error quit) nil))
           (should (equal emacsvox-eww-post-hook (list #'ignore)))))))))

(ert-deftest emacsvox-bookshare-delayed-mark ()
  "Only the requested page can consume a delayed DAISY mark."
  (dolist (outcome '(open navigate close))
    (emacsvox-test--bookshare-render
     (lambda (directory)
       (let* ((target (generate-new-buffer " *delayed-book*"))
              (eww-mode-hook nil)
              (emacsvox-eww-rename-buffer nil)
              (eww-retrieve-command '("delayed-reader"))
              (emacsvox-eww-marks (make-hash-table :test #'equal))
              (browse-url-temp-dir directory)
              file spoken)
         (unwind-protect
             (progn
               (switch-to-buffer target)
               (eww-mode)
               (puthash "Place" (make-emacsvox-eww-mark
                                 :type 'daisy :book directory :point 7)
                        emacsvox-eww-marks)
               (cl-letf (((symbol-function 'browse-url-of-file)
                          (lambda (name)
                            (setq file name)
                            (with-current-buffer target
                              (setq-local eww-data
                                          (list :url (browse-url-file-url file)
                                                :title "Book")))))
                         ((symbol-function 'emacsvox-speak-mode-line) #'ignore)
                         ((symbol-function 'emacsvox-speak-header-line) #'ignore)
                         ((symbol-function 'emacsvox-aural-submit)
                          (lambda (text &rest args)
                            (when (eq (plist-get args :occasion) 'navigation)
                              (push (list (point) (substring-no-properties text)
                                          (plist-get args :module))
                                    spoken))))
                         ((symbol-function 'emacsvox-icon) #'ignore))
                 (emacsvox-eww-open-mark "Place")
                 (should (file-exists-p file))
                 (should-not emacsvox-eww-post-hook)
                 (if (eq outcome 'close)
                     (kill-buffer target)
                   (when (eq outcome 'navigate)
                     (setq eww-data (list :url "file:///other.html" :title "Other")))
                   (let ((inhibit-read-only t))
                     (insert "First\nSecond")
                     (goto-char 1))
                   (run-hooks 'eww-after-render-hook)
                   (should (eq (and emacsvox-bookshare-this-book t)
                               (eq outcome 'open))))
                 (should (equal spoken (when (eq outcome 'open) '((7 "Second" bookshare)))))
                 (should-not (file-exists-p file))))
           (when (buffer-live-p target) (kill-buffer target))))))))

(ert-deftest emacsvox-bookshare-empty-list-has-a-readable-result ()
  "Read an empty list once and keep a supplied explanation or error."
  (dolist (reply '(("<book><list/></book>" "No Bookshare results")
                   ("<book><list>  </list></book>" "No Bookshare results")
                   ("<status-code>200</status-code><book><list/></book>"
                    "No Bookshare results")
                   ("<book><page>1</page><num-pages>0</num-pages><list/></book>"
                    "No Bookshare results")
                   ("<status-code>200</status-code><messages><string>Try again</string></messages><list/>"
                    "Try again")
                   ("<messages><string>Nothing matches</string></messages><book><list/></book>"
                    "Nothing matches")
                   ("<status-code>403</status-code><book><list/></book>" "403")))
    (let* ((response (with-temp-buffer
                       (insert "<bookshare>" (car reply) "</bookshare>")
                       (libxml-parse-xml-region (point-min) (point-max))))
           (output
            (emacsvox-test--bookshare-output
             (lambda ()
               (let ((last-input-event ?l))
                 (cl-letf (((symbol-function 'emacsvox-bookshare-get-result)
                            (lambda (_) response)))
                   (call-interactively (key-binding "l"))
                   (should (looking-at-p (concat ".*" (cadr reply)))))))))
           (wire (car output))
           (plan (car (cadr output)))
           (facts (emacsvox-aural-concrete-plan-facts plan)))
      (should (string-match (cadr reply) wire))
      (should-not (string-match-p (cadr reply) wire (match-end 0)))
      (should-not (plist-get facts :line-condition))
      (should (eq 'bookshare (plist-get (emacsvox-aural-concrete-plan-context plan)
                                        :module)))
      (if (equal (cadr reply) "No Bookshare results")
          (should (memq 'operation-completed (plist-get facts :events)))
        (should-not (string-search "No Bookshare results" (nth 2 output)))))))

(ert-deftest emacsvox-bookshare-download-queues-confirmation-after-stop ()
  "Keep one completion cue and identify the transfer on a shared speaker."
  (skip-unless (display-graphic-p))
  (dolist (key '("D" "B" "A" "3"))
    (ert-info (key)
      (let* ((result
              (emacsvox-test--bookshare-output
               (lambda ()
                 (emacsvox-test--bookshare-results)
                 (search-forward "Blue")
                 (end-of-line)
                 (let ((tts-notify-process tts-speaker-process)
                       (emacsvox-speak-messages t) (emacsvox-last-message nil)
                       (inhibit-message nil))
                   (cl-letf (((symbol-function 'emacsvox-bookshare-download-internal)
                              (lambda (_url path)
                                (write-region "Archive" nil path nil 'quiet)
                                0)))
                     (call-interactively (key-binding key)))))))
             (wire (car result)))
        (should (string-match "task-done" wire))
        (should-not (string-match-p "^s$" wire (match-end 0)))
        (should-not (string-match-p "task-done" wire (match-end 0)))
        (should (string-match "Downloaded content" wire (match-end 0)))
        (should-not (string-match-p "Downloaded content" wire (match-end 0)))
        (let* ((plan (car (last (cadr result))))
               (context (emacsvox-aural-concrete-plan-context plan)))
          (should (eq (plist-get context :module) 'bookshare))
          (should (eq (plist-get context :occasion) 'state-change))
          (should (memq 'operation-completed
                        (plist-get (emacsvox-aural-concrete-plan-facts plan) :events))))))))

(ert-deftest emacsvox-bookshare-downloading-keeps-an-unpacked-book-ready ()
  "An additional archive must not make an unpacked book sound unavailable."
  (dolist (key '("B" "D" "A" "3"))
    (ert-info (key)
      (let* ((result
              (emacsvox-test--bookshare-output
               (lambda ()
                 (emacsvox-test--bookshare-results)
                 (search-forward "Snow Day")
                 (should (eq (get-text-property (point) 'face) 'highlight))
                 (end-of-line)
                 (cl-letf (((symbol-function 'emacsvox-bookshare-download-internal)
                            (lambda (_url path)
                              (write-region "Archive" nil path nil 'quiet)
                              0)))
                   (call-interactively (key-binding key)))
                 (goto-char (point-min))
                 (search-forward "Blue")
                 (call-interactively #'emacsvox-bookshare-next-result)
                 (should (looking-at "Snow Day"))
                 (should (eq (get-text-property (point) 'face) 'highlight)))))
             (wire (car result)))
        (should (string-match "task-done" wire))
        (should (string-match "item" wire (match-end 0)))
        (should-not (string-match-p "select-object" wire (match-end 0)))
        (should (string-match-p "Snow Day" wire (match-end 0)))))))

(ert-deftest emacsvox-bookshare-refreshed-archives-keep-the-download-cue ()
  "Read each format's result after refresh and keep the DAISY unpack target."
  (dolist (key '("D" "B" "A" "3"))
    (ert-info (key)
      (let* ((result
              (emacsvox-test--bookshare-output
               (lambda ()
                 (emacsvox-test--bookshare-results)
                 (search-forward "Blue")
                 (beginning-of-line)
                 (let ((daisy (emacsvox-bookshare-get-target))
                       (inhibit-read-only t))
                   (should-not (get-text-property (point) 'face))
                   (cl-letf (((symbol-function 'emacsvox-bookshare-download-internal)
                              (lambda (_url path)
                                (write-region "Archive" nil path nil 'quiet)
                                0)))
                     (call-interactively (key-binding key)))
                   (erase-buffer)
                   (emacsvox-test--bookshare-results)
                   (search-forward "Blue")
                   (beginning-of-line)
                   (should (equal daisy (emacsvox-bookshare-get-target)))
                   (should (eq (get-text-property (point) 'face) 'bold))
                   (call-interactively #'emacsvox-speak-line)))))
             (wire (car result)))
        (should (string-match "task-done" wire))
        (should (string-match "select-object" wire (match-end 0)))
        (should (string-match-p "Blue" wire (match-end 0)))))))

(ert-deftest emacsvox-bookshare-retry-confirms-only-a-completed-download ()
  "Announce the chosen path with one completion cue only after a saved retry."
  (skip-unless (display-graphic-p))
  (dolist (key '("D" "A" "3"))
    (dolist (choice '(alternate original failed))
      (ert-info ((format "%s retry=%s" key choice))
        (let* ((attempts 0) (success (not (eq choice 'failed))) original
               (result
                (emacsvox-test--bookshare-output
                 (lambda ()
                   (emacsvox-test--bookshare-results)
                   (search-forward "Blue")
                   (end-of-line)
                   (let ((tts-notify-process tts-speaker-process)
                         (emacsvox-speak-messages t) (emacsvox-last-message nil)
                         (default-directory (file-name-as-directory emacsvox-bookshare-directory))
                         (kill-ring nil) (minibuffer-history nil)
                         (unread-command-events
                          (if (eq choice 'original) (list 13 7)
                            (append (kbd "C-a C-k") "Retry.zip" '(13 7))))
                         (inhibit-message nil))
                     (cl-letf (((symbol-function 'emacsvox-bookshare-download-internal)
                                (lambda (_url path)
                                  (cl-incf attempts)
                                  (if (= attempts 1) (progn (setq original path) 1)
                                    (should (equal path (if (eq choice 'original)
                                                            original "Retry.zip")))
                                    (if success
                                        (progn (write-region "Saved" nil path nil 'quiet) 0)
                                      1)))))
                       (if success (call-interactively (key-binding key))
                         (should-error (call-interactively (key-binding key)))))
                     (beginning-of-line)
                     (should (eq (get-text-property (point) 'face)
                                 (and (eq choice 'original) 'bold)))
                     (should (eq success (file-regular-p
                                          (if (eq choice 'original) original "Retry.zip"))))))))
               (wire (car result)))
          (should (= attempts 2))
          (if (not success)
              (should-not (string-match-p "task-done\\|Downloaded to" wire))
            (should (string-match "task-done" wire))
            (should-not (string-match-p "^s$\\|task-done" wire (match-end 0)))
            (should (string-match "Downloaded to " wire (match-end 0)))
            (should (string-search (if (eq choice 'original) original "Retry.zip")
                                   wire (match-end 0)))
            (should-not (string-match-p "Downloaded to" wire (match-end 0)))
            (let ((plan (car (last (cadr result)))))
              (should (eq (plist-get (emacsvox-aural-concrete-plan-context plan) :module)
                          'bookshare))
              (should (memq 'operation-completed
                            (plist-get (emacsvox-aural-concrete-plan-facts plan) :events))))))))))

(ert-deftest emacsvox-xslt-download-failures-stop-before-conversion ()
  "A converter must not see a failed or empty download as a complete page."
  (emacsvox-test--bookshare-render
   (lambda (_)
     (let ((url (browse-url-file-url (expand-file-name "book.xml")))
           (curl (expand-file-name "curl"))
           (before (buffer-list)))
       (dolist (outcome '(missing failed empty))
         (let ((original (symbol-function 'executable-find))
               (reason (pcase outcome ('missing "curl") ('failed "retrieve") (_ "body"))))
           (with-temp-file curl
             (insert "#!/bin/sh\n"
                     (if (eq outcome 'failed)
                         "printf '<html><body>Incomplete</body></html>'\nexit 18\n"
                       "exit 0\n")))
           (set-file-modes curl #o700)
           (cl-letf (((symbol-function 'executable-find)
                      (lambda (name &rest options)
                        (if (equal "curl" name) (unless (eq outcome 'missing) curl)
                          (apply original name options)))))
             (let ((error (should-error (emacsvox-xslt-url "example.xsl" url) :type 'user-error)))
               (should (string-search reason (error-message-string error)))))
           (should-not (cl-find-if
                        (lambda (buf) (string-prefix-p " *xslt result*" (buffer-name buf)))
                        (seq-difference (buffer-list) before)))))))))

(ert-deftest emacsvox-xslt-pipeline-checks-the-response-and-releases-it ()
  "An HTTP error can have a body that a converter would accept."
  (require 'emacsvox-eww)
  (emacsvox-test--bookshare-render
   (lambda (_)
     (let ((url "https://example.invalid/book")
           (specs '(("example.xsl" "//p")))
           (emacsvox-eww-post-hook (list #'ignore)))
       (dolist (status '(404 200))
         (let (retrieval opened)
           (cl-letf (((symbol-function 'url-retrieve-synchronously)
                      (lambda (_)
                        (setq retrieval (generate-new-buffer " *Sample response*"))
                        (with-current-buffer retrieval
                          (setq-local url-http-response-status status)
                          (insert "Content-Type: text/html\r\n\r\n<p>Sample</p>"))
                        retrieval))
                     ((symbol-function 'browse-url-of-buffer)
                      (lambda () (setq opened (buffer-string)))))
             (if (= status 404)
                 (let ((error (should-error (emacsvox-xslt-pipeline-url specs url)
                                            :type 'user-error)))
                   (should (string-search "404" (error-message-string error)))
                   (should-not opened))
               (emacsvox-xslt-pipeline-url specs url t)
               (should (string-prefix-p "<html>" opened)))
             (should-not (buffer-live-p retrieval))
             (should (equal emacsvox-eww-post-hook (list #'ignore))))))))))

(ert-deftest emacsvox-bookshare-contents-handler-stays-with-its-page ()
  "A failed preview cannot redirect other links.  Back restores the handler."
  (skip-unless (libxml-available-p))
  (require 'emacsvox-eww)
  (require 'emacsvox-test-speech)
  (emacsvox-test--bookshare-render
   (lambda (directory)
     (let* ((book (expand-file-name "Sue's book" directory))
            (document (expand-file-name "the book.xml" book))
            (other (expand-file-name "other.html" directory))
            (target (expand-file-name "book.xml" directory))
            (eww-auto-rename-buffer nil) (emacsvox-eww-rename-buffer nil)
            (eww-header-line-format "%t ") (eww-retrieve-command nil)
            (eww-mode-hook nil) (eww-browse-url-new-window-is-tab nil)
            (browse-url-handlers nil) (browse-url-new-window-flag t)
            (emacsvox-eww-post-hook (list #'ignore))
            (tts-quiet nil) page)
       (make-directory book)
       (with-temp-file other (insert "<html><body>Another page</body></html>"))
       (with-temp-file emacsvox-xslt
         (insert "#!/bin/sh\nfor file do :; done\ntest -f \"$file\" || exit 1\n"
                 "printf '<html><head><title>Orchard</title></head><body>Mango</body></html>'\n"))
       (with-temp-buffer
         (switch-to-buffer (current-buffer))
         (insert (propertize "Fruit" 'target target 'directory book))
         (goto-char (point-min))
         (use-local-map emacsvox-bookshare-mode-map)
         (let ((command (key-binding (kbd "RET"))))
           (should-error (call-interactively command) :type 'user-error)
           (should-error (emacsvox-bookshare-view-at-point) :type 'user-error)
           (with-temp-file document (insert "<book/>"))
           (let ((emacsvox-xslt nil))
             (should-error (call-interactively command) :type 'user-error)
             (should-error (emacsvox-bookshare-toc book) :type 'user-error))
           (should (equal emacsvox-eww-post-hook (list #'ignore)))
           (unwind-protect
               (let ((out (emacsvox-test--command-output command)))
                 (setq page (window-buffer))
                 (should (equal emacsvox-eww-post-hook (list #'ignore)))
                 (should (string-search "/open-object." (car out)))
                 (should (string-search "Orchard" (car out)))
                 (with-current-buffer page
                   (should (string-search "Mango" (buffer-string)))
                   (should (eq emacsvox-we-url-executor #'emacsvox-bookshare-url-executor))
                   (let ((emacsvox-eww-post-hook nil))
                     (eww-open-file other)
                     (should-not emacsvox-we-url-executor)
                     (eww-back-url)
                     (should (eq emacsvox-we-url-executor #'emacsvox-bookshare-url-executor))
                     (eww-forward-url)
                     (should-not emacsvox-we-url-executor))))
             (when (buffer-live-p page) (kill-buffer page)))))))))

(ert-deftest emacsvox-bookshare-ranges-stop-at-the-next-marker-or-book-end ()
  "Keep inline page breaks, nested text and the final page in reading order."
  (skip-unless (and emacsvox-xslt (executable-find emacsvox-xslt) (libxml-available-p)))
  (require 'emacsvox-eww)
  (let* ((directory (make-temp-file "bookshare-pages-" t))
         (file (expand-file-name "Sue's pages.xml" directory))
         (link (concat (browse-url-file-url file) "?"))
         (emacsvox-bookshare-browser-function 'eww-browse-url)
         (eww-retrieve-command nil) (eww-mode-hook nil) (emacsvox-we-xsl-p nil)
         (emacsvox-eww-post-hook nil) (emacsvox-eww-rename-buffer nil)
         (eww-browse-url-new-window-is-tab nil) (eww-auto-rename-buffer nil)
         (browse-url-new-window-flag t) (browse-url-handlers nil)
         (shr-width 70) (shr-use-fonts nil) (tts-quiet t))
    (unwind-protect
        (save-window-excursion
          (dolist (edition '(legacy modern prefixed))
            (with-temp-file file
              (insert (pcase edition
                        ('legacy "<dtbook3>")
                        ('modern "<dtbook xmlns='http://www.daisy.org/z3986/2005/dtbook/'>")
                        ('prefixed "<dtbook xmlns:dtb='http://www.daisy.org/z3986/2005/dtbook/'>"))
                      "<book><p>Before <pagenum>1</pagenum>Yellow <em>Mango "
                      "<pagenum>2</pagenum>Green</em> Apple</p><p>Then "
                      "<pagenum>5</pagenum>Last <strong>Rose</strong></p></book>"
                      (if (eq edition 'legacy) "</dtbook3>" "</dtbook>"))
              (when (eq edition 'prefixed)
                (goto-char (point-min))
                (while (re-search-forward "</?" nil t) (insert "dtb:"))))
            (dolist (range '(("1" "1" "Yellow Mango") ("2" "2" "Green Apple Then")
                             ("5" "5" "Last Rose") ("1" "5" "Yellow Mango 2 Green Apple Then 5 Last Rose")
                             ("9" "9" nil) ("2" "1" nil)))
              (let ((numbers (copy-sequence range)) (expected (nth 2 range))
                    (before (buffer-list)) spoken page)
                (unwind-protect
                    (cl-letf (((symbol-function 'read-from-minibuffer)
                               (lambda (&rest _) (pop numbers)))
                              ((symbol-function 'emacsvox-eww--read-first-window)
                               (lambda ()
                                 (setq page (current-buffer))
                                 (push (string-join (split-string (buffer-string)) " ") spoken))))
                      (if expected
                          (progn
                            (emacsvox-bookshare-url-executor link)
                            (should (equal spoken (list expected))))
                        (let ((failure (should-error (emacsvox-bookshare-url-executor link)
                                                     :type 'user-error)))
                          (should (string-search "Page range" (error-message-string failure)))
                          (should-not spoken)))
                      (should-not emacsvox-eww-post-hook))
                  (when (and (buffer-live-p page) (not (memq page before)))
                    (kill-buffer page)))))))
      (delete-directory directory t))))

(ert-deftest emacsvox-bookshare-contents-link-reads-only-the-selected-section ()
  "Follow an encoded chapter name and retain the boundaries between paragraphs."
  (skip-unless (and emacsvox-xslt (executable-find emacsvox-xslt) (libxml-available-p)))
  (require 'emacsvox-eww)
  (require 'emacsvox-test-speech)
  (let* ((directory (make-temp-file "bookshare-toc-" t))
         (file (expand-file-name "Sue's book.xml" directory))
         (emacsvox-bookshare-browser-function 'eww-browse-url)
         (eww-retrieve-command nil) (eww-mode-hook nil) (emacsvox-we-xsl-p nil)
         (emacsvox-eww-post-hook nil) (emacsvox-eww-rename-buffer nil)
         (eww-browse-url-new-window-is-tab nil) (eww-auto-rename-buffer nil)
         (browse-url-new-window-flag t) (browse-url-handlers nil)
         (shr-width 70) (shr-use-fonts nil) (emacsvox-speak-messages nil)
         (before (buffer-list)) toc page)
    (save-window-excursion
      (unwind-protect
          (progn
            (with-temp-file file
              (insert "<dtb:dtbook xmlns:dtb='http://www.daisy.org/z3986/2005/dtbook/'>"
                      "<dtb:book><dtb:bodymatter><dtb:level2 id='été'><dtb:h2>Summer</dtb:h2>"
                      "<dtb:p>Red</dtb:p><dtb:p>Apples</dtb:p></dtb:level2>"
                      "<dtb:level2 id='other'><dtb:h2>Autumn</dtb:h2></dtb:level2>"
                      "</dtb:bodymatter></dtb:book></dtb:dtbook>"))
            (emacsvox-bookshare-toc directory)
            (setq toc (window-buffer))
            (switch-to-buffer toc)
            (goto-char (point-min))
            (search-forward "Summer")
            (goto-char (match-beginning 0))
            (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
              (let ((wire (car (emacsvox-test--command-output (key-binding (kbd "RET"))))))
                (setq page (window-buffer))
                (should-not (eq page toc))
                (should (string-search "Apples" wire))
                (should-not (string-match-p "Autumn\\|Matching" wire))
                (with-current-buffer page
                  (should (equal "Summer Red Apples"
                                 (string-join (split-string (buffer-string)) " "))))))
            (let ((failure (should-error
                            (emacsvox-bookshare-extract-xml
                             (concat (browse-url-file-url file) "#missing"))
                            :type 'user-error)))
              (should (string-search "Section unavailable" (error-message-string failure)))))
        (dolist (buffer (list page toc))
          (when (and (buffer-live-p buffer) (not (memq buffer before))) (kill-buffer buffer)))
        (delete-directory directory t)))))

(ert-deftest emacsvox-xslt-entities-stay-inside-the-selection ()
  "Each entity shrinks without bringing the following text into range."
  (dolist (backward '(nil t))
    (with-temp-buffer
      (insert "&lt;")
      (let ((start (point)) end)
        (insert "&lt;&lt;&gt;&AMP;&amp;lt;")
        (setq end (point))
        (insert "&gt;&amp;")
        (emacsvox-xslt-unescape-charent (if backward end start) (if backward start end))
        (should (equal "&lt;<<>&AMP;&lt;&gt;&amp;" (buffer-string)))))))

(ert-deftest emacsvox-xslt-region-keeps-xml-names-and-rejects-malformed-input ()
  "Read case-sensitive XML and namespaces as in the file preview."
  (skip-unless (and emacsvox-xslt (executable-find emacsvox-xslt)))
  (ert-with-temp-directory directory
    (let ((style (expand-file-name "read.xsl" directory))
          (file (expand-file-name "fruit.xml" directory))
          (xml (concat "<Fruit xmlns:w='urn:fruit'><Name fruitID='A'>Pears</Name>"
                       "<w:Name>Été</w:Name></Fruit>"))
          previews)
      (with-temp-file style
        (insert "<xsl:stylesheet version='1.0' xmlns:xsl='http://www.w3.org/1999/XSL/Transform'"
                " xmlns:w='urn:fruit'><xsl:output method='text'/><xsl:template match='/'>"
                "Fruit <xsl:value-of select='/Fruit/Name'/>|<xsl:value-of select='/Fruit/w:Name'/>"
                "|<xsl:value-of select='/Fruit/Name/@fruitID'/></xsl:template></xsl:stylesheet>"))
      (with-temp-file file (insert xml))
      (cl-letf (((symbol-function 'browse-url-of-buffer)
                 (lambda () (push (buffer-string) previews))))
        (emacsvox-xslt-view-file style file)
        (with-temp-buffer
          (insert "Before" xml "After")
          (emacsvox-xslt-view-region style (- (point-max) 5) 7))
        (with-temp-buffer
          (insert "<Fruit><Name>Partial</Fruit>")
          (should-error (emacsvox-xslt-view-region style 1 (point-max)) :type 'user-error))
        (should (equal previews '("Fruit Pears|Été|A" "Fruit Pears|Été|A")))))))

(ert-deftest emacsvox-xslt-diagnostics-avoid-drafts-and-edited-results ()
  "Reuse unchanged converter diagnostics without appending to other work."
  (skip-when (get-buffer "*xslt errors*"))
  (emacsvox-test--bookshare-render
   (lambda (_)
     (let ((draft (get-buffer-create "*xslt errors*"))
           (emacsvox-xslt-keep-errors t)
           (emacsvox-xslt--last-errors nil)
           first)
       (unwind-protect
           (progn
             (with-current-buffer draft (insert "Unrelated work"))
             (cl-labels ((fail ()
                           (with-temp-buffer
                             (insert "Sample")
                             (should-error (emacsvox-xslt--convert "echo Failed >&2; exit 1")
                                           :type 'user-error))
                           (car emacsvox-xslt--last-errors)))
               (setq first (fail))
               (should-not (eq first draft))
               (should (eq first (fail)))
               (with-current-buffer first
                 (should (= 2 (how-many "Failed" (point-min) (point-max))))
                 (erase-buffer)
                 (insert "My notes"))
               (should-not (eq first (fail)))
               (should (equal "My notes" (with-current-buffer first (buffer-string))))
               (should (equal "Unrelated work" (with-current-buffer draft (buffer-string))))))
         (dolist (buffer (list draft first (car emacsvox-xslt--last-errors)))
           (when (buffer-live-p buffer) (kill-buffer buffer))))))))

(ert-deftest emacsvox-xslt-uses-byte-offsets-in-raw-responses ()
  "Do not change the surrounding bytes or the buffer representation."
  (skip-unless (and emacsvox-xslt (executable-find emacsvox-xslt)))
  (ert-with-temp-directory directory
    (let ((style (expand-file-name "value.xsl" directory))
          (emacsvox-xslt-options "--nonet --novalid"))
      (with-temp-file style
        (insert "<xsl:stylesheet version='1.0' xmlns:xsl='http://www.w3.org/1999/XSL/Transform'>"
                "<xsl:output method='text' encoding='UTF-8'/><xsl:template match='/'>"
                "café:<xsl:value-of select='/name'/></xsl:template></xsl:stylesheet>"))
      (dolist (multibyte '(nil t))
        (dolist (end-text '("|After the selection" "" nil))
          (with-temp-buffer
            (set-buffer-multibyte multibyte)
            (cl-flet ((text (s) (if multibyte s (encode-coding-string s 'utf-8-unix))))
              (insert (text "日本語|"))
              (let ((start (point)) end)
                (insert (text "<name>日 café</name>"))
                (setq end (point))
                (when end-text (insert (text end-text)))
                (goto-char start)
                (set-buffer-modified-p nil)
                (if end-text
                    (emacsvox-xslt-region style end start nil t)
                  (emacsvox-xslt--pipeline
                   (list (list style "//*")) "https://example.invalid/" t))
                (should (eq multibyte enable-multibyte-characters))
                (should-not (buffer-modified-p))
                (should (= (point) start))
                (should (equal (buffer-string)
                               (text (concat "日本語|café:日 café" end-text))))))))))))

(provide 'emacsvox-reading-dom-tests)
;;; emacsvox-reading-dom-tests.el ends here

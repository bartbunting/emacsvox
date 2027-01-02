;;; emacsvox-epub-tests.el --- EPUB integration tests -*- lexical-binding: t; -*-

;;; Commentary:

;; EPUB archive boundaries, saved filename compatibility and commands.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'ert-x)
(require 'emacsvox-reading-dom-tests)

(defvar locate-command)
(defvar locate-make-command-line)

(defun emacsvox-test--epub-create (directory name &optional omit-opf)
  "Create a small EPUB named NAME in DIRECTORY; optionally OMIT-OPF."
  (let* ((default-directory (file-name-as-directory directory))
         (book (expand-file-name name))
         (members
          `(("OPS/package.opf" . ,(concat "<package><metadata>"
                                        "<title>Fixture Book</title>"
                                        "<creator>Fixture Author</creator>"
                                        "</metadata></package>"))
            ("OPS/toc.ncx" . ,(concat "<ncx><navMap><navPoint>"
                                    "<content src=\"chapter one's [1].xhtml\"/>"
                                    "</navPoint></navMap></ncx>"))
            ("OPS/chapter one's [1].xhtml"
             . "<html><body><p>Fixture chapter.</p><p>Saved place.</p></body></html>"))))
    (make-directory (expand-file-name "OPS") t)
    (when omit-opf (setq members (cdr members)))
    (dolist (entry members)
      (with-temp-file (expand-file-name (car entry)) (insert (cdr entry))))
    (should (zerop (apply #'call-process "zip" nil nil nil
                         "-q" book (mapcar #'car members))))
    book))

(ert-deftest emacsvox-epub-legacy-filenames-decode-without-a-shell ()
  "Decode saved filename syntax without expansions or subprocesses."
  (cl-letf (((symbol-function 'shell-command-to-string)
             (lambda (&rest _) (ert-fail "Filename decoding invoked a shell"))))
    (dolist (file '("/tmp/plain.epub" "/tmp/a b's;$(printf expanded).epub"
                    "/tmp/back\\slash.epub" "/tmp/line\nbreak.epub"))
      (should (equal (emacsvox-epub-shell-unquote (shell-quote-argument file t))
                     file)))
    (should-error (emacsvox-epub-shell-unquote "missing;printf injected"))))

(ert-deftest emacsvox-epub-real-archive-handles-literal-and-legacy-paths ()
  "Read real metadata and chapter names through raw and legacy entry points."
  (skip-unless (and (executable-find "zip") emacsvox-epub-unzip
                    emacsvox-epub-zipinfo (libxml-available-p)))
  (let ((directory (make-temp-file "emacsvox-epub-" t)))
    (unwind-protect
        (let ((book (emacsvox-test--epub-create
                     directory "a book's;$cash.epub")))
          (cl-letf (((symbol-function 'shell-command)
                     (lambda (&rest _) (ert-fail "Archive reader invoked a shell")))
                    ((symbol-function 'shell-command-to-string)
                     (lambda (&rest _) (ert-fail "Archive reader invoked a shell"))))
            (dolist (name (list book (shell-quote-argument book)))
              (let ((epub (emacsvox-epub-make-epub name)))
                (should (equal (emacsvox-epub-path epub) book))
                (should (equal (emacsvox-epub-title epub) "Fixture Book"))
                (should (equal (emacsvox-epub-author epub) "Fixture Author"))
                (should (equal (emacsvox-epub-html epub) '("OPS/chapter one's [1].xhtml")))
                (should (equal (emacsvox-epub-navs epub) '("OPS/chapter one's [1].xhtml")))
                (with-current-buffer
                    (emacsvox-epub-get-contents epub "OPS/chapter one's [1].xhtml")
                  (unwind-protect
                      (should (string-match-p "Fixture chapter" (buffer-string)))
                    (kill-buffer)))))))
      (delete-directory directory t))))

(ert-deftest emacsvox-epub-native-legacy-filenames-decode-without-a-shell ()
  "Native Windows quoting round-trips without executing cmd."
  (let ((system-type 'windows-nt))
    (cl-letf (((symbol-function 'w32-shell-dos-semantics) (lambda () t)))
      (dolist (file '("C:/Books/a book.epub" "C:/Books/a%book!^.epub"
                      "C:\\Books\\a book.epub" "C:\\Books\\"))
        (should (equal (emacsvox-epub-shell-unquote (shell-quote-argument file))
                       file))))))

(ert-deftest emacsvox-epub-custom-archive-templates-receive-one-literal-path ()
  "Preserve explicit command templates while quoting the filename input."
  (skip-unless (and (not (eq system-type 'windows-nt)) (executable-find "sh")))
  (let* ((shell-file-name (executable-find "sh"))
         (shell-command-switch "-c")
         (file "/missing/a book';printf injected;#.epub")
         (emacsvox-epub-ls-command "printf '%%s\\n' %s")
         (emacsvox-epub-toc-command "printf '%%s\\n' %s")
         (emacsvox-epub-opf-command "printf '%%s\\n' %s"))
    (should (equal (emacsvox-epub-do-ls file) (list file)))
    (should (equal (emacsvox-epub-do-toc file) file))
    (should (equal (emacsvox-epub-do-opf file) file))))

(ert-deftest emacsvox-epub-dired-open-and-legacy-mark-use-the-same-book ()
  "Dired can open a literal filename and an old mark reuses its buffer."
  (skip-unless (and (executable-find "zip") emacsvox-epub-unzip
                    emacsvox-epub-zipinfo (libxml-available-p)))
  (let ((directory (make-temp-file "emacsvox-epub-" t))
        (eww-mode-hook nil)
        (emacsvox-eww-post-hook nil)
        output)
    (unwind-protect
        (save-window-excursion
          (let ((book (emacsvox-test--epub-create directory "a book's;$cash.epub")))
            (with-temp-buffer
              (setq major-mode 'dired-mode)
              (cl-letf (((symbol-function 'dired-get-filename) (lambda (&rest _) book))
                        ((symbol-function 'shell-command-to-string)
                         (lambda (&rest _) (ert-fail "Dired EPUB open invoked a shell")))
                        ((symbol-function 'emacsvox-speak-load-directory-settings) #'ignore)
                        ((symbol-function 'emacsvox-speak-mode-line) #'ignore)
                        ((symbol-function 'emacsvox-icon) #'ignore))
                (call-interactively #'emacsvox-epub-eww)
                (setq output (current-buffer))
                (should (string-match-p "Fixture[[:space:]]+chapter" (buffer-string)))
                (should (equal default-directory (file-name-as-directory directory)))
                (should (equal emacsvox-epub-this-epub book))
                (with-temp-buffer
                  (should
                   (emacsvox-eww-jump-to-mark
                    (make-emacsvox-eww-mark :type 'epub :book (shell-quote-argument book))))
                  (should (eq (current-buffer) output)))))))
      (when (buffer-live-p output) (kill-buffer output))
      (delete-directory directory t))))

(ert-deftest emacsvox-epub-raw-existing-filename-wins-over-legacy-decoding ()
  "A literal backslash in an existing filename must not open another book."
  (skip-unless (not (eq system-type 'windows-nt)))
  (let* ((directory (make-temp-file "emacsvox-epub-" t))
         (raw (expand-file-name "a\\ b.epub" directory))
         (other (expand-file-name "a b.epub" directory)))
    (unwind-protect
        (progn
          (with-temp-file raw)
          (with-temp-file other)
          (should (equal (emacsvox-epub--filename raw) raw)))
      (delete-directory directory t))))

(ert-deftest emacsvox-epub-archive-errors-retain-filename-and-failure ()
  "Missing archives and malformed metadata produce contextual errors."
  (skip-unless (and (executable-find "zip") emacsvox-epub-unzip
                    emacsvox-epub-zipinfo))
  (let* ((directory (make-temp-file "emacsvox-epub-" t))
         (missing (expand-file-name "missing;printf injected.epub" directory)))
    (unwind-protect
        (progn
          (let ((failure (should-error (emacsvox-epub-do-ls missing))))
            (should (string-match-p (regexp-quote missing)
                                    (error-message-string failure))))
          (let* ((book (emacsvox-test--epub-create directory "no-package.epub" t))
                 (failure (should-error (emacsvox-epub-make-epub book))))
            (should (string-match-p "No Package" (error-message-string failure)))
            (should (string-match-p (regexp-quote book) (error-message-string failure))))
          (let* ((default-directory (file-name-as-directory directory))
                 (book (emacsvox-test--epub-create directory "broken-package.epub")))
            (with-temp-file (expand-file-name "OPS/package.opf") (insert "<"))
            (should (zerop (call-process "zip" nil nil nil "-q" book "OPS/package.opf")))
            (let ((failure (should-error (emacsvox-epub-make-epub book))))
              (should (string-match-p "invalid XML" (error-message-string failure))))))
      (delete-directory directory t))))

(ert-deftest emacsvox-epub-bookshelf-retains-legacy-keys ()
  "An old bookshelf can be loaded, refreshed and saved without changing keys."
  (let* ((directory (make-temp-file "emacsvox-epub-" t))
         (emacsvox-epub-library-directory directory)
         (emacsvox-epub-db-file (expand-file-name "shelf.bsf" directory))
         (book (expand-file-name "a book's;$cash.epub" directory))
         (key (shell-quote-argument book))
         (emacsvox-epub-db (make-hash-table :test #'equal))
         (metadata (make-emacsvox-epub-metadata :title "Old title" :author "Old author")))
    (unwind-protect
        (progn
          (with-temp-file book)
          (puthash key metadata emacsvox-epub-db)
          (with-temp-file emacsvox-epub-db-file (prin1 emacsvox-epub-db (current-buffer)))
          (setq emacsvox-epub-db nil)
          (emacsvox-epub-bookshelf-load)
          (cl-letf (((symbol-function 'shell-command-to-string)
                     (lambda (&rest _) (ert-fail "Shelf refresh invoked a shell")))
                    ((symbol-function 'emacsvox-epub-make-epub)
                     (lambda (&rest _) (ert-fail "Existing book was reimported"))))
            (emacsvox-epub-bookshelf-update))
          (emacsvox-epub-bookshelf-save)
          (with-temp-buffer
            (insert-file-contents emacsvox-epub-db-file)
            (let ((saved (read (current-buffer))))
              (should (= 1 (hash-table-count saved)))
              (should (equal (gethash key saved) metadata)))))
      (delete-directory directory t))))

(ert-deftest emacsvox-epub-calibre-search-keeps-names-and-database-paths ()
  "Search a disposable Calibre library with real SQLite and ordinary punctuation."
  (skip-unless (executable-find "sqlite3"))
  (ert-with-temp-directory directory
    (let* ((emacsvox-epub-calibre-db (expand-file-name "My Library.db" directory))
           (title "Jane's @@ sign\non sale")
           (author "O'Brien")
           (path "Jane/My Book (1)")
           (sql (concat
                 "CREATE TABLE books(id INTEGER, title TEXT, author_sort TEXT, path TEXT);"
                 "CREATE TABLE data(book INTEGER, format TEXT);"
                 "INSERT INTO books VALUES (1,'Jane''s @@ sign\non sale',"
                 "'O''Brien','Jane/My Book (1)');"
                 "INSERT INTO data VALUES (1,'EPUB'), (1,'PDF');")))
      (should (equal 0 (call-process "sqlite3" nil nil nil emacsvox-epub-calibre-db sql)))
      (dolist (query (list (emacsvox-epub-calibre-query "@@")
                           (emacsvox-epub-calibre-query "O'Brien")
                           (emacsvox-epub-calibre-title-query "Jane's")
                           (emacsvox-epub-calibre-author-query "o'brien")))
        (let ((results (emacsvox-epub-calibre-get-results query)))
          (should-not (file-exists-p (expand-file-name "My" directory)))
          (should (equal '("EPUB" "PDF")
                         (sort (mapcar #'emacsvox-epub-calibre-record-format results)
                               #'string<)))
          (dolist (result results)
            (should (equal title (emacsvox-epub-calibre-record-title result)))
            (should (equal author (emacsvox-epub-calibre-record-author result)))
            (should (equal path (emacsvox-epub-calibre-record-path result))))))
      (should-not (emacsvox-epub-calibre-get-results
                   (emacsvox-epub-calibre-author-query "Jane's"))))))

(ert-deftest emacsvox-epub-calibre-results-empty-preserves-the-shelf ()
  "Slash on an empty result set reports it without opening a blank list."
  (require 'emacsvox-test-speech)
  (skip-when (get-buffer "*Calibre Results*"))
  (let ((emacsvox-epub-calibre-results nil)
        (emacsvox-epub-library-directory temporary-file-directory)
        (emacsvox-speak-messages nil))
    (save-window-excursion
      (unwind-protect
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (use-local-map emacsvox-epub-mode-map)
            (let* ((here (current-buffer))
                   (output (emacsvox-test--command-output (key-binding "/")))
                   (wire (car output))
                   (plan (car (cadr output))))
              (should (eq here (current-buffer)))
              (should (string-search "No Calibre results" wire))
              (should-not (string-match-p "^[apt] " wire))
              (should (memq 'empty (plist-get (emacsvox-aural-concrete-plan-facts plan)
                                              :states)))))
        (when-let* ((buffer (get-buffer "*Calibre Results*")))
          (kill-buffer buffer))))))

(ert-deftest emacsvox-epub-calibre-results-open-the-book-on-the-selected-row ()
  "Slash selects a complete row even on reopening.  Return uses that row at EOL."
  (require 'emacsvox-test-speech)
  (skip-when (get-buffer "*Calibre Results*"))
  (ert-with-temp-directory directory
    (let* ((emacsvox-epub-library-directory directory)
           (emacsvox-epub-calibre-root-dir directory)
           (emacsvox-epub-calibre-results
            (list (make-emacsvox-epub-calibre-record
                   :title "Summer\nRain" :author "Jane\nLake" :format "EPUB" :path "First")
                  (make-emacsvox-epub-calibre-record
                   :title "Winter" :author "John Brown" :format "PDF" :path "Second")))
           (emacsvox-speak-messages nil)
           (emacsvox-mail-alert nil)
           (shelf (generate-new-buffer " *Test Calibre shelf*"))
           (draft (generate-new-buffer "*Calibre Results*"))
           (emacsvox-epub--calibre-buffer nil)
           results listing)
      (make-directory (expand-file-name "First" directory))
      (make-directory (expand-file-name "Second" directory))
      (save-window-excursion
        (unwind-protect
            (progn
              (with-current-buffer draft
                (buffer-enable-undo)
                (insert "Unsaved notes"))
              (switch-to-buffer shelf)
              (use-local-map emacsvox-epub-mode-map)
              (dotimes (_ 2)
                (pcase-let* ((`(,wire ,plans . ,_)
                              (emacsvox-test--command-output (key-binding "/")))
                             (cue (string-search "/open-object." wire)))
                  (if results (should (eq results (current-buffer)))
                    (setq results (current-buffer)))
                  (should-not (eq results draft))
                  (should-not (buffer-modified-p))
                  (with-current-buffer draft
                    (should (equal "Unsaved notes" (buffer-string)))
                    (should (consp buffer-undo-list)))
                  (should (eq major-mode 'emacsvox-calibre-mode))
                  (should (looking-at "Summer Rain\tJane Lake\tEPUB$"))
                  (should cue)
                  (should-not (string-search "\ns\n" wire cue))
                  (should (string-search "Summer Rain" wire cue))
                  (should-not (string-search "Winter" wire))
                  (should (= 1 (length plans)))
                  (should (eq 'epub (plist-get (emacsvox-aural-concrete-plan-context
                                               (car plans)) :module)))
                  (should (memq 'focus-entered
                                (plist-get (emacsvox-aural-concrete-plan-facts
                                            (car plans)) :events))))
                (forward-line)
                (switch-to-buffer shelf))
              (switch-to-buffer results)
              (dolist (name '("Second" "First"))
                (end-of-line)
                (let* ((output (emacsvox-test--command-output (key-binding (kbd "RET"))))
                       (wire (car output))
                       (cue (string-search "/open-object." wire))
                       (plan (car (last (cadr output)))))
                  (setq listing (current-buffer))
                  (should (memq 'focus-entered
                                (plist-get (emacsvox-aural-concrete-plan-facts plan) :events)))
                  (should (eq major-mode 'dired-mode))
                  (should (file-equal-p default-directory (expand-file-name name directory)))
                  (should cue)
                  (should-not (string-search "\ns\n" wire cue)))
                (switch-to-buffer results)
                (kill-buffer listing)
                (forward-line -1)))
          (dolist (buffer (list listing results shelf draft))
            (when (buffer-live-p buffer) (kill-buffer buffer))))))))

(ert-deftest emacsvox-epub-calibre-search-reports-unavailable-sqlite ()
  "An unavailable search program is distinct from no matches."
  (let ((exec-path nil) (emacsvox-epub-sqlite nil)
        (emacsvox-epub-calibre-db (expand-file-name "unused" temporary-file-directory)))
    (should (equal "SQLite is unavailable"
                   (error-message-string
                    (should-error (emacsvox-epub-calibre-get-results
                                   (emacsvox-epub-calibre-query "Ada"))
                                  :type 'user-error))))))

(ert-deftest emacsvox-epub-calibre-search-keeps-a-missing-database-missing ()
  "An absent or invalid database gives a distinct error and preserves results."
  (skip-unless (executable-find "sqlite3"))
  (ert-with-temp-directory directory
    (let ((emacsvox-epub-calibre-db (expand-file-name "missing.db" directory))
          (emacsvox-epub-calibre-results '(previous)))
      (with-temp-buffer
        (setq major-mode 'emacsvox-epub-mode)
        (dolist (invalid '(nil t))
          (when invalid
            (with-temp-file emacsvox-epub-calibre-db (insert "Not a database")))
          (should (equal "Cannot read Calibre database"
                         (error-message-string
                          (should-error (funcall-interactively
                                         #'emacsvox-epub-bookshelf-calibre-search "Jane")
                                        :type 'user-error))))
          (should (eq invalid (file-exists-p emacsvox-epub-calibre-db)))
          (should (equal '(previous) emacsvox-epub-calibre-results)))))))

(ert-deftest emacsvox-epub-bookshelf-cues-belong-to-the-command ()
  "Internal refreshes leave the opening and deletion cues uninterrupted."
  (require 'emacsvox-test-speech)
  (skip-unless (and emacsvox-epub-unzip emacsvox-epub-zipinfo))
  (ert-with-temp-directory directory
    (let* ((emacsvox-epub-library-directory (file-name-as-directory directory))
           (emacsvox-epub-bookshelf-directory emacsvox-epub-library-directory)
           (emacsvox-epub-db-file (expand-file-name ".bookshelf.bsf" directory))
           (emacsvox-epub-db (make-hash-table :test #'equal))
           (emacsvox-epub-interaction-buffer (generate-new-buffer-name "*Test Shelf*"))
           (named (expand-file-name "Fiction.bsf" directory))
           (file (expand-file-name "One.epub" directory))
           (emacsvox-speak-messages nil)
           (emacsvox-mail-alert nil))
      (save-window-excursion
        (unwind-protect
            (progn
              (with-temp-file file)
              (puthash (shell-quote-argument file)
                       (make-emacsvox-epub-metadata :title "One" :author "Author")
                       emacsvox-epub-db)
              (with-temp-file emacsvox-epub-db-file (prin1 emacsvox-epub-db (current-buffer)))
              (copy-file emacsvox-epub-db-file named)
              (dolist (command '(emacsvox-epub emacsvox-epub emacsvox-epub-bookshelf-open))
                (cl-letf (((symbol-function 'read-file-name) (lambda (&rest _) named)))
                  (pcase-let ((`(,wire ,plans . ,_) (emacsvox-test--command-output command)))
                    (should (eq major-mode 'emacsvox-epub-mode))
                    (should-not (string-search "task-done" wire))
                    (let ((cue (string-search "/open-object." wire)))
                      (should cue)
                      (should-not (string-search "\ns\n" wire cue))
                      (should (string-search "EPub Bookshelf" wire cue)))
                    (should (eq 'epub (plist-get (emacsvox-aural-concrete-plan-context
                                                 (car (last plans))) :module))))))
              (should (file-equal-p emacsvox-epub-db-file named))
              (let ((header-line-format nil))
                (let ((wire (car (emacsvox-test--command-output 'emacsvox-epub))))
                  (should (string-search "/open-object." wire))))
              (dolist (step '(("C-x C-q" "/task-done." refresh-completed)
                              ("C-l" "/task-done." refresh-completed)
                              ("M-s" "/save-object." operation-completed)))
                (pcase-let* ((`(,key ,cue ,event) step)
                             (`(,wire (,plan) . ,_)
                              (emacsvox-test--command-output (key-binding (kbd key)))))
                  (should (string-search cue wire))
                  (should (equal (list event)
                                 (plist-get (emacsvox-aural-concrete-plan-facts plan)
                                            :events)))))
              (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
                (let ((wire (car (emacsvox-test--command-output (key-binding (kbd "C-k"))))))
                  (should-not (file-exists-p file))
                  (should-not (string-search "task-done" wire))
                  (should (string-search "/delete-object." wire)))))
          (when-let* ((shelf (get-buffer emacsvox-epub-interaction-buffer)))
            (kill-buffer shelf)))))))

(ert-deftest emacsvox-epub-shelf-respects-an-open-editor ()
  "Opening, refreshing and saving preserve a visiting buffer and its edits."
  (let* ((directory (file-name-as-directory (make-temp-file "shelf-" t)))
         (emacsvox-epub-library-directory directory)
         (emacsvox-epub-db-file (expand-file-name ".bookshelf.bsf" directory))
         (emacsvox-epub-db (make-hash-table :test #'equal))
         (file (expand-file-name "test.epub" directory))
         (key (shell-quote-argument file))
         (tts-quiet t)
         editor)
    (unwind-protect
        (with-temp-buffer
          (with-temp-file file)
          (puthash key (make-emacsvox-epub-metadata :title "Alpha" :author "Brown")
                   emacsvox-epub-db)
          (with-temp-file emacsvox-epub-db-file (print emacsvox-epub-db (current-buffer)))
          (setq editor (find-file-noselect emacsvox-epub-db-file))
          (emacsvox-epub-mode)
          (should (buffer-live-p editor))
          (funcall-interactively (key-binding "b") emacsvox-epub-db-file)
          (should (buffer-live-p editor))
          (call-interactively (key-binding (kbd "M-s")))
          (should (buffer-live-p editor))
          (with-current-buffer editor
            (goto-char (point-max))
            (insert "unsaved changes"))
          (let ((disk (with-temp-buffer
                        (insert-file-contents emacsvox-epub-db-file) (buffer-string)))
                (text (with-current-buffer editor (buffer-string)))
                (rows (buffer-string)))
            (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t))
                      ((symbol-function 'delete-file)
                       (lambda (&rest _) (ert-fail "Deletion while the shelf was being edited"))))
              (dolist (keys '("M-s" "C-x C-s" "C-x C-q" "d" "c" "C-k"))
                (let ((err (should-error (call-interactively (key-binding (kbd keys)))
                                         :type 'user-error)))
                  (should (equal "Shelf has unsaved edits" (error-message-string err))))
                (should (gethash key emacsvox-epub-db))
                (should (equal rows (buffer-string)))
                (should (equal disk (with-temp-buffer
                                      (insert-file-contents emacsvox-epub-db-file) (buffer-string))))
                (should (buffer-modified-p editor))
                (should (equal text (with-current-buffer editor (buffer-string))))))))
      (when (buffer-live-p editor)
        (with-current-buffer editor (set-buffer-modified-p nil) (kill-buffer)))
      (delete-directory directory t))))

(ert-deftest emacsvox-epub-refresh-refuses-damaged-lists-before-deletion ()
  "A damaged list must not clear the view, change the selection or delete a book."
  (ert-with-temp-directory directory
    (with-temp-buffer
      (let* ((default-directory (file-name-as-directory directory))
             (emacsvox-epub-db-file (expand-file-name "Fiction.bsf"))
             (emacsvox-epub-db (make-hash-table :test #'equal))
             (emacsvox-epub--named-shelf "Fiction")
             (major-mode 'emacsvox-epub-mode)
             (file (expand-file-name "Book.epub"))
             (key (shell-quote-argument file))
             (books emacsvox-epub-db)
             (bad (make-hash-table :test #'equal)))
        (with-temp-file file)
        (puthash key (make-emacsvox-epub-metadata :title "Book") books)
        (puthash key (make-emacsvox-epub-metadata :title 9) bad)
        (emacsvox-epub-bookshelf-redraw t)
        (end-of-line)
        (let ((row (buffer-string)) (start (point)))
          (dolist (text (list "not-a-shelf" (prin1-to-string bad)
                              (concat (prin1-to-string books) "\nmore data")))
            (with-temp-file emacsvox-epub-db-file (insert text))
            (should-error (call-interactively #'emacsvox-epub-bookshelf-refresh))
            (should (eq books emacsvox-epub-db))
            (should (equal row (buffer-string)))
            (should (= start (point)))
            (should (equal key (get-text-property (point) 'epub)))
            (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
              (should-error (call-interactively #'emacsvox-epub-delete)))
            (should (file-exists-p file))
            (should (equal text (with-temp-buffer
                                  (insert-file-contents emacsvox-epub-db-file)
                                  (buffer-string))))))))))

(ert-deftest emacsvox-epub-save-preserves-edits-made-while-visiting-the-list ()
  "An edit made by a file hook belongs to the visiting buffer."
  (ert-with-temp-directory directory
    (let ((emacsvox-epub-db-file (expand-file-name "Fiction.bsf" directory))
          (emacsvox-epub-db (make-hash-table :test #'equal)))
      (dolist (stage '(visit saved))
        (with-temp-file emacsvox-epub-db-file (insert "original\n"))
        (let* ((edit (lambda () (goto-char (point-max)) (insert "draft")))
               (find-file-hook (and (eq stage 'visit) (list edit)))
               (after-save-hook (and (eq stage 'saved) (list edit)))
               editor)
          (unwind-protect
              (progn
                (if (eq stage 'visit)
                    (should-error (emacsvox-epub-bookshelf-save) :type 'user-error)
                  (emacsvox-epub-bookshelf-save))
                (setq editor (find-buffer-visiting emacsvox-epub-db-file))
                (should (buffer-live-p editor))
                (should (buffer-modified-p editor))
                (should (string-suffix-p "draft" (with-current-buffer editor (buffer-string))))
                (with-temp-buffer
                  (insert-file-contents emacsvox-epub-db-file)
                  (if (eq stage 'visit)
                      (should (equal "original\n" (buffer-string)))
                    (should (hash-table-p (read (current-buffer))))
                    (should-not (search-forward "draft" nil t)))))
            (when-let* ((buffer (find-buffer-visiting emacsvox-epub-db-file)))
              (with-current-buffer buffer
                (set-buffer-modified-p nil)
                (kill-buffer)))))))))

(defun emacsvox-test--saved-books (file)
  "Return the book keys in the persisted shelf FILE."
  (with-temp-buffer
    (insert-file-contents file)
    (sort (hash-table-keys (read (current-buffer))) #'string<)))

(ert-deftest emacsvox-epub-failed-saves-and-deletions-keep-the-selected-book ()
  "Keep the shelf, the file and the selected row together on a failed change."
  (ert-with-temp-directory directory
    (with-temp-buffer
      (let* ((default-directory (file-name-as-directory directory))
             (emacsvox-epub-db-file (expand-file-name "Fiction.bsf"))
             (emacsvox-epub-db (make-hash-table :test #'equal))
             (emacsvox-epub--named-shelf "Fiction")
             (major-mode 'emacsvox-epub-mode)
             (file (expand-file-name "Book.epub"))
             (key (shell-quote-argument file))
             (delete (symbol-function 'delete-file)))
        (use-local-map emacsvox-epub-mode-map)
        (with-temp-file file)
        (puthash key (make-emacsvox-epub-metadata :title "Book") emacsvox-epub-db)
        (emacsvox-epub-bookshelf-save)
        (emacsvox-epub-bookshelf-redraw t)
        (end-of-line)
        (let ((start (point)) (row (buffer-string)))
          (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
            (dolist (action '("C-x C-q" "C-k" "d" "c" delete))
              (if (eq action 'delete)
                  (cl-letf (((symbol-function 'delete-file)
                             (lambda (path &rest args)
                               (if (equal path file)
                                   (signal 'file-error '("Cannot delete book"))
                                 (apply delete path args)))))
                    (should-error (call-interactively (key-binding (kbd "C-k")))
                                  :type 'file-error))
                (cl-letf (((symbol-function 'save-buffer)
                           (lambda (&rest _) (signal 'file-error '("Cannot save shelf")))))
                  (should-error (call-interactively (key-binding (kbd action)))
                                :type 'file-error)))
              (should (file-exists-p file))
              (should (equal (list key) (emacsvox-test--saved-books emacsvox-epub-db-file)))
              (should (gethash key emacsvox-epub-db))
              (should (equal row (buffer-string)))
              (should (= start (point)))
              (when-let* ((editor (find-buffer-visiting emacsvox-epub-db-file)))
                (should-not (buffer-modified-p editor))
                (kill-buffer editor)))))))))

(defun emacsvox-test--epub-import (key argument expected changed)
  "Use KEY with ARGUMENT.  Check EXPECTED speech and whether the shelf CHANGED."
  (let* ((command (key-binding (kbd key)))
         (result (emacsvox-test--command-output
                  (lambda ()
                    (interactive)
                    (funcall-interactively command argument))))
         (wire (car result))
         (plans (cadr result)))
    (should (string-search expected wire))
    (should-not (string-search "1 books" wire))
    (should (= 1 (length plans)))
    (let ((facts (emacsvox-aural-concrete-plan-facts (car plans)))
          (context (emacsvox-aural-concrete-plan-context (car plans))))
      (should (eq 'epub (plist-get context :module)))
      (should (equal (and changed '(operation-completed)) (plist-get facts :events))))
    (should-not (string-search "/task-done." wire))
    (should (eq (and changed emacsvox-speak-messages (member key '("C-a" "C-d")) t)
                (and (string-search "/key." wire) t)))))

(ert-deftest emacsvox-epub-directory-announces-only-actual-changes ()
  "Repeat both directory commands with message speech on and off."
  (require 'emacsvox-test-speech)
  (skip-unless (and (executable-find "zip") emacsvox-epub-unzip
                    emacsvox-epub-zipinfo (libxml-available-p)))
  (ert-with-temp-directory directory
    (let* ((default-directory (file-name-as-directory directory))
           (emacsvox-epub-library-directory default-directory)
           (emacsvox-epub-db-file (expand-file-name "shelf.bsf"))
           (emacsvox-epub-db (make-hash-table :test #'equal))
           (imports (expand-file-name "New Books")))
      (with-temp-buffer
        (emacsvox-epub-mode)
        (make-directory imports)
        (emacsvox-test--epub-create imports "A.epub")
        (emacsvox-test--epub-create imports "B.EPUB")
        (dolist (emacsvox-speak-messages '(nil t))
          (emacsvox-test--epub-import "C-a" imports "Added 2 books" t)
          (emacsvox-test--epub-import "C-a" imports "No new books" nil)
          (should (= 2 (length (emacsvox-test--saved-books emacsvox-epub-db-file))))
          (emacsvox-test--epub-import "C-d" imports "Removed 2 books" t)
          (emacsvox-test--epub-import "C-d" imports "No books removed" nil)
          (should-not (emacsvox-test--saved-books emacsvox-epub-db-file)))))))

(ert-deftest emacsvox-epub-calibre-results-keep-their-library ()
  "A library change affects future searches and leaves previous results usable."
  (skip-unless (executable-find "sqlite3"))
  (skip-when (get-buffer "*Calibre Results*"))
  (require 'emacsvox-test-speech)
  (ert-with-temp-directory directory
    (let* ((default-directory (file-name-as-directory directory))
           (emacsvox-epub-library-directory default-directory)
           (emacsvox-epub-db-file (expand-file-name "shelf.bsf"))
           (emacsvox-epub-db (make-hash-table :test #'equal))
           (first (expand-file-name "Summer"))
           (second (expand-file-name "Winter"))
           (emacsvox-epub-calibre-root-dir first)
           (emacsvox-epub--initial-calibre-db (expand-file-name "metadata.db" first))
           (emacsvox-epub-calibre-db emacsvox-epub--initial-calibre-db)
           (emacsvox-epub--calibre-results-origin nil)
           (emacsvox-epub-calibre-results nil)
           (emacsvox-speak-messages nil)
           (emacsvox-mail-alert nil)
           (shelf (generate-new-buffer " *Calibre search shelf*"))
           results listing)
      (save-window-excursion
        (unwind-protect
            (progn
              (dolist (root (list first second))
                (make-directory (expand-file-name "Fiction" root) t)
                (should (equal 0 (call-process
                                  "sqlite3" nil nil nil (expand-file-name "metadata.db" root)
                                  (concat "CREATE TABLE books(id, title, author_sort, path);"
                                          "CREATE TABLE data(book, format);"
                                          "INSERT INTO books VALUES(1,'"
                                          (file-name-nondirectory root)
                                          "','Lake','Fiction');"
                                          "INSERT INTO data VALUES(1,'PDF');")))))
              (switch-to-buffer shelf)
              (emacsvox-epub-mode)
              (emacsvox-test--epub-import "T" "Summer" "No new books" nil)
              (setq emacsvox-epub-calibre-root-dir second)
              (emacsvox-test--command-output (key-binding "/"))
              (setq results (current-buffer))
              (should (looking-at "Summer"))
              (switch-to-buffer shelf)
              (emacsvox-test--epub-import "S" "Winter" "No new books" nil)
              (switch-to-buffer results)
              (emacsvox-test--command-output (key-binding (kbd "RET")))
              (setq listing (current-buffer))
              (should (eq major-mode 'dired-mode))
              (should (file-equal-p default-directory (expand-file-name "Fiction" first)))
              (let ((emacsvox-epub-calibre-db (expand-file-name "metadata.db" first)))
                (should (emacsvox-epub-calibre-get-results
                         (emacsvox-epub-calibre-title-query "Summer")))))
          (dolist (buffer (list listing results shelf))
            (when (buffer-live-p buffer) (kill-buffer buffer))))))))

(ert-deftest emacsvox-epub-calibre-counts-added-books-and-keeps-each-format ()
  "A search matching three formats adds one book and a repeat adds none."
  (require 'emacsvox-test-speech)
  (skip-unless (and (executable-find "sqlite3") (executable-find "zip")
                    emacsvox-epub-unzip emacsvox-epub-zipinfo (libxml-available-p)))
  (ert-with-temp-directory directory
    (let* ((default-directory (file-name-as-directory directory))
           (emacsvox-epub-library-directory default-directory)
           (emacsvox-epub-db-file (expand-file-name "shelf.bsf"))
           (emacsvox-epub-db (make-hash-table :test #'equal))
           (emacsvox-epub-calibre-root-dir directory)
           (emacsvox-epub-calibre-db (expand-file-name "metadata.db"))
           (emacsvox-epub--calibre-results-origin nil)
           (emacsvox-epub-calibre-results nil)
           (emacsvox-speak-messages nil))
      (make-directory "Fiction")
      (make-directory "Notes")
      (let ((book (emacsvox-test--epub-create (expand-file-name "Fiction") "Novel.EPUB")))
        (should (equal 0 (call-process
                          "sqlite3" nil nil nil emacsvox-epub-calibre-db
                          (concat "CREATE TABLE books(id INTEGER, title, author_sort, path);"
                                  "CREATE TABLE data(book INTEGER, format);"
                                  "INSERT INTO books VALUES (1,'Autumn','Lake','Fiction'),"
                                  "(2,'Autumn notes','Smith','Notes');"
                                  "INSERT INTO data VALUES (1,'EPUB'),(1,'PDF'),(2,'PDF');"))))
        (with-temp-buffer
          (emacsvox-epub-mode)
          (emacsvox-test--epub-import "S" "Autumn" "Added 1 book" t)
          (should (= 3 (length emacsvox-epub-calibre-results)))
          (emacsvox-test--epub-import "A" "Lake" "No new books" nil)
          (should (= 2 (length emacsvox-epub-calibre-results)))
          (emacsvox-test--epub-import "T" "notes" "No new books" nil)
          (should (= 1 (length emacsvox-epub-calibre-results)))
          (should-error (funcall-interactively (key-binding "T") "No such book"))
          (should-not emacsvox-epub-calibre-results)
          (should (equal (list (shell-quote-argument book))
                         (emacsvox-test--saved-books emacsvox-epub-db-file))))))))

(ert-deftest emacsvox-epub-directory-commands-agree-with-refresh ()
  "Add and remove real EPUB files, skipping backups and directories."
  (skip-unless (and (executable-find "zip") emacsvox-epub-unzip
                    emacsvox-epub-zipinfo (libxml-available-p)))
  (ert-with-temp-directory directory
    (let* ((default-directory (file-name-as-directory directory))
           (emacsvox-epub-library-directory default-directory)
           (emacsvox-epub-db-file (expand-file-name "shelf.bsf"))
           (emacsvox-epub-db (make-hash-table :test #'equal)))
      (with-temp-buffer
        (emacsvox-epub-mode)
        (let* ((book (emacsvox-test--epub-create directory "A book.EPuB"))
               (key (shell-quote-argument book))
               (backup (concat book ".epub.bak")))
          (copy-file book backup)
          (make-directory "empty.epub")
          (emacsvox-epub-bookshelf-add-directory directory)
          (should (equal (list key) (emacsvox-test--saved-books emacsvox-epub-db-file)))
          (emacsvox-epub-bookshelf-remove-directory directory)
          (should-not (emacsvox-test--saved-books emacsvox-epub-db-file))
          (should (file-exists-p book))
          (emacsvox-epub-bookshelf-refresh)
          (should (equal (list key) (emacsvox-test--saved-books emacsvox-epub-db-file)))
          (should (equal key (get-text-property (point-min) 'epub))))))))

(ert-deftest emacsvox-epub-directory-recursive-filenames ()
  "A recursive scan keeps the full path of each book."
  (skip-unless (and emacsvox-epub-find (not (eq system-type 'windows-nt))))
  (ert-with-temp-directory directory
    (let* ((default-directory (file-name-as-directory directory))
           (book (expand-file-name "shelf/Two\nlines.EPUB")))
      (make-directory "shelf")
      (make-directory "empty.epub")
      (with-temp-file book)
      (with-temp-file "shelf/one.epub.bak")
      (should (equal (emacsvox-epub-find-epubs-in-directory directory) (list book))))))

(ert-deftest emacsvox-epub-directory-error-leaves-the-shelf-intact ()
  "A failed scan must not leave invisible books for a later save."
  (skip-unless (and (executable-find "zip") emacsvox-epub-unzip
                    emacsvox-epub-zipinfo (libxml-available-p)))
  (ert-with-temp-directory directory
    (let* ((default-directory (file-name-as-directory directory))
           (emacsvox-epub-library-directory default-directory)
           (emacsvox-epub-db-file (expand-file-name "shelf.bsf"))
           (emacsvox-epub-db (make-hash-table :test #'equal)))
      (with-temp-buffer
        (emacsvox-epub-mode)
        (emacsvox-test--epub-create directory "A.epub")
        (with-temp-file "Z.epub" (insert "broken"))
        (should-error (emacsvox-epub-bookshelf-add-directory directory))
        (should (zerop (buffer-size)))
        (should (zerop (hash-table-count emacsvox-epub-db)))
        (emacsvox-epub-bookshelf-save)
        (should-not (emacsvox-test--saved-books emacsvox-epub-db-file))))))

(ert-deftest emacsvox-epub-named-shelf-saves-and-refreshes-its-own-list ()
  "The shelf named in the header owns edits, reloads and manual saves."
  (let* ((directory (file-name-as-directory (make-temp-file "shelf-" t)))
         (emacsvox-epub-library-directory directory)
         (library (expand-file-name ".bookshelf.bsf" directory))
         (named (expand-file-name "Fiction.bsf" directory))
         (emacsvox-epub-db-file library)
         (emacsvox-epub-db (make-hash-table :test #'equal))
         (outside (expand-file-name "other" directory))
         (general (expand-file-name "General.epub" directory))
         (first (expand-file-name "First.epub" outside))
         (last (expand-file-name "Last.epub" outside))
         (tts-quiet t))
    (unwind-protect
        (with-temp-buffer
          (make-directory outside)
          (cl-labels ((shelf (file books)
                        (let ((db (make-hash-table :test #'equal)))
                          (dolist (book books)
                            (puthash (shell-quote-argument book)
                                     (make-emacsvox-epub-metadata
                                      :title (file-name-base book) :author "Author")
                                     db))
                          (with-temp-file file (prin1 db (current-buffer))))))
            (dolist (book (list general first last)) (with-temp-file book))
            (shelf library (list general))
            (shelf named (list first last))
            (emacsvox-epub-mode)
            (funcall-interactively (key-binding "b") named)
            (should (string-search "Fiction" header-line-format))
            (let ((broken (expand-file-name "broken.bsf" directory)))
              (with-temp-file broken (insert "not-a-shelf"))
              (should-error (funcall-interactively (key-binding "b") broken))
              (should (string-search "Fiction" header-line-format))
              (should (equal (get-text-property (point) 'epub) (shell-quote-argument first))))
            (call-interactively (key-binding "d"))
            (call-interactively (key-binding (kbd "M-s")))
            (should (equal (emacsvox-test--saved-books library)
                           (list (shell-quote-argument general))))
            (should (equal (emacsvox-test--saved-books named)
                           (list (shell-quote-argument last))))
            (should (file-exists-p first))
            ;; Reload external changes, prune missing files and leave out
            ;; unrelated books in the library directory.
            (shelf named (list first last))
            (delete-file last)
            (call-interactively (key-binding (kbd "C-x C-q")))
            (should (equal (get-text-property (point) 'epub) (shell-quote-argument first)))
            (should (equal (emacsvox-test--saved-books named)
                           (list (shell-quote-argument first))))
            (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
              (call-interactively (key-binding "c")))
            (should (string-search "Fiction" header-line-format))
            (should-not (emacsvox-test--saved-books named))
            (funcall-interactively (key-binding "b") library)
            (should-not (string-search "Fiction" header-line-format))
            (should (equal (get-text-property (point) 'epub)
                           (shell-quote-argument general)))
            (shelf library nil)
            (cl-letf (((symbol-function 'emacsvox-epub-make-epub)
                       (lambda (file)
                         (should (equal file general))
                         (make-emacsvox-epub :title "General" :author "Author"))))
              (call-interactively (key-binding (kbd "C-x C-q"))))
            (should (equal (emacsvox-test--saved-books library)
                           (list (shell-quote-argument general))))))
      (delete-directory directory t))))

(ert-deftest emacsvox-epub-copy-uses-the-open-shelf-and-protects-both-files ()
  "r copies a named shelf.  A failed overwrite leaves both lists intact."
  (let* ((directory (file-name-as-directory (make-temp-file "shelf-" t)))
         (emacsvox-epub-library-directory directory)
         (emacsvox-epub-bookshelf-directory directory)
         (emacsvox-epub-db-file (expand-file-name ".bookshelf.bsf" directory))
         (emacsvox-epub-db (make-hash-table :test #'equal))
         (source (expand-file-name "Fiction.bsf" directory))
         (target (expand-file-name "Reading.bsf" directory))
         (tts-quiet t) editor)
    (unwind-protect
        (with-temp-buffer
          (use-local-map emacsvox-epub-mode-map)
          (with-temp-file emacsvox-epub-db-file (prin1 emacsvox-epub-db (current-buffer)))
          (puthash "novel" (make-emacsvox-epub-metadata :title "Novel" :author "Author")
                   emacsvox-epub-db)
          (with-temp-file source (prin1 emacsvox-epub-db (current-buffer)))
          (funcall-interactively (key-binding "b") source)
          (let ((emacsvox-epub-bookshelf-directory (expand-file-name "bsf" directory)))
            (funcall-interactively (key-binding "r") "First")
            (should (equal (emacsvox-test--saved-books (expand-file-name "bsf/First.bsf" directory))
                           '("novel"))))
          (funcall-interactively (key-binding "r") "Reading")
          (should (equal (emacsvox-test--saved-books target) '("novel")))
          (should (equal emacsvox-epub-db-file source))
          (let ((err (should-error (funcall-interactively (key-binding "r") "Fiction" '(4))
                                   :type 'user-error)))
            (should (equal (error-message-string err) "Already the current shelf")))
          (should (equal (emacsvox-test--saved-books source) '("novel")))
          (with-temp-file target (insert "old list"))
          (should-error (funcall-interactively (key-binding "r") "Reading")
                        :type 'file-already-exists)
          (let ((emacsvox-epub-db-file (expand-file-name "missing.bsf" directory)))
            (should-error (funcall-interactively (key-binding "r") "Reading" '(4))
                          :type 'file-missing))
          (should (equal "old list" (with-temp-buffer (insert-file-contents target) (buffer-string))))
          (funcall-interactively (key-binding "r") "Reading" '(4))
          (should (equal (emacsvox-test--saved-books target) '("novel")))
          (setq editor (find-file-noselect target))
          (should-error (funcall-interactively (key-binding "r") "Reading")
                        :type 'file-already-exists)
          (with-temp-file target (insert "newer list"))
          (let ((err (should-error (funcall-interactively (key-binding "r") "Reading" '(4))
                                   :type 'user-error)))
            (should (equal (error-message-string err) "Shelf changed on disk")))
          (with-current-buffer editor
            (should (string-search "Novel" (buffer-string)))
            (revert-buffer t t)
            (should (equal "newer list" (buffer-string))))
          (funcall-interactively (key-binding "r") "Reading" '(4))
          (with-current-buffer editor
            (should (string-search "Novel" (buffer-string)))
            (should-not (buffer-modified-p))
            (insert "draft"))
          (let ((err (should-error (funcall-interactively (key-binding "r") "Reading" '(4))
                                   :type 'user-error)))
            (should (equal (error-message-string err) "Shelf has unsaved edits")))
          (should (buffer-modified-p editor))
          (should (equal (emacsvox-test--saved-books target) '("novel"))))
      (when (buffer-live-p editor)
        (with-current-buffer editor (set-buffer-modified-p nil) (kill-buffer)))
      (delete-directory directory t))))

(defun emacsvox-test--shelf-command (key &optional prefix)
  "Run KEY with PREFIX in the shelf and collect speech, plans and history."
  (let ((shelf (current-buffer)))
    (emacsvox-test--bookshare-output
     (lambda ()
       (with-current-buffer shelf
         (let* ((current-prefix-arg prefix)
                (this-command (key-binding (kbd key)))
                (real-this-command this-command))
           (call-interactively this-command)))))))

(defun emacsvox-test--shelf-rows ()
  "Display three book records whose row lengths and author order differ."
  (use-local-map emacsvox-epub-mode-map)
  (dolist (row '(("C" "Charlie" "Adams")
                 ("A" "Alpha" "Young")
                 ("B" "Bravo" "Brown")))
    (puthash (car row)
             (make-emacsvox-epub-metadata :title (cadr row) :author (caddr row))
             emacsvox-epub-db))
  (emacsvox-epub-bookshelf-redraw))

(ert-deftest emacsvox-epub-sorted-row-keeps-the-same-file-at-end-of-line ()
  "At the newline, Return and the deletion prompt must name the displayed book."
  (with-temp-buffer
    (let ((emacsvox-epub-db (make-hash-table :test #'equal))
          (emacsvox-speak-messages nil) opened question)
      (emacsvox-test--shelf-rows)
      (cl-letf (((symbol-function 'emacsvox-epub--open-book)
                 (lambda (file &rest _) (setq opened file)))
                ((symbol-function 'y-or-n-p)
                 (lambda (prompt &rest _) (setq question prompt) nil))
                ((symbol-function 'delete-file)
                 (lambda (&rest _) (ert-fail "Deletion was declined"))))
        (dolist (by-author '(nil t))
          (emacsvox-epub-bookshelf-redraw by-author)
          (dolist (expected (if by-author '("C" "B" "A") '("A" "B" "C")))
            (should (equal expected (get-text-property (point) 'epub)))
            (should (string-search (emacsvox-epub-metadata-title
                                    (gethash expected emacsvox-epub-db))
                                   (buffer-substring-no-properties
                                    (line-beginning-position) (line-end-position))))
            (end-of-line)
            (setq opened nil question nil)
            (call-interactively (key-binding (kbd "RET")))
            (call-interactively (key-binding (kbd "C-k")))
            (should (equal opened expected))
            (should (equal question (concat "Delete " expected)))
            (should (equal expected (get-text-property (point) 'epub)))
            (forward-line 1)))))))

(ert-deftest emacsvox-epub-bookshelf-moves-by-book-and-reports-the-boundaries ()
  "Follow the actual n and p bindings, including overshoot and zero."
  (with-temp-buffer
    (let ((emacsvox-epub-db (make-hash-table :test #'equal)))
      (emacsvox-test--shelf-rows)
      (forward-char 3)
      (dolist (example '(("p" nil "A" "First book" nil)
                         ("n" 2 "C" "Charlie" t)
                         ("n" nil "C" "Last book" nil)
                         ("n" nil "C" "Last book" nil)
                         ("p" 0 "C" "Charlie" nil)
                         ("n" -1 "B" "Bravo" t)
                         ("p" -1 "C" "Charlie" t)
                         ("p" (4) "A" "First book" nil)
                         ("n" 9999 "C" "Last book" nil)))
        (pcase-let* ((`(,key ,prefix ,book ,expected ,move) example)
                     (result (emacsvox-test--shelf-command key prefix))
                     (wire (car result))
                     (plan (car (cadr result)))
                     (facts (emacsvox-aural-concrete-plan-facts plan))
                     (context (emacsvox-aural-concrete-plan-context plan)))
          (should (equal book (get-text-property (point) 'epub)))
          (should (string-search expected wire))
          (should (eq (if (equal prefix 0) 'inspection 'navigation)
                      (plist-get context :occasion)))
          (should (eq 'epub (plist-get context :module)))
          (should (equal (list 'epub-book (line-beginning-position))
                         (emacsvox-aural-concrete-plan-object-id plan)))
          (cond
           (move
            (should (memq 'focus-entered (plist-get facts :events)))
            (should (string-match "/select-object[.]" wire))
            (should (string-match expected wire (match-end 0))))
           (t
            (should-not (string-search "/select-object." wire))
            (unless (equal prefix 0)
              (should (memq 'operation-failed (plist-get facts :events))))))))
      (goto-char (point-max))
      (should (string-search "Charlie" (car (emacsvox-test--shelf-command "p"))))
      (should (equal "C" (get-text-property (point) 'epub))))))

(ert-deftest emacsvox-epub-empty-bookshelf-and-single-book ()
  "An empty bookshelf has no selection and a single entry is both boundaries."
  (with-temp-buffer
    (let ((emacsvox-epub-db (make-hash-table :test #'equal)))
      (use-local-map emacsvox-epub-mode-map)
      (dolist (key '("n" "p"))
        (let* ((result (emacsvox-test--shelf-command key))
               (facts (emacsvox-aural-concrete-plan-facts (caadr result))))
          (should (string-search "No books" (car result)))
          (should-not (string-search "/select-object." (car result)))
          (should (memq 'empty (plist-get facts :states)))))
      (puthash "only" (make-emacsvox-epub-metadata :title "One" :author "Poet")
               emacsvox-epub-db)
      (emacsvox-epub-bookshelf-redraw)
      (should (string-search "Last book" (car (emacsvox-test--shelf-command "n"))))
      (should (string-search "First book" (car (emacsvox-test--shelf-command "p"))))
      (should (= (point) (point-min))))))

(ert-deftest emacsvox-epub-removal-selects-a-neighbour-and-announces-an-empty-shelf ()
  "d follows the adjacent file in the displayed order, even from the last column."
  (dolist (by-author '(nil t))
    (with-temp-buffer
      (let ((emacsvox-epub-db (make-hash-table :test #'equal))
            (emacsvox-epub-db-file (make-temp-file "shelf" nil ".bsf")))
        (unwind-protect
            (progn
              (emacsvox-test--shelf-rows)
              (setf (emacsvox-epub-metadata-author (gethash "A" emacsvox-epub-db))
                    "Youngblood")
              (emacsvox-epub-bookshelf-redraw by-author)
              (dolist (sample (if by-author
                                  '(("C" "B" "Bravo") ("A" "B" "Bravo") ("B" nil "No books"))
                                '(("A" "B" "Bravo") ("C" "B" "Bravo") ("B" nil "No books"))))
                (pcase-let ((`(,source ,target ,words) sample))
                  (goto-char (point-min))
                  (unless (equal source (get-text-property (point) 'epub))
                    (forward-line 1))
                  (end-of-line)
                  (should (equal source (get-text-property (point) 'epub)))
                  (let* ((result (emacsvox-test--shelf-command "d"))
                         (wire (car result))
                         (facts (emacsvox-aural-concrete-plan-facts (caadr result))))
                    (should-not (gethash source emacsvox-epub-db))
                    (should (equal target (get-text-property (point) 'epub)))
                    (should (bolp))
                    (when target (should (looking-at (if by-author "Brown" "Bravo"))))
                    (should (string-match "/task-done[.]" wire))
                    (should (string-match words wire (match-end 0)))
                    (should (= 1 (cl-count "s" (split-string wire "\n") :test #'equal)))
                    (should (memq 'operation-completed (plist-get facts :events)))
                    (unless target
                      (should (memq 'empty (plist-get facts :states)))
                      (should (zerop (buffer-size)))))))
              (with-temp-buffer
                (insert-file-contents emacsvox-epub-db-file)
                (should (zerop (hash-table-count (read (current-buffer)))))))
          (delete-file emacsvox-epub-db-file))))))

(ert-deftest emacsvox-epub-add-and-review-read-the-whole-multiline-title ()
  "Line breaks in the package metadata must not split a shelf entry."
  (skip-unless (and (executable-find "zip") emacsvox-epub-unzip
                    emacsvox-epub-zipinfo (libxml-available-p)))
  (let* ((directory (make-temp-file "shelf-" t))
         (default-directory (file-name-as-directory directory))
         (emacsvox-epub-db-file (expand-file-name "shelf.bsf"))
         (emacsvox-epub-db (make-hash-table :test #'equal)))
    (unwind-protect
        (let ((book (emacsvox-test--epub-create directory "lines.epub")))
          (with-temp-file "OPS/package.opf"
            (insert "<package><metadata><title>The\n  Silver   Gate</title>"
                    "<creator>Anna\nSmith</creator></metadata></package>"))
          (should (zerop (call-process "zip" nil nil nil "-q" book "OPS/package.opf")))
          (with-temp-buffer
            (use-local-map emacsvox-epub-mode-map)
            (let* ((shelf (current-buffer))
                   (added (emacsvox-test--bookshare-output
                           (lambda ()
                             (with-current-buffer shelf (funcall-interactively (key-binding "a") book))))))
              (should (string-search "The Silver Gate" (car added)))
              (should (string-search "Anna Smith" (car added)))
              (should (= 1 (count-lines (point-min) (point-max))))
              (should (equal (get-text-property (point) 'epub) (shell-quote-argument book)))
              (dolist (by-author '(nil t))
                (emacsvox-epub-bookshelf-redraw by-author)
                (let ((wire (car (emacsvox-test--shelf-command "n" 0))))
                  (should (string-search "The Silver Gate" wire))
                  (should (string-search "Anna Smith" wire)))))))
      (delete-directory directory t))))

(ert-deftest emacsvox-epub-cached-fields-stay-separate-in-either-order ()
  "Handle saved whitespace and fields wider than the shelf columns."
  (with-temp-buffer
    (use-local-map emacsvox-epub-mode-map)
    (let* ((emacsvox-epub-db (make-hash-table :test #'equal))
           (title (make-string 61 ?T))
           (author "InternationalBooksCompany"))
      (puthash "A" (make-emacsvox-epub-metadata :title "\n  " :author (make-string 21 ?\s))
               emacsvox-epub-db)
      (puthash "B" (make-emacsvox-epub-metadata :title title :author author)
               emacsvox-epub-db)
      (dolist (by-author '(nil t))
        (emacsvox-epub-bookshelf-redraw by-author)
        (should (= 2 (count-lines (point-min) (point-max))))
        (should (string-search (if by-author (concat author " " title) (concat title " " author))
                               (buffer-string)))
        (goto-char (point-min))
        (should (search-forward "Untitled" nil t))
        (let ((wire (car (emacsvox-test--shelf-command "n" 0))))
          (should (string-search "Untitled" wire))
          (should (string-search "Unknown" wire))
          (should-not (string-search "nil" wire)))))))

(ert-deftest emacsvox-epub-shelf-distinguishes-books-with-the-same-title ()
  "Both a and C-o select the requested file after the shelf has been sorted."
  (skip-unless (and (libxml-available-p) (executable-find "zip")
                    (executable-find "unzip") (executable-find "zipinfo")))
  (let* ((directory (file-name-as-directory (make-temp-file "shelf-" t)))
         (emacsvox-epub-library-directory directory)
         (emacsvox-epub-db-file (expand-file-name ".shelf.bsf" directory))
         (emacsvox-epub-db (make-hash-table :test #'equal))
         (imports (expand-file-name "import" directory))
         (old (expand-file-name "old.epub" imports)) opened)
    (unwind-protect
        (progn
          (make-directory imports)
          (emacsvox-test--epub-create imports "old.epub")
          (puthash (shell-quote-argument old)
                   (make-emacsvox-epub-metadata :title "Fixture Book" :author "Adams")
                   emacsvox-epub-db)
          (let ((new (emacsvox-test--epub-create imports "new book.epub")))
            (with-temp-buffer
              (let ((shelf (current-buffer)))
                (emacsvox-test--bookshare-output
                 (lambda () (with-current-buffer shelf (emacsvox-epub-mode))))
                (let* ((result
                        (emacsvox-test--bookshare-output
                         (lambda ()
                           (with-current-buffer shelf
                             (funcall-interactively (key-binding "a") new)))))
                       (wire (car result)))
                  (should (equal (get-text-property (point) 'epub)
                                 (shell-quote-argument new)))
                  (should (string-search "Fixture Author" wire))
                  (should-not (string-search "Adams" wire))
                  (should (seq-some
                           (lambda (plan)
                             (let ((context (emacsvox-aural-concrete-plan-context plan)))
                               (and (eq 'epub (plist-get context :module))
                                    (eq 'state-change (plist-get context :occasion))
                                    (equal (list 'epub-book (line-beginning-position))
                                           (emacsvox-aural-concrete-plan-object-id plan)))))
                           (cadr result))))
                (goto-char (point-min))
                (cl-letf (((symbol-function 'emacsvox-epub-browse-toc)
                           (lambda (book) (setq opened (emacsvox-epub-path book)))))
                  (funcall-interactively (key-binding (kbd "C-o")) new))
                (should (equal opened new))
                (should (= 2 (hash-table-count emacsvox-epub-db)))
                (should (equal (get-text-property (point) 'epub)
                               (shell-quote-argument new)))))))
      (delete-directory directory t))))

(ert-deftest emacsvox-epub-shelf-follows-the-file-through-refresh-and-deletion ()
  "Keep the selected file or its nearest surviving neighbour in the chosen order."
  (ert-with-temp-directory directory
    (with-temp-buffer
      (let* ((default-directory (file-name-as-directory directory))
             (emacsvox-epub-db-file (expand-file-name "Fiction.bsf"))
             (emacsvox-epub-db (make-hash-table :test #'equal))
             (emacsvox-epub--named-shelf "Fiction")
             (emacsvox-speak-messages nil)
             (major-mode 'emacsvox-epub-mode)
             (files '("first book.epub" "second.epub" "third.epub" "fourth.epub"))
             (keys (mapcar (lambda (file) (shell-quote-argument (expand-file-name file)))
                           files)))
        (use-local-map emacsvox-epub-mode-map)
        (cl-loop for file in files for key in keys
                 for title in '("Delta" "Charlie" "Charlie" "Alpha")
                 for author in '("Adams" "Brown" "Cohen" "Young")
                 do (with-temp-file file)
                 (puthash key (make-emacsvox-epub-metadata :title title :author author)
                          emacsvox-epub-db))
        (emacsvox-epub-bookshelf-save)
        (emacsvox-epub-bookshelf-redraw t)
        (forward-line 1)
        (end-of-line)
        (dolist (step '(("C-x C-q" nil t) ("C-l" nil nil) ("C-l" (4) t)))
          (pcase-let ((`(,command ,prefix ,by-author) step))
            (let ((result (emacsvox-test--shelf-command command prefix)))
              (should (= 1 (length (cadr result))))
              (should (string-search "/task-done." (car result)))
              (should (eq by-author (and emacsvox-epub--author-first t)))
              (should (equal (nth 1 keys) (get-text-property (point) 'epub))))))
        ;; One more book has disappeared since the last refresh.
        (delete-file (nth 2 files))
        (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
          (dolist (step '((1 3 "Young") (3 0 "Adams") (0 nil "No books")))
            (pcase-let ((`(,from ,to ,words) step))
              (end-of-line)
              (should (equal (nth from keys) (get-text-property (point) 'epub)))
              (pcase-let* ((`(,wire (,plan) . ,_) (emacsvox-test--shelf-command "C-k"))
                           (facts (emacsvox-aural-concrete-plan-facts plan))
                           (cue (string-search "/delete-object." wire)))
                (should-not (file-exists-p (nth from files)))
                (should (equal (and to (nth to keys)) (get-text-property (point) 'epub)))
                (should (bolp))
                (should (memq 'operation-completed (plist-get facts :events)))
                (should (or to (memq 'empty (plist-get facts :states))))
                (should cue)
                (should (string-search words wire cue))
                (should-not (string-search "/task-done." wire))))))))))

(ert-deftest emacsvox-epub-delete-decodes-only-the-selected-bookshelf-key ()
  "The deletion prompt and file operation agree on the literal file name."
  (ert-with-temp-directory directory
    (let* ((file (expand-file-name "a book's;$cash.epub" directory))
           (emacsvox-epub-db-file (expand-file-name "shelf.bsf" directory))
           (emacsvox-epub-db (make-hash-table :test #'equal)))
      (with-temp-file file)
      (puthash (shell-quote-argument file) (make-emacsvox-epub-metadata :title "Book")
               emacsvox-epub-db)
      (with-temp-buffer
        (setq major-mode 'emacsvox-epub-mode
              emacsvox-epub--named-shelf "shelf")
        (emacsvox-epub-bookshelf-save)
        (emacsvox-epub-bookshelf-redraw)
        (cl-letf (((symbol-function 'y-or-n-p)
                   (lambda (prompt) (should (equal prompt (concat "Delete " file))) t)))
          (let ((rows (buffer-string)))
            (call-interactively #'emacsvox-epub-delete)
            (should-not (file-exists-p file))
            (should (zerop (buffer-size)))
            (insert rows)
            (goto-char (point-min))
            (should-error (call-interactively #'emacsvox-epub-delete)
                          :type 'user-error)))))))

(ert-deftest emacsvox-epub-locate-uses-case-insensitive-command ()
  "EPUB Locate searches dynamically install a case-insensitive command."
  (let ((locate-command "plocate")
        observed)
    (cl-letf (((symbol-function 'locate-with-filter)
               (lambda (search-string filter &optional arg)
                 (setq observed
                       (list
                        search-string
                        filter
                        arg
                        (funcall locate-make-command-line search-string)))
                 'locate-result)))
      (should
       (eq
        (emacsvox-epub-locate-epubs "Accessible Emacs")
        'locate-result)))
    (should
     (equal
      observed
      '("Accessible Emacs"
        "\\.epub\\'"
        nil
        ("plocate" "-i" "Accessible Emacs"))))))

(defun emacsvox-test--epub-read (html tracked reader &optional display)
  "Render HTML and record speech from READER with TRACKED support.
If DISPLAY is non-nil, show the chapter in the selected window."
  (unless (libxml-available-p) (ert-skip "EWW needs libxml"))
  (require 'emacsvox-tracked-reading)
  (let* ((speaker (make-pipe-process :name "epub-test" :noquery t))
         (tts-speaker-process speaker)
         (tts-notify-process nil)
         (tts-program "log-null")
         (tts-quiet nil)
         (tts-stop-immediately t)
         (tts-stopped-hook nil)
         (tts-handle-unicode nil)
         (tts-get-voice-command (lambda (_voice) ""))
         (emacsvox-play-program nil)
         (emacsvox--tracked-reading-session nil)
         (emacsvox-aural--pending-deliveries (make-hash-table :test #'equal))
         (emacsvox-aural-presentation-history nil)
         (emacsvox-speak-messages nil)
         (emacsvox-speak-directory-settings ".emacsvox-absent-fixture.el")
         (emacsvox-epub-scratch (generate-new-buffer " *epub-test*"))
         (book (make-emacsvox-epub :base "OPS/" :path "fixture.epub"
                                   :ls '("OPS/part.xhtml")))
         (url "file:///tmp/epub-test.html")
         (emacsvox-eww-post-hook nil)
         (emacsvox-eww-rename-buffer nil)
         (eww-mode-hook nil)
         writes)
    (unwind-protect
        (with-temp-buffer
          (let ((target (current-buffer)))
            (eww-mode)
            (when display (switch-to-buffer target))
            (setq-local eww-data (list :url url :title "Chapter"))
            (setq-local emacsvox-use-icons t)
            (process-put speaker tts--tracked-playback-completion-property tracked)
            (cl-letf (((symbol-function 'emacsvox-epub--archive-output)
                       (lambda (&rest _) html))
                      ((symbol-function 'browse-url-of-buffer)
                       (lambda ()
                         (goto-char (point-min))
                         (eww-display-html 'utf-8 url nil nil target)
                         (with-current-buffer target
                           (emacsvox-eww-after-render-hook))))
                      ((symbol-function 'tts-voice-reset-code) (lambda () ""))
                      ((symbol-function 'process-send-string)
                       (lambda (process text)
                         (when (eq process speaker) (push text writes)))))
              (with-temp-buffer
                (setq emacsvox-epub-this-epub book)
                (funcall reader))
              (emacsvox-aural-flush-pending-deliveries speaker)
              (should (eq emacsvox-epub-this-epub book))
              (should (eq emacsvox-we-url-executor #'emacsvox-epub-url-executor))
              (should-not emacsvox-eww-post-hook)
              (apply #'concat (nreverse writes)))))
      (when emacsvox--tracked-reading-session
        (emacsvox--tracked-reading-cancel t))
      (kill-buffer emacsvox-epub-scratch)
      (delete-process speaker))))

(ert-deftest emacsvox-epub-link-reads-without-directory-settings ()
  "An optional settings file cannot prevent reading a chapter link."
  (let ((wire (emacsvox-test--epub-read
               "<html><head><title>Chapter</title></head><body>Opening.</body></html>"
               t (lambda ()
                   (funcall-interactively #'emacsvox-epub-url-executor
                                          "cid:part.xhtml")))))
    (should (string-match-p "select-object" wire))
    (should (string-match-p "Opening" wire))))

(ert-deftest emacsvox-epub-link-starts-at-the-requested-section ()
  "Both reading paths start at the requested target in a rendered chapter."
  (let ((html (concat "<html><body><h1>Opening</h1><p>Start here.</p>"
                      "<h2 id=\"second\">Second heading</h2><p>Middle.</p>"
                      "<h2 id=\"caf&#233;\">Coffee heading</h2><p>End.</p></body></html>"))) ; codespell:ignore caf
    (dolist (tracked '(t nil))
      (dolist (sample '(("#second" "Second heading" "Opening")
                        ("#caf%C3%A9" "Coffee heading" "Second heading") ; codespell:ignore caf
                        ("#absent" "Opening" nil)))
        (let* ((url (concat "cid:part.xhtml" (car sample)))
               (wire (emacsvox-test--epub-read
                      html tracked
                      (lambda ()
                        (funcall-interactively #'emacsvox-epub-url-executor url))))
               ;; Voice commands can separate words in the same heading.
               (spoken (string-join
                        (seq-keep
                         (lambda (line)
                           (when (string-match (rx bos "q {" (group (* nonl)) "}") line)
                             (string-trim (match-string 1 line))))
                         (split-string wire "\n"))
                        " ")))
          (should (string-prefix-p (cadr sample) spoken))
          (when (caddr sample)
            (should-not (string-search (caddr sample) spoken))))))))

(ert-deftest emacsvox-epub-missing-chapter-leaves-other-pages-alone ()
  "A broken link cannot schedule settings for the next EWW document."
  (let ((emacsvox-epub-this-epub (make-emacsvox-epub :base "OPS/"))
        (emacsvox-eww-post-hook '(ignore)))
    (should-error (emacsvox-epub-url-executor "cid:absent.xhtml"))
    (should (equal emacsvox-eww-post-hook '(ignore)))))

(ert-deftest emacsvox-epub-unrendered-pages-leave-no-reader-behind ()
  "A failed transformation, browser failure or handoff leaves other pages alone."
  (let ((book (make-emacsvox-epub :base "OPS/" :path "fixture.epub"
                                  :html '("OPS/part.xhtml")
                                  :ls '("OPS/part.xhtml"))))
    (dolist (view '(chapter files transform))
      (dolist (exit '(error quit external))
        (with-temp-buffer
          (let* ((emacsvox-epub-scratch (current-buffer))
                 (emacsvox-eww-post-hook '(ignore))
                 (open (lambda ()
                         (if (eq view 'files)
                             (emacsvox-epub-browse-files book)
                           (emacsvox-epub-browse-content
                            book "part.xhtml" nil (and (eq view 'transform) "toc"))))))
            (cl-letf (((symbol-function 'emacsvox-epub--archive-output)
                       (lambda (&rest _) "<p>Opening.</p>"))
                      ((symbol-function 'emacsvox-xslt-region)
                       (lambda (&rest _) (user-error "Conversion failed")))
                      ((symbol-function 'browse-url-of-buffer)
                       (lambda ()
                         (pcase exit
                           ('error (user-error "Browser failed"))
                           ('quit (signal 'quit nil))
                           ('external 'opened)))))
              (cond
               ((or (eq view 'transform) (eq exit 'error))
                (should-error (funcall open) :type 'user-error))
               ((eq exit 'quit)
                (should (eq 'quit (condition-case nil (funcall open)
                                    (quit 'quit)))))
               (t (should (eq (funcall open) 'opened))))
              (should (equal emacsvox-eww-post-hook '(ignore))))))))))

(ert-deftest emacsvox-epub-delayed-reading-belongs-to-one-page ()
  "Delayed retrieval reads only the requested page, even if EWW is reused."
  (save-window-excursion
    (dolist (navigate '(nil t))
      (with-temp-buffer
        (let ((target (current-buffer))
              (eww-mode-hook nil)
              (emacsvox-eww-rename-buffer nil)
              (eww-retrieve-command '("delayed-reader"))
              (emacsvox-eww-post-hook nil)
              (emacsvox-epub-scratch (generate-new-buffer " *epub-test*"))
              (book (make-emacsvox-epub :base "OPS/" :html '("OPS/part.xhtml")))
              (url "file:///tmp/epub-test.html")
              (page (make-temp-file "epub-test-" nil ".html"))
              spoken)
          (unwind-protect
              (progn
                (eww-mode)
                (setq-local eww-data (list :url url :title ""))
                (switch-to-buffer target)
                (cl-letf (((symbol-function 'browse-url-of-buffer)
                           (lambda () (setq-local browse-url-temp-file-name page)))
                          ((symbol-function 'browse-url-file-url) (lambda (_) url))
                          ((symbol-function 'emacsvox-speak-header-line) #'ignore)
                          ((symbol-function 'emacsvox-speak-buffer)
                           (lambda () (push (current-buffer) spoken))))
                  (emacsvox-epub-browse-files book)
                  (should-not emacsvox-eww-post-hook)
                  (when navigate
                    (setq eww-data (list :url url :title "Another book")))
                  (plist-put eww-data :title "Chapter")
                  (run-hooks 'eww-after-render-hook)
                  (run-hooks 'eww-after-render-hook)
                  (should (equal spoken (unless navigate (list target))))
                  (should-not emacsvox-eww-post-hook)))
            (when (file-exists-p page) (delete-file page))
            (kill-buffer emacsvox-epub-scratch)))))))

(ert-deftest emacsvox-epub-eww-history-follows-the-displayed-book ()
  "An ordinary page between two books never uses either book's link handler."
  (skip-unless (libxml-available-p))
  (save-window-excursion
    (with-temp-buffer
      (let ((target (current-buffer))
            (eww-mode-hook nil)
            (eww-auto-rename-buffer nil)
            (emacsvox-eww-rename-buffer nil)
            (emacsvox-speak-messages nil)
            (emacsvox-eww-post-hook nil)
            (first (make-emacsvox-epub :html '("First.xhtml")))
            (second (make-emacsvox-epub :html '("Second.xhtml"))))
        (eww-mode)
        (switch-to-buffer target)
        (cl-labels
            ((render (contents)
               (let ((data (generate-new-buffer " *chapter-data*")))
                 (with-current-buffer data
                   (insert "Content-Type: text/html; charset=utf-8\n\n"
                           "<html><head><title>Books</title></head><body>"
                           contents "</body></html>")
                   (goto-char (point-min)))
                 (with-current-buffer target
                   (eww "file:///tmp/book-test.html" nil data))))
             (check-page (text book)
               (should (string-match-p text (buffer-string)))
               (should (eq emacsvox-epub-this-epub book))
               (should (eq emacsvox-we-url-executor
                           (and book #'emacsvox-epub-url-executor)))))
          (cl-letf (((symbol-function 'browse-url-of-buffer)
                     (lambda () (render (buffer-string))))
                    ((symbol-function 'emacsvox-speak-buffer) #'ignore)
                    ((symbol-function 'emacsvox-speak-header-line) #'ignore))
            (with-temp-buffer
              (let ((emacsvox-epub-scratch (current-buffer)))
                (emacsvox-epub-browse-files first)
                (with-current-buffer target (check-page "First" first))
                (render "<p>Other document</p>")
                (with-current-buffer target (check-page "Other" nil))
                (emacsvox-epub-browse-files second)))
            (check-page "Second" second)
            (eww-back-url)
            (check-page "Other" nil)
            (eww-back-url)
            (check-page "First" first)
            (eww-forward-url)
            (check-page "Other" nil)
            (eww-forward-url)
            (check-page "Second" second)))))))

(ert-deftest emacsvox-epub-chapter-reading-does-not-require-tracking ()
  "Read a short chapter on either server and identify the source in each plan."
  (dolist (tracked '(nil t))
    (let* (contexts
           (emacsvox-aural-plan-presented-hook
            (list (lambda (plan)
                    (push (emacsvox-aural-concrete-plan-context plan) contexts))))
           (wire
            (emacsvox-test--epub-read
             (concat "<html><head><title>Chapter</title></head>"
                     "<body><p>Opening.</p><p>Closing.</p></body></html>")
             tracked (lambda () (emacsvox-epub-url-executor "cid:part.xhtml")))))
      (should (string-match-p "select-object" wire))
      (should (string-match-p "Opening" wire))
      (should (eq (and (string-match-p "tracked_dispatch" wire) t) tracked))
      (unless tracked (should (string-match-p "Closing" wire)))
      (should contexts)
      (dolist (context contexts)
        (should (eq (plist-get context :module) 'epub))
        (should (eq (plist-get context :occasion) 'continuous))))))

(ert-deftest emacsvox-epub-long-chapter-without-tracking-reads-one-page ()
  "Bound the first reading without changing window layout or inventing a position."
  (save-window-excursion
    (delete-other-windows)
    (let* ((other (split-window-below))
           (wire
            (emacsvox-test--epub-read
             (concat "<html><head><title>Long</title></head><body><p>Opening.</p>"
                     (apply #'concat (make-list 1500 "<p>One sentence for each paragraph.</p>"))
                     "<p>Closing.</p></body></html>")
             nil (lambda () (emacsvox-epub-url-executor "cid:part.xhtml")) t)))
      (should (window-live-p other))
      (should (string-match-p "Opening" wire))
      (should-not (string-match-p "Closing\\|tracked_dispatch" wire))
      (should (< (length wire) 10000)))))

(ert-deftest emacsvox-epub-full-book-mark-stays-at-the-spoken-position ()
  "Return to mid-line and announce that line after the movement sound."
  (skip-unless (and (executable-find "zip") emacsvox-epub-unzip
                    emacsvox-epub-zipinfo (libxml-available-p)))
  (ert-with-temp-directory directory
    (let ((emacsvox-eww-marks (make-hash-table :test #'equal))
          (emacsvox-eww-post-hook nil) (eww-mode-hook nil)
          (shr-width 63) (shr-use-fonts nil)
          (emacsvox-speak-messages nil) (tts-quiet t) output)
      (unwind-protect
          (save-window-excursion
            (let ((file (emacsvox-test--epub-create directory "two paragraphs.epub")))
              (emacsvox-epub-eww file)
              (setq output (current-buffer))
              (search-forward "Fixture ch")
              (puthash "Place" (make-emacsvox-eww-mark
                                :type 'epub :book file :name "Place" :point (point))
                       emacsvox-eww-marks)
              (dolist (state '(open closed))
                (ert-info ((symbol-name state))
                  (if (eq state 'closed) (kill-buffer output)
                    (goto-char (point-max)))
                  (let* ((result (emacsvox-test--bookshare-output
                                  (lambda ()
                                    (funcall-interactively #'emacsvox-eww-open-mark "Place")
                                    (setq output (current-buffer)))))
                         (wire (car result)))
                    (with-current-buffer output
                      (should (looking-at "apter"))
                      (dolist (plan (cadr result))
                        (should (equal (emacsvox-aural-concrete-plan-object-id plan)
                                       (list 'epub 'position (point))))))
                    (should (= 1 (cl-count "s" (split-string wire "\n") :test #'equal)))
                    (should (string-match "large-movement" wire))
                    (should (string-match "Fixture chapter" wire (match-end 0)))
                    (should-not (string-match-p "Fixture chapter" wire (match-end 0)))
                    (should-not (string-match-p (rx (or "scroll" "open-object" "tick-tick"
                                                       "Fixture Book" "Saved")) wire))
                    (should (seq-some
                             (lambda (plan)
                               (let ((context (emacsvox-aural-concrete-plan-context plan)))
                                 (and (eq (plist-get context :module) 'epub)
                                      (eq (plist-get context :occasion) 'navigation)
                                      (memq 'focus-entered
                                            (plist-get (emacsvox-aural-concrete-plan-facts plan)
                                                       :events)))))
                             (cadr result)))
                    (should-not emacsvox-eww-post-hook))))))
        (when (buffer-live-p output) (kill-buffer output))))))

(ert-deftest emacsvox-epub-mark-outside-a-revised-book ()
  "Leave point and the saved mark alone after a chapter disappears."
  (skip-unless (and (executable-find "zip") emacsvox-epub-unzip
                    emacsvox-epub-zipinfo (libxml-available-p)))
  (require 'ol)
  (ert-with-temp-directory directory
    (let* ((default-directory (file-name-as-directory directory))
           (file (emacsvox-test--epub-create directory "revised.epub"))
           (emacsvox-eww-marks (make-hash-table :test #'equal))
           (emacsvox-eww-marks-file (expand-file-name "marks"))
           (emacsvox-eww-post-hook nil) (eww-mode-hook nil)
           (emacsvox-speak-messages nil) (tts-quiet t)
           (shr-use-fonts nil) (org-stored-links nil) output saved)
      (with-temp-file "OPS/last.xhtml"
        (insert "<html><body><p>Final chapter.</p></body></html>"))
      (should (zerop (call-process "zip" nil nil nil "-q" file "OPS/last.xhtml")))
      (unwind-protect
          (save-window-excursion
            (emacsvox-epub-eww file)
            (setq output (current-buffer))
            (search-forward "Final chapter.")
            (setq saved (point))
            (funcall-interactively #'emacsvox-eww-add-mark "Place")
            (kill-buffer output)
            (should (zerop (call-process "zip" nil nil nil "-qd" file "OPS/last.xhtml")))
            (dolist (start '(1 4))
              (let* ((result
                      (emacsvox-test--bookshare-output
                       (lambda ()
                         (when (buffer-live-p output)
                           (switch-to-buffer output)
                           (goto-char start))
                         (funcall-interactively #'emacsvox-eww-open-mark "Place")
                         (setq output (current-buffer)))))
                     (wire (car result)))
                (with-current-buffer output
                  (should (> saved (point-max)))
                  (should (= start (point))))
                (should (= saved (emacsvox-eww-mark-point (gethash "Place" emacsvox-eww-marks))))
                (should (string-search "Mark outside this text" wire))
                (should-not (string-search "large-movement" wire))
                (should (memq 'operation-failed
                              (plist-get (emacsvox-aural-concrete-plan-facts (caadr result))
                                         :events))))))
        (when (buffer-live-p output) (kill-buffer output))))))

(ert-deftest emacsvox-epub-full-book-mark-failure-leaves-no-page-action ()
  "A failed EPUB open must not move point on the next EWW page."
  (let ((emacsvox-eww-marks (make-hash-table :test #'equal))
        (emacsvox-eww-post-hook (list #'ignore)))
    (puthash "Place" (make-emacsvox-eww-mark
                      :type 'epub :book "/example/missing.epub" :point 20)
             emacsvox-eww-marks)
    (cl-letf (((symbol-function 'emacsvox-epub-make-epub)
               (lambda (&rest _) (user-error "Missing book"))))
      (should-error (emacsvox-eww-open-mark "Place") :type 'user-error)
      (should (equal emacsvox-eww-post-hook (list #'ignore))))))

(ert-deftest emacsvox-epub-owned-render-buffer ()
  "An open buffer called Full Text EPub is never part of a new book."
  (skip-when (get-buffer "Full Text EPub"))
  (skip-unless (and (executable-find "zip") emacsvox-epub-unzip
                    emacsvox-epub-zipinfo (libxml-available-p)))
  (let* ((directory (make-temp-file "epub-render-" t))
         (original (generate-new-buffer "Full Text EPub"))
         (shr-width 63) (shr-use-fonts nil)
         (emacsvox-eww-post-hook nil) (eww-mode-hook nil)
         (emacsvox-speak-messages nil) (tts-quiet t)
         shown)
    (unwind-protect
        (save-window-excursion
          (with-current-buffer original (insert "Other work"))
          (cl-letf (((symbol-function 'emacsvox-icon) #'ignore)
                    ((symbol-function 'emacsvox-speak-mode-line) #'ignore))
            (emacsvox-epub-eww (emacsvox-test--epub-create directory "book.epub")))
          (setq shown (current-buffer))
          (should (string-match-p "Fixture chapter" (buffer-string)))
          (should-not (string-match-p "Other work" (buffer-string)))
          (should (eq original (get-buffer "Full Text EPub")))
          (with-current-buffer original (should (equal "Other work" (buffer-string)))))
      (when (buffer-live-p shown) (kill-buffer shown))
      (when (buffer-live-p original) (kill-buffer original))
      (delete-directory directory t))))

(ert-deftest emacsvox-epub-and-bookshare-opening-cues ()
  "Stop before announcing an opened library or book once."
  (skip-unless (display-graphic-p))
  (skip-unless (and (executable-find "zip") emacsvox-epub-unzip
                    emacsvox-epub-zipinfo (libxml-available-p)))
  (dolist (reader '(bookshare epub))
    (let* ((emacsvox-bookshare-interaction-buffer (generate-new-buffer-name "*Library*"))
           (eww-mode-hook nil)
           (emacsvox-eww-post-hook nil)
           (emacsvox-mail-alert nil)
           shown
           (result
            (save-window-excursion
              (unwind-protect
                  (emacsvox-test--bookshare-output
                   (lambda ()
                     (if (eq reader 'epub)
                         (emacsvox-epub-eww
                          (emacsvox-test--epub-create default-directory "book.epub"))
                       (call-interactively #'emacsvox-bookshare))
                     (setq shown (current-buffer))))
                (when (buffer-live-p shown) (kill-buffer shown)))))
           (wire (car result))
           (title (if (eq reader 'epub) "Fixture Book" "Bookshare Library")))
      (should (string-match "^s$" wire))
      (should (string-match "open-object" wire (match-end 0)))
      (should (string-match title wire (match-end 0)))
      (should-not (string-match-p title wire (match-end 0)))
      (should-not (string-match-p "select-object" wire))
      (should (= 1 (cl-count "s" (split-string wire "\n") :test #'equal)))
      (should (seq-some
               (lambda (plan)
                 (let ((context (emacsvox-aural-concrete-plan-context plan)))
                   (and (eq (plist-get context :module) reader)
                        (eq (plist-get context :occasion) 'state-change))))
               (cadr result))))))

(ert-deftest emacsvox-epub-relative-links-follow-the-rendered-page ()
  "Use each EWW page's chapter for relative links, including on Back."
  (skip-unless (libxml-available-p))
  (require 'emacsvox-we)
  (save-window-excursion
    (with-temp-buffer
      (let* ((target (current-buffer))
             (eww-mode-hook nil)
             (eww-auto-rename-buffer nil)
             (emacsvox-eww-rename-buffer nil)
             (emacsvox-speak-messages nil)
             (emacsvox-speak-directory-settings ".emacsvox-absent-fixture.el")
             (emacsvox-eww-post-hook nil)
             (emacsvox-epub-scratch (generate-new-buffer " *epub-link*"))
             (members '(("OPS/text/part.xhtml" .
                         "<h1>Start</h1><h2 id='two'>Second</h2>
<a href='#two'>Here</a> <a href='next.xhtml#three'>Sibling</a>
<a href='../other%20file.xhtml#four'>Parent</a>
<a href='../../absent.xhtml'>Missing</a>
<a href='https://example.invalid/help#topic'>Website</a>")
                        ("OPS/text/next.xhtml" .
                         "<h1>Another chapter</h1><p id='three'>Third</p>")
                        ("OPS/absent.xhtml" . "<h1>Unrelated chapter</h1>")
                        ("OPS/other%20file.xhtml" . "<h1>Wrong chapter</h1>")
                        ("OPS/other file.xhtml" .
                         "<h1>Other</h1><h2 id='four'>Fourth</h2>")))
             (book (make-emacsvox-epub :base "OPS/" :path "fixture.epub"
                                       :ls (mapcar #'car members)))
             readings external)
        (eww-mode)
        (switch-to-buffer target)
        (unwind-protect
            (cl-labels
                ((follow (label)
                   (goto-char (point-min))
                   (search-forward label)
                   (backward-char)
                   (should (get-text-property (point) 'shr-url))
                   (call-interactively #'emacsvox-we-url-expand-and-execute))
                 (render ()
                   (let ((data (generate-new-buffer " *epub-link-data*"))
                         (body (buffer-string)))
                     (with-current-buffer data
                       (insert "Content-Type: text/html; charset=utf-8\n\n"
                               "<html><body>" body "</body></html>")
                       (goto-char (point-min)))
                     (with-current-buffer target
                       (eww "file:///tmp/book.html" nil data)))))
              (cl-letf (((symbol-function 'emacsvox-epub--archive-output)
                         (lambda (&rest args) (cdr (assoc (car (last args)) members))))
                        ((symbol-function 'browse-url-of-buffer) #'render)
                        ((symbol-function 'browse-url)
                         (lambda (url &rest _) (setq external url)))
                        ((symbol-function 'emacsvox-speak-header-line) #'ignore)
                        ((symbol-function 'emacsvox-speak--read-from-point)
                         (lambda (module &rest _)
                           (push (list module (string-trim (thing-at-point 'line t)))
                                 readings))))
                (emacsvox-epub-browse-content book "text/part.xhtml" nil)
                (follow "Website")
                (should (equal external "https://example.invalid/help#topic"))
                (should-error (follow "Missing"))
                (should (equal (plist-get eww-data :emacsvox-epub-member)
                               "OPS/text/part.xhtml"))
                (follow "Here")
                (follow "Parent")
                (eww-back-url)
                (let ((current-prefix-arg '(4))) (follow "Sibling"))
                (should (equal (nreverse readings)
                               '((epub "Start") (epub "Second")
                                 (epub "Fourth") (epub "Third"))))))
          (kill-buffer emacsvox-epub-scratch))))))

(ert-deftest emacsvox-epub-file-list-preserves-literal-link-names ()
  "Keep the exact label and open the right member despite reserved characters."
  (require 'emacsvox-we)
  (save-window-excursion
    (dolist (name '("OPS/c#d.xhtml" "OPS/tag\"&lt;?.xhtml" "OPS/part%20one.xhtml"))
      (ert-info (name)
        (let ((wire
               (emacsvox-test--epub-read
                "<html><body>Selected chapter.</body></html>" nil
                (lambda ()
                  (let ((book emacsvox-epub-this-epub))
                    (setf (emacsvox-epub-ls book) (list name "OPS/part one.xhtml")
                          (emacsvox-epub-html book) (emacsvox-epub-ls book))
                    (emacsvox-epub-browse-files book)
                    (with-current-buffer (window-buffer)
                      (goto-char (point-min))
                      (search-forward name)
                      (backward-char)
                      (call-interactively #'emacsvox-we-url-expand-and-execute)
                      (should (equal name (plist-get eww-data :emacsvox-epub-member))))))
                t)))
          (should (string-search "Selected chapter" wire)))))))

(ert-deftest emacsvox-epub-full-book-links-use-the-rendered-chapter ()
  "Read the right destination within a book, even with repeated section IDs."
  (skip-unless (and (executable-find "zip") emacsvox-epub-unzip
                    emacsvox-epub-zipinfo (libxml-available-p)))
  (ert-with-temp-directory directory
    (let* ((default-directory (file-name-as-directory directory))
           (file (emacsvox-test--epub-create directory "links.epub"))
           (emacsvox-eww-post-hook nil) (eww-mode-hook nil)
           (emacsvox-speak-messages nil) (tts-quiet t)
           (shr-use-fonts nil) (shr-width 55) output external)
      (make-directory "OPS/text")
      (with-temp-file "OPS/toc.ncx"
        (insert "<ncx><navMap><navPoint><content src='text/one.xhtml'/>"
                "<content src='two%20parts.xhtml'/></navPoint></navMap></ncx>"))
      (with-temp-file "OPS/text/one.xhtml"
        (insert "<html><body><p id='same'>Alpha.</p>"
                "<p><a href='../two%20parts.xhtml#s%61me'>ToBeta</a> "
                "<a href='../two%20parts.xhtml'>ToStart</a> "
                "<a href='../two%20parts.xhtml#lost'>Missing</a> "
                "<a href='../chapter%20one%27s%20%5B1%5D.xhtml'>Omitted</a> "
                "<a href='https://example.invalid/'>Web</a></p></body></html>"))
      (with-temp-file "OPS/two parts.xhtml"
        (insert "<html><body><h1>Second</h1><p id='same'>Beta.</p>"
                "<p><a href='#same'>Here</a> "
                "<a href='text/one.xhtml#same'>ToAlpha</a></p></body></html>"))
      (should (zerop (call-process "zip" nil nil nil "-q" file
                                   "OPS/toc.ncx" "OPS/text/one.xhtml" "OPS/two parts.xhtml")))
      (unwind-protect
          (save-window-excursion
            (emacsvox-epub-eww file t)
            (setq output (current-buffer))
            (cl-letf (((symbol-function 'browse-url)
                       (lambda (url &rest _) (setq external url)))
                      ((symbol-function 'completing-read)
                       (lambda (&rest _) (ert-fail "Unexpected executor prompt"))))
              (dolist (test '(("ToBeta" "RET" "Beta." t)
                              ("Here" "e e" "Beta." t)
                              ("ToAlpha" "e e" "Alpha." t)
                              ("ToStart" "RET" "Second" t)
                              ("Missing" "RET" "Section not found" nil)
                              ("Omitted" "e e" "Chapter not in this view" nil)))
                (pcase-let ((`(,label ,key ,text ,moved) test))
                  (ert-info ((format "%s on %s" key label))
                    (goto-char (point-min))
                    (search-forward label)
                    (backward-char)
                    (let* ((start (point))
                           (result (emacsvox-test--bookshare-output
                                    (lambda ()
                                      (switch-to-buffer output)
                                      (call-interactively (key-binding (kbd key))))))
                           (wire (car result)))
                      (should-not external)
                      (should (string-search text wire))
                      (should-not (string-search "button." wire))
                      (if moved
                          (progn
                            (should (looking-at (regexp-quote text)))
                            (dolist (plan (cadr result))
                              (should (equal (emacsvox-aural-concrete-plan-object-id plan)
                                             (list 'epub 'position (point)))))
                            (should (string-match "large-movement" wire))
                            (should (string-search text wire (match-end 0))))
                        (should (= (point) start))
                        (should-not (string-search "large-movement" wire)))
                      (should
                       (seq-some
                        (lambda (plan)
                          (let ((context (emacsvox-aural-concrete-plan-context plan)))
                            (and (eq (plist-get context :module) 'epub)
                                 (eq (plist-get context :occasion) 'navigation)
                                 (memq (if moved 'focus-entered 'operation-failed)
                                       (plist-get (emacsvox-aural-concrete-plan-facts plan)
                                                  :events)))))
                        (cadr result)))))))
              (goto-char (point-min))
              (search-forward "Web")
              (backward-char)
              (call-interactively (key-binding (kbd "RET")))
              (should (equal external "https://example.invalid/"))))
        (when (buffer-live-p output) (kill-buffer output))))))

(ert-deftest emacsvox-epub-navigation-reads-the-referenced-chapters-in-order ()
  "Use the table of contents directory and decode each member name once."
  (skip-unless (and (executable-find "zip") emacsvox-epub-unzip
                    emacsvox-epub-zipinfo (libxml-available-p)))
  (ert-with-temp-directory directory
    (let* ((default-directory (file-name-as-directory directory))
           (file (emacsvox-test--epub-create directory "navigation.epub"))
           (emacsvox-eww-post-hook nil) (eww-mode-hook nil)
           (emacsvox-speak-messages nil) (tts-quiet t)
           (shr-use-fonts nil) output)
      (with-temp-file "OPS/toc.ncx"
        (insert "<ncx><navMap><navPoint><content src='../new%20part.xhtml#one'/>"
                "<content src='chapter%20one%27s%20%5B1%5D.xhtml'/>"
                "<content src='../new%20part.xhtml#two'/></navPoint></navMap></ncx>"))
      (with-temp-file "new part.xhtml"
        (insert "<html><body><p>First page.</p></body></html>"))
      (should (zerop (call-process "zip" nil nil nil "-q" file
                                   "OPS/toc.ncx" "new part.xhtml")))
      (unwind-protect
          (save-window-excursion
            (let ((current-prefix-arg '(4)))
              (funcall-interactively #'emacsvox-epub-eww file current-prefix-arg))
            (setq output (current-buffer))
            (should (search-forward "First page." nil t))
            (should (search-forward "Fixture chapter." nil t))
            (should-not (search-forward "First page." nil t)))
        (when (buffer-live-p output) (kill-buffer output))))))

(ert-deftest emacsvox-epub-old-chapter-mark-explains-how-to-replace-it ()
  "An older mark cannot identify its chapter.  Keep book metadata out of errors."
  (let* ((book (make-emacsvox-epub :path "/example/PrivateBook.epub"
                                   :author "PrivateAuthor" :title "PrivateTitle"))
         (mark (make-emacsvox-eww-mark :type 'epub :book book :name "Here" :point 12))
         (emacsvox-eww-marks (make-hash-table :test #'equal))
         (origin (current-buffer))
         (emacsvox-eww-post-hook nil))
    (puthash "Here" mark emacsvox-eww-marks)
    (let ((notice (error-message-string
                   (should-error (emacsvox-eww-open-mark "Here") :type 'user-error))))
      (should (string-match-p "chapter" notice))
      (should (string-match-p "Recreate" notice))
      (should-not (string-match-p "Private" notice)))
    (should (eq origin (current-buffer)))
    (should (eq mark (gethash "Here" emacsvox-eww-marks)))
    (should-not emacsvox-eww-post-hook)))

(ert-deftest emacsvox-epub-chapter-mark-restores-only-its-own-page ()
  "Retain the chapter and position across saves, page changes and reopening."
  (skip-unless (and (executable-find "zip") emacsvox-epub-unzip
                    emacsvox-epub-zipinfo (libxml-available-p)))
  (require 'ol)
  (ert-with-temp-directory directory
    (save-window-excursion
      (with-temp-buffer
        (let* ((default-directory (file-name-as-directory directory))
               (file (emacsvox-test--epub-create directory "my book.epub"))
               (member "OPS/chapter one's [1].xhtml")
               (emacsvox-eww-marks-file (expand-file-name "marks"))
               (emacsvox-eww-marks (make-hash-table :test #'equal))
               (draft (generate-new-buffer " *chapter-html*"))
               (emacsvox-epub-scratch (buffer-name draft))
               (emacsvox-speak-directory-settings ".no-fixture-settings")
               (eww-mode-hook nil) (eww-auto-rename-buffer nil)
               (emacsvox-eww-rename-buffer nil) (emacsvox-eww-post-hook nil)
               (emacsvox-speak-messages nil) (tts-quiet t)
               (org-stored-links nil) (shr-width 64) (shr-use-fonts nil)
               (target (current-buffer)) (renders 0))
          (with-current-buffer draft
            (buffer-enable-undo)
            (insert "Unsaved notes"))
          (with-temp-file "OPS/other.xhtml"
            (insert "<html><body>Another chapter in the same book.</body></html>"))
          (should (zerop (call-process "zip" nil nil nil "-q" file "OPS/other.xhtml")))
          (eww-mode)
          (switch-to-buffer target)
          (unwind-protect
              (cl-letf (((symbol-function 'browse-url-of-buffer)
                         (lambda ()
                           (let ((data (generate-new-buffer " *chapter-data*"))
                                 (html (buffer-string)))
                             (cl-incf renders)
                             (with-current-buffer data
                               (insert "Content-Type: text/html; charset=utf-8\n\n" html)
                               (goto-char (point-min)))
                             (with-current-buffer target
                               (eww "file:///tmp/book-view.html" nil data))))))
                (let ((book (emacsvox-epub-make-epub file)))
                  (should (buffer-live-p draft))
                  (with-current-buffer (emacsvox-epub-get-contents book member)
                    (should-not (eq draft (current-buffer)))
                    (kill-buffer))
                  (emacsvox-epub-browse-content book member nil)
                  (search-forward "Saved")
                  (goto-char (match-beginning 0))
                  (let ((noninteractive nil)) (emacsvox-eww-add-mark "Place"))
                  (setq emacsvox-eww-marks nil)
                  (emacsvox-eww-marks-load)
                  (goto-char (point-min))
                  (emacsvox-eww-open-mark "Place")
                  (should (= renders 1))
                  (should (looking-at "Saved"))
                  (emacsvox-epub-browse-content book "other.xhtml" nil)
                  (should (looking-at "Another"))
                  (emacsvox-eww-open-mark "Place")
                  (should (= renders 3))
                  (should (looking-at "Saved"))
                  (should (equal (plist-get eww-data :emacsvox-epub-member) member))
                  (should-not emacsvox-eww-post-hook)
                  (with-current-buffer draft
                    (should (equal (buffer-string) "Unsaved notes"))
                    (should (consp buffer-undo-list)))
                  (with-temp-buffer
                    (insert-file-contents emacsvox-eww-marks-file)
                    (should-not (string-search "Fixture Author" (buffer-string))))))
            (when (buffer-live-p draft) (kill-buffer draft))))))))

(ert-deftest emacsvox-epub-mark-remembers-contents-order ()
  "An open copy in filename order cannot receive a mark from contents order."
  (skip-unless (and (executable-find "zip") emacsvox-epub-unzip
                    emacsvox-epub-zipinfo (libxml-available-p)))
  (require 'ol)
  (ert-with-temp-directory directory
    (let* ((default-directory (file-name-as-directory directory))
           (file (emacsvox-test--epub-create directory "edition.epub"))
           (emacsvox-eww-marks-file (expand-file-name "marks"))
           (emacsvox-eww-marks (make-hash-table :test #'equal))
           (org-stored-links nil) (eww-mode-hook nil) (emacsvox-eww-post-hook nil)
           (emacsvox-speak-messages nil) (tts-quiet t)
           (shr-use-fonts nil) (shr-width 65) ordered ordinary)
      (with-temp-file "OPS/before.xhtml"
        (insert "<html><body><p>Preface absent from the contents.</p></body></html>"))
      (should (zerop (call-process "zip" nil nil nil "-q" file "OPS/before.xhtml")))
      (unwind-protect
          (save-window-excursion
            (emacsvox-epub-eww file t)
            (setq ordered (current-buffer))
            (search-forward "Saved")
            (goto-char (match-beginning 0))
            (emacsvox-eww-add-mark "Place")
            (kill-buffer ordered)
            (emacsvox-epub-eww file)
            (setq ordinary (current-buffer))
            (should (looking-at "Preface"))
            (emacsvox-eww-open-mark "Place")
            (setq ordered (current-buffer))
            (should (looking-at "Saved"))
            (should-not (eq ordinary ordered))
            (should-not (string-search "Preface" (buffer-string)))
            (should (with-current-buffer ordinary (looking-at "Preface"))))
        (dolist (buffer (list ordinary ordered))
          (when (buffer-live-p buffer) (kill-buffer buffer)))))))

(ert-deftest emacsvox-epub-open-without-xslt-reads-the-chapter-links ()
  "Open a book without the optional processor and follow its file list."
  (save-window-excursion
    (let* ((emacsvox-xslt nil)
           contexts
           (emacsvox-aural-plan-presented-hook
            (list (lambda (plan)
                    (push (emacsvox-aural-concrete-plan-context plan) contexts))))
           (wire
            (emacsvox-test--epub-read
             "<html><body><p>Chapter words.</p></body></html>" nil
             (lambda ()
               (let ((book emacsvox-epub-this-epub))
                 (setf (emacsvox-epub-toc book) "OPS/toc.ncx"
                       (emacsvox-epub-html book) '("OPS/part.xhtml")
                       (emacsvox-epub-ls book) '("OPS/toc.ncx" "OPS/part.xhtml"))
                 (cl-letf (((symbol-function 'emacsvox-epub-make-epub)
                            (lambda (_file) book)))
                   (funcall-interactively #'emacsvox-epub-open "fixture.epub"))
                 (with-current-buffer (window-buffer)
                   (should (equal (emacsvox-epub--mark-location)
                                  '(:path "fixture.epub" :member nil)))
                   (goto-char (point-min))
                   (search-forward "OPS/part.xhtml")
                   (backward-char)
                   (emacsvox-aural-flush-pending-deliveries tts-speaker-process)
                   (should contexts)
                   (dolist (context contexts)
                     (should (eq 'epub (plist-get context :module)))
                     (should (eq 'continuous (plist-get context :occasion))))
                   (call-interactively #'emacsvox-we-url-expand-and-execute)
                   (should (equal "OPS/part.xhtml" (plist-get eww-data :emacsvox-epub-member))))))
             t)))
      (should (string-search "part.xhtml" wire))
      (should (string-search "Chapter words" wire)))))

(ert-deftest emacsvox-epub-contents-mark-needs-xslt ()
  "Explain an unavailable contents page without changing the reader's place."
  (skip-unless (and (executable-find "zip") emacsvox-epub-unzip
                    emacsvox-epub-zipinfo (libxml-available-p)))
  (ert-with-temp-directory directory
    (save-window-excursion
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (insert "Current chapter")
        (goto-char 4)
        (let* ((default-directory (file-name-as-directory directory))
               (file (emacsvox-test--epub-create directory "my book.epub"))
               (toc (emacsvox-epub-toc (emacsvox-epub-make-epub file)))
               (mark (make-emacsvox-eww-mark :type 'epub :point 3
                                             :book (list :path file :member toc)))
               (emacsvox-eww-marks (make-hash-table :test #'equal))
               (emacsvox-eww-post-hook nil)
               (origin (current-buffer)))
          (should toc)
          (puthash "Contents" mark emacsvox-eww-marks)
          (dolist (emacsvox-xslt '(nil "missing-xslt-processor-for-this-test"))
            (cl-letf (((symbol-function 'browse-url-of-buffer)
                       (lambda () (ert-fail "Tried to display an empty contents page"))))
              (let ((notice (error-message-string
                             (should-error (emacsvox-eww-open-mark "Contents")
                                           :type 'user-error))))
                (should (string-match-p "contents.*xsltproc" notice))))
            (should (eq (window-buffer) origin))
            (should (eq (current-buffer) origin))
            (should (= (point) 4))
            (should (eq mark (gethash "Contents" emacsvox-eww-marks)))
            (should-not emacsvox-eww-post-hook)))))))

(ert-deftest emacsvox-epub-pending-lists-keep-separate-html ()
  "Opening a second book cannot replace the file awaited by the first."
  (save-window-excursion
    (ert-with-temp-directory directory
      (let ((eww-mode-hook nil) (emacsvox-eww-rename-buffer nil)
            (eww-retrieve-command '("delayed-reader"))
            (browse-url-temp-dir directory)
            (emacsvox-eww-post-hook nil)
            (one (generate-new-buffer " *First chapter list*"))
            (two (generate-new-buffer " *Second chapter list*"))
            files read)
        (unwind-protect
            (cl-letf (((symbol-function 'browse-url-of-file)
                       (lambda (path)
                         (push path files)
                         (with-current-buffer (window-buffer)
                           (setq-local eww-data (list :url (browse-url-file-url path))))))
                      ((symbol-function 'emacsvox-speak-buffer)
                       (lambda () (push (emacsvox-epub-title emacsvox-epub-this-epub) read))))
              (dolist (target (list one two))
                (switch-to-buffer target)
                (eww-mode)
                (let ((label (if (eq target one) "Apple" "Melon")))
                  (emacsvox-epub-browse-files
                   (make-emacsvox-epub :base "OPS/" :title label
                                       :html (list (concat "OPS/" label ".xhtml"))))))
              (should-not (equal (car files) (cadr files)))
              (with-temp-buffer
                (insert-file-contents (cadr files))
                (should (string-search "Apple.xhtml" (buffer-string)))
                (should-not (string-search "Melon" (buffer-string))))
              (dolist (target (list two one))
                (with-current-buffer target (run-hooks 'eww-after-render-hook)))
              (should (equal '("Apple" "Melon") read))
              (should-not (cl-some #'file-exists-p files)))
          (dolist (buffer (list one two))
            (when (buffer-live-p buffer) (kill-buffer buffer))))))))

(ert-deftest emacsvox-epub-other-browser-can-open-the-handed-off-file ()
  "A separate browser can still read the page when the command returns."
  (ert-with-temp-directory directory
    (dolist (replace '(nil t))
      (let* ((browse-url-temp-dir directory)
             (emacsvox-eww-post-hook '(ignore))
             (book (make-emacsvox-epub :base "OPS/" :html '("Pear.xhtml")))
             (kill-emacs-hook nil) file)
        (unwind-protect
            (cl-letf (((symbol-function 'browse-url-of-file)
                       (lambda (path) (setq file path))))
              (emacsvox-epub-browse-files book)
              (should (equal emacsvox-eww-post-hook '(ignore)))
              (with-temp-buffer
                (insert-file-contents file)
                (should (string-search "Pear.xhtml" (buffer-string))))
              (when replace
                (rename-file file (expand-file-name "old.html" directory))
                (with-temp-file file (insert "New document"))))
          (run-hooks 'kill-emacs-hook))
        (should-not kill-emacs-hook)
        (if replace
            (with-temp-buffer
              (insert-file-contents file)
              (should (equal "New document" (buffer-string))))
          (should-not (file-exists-p file)))))))

(provide 'emacsvox-epub-tests)
;;; emacsvox-epub-tests.el ends here

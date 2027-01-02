;;; emacsvox-we-tests.el --- Web extraction advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'ert-x)
(mapc #'require '(url url-cookie url-history url-http))
(load (expand-file-name "../lisp/integrations/emacsvox-we.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-we-url-advice-is-current-and-direct ()
  "Current URL targets use native advice directly."
  (dolist (target emacsvox-we--url-advice-targets)
    (let ((function (intern (format "emacsvox--advice-%s-around" target))))
      (should (fboundp target))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-we-url-advice-preserves-result ()
  "URL advice calls its original once and preserves the return value."
  (let ((calls 0))
    (should
     (eq 'saved
         (emacsvox--advice-url-history-save-history-around
          (lambda (&rest _)
            (cl-incf calls)
            'saved)
          "history-file")))
    (should (= calls 1))))

(ert-deftest emacsvox-we-link-prefix-respects-the-executor ()
  "A prefix reaches a custom handler only when it accepts a second argument."
  (require 'emacsvox-eww)
  (require 'emacsvox-bookshare)
  (with-temp-buffer
    (let ((eww-mode-hook nil)
          (emacsvox-speak-messages nil)
          (tts-quiet t)
          (url "file:///example/book.xml#chapter")
          calls)
      (eww-mode)
      (let ((inhibit-read-only t)) (insert (propertize "Chapter" 'shr-url url)))
      (goto-char (point-min))
      (setq-local emacsvox-we-url-executor #'emacsvox-bookshare-url-executor)
      (cl-letf (((symbol-function 'emacsvox-bookshare-extract-and-view)
                 (lambda (target) (push (list target) calls))))
        (let ((current-prefix-arg '(4)))
          (call-interactively #'emacsvox-we-url-expand-and-execute)))
      (setq emacsvox-we-url-executor
            (lambda (target &rest args) (push (cons target args) calls)))
      (dolist (current-prefix-arg '(nil (4) -2))
        (call-interactively #'emacsvox-we-url-expand-and-execute))
      (should (equal (nreverse calls)
                     (list (list url) (list url) (list url '(4)) (list url -2)))))))

(ert-deftest emacsvox-we-count-releases-the-transform-on-success-and-error ()
  "Reading a count consumes its result, even when a count is missing."
  (dolist (text '("3" "" "0 error" "unknown"))
    (let ((result (generate-new-buffer " *sample count*")))
      (unwind-protect
          (progn
            (with-current-buffer result (insert text) (goto-char (point-min)))
            (cl-letf (((symbol-function 'emacsvox-xslt-url) (lambda (&rest _) result)))
              (if (equal "3" text)
                  (should (= 3 (emacsvox-we-count-tables "file:///test")))
                (should-error (emacsvox-we-count-tables "file:///test") :type 'user-error)))
            (should-not (buffer-live-p result)))
        (when (buffer-live-p result) (kill-buffer result))))))

(ert-deftest emacsvox-we-pending-transform-stays-with-the-requested-page ()
  "Open two pending pages, abandon a third and finish the first two out of order."
  (require 'emacsvox-eww)
  (skip-unless (libxml-available-p))
  (ert-with-temp-directory directory
    (save-window-excursion
      (let ((eww-mode-hook nil) (eww-retrieve-command nil)
            (eww-auto-rename-buffer nil) (emacsvox-eww-rename-buffer nil)
            (browse-url-browser-function 'eww-browse-url) (browse-url-handlers nil)
            (browse-url-new-window-flag nil) (emacsvox-we-xsl-p nil)
            (emacsvox-eww-pre-process-hook nil) (emacsvox-eww-post-hook nil)
            (emacsvox-we-filters-rename-buffer nil) (tts-quiet t)
            (fetch (symbol-function 'url-retrieve)) pages pending)
        (unwind-protect
            (progn
              (dolist (name '("Apples" "Pears" "Plums" "Other"))
                (let* ((file (expand-file-name (concat name ".html") directory))
                       (url (browse-url-file-url file))
                       (page (generate-new-buffer " *web filter*")))
                  (push page pages)
                  (with-temp-file file (insert "<html><body>Original</body></html>"))
                  (switch-to-buffer page)
                  (eww-mode)
                  (if (equal name "Other")
                      (progn
                        (eww-open-file file)
                        (should (string-search "Original" (buffer-string))))
                    (cl-letf (((symbol-function 'url-retrieve)
                               (lambda (&rest arguments)
                                 (push (list page name arguments) pending))))
                      (emacsvox-eww--browse-with-transform
                       url (lambda ()
                             (delete-region (point) (point-max))
                             (insert "<html><body>" name "</body></html>"))))
                    (when (equal name "Plums") (kill-buffer page)))))
              (should (= (length pending) 3))
              (should-not emacsvox-eww-pre-process-hook)
              (pcase-dolist (`(,page ,name ,arguments) pending)
                (apply fetch arguments)
                (when (buffer-live-p page)
                  (with-current-buffer page
                    (should (string-search name (buffer-string)))
                    (should-not emacsvox-eww--render-transform))))
              (cl-letf (((symbol-function 'browse-url) (lambda (&rest _) 'external)))
                (emacsvox-we-xslt-junk "//p" "https://example.invalid/" t))
              (should-not emacsvox-eww-pre-process-hook)
              (should-not emacsvox-eww-post-hook))
          (dolist (page pages) (when (buffer-live-p page) (kill-buffer page))))))))

(ert-deftest emacsvox-we-quoted-filters-preserve-values-and-match-the-right-node ()
  "Evaluate XPath once and keep the displayed query and base address literal."
  (skip-unless (and emacsvox-xslt (executable-find emacsvox-xslt)))
  (ert-with-temp-directory directory
    (let* ((style (expand-file-name "Fruit's style.xsl" directory))
           (base "https://example.invalid/d'Anjou?price=$5&unit=box")
           (html (concat "<html><body><table><tr><td>Other</td></tr></table>"
                         "<table id='red&apos;s&quot;box'><tr><td>Sue's \"Melon\"</td></tr></table>"
                         "</body></html>"))
           (query "//table[@id='unknown' or contains(@id,\"box\")]"))
      (with-temp-file style
        (insert "<xsl:stylesheet version='1.0' xmlns:xsl='http://www.w3.org/1999/XSL/Transform'>"
                "<xsl:output method='text'/>"
                "<xsl:param name='locator'/><xsl:param name='path'/><xsl:param name='base'/>"
                "<xsl:template match='/'><xsl:value-of select='$locator'/>|"
                "<xsl:value-of select='$path'/>|<xsl:value-of select='$base'/>"
                "</xsl:template></xsl:stylesheet>"))
      (cl-labels ((filter-page (xpath url &optional _speak)
                    (with-temp-buffer
                      (insert html)
                      (emacsvox-xslt-region
                       style (point-min) (point-max)
                       (emacsvox-xslt-params-from-xpath xpath url) t)
                      (should (equal (buffer-string) (concat "Sue's \"Melon\"|" xpath "|" base))))))
        (filter-page query base)
        (cl-letf (((symbol-function 'emacsvox-we-xslt-filter) #'filter-page))
          (emacsvox-we-extract-by-id "red's\"box" base)
          (emacsvox-we-extract-table-by-match "Sue's \"Melon\"" base))))))

(ert-deftest emacsvox-we-filter-reads-the-passage-and-protects-repeated-searches ()
  "Exercise EWW's keys, including the prefix for explicit XPath speech."
  (require 'emacsvox-eww)
  (require 'emacsvox-test-speech)
  (skip-unless (and (libxml-available-p) emacsvox-xslt (executable-find emacsvox-xslt)))
  (ert-with-temp-directory directory
    (save-window-excursion
      (with-temp-buffer
        (let* ((file (expand-file-name "trees.html" directory))
               (url (browse-url-file-url file))
               (eww-mode-hook nil) (eww-retrieve-command nil)
               (eww-auto-rename-buffer nil) (emacsvox-eww-rename-buffer t)
               (eww-header-line-format "%t ")
               (browse-url-browser-function 'eww-browse-url) (browse-url-handlers nil)
               (browse-url-new-window-flag nil) (emacsvox-we-xsl-p nil)
               (emacsvox-eww-pre-process-hook nil) (emacsvox-eww-post-hook nil)
               (emacsvox-we-filters-rename-buffer t)
               (emacsvox-speak-messages nil) (shr-width 68) (shr-use-fonts nil))
          (with-temp-file file
            (insert "<html><head><title>Fruit in Summer</title></head><body>"
                    "<p role='main' class='red Summer' id='Orchard'>Mango</p>"
                    "<aside role='mainland' class='Summertime'>Apple</aside>"
                    "<table><tr><td>Peach</td></tr></table>"
                    "</body></html>"))
          (switch-to-buffer (current-buffer))
          (eww-mode)
          (dolist (spec '(("i" "Orchard" "Mango") ("c" "Summer" "Mango")
                          ("r" "main" "Mango") ("t" "1" "Peach")
                          ("m" "Peach" "Peach") ("j" "//aside" "Mango")
                          ("c" "red" "Mango") ("C" "Summer" "Mango")
                          ("d" "Summer" "Apple") ("D" "Summer" "Apple")
                          ("f" "//p" "Mango" (4))
                          ("f" "//p" "Fruit")))
            (let* ((term (nth 1 spec))
                   (value (propertize term 'secret t))
                   (command (key-binding (kbd (concat "e " (car spec))))))
              (setq-local eww-data (list :title "Home" :url url))
              (let ((inhibit-read-only t))
                (erase-buffer)
                (insert (propertize "Link" 'shr-url url))
                (goto-char (point-min)))
              (cl-letf (((symbol-function 'completing-read)
                         (lambda (&rest _) (prog1 value (setq value ""))))
                        ((symbol-function 'read-from-minibuffer) (lambda (&rest _) value)))
                (let* ((out (emacsvox-test--command-output command (nth 3 spec)))
                       (wire (car out)))
                  (should (string-search (nth 2 spec) wire))
                  (when (member (car spec) '("c" "C" "r"))
                    (should-not (string-search "Apple" wire)))
                  (when (member (car spec) '("d" "D"))
                    (should-not (string-search "Mango" wire)))
                  (if (equal (nth 2 spec) "Fruit")
                      (should-not (string-search "Mango" wire))
                    (should (= 1 (1- (length (split-string wire (regexp-quote "scroll.ogg"))))))
                    (when (member term '("Peach" "Summer" "Orchard"))
                      (emacsvox-test--check-live-only out term)
                      (eww-open-file file)
                      (eww-back-url)
                      (emacsvox-test--check-live-only
                       (emacsvox-test--command-output #'emacsvox-speak-current-window) term)
                      (eww-reload t)
                      (emacsvox-test--check-live-only
                       (emacsvox-test--command-output #'emacsvox-speak-current-window) term))))
                (should-not emacsvox-eww-post-hook)))))))))

(ert-deftest emacsvox-we-link-cues-follow-a-successful-handler ()
  "A cancelled executor and a failed browser must not signal a completed action."
  (require 'emacsvox-eww)
  (with-temp-buffer
    (let ((eww-mode-hook nil) (emacsvox-speak-messages nil))
      (eww-mode)
      (let ((inhibit-read-only t))
        (insert (propertize "Link" 'shr-url "https://example.invalid/a")))
      (goto-char (point-min))
      (setq-local emacsvox-we-url-rewrite-rule '("/a$" "/b"))
      (pcase-dolist (`(,key ,ending ,cue) '(("e e" "a" button) ("e ]" "b" select-object)))
        (dolist (outcome '(success error quit))
          (let* (events
                 (target (concat "https://example.invalid/" ending))
                 (handler (lambda (url &rest _)
                            (push url events)
                            (pcase outcome
                              ('error (error "Handler failed"))
                              ('quit (signal 'quit nil))
                              (_ 'opened)))))
            (setq-local emacsvox-we-url-executor handler)
            (cl-letf (((symbol-function 'browse-url) handler)
                      ((symbol-function 'emacsvox-icon)
                       (lambda (icon &rest _) (push icon events))))
              (should (eq (condition-case err
                              (call-interactively (key-binding (kbd key)))
                            ((error quit) (car err)))
                          (if (eq outcome 'success) 'opened outcome)))
              (should (equal (nreverse events)
                             (if (eq outcome 'success) (list target cue) (list target)))))))))))

(ert-deftest emacsvox-we-attribute-choices-keep-no-page-copies ()
  "Prepare unique class, ID and role choices without leaving copies on failure."
  (require 'emacsvox-eww)
  (with-temp-buffer
    (let ((emacsvox-eww-post-hook nil)
          (html (concat "<html><body><p class='red tree' id='A' role='main'>Sample</p>"
                        "<p class='red' id='B' role='note'>More</p></body></html>"))
          (builders '(emacsvox-we-build-class-cache emacsvox-we-build-id-cache
                      emacsvox-we-build-role-cache)))
      (insert html)
      (let ((emacsvox-xslt nil) (before (buffer-list)))
        (dolist (builder builders)
          (should-error (funcall builder) :type 'user-error)
          (should-not emacsvox-eww-post-hook)
          (should (equal html (buffer-string)))
          (dolist (buffer (seq-difference (buffer-list) before))
            (with-current-buffer buffer (should-not (equal html (buffer-string)))))))
      (when (and emacsvox-xslt (executable-find emacsvox-xslt))
        (mapc #'funcall builders)
        (should (equal html (buffer-string)))
        (with-temp-buffer
          (emacsvox-eww-run-post-process-hook)
          (should (equal (sort emacsvox-we-buffer-class-cache #'string<) '("red" "tree")))
          (should (equal (sort emacsvox-we-buffer-id-cache #'string<) '("A" "B")))
          (should (equal (sort emacsvox-we-buffer-role-cache #'string<) '("main" "note"))))
        (should-not emacsvox-we-buffer-role-cache)))))

(ert-deftest emacsvox-we-filter-prompts-use-the-current-page ()
  "Offer the displayed page's attributes unless the filter supplied its own."
  (require 'emacsvox-eww)
  (save-window-excursion
    (with-temp-buffer
      (let ((eww-mode-hook nil))
        (switch-to-buffer (current-buffer))
        (eww-mode)
        (setq-local eww-data '(:dom (html nil (body nil (p ((class . "red box")
                                                         (id . "Summer") (role . "main")))))))
        (cl-labels ((choices (key)
                      (catch 'prompt
                        (cl-letf (((symbol-function 'completing-read)
                                   (lambda (_ table &rest _) (throw 'prompt table))))
                          (call-interactively (key-binding (kbd (concat "e " key))))))))
          (dolist (key '("c" "d" "C" "D"))
            (should (equal (sort (copy-sequence (choices key)) #'string<) '("box" "red"))))
          (dolist (key '("i" "I")) (should (equal (choices key) '("Summer"))))
          (should (equal (choices "r") '("main")))
          (setq-local emacsvox-we-buffer-role-cache '("note"))
          (should (equal (choices "r") '("note")))
          (setq eww-data '(:dom (html nil (p ((role . "banner"))))))
          (emacsvox-eww--clear-filter-choices)
          (should (equal (choices "r") '("banner"))))))))

(ert-deftest emacsvox-we-empty-filter-list-or-table-index-leaves-the-page-alone ()
  "Finishing an empty list or omitting an index needs no URL or conversion."
  (require 'emacsvox-eww)
  (save-window-excursion
    (with-temp-buffer
      (let ((eww-mode-hook nil) (emacsvox-speak-messages nil)
            (page (current-buffer)) reads visits)
        (switch-to-buffer page)
        (eww-mode)
        (let ((inhibit-read-only t)) (insert "Original"))
        (cl-letf (((symbol-function 'read-from-minibuffer) (lambda (&rest _) ""))
                  ((symbol-function 'completing-read) (lambda (&rest _) ""))
                  ((symbol-function 'ems--read-url)
                   (lambda (&rest _) (setq reads t) "https://example.invalid/"))
                  ((symbol-function 'emacsvox-eww--browse-with-transform)
                   (lambda (&rest _) (setq visits t))))
          (dolist (key '("C" "D" "I" "M" "X" "T" "x" "t"))
            (call-interactively (key-binding (kbd (concat "e " key))))
            (should-not reads)
            (should-not visits)
            (should (eq (window-buffer) page))
            (should (equal "Original" (buffer-string)))))))))

(ert-deftest emacsvox-we-stylesheet-selection-and-toggle-report-actual-state ()
  "Only enable XSL when the tool and the chosen file are available."
  (require 'emacsvox-eww)
  (ert-with-temp-directory directory
    (let* ((emacsvox-speak-messages nil)
           (emacsvox-we-xsl-p nil)
           (emacsvox-we-xsl-transform nil)
           (emacsvox-xslt nil)
           (style (expand-file-name "Fruit.xsl" directory))
           (choice style)
           (select #'emacsvox-we-xslt-select)
           (toggle #'emacsvox-we-xsl-toggle)
           icons)
      (with-temp-file style (insert "Sample"))
      (cl-letf (((symbol-function 'emacsvox-xslt-read) (lambda () choice))
                ((symbol-function 'emacsvox-icon) (lambda (icon &rest _) (push icon icons))))
        (should-error (call-interactively toggle) :type 'user-error)
        (should-not icons)
        (should (string-match-p "Fruit.*off" (call-interactively select)))
        (setq choice directory)
        (should-error (call-interactively select) :type 'user-error)
        (should (equal emacsvox-we-xsl-transform style))
        (should-error (call-interactively toggle) :type 'user-error)
        (should-not emacsvox-we-xsl-p)
        (should (equal icons '(select-object)))
        (setq emacsvox-xslt (expand-file-name invocation-name invocation-directory))
        (call-interactively toggle)
        (should emacsvox-we-xsl-p)
        (setq choice style)
        (should (string-match-p "apply Fruit" (call-interactively select)))
        (setq emacsvox-xslt nil)
        (call-interactively toggle)
        (should-not emacsvox-we-xsl-p)
        (should (equal (nreverse icons) '(select-object on select-object off)))))))

(ert-deftest emacsvox-we-redirected-and-replaced-filter-requests ()
  "Only the current response may transform a page, even at the same address."
  (require 'emacsvox-eww)
  (skip-unless (libxml-available-p))
  (save-window-excursion
    (with-temp-buffer
      (let ((eww-mode-hook nil) (eww-retrieve-command nil)
            (eww-auto-rename-buffer nil) (emacsvox-eww-rename-buffer nil)
            (browse-url-browser-function 'eww-browse-url) (browse-url-handlers nil)
            (browse-url-new-window-flag nil) (emacsvox-we-xsl-p t)
            (emacsvox-we-xsl-transform "default.xsl")
            (emacsvox-eww-pre-process-hook nil) (emacsvox-eww-post-hook nil)
            (tts-quiet t) (url "https://example.invalid") pending actions)
        (switch-to-buffer (current-buffer))
        (eww-mode)
        (cl-labels ((show (label)
                      (push label actions)
                      (delete-region (point) (point-max))
                      (insert "<html><body>" label "</body></html>"))
                    (respond (status)
                      (pcase-let ((`(,callback ,args) (pop pending)))
                        (let ((response (generate-new-buffer " *sample response*")))
                          (with-current-buffer response
                            (insert "Content-Type: text/html; charset=utf-8\n\n"
                                    "<html><body>Original</body></html>")
                            (goto-char (point-min))
                            (apply callback status args))
                          (should-not (buffer-live-p response))))))
          (cl-letf (((symbol-function 'url-retrieve)
                     (lambda (_url callback args &rest _) (push (list callback args) pending)))
                    ((symbol-function 'emacsvox-xslt-region)
                     (lambda (&rest _) (show "Default"))))
            (emacsvox-eww--browse-with-transform url (lambda () (show "Old")))
            (emacsvox-eww--browse-with-transform url (lambda () (show "New")))
            (respond '(:redirect "https://example.invalid/next"))
            (respond nil)
            (should (string-search "New" (buffer-string)))
            (should (equal actions '("New")))
            (emacsvox-xslt-without-xsl (browse-url url))
            (should emacsvox-we-xsl-p)
            (should-not emacsvox-eww-post-hook)
            (respond '(:redirect "https://example.invalid/other"))
            (should (string-search "Original" (buffer-string)))
            (browse-url url)
            (respond nil)
            (should (string-search "Default" (buffer-string)))
            (should (equal actions '("Default" "New")))
            (setq actions nil)
            (cl-letf (((symbol-function 'browse-url)
                       (lambda (target)
                         (eww "https://other.invalid/page")
                         (respond nil)
                         (eww target)
                         (respond nil))))
              (emacsvox-eww--browse-with-transform url (lambda () (show "Requested"))))
            (should (equal actions '("Requested" "Default")))))))))

(ert-deftest emacsvox-we-bypass-restores-the-setting-on-all-exits ()
  "An external browser, an error or a quit cannot affect the next page."
  (let ((emacsvox-we-xsl-p t) (emacsvox-eww-post-hook nil))
    (dolist (exit '(external error quit))
      (should (eq exit
                  (condition-case err
                      (emacsvox-xslt-without-xsl
                        (should-not emacsvox-we-xsl-p)
                        (if (eq exit 'external) exit (signal exit nil)))
                    ((error quit) (car err)))))
      (should emacsvox-we-xsl-p)
      (should-not emacsvox-eww-post-hook))))

(ert-deftest emacsvox-we-template-keeps-each-prompt-in-its-own-slot ()
  "Escape separators in a value and respect prepared or raw components."
  (require 'emacsvox-url-template)
  (require 'emacsvox-test-speech)
  (let* ((term (propertize "Pears + #?&=a/日%20" 'secret t 'keymap 'ignored))
         (ut (emacsvox-url-template-constructor
              :template "https://example.invalid/?q=%s%s"
              :generators (list "Term: " (lambda () "&page=1%2B2")))))
    (cl-letf (((symbol-function 'read-from-minibuffer) (lambda (&rest _) term)))
      (let ((url (emacsvox-url-template-url ut)))
        (should (equal url (concat "https://example.invalid/?q="
                                   "Pears%20%2B%20%23%3F%26%3Da%2F%E6%97%A5%2520&page=1%2B2")))
        (should-not (text-property-not-all 0 (length url) 'keymap nil url))
        (emacsvox-test--check-live-only
         (emacsvox-test--command-output
          (lambda () (interactive) (emacsvox-aural-submit url)))
         "Pears"))
      (should (equal (emacsvox-url-template-url
                      (emacsvox-url-template-get "sourceforge Download"))
                     (concat "http://prdownloads.sourceforge.net/" term))))))

(ert-deftest emacsvox-we-template-protects-a-pasted-query ()
  "A prompted value retains speech protection after Return."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-url-template)
  (require 'emacsvox-test-speech)
  (let* ((kill-ring (list (propertize "Pears & apples" 'secret t)))
         (kill-ring-yank-pointer kill-ring)
         (interprogram-paste-function nil)
         (minibuffer-history nil)
         (unread-command-events nil)
         (ut (emacsvox-url-template-constructor
              :template "https://example.invalid/?q=%s" :generators '("Search: ")))
         (out (emacsvox-test--command-output
               (lambda ()
                 (interactive)
                 (minibuffer-with-setup-hook
                     (lambda () (setq unread-command-events '(25 13)))
                   (emacsvox-aural-submit (emacsvox-url-template-url ut)))))))
    (emacsvox-test--check-live-only out "Pears")
    (emacsvox-test--check-live-only out "apples")))

(ert-deftest emacsvox-we-template-shortening-commits-only-valid-results ()
  "Leave the original draft and clipboard intact when shortening fails."
  (skip-unless (file-executable-p "/bin/sh"))
  (require 'emacsvox-url-template)
  (require 'emacsvox-test-speech)
  (ert-with-temp-directory dir
    (let ((emacsvox-curl (expand-file-name "Reader's curl" dir))
          (entry (emacsvox-url-template-get "TinyURL"))
          (original "https://example.invalid/O'Neil?fruit=Pears&season=Autumn#part")
          (short "https://tinyurl.com/Plum")
          (interprogram-cut-function nil) (interprogram-paste-function nil))
      (dolist (mode '(empty malformed partial locked valid readonly declined))
        (with-temp-file emacsvox-curl
          (insert "#!/bin/sh\nfor last in \"$@\"; do :; done\n"
                  "case $last in\n *O%27Neil%3Ffruit%3DPears%26season%3DAutumn%23part) ;;\n"
                  " *) exit 55;;\nesac\n"
                  (pcase mode
                    ('empty "exit 0")
                    ('malformed "printf 'Request failed'")
                    (_ (format "echo %s\nexit %d" short (if (eq mode 'partial) 22 0))))))
        (set-file-modes emacsvox-curl #o700)
        (with-temp-buffer
          (insert "Before " (propertize original 'secret t) " After")
          (goto-char 20)
          (when (eq mode 'locked) (put-text-property 10 20 'read-only t))
          (buffer-enable-undo)
          (let* ((draft (buffer-string))
                 (kill-ring (list "Original"))
                 (kill-ring-yank-pointer kill-ring)
                 (kill-transform-function (when (eq mode 'declined) #'ignore))
                 (buffer-read-only (memq mode '(readonly declined)))
                 (open (lambda () (interactive) (emacsvox-url-template-open entry))))
            (cond
             ((memq mode '(empty malformed partial locked))
              (should-error (funcall open) :type (if (eq mode 'locked) 'text-read-only 'user-error))
              (should-not buffer-undo-list)
              (should (= 20 (point))))
             (t
              (let ((out (emacsvox-test--command-output open)))
                (pcase mode
                  ('valid
                   (should (equal (buffer-string) (concat "Before " short " After")))
                   (emacsvox-test--check-live-only out "Plum")
                   (undo-boundary)
                   (undo))
                  ('readonly (should (string-search "Saved shortened" (car out))))
                  ('declined (should (string-search "Nothing copied" (car out))))))))
            (should (equal-including-properties draft (buffer-string)))
            (if (memq mode '(valid readonly))
                (progn
                  (should (equal kill-ring (list short "Original")))
                  (should (emacsvox-aural--marked-string-p (car kill-ring))))
              (should (equal kill-ring '("Original"))))))))))

(ert-deftest emacsvox-we-template-does-not-copy-failed-or-empty-addresses ()
  "A failed or addressless fetch leaves the previous copy available."
  (require 'emacsvox-url-template)
  (let* ((kill-ring (list "Original")) (kill-ring-yank-pointer kill-ring)
         (interprogram-cut-function nil) (interprogram-paste-function nil))
    (should-error
     (emacsvox-url-template-open
      (emacsvox-url-template-constructor :template "https://example.invalid/"
                                         :fetcher (lambda (_) (error "Failed")))))
    (emacsvox-url-template-open
     (emacsvox-url-template-constructor :template "" :fetcher #'ignore))
    (should (equal kill-ring '("Original")))))

(ert-deftest emacsvox-we-template-follows-its-own-response-and-history ()
  "Keep template actions on the right page across navigation and redirects."
  (skip-unless (libxml-available-p))
  (require 'emacsvox-url-template)
  (save-window-excursion
    (let ((eww-mode-hook nil) (eww-retrieve-command nil)
          (eww-auto-rename-buffer nil) (emacsvox-eww-rename-buffer nil)
          (browse-url-browser-function 'eww-browse-url) (browse-url-handlers nil)
          (browse-url-new-window-flag nil) (emacsvox-we-xsl-p nil)
          (emacsvox-eww-pre-process-hook nil) (emacsvox-eww-post-hook nil)
          (interprogram-cut-function nil) (interprogram-paste-function nil)
          (kill-ring nil) (kill-ring-yank-pointer nil)
          (emacsvox-url-template-table (make-hash-table :test 'equal))
          (tts-quiet t) actions pending)
      (cl-labels ((open (name)
                    (cl-letf (((symbol-function 'completing-read)
                               (lambda (&rest _) name)))
                      (emacsvox-url-template-fetch)))
                  (respond (title &optional status)
                    (pcase-let ((`(,callback ,args) (pop pending)))
                      (with-current-buffer (generate-new-buffer " *test response*")
                        (insert "Content-Type: text/html; charset=utf-8\n\n"
                                "<html><head><title>" title "</title></head>"
                                "<body>" title "</body></html>")
                        (goto-char (point-min))
                        (apply callback status args)))))
        (dolist (template '("One" "Two"))
          (let ((label template))
            (emacsvox-url-template-define
             label (concat "https://example.invalid/" label) nil
             (lambda () (push (list label emacsvox-eww-url-template
                                    (eww-current-url)) actions)))))
        (cl-letf (((symbol-function 'url-retrieve)
                   (lambda (_url callback args &rest _)
                     (push (list callback args) pending))))
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (eww-mode)
            (open "One")
            (should-not emacsvox-eww-post-hook)
            (with-temp-buffer
              (switch-to-buffer (current-buffer))
              (eww-mode)
              (open "Two")
              (respond "Second")
              (should (equal actions '(("Two" "Two" "https://example.invalid/Two"))))
              (eww "https://example.invalid/plain")
              (respond "Plain")
              (should-not emacsvox-eww-url-template)
              (eww-back-url)
              (should (equal "Two" emacsvox-eww-url-template))
              (eww-reload t)
              (should (= 1 (length pending))))
            (switch-to-buffer (current-buffer))
            (respond "First" '(:redirect "https://example.invalid/final"))
            (should (equal (pop actions) '("One" "One" "https://example.invalid/final")))
            (setq actions nil)
            (open "One")
            (open "One")
            (respond "New")
            (respond "Old")
            (should (equal (emacsvox-eww-current-title) "New"))
            (should (= 1 (length actions)))
            (setq actions nil)
            (open "Two")
            (respond "Failure" '(:error (error http 404)))
            (should-not actions)
            (should-not emacsvox-eww-url-template)
            (should-not emacsvox-eww-post-hook)))))))

(ert-deftest emacsvox-we-template-aborted-reload-preserves-the-page ()
  "A cancellation, failure or external browser cannot close the current page."
  (require 'emacsvox-url-template)
  (save-window-excursion
    (let ((interprogram-cut-function nil) (interprogram-paste-function nil)
          (kill-ring nil) (kill-ring-yank-pointer nil)
          (emacsvox-url-template-table (make-hash-table :test 'equal))
          (emacsvox-eww-post-hook nil) (eww-mode-hook nil) (tts-quiet t))
      (dolist (exit '(quit error outside))
        (emacsvox-url-template-define
         "Fruit" "https://example.invalid/%s" '("Term: ") #'ignore nil
         (lambda (_) (if (eq exit 'error) (error "Unavailable") 'outside)))
        (with-temp-buffer
          (let ((page (current-buffer)))
            (switch-to-buffer page)
            (eww-mode)
            (setq eww-data (list :url "https://example.invalid/old" :emacsvox-url-template "Fruit")
                  emacsvox-eww-url-template "Fruit")
            (let ((inhibit-read-only t)) (insert "Old page"))
            (cl-letf (((symbol-function 'read-from-minibuffer)
                       (lambda (&rest _) (if (eq exit 'quit) (signal 'quit nil) "Plum"))))
              (should (eq exit (condition-case err (eww-reload)
                                 ((quit error) (car err))))))
            (should (buffer-live-p page))
            (should (eq (window-buffer) page))
            (should (equal (buffer-string) "Old page"))
            (should-not emacsvox-eww-post-hook)))))))

(ert-deftest emacsvox-we-count-speaks-only-the-interactive-result ()
  "Speak zero, one or more results once and preserve the numeric return."
  (require 'emacsvox-test-speech)
  (let ((emacsvox-speak-messages t) (url "https://example.invalid/"))
    (pcase-dolist (`(,command ,value ,unit)
                   '((emacsvox-we-count-tables 2 "tables")
                     (emacsvox-we-count-tables 1 "table")
                     (emacsvox-we-count-nested-tables 1 "nested table")
                     (emacsvox-we-count-nested-tables 0 "nested tables")
                     (emacsvox-we-count-matches 0 "matches")
                     (emacsvox-we-count-matches 1 "match")))
      (cl-letf (((symbol-function 'ems--read-url) (lambda (&rest _) url))
                ((symbol-function 'read-from-minibuffer) (lambda (&rest _) "//h1"))
                ((symbol-function 'emacsvox-xslt-url)
                 (lambda (&rest _)
                   (let ((response (generate-new-buffer " *test count*")))
                     (with-current-buffer response (insert (format "%d\n" value)))
                     response))))
        (let ((out (emacsvox-test--command-output command)))
          (should (= 1 (length (cadr out))))
          (should (string-search (format "%d %s }" value unit) (car out))))
        (let (count)
          (should-not
           (cadr (emacsvox-test--command-output
                  (lambda ()
                    (interactive)
                    (setq count (if (eq command 'emacsvox-we-count-matches)
                                    (funcall command url "//h1")
                                  (funcall command url)))))))
          (should (eql value count)))))))

(ert-deftest emacsvox-we-template-save-preserves-the-editor ()
  "Protect drafts and newer files, keep Undo and reload a successful export."
  (require 'emacsvox-url-template)
  (require 'emacsvox-test-speech)
  (ert-with-temp-directory directory
    (let* ((file (expand-file-name "templates.el" directory))
           (emacsvox-url-template-table (make-hash-table :test #'equal))
           (emacsvox-speak-messages t) (emacsvox-last-message nil)
           (make-backup-files nil)
           (save (lambda () (interactive) (emacsvox-url-template-save file)))
           (editor (progn (with-temp-file file (insert ";; Old\n"))
                          (find-file-noselect file))))
      (unwind-protect
          (progn
            (emacsvox-url-template-define "Café" "https://example.invalid/%s"
                                          '("Search: ") #'ignore "Test" #'identity)
            (with-current-buffer editor (insert ";; Draft\n"))
            (let ((wire (car (emacsvox-test--command-output save))))
              (when (display-graphic-p)
                (should (string-search "has unsaved edits" wire))))
            (with-temp-buffer
              (insert-file-contents file)
              (should (equal ";; Old\n" (buffer-string))))
            (with-current-buffer editor
              (should (equal ";; Draft\n;; Old\n" (buffer-string)))
              (should (buffer-modified-p))
              (revert-buffer t t))
            (with-temp-file file (insert ";; New\n"))
            (let ((wire (car (emacsvox-test--command-output save))))
              (when (display-graphic-p)
                (should (string-search "changed on disk" wire))))
            (with-current-buffer editor
              (should (equal ";; Old\n" (buffer-string)))
              (revert-buffer t t)
              (should (equal ";; New\n" (buffer-string)))
              (undo-boundary)
              (narrow-to-region 2 4))
            (should (emacsvox-url-template-save file))
            (let ((emacsvox-url-template-table (make-hash-table :test #'equal)))
              (emacsvox-url-template-load file)
              (let ((entry (emacsvox-url-template-get "café")))
                (should (equal "https://example.invalid/%s" (emacsvox-url-template-template entry)))
                (should (equal '("Search: ") (emacsvox-url-template-generators entry)))
                (should (eq #'ignore (emacsvox-url-template-post-action entry)))
                (should (eq #'identity (emacsvox-url-template-fetcher entry)))))
            (with-current-buffer editor
              (should-not (buffer-modified-p))
              (widen)
              (undo-boundary)
              (undo)
              (should (equal ";; New\n" (buffer-string)))))
        (when (buffer-live-p editor)
          (with-current-buffer editor (set-buffer-modified-p nil) (kill-buffer)))))))

(ert-deftest emacsvox-we-template-cleanup-only-touches-the-result ()
  "Loading templates must not filter a draft or fail in a read-only buffer."
  (require 'emacsvox-url-template)
  (require 'emacsvox-test-speech)
  (let ((draft "Fruit\nPrice Quote Arrow Quote old\nMarket\n")
        (emacsvox-url-template-table (make-hash-table :test #'equal)))
    (with-temp-buffer
      (insert draft)
      (dolist (buffer-read-only '(nil t))
        (load (symbol-file 'emacsvox-url-template-get 'defun) nil t t)
        (should (equal draft (buffer-string)))))
    (with-temp-buffer
      (insert draft)
      (let ((buffer-read-only t))
        (emacsvox-test--command-output
         (lambda () (interactive)
           (funcall (emacsvox-url-template-post-action
                     (emacsvox-url-template-get "CNBC Quotes")))))
        (should (equal (buffer-string) "Fruit\nMarket\n"))))))

(ert-deftest emacsvox-we-template-finance-finds-the-second-level-heading ()
  "Use the ordinary EWW heading reader when the quote page arrives."
  (require 'emacsvox-url-template)
  (require 'emacsvox-test-speech)
  (with-temp-buffer
    (let ((eww-mode-hook nil) (inhibit-read-only t) (shr-use-fonts nil)
          (emacsvox-eww-autospeak t) (emacsvox-eww-el-nav-history nil))
      (eww-mode)
      (shr-insert-document '(div nil (h1 nil "Fruit") (h2 nil "Market news")))
      (goto-char (point-min))
      (let ((out (emacsvox-test--command-output
                  (lambda () (interactive)
                    (funcall (emacsvox-url-template-post-action
                              (emacsvox-url-template-get "Yahoo Finance")))))))
        (should (looking-at "Market news"))
        (should (string-search "Market news" (car out)))))))

(ert-deftest emacsvox-we-template-atom-reader-belongs-to-the-preview ()
  "A failed request or a custom HTML handler must not arm the next EWW page."
  (skip-unless (and (file-executable-p "/bin/sh") (libxml-available-p)))
  (require 'emacsvox-url-template)
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (ert-with-temp-directory dir
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (let* ((eww-mode-hook nil) (eww-retrieve-command nil)
               (emacsvox-eww-rename-buffer nil) (eww-auto-rename-buffer nil)
               (emacsvox-eww-post-hook nil) (emacsvox-eww-pre-process-hook nil)
               (emacsvox-speak-messages nil) (tts-quiet t)
               (interprogram-cut-function nil) (interprogram-paste-function nil)
               (kill-ring nil) (kill-ring-yank-pointer nil)
               (browse-url-temp-dir dir) (browse-url-new-window-flag nil)
               (browse-url-handlers nil) (browse-url-default-handlers nil)
               (page (current-buffer)) (emacsvox-curl (expand-file-name "Reader's curl" dir))
               (url (concat "https://example.invalid/One's+feed?q="
                            (propertize "%50ears" 'secret t)))
               (g-html-handler #'browse-url-of-buffer) custom)
          (eww-mode)
          (setq-local browse-url-browser-function
                      (lambda (address &rest _)
                        (with-current-buffer page (eww-browse-url address))))
          (cl-letf (((default-value 'browse-url-browser-function) #'ignore)
                    ((symbol-function 'g-xsl-transform-region)
                     (lambda (_from _to style)
                       (should (equal style emacsvox-atom-xsl))
                       (should (equal (buffer-string) url))
                       (erase-buffer)
                       (insert "<html><title>Pears</title><body>New Pears</body></html>"))))
            (with-temp-file emacsvox-curl (insert "#!/bin/sh\necho partial\nexit 9\n"))
            (set-file-modes emacsvox-curl #o700)
            (should-error (emacsvox-url-template-google-atom-news-display url) :type 'user-error)
            (should-not emacsvox-eww-post-hook)
            (with-temp-file emacsvox-curl
              (insert "#!/bin/sh\nfor last in \"$@\"; do :; done\nprintf %s \"$last\"\n"))
            (let ((g-html-handler (lambda (buf) (setq custom (with-current-buffer buf (buffer-string))))))
              (emacsvox-url-template-google-atom-news-display url))
            (should (string-search "New Pears" custom))
            (should-not emacsvox-eww-post-hook)
            (let ((out (emacsvox-test--command-output
                        (lambda ()
                          (interactive)
                          (emacsvox-url-template-open
                           (emacsvox-url-template-constructor
                            :name "Reader" :template "%s" :generators (list (lambda () url))
                            :fetcher #'emacsvox-url-template-google-atom-news-display))))))
              (emacsvox-test--check-live-only out "Pears")
              (should (equal "Reader" emacsvox-eww-url-template))
              (should (emacsvox-aural--marked-string-p (emacsvox-eww-current-title)))
              (should-not (directory-files dir nil "\\.html\\'"))
              (should-not emacsvox-eww-post-hook))))))))

(provide 'emacsvox-we-tests)
;;; emacsvox-we-tests.el ends here

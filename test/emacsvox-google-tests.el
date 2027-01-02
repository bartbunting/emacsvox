;;; emacsvox-google-tests.el --- Google advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'ert-x)
(require 'cl-lib)
(require 'gmaps)
(load (expand-file-name "../lisp/integrations/emacsvox-google.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-google-advice-is-current-and-direct ()
  "Current bundled GMaps targets use native advice directly."
  (dolist (entry emacsvox-google--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp target))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-google-place-details-calls-original-once ()
  "Place-details advice preserves the result and invokes GMaps once."
  (with-temp-buffer
    (let ((ems--interactive-fn-name 'gmaps-place-details)
          (calls 0))
      (cl-letf (((symbol-function 'emacsvox-speak-region) #'ignore))
        (should
         (eq 'details
             (emacsvox--advice-gmaps-place-details-around
              (lambda ()
                (cl-incf calls)
                'details))))
        (should (= calls 1))))))

(ert-deftest emacsvox-google-open-link-uses-google-result-filter ()
  "Opening a result extracts the link with the shared Google filter."
  (let (arguments)
    (cl-letf (((symbol-function 'shr-url-at-point)
               (lambda (&optional _) "https://example.com/result"))
              ((symbol-function 'add-hook) #'ignore)
              ((symbol-function 'emacsvox-we-extract-by-id-list)
               (lambda (&rest args) (setq arguments args))))
      (emacsvox-google-open-link))
    (should
     (equal arguments
            (list ems--google-filter "https://example.com/result")))))

(ert-deftest emacsvox-gmaps-mode-uses-current-face-symbol ()
  "GMaps applies the current quoted face symbol to its heading."
  (with-temp-buffer
    (let ((gmaps-my-address nil))
      (gmaps-mode))
    (should
     (eq
      (get-text-property (point-min) 'face)
      'font-lock-doc-face))))

(defun emacsvox-test--gmaps-search (response tracked command)
  "Run COMMAND with a local RESPONSE and optional TRACKED speech.
Return the protocol writes and semantic plans for the result."
  (let* ((speaker (make-pipe-process :name "maps-test" :noquery t))
         (tts-speaker-process speaker)
         (tts-notify-process nil)
         (tts-program "log-null")
         (tts-quiet nil)
         (tts-stop-immediately t)
         (tts-stopped-hook nil)
         (tts-handle-unicode nil)
         (tts-get-voice-command (lambda (_voice) ""))
         (emacsvox-play-program nil)
         (emacsvox-use-icons t)
         (emacsvox-speak-messages nil)
         (emacsvox--tracked-reading-session nil)
         (emacsvox-aural--pending-deliveries (make-hash-table :test #'equal))
         (emacsvox-aural-presentation-history nil)
         (gmaps-api-key nil)
         writes plans
         (emacsvox-aural-plan-presented-hook
          (list (lambda (plan) (push plan plans)))))
    (unwind-protect
        (cl-letf (((symbol-function 'g-json-from-url) (lambda (_) response))
                  ((symbol-function 'tts-voice-reset-code) (lambda () ""))
                  ((symbol-function 'process-send-string)
                   (lambda (target text)
                     (when (eq speaker target) (push text writes)))))
          (process-put speaker tts--tracked-playback-completion-property tracked)
          (funcall command)
          (emacsvox-aural-flush-pending-deliveries speaker)
          (list (apply #'concat (nreverse writes)) (nreverse plans)))
      (when emacsvox--tracked-reading-session
        (emacsvox--tracked-reading-cancel t))
      (delete-process speaker))))

(ert-deftest emacsvox-google-places-reads-only-the-new-results ()
  "Interrupt older results before the completion cue on either server."
  (dolist (tracked '(t nil))
    (with-temp-buffer
      (let ((gmaps-my-address nil)) (gmaps-mode))
      (let ((inhibit-read-only t)) (insert "Earlier result.\n"))
      (let* ((result
              (emacsvox-test--gmaps-search
               '((status . "OK")
                 (results . [((name . "Hill Park") (types . "park")
                              (vicinity . "Hill Road"))]))
               tracked (lambda ()
                         (funcall-interactively #'gmaps-places-search "Park"))))
             (wire (car result))
             (stop (string-match "^s$" wire))
             (done (string-match "task-done" wire))
             (select (string-match "select-object" wire))
             (words (string-match "Hill Park" wire)))
        (should (looking-at "Places"))
        (should (and stop done select words (< stop done select words)))
        (should-not (string-match-p "^s$" wire done))
        (should-not (string-match-p "Earlier result" wire))
        (should (eq (and (string-match-p "tracked_dispatch" wire) t) tracked))
        (should (eq 'gmaps (plist-get (emacsvox-aural-concrete-plan-context
                                       (car (last (cadr result)))) :module)))))))

(ert-deftest emacsvox-google-empty-places-read-the-result-that-was-inserted ()
  "An empty search starts at its own line, including after clearing a filter."
  (dolist (tracked '(nil t))
    (with-temp-buffer
      (let ((gmaps-my-address nil)) (gmaps-mode))
      (setq gmaps-current-location
            (make-gmaps--location :address "Town" :lat-lng '((lat . 1) (lng . 2)))
            gmaps-current-radius 800)
      (dolist (op '(text nearby clear unfiltered))
        (setq gmaps-current-filter
              (and (memq op '(nearby clear))
                   (make-gmaps-places-filter :type "library")))
        (let* ((start (point-max))
               (wire
                (car
                 (emacsvox-test--gmaps-search
                  '((status . "ZERO_RESULTS")) tracked
                  (lambda ()
                    (if (eq op 'text)
                        (funcall-interactively #'gmaps-places-search "Museum")
                      (let ((current-prefix-arg (and (eq op 'clear) '(4))))
                        (call-interactively #'gmaps-places-nearby))))))))
          (should (= start (point)))
          (should (bolp))
          (should (looking-at "No places"))
          (should (string-match-p "No places" wire))
          (if (eq op 'text)
              (should (string-match-p "Museum" wire))
            (should (string-match-p "800" wire))
            (should-not (string-match-p "Museum" wire)))
          (if (eq op 'nearby)
              (should (string-match-p "library" wire))
            (should-not (string-match-p "library" wire)))
          (should (eq (and (string-match-p "tracked_dispatch" wire) t) tracked)))))))

(ert-deftest emacsvox-google-reads-each-filter-field-separately ()
  "Filter descriptions separate values from labels and omit empty filters."
  (dolist (empty '(nil t))
    (with-temp-buffer
      (let ((gmaps-my-address nil)) (gmaps-mode))
      (setq gmaps-current-location
            (make-gmaps--location :address "Town" :lat-lng '((lat . 1) (lng . 2))))
      (dolist (filter (list (make-gmaps-places-filter
                             :keyword "books" :name "North" :type "library")
                            (make-gmaps-places-filter :type "")
                            (make-gmaps-places-filter)))
        (setq gmaps-current-filter filter)
        (let* ((start (point-max))
               (wire
                (car
                 (emacsvox-test--gmaps-search
                  (if empty '((status . "ZERO_RESULTS"))
                    '((status . "OK")
                      (results . [((name . "Main") (types . "library")
                                   (vicinity . "Hill Road"))])))
                  nil (lambda () (call-interactively #'gmaps-places-nearby)))))
               (text (buffer-substring-no-properties start (point-max))))
          (should (string-match-p (if empty "No places" "Main") wire))
          (if (gmaps-places-filter-name filter)
              (progn
                (should (string-match-p "Keyword: books, Name: North, Type: library" text))
                (should (string-match-p "books" wire))
                (should (string-match-p "North" wire))
                (should-not (string-match-p "booksName\\|NorthType" wire)))
            (should-not (string-match-p "Filter:\\|matching\\|Type:" text))
            (should-not (string-match-p "Filter:\\|matching\\|Type:" wire))))))))

(ert-deftest emacsvox-google-web-requests-use-independent-scratch-buffers ()
  "Nested lookups, errors and quits leave drafts and outer results intact."
  (with-temp-buffer
    (let ((g-scratch-buffer (buffer-name))
          (buffer (current-buffer)) inner outer)
      (insert "Draft")
      (g-using-scratch
        (setq outer (current-buffer))
        (should-not (eq outer buffer))
        (insert "Result")
        (dolist (exit '(success error quit))
          (should
           (eq exit
               (condition-case err
                   (g-using-scratch
                     (setq inner (current-buffer))
                     (insert "Nested")
                     (if (eq exit 'success) exit (signal exit nil)))
                 ((error quit) (car err)))))
          (should-not (buffer-live-p inner))
          (should (equal "Result" (buffer-string)))))
      (should-not (buffer-live-p outer))
      (should (eq buffer (current-buffer)))
      (should (equal "Draft" (buffer-string))))))

(ert-deftest emacsvox-google-web-input-returns-only-the-temporary-edit ()
  "Bind the finish key while editing and release the input buffer on both exits."
  (save-window-excursion
    (with-temp-buffer
      (let ((g-user-edit-buffer (buffer-name))
            (emacsvox-speak-messages nil)
            (original (current-buffer)) (layout (window-list)) input)
        (insert "Draft")
        (dolist (exit '(done quit))
          (cl-letf (((symbol-function 'recursive-edit)
                     (lambda ()
                       (setq input (current-buffer))
                       (should (eq (key-binding (kbd "C-c C-c")) #'exit-recursive-edit))
                       (insert "Annotation")
                       (if (eq exit 'quit) (signal 'quit nil) (set-buffer original)))))
            (should (equal (condition-case nil (g-get-user-input) (quit 'quit))
                           (if (eq exit 'quit) 'quit "Annotation"))))
          (should-not (buffer-live-p input))
          (should (equal layout (window-list)))
          (should (equal "Draft" (buffer-string))))))))

(ert-deftest emacsvox-google-web-failure-does-not-display-a-partial-result ()
  "Check both the request and converter before opening the preview."
  (skip-unless (file-executable-p "/bin/sh"))
  (let* ((emacsvox-xslt nil) shown
         (g-html-handler (lambda (page)
                           (push (with-current-buffer page (buffer-string)) shown))))
    (dolist (command '("printf 'Half'; exit 9" "printf '  '"))
      (should-error (g-display-result command nil) :type 'user-error)
      (should-error (g-get-result command) :type 'user-error))
    (should-error (g-display-result "printf '<ok/>'" "fruit.xsl") :type 'user-error)
    (should-not shown)
    (g-display-result "printf '<ok/>'" nil)
    (should (equal shown '("<ok/>")))))

(ert-deftest emacsvox-google-web-xml-preview-preserves-edits ()
  "Do not replace the XML buffer even when conversion succeeds."
  (skip-unless (file-executable-p "/bin/sh"))
  (ert-with-temp-directory directory
    (with-temp-buffer
      (buffer-enable-undo)
      (insert "<book>Unsaved</book>")
      (let* ((source (current-buffer)) (old buffer-undo-list) shown
             (emacsvox-xslt (expand-file-name "converter" directory))
             (g-html-handler
              (lambda (page)
                (should-not (eq source page))
                (push (with-current-buffer page (buffer-string)) shown))))
        (dolist (status '(1 0))
          (with-temp-file emacsvox-xslt
            (insert "#!/bin/sh\nprintf '<html>Converted</html>'\nexit "
                    (number-to-string status) "\n"))
          (set-file-modes emacsvox-xslt #o700)
          (if (zerop status)
              (g-display-xml-buffer source "fruit.xsl")
            (should-error (g-display-xml-buffer source "fruit.xsl") :type 'user-error)
            (should-error (g-xsl-transform-region 1 (point-max) "fruit.xsl") :type 'user-error)
            (should-not shown))
          (should (equal "<book>Unsaved</book>" (buffer-string)))
          (should (eq old buffer-undo-list)))
        (should (equal shown '("<html>Converted</html>")))))))

(ert-deftest emacsvox-google-web-json-passes-the-complete-address ()
  "Apostrophes, spaces and brackets reach the web client unchanged."
  (skip-unless (file-executable-p "/bin/sh"))
  (ert-with-temp-directory directory
    (let ((emacsvox-curl (expand-file-name "Reader's curl" directory))
          (url "https://example.invalid/Sue's orchard?name=[fruit]&amount=1"))
      (with-temp-file emacsvox-curl
        (insert "#!/bin/sh\nfor last in \"$@\"; do :; done\n"
                "printf '{\"page\":\"%s\"}' \"$last\"\n"))
      (set-file-modes emacsvox-curl #o700)
      (should (equal url (alist-get 'page (g-json-from-url url)))))))

(ert-deftest emacsvox-google-entity-conversion-follows-the-selected-text ()
  "Escape once, undo one layer and leave adjacent entities unchanged."
  (with-temp-buffer
    (let ((plain "<a href='A&B'> &lt; \"")
          (escaped "&lt;a href=&apos;A&amp;B&apos;&gt; &amp;lt; &quot;"))
      (insert "&gt;" plain "&lt;")
      (g-html-escape-region 5 (+ 5 (length plain)))
      (should (equal (buffer-string) (concat "&gt;" escaped "&lt;")))
      (g-html-unescape-region (+ 5 (length escaped)) 5)
      (should (equal (buffer-string) (concat "&gt;" plain "&lt;"))))))

(ert-deftest emacsvox-google-search-uses-utf8-for-completion-and-submission ()
  "Suggestions and search receive the same UTF-8 form value."
  (with-temp-buffer
    (let ((query "日本語 café + & #🌲")
          (value "%E6%97%A5%E6%9C%AC%E8%AA%9E+caf%C3%A9+%2B+%26+%23%F0%9F%8C%B2")
          (gweb-history nil)
          (gweb-g-suggest-url "https://example.invalid/?ds=%s&q=%s")
          address)
      (cl-letf (((symbol-function 'g-json-from-url)
                 (lambda (url) (setq address url) ["" ["<b>日本語</b>"]]))
                ((symbol-function 'completing-read) (lambda (&rest _) query))
                ((symbol-function 'tts-stop) #'ignore))
        (should (equal '("日本語") (gweb-suggest query "yt")))
        (should (equal address (concat "https://example.invalid/?ds=yt&q=" value)))
        (should (equal value (gweb-google-autocomplete)))
        (should (equal value emacsvox-google-query))))))

(ert-deftest emacsvox-google-encoded-search-keeps-marks-on-whole-escapes ()
  "Protected terms stay live only. Silent terms include their escapes."
  (require 'emacsvox-test-speech)
  (with-temp-buffer
    (setq-local voice-lock-mode t)
    (let* ((query (concat (propertize "Pearsé" 'secret t 'keymap 'ignored)
                          " " (propertize "Mute日" 'personality 'inaudible)
                          " Apple"))
           (value (g-url-encode query))
           (out (emacsvox-test--command-output
                 (lambda () (interactive) (emacsvox-aural-submit value)))))
      (should (equal value "Pears%C3%A9+Mute%E6%97%A5+Apple"))
      (should-not (get-text-property 0 'keymap value))
      (emacsvox-test--check-live-only out "Pears")
      (emacsvox-test--check-live-only out "%C3%A9")
      (should-not (string-search "Mute" (car out)))
      (should-not (string-search "%E6" (car out)))
      (should (string-search "Apple" (car out)))
      (should (string-search "Apple" (prin1-to-string (cdr out)))))))

(ert-deftest emacsvox-google-map-lookups-encode-an-address-once ()
  "Submit the complete address once and handle an empty location list."
  (require 'omaps)
  (dolist (base '("https://example.invalid/" "https://example.invalid"))
    (let ((omaps-geocoder-base base)
          (reply [((lat . "1") (lon . "2")) ((lat . "3") (lon . "4"))])
          (point '((lat . "1") (lng . "2")))
          request)
      (cl-letf (((symbol-function 'g-json-from-url)
                 (lambda (url) (setq request url) reply)))
        (should (equal point (omaps-geocode "日 + &")))
        (should (equal request
                       "https://example.invalid/search?q=%E6%97%A5+%2B+%26&format=json&extratags=1"))
        (should (eq reply (omaps-geocode "日 + &" t)))
        (setq reply [])
        (should-not (omaps-geocode "Missing"))
        (should (eq reply (omaps-geocode "Missing" t)))
        (setq reply '((display_name . "Green Lane")))
        (should (equal "Green Lane" (omaps-reverse-geocode point)))
        (should (equal request "https://example.invalid/reverse?lat=1&lon=2&format=json"))))))

(ert-deftest emacsvox-google-youtube-search-encodes-the-complete-query-once ()
  "Treat a literal plus and spaces separately with and without completion."
  (require 'emacsvox-websearch)
  (let ((gweb-history nil) (query "Spring + 日") requests)
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _) (should (equal "yt" gweb-completion-corpus)) query))
              ((symbol-function 'emacsvox-websearch-google)
               (lambda (value &rest _) (push value requests))))
      (should (equal "Spring+%2B+%E6%97%A5" (gweb-youtube-autocomplete)))
      (call-interactively #'emacsvox-websearch-youtube-search)
      (emacsvox-websearch-youtube-search query)
      (should (equal requests (make-list 2 "site%3Ayoutube.com%20Spring%20%2B%20%E6%97%A5"))))))

(ert-deftest emacsvox-google-location-export-respects-the-editor ()
  "Save and reload locations without replacing edits or claiming a failed save."
  (require 'emacsvox-test-speech)
  (ert-with-temp-directory directory
    (let* ((gmaps-locations-file (expand-file-name "locations.el" directory))
           (gmaps-location-table (make-hash-table :test #'equal))
           (gmaps-locations-loaded-p nil)
           (emacsvox-speak-messages t) (emacsvox-last-message nil)
           (make-backup-files nil)
           (editor (find-file-noselect gmaps-locations-file)))
      (unwind-protect
          (progn
            (puthash "Town" (make-gmaps--location :address "Café Street") gmaps-location-table)
            (with-current-buffer editor (insert ";; Draft\n"))
            (dolist (reason '("has unsaved edits" "changed on disk"))
              (let ((wire (car (emacsvox-test--command-output #'gmaps-locations-save))))
                (should-not (string-search "Saved GMaps Locations" wire))
                (should-not (string-search "save-object" wire))
                (when (display-graphic-p) (should (string-search reason wire))))
              (with-current-buffer editor
                (should (equal ";; Draft\n" (buffer-string)))
                (when (buffer-modified-p)
                  (should-not (file-exists-p gmaps-locations-file))
                  (save-buffer)
                  (with-temp-file gmaps-locations-file (insert ";; Newer\n")))))
            (with-current-buffer editor
              (revert-buffer t t)
              (should (equal ";; Newer\n" (buffer-string))))
            (gmaps-locations-save)
            (should (buffer-live-p editor))
            (should-not (buffer-modified-p editor))
            (let ((gmaps-location-table nil))
              (gmaps-locations-load)
              (should gmaps-locations-loaded-p)
              (should (equal "Café Street"
                             (gmaps--location-address (gethash "Town" gmaps-location-table))))))
        (when (buffer-live-p editor)
          (with-current-buffer editor (set-buffer-modified-p nil) (kill-buffer)))))))

(ert-deftest emacsvox-google-result-links-decode-the-destination-once ()
  "Retain the target query and fragment without the redirect parameters."
  (let* ((prefix (emacsvox-google-result-url-prefix))
         (target "https://example.invalid/日本語/café?a=1&b=C++%2B#tree"))
    (dolist (tail '("" "&sa=web" "&source=web&ved=abc" "#heading"))
      (should (equal target (emacsvox-google-canonicalize-result-url
                             (concat prefix (url-hexify-string target) tail)))))
    (dolist (link (list target prefix (concat prefix "&sa=web")))
      (should (equal link (emacsvox-google-canonicalize-result-url link))))))

(ert-deftest emacsvox-google-result-links-preserve-a-mark-inside-an-escape ()
  "Protect a whole character even when only one digit was marked."
  (let* ((escape "%e6%97%a5")
         (prefix (concat (emacsvox-google-result-url-prefix) "https://example.invalid/")))
    (dotimes (index (length escape))
      (let ((encoded (copy-sequence escape)))
        (add-text-properties index (1+ index)
                             '(secret t personality inaudible keymap ignored) encoded)
        (let* ((link (emacsvox-google-canonicalize-result-url
                      (concat prefix encoded "%23end&source=web")))
               (pos (string-search "日" link)))
          (should (equal link "https://example.invalid/日#end"))
          (should (emacsvox-aural--marked-string-p (substring link pos (1+ pos))))
          (should-not (emacsvox-aural--marked-string-p (substring link (1+ pos))))
          (should (eq 'inaudible (get-text-property pos 'personality link)))
          (should-not (get-text-property pos 'keymap link)))))))

(ert-deftest emacsvox-google-websearch-follows-the-matching-response ()
  "Run a line reader once for its page, including an immediate response."
  (skip-unless (libxml-available-p))
  (require 'emacsvox-eww)
  (require 'emacsvox-websearch)
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (let ((eww-mode-hook nil) (eww-retrieve-command nil)
          (eww-auto-rename-buffer nil) (emacsvox-eww-rename-buffer nil)
          (browse-url-browser-function 'eww-browse-url) (browse-url-handlers nil)
          (browse-url-new-window-flag nil) (emacsvox-we-xsl-p nil)
          (emacsvox-eww-post-hook nil) (emacsvox-eww-pre-process-hook nil)
          (emacsvox-speak-messages nil) (tts-quiet t)
          (query (propertize "Pears" 'secret t))
          pending immediate)
      (cl-labels
          ((respond (word)
             (pcase-let ((`(,callback ,args) (pop pending)))
               (with-current-buffer (generate-new-buffer " *test response*")
                 (insert "Content-Type: text/html; charset=utf-8\n\n"
                         "<html><head><title>About " word "</title></head>"
                         "<body><p>Intro</p><p>" word " definition</p></body></html>")
                 (goto-char (point-min))
                 (apply callback nil args)))))
        (cl-letf (((symbol-function 'url-retrieve)
                   (lambda (_url callback args &rest _)
                     (push (list callback args) pending)
                     (when immediate (respond (substring-no-properties query))))))
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (eww-mode)
            (emacsvox-websearch-gutenberg ?a (propertize "Plums" 'secret t))
            (should-not emacsvox-eww-post-hook)
            (with-temp-buffer
              (switch-to-buffer (current-buffer))
              (eww-mode)
              (setq immediate t)
              (dolist (search '(emacsvox-websearch-foldoc-search emacsvox-websearch-ask-jeeves))
                (let ((out (emacsvox-test--command-output
                            (lambda () (interactive) (funcall search query)))))
                  (emacsvox-test--check-live-only out "Pears")
                  (should (looking-back "Pears" (pos-bol)))
                  (should-not emacsvox-eww-post-hook)))
              (let ((out (emacsvox-test--command-output
                          (lambda () (interactive) (respond "Plums")))))
                (should-not (cadr out))
                (should (looking-back "Pears" (pos-bol)))))
            (should (emacsvox-aural--marked-string-p (emacsvox-eww-current-title)))
            (should-not pending)))))))

(ert-deftest emacsvox-google-websearch-post-passes-reader-arguments ()
  "Pass optional reader arguments as data, including a symbol."
  (require 'emacsvox-eww)
  (require 'emacsvox-websearch)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert "Heading\nTerm\n")
      (goto-char 1)
      (let ((emacsvox-eww-post-hook nil) received)
        (emacsvox-websearch-post "Term" (lambda (&rest args) (setq received args)) 3 'fruit)
        (emacsvox-eww-run-post-process-hook)
        (should (equal received '(3 fruit)))
        (should-not emacsvox-eww-post-hook)))))

(ert-deftest emacsvox-google-site-search-uses-only-the-host ()
  "Keep credentials, paths and fragments out of a site search."
  (require 'emacsvox-websearch)
  (let ((term (propertize "Pears + 日&#" 'secret t))
        requests)
    (dolist (url '("https://example.invalid/path?x=1#part"
                   "https://reader:sample@example.invalid:8443/text"
                   "https://reader:sample@extra@example.invalid/"
                   "file:///tmp/page.html" "file://server/notes" nil))
      (cl-letf (((symbol-function 'eww-current-url) (lambda () url))
                ((symbol-function 'read-from-minibuffer) (lambda (&rest _) term))
                ((symbol-function 'emacsvox-websearch-google)
                 (lambda (query) (push query requests))))
        (call-interactively #'emacsvox-google-on-this-site)))
    (should (= 2 (length requests)))
    (dolist (request requests)
      (should (equal "site:example.invalid Pears + 日&#"
                     (g--decode-url-value (subst-char-in-string ?+ ?\s request))))
      (should-not (string-match-p "[&#]" request))
      (should (emacsvox-aural--marked-string-p request)))))

(ert-deftest emacsvox-google-page-search-stops-before-sending-private-addresses ()
  "Never offer, submit or quote a private address in a warning."
  (require 'emacsvox-websearch)
  (let (requests prompts)
    (cl-letf (((symbol-function 'emacsvox-websearch-google)
               (lambda (query) (push query requests)))
              ((symbol-function 'emacsvox-we-extract-by-id)
               (lambda (_id url) (push url requests)))
              ((symbol-function 'browse-url) (lambda (url) (push url requests))))
      (dolist (private '("https://Pears@example.invalid/"
                         "https://reader:Pears@example.invalid/"
                         "http://:Pears@example.invalid/"
                         "file:///tmp/Pears" "file://server/Pears" "/tmp/Pears"
                         "C:\\Temp\\Pears" "https:///Pears"))
        (let ((page private))
          (cl-letf (((symbol-function 'eww-current-url) (lambda () page))
                    ((symbol-function 'shr-url-at-point) (lambda (_) page))
                    ((symbol-function 'read-from-minibuffer)
                     (lambda (_ initial &rest args)
                       (push initial prompts)
                       (should (eq (nth 2 args) t))
                       private)))
            (dolist (command '(emacsvox-google-who-links-to-this-page
                               emacsvox-google-similar-to-this-page
                               emacsvox-google-extract-from-cache))
              (let ((warning (should-error (call-interactively command) :type 'user-error)))
                (should (string-match-p "login details\\|HTTP" (error-message-string warning)))
                (should-not (string-search "Pears" (error-message-string warning)))))
            (should-not prompts)
            (setq page "https://example.invalid/")
            (should-error (call-interactively #'emacsvox-google-similar-to-this-page)
                          :type 'user-error)
            (should (equal (pop prompts) page))
            (should-error (emacsvox-google-similar-to-this-page private) :type 'user-error))))
      (should-not requests))))

(ert-deftest emacsvox-google-page-search-sends-one-marked-value ()
  "A link's own query and fragment must stay inside the search term."
  (require 'emacsvox-websearch)
  (let ((page (concat "https://[::1]:8181/~user/a@b?x=1&name="
                      (propertize "Pears + 日" 'secret t) "#last"))
        requests)
    (cl-letf (((symbol-function 'eww-current-url) (lambda () page))
              ((symbol-function 'shr-url-at-point) (lambda (_) page))
              ((symbol-function 'emacsvox-websearch-google)
               (lambda (query) (push query requests)))
              ((symbol-function 'emacsvox-we-extract-by-id)
               (lambda (_id url) (push url requests)))
              ((symbol-function 'browse-url) (lambda (url) (push url requests))))
      (call-interactively #'emacsvox-google-who-links-to-this-page)
      (emacsvox-google-similar-to-this-page page)
      (call-interactively #'emacsvox-google-extract-from-cache))
    (should (= 3 (length requests)))
    (cl-mapc
     (lambda (request prefix)
       (let ((value (substring request (+ (length prefix) (string-search prefix request)))))
         (should-not (string-match-p "[&#]" value))
         (should (emacsvox-aural--marked-string-p value))
         (should (equal page (g--decode-url-value (subst-char-in-string ?+ ?\s value))))))
     requests '("cache:" "related:" "link:"))))

(ert-deftest emacsvox-google-cancel-options-preserves-the-current-search ()
  "Entering a query and cancelling the next prompt must not replace the page."
  (require 'emacsvox-websearch)
  (require 'emacsvox-eww)
  (with-temp-buffer
    (let ((eww-mode-hook nil) (gweb-history nil) (emacsvox-eww-post-hook nil)
          (current-prefix-arg '(4)) choices)
      (eww-mode)
      (setq-local emacsvox-google-query "Old")
      (setf (ems--g-tool-value (car (emacsvox-google-toolbelt))) 1)
      (cl-letf (((symbol-function 'tts-stop) #'ignore)
                ((symbol-function 'browse-url) (lambda (&rest _) (ert-fail "Unexpected search")))
                ((symbol-function 'completing-read)
                 (lambda (prompt collection &rest _)
                   (if (not (string-search "Toolbelt" prompt)) "New"
                     (setq choices collection)
                     (signal 'quit nil)))))
        (dolist (command '(emacsvox-websearch-google emacsvox-websearch-google-lite
                           emacsvox-websearch-web-filter-google
                           emacsvox-websearch-google-with-toolbelt))
          (setq choices nil)
          (should (eq 'cancelled (condition-case nil
                                     (call-interactively command)
                                   (quit 'cancelled))))
          (should (member "books-type" choices))
          (should-not emacsvox-eww-post-hook)
          (should (equal "Old" emacsvox-google-query))
          (should (equal "&tbm=vid"
                         (emacsvox-google-toolbelt-to-tbm emacsvox-google-toolbelt))))))))

(ert-deftest emacsvox-google-options-travel-with-the-query ()
  "Use the chosen value and view without changing the originating page."
  (require 'emacsvox-websearch)
  (require 'emacsvox-eww)
  (with-temp-buffer
    (let ((emacsvox-eww-post-hook nil) (emacsvox-websearch-google-options nil)
          (emacsvox-websearch-google-uri "https://example.invalid/all?q=")
          (emacsvox-websearch-google-lite "https://example.invalid/lite?q=%s")
          (emacsvox-websearch-wf-google "https://example.invalid/web?q=%s")
          address actions)
      (setq-local emacsvox-google-query "Old")
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt choices &rest _)
                   (if (member "books-type" choices) "books-type"
                     (should (member "m" choices)) "m")))
                ((symbol-function 'emacsvox-we-extract-by-id-list)
                 (lambda (_ url)
                   (setq address url actions emacsvox-eww-post-hook))))
        (call-interactively #'emacsvox-google-toolbelt-change)
        (should (equal "https://example.invalid/all?q=Old&num=25&tbs=bkt:m" address))
        (should-not (emacsvox-google-toolbelt-to-tbs emacsvox-google-toolbelt))
        (setf (ems--g-tool-value (car (emacsvox-google-toolbelt))) 1)
        (call-interactively #'ems--g-tb-set-books-type)
        (should (string-suffix-p "&tbs=bkt:m&tbm=vid" address))
        (pcase-dolist (`(,search ,expected)
                       '((emacsvox-websearch-google "all?q=New&num=25")
                         (emacsvox-websearch-google-lite "lite?q=New")
                         (emacsvox-websearch-web-filter-google "web?q=New")))
          (funcall search "New" '(4))
          (should (equal address (concat "https://example.invalid/" expected "&tbs=bkt:m")))
          (should-not emacsvox-eww-post-hook)
          (should (equal "Old" emacsvox-google-query))
          (should (equal "&tbm=vid" (emacsvox-google-toolbelt-to-tbm emacsvox-google-toolbelt)))
          (with-temp-buffer
            (let ((emacsvox-eww-post-hook actions))
              (emacsvox-eww-run-post-process-hook)
              (should (equal "New" emacsvox-google-query))
              (should (equal "&tbs=bkt:m"
                             (emacsvox-google-toolbelt-to-tbs emacsvox-google-toolbelt)))
              (should-not (emacsvox-google-toolbelt-to-tbm emacsvox-google-toolbelt)))))))))

(ert-deftest emacsvox-google-render-reads-only-the-selected-page ()
  "Keep search terms, reading position and windows with each response."
  (skip-unless (and (display-graphic-p) (libxml-available-p)))
  (require 'emacsvox-eww)
  (require 'emacsvox-websearch)
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (let ((eww-mode-hook nil) (eww-retrieve-command nil)
          (eww-auto-rename-buffer nil) (emacsvox-eww-rename-buffer nil)
          (browse-url-browser-function 'eww-browse-url) (browse-url-handlers nil)
          (browse-url-new-window-flag nil) (emacsvox-we-xsl-p nil)
          (emacsvox-eww-post-hook nil) (emacsvox-eww-pre-process-hook nil)
          (emacsvox-speak-messages nil) (tts-quiet t)
          (emacsvox-we-filters-rename-buffer nil)
          (emacsvox-websearch-google-uri "https://example.invalid/all?q=")
          (emacsvox-websearch-google-lite "https://example.invalid/lite?q=%s")
          (emacsvox-websearch-wf-google "https://example.invalid/web?q=%s")
          pending)
      (cl-labels
          ((respond (word headings)
             (emacsvox-test--command-output
              (lambda ()
                (interactive)
                (pcase-let ((`(,callback ,args) (pop pending)))
                  (with-current-buffer (generate-new-buffer " *search response*")
                    (insert "Content-Type: text/html; charset=utf-8\n\n"
                            "<html><head><title>About " word "</title></head>"
                            "<body>" headings "<p>Details about " word "</p>"
                            "<h2>Summary: 1 Nodes Matching test in document.</h2></body></html>")
                    (goto-char 1)
                    (apply callback nil args)))))))
        (cl-letf (((symbol-function 'url-retrieve)
                   (lambda (_url callback args &rest _) (push (list callback args) pending)))
                  ;; Supply the HTML normally returned by the main-content filter.
                  ((symbol-function 'emacsvox-xslt-region) #'ignore))
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (eww-mode)
            (delete-other-windows)
            (let ((other (split-window-below)))
              (emacsvox-websearch-google (propertize "Pears" 'secret t))
              (with-temp-buffer
                (switch-to-buffer (current-buffer))
                (eww-mode)
                (pcase-dolist (`(,command ,headings ,landing)
                               '((emacsvox-websearch-google
                                  "<h1>Index</h1><p>Search Tools</p><h2>Answer</h2>" "Answer")
                                 (emacsvox-websearch-google-lite "<h1>Orchard</h1>" "Orchard")
                                 (emacsvox-websearch-web-filter-google "" "Details")))
                  (funcall command (propertize "Peach" 'secret t))
                  (should-not emacsvox-eww-post-hook)
                  (let ((out (respond "Peach" headings)))
                    (should (window-live-p other))
                    (should (looking-at landing))
                    (should (string-search landing (car out)))
                    (should-not (string-search "Summary" (car out)))
                    (emacsvox-test--check-live-only out "Peach")
                    (should (equal "Peach" emacsvox-google-query))))
                (should-not (cadr (respond "Pears" "<h1>Older</h1>")))
                (eww "https://example.invalid/other")
                (respond "Other" "")
                (should-not emacsvox-google-query)
                (should-not emacsvox-google-toolbelt)
                (eww-back-url)
                (should (equal "Peach" emacsvox-google-query))
                (should (emacsvox-aural--marked-string-p (emacsvox-eww-current-title))))
              (should (equal "Pears" emacsvox-google-query))
              (should-not pending))))))))

(ert-deftest emacsvox-google-knowledge-pages-keep-credentials-out-of-links ()
  "Keep the article link, literal text and ID without embedding the API key."
  (skip-unless (libxml-available-p))
  (require 'emacsvox-test-speech)
  (let* ((emacsvox-google-kg-key "SyntheticGraphKey")
         (article "https://example.invalid/one?fruit=Apple&more=1")
         (entry (list (cons 'name "Pears & <Plums>") '(@id . "kg:/m/fruit")
                      '(@type . ["Food" "Plant"]) '(description . "Fresh <Fruit>")
                      (cons 'detailedDescription
                            (list (cons 'url article) '(articleBody . "<Names> Apple & Pear")))))
         (html (emacsvox-google-kg-format-result entry))
         (shr-use-fonts nil) (shr-inhibit-images t)
         (interprogram-cut-function nil) (interprogram-paste-function nil)
         (kill-ring nil) (kill-ring-yank-pointer nil))
    (should-not (string-search emacsvox-google-kg-key html))
    (with-temp-buffer
      (insert html)
      (let ((document (libxml-parse-html-region (point-min) (point-max))))
        (erase-buffer)
        (shr-insert-document document))
      (goto-char 1)
      (should (search-forward "Pears" nil t))
      (should (equal article (shr-url-at-point nil)))
      (should (search-forward "<Plums>" nil t))
      (should (search-forward "<Fruit>" nil t))
      (should (search-forward "<Names>" nil t))
      (should (search-forward "Id:" nil t))
      (should-not (shr-url-at-point nil))
      (let ((out (emacsvox-test--command-output #'shr-copy-url)))
        (should-not kill-ring)
        (should-not (string-search emacsvox-google-kg-key (prin1-to-string out)))))
    (let ((partial (emacsvox-google-kg-format-result '((name . "Orchard")))))
      (should (string-search "Orchard" partial))
      (should-not (string-match-p "nil\\|href=\\|src=" partial)))))

(ert-deftest emacsvox-google-knowledge-search-keeps-the-browser-and-limit ()
  "Use the requesting buffer's browser and keep marked terms out of records."
  (skip-unless (libxml-available-p))
  (require 'emacsvox-eww)
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (ert-with-temp-directory directory
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (let ((eww-mode-hook nil) (eww-retrieve-command nil)
              (emacsvox-eww-rename-buffer nil) (eww-auto-rename-buffer nil)
              (emacsvox-eww-post-hook nil) (emacsvox-eww-pre-process-hook nil)
              (emacsvox-speak-messages nil) (tts-quiet t)
              (browse-url-handlers nil) (browse-url-default-handlers nil)
              (browse-url-temp-dir directory)
              (browse-url-new-window-flag nil) (page (current-buffer))
              (term (propertize "Pears" 'secret t)) requests prompts)
          (eww-mode)
          (setq-local browse-url-browser-function
                      (lambda (url &rest _)
                        (with-current-buffer page (eww-browse-url url))))
          (cl-letf (((default-value 'browse-url-browser-function) #'ignore)
                    ((symbol-function 'emacsvox-google-kg-results)
                     (lambda (query limit)
                       (push (list query limit) requests)
                       '(((name . "Pears") (description . "Fruit")))))
                    ((symbol-function 'read-from-minibuffer) (lambda (&rest _) term))
                    ((symbol-function 'read-number) (lambda (prompt) (push prompt prompts) 2)))
            (dolist (prefix '(nil (4) lisp))
              (let ((out (emacsvox-test--command-output
                          (if (eq prefix 'lisp)
                              (lambda () (interactive) (emacsvox-google-knowledge-search term 3))
                            #'emacsvox-google-knowledge-search)
                          prefix)))
                (emacsvox-test--check-live-only out "Pears")
                (should (string-search "Fruit" (buffer-string)))
                (should (emacsvox-aural--marked-string-p (emacsvox-eww-current-title)))
                (should-not (directory-files directory nil "\\.html\\'"))
                (should-not emacsvox-eww-post-hook)))
            (should (equal requests '(("Pears" 3) ("Pears" 2) ("Pears" 5))))
            (should (= 1 (length prompts)))))))))

(ert-deftest emacsvox-google-calendar-and-wikipedia-preserve-search-terms ()
  "Keep marked punctuation in the search and dates in the right order."
  (require 'calendar)
  (require 'emacsvox-websearch)
  (with-temp-buffer
    (let ((major-mode 'calendar-mode) (calendar-mark-ring '((9 2 2026)))
          (ems--ws-history nil) (term (propertize "Pears & 日+?#" 'secret t))
          prompts request)
      (cl-letf (((symbol-function 'calendar-cursor-to-date)
                 (lambda (&optional _error _event) '(9 5 2026)))
                ((symbol-function 'read-from-minibuffer)
                 (lambda (prompt &rest _)
                   (push prompt prompts)
                   (if minibuffer-allow-text-properties term (substring-no-properties term))))
                ((symbol-function 'emacsvox-websearch-google)
                 (lambda (query) (setq request query))))
        (pcase-dolist
            (`(,command ,expected)
             `((emacsvox-google-search-after ,(concat term " after:2026/09/05"))
               (emacsvox-google-search-before ,(concat term " before:2026/09/05"))
               (emacsvox-websearch-google-search-in-date-range ,(concat term " daterange:2461286-2461289"))
               (emacsvox-websearch-wikipedia-search ,(concat "site:wikipedia.org " term))))
          (setq request nil)
          (call-interactively command)
          (should-not (string-match-p "[&#]" request))
          (should (emacsvox-aural--marked-string-p request))
          (should (equal expected (g--decode-url-value (subst-char-in-string ?+ ?\s request)))))
        (setq prompts nil request nil calendar-mark-ring nil)
        (should-error (call-interactively #'emacsvox-websearch-google-search-in-date-range)
                      :type 'user-error)
        (should-not prompts)
        (should-not request)))))

(ert-deftest emacsvox-google-youtube-feed-uses-just-the-id ()
  "Copy only an accepted channel or playlist feed, with its speech marks."
  (require 'emacsvox-feeds)
  (let ((base "https://www.youtube.com/feeds/videos.xml?")
        (interprogram-cut-function nil) (interprogram-paste-function nil)
        (kill-ring (list "Old")) (kill-ring-yank-pointer nil)
        (kill-transform-function #'substring-no-properties)
        sent)
    (cl-letf (((symbol-function 'emacsvox-feeds-atom-display)
               (lambda (feed) (push feed sent) 'started)))
      (dolist (url '("https://www.youtube.com/playlist?list="
                     "https://www.youtube.com/channel/"
                     "https://www.youtube.com/watch?channellist=Fruit"
                     "https://www.youtube.com/watch?q=other?list=Fruit"
                     "https://www.youtube.com/watch?list=Fruit%26more"
                     "https://notyoutube.com/channel/Fruit"
                     "file:///channel/Fruit"))
        (should-error (emacsvox-google-yt-feed url) :type 'user-error))
      (should-not sent)
      (should (equal kill-ring '("Old")))
      (pcase-dolist (`(,address ,parameter)
                     '(("https://youtube.com/watch?list=PL_One&v=abc" "playlist_id=PL_One")
                       ("https://youtu.be/abc?t=3&list=PL_One#part" "playlist_id=PL_One")
                       ("music.youtube.com/playlist?list=PL%5FOne" "playlist_id=PL_One")
                       ("//m.youtube.com/channel/UC-One/videos?x=1" "channel_id=UC-One")
                       ("https://youtube.com/channel/UC-One?x=1#part" "channel_id=UC-One")))
        (should (eq 'started (emacsvox-google-yt-feed (propertize address 'secret t))))
        (should (equal (concat base parameter) (car sent)))
        (should (equal (car kill-ring) (car sent)))
        (should (emacsvox-aural--marked-string-p (car kill-ring)))))
    (let ((before kill-ring))
      (cl-letf (((symbol-function 'emacsvox-feeds-atom-display)
                 (lambda (_) (error "Could not start the request"))))
        (should-error (emacsvox-google-yt-feed "https://youtube.com/channel/UC-Two")))
      (should (eq kill-ring before)))))

(ert-deftest emacsvox-google-tts-moves-to-the-nearest-word-line ()
  "Do not skip an adjacent line or submit the same line at an edge."
  (with-temp-buffer
    (let ((kill-ring (list "Old")) (kill-ring-yank-pointer nil)
          (interprogram-cut-function nil) (interprogram-paste-function nil)
          (emacsvox-google-tts-rest-uri "https://example.invalid/?lang=%s&text=%s")
          (emacsvox-mpv "test-player") (current-prefix-arg nil)
          launches notices)
      (insert "Apples\nPears\n\nPlums")
      (goto-char (pos-bol))
      (cl-letf (((symbol-function 'start-process)
                 (lambda (_ _buffer _player url) (push url launches) 'started))
                ((symbol-function 'tts-notify) (lambda (value &rest _) (push value notices))))
        (should-error (call-interactively #'emacsvox-google-tts-next-line) :type 'end-of-buffer)
        (should (= (point) (pos-bol)))
        (dolist (cmd '(emacsvox-google-tts-previous-line emacsvox-google-tts-previous-line
                       emacsvox-google-tts-next-line emacsvox-google-tts-next-line))
          (should (eq 'started (call-interactively cmd)))
          (should (equal (car notices) (number-to-string (line-number-at-pos))))
          (should (string-suffix-p (buffer-substring (pos-bol) (pos-eol)) (car launches))))
        (goto-char 2)
        (should-error (call-interactively #'emacsvox-google-tts-previous-line)
                      :type 'beginning-of-buffer)
        (should (= (point) 2))
        (should (equal notices '("4" "2" "1" "2")))
        (should (= 4 (length launches)))))))

(ert-deftest emacsvox-google-tts-start-precedes-copy-and-feedback ()
  "Preserve point, language and clipboard until there is a player."
  (with-temp-buffer
    (let ((kill-ring (list "Old")) (kill-ring-yank-pointer nil)
          (interprogram-cut-function nil) (interprogram-paste-function nil)
          (emacsvox-google-tts-rest-uri "https://example.invalid/?lang=%s&text=%s")
          (emacsvox-mpv nil) (current-prefix-arg '(4))
          (emacsvox-google-tts-default-language "en-us") player start notices)
      (insert "Apples\nRed Pears")
      (goto-char 2)
      (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "fr&voice=2"))
                ((symbol-function 'tts-notify) (lambda (text &rest _) (push text notices)))
                ((symbol-function 'start-process)
                 (lambda (_ _buffer program _url)
                   (setq player program)
                   (if start 'started (signal 'file-missing '("Missing player"))))))
        (should-error (call-interactively #'emacsvox-google-tts-next-line) :type 'file-missing)
        (should (equal player "mpv"))
        (should-not notices)
        (should (= 2 (point)))
        (should (equal "en-us" emacsvox-google-tts-default-language))
        (should (equal '("Old") kill-ring))
        (setq start t)
        (should (eq 'started (call-interactively #'emacsvox-google-tts-next-line)))
        (should (equal '("2") notices))
        (should (equal "fr&voice=2" emacsvox-google-tts-default-language))
        (should (equal "https://example.invalid/?lang=fr%26voice%3D2&text=Red%20Pears"
                       (car kill-ring)))))))

(ert-deftest emacsvox-google-request-keys-follow-settings-and-stay-out-of-records ()
  "Use the current key and protect its whole value, including URL escapes."
  (require 'emacsvox-test-speech)
  (let ((term (propertize "Pears" 'secret t)))
    (dolist (key '("OldSampleKey" "NewSampleKey"))
      (let ((gmaps-api-key (concat key "&more=3"))
            (emacsvox-google-kg-key (concat key "&more=3")))
        (should-not (string-search key gmaps-directions-base))
        (dolist (url (list (gmaps-directions-url term "Town" "walking")
                           (gmaps-geocoder-url term)
                           (gmaps-reverse-geocoder-url "1,2")
                           (gmaps-places-url-base "nearbysearch" gmaps-api-key)
                           (emacsvox-google-kg-query-uri term 3)
                           (emacsvox-google-kg-id-uri (concat "kg:" term))))
          (should (string-search (concat "&key=" key "%26more%3D3") url))
          (let ((out (emacsvox-test--command-output
                      (lambda () (interactive) (emacsvox-aural-submit url)))))
            (emacsvox-test--check-live-only out key)
            (should-not (string-search "more" (prin1-to-string (cdr out))))
            (when (string-search term url)
              (emacsvox-test--check-live-only out term)))))))
  (let ((gmaps-api-key "MapKey")
        (gmaps-directions-base "https://example.invalid/?a=%s&b=%s&m=%s&t=%d"))
    (should-not (string-search "MapKey" (gmaps-directions-url "Start" "End" "transit")))))

(ert-deftest emacsvox-google-tts-stops-before-exposing-protected-input ()
  "Block the whole request and avoid repeating any part of it in the warning."
  (require 'emacsvox-test-speech)
  (let ((kill-ring (list "Old")) (kill-ring-yank-pointer nil)
        (interprogram-cut-function nil) (interprogram-paste-function nil)
        (emacsvox-google-tts-default-language "en-us")
        (term (propertize "Pears" 'secret t))
        launched copied)
    (cl-letf (((symbol-function 'start-process) (lambda (&rest _) (setq launched t)))
              ((symbol-function 'tts-notify) (lambda (&rest _) (ert-fail "No line was sent"))))
      (setq interprogram-cut-function (lambda (&rest _) (setq copied t)))
      (dolist (kind '(text overlay password pasted masked))
        (with-temp-buffer
          (insert "First\nRed Pears\nLast")
          (pcase kind
            ('text (put-text-property 11 16 'secret t))
            ('overlay (overlay-put (make-overlay 11 16) 'secret t))
            ('password (put-text-property 11 16 'eww-form '(:type "password")))
            ('pasted (put-text-property 11 16 'emacsvox-aural--password-source 'concealed))
            ('masked (put-text-property 11 16 'emacsvox-aural--masked-password t)))
          (goto-char 2)
          (let ((out
                 (emacsvox-test--command-output
                  (lambda ()
                    (interactive)
                    (emacsvox--present-command-error
                     (should-error (call-interactively #'emacsvox-google-tts-next-line)
                                   :type 'user-error))))))
            (should (string-search "protected text" (car out)))
            (should-not (string-search "Pears" (prin1-to-string out)))
            (should (= 2 (point))))
          (should-error (emacsvox-google-tts-region 16 10) :type 'user-error)))
      (should-error (emacsvox-google-tts-speak term) :type 'user-error)
      (should-error (emacsvox-google-tts-speak "Public" term) :type 'user-error)
      (should-not launched)
      (should-not copied)
      (should (equal kill-ring '("Old"))))))

(ert-deftest emacsvox-google-tts-skips-folds-and-muted-words ()
  "Follow visibility in the source and keep the buffer unchanged."
  (with-temp-buffer
    (let ((kill-ring nil) (kill-ring-yank-pointer nil)
          (interprogram-cut-function nil) (interprogram-paste-function nil)
          (buffer-invisibility-spec '(closed)) (voice-lock-mode t)
          (emacsvox-google-tts-rest-uri "https://example.invalid/?lang=%s&text=%s")
          (emacsvox-mpv "test-player") requests)
      (insert "Begin\n" (propertize "Muted" 'personality 'inaudible) "\n"
              "Folded\n" (propertize "Open" 'invisible 'other) " End")
      (overlay-put (make-overlay 13 19) 'invisible 'closed)
      (goto-char 1)
      (let ((old (buffer-string)))
        (cl-letf (((symbol-function 'start-process)
                   (lambda (_ _buffer _program url) (push url requests) 'started))
                  ((symbol-function 'tts-notify) #'ignore))
          (should (eq 'started (call-interactively #'emacsvox-google-tts-next-line)))
          (should (= (line-number-at-pos) 4))
          (should (string-suffix-p "&text=Open%20End" (car requests)))
          (should (eq 'started (emacsvox-google-tts-region 1 (point-max))))
          (should (= (length requests) 2))
          (should-not (string-match-p "Muted\\|Folded" (prin1-to-string requests)))
          (should (equal-including-properties old (buffer-string))))))))

(ert-deftest emacsvox-google-tts-guards-the-text-and-language-prompts ()
  "Check marked pastes and overlay-only marks before the minibuffer closes."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert "Public")
      (let* ((kill-ring (list (propertize "Pears" 'secret t)))
             (kill-ring-yank-pointer kill-ring)
             (interprogram-cut-function nil) (interprogram-paste-function nil)
             (command-history nil) (minibuffer-history nil) (unread-command-events nil)
             (emacsvox-google-tts-default-language "en-us"))
        (cl-letf (((symbol-function 'start-process)
                   (lambda (&rest _) (ert-fail "Unexpected player launch"))))
          (dolist (kind '(text overlay language))
            (let ((out
                   (emacsvox-test--command-output
                    (lambda ()
                      (interactive)
                      (minibuffer-with-setup-hook
                          (lambda ()
                            (if (eq kind 'overlay)
                                (progn
                                  (insert "Pears")
                                  (overlay-put (make-overlay (minibuffer-prompt-end) (point))
                                               'secret t)
                                  (setq unread-command-events '(13)))
                              (setq unread-command-events '(25 13))))
                        (let ((current-prefix-arg (and (eq kind 'language) '(4))))
                          (should-error
                           (call-interactively (if current-prefix-arg #'emacsvox-google-tts-line
                                                 #'emacsvox-google-tts-speak))
                           :type 'user-error)))))))
              (should-not (string-search "Pears" (prin1-to-string (cdr out))))
              (should-not (string-search "Pears" (prin1-to-string command-history)))
              (should-not (string-search "Pears" (prin1-to-string minibuffer-history)))
              (should (equal "en-us" emacsvox-google-tts-default-language))
              (should (equal kill-ring '("Pears"))))))))))

(ert-deftest emacsvox-gmaps-search-leaves-an-unrelated-buffer-alone ()
  "Preserve the draft and return to the same map when the name is taken."
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (with-temp-buffer
      (let ((gmaps-my-address nil) (draft (current-buffer))
            (gmaps-interaction-buffer (generate-new-buffer-name "*Test Map*"))
            (emacsvox-speak-messages nil) map)
        (switch-to-buffer draft)
        (rename-buffer gmaps-interaction-buffer)
        (insert "Unsaved draft")
        (goto-char 3)
        (setq buffer-read-only t)
        (unwind-protect
            (cl-letf (((symbol-function 'read-from-minibuffer) (lambda (&rest _) "Museum"))
                      ((symbol-function 'g-json-from-url)
                       (lambda (_) '((status . "ZERO_RESULTS")))))
              (let ((out (emacsvox-test--command-output #'gmaps-places-search)))
                (should (string-search "No places" (car out))))
              (should (derived-mode-p 'gmaps-mode))
              (setq map (current-buffer))
              (should (looking-at "No places matching Museum"))
              (should-not (eq map draft))
              (when (display-graphic-p)
                (should (equal "Google Maps" (format-mode-line header-line-format))))
              (switch-to-buffer draft)
              (gmaps)
              (should (eq map (current-buffer)))
              (with-current-buffer draft
                (should (equal (buffer-string) "Unsaved draft"))
                (should (buffer-modified-p))
                (should buffer-read-only)
                (should (= 3 (point)))))
          (when (and (buffer-live-p map) (not (eq map draft))) (kill-buffer map)))))))

(ert-deftest emacsvox-gmaps-home-changes-respect-an-explicit-location ()
  "Clearing the default must clear the coordinates and postal code as well."
  (let* ((gmaps-location-table (make-hash-table :test 'equal))
         (gmaps-locations-loaded-p t)
         (gmaps-my-address nil) (gmaps-my-location nil) (gmaps-my-zip nil)
         (home (make-gmaps--location :address "Home" :zip "001"))
         (other (make-gmaps--location :address "Library" :zip "002")))
    (puthash "Home" home gmaps-location-table)
    (puthash "Library" other gmaps-location-table)
    (with-temp-buffer
      (gmaps-mode)
      (let ((first (current-buffer)))
        (with-temp-buffer
          (gmaps-mode)
          (gmaps-set-current-location "Library")
          (let ((second (current-buffer)))
            (cl-letf (((symbol-function 'buffer-list) (lambda (&optional _) (list first second))))
              (setopt gmaps-my-address "Home")
              (should (equal gmaps-my-address "Home"))
              (should (eq gmaps-my-location home))
              (should (equal gmaps-my-zip "001"))
              (should (eq home (buffer-local-value 'gmaps-current-location first)))
              (should (eq other gmaps-current-location))
              (setopt gmaps-my-address nil)
              (should-not gmaps-my-address)
              (should-not gmaps-my-location)
              (should-not gmaps-my-zip)
              (should-not (buffer-local-value 'gmaps-current-location first))
              (should (eq other gmaps-current-location)))))))))

(ert-deftest emacsvox-gmaps-marked-address-keeps-the-cache-and-records-private ()
  "A lookup can reuse a public entry without changing it or saving a private one."
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (ert-with-temp-directory directory
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (let* ((gmaps-my-address nil)
               (gmaps-locations-file (expand-file-name "locations.el" directory))
               (gmaps-location-table (make-hash-table :test 'equal))
               (gmaps-locations-loaded-p t)
               (emacsvox-speak-messages t)
               (old (make-gmaps--location :address "Pears Road"))
               (term (propertize "Pears" 'secret t))
               (calls 0))
          (gmaps-mode)
          (puthash "Pears" old gmaps-location-table)
          (cl-letf (((symbol-function 'completing-read)
                     (lambda (&rest _)
                       (if minibuffer-allow-text-properties term (substring-no-properties term))))
                    ((symbol-function 'gmaps-geocode)
                     (lambda (_ &optional _raw)
                       (cl-incf calls)
                       [((formatted_address . "PEARS Road")
                         (geometry . ((location . ((lat . 1) (lng . 2))))))])))
            (dolist (cached '(t nil))
              (unless cached (clrhash gmaps-location-table))
              (let* ((out (emacsvox-test--command-output #'gmaps-set-current-location))
                     (name (gmaps--location-address gmaps-current-location)))
                (should (= calls (if cached 0 1)))
                (should (emacsvox-aural--marked-string-p name))
                (should (equal "***** Road" (emacsvox-aural--mask-passwords name)))
                (should-not (emacsvox-aural--marked-string-p (gmaps--location-address old)))
                (should (= (hash-table-count gmaps-location-table) (if cached 1 0)))
                (should-not (file-exists-p gmaps-locations-file))
                (should-not (string-search "Moved to" (car out)))
                (when (display-graphic-p)
                  (emacsvox-test--check-live-only out (if cached "Pears" "PEARS"))
                  (should (string-search "Road" (prin1-to-string (cdr out)))))))))))))

(ert-deftest emacsvox-gmaps-failed-search-preserves-results-and-settings ()
  "Keep the last result, radius and filter when a request fails."
  (with-temp-buffer
    (let ((gmaps-my-address nil)) (gmaps-mode))
    (let ((inhibit-read-only t)) (insert "Previous match\n"))
    (goto-char 5)
    (let ((old (make-gmaps-places-filter :type "library"))
          (original (buffer-string)) (gmaps-api-key nil)
          (current-prefix-arg '(4)))
      (setq-local gmaps-current-location
                  (make-gmaps--location :address "Town" :lat-lng '((lat . 1) (lng . 2)))
                  gmaps-current-filter old gmaps-current-radius 800)
      (cl-letf (((symbol-function 'g-json-from-url) (lambda (_) '((status . "FAILED"))))
                ((symbol-function 'gmaps-place-read-type) (lambda () "store")))
        (should-error (gmaps-set-current-radius 300))
        (should-error (gmaps-set-current-filter))
        (should-error (gmaps-places-search "Park" t))
        (should-error (gmaps-places-nearby t))
        (should (equal original (buffer-string)))
        (should (= 5 (point)))
        (should (= 800 gmaps-current-radius))
        (should (eq old gmaps-current-filter))))))

(ert-deftest emacsvox-gmaps-radius-keeps-a-marked-filter-and-reads-results-once ()
  "Encode filter fields separately and protect copies in the new places."
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let ((gmaps-my-address nil) (gmaps-api-key nil) (emacsvox-speak-messages t)
            (name (concat (propertize "Pears" 'secret t) " & +日#")) request)
        (gmaps-mode)
        (setq-local gmaps-current-location
                    (make-gmaps--location :address "Town" :lat-lng '((lat . 1) (lng . 2))))
        (cl-letf (((symbol-function 'g-json-from-url)
                   (lambda (url)
                     (setq request url)
                     '((status . "OK")
                       (results . [((name . "Green Pears") (types . ["store"])
                                    (formatted_address . "West Road"))]))))
                  ((symbol-function 'read-string)
                   (lambda (prompt &rest _) (if (string-prefix-p "Name" prompt) name "North East")))
                  ((symbol-function 'gmaps-place-read-type) (lambda () "store")))
          (dolist (command (list #'gmaps-set-current-filter
                                 (lambda () (interactive)
                                   (funcall-interactively #'gmaps-set-current-radius 300))))
            (let* ((out (emacsvox-test--command-output command '(4)))
                   (wire (car out)))
              (should (string-suffix-p
                       "&keyword=North%20East&name=Pears%20%26%20%2B%E6%97%A5%23&type=store"
                       request))
              (should (string-search "West Road" wire))
              (should-not (string-search "Radius set" wire))
              (emacsvox-test--check-live-only out "Pears")))
          (should (string-search "&radius=300&" request)))))))

(ert-deftest emacsvox-gmaps-directions-use-the-chosen-mode-and-protect-echoes ()
  "Ask for a mode, then read the selected route without saving marked text."
  (require 'emacsvox-test-speech)
  (require 'shr)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let ((gmaps-my-address nil) (gmaps-api-key nil)
            (shr-width 70) (emacsvox-speak-messages nil) request)
        (gmaps-mode)
        (setq-local gmaps-current-location (make-gmaps--location :address "Town"))
        (cl-letf (((symbol-function 'read-from-minibuffer)
                   (lambda (&rest _)
                     (if minibuffer-allow-text-properties (propertize "Pears" 'secret t) "Pears")))
                  ((symbol-function 'completing-read) (lambda (&rest _) "transit"))
                  ((symbol-function 'g-json-from-url)
                   (lambda (url)
                     (setq request url)
                     '((status . "OK")
                       (routes . [((summary . "Main Road") (warnings . []) (copyrights . "Map")
                                   (legs . [((start_address . "Town") (end_address . "Pears Road")
                                             (distance . ((text . "3 km"))) (duration . ((text . "5 min")))
                                             (steps . [((html_instructions . "Head <b>East</b>")
                                                        (distance . ((text . "3 km")))
                                                        (duration . ((text . "5 min"))))]))]))])))))
          (let ((out (emacsvox-test--command-output #'gmaps-directions)))
            (should (string-search "&mode=transit" request))
            (should (looking-at "Transit Directions"))
            (should (string-search "Main Road" (car out)))
            (should (string-search "East 3 km 5 min" (string-join (split-string (buffer-string)) " ")))
            (should-not (string-search "Warnings" (buffer-string)))
            (emacsvox-test--check-live-only out "Pears")))))))

(provide 'emacsvox-google-tests)
;;; emacsvox-google-tests.el ends here

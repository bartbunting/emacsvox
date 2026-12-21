;;; emacsvox-ebuku-tests.el --- Ebuku advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'emacsvox-test-speech)
(require 'package)
(require 'emacsvox-optional-module-test-utils)
(package-initialize)
(require 'ebuku)
(load (expand-file-name "../lisp/integrations/emacsvox-ebuku.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-ebuku-loads-without-ebuku ()
  "The integration module should load before optional Ebuku is installed."
  (emacsvox-optional-module-test-load
   "emacsvox-ebuku.el"
   '(when (locate-library "ebuku")
      (error "Ebuku unexpectedly available in clean Emacs"))
   '(unless (and (featurep 'emacsvox-ebuku)
                 (not (featurep 'ebuku)))
      (error "Emacsvox Ebuku did not load independently"))))

(ert-deftest emacsvox-ebuku-advice-is-current-and-direct ()
  "Current Ebuku targets use native advice directly."
  (dolist (entry emacsvox-ebuku--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp target))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-ebuku-search-helper-disables-exclude-prompt ()
  "Skip the extra prompt and retain an existing exclusion."
  (should
   (equal
    (emacsvox--advice-ebuku--search-helper-filter-args
     '("--sany" "Keyword? "))
    '("--sany" "Keyword? " nil "")))
  (should
   (equal
    (emacsvox--advice-ebuku--search-helper-filter-args
     '("--sany" "Keyword? " "term" "old"))
    '("--sany" "Keyword? " "term" "old"))))

(defvar emacsvox-test--ebuku-titles nil)

(defun emacsvox-test--buku-results (args)
  "Write synthetic Buku results for ARGS in the format Ebuku parses."
  (let ((print (equal (car args) "--print")))
    (cl-loop for title in emacsvox-test--ebuku-titles
             for position from 1 for index from 11 do
             (insert (format "%d. %s%s\n   > https://example.invalid/%d\n\n"
                             (if print index position) title
                             (if print "" (format " [%d]" index)) index))))
  0)

(defmacro emacsvox-test--with-ebuku (&rest body)
  "Run BODY in Ebuku with synthetic bookmarks and no external database."
  (declare (indent 0))
  `(progn
     (skip-unless (not (get-buffer "*Ebuku*")))
     (save-window-excursion
       (let ((emacsvox-test--ebuku-titles '("Apple" "Blue Pear Jam" "Kiwi"))
             (ebuku--last-search nil) (ebuku--new-index nil)
             (ebuku--results-start nil) (ebuku-results-limit 20)
             (ebuku-display-on-startup 'all)
             (ebuku-refresh-caches-on-results-refresh nil)
             (emacsvox-speak-messages nil))
         (cl-letf (((symbol-function 'ebuku--call-buku) #'emacsvox-test--buku-results)
                   ((symbol-function 'ebuku--get-bookmark-count)
                    (lambda () (number-to-string (length emacsvox-test--ebuku-titles))))
                   ((symbol-function 'ebuku-update-tags-cache) #'ignore))
           (unwind-protect
               (progn (ebuku) ,@body)
             (when (get-buffer "*Ebuku*") (kill-buffer "*Ebuku*"))))))))

(ert-deftest emacsvox-ebuku-search-reads-current-bookmark-and-count ()
  "Search from a later result, even when Ebuku omits the count line."
  (skip-unless (display-graphic-p))
  (emacsvox-test--with-ebuku
    (search-forward "Blue Pear")
    (dolist (step '(("/" "x RET" 20) ("s" "l x RET" 3) ("t" "x RET" 1)))
      (pcase-let* ((`(,key ,answer ,limit) step)
                   (ebuku-results-limit limit)
                   (unread-command-events (append (kbd answer) '(7 7)))
                   (`(,wire ,plans . ,_)
                    (emacsvox-test--command-output (key-binding key)))
                   (plan (car (last plans))))
        (should (equal "12" (get-char-property (point) 'buku-index)))
        (should (string-search "/task-done." wire))
        (should (string-search "q {3." wire))
        (should (string-search "Blue Pear Jam" wire))
        (should-not (string-search "example" wire))
        (should (eq 'ebuku (plist-get (emacsvox-aural-concrete-plan-context plan) :module)))
        (should (equal '(ebuku index "12")
                       (emacsvox-aural-concrete-plan-object-id plan)))))
    (let* ((emacsvox-test--ebuku-titles nil)
           (unread-command-events '(?x 13 7))
           (wire (car (emacsvox-test--command-output (key-binding "/")))))
      (should (string-search "No bookmarks" wire))
      (should-not (string-search "Blue" wire))
      (dolist (key '("n" "p"))
        (should-not (string-search "/select-object."
                                   (car (emacsvox-test--command-output (key-binding key)))))))
    (let ((unread-command-events '(?x 7)))
      (should-not (string-search "/task-done."
                                 (car (emacsvox-test--command-output #'ebuku-search)))))))

(ert-deftest emacsvox-ebuku-movement-reads-the-selected-title ()
  "Use the title voice and omit protected text and stale selection cues."
  (emacsvox-test--with-ebuku
    (setq-local voice-lock-mode t)
    (save-excursion
      (let ((end (search-forward "Pear")))
        (overlay-put (make-overlay (- end 4) end) 'secret t)))
    (ebuku-next-bookmark)
    (pcase-let* ((`(,wire ,plans ,history ,diagnostics)
                  (emacsvox-test--command-output (key-binding "n")))
                 (runs (emacsvox-aural-presentation-record-runs (car (read history)))))
      (should (equal "12" (get-char-property (point) 'buku-index)))
      (should (string-search "/select-object." wire))
      (should (string-search "Blue" wire))
      (should (string-search "Jam" wire))
      (should (string-search "hidden password" wire))
      (dolist (text (list wire history diagnostics))
        (should-not (string-search "Pear" text)))
      (should (cl-some
               (lambda (run)
                 (and (string-search "Blue" (cadr run))
                      (eq 'animate
                          (emacsvox-aural-concrete-content-voice-request
                           (emacsvox-aural-concrete-plan-content (car run))))))
               runs))
      (should (equal '(ebuku index "12")
                     (emacsvox-aural-concrete-plan-object-id (car plans)))))
    (should (string-search "Apple" (car (emacsvox-test--command-output (key-binding "p")))))
    (let ((wire (car (emacsvox-test--command-output (key-binding "p")))))
      (should (string-search "First bookmark" wire))
      (should-not (string-search "/select-object." wire)))
    (dotimes (_ 2) (ebuku-next-bookmark))
    (let ((wire (car (emacsvox-test--command-output (key-binding "n")))))
      (should (string-search "Last bookmark" wire))
      (should-not (string-search "/select-object." wire)))))

(ert-deftest emacsvox-ebuku-first-character-uses-the-same-bookmark ()
  "Opening and copying at the start of a bookmark leave point intact."
  (emacsvox-test--with-ebuku
    (let ((start (point)) visits)
      (should (equal "11" (get-text-property start 'buku-index)))
      (should-not (get-text-property (1- start) 'buku-index))
      (cl-letf (((symbol-function 'browse-url-at-point)
                 (lambda (&rest _) (push (get-text-property (point) 'data) visits))))
        (dolist (position (list start (1+ start)))
          (goto-char position)
          (pcase-dolist (`(,key ,value) '(("I" "11") ("T" "Apple")
                                         ("C" "https://example.invalid/11")))
            (let* ((command (key-binding key))
                   (out (emacsvox-test--check-copy 'ebuku command value)))
              (should (string-search value (car out)))
              (should (= position (point)))
              (emacsvox-test--check-copy 'ebuku command nil)
              (should (= position (point)))))
          (let ((out (emacsvox-test--command-output (key-binding (kbd "RET")))))
            (should (string-search "/button." (car out)))
            (should (= position (point))))))
      (should (equal visits '("https://example.invalid/11" "https://example.invalid/11"))))))

(ert-deftest emacsvox-ebuku-result-commands-report-the-displayed-rows ()
  "Follow the selected bookmark across a refresh, even with a lower limit."
  (emacsvox-test--with-ebuku
    (search-forward "Blue Pear")
    (let ((ebuku-results-limit 1)
          (ebuku--last-search '("--sany" "Keyword? " "Fruit" "Lemon"))
          sent)
      (cl-letf (((symbol-function 'ebuku--call-buku)
                 (lambda (args)
                   (setq sent args)
                   (emacsvox-test--buku-results args))))
        (dolist (command '(ebuku-refresh ebuku-show-all ebuku-search-on-recent))
          (let ((wire (car (emacsvox-test--command-output command))))
            (should (string-search "q {3." wire))
            (should (string-search "Blue Pear Jam" wire))
            (should-not (string-search "Showing all" wire))
            (when (eq command 'ebuku-refresh)
              (should (equal '("--sany" "Fruit" "--exclude" "Lemon") sent))
              (should (equal "Lemon" (nth 3 ebuku--last-search)))))))
      (let ((emacsvox-test--ebuku-titles nil))
        (dolist (command '(ebuku-show-all ebuku-search-on-recent ebuku-refresh
                           ebuku-next-bookmark ebuku-previous-bookmark))
          (let ((wire (car (emacsvox-test--command-output command))))
            (should (string-search "No bookmarks" wire))
            (should-not (string-search "/select-object." wire))))))))

(ert-deftest emacsvox-ebuku-copy-keeps-protection-and-observes-the-filter ()
  "Check a title, URL and index without consulting an external clipboard."
  (emacsvox-test--with-ebuku
    (search-forward "Blue Pear")
    (overlay-put (make-overlay (- (point) 4) (point)) 'secret t)
    (save-excursion
      (search-forward "example")
      (overlay-put (make-overlay (- (point) 7) (point)) 'secret t))
    (dolist (case '(("T" "Blue Pear Jam" "Pear") ("C" "https://example.invalid/12" "example")
                    ("I" "12" nil)))
      (dolist (decline '(nil t))
        (pcase-let* ((`(,key ,value ,word) case)
                     (emacsvox-speak-messages t)
                     (emacsvox-last-message nil)
                     (kill-ring (list "Older")) (kill-ring-yank-pointer kill-ring)
                     (save-interprogram-paste-before-kill nil)
                     (writes nil)
                     (interprogram-cut-function (lambda (saved) (push saved writes)))
                     (interprogram-paste-function (lambda () (ert-fail "Unexpected import")))
                     (kill-transform-function (and decline #'ignore))
                     (`(,wire ,_ ,history ,diagnostics)
                      (emacsvox-test--isolated-copy-output (key-binding key))))
          (should (equal writes (unless decline (list value))))
          (should (equal kill-ring (append writes '("Older"))))
          (when word
            (dolist (result (list wire history diagnostics))
              (should-not (string-search word result))))
          (if decline
              (should-not (string-search "Copied" wire))
            (when word
              (should (string-search "hidden password"
                                     (emacsvox-aural--feedback-copy (car kill-ring))))
              (when (display-graphic-p) (should (string-search "hidden password" wire))))
            (when (and (display-graphic-p) (equal key "T"))
              (should (string-search "Blue" wire))
              (should (string-search "Jam" wire)))))))))

(provide 'emacsvox-ebuku-tests)
;;; emacsvox-ebuku-tests.el ends here

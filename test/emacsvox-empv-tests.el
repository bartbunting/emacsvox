;;; emacsvox-empv-tests.el --- EMPV advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'package)
(require 'emacsvox-optional-module-test-utils)
(package-initialize)
(require 'empv)
(load (expand-file-name "../lisp/integrations/emacsvox-empv.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-empv-loads-without-empv ()
  "The integration module should load before optional EMPV is installed."
  (emacsvox-optional-module-test-load
   "emacsvox-empv.el"
   '(when (locate-library "empv")
      (error "EMPV unexpectedly available in clean Emacs"))
   '(unless (and (featurep 'emacsvox-empv)
                 (not (featurep 'empv)))
      (error "Emacsvox EMPV did not load independently"))))

(ert-deftest emacsvox-empv-position-pairs-independent-replies ()
  "Report each position once even when replies arrive out of order."
  (let (requests messages)
    (cl-letf (((symbol-function 'empv--send-command)
               (lambda (command callback)
                 (should (equal (car command) "get_property"))
                 (push (cons (cadr command) callback) requests)))
              ((symbol-function 'message)
               (lambda (format-string &rest args)
                 (push (apply #'format format-string args) messages))))
      (emacsvox-empv-time-pos)
      (let ((first requests))
        (setq requests nil)
        (emacsvox-empv-time-pos)
        (funcall (alist-get 'percent-pos first) 40.5)
        (funcall (alist-get 'time-pos requests) 125)
        (should-not messages)
        (funcall (alist-get 'time-pos first) 85.6)
        (should (equal messages '("01:25.  40%")))
        (funcall (alist-get 'percent-pos requests) nil)
        (should (equal messages '("02:05.  00%" "01:25.  40%")))))))

(ert-deftest emacsvox-empv-setup-installs-keymaps ()
  "Loading EMPV should install Emacsvox's integration bindings."
  (should
   (eq (lookup-key empv-youtube-results-mode-map (kbd "t"))
       'emacsvox-empv-current-title))
  (should
   (eq (lookup-key empv-map (kbd "%"))
       'emacsvox-empv-percentage-seek)))

(ert-deftest emacsvox-empv-advice-is-current-and-direct ()
  "Current EMPV targets use native advice directly."
  (dolist (entry emacsvox-empv--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp target))
      (should (advice-member-p function target))))
  (dolist (target emacsvox-empv--removed-targets)
    (should-not (fboundp target))))

(ert-deftest emacsvox-empv-feedback-is-target-aware ()
  "Only the matching interactive EMPV toggle command provides feedback."
  (let ((ems--interactive-fn-name 'empv-toggle)
        events)
    (cl-letf (((symbol-function 'tts-stop)
               (lambda (scope) (push scope events)))
              ((symbol-function 'emacsvox-icon)
               (lambda (icon) (push icon events))))
      (emacsvox--advice-empv-pause-after)
      (emacsvox--advice-empv-toggle-after))
    (should (equal (nreverse events) '(all button)))))

(ert-deftest emacsvox-empv-search-feedback-identifies-the-query ()
  "Announce the query from EMPV's search record with its result count."
  (let ((search (empv--make-yt-search :query "Orchard"))
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push icon events)))
              ((symbol-function 'tts-notify)
               (lambda (text) (push text events))))
      (emacsvox--advice-empv--youtube-tabulated-entries-put-after
       search '(first second)))
    (should (equal (nreverse events) '(scroll "Orchard: 2 results")))))

(ert-deftest emacsvox-empv-play-history-uses-url-argument ()
  "EMPV history advice records the URL passed by native advice."
  (let ((emacsvox-empv-history nil)
        (emacsvox-empv-history-max 4))
    (cl-letf (((symbol-function 'emacsvox-google-result-url-prefix)
               (lambda () "google:"))
              ((symbol-function 'emacsvox-google-canonicalize-result-url)
               (lambda (url) (concat "canonical:" url))))
      (emacsvox--advice-empv-play-before "https://example.test/media"))
    (should
     (equal emacsvox-empv-history '("https://example.test/media")))))

(ert-deftest emacsvox-empv-lyrics-fallback-preserves-override ()
  "The EMPV lyrics override does not call the original function."
  (let ((original-calls 0)
        query)
    (cl-letf (((symbol-function 'emacsvox-websearch-google-lite)
               (lambda (song) (setq query song))))
      (should-not
       (emacsvox--advice-empv--lyrics-on-not-found-around
        (lambda (&rest _) (cl-incf original-calls))
        "Artist Song")))
    (should (= original-calls 0))
    (should (equal query "Artist Song"))))

(ert-deftest emacsvox-empv-copy-reports-the-accepted-link-once ()
  "Read the saved link once, including with EMPV event display on."
  (require 'emacsvox-test-speech)
  (with-temp-buffer
    (empv-youtube-results-mode)
    (let ((inhibit-read-only t) (empv-log-events-to-file nil)
          (emacsvox-speak-messages t)
          (command 'empv-youtube-results-copy-current))
      (insert (propertize "Title" 'empv-youtube-item
                          '((title . "Sample") (videoId . "Reed"))))
      (goto-char (point-min))
      (dolist (show '(t nil))
        (let* ((empv-display-events show)
               (expected "https://youtube.com/watch?v=Reed")
               (out (emacsvox-test--check-copy 'empv command expected)))
          (should (string-search (concat "q {" expected " ") (car out)))
          (should (= 2 (length (split-string (car out) "^q "))))
          (emacsvox-test--check-copy 'empv command nil)
          (let* ((kill-transform-function (lambda (_) "Filtered%20Link"))
                 (out (emacsvox-test--check-copy 'empv command "Filtered%20Link")))
            (should (string-search "Filtered%20Link" (car out)))
            (dolist (text (cons (car out) (cddr out)))
              (should-not (string-search "Reed" text)))))))))

(ert-deftest emacsvox-empv-youtube-receives-original-search-words ()
  "Leave URL encoding to EMPV and preserve the human-readable query."
  (let ((gweb-history nil) term)
    (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "Spring + 日"))
              ((symbol-function 'empv-youtube)
               (lambda (query) (interactive "sQuery: ") (setq term query))))
      (call-interactively #'emacsvox-empv-yt-search)
      (should (equal term "Spring + 日")))))

(ert-deftest emacsvox-empv-calendar-search-uses-the-selected-date ()
  "Check the date before prompting, then preserve the original search terms."
  (require 'calendar)
  (with-temp-buffer
    (let ((major-mode 'calendar-mode) terms)
      (cl-letf (((symbol-function 'calendar-cursor-to-date)
                 (lambda (&optional check _event) (should check) '(2 9 2025)))
                ((symbol-function 'read-from-minibuffer)
                 (lambda (&rest _) (should minibuffer-allow-text-properties) "Spring + 日"))
                ((symbol-function 'empv--youtube)
                 (lambda (term type) (should (eq type 'video)) (push term terms))))
        (call-interactively #'emacsvox-empv-yt-before)
        (call-interactively #'emacsvox-empv-yt-after)
        (should (equal terms '("Spring + 日 after:2025/02/09"
                               "Spring + 日 before:2025/02/09")))))))

(provide 'emacsvox-empv-tests)
;;; emacsvox-empv-tests.el ends here

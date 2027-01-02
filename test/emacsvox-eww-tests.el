;;; emacsvox-eww-tests.el --- EWW advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated EWW advice.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'ert-x)

(let ((module
       (expand-file-name
        "../lisp/integrations/emacsvox-eww.el"
        (file-name-directory (or load-file-name buffer-file-name)))))
  ;; Exercise source even when a compiled integration module exists.
  (load module nil nil))

(ert-deftest emacsvox-eww-keeps-form-inheritance-in-the-browser ()
  "Starting EWW must not change voices or face inheritance in other buffers."
  (let ((saved (default-value 'text-property-default-nonsticky))
        (rules '((personality . t) (test-property . t))))
    (unwind-protect
        (progn
          (set-default 'text-property-default-nonsticky rules)
          (with-temp-buffer
            (dotimes (_ 2)
              (eww-mode)
              (dolist (property '(face field eww-form))
                (should (alist-get property text-property-default-nonsticky)))
              (with-temp-buffer
                (text-mode)
                (insert (propertize "label" 'face 'italic 'personality 'inaudible))
                (insert-and-inherit " word")
                (should-not (get-text-property 7 'personality))
                (should (eq 'italic (get-text-property 7 'face))))
              (should (equal rules (default-value 'text-property-default-nonsticky)))))
          (let ((eww-mode-hook (list (lambda () (error "Stopped during setup")))))
            (with-temp-buffer (should-error (eww-mode))))
          (should (equal rules (default-value 'text-property-default-nonsticky))))
      (set-default 'text-property-default-nonsticky saved))))

(ert-deftest emacsvox-eww-marks-upgrade-preserves-saved-position ()
  "An ordinary save adds the Lisp header and preserves existing marks."
  (ert-with-temp-directory directory
    (let ((emacsvox-eww-marks-file (expand-file-name "eww-marks" directory))
          emacsvox-eww-marks)
      (with-temp-file emacsvox-eww-marks-file
        (insert ";;; Auto-generated.\n\n"
                "(setq emacsvox-eww-marks #s(hash-table test equal data "
                "(\"Chapter\" #s(emacsvox-eww-mark epub \"sample.epub\" 42 \"Chapter\"))))\n"))
      (emacsvox-eww-marks-load)
      (let ((noninteractive nil))
        (emacsvox-eww-marks-save))
      (with-temp-buffer
        (insert-file-contents emacsvox-eww-marks-file)
        (should (eq t (alist-get 'lexical-binding (hack-local-variables-prop-line)))))
      (setq emacsvox-eww-marks nil)
      (let ((mark (gethash "Chapter" (emacsvox-eww-marks-load))))
        (should (equal mark (make-emacsvox-eww-mark
                             :type 'epub :book "sample.epub" :point 42 :name "Chapter")))))))

(defconst emacsvox-test--eww-ui-after-targets
  '(eww-up-url eww-top-url eww-next-url eww-previous-url
    eww-back-url eww-forward-url eww-list-histories eww-history-browse
    eww eww-open-in-new-buffer eww-reload eww-open-file
    eww-add-bookmark eww-beginning-of-text eww-end-of-text
    eww-bookmark-browse eww-bookmark-yank
    eww-list-bookmarks eww-next-bookmark eww-previous-bookmark
    eww-submit
    shr-next-link shr-previous-link
    eww-list-buffers
    eww-buffer-show-next eww-buffer-show-previous
    eww-restore-history)
  "EWW navigation and UI targets expected to use direct native advice.")

(ert-deftest emacsvox-eww-ui-advice-is-directly-registered ()
  "EWW navigation and UI advice uses native advice directly."
  (should (advice-member-p #'emacsvox--advice-eww-buffer-kill-around 'eww-buffer-kill))
  (should (advice-member-p #'emacsvox--advice-eww-bookmark-kill-around 'eww-bookmark-kill))
  (should (advice-member-p #'emacsvox--advice-eww-toggle-checkbox-around 'eww-toggle-checkbox))
  (should (advice-member-p #'emacsvox--advice-eww-change-select-around 'eww-change-select))
  (should (advice-member-p #'emacsvox--advice-eww-buffer-select-around 'eww-buffer-select))
  (should (advice-member-p #'emacsvox-eww--preview-after-close 'eww-buffer-show))
  (dolist (target emacsvox-test--eww-ui-after-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (should (fboundp target))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-eww-does-not-create-obsolete-quit-command ()
  "Loading the integration does not recreate removed `eww-quit'."
  (should-not (fboundp 'eww-quit)))

(ert-deftest emacsvox-eww-password-source-preserves-adjacent-text ()
  "Drop the password and its form properties even in a partial reading."
  (with-temp-buffer
    (insert (propertize "User " 'display "Label"))
    (eww-form-text '(input ((type . "text") (value . "Alex") (size . "4"))))
    (let ((start (point)))
      (eww-form-text '(input ((type . "password") (value . "démox") (size . "5"))))
      (insert "Next")
      (let ((full (emacsvox-aural-source-substring (point-min) (point-max)))
            (part (emacsvox-aural-source-substring (+ start 2) (point-min))))
        (should (equal full "User Alex ***** Next"))
        (should (equal part "User Alex **"))
        (should (equal (get-text-property 0 'display full) "Label"))
        (dolist (copy (list full part))
          (should-not (get-text-property (1- start) 'eww-form copy))
          (should-not (get-text-property (1- start) 'field copy))))
      (should (equal (buffer-string) "User Alex démox Next"))
      (should (equal (plist-get (get-text-property start 'eww-form) :value)
                     "démox")))))

(ert-deftest emacsvox-eww-password-legacy-speech-without-source-positions ()
  "Protect EWW strings even when a legacy caller sends a raw field copy."
  (with-temp-buffer
    (eww-form-text '(input ((type . "password") (value . "demox") (size . "5"))))
    (let* ((raw (buffer-substring (point-min) (+ 5 (point-min))))
           (prepared (emacsvox-aural-prepare-text raw)))
      (should (equal prepared "hidden password"))
      (should-not (get-text-property 0 'eww-form prepared))
      (should (equal raw "demox")))))

(ert-deftest emacsvox-eww-password-readers-protect-speech-and-history ()
  "Reading a password field sends only safe text to speech and Recent Feedback."
  (with-temp-buffer
    (insert "Label ")
    (let ((start (point)))
      (eww-form-text '(input ((type . "password") (value . "demox") (size . "12"))))
      (put-text-property start (+ start 5) 'display "*****")
      (goto-char (+ start 2)))
    (dolist (reader '(emacsvox-speak-line emacsvox-speak-field
                      emacsvox-speak-word emacsvox-speak-spell-current-word
                      emacsvox-speak-buffer))
      (let ((emacsvox-aural-presentation-history nil)
            (emacsvox-aural-presentation-history-limit 10)
            (emacsvox-use-icons nil)
            queued)
        (cl-letf (((symbol-function 'tts-stop) #'ignore)
                  ((symbol-function 'tts-speak)
                   (lambda (text)
                     (let ((prepared (if (emacsvox-aural-prepared-text-p text)
                                         text
                                       (emacsvox-aural-prepare-text text))))
                       (with-temp-buffer
                         (insert prepared)
                         (tts-audio-format (point-min) (point-max))))))
                  ((symbol-function 'tts-voice-reset-code) (lambda () "RESET"))
                  ((symbol-function 'tts--protocol-queue-code) #'ignore)
                  ((symbol-function 'tts--protocol-silence) #'ignore)
                  ((symbol-function 'tts--protocol-queue-text)
                   (lambda (text) (push text queued))))
          (funcall reader))
        (let ((speech (apply #'concat (nreverse queued))))
          (should (string-search "hidden password" speech))
          (should-not (string-search "demox" speech))
          (when (memq reader '(emacsvox-speak-line emacsvox-speak-buffer))
            (should (string-search "Label" speech))))
        (let ((history
               (mapconcat
                (lambda (record)
                  (mapconcat #'cadr (emacsvox-aural-presentation-record-runs record)))
                emacsvox-aural-presentation-history)))
          (should (string-search "hidden password" history))
          (should-not (string-search "demox" history)))))))

(ert-deftest emacsvox-eww-password-edits-before-display-update ()
  "Guard typed and explicitly inserted characters before EWW masks them."
  (require 'emacsvox-advice)
  (with-temp-buffer
    (eww-form-text '(input ((type . "password") (size . "12"))))
    (goto-char (point-min))
    (let ((emacsvox-character-echo t)
          (last-command-event ?x)
          (post-self-insert-hook '(emacsvox-post-self-insert-hook))
          speech)
      (cl-letf (((symbol-function 'tts-letter) (lambda (s) (push s speech)))
                ((symbol-function 'tts-speak) (lambda (s) (push s speech)))
                ((symbol-function 'tts-stop) #'ignore))
        (let ((noninteractive nil)) (self-insert-command 1))
        (should-not (get-text-property (point-min) 'display))
        (emacsvox-speak-preceding-char)
        (let ((ems--interactive-fn-name 'insert-char))
          (insert-char ?q 1))
        (should (equal speech '("dot" "dot" "dot")))))))

(ert-deftest emacsvox-eww-password-paste-before-display-update ()
  "Protect a paste whether point ends up before or after the inserted text."
  (require 'emacsvox-advice)
  (dolist (prefix '(nil (4)))
    (with-temp-buffer
      (eww-form-text '(input ((type . "password") (size . "12"))))
      (goto-char (point-min))
      (let* ((kill-ring (list "demox"))
             (kill-ring-yank-pointer kill-ring)
             (interprogram-paste-function nil)
             (current-prefix-arg prefix)
             (ems--interactive-fn-name 'yank)
             speech)
        (cl-letf (((symbol-function 'emacsvox-icon) #'ignore)
                  ((symbol-function 'tts-speak)
                   (lambda (text) (push (substring-no-properties text) speech))))
          (call-interactively #'yank))
        (should (string-prefix-p "demox" (buffer-string)))
        (should (equal speech '("dot")))))))

(ert-deftest emacsvox-eww-password-fill-before-display-update ()
  "Follow the destination field's display and redact a saved password."
  (dolist (case '(("password" ?p "demox" "hidden password")
                  ("text" ?p "demox" "demox")
                  ("password" ?u "Alex" "hidden password")
                  ("text" ?u "Alex" "Alex")))
    (pcase-let ((`(,type ,key ,value ,expected) case))
      (with-temp-buffer
        (let ((major-mode 'eww-mode) speech)
          (eww-form-text `(input ((type . ,type) (size . "12"))))
          (goto-char (point-min))
          (cl-letf (((symbol-function 'eww-current-url)
                     (lambda () "https://example.invalid/"))
                    ((symbol-function 'read-char) (lambda (&rest _) key))
                    ((symbol-function 'url-user-for-url) (lambda (_) "Alex"))
                    ((symbol-function 'url-password-for-url) (lambda (_) "demox"))
                    ((symbol-function 'tts-speak)
                     (lambda (text) (push (string-trim text) speech))))
            (emacsvox-eww-fillin-field))
          (should (string-prefix-p value (buffer-string)))
          (should (equal speech (list expected)))
          (when (eq key ?p)
            (should-not (string-search value (emacsvox-aural--history-string (car speech))))))))))

(ert-deftest emacsvox-eww-rendered-headings-use-palette-levels ()
  (with-temp-buffer
    (let ((shr-width 80) (shr-use-fonts nil))
      (shr-insert-document '(div nil (h1 nil "First") (h6 nil "Sixth") (p nil "Body")
                                 (a ((href . "https://example.org")) "Website"))))
    (let ((prepared (emacsvox-aural-prepare-text
                     (emacsvox-aural-source-substring (point-min) (point-max))
                     nil '(:voice-lock-enabled t))))
      (dolist (expect '(("First" heading-1) ("Sixth" heading-6) ("Body" default) ("Website" link)))
        (let* ((pos (string-match (car expect) prepared))
               (plan (emacsvox-aural-concrete-plan-at pos prepared)))
          (should (eq (cadr expect) (emacsvox-aural-concrete-content-voice-request
                                    (emacsvox-aural-concrete-plan-content plan)))))))))

(ert-deftest emacsvox-eww-renderers-are-buffer-local ()
  "EWW renderers do not change links rendered by other SHR clients."
  (should
   (memq #'emacsvox-eww--setup-renderers eww-mode-hook))
  (should-not
   (eq (default-value 'shr-external-rendering-functions)
       emacsvox-eww-filter-renderers))
  (let ((default-renderers
         (default-value 'shr-external-rendering-functions)))
    (with-temp-buffer
      (emacsvox-eww--setup-renderers)
      (should
       (local-variable-p 'shr-external-rendering-functions))
      (should
       (eq shr-external-rendering-functions
           emacsvox-eww-filter-renderers)))
    (should
     (eq (default-value 'shr-external-rendering-functions)
         default-renderers))))

(ert-deftest emacsvox-eww-autospeak-uses-automatic-punctuation-policy ()
  "EWW autospeak applies prose policy without creating an override."
  (let (post-action)
    (cl-letf (((symbol-function 'add-hook)
               (lambda (hook function &rest _)
                 (when (eq hook 'emacsvox-eww-post-hook)
                   (setq post-action function)))))
      (emacsvox-eww-autospeak))
    (should post-action)
    (with-temp-buffer
      (setq major-mode 'eww-mode)
      (let ((tts-speaker-process nil))
        (funcall post-action)
        (should (eq tts-punctuation-mode 'some))
        (should-not tts-punctuation-mode-override)))))

(ert-deftest emacsvox-eww-autospeak-keeps-the-layout-and-follows-focus ()
  "Read the first screen in place.  A late page cannot interrupt another window."
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let* ((other (split-window-below))
             (page (current-buffer))
             (major-mode 'eww-mode)
             (tts-speaker-process nil)
             (emacsvox-we-xpath-filter nil)
             heard)
        (insert "First line\n")
        (dotimes (_ (frame-height)) (insert "Middle\n"))
        (insert "Last line")
        (goto-char (point-min))
        (cl-letf (((symbol-function 'emacsvox-aural--submit-passage)
                   (lambda (text icon) (push (list text icon) heard))))
          (emacsvox-eww--read-first-window)
          (should (window-live-p other))
          (should (eq (window-buffer) page))
          (should (= (point) (point-min)))
          (should (eq (cadar heard) 'scroll))
          (should (string-search "First line" (caar heard)))
          (should-not (string-search "Last line" (caar heard)))
          (set-window-buffer other (get-buffer-create "*scratch*"))
          (select-window other)
          (with-current-buffer page (emacsvox-eww--read-first-window))
          (should (length= heard 1)))))))

(ert-deftest emacsvox-eww-url-navigation-feedback-is-target-aware ()
  "Only matching EWW URL navigation cues and speaks the header."
  (let ((ems--interactive-fn-name 'eww-forward-url)
        events)
    (cl-letf (((symbol-function 'emacsvox-speak-header-line)
               (lambda () (push emacsvox-speak--header-leading-icon events))))
      (emacsvox--advice-eww-back-url-after)
      (should-not events)
      (emacsvox--advice-eww-forward-url-after))
    (should (equal events '(open-object)))))

(defun emacsvox-test--eww-run-shell-command (command)
  "Run COMMAND locally and return its output, failing on a nonzero exit."
  (with-temp-buffer
    (should
     (zerop (call-process shell-file-name nil t nil
                          shell-command-switch command)))
    (buffer-string)))

(ert-deftest emacsvox-eww-shell-url-is-one-literal-argument ()
  "Configured shell syntax works while URL metacharacters remain literal."
  (skip-unless (and (not (eq system-type 'windows-nt))
                    (executable-find "sh")))
  (let ((shell-file-name (executable-find "sh"))
        (shell-command-switch "-c")
        (emacsvox-eww-url-shell-commands
         '("printf '%s\\n' 'configured argument'")))
    (dolist (url '("https://example.test/a b?one=1&two=2"
                   "https://example.test/';printf injected;#"
                   "https://example.test/$HOME/$(printf expanded)/`printf expanded`"))
      (dolist (prompt '(nil t))
        (let (output)
          (cl-letf (((symbol-function 'shr-url-at-point)
                     (lambda (&rest _) url))
                    ((symbol-function 'completing-read)
                     (lambda (&rest _) (car emacsvox-eww-url-shell-commands)))
                    ((symbol-function 'async-shell-command)
                     (lambda (command &rest _)
                       (setq output
                             (emacsvox-test--eww-run-shell-command command))))
                    ((symbol-function 'emacsvox-icon) #'ignore))
            (emacsvox-eww-shell-cmd-on-url-at-point prompt))
          (should (equal output (concat "configured argument\n" url "\n"))))))))

(ert-deftest emacsvox-eww-downloader-preserves-paths-and-url ()
  "The downloader receives one literal URL in the selected directory."
  (skip-unless (and (not (eq system-type 'windows-nt))
                    (executable-find "sh")))
  (let* ((shell-file-name (executable-find "sh"))
         (shell-command-switch "-c")
         (root (make-temp-file "emacsvox-eww-download-" t))
         (directory (expand-file-name "downloads with 'quotes';$cash" root))
         (emacsvox-ytdl (expand-file-name "downloader with 'quotes';$cash" root))
         (eww-download-directory (lambda () directory))
         (original-directory default-directory)
         output)
    (unwind-protect
        (progn
          (make-directory directory)
          (with-temp-file emacsvox-ytdl
            (insert "#!/bin/sh\nprintf '%s\\n' \"$PWD\" \"$#\" \"$@\"\n"))
          (set-file-modes emacsvox-ytdl #o700)
          (dolist (url '("https://example.test/a b?one=1&two=2"
                         "https://example.test/';printf injected;#"
                         "https://example.test/$HOME/$(printf expanded)/`printf expanded`"))
            (cl-letf (((symbol-function 'async-shell-command)
                       (lambda (command &rest _)
                         (setq output
                               (emacsvox-test--eww-run-shell-command command)))))
              (emacsvox-eww-yt-dl url))
            (should (equal output (format "%s\n1\n%s\n" directory url)))
            (should (equal default-directory original-directory))))
      (delete-directory root t))))

(ert-deftest emacsvox-eww-open-feedback-is-target-aware ()
  "Only the matching EWW open command emits its cue."
  (let ((ems--interactive-fn-name 'eww-open-file)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push icon events))))
      (emacsvox--advice-eww-after "https://example.test")
      (emacsvox--advice-eww-open-file-after "page.html"))
    (should (equal events '(open-object)))))

(ert-deftest emacsvox-eww-link-navigation-preserves-feedback ()
  "Interactive link movement speaks the link without an earcon."
  (with-temp-buffer
    (insert " " (propertize "link" 'help-echo "Link" 'shr-tab-stop t))
    (goto-char (point-min))
    (let ((ems--interactive-fn-name 'shr-next-link)
          (emacsvox-we-url-executor nil)
          (emacsvox-eww-url-at-point
           (lambda () "https://reddit.com/r/emacs"))
          events)
      (cl-letf (((symbol-function 'emacsvox-icon)
                 (lambda (icon) (push (list 'icon icon) events)))
                ((symbol-function 'emacsvox-speak-region)
                 (lambda (start end)
                   (push (list 'speak-region start end) events))))
        (call-interactively #'shr-next-link))
      (should
       (equal
        (nreverse events)
        '((speak-region 2 6)))))))

(ert-deftest emacsvox-eww-link-navigation-does-not-notify-url ()
  "SHR speaks labels without URL notifications in web and mail buffers."
  (require 'emacsvox-advice)
  (dolist (mode '(eww-mode notmuch-show-mode))
    (with-temp-buffer
      (setq major-mode mode)
      (insert "Before\n")
      (let ((shr-width 80) (shr-use-fonts nil))
        (shr-insert-document
         '(div nil
               (a ((href . "https://example.invalid/reset?key=private")) "Reset password")
               " and "
               (a ((href . "mailto:help@example.invalid")) "Contact support"))))
      (goto-char (point-max))
      (insert "\nAfter\n")
      (goto-char (point-min))
      (let ((emacsvox-speak-messages t)
            (inhibit-message nil)
            (emacsvox-last-message nil)
            (emacsvox-eww-url-at-point #'shr-url-at-point)
            (emacsvox-we-url-executor nil)
            echo notifications labels)
        (cl-letf
            (((symbol-function 'message)
              (lambda (&rest args)
                (emacsvox--message-around
                 (lambda (format &rest values)
                   (setq echo (apply #'format-message format values)))
                 args)))
             ((symbol-function 'current-message) (lambda () echo))
             ((symbol-function 'emacsvox-icon) #'ignore)
             ((symbol-function 'tts-notify)
              (lambda (text &rest _) (push text notifications)))
             ((symbol-function 'emacsvox-aural-submit)
              (lambda (text &rest options)
                (should (eq (plist-get options :lane) 'notification))
                (push text notifications)))
             ((symbol-function 'emacsvox-speak-region)
              (lambda (start end)
                (push (buffer-substring-no-properties start end) labels))))
          (dolist (command '(shr-next-link shr-next-link shr-previous-link))
            (let ((ems--interactive-fn-name command))
              (call-interactively command)))
          (should (equal (nreverse labels)
                         '("Reset password" "Contact support" "Reset password")))
          (setq labels nil)
          (should (equal echo "https://example.invalid/reset?key=private"))
          (should-not notifications)
          ;; Boundary feedback and ordinary messages must remain audible.
          (goto-char (point-max))
          (let ((ems--interactive-fn-name 'shr-next-link))
            (call-interactively #'shr-next-link))
          (should (equal (car notifications) "No next link"))
          (goto-char (point-min))
          (let ((ems--interactive-fn-name 'shr-previous-link))
            (call-interactively #'shr-previous-link))
          (should (equal (car notifications) "No previous link"))
          (should-not labels)
          (message "Unrelated message")
          (should (equal (car notifications) "Unrelated message"))
          (message "%s" "https://example.invalid/explicit")
          (should (equal (car notifications) "https://example.invalid/explicit")))
        (should emacsvox-speak-messages)))))

(ert-deftest emacsvox-eww-link-navigation-keeps-graphical-url-echo ()
  "Real echo-area URL messages stay visible without notification speech."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-advice)
  (save-window-excursion
    (with-temp-buffer
      (setq major-mode 'notmuch-show-mode)
      (switch-to-buffer (current-buffer))
      (insert "Before\n")
      (let ((shr-width 80) (shr-use-fonts nil))
        (shr-insert-document
         '(div nil (a ((href . "https://example.invalid/reset?key=private"))
                      "Reset password"))))
      (goto-char (point-min))
      (redisplay t)
      (let ((emacsvox-speak-messages t)
            (inhibit-message nil)
            (emacsvox-last-message nil)
            (ems--interactive-fn-name 'shr-next-link)
            (emacsvox-eww-url-at-point #'shr-url-at-point)
            (emacsvox-we-url-executor nil)
            notifications label)
        (cl-letf (((symbol-function 'emacsvox-icon) #'ignore)
                  ((symbol-function 'tts-notify)
                   (lambda (text &rest _) (push text notifications)))
                  ((symbol-function 'emacsvox-aural-submit)
                   (lambda (text &rest options)
                     (should (eq (plist-get options :lane) 'notification))
                     (push text notifications)))
                  ((symbol-function 'emacsvox-speak-region)
                   (lambda (start end)
                     (setq label (buffer-substring-no-properties start end)))))
          (call-interactively #'shr-next-link)
          (should (equal label "Reset password"))
          (should (equal (current-message)
                         "https://example.invalid/reset?key=private"))
          (should-not notifications)
          (message "Navigation check complete")
          (should (equal notifications '("Navigation check complete"))))))))

(defun emacsvox-test--eww-with-pages (fn)
  "Run FN with two disposable EWW pages, leaving existing pages alone."
  (require 'emacsvox-test-speech)
  (when (or (get-buffer "*eww buffers*")
            (match-buffers (lambda (buf) (with-current-buffer buf (derived-mode-p 'eww-mode)))))
    (ert-skip "This check needs an empty EWW buffer list"))
  (save-window-excursion
    (let ((pages nil) (emacsvox-speak-messages nil))
      (unwind-protect
          (progn
            (dolist (title (list "Apples" (concat "Red " (propertize "Pears" 'secret t))))
              (let ((buf (generate-new-buffer "*sample web page*")))
                (push buf pages)
                (with-current-buffer buf
                  (eww-mode)
                  (setq-local eww-data (list :title title :url "https://example.invalid/")))))
            (switch-to-buffer (car pages))
            (funcall fn pages))
        (dolist (buf (cons (get-buffer "*eww buffers*") pages))
          (when (buffer-live-p buf)
            (with-current-buffer buf (kill-local-variable 'kill-buffer-query-functions))
            (kill-buffer buf)))))))

(ert-deftest emacsvox-eww-buffer-select-feedback-preserves-order ()
  "Present the selected title between the existing cues in one announcement."
  (emacsvox-test--eww-with-pages
   (lambda (pages)
     (let ((start (emacsvox-test--command-output 'eww-list-buffers)))
       (should (eq major-mode 'eww-buffers-mode))
       (should (string-search "open-object" (car start)))
       (should (string-search (if (looking-at "Red") "Pears" "Apples") (car start))))
     (dolist (cmd '(eww-buffer-show-next eww-buffer-show-previous))
       (let ((out (emacsvox-test--command-output cmd)))
         (should (= 1 (length (cadr out))))
         (should (string-search "select-object" (car out)))
         (if (looking-at "Red")
             (emacsvox-test--check-live-only out "Pears")
           (should (string-search "Apples" (car out))))))
     (goto-char (point-min))
     (search-forward "Pears")
     (let* ((out (emacsvox-test--command-output 'eww-buffer-select))
            (wire (car out)))
       (should (eq (window-buffer) (car pages)))
       (should (= 1 (length (cadr out))))
       (emacsvox-test--check-live-only out "Pears")
       (should (< (string-search "select-object" wire) (string-search "Pears" wire)
                  (string-search "open-object" wire)))
       (should-not (string-search "\ns\n" wire (string-search "select-object" wire)))))))

(ert-deftest emacsvox-eww-buffer-close-keeps-refused-rows-and-ends-cleanly ()
  "Leave the selected row intact on refusal and handle closing the last page."
  (emacsvox-test--eww-with-pages
   (lambda (pages)
     (emacsvox-test--command-output 'eww-list-buffers)
     (goto-char (point-min))
     (search-forward "Apples")
     (beginning-of-line)
     (let ((before (buffer-string)) (position (point)))
       (with-current-buffer (cadr pages)
         (setq-local kill-buffer-query-functions (list (lambda () nil))))
       (should-not (cadr (emacsvox-test--command-output 'eww-buffer-kill)))
       (should (buffer-live-p (cadr pages)))
       (should (equal before (buffer-string)))
       (should (= position (point)))
       (with-current-buffer (cadr pages) (kill-local-variable 'kill-buffer-query-functions)))
     (let ((out (emacsvox-test--command-output 'eww-buffer-kill)))
       (should-not (buffer-live-p (cadr pages)))
       (should (string-search "close-object" (car out)))
       (emacsvox-test--check-live-only out "Pears"))
     (let ((out (emacsvox-test--command-output 'eww-buffer-kill)))
       (should-not (buffer-live-p (car pages)))
       (should (string-search "close-object" (car out)))
       (should (string-search "No EWW buffers" (car out)))
       (should (= (point-min) (point-max)))))))

(defconst emacsvox-test--eww-url-around-advice
  '((eww-follow-link
     emacsvox--advice-eww-follow-link-around)
    (shr-copy-url
     emacsvox--advice-shr-copy-url-around)
    (shr-maybe-probe-and-copy-url
     emacsvox--advice-shr-maybe-probe-and-copy-url-around)
    (eww-browse-with-external-browser
     emacsvox--advice-eww-browse-with-external-browser-around))
  "EWW URL functions expected to use direct native around advice.")

(ert-deftest emacsvox-eww-url-advice-is-directly-registered ()
  "EWW URL and media advice uses native advice directly."
  (dolist (entry emacsvox-test--eww-url-around-advice)
    (pcase-let ((`(,target ,function) entry))
      (should (fboundp function))
      (should (advice-member-p function target))))
  (should
   (advice-member-p
    #'emacsvox--advice-url-http-user-agent-string-filter-return
    'url-http-user-agent-string))
  (dolist (target
           '(url-retrieve-internal url-truncate-url-for-viewing eww))
    (should
     (advice-member-p
      #'emacsvox--advice-google-url-filter-args target))))

(ert-deftest emacsvox-eww-user-agent-filter-reflects-masquerade ()
  "The user-agent result filter selects the configured identity."
  (let ((emacsvox-eww-masquerade t)
        (emacsvox-eww-masquerade-as "User-Agent: Test\r\n"))
    (should
     (equal
      (emacsvox--advice-url-http-user-agent-string-filter-return
       "ignored")
      "User-Agent: Test\r\n")))
  (let ((emacsvox-eww-masquerade nil))
    (should
     (equal
      (emacsvox--advice-url-http-user-agent-string-filter-return
       "ignored")
      "User-Agent: URL/Emacs \r\n"))))

(ert-deftest emacsvox-eww-google-url-filter-replaces-only-first-argument ()
  "Google result canonicalisation preserves all non-URL arguments."
  (let ((arguments
         '("https://google.test/result?id=1" callback (state) t)))
    (cl-letf (((symbol-function 'emacsvox-google-result-url-prefix)
               (lambda () "https://google.test/result"))
              ((symbol-function
                'emacsvox-google-canonicalize-result-url)
               (lambda (url) (concat "canonical:" url))))
      (should
       (equal
        (emacsvox--advice-google-url-filter-args arguments)
        '("canonical:https://google.test/result?id=1"
          callback (state) t)))))
  (let ((arguments '("https://example.test/" callback)))
    (cl-letf (((symbol-function 'emacsvox-google-result-url-prefix)
               (lambda () "https://google.test/result")))
      (should
       (eq
        (emacsvox--advice-google-url-filter-args arguments)
        arguments)))))

(ert-deftest emacsvox-eww-copy-url-saves-one-destination ()
  "Check real link and image copies, including an encoded Google result."
  (require 'emacsvox-test-speech)
  (with-temp-buffer
    (let ((link "https://example.test/Link")
          (image "https://example.test/Image")
          (wrapper (concat "https://www.google.com/url?q="
                           "https%3A%2F%2Fexample.test%2FLink&sa=test"))
          (emacsvox-speak-messages t))
      (insert (propertize "Choice" 'shr-url wrapper 'image-url image))
      (goto-char (point-min))
      (dolist (command '(shr-copy-url shr-maybe-probe-and-copy-url))
        (let ((out (emacsvox-test--check-copy 'eww command link)))
          (should (string-search link (car out)))
          (dolist (text (cons (car out) (cddr out)))
            (should-not (string-search "google.com" text))))
        (let ((out (emacsvox-test--check-copy 'eww command image '(4))))
          (should (string-search image (car out))))
        (emacsvox-test--check-copy 'eww command nil)))))

(ert-deftest emacsvox-eww-copy-uses-the-complete-utf8-destination ()
  "Read and copy the same result, including marked terms and target parameters."
  (require 'emacsvox-test-speech)
  (with-temp-buffer
    (let* ((target (concat "https://example.invalid/" (propertize "Pears" 'secret t)
                           "/日本語?fruit=1&name=Bob+Lee#tree"))
           (wrapper (concat (emacsvox-google-result-url-prefix)
                            (g--encode-parts target #'url-hexify-string) "&source=web"))
           (emacsvox-speak-messages t))
      (insert (propertize "Choice" 'shr-url wrapper))
      (goto-char (point-min))
      (should (equal target (funcall emacsvox-eww-url-at-point)))
      (dolist (command '(shr-copy-url shr-maybe-probe-and-copy-url))
        (let ((out (emacsvox-test--check-copy 'eww command (url-encode-url target))))
          (emacsvox-test--check-live-only out "Pears")
          (should-not (string-search "source=web" (car out))))))))

(ert-deftest emacsvox-eww-copy-without-a-link-leaves-the-kill-ring-alone ()
  "Keep the original explanation without revisiting a previous Google result."
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let* ((old (concat "https://www.google.com/url?q="
                          "https%3A%2F%2Fexample.test%2FBefore&sa=test"))
             (interprogram-paste-function (lambda () (ert-fail "Unexpected read")))
             (interprogram-cut-function (lambda (_) (ert-fail "Unexpected write"))))
        (dolist (command '(shr-copy-url shr-maybe-probe-and-copy-url))
          (dolist (speak '(nil t))
            (let* ((kill-ring (and speak (list old)))
                   (kill-ring-yank-pointer kill-ring)
                   (emacsvox-last-message nil) (emacsvox-speak-messages speak)
                   (inhibit-message nil)
                   (out (emacsvox-test--command-output command)))
              (should (equal kill-ring (and speak (list old))))
              (should-not (string-match-p "mark-object\\|delete-object\\|Before"
                                          (car out)))
              (cond ((not speak) (should-not (cadr out)))
                    ((not noninteractive)
                     (should (string-search "No URL under point" (car out))))))))))))

(ert-deftest emacsvox-eww-repeated-copy-follows-the-original-link ()
  "Simulate a delayed redirect while on, within or away from the first link."
  (require 'emacsvox-test-speech)
  (dolist (case '(same within other none declined))
    (ert-info ((symbol-name case))
      (save-window-excursion
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (let* ((url "https://example.test/start")
                 (target "https://example.test/end")
                 (kill-ring (list url)) (kill-ring-yank-pointer kill-ring)
                 (save-interprogram-paste-before-kill nil)
                 (kill-transform-function (and (eq case 'declined) #'ignore))
                 (interprogram-paste-function (lambda () (ert-fail "Unexpected read")))
                 callback writes
                 (interprogram-cut-function (lambda (text) (push text writes))))
            (insert (propertize "First" 'shr-url url) " "
                    (propertize "Second" 'shr-url url))
            (goto-char 1)
            (cl-letf (((symbol-function 'url-retrieve)
                       (lambda (source function &rest _)
                         (should (equal source url))
                         (setq callback function))))
              (should-not
               (cadr (emacsvox-test--command-output 'shr-maybe-probe-and-copy-url))))
            (should (functionp callback))
            (should-not writes)
            (pcase case ('within (goto-char 3)) ('other (goto-char 7)))
            (let* ((out (emacsvox-test--command-output
                         (lambda ()
                           (interactive)
                           (with-temp-buffer
                             (funcall callback
                                      (unless (eq case 'none)
                                        (list :redirect target)))))))
                   (wire (car out)) (plans (cadr out)))
              (should (equal writes (unless (memq case '(none declined))
                                      (list target))))
              (should (equal kill-ring (append writes (list url))))
              (cond
               ((memq case '(none other))
                (should-not plans)
                (should-not (string-match-p "^[aqpt] " wire)))
               (t
                (should (= 1 (length plans)))
                (should (string-search (if (eq case 'declined) "Nothing copied" target)
                                       wire))
                (should (eq (not (string-search "mark-object" wire))
                            (eq case 'declined))))))))))))

(ert-deftest emacsvox-eww-follow-link-can-use-custom-executor ()
  "Interactive custom link execution skips the original and returns its value."
  (with-temp-buffer
    (insert (propertize "link" 'shr-url "https://example.test/"))
    (goto-char (point-min))
    (let* ((ems--interactive-fn-name 'eww-follow-link)
           (emacsvox-eww-masquerade nil)
           (calls 0)
           observed
           events
           (emacsvox-we-url-executor
            (lambda (url)
              (setq observed (list url emacsvox-eww-masquerade))
              'executed)))
      (cl-letf (((symbol-function 'emacsvox-icon)
                 (lambda (icon) (push (list 'icon icon) events)))
                ((symbol-function 'y-or-n-p)
                 (lambda (&rest _) t)))
        (should
         (eq
          (emacsvox--advice-eww-follow-link-around
           (lambda (&rest _)
             (cl-incf calls)
             'followed))
          'executed)))
      (should (= calls 0))
      (should (equal observed '("https://example.test/" t)))
      (should (equal events '((icon button)))))))

(ert-deftest emacsvox-eww-media-dispatch-selects-player-or-original ()
  "External browsing sends media to the player and other URLs onward."
  (let ((emacsvox-media-extensions "\\.mp3\\'")
        (calls 0)
        events)
    (cl-letf (((symbol-function 'emacsvox-m-player)
               (lambda (url)
                 (push (list 'player url) events)
                 'played)))
      (should
       (eq
        (emacsvox--advice-eww-browse-with-external-browser-around
         (lambda (&rest _)
           (cl-incf calls)
           'browsed)
         "https://example.test/audio.MP3")
        'played))
      (should
       (eq
        (emacsvox--advice-eww-browse-with-external-browser-around
         (lambda (url)
           (cl-incf calls)
           (push (list 'browser url) events)
           'browsed)
         "https://example.test/page")
        'browsed)))
    (should (= calls 1))
    (should
     (equal
      (nreverse events)
      '((player "https://example.test/audio.MP3")
        (browser "https://example.test/page"))))))

(defconst emacsvox-test--eww-shr-tags
  '(h1 h2 h3 h4 h5 h6 div math
    ul ol dl li dt dd p pre blockquote
    a b i em span table)
  "SHR renderers expected to receive Emacsvox tag-property advice.")

(ert-deftest emacsvox-eww-shr-advice-is-directly-registered ()
  "SHR tag and DOM property advice uses native advice directly."
  (dolist (tag emacsvox-test--eww-shr-tags)
    (let* ((target (intern (format "shr-tag-%s" tag)))
           (function
            (intern (format "emacsvox--advice-%s-around" target))))
      (should (fboundp target))
      (should (fboundp function))
      (should (advice-member-p function target))))
  (dolist (entry
           '((shr-tag-table-1
              emacsvox--advice-shr-tag-table-1-around)
             (shr-tag-div
              emacsvox--advice-shr-tag-div-dom-around)))
    (pcase-let ((`(,target ,function) entry))
      (should (fboundp function))
      (should (advice-member-p function target))))
  (should-not (fboundp 'shr-tag-form))
  (should-not (fboundp 'shr-tag-it)))

(ert-deftest emacsvox-eww-shr-heading-advice-calls-original-once ()
  "Heading rendering preserves its result and adds navigation properties."
  (with-temp-buffer
    (let ((calls 0)
          (dom '(h1 nil "Heading")))
      (should
       (eq
        (emacsvox--advice-shr-tag-h1-around
         (lambda (argument)
           (cl-incf calls)
           (should (eq argument dom))
           (insert "Heading\n")
           'rendered)
         dom)
        'rendered))
      (should (= calls 1))
      (should (eq (get-text-property 1 'h1) 'shr-tag))
      (should (eq (get-text-property 1 'h) 'shr-tag))
      (should-not (get-text-property 8 'h1)))))

(ert-deftest emacsvox-eww-table-keys-follow-displayed-cells ()
  (dolist (heading '(th td))
    (with-temp-buffer
      (eww-mode)
      (let ((inhibit-read-only t) (shr-use-fonts (display-graphic-p)) (shr-width 45)
            speech options)
        (insert "Before the table\n")
        (shr-insert-document
         (list 'table nil (list 'tr nil (list heading nil "Name") (list heading nil "Role"))
               '(tr nil (td nil "Alice") (td nil "Engineer"))
               '(tr nil (td nil "Bob") (td nil "Writer"))))
        (goto-char (point-min)) (search-forward "Engineer") (backward-char)
        (cl-letf (((symbol-function 'tts-speak) (lambda (text) (setq speech text)))
                  ((symbol-function 'emacsvox-aural-submit)
                   (lambda (text &rest args) (setq speech text options args)))
                  ((symbol-function 'emacsvox-icon) #'ignore))
          (call-interactively (key-binding (kbd "M-.")))
          (should (equal speech "Engineer"))
          (should (eq (plist-get options :module) 'eww))
          (should (eq (plist-get options :occasion) 'inspection))
          (should (equal (plist-get options :facts) '(:role field :field-kind table-cell)))
          (should-not (plist-get options :compatibility-actions))
          (call-interactively (key-binding (kbd "M-<down>")))
          (should (equal speech "Writer"))
          (should (eq (plist-get options :occasion) 'navigation))
          (should (equal (mapcar #'emacsvox-aural-compatibility-action-value
                                 (plist-get options :compatibility-actions))
                         '(large-movement)))
          (should (equal (plist-get (emacsvox-shr--table-snapshot) :data) "Writer"))
          (should-error (emacsvox-eww-table-next-row) :type 'user-error)
          (call-interactively (key-binding (kbd "C-M-<down>")))
          (should (equal speech "Last row of table."))
          (let ((current-prefix-arg 20))
            (call-interactively (key-binding (kbd "C-M-<up>"))))
          (should (equal speech "Role"))
          (should (eq (plist-get options :occasion) 'navigation))
          (should (eq (plist-get (plist-get options :facts) :field-kind)
                      (if (eq heading 'th) 'column-header 'table-cell)))
          (call-interactively (key-binding (kbd "C-M-<up>")))
          (should (equal speech "First row of table."))
          (save-excursion
            (goto-char (point-min))
            (dolist (key '("C-M-<up>" "C-M-<down>"))
              (should (eq (key-binding (kbd key)) (global-key-binding (kbd key))))))
          (emacsvox-eww-table-previous-cell t)
          (should (equal speech "Name"))
          (emacsvox-eww-table-next-cell t)
          (should (equal speech "Writer"))
          (emacsvox-eww-table-speak-dimensions)
          (should (equal speech "Table with 3 rows and 6 cells"))
          (setq-local eww-data '(:title "EWW table fixture"))
          (save-window-excursion
            (call-interactively (key-binding (kbd "C-t")))
            (unwind-protect
                (let ((cell (emacsvox-table-ui--snapshot)))
                  (should (equal (plist-get cell :rows)
                                 '(("Name" "Role") ("Alice" "Engineer") ("Bob" "Writer"))))
                  (should (eq (plist-get cell :column-titles-p) (eq heading 'th)))
                  (should (equal (emacsvox-table-reader--dimensions-speech cell)
                                 (if (eq heading 'th) "Table, 2 data rows, 2 columns."
                                   "Table, 3 rows, 2 columns."))))
              (kill-buffer (current-buffer)))))))))

(ert-deftest emacsvox-eww-table-data-respects-an-open-draft ()
  "A page title cannot choose an unrelated draft as a table view."
  (save-window-excursion
    (with-temp-buffer
      (eww-mode)
      (switch-to-buffer (current-buffer))
      (let* ((name (generate-new-buffer-name "Table: Orchard"))
             (draft (get-buffer-create name))
             (eww-data (list :title (string-remove-prefix "Table: " name)))
             (inhibit-read-only t)
             view)
        (unwind-protect
            (progn
              (with-current-buffer draft (insert "Draft"))
              (shr-insert-document
               '(table nil (tr nil (th nil "Fruit") (th nil "Colour"))
                       (tr nil (td nil "Apples") (td nil "Red"))))
              (goto-char (point-min))
              (search-forward "Apples")
              (backward-char)
              (call-interactively #'emacsvox-eww-table-data)
              (setq view (current-buffer))
              (should-not (eq view draft))
              (should (eq major-mode 'emacsvox-table-mode))
              (should (string-search "Apples" (buffer-string)))
              (with-current-buffer draft
                (should (buffer-modified-p))
                (should (equal (buffer-string) "Draft"))))
          (when (buffer-live-p view) (kill-buffer view))
          (when (buffer-live-p draft) (kill-buffer draft)))))))

(ert-deftest emacsvox-eww-shr-table-advice-calls-original-once ()
  "Table rendering preserves its result and caches the table DOM once."
  (with-temp-buffer
    (let ((calls 0)
          (dom '(table nil (tr nil (td nil "Cell")))))
      (should
       (eq
        (emacsvox--advice-shr-tag-table-1-around
         (lambda (argument)
           (cl-incf calls)
           (should (eq argument dom))
           (insert "Cell")
           'table-rendered)
         dom)
        'table-rendered))
      (should (= calls 1))
      (should (eq (get-text-property 1 'table-dom) dom))
      (should (eq (get-text-property 1 'auditory-icon) 'html-table))
      (should (= (get-text-property 1 'table-start) 1))
      (should (= (get-text-property 1 'table-end) 4)))))

(ert-deftest emacsvox-eww-shr-div-advice-calls-original-once ()
  "Div rendering preserves its result and caches the div DOM once."
  (with-temp-buffer
    (let ((calls 0)
          (dom '(div ((class . "content")) "Text")))
      (should
       (eq
        (emacsvox--advice-shr-tag-div-dom-around
         (lambda (argument)
           (cl-incf calls)
           (should (eq argument dom))
           (insert "Text")
           'div-rendered)
         dom)
        'div-rendered))
      (should (= calls 1))
      (should (eq (get-text-property 1 'eww-dom) dom)))))

(defconst emacsvox-test--eww-lifecycle-advice
  '((eww-reload :around emacsvox--advice-eww-reload-around)
    (eww-display-html :before
     emacsvox--advice-eww-display-html-before)
    (eww-readable :around emacsvox--advice-eww-readable-around)
    (eww-display-image :around
     emacsvox--advice-eww-display-image-around))
  "Remaining EWW lifecycle advice and its native placement.")

(ert-deftest emacsvox-eww-lifecycle-advice-is-directly-registered ()
  "EWW lifecycle advice uses native advice directly."
  (dolist (entry emacsvox-test--eww-lifecycle-advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-eww-reload-calls-default-original-once ()
  "Ordinary EWW reload preserves one original call and its result."
  (let ((emacsvox-eww-post-hook nil)
        (emacsvox-eww-feed nil)
        (emacsvox-eww-url-template nil)
        (calls 0)
        events)
    (cl-letf (((symbol-function 'eww-current-url)
               (lambda () "https://example.test/"))
              ((symbol-function 'emacsvox-icon)
               (lambda (icon) (push icon events))))
      (should
       (eq
        (emacsvox--advice-eww-reload-around
         (lambda (&rest arguments)
           (cl-incf calls)
           (push (cons 'original arguments) events)
           'reloaded)
         t 'encode)
        'reloaded)))
    (should (= calls 1))
    (should (equal (nreverse events) '((original t encode) eww-page)))))

(ert-deftest emacsvox-eww-reload-preserves-explicit-punctuation ()
  "Feed reload carries an explicit punctuation override to its new buffer."
  (let ((emacsvox-eww-feed t)
        (emacsvox-eww-style 'feed-style)
        (emacsvox-eww-url-template nil)
        (tts-speech-rate 180)
        (tts-punctuation-mode-override 'none)
        restore-action)
    (cl-letf
        (((symbol-function 'eww-current-url)
          (lambda () "https://example.test/feed"))
         ((symbol-function 'kill-buffer) #'ignore)
         ((symbol-function 'emacsvox-feeds-feed-display) #'ignore)
         ((symbol-function 'add-hook)
          (lambda (hook function &rest _)
            (when (and (eq hook 'emacsvox-eww-post-hook)
                       (not (eq function 'emacsvox-eww-post-render-actions)))
              (setq restore-action function)))))
      (emacsvox--advice-eww-reload-around #'ignore))
    (should restore-action)
    (with-temp-buffer
      (setq major-mode 'eww-mode)
      (let ((tts-speaker-process nil)
            restored-rate)
        (cl-letf (((symbol-function 'tts-set-rate)
                   (lambda (rate &rest _) (setq restored-rate rate))))
          (funcall restore-action))
        (should (= restored-rate 180))
        (should (eq tts-punctuation-mode 'none))
        (should (eq tts-punctuation-mode-override 'none))))))

(ert-deftest emacsvox-eww-reload-recomputes-automatic-punctuation ()
  "Reload without an override applies EWW's automatic prose policy."
  (with-temp-buffer
    (setq major-mode 'eww-mode)
    (let ((tts-speaker-process nil))
      (cl-letf (((symbol-function 'tts-set-rate) #'ignore))
        (emacsvox-eww--restore-reading-settings 180 nil))
      (should (eq tts-punctuation-mode 'some))
      (should-not tts-punctuation-mode-override))))

(defun emacsvox-test--eww-output (reader &optional tracked)
  "Run READER with optional TRACKED support and return EWW speech and plans."
  (let* ((speaker (make-pipe-process :name "eww-reading" :noquery t))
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
         (emacsvox--tracked-reading-session nil)
         (emacsvox-aural--pending-deliveries (make-hash-table :test #'equal))
         (emacsvox-aural-presentation-history nil)
         writes plans
         (emacsvox-aural-plan-presented-hook
          (list (lambda (plan) (push plan plans)))))
    (unwind-protect
        (cl-letf (((symbol-function 'tts-voice-reset-code) (lambda () ""))
                  ((symbol-function 'process-send-string)
                   (lambda (target text)
                     (when (eq speaker target) (push text writes)))))
          (process-put speaker tts--tracked-playback-completion-property tracked)
          (funcall reader)
          (emacsvox-aural-flush-pending-deliveries speaker)
          (list (apply #'concat (nreverse writes)) (nreverse plans)))
      (when emacsvox--tracked-reading-session
        (emacsvox--tracked-reading-cancel t))
      (delete-process speaker))))

(ert-deftest emacsvox-eww-page-cue-follows-the-rendered-page ()
  "Cue each reload or untitled page once, keeping the tone with its header."
  (dolist (case '(untitled opening post-hook reload failed titled icons-off))
    (ert-info ((symbol-name case))
      (with-temp-buffer
        (let ((eww-mode-hook nil)) (eww-mode))
        (let* ((eww-data (list :url "https://example.test/news"
                               :title (and (eq case 'titled) "News")))
               (emacsvox-eww-rename-buffer nil)
               (emacsvox-eww-post-hook (when (eq case 'post-hook) (list #'ignore)))
               (emacsvox-eww--opening-page (and (eq case 'opening) (cons eww-data 'open-object)))
               (header-line-format "Page header")
               (wire
                (car
                 (emacsvox-test--eww-output
                  (lambda ()
                    (let ((emacsvox-use-icons (not (eq case 'icons-off))))
                      (pcase case
                        ('failed
                         (should-error
                          (emacsvox--advice-eww-reload-around
                           (lambda () (error "Reload failed"))))
                         (should-not emacsvox-eww--reload-page))
                        ('reload
                         (emacsvox--advice-eww-reload-around #'ignore)
                         (emacsvox-eww-after-render-hook))
                        (_ (emacsvox-eww-after-render-hook))))))))
               (cue (string-search "eww-page.ogg" wire)))
          (should (= (cl-count-if (lambda (line) (string-search "eww-page.ogg" line))
                                  (split-string wire "\n"))
                     (if (memq case '(titled failed icons-off)) 0 1)))
          (when (memq case '(untitled opening))
            (should (< (string-search "s\n" wire) cue (string-search "Page header" wire)))
            (should-not (string-search "s\n" wire cue)))
          (when (eq case 'opening)
            (should (< cue (string-search "open-object" wire) (string-search "item.ogg" wire))))
          (when (eq case 'icons-off) (should (string-search "Page header" wire))))))))

(ert-deftest emacsvox-eww-reading-settings-read-prose-from-point ()
  "The prose preset starts reading at point on either kind of speech server."
  (dolist (tracked '(nil t))
    (with-temp-buffer
      (let ((eww-mode-hook nil)) (eww-mode))
      (let ((inhibit-read-only t))
        (insert "Earlier.\n")
        (save-excursion (insert "Reading here.\nFinal words.\n")))
      (setq-local tts-split-caps tracked)
      (let* ((start (point))
             (result
              (emacsvox-test--eww-output
               (lambda () (call-interactively #'emacsvox-eww-reading-settings))
               tracked))
             (wire (car result)))
        (should (= start (point)))
        (should-not tts-split-caps)
        (should (= tts-speech-rate (+ tts-speech-rate-base (* 3 tts-speech-rate-step))))
        (should (eq tts-punctuation-mode 'some))
        (should (eq tts-punctuation-mode-override 'some))
        (should (string-match-p "Reading here" wire))
        (should-not (string-match-p "Earlier" wire))
        (should (eq (and (string-match-p "tracked_dispatch" wire) t) tracked))
        (unless tracked (should (string-match-p "Final words" wire)))
        (should (eq 'eww (plist-get (emacsvox-aural-concrete-plan-context
                                     (car (cadr result))) :module)))))))

(ert-deftest emacsvox-eww-readable-calls-original-once ()
  "Readable conversion preserves result and emits feedback afterwards."
  (let ((eww-data (list :dom '(html nil "Old")))
        (calls 0)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'emacsvox-speak--buffer)
               (lambda (prefix icon)
                 (push (list 'read prefix icon emacsvox-aural-module) events))))
      (should
       (eq
        (emacsvox--advice-eww-readable-around
         (lambda (&rest arguments)
           (cl-incf calls)
           (plist-put eww-data :dom '(html nil "Article"))
           (push
            (list 'original arguments inhibit-read-only)
            events)
           'readable)
         2)
        'readable)))
    (should (= calls 1))
    (should
     (equal
      (nreverse events)
      '((original (2) t)
        (read nil open-object eww))))))

(ert-deftest emacsvox-eww-display-image-honours-inhibition ()
  "Image display calls once when enabled and is skipped when inhibited."
  (let ((emacsvox-eww-inhibit-images nil)
        (calls 0))
    (should
     (eq
      (emacsvox--advice-eww-display-image-around
       (lambda (buffer)
         (cl-incf calls)
         (should (eq buffer 'image-buffer))
         'displayed)
       'image-buffer)
      'displayed))
    (setq emacsvox-eww-inhibit-images t)
    (should-not
     (emacsvox--advice-eww-display-image-around
      (lambda (&rest _)
        (cl-incf calls))
      'image-buffer))
    (should (= calls 1))))

(ert-deftest emacsvox-eww-dom-filter-matches-nested-text ()
  "DOM filtering searches text nested inside inline elements."
  (let ((dom
         '(html nil
                (body nil
                      (p ((id . "match"))
                         "Read " (strong nil "accessible") " text")
                      (p ((id . "miss")) "Unrelated text"))))
        selected)
    (cl-letf (((symbol-function 'emacsvox-eww-current-dom)
               (lambda () dom))
              ((symbol-function 'eww-current-url)
               (lambda () "https://example.test/"))
              ((symbol-function 'dom-html-from-nodes)
               (lambda (nodes _url)
                 (setq selected nodes)
                 "<html></html>"))
              ((symbol-function 'emacsvox-eww-view-helper) #'ignore)
              ((symbol-function 'emacsvox-icon) #'ignore)
              ((symbol-function 'emacsvox-speak-header-line) #'ignore))
      (eww-view-dom-element-having-text 'p "accessible"))
    (should (= (length selected) 1))
    (should (equal (dom-attr (car selected) 'id) "match"))))

(ert-deftest emacsvox-eww-table-empty-cell-has-field-state-and-one-movement-cue ()
  "Moving to an empty cell submits the cue and spoken blank together."
  (with-temp-buffer
    (eww-mode)
    (let ((inhibit-read-only t) (shr-width 45) submissions)
      (shr-insert-document
       '(table nil (tr nil (th nil "Name") (th nil "Role"))
               (tr nil (td nil "Alice") (td nil "Engineer"))
               (tr nil (td nil "Bob") (td nil ""))))
      (goto-char (point-min))
      (search-forward "Engineer")
      (backward-char)
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (lambda (text &rest args) (push (cons text args) submissions)))
                ((symbol-function 'emacsvox-icon)
                 (lambda (&rest _) (ert-fail "Unexpected separate movement cue"))))
        (call-interactively (key-binding (kbd "C-M-<down>"))))
      (should (equal (mapcar #'car submissions) '("blank")))
      (let ((args (cdar submissions)))
        (should (equal (plist-get (plist-get args :facts) :states) '(empty)))
        (should (equal (mapcar #'emacsvox-aural-compatibility-action-value
                               (plist-get args :compatibility-actions))
                       '(large-movement)))))))

(ert-deftest emacsvox-eww-password-paste-distinguishes-source-and-destination ()
  "A password field masks the whole paste even when the copy has a fold."
  (require 'emacsvox-advice)
  (let* ((tts-speaker-process (make-pipe-process :name "field-paste" :noquery t))
         (tts-notify-process tts-speaker-process) (tts-quiet nil) (tts-program "log-null")
         (emacsvox-speak-messages nil) (emacsvox-use-icons nil)
         (interprogram-cut-function nil) (interprogram-paste-function nil)
         (select-active-regions nil) (select-enable-primary nil) (select-enable-clipboard nil))
    (unwind-protect
        (dolist (case '((field nil) (field (4)) (ordinary eww-form)
                        (ordinary emacsvox-aural--password-source)))
          (with-temp-buffer
            (let* ((field (eq (car case) 'field))
                   (source (copy-sequence "PrivateValue next"))
                   (kill-ring (list source)) (kill-ring-yank-pointer kill-ring)
                   (current-prefix-arg (and field (cadr case)))
                   (this-command 'yank) (last-command nil)
                   (emacsvox-aural-presentation-history nil)
                   (emacsvox-aural-presentation-history-limit 10)
                   (emacsvox-aural-diagnostic-log-file (make-temp-file "paste-audit"))
                   packets diagnostics)
              (if field
                  (progn
                    (eww-form-text '(input ((type . "password") (size . "24"))))
                    (goto-char (point-min))
                    (put-text-property 0 12 emacsvox-aural-source-invisible-property t source))
                (put-text-property 0 12 (cadr case)
                                   (if (eq (cadr case) 'eww-form) '(:type "password") t) source))
              (unwind-protect
                  (cl-letf (((symbol-function 'tts-voice-reset-code) (lambda () ""))
                            ((symbol-function 'tts--protocol-queue-text)
                             (lambda (text &rest _) (push text packets))))
                    (call-interactively this-command)
                    (emacsvox-aural-flush-pending-deliveries tts-speaker-process)
                    (should (string-prefix-p source (buffer-string)))
                    (setq diagnostics (with-temp-buffer
                                        (insert-file-contents emacsvox-aural-diagnostic-log-file)
                                        (buffer-string)))
                    (should (equal packets
                                   (cond (field '("dot"))
                                         ((eq (cadr case) 'eww-form) '("hidden password next"))
                                         (t '("PrivateValue next")))))
                    (should emacsvox-aural-presentation-history)
                    (dolist (data (list diagnostics emacsvox-aural-presentation-history))
                      (should-not (string-search "PrivateValue" (format "%S" data)))
                      (when field (should-not (string-search " next" (format "%S" data))))))
                (delete-file emacsvox-aural-diagnostic-log-file)))))
      (delete-process tts-speaker-process))))

(ert-deftest emacsvox-eww-cricinfo-reading-finds-the-article-on-both-servers ()
  "Read a print view with or without the optional header and tracking."
  (require 'emacsvox-url-template)
  (dolist (tracked '(nil t))
    (dolist (header '("Scorecard\n\n" ""))
      (with-temp-buffer
        (let ((eww-mode-hook nil)) (eww-mode))
        (let ((emacsvox-eww-post-hook nil)
              (kill-ring nil) (kill-ring-yank-pointer nil)
              (interprogram-cut-function nil)
              (inhibit-read-only t))
          (insert (propertize "Print" 'shr-url
                              "https://example.test/ci/content/report.html"))
          (goto-char (point-min))
          (cl-letf (((symbol-function 'browse-url)
                     (lambda (url &rest _)
                       (should (equal "https://example.test/print/report" url))
                       (erase-buffer)
                       (insert header "Local team wins.\n\n")
                       (goto-char (point-min))
                       (emacsvox-eww-run-post-process-hook))))
            (let* ((result (emacsvox-test--eww-output
                            (lambda ()
                              (emacsvox-url-template-open
                               (emacsvox-url-template-get "Cricinfo Print")))
                            tracked))
                   (wire (car result)))
              (should (string-match-p "Local team wins" wire))
              (should-not (string-match-p "Scorecard" wire))
              (should (eq (and (string-match-p "tracked_dispatch" wire) t)
                          tracked))
              (should-not emacsvox-eww-post-hook))))))))

(defun emacsvox-test--eww-page (document)
  "Render DOCUMENT with the actual SHR navigation properties in EWW."
  (let ((eww-mode-hook nil)
        (inhibit-read-only t)
        (shr-width 70)
        (shr-use-fonts nil))
    (eww-mode)
    (shr-insert-document document)
    (goto-char (point-min))))

(ert-deftest emacsvox-eww-heading-navigation-skips-gaps-and-reaches-both-ends ()
  "Period and comma land on and read the requested headings, including the last."
  (with-temp-buffer
    (emacsvox-test--eww-page
     '(div nil (h1 nil "First") (p nil "First paragraph.")
           (h2 nil "Second") (p nil "Middle paragraph.") (h6 nil "Third")))
    (let ((emacsvox-eww-autospeak t)
          (emacsvox-eww-el-nav-history nil))
      (dolist (step '(("." "Second") ("." "Third") ("," "Second") ("," "First")))
        (let* ((key (car step))
               (expected (cadr step))
               (wire (car (emacsvox-test--eww-output
                           (lambda () (call-interactively (key-binding (kbd key))))))))
          (should (looking-at expected))
          (should (string-match-p expected wire))
          (should-not (string-match-p "paragraph" wire))
          (should (eq emacsvox-eww-el-nav-history 'h)))))))

(ert-deftest emacsvox-eww-paragraph-navigation-from-inside-an-element ()
  "Forward and backward navigation skip the element containing point."
  (with-temp-buffer
    (emacsvox-test--eww-page
     '(div nil (p nil "Start") (h2 nil "Break") (p nil "Finish")))
    (let ((emacsvox-eww-autospeak t)
          (emacsvox-eww-el-nav-history nil))
      (forward-char)
      (dolist (step '(("]" "Finish") ("[" "Start")))
        (let ((wire (car (emacsvox-test--eww-output
                          (lambda () (call-interactively (key-binding (kbd (car step)))))))))
          (should (looking-at (cadr step)))
          (should (string-match-p (cadr step) wire))
          (should-not (string-match-p "Break" wire))
          (forward-char))))))

(ert-deftest emacsvox-eww-element-boundary-keeps-point-and-history ()
  "A missing element or an edge reports no movement, even within the first run."
  (with-temp-buffer
    (emacsvox-test--eww-page '(div nil (h1 nil "Only") (p nil "Body")))
    (let ((emacsvox-eww-autospeak t)
          (emacsvox-eww-el-nav-history 'p))
      (forward-char)
      (dolist (key '("." "," "4" "M-4"))
        (let ((before (point))
              (emacsvox-use-icons nil)
              (emacsvox-speak-messages nil))
          (ert-with-message-capture messages
            (call-interactively (key-binding (kbd key)))
            (should (string-match-p "Did not move" messages)))
          (should (= before (point)))
          (should (eq emacsvox-eww-el-nav-history 'p)))))))

(ert-deftest emacsvox-eww-inline-navigation-reads-the-final-character ()
  "A one-letter link and the last character of emphasis remain navigable."
  (with-temp-buffer
    (emacsvox-test--eww-page
     '(div nil (p nil "See " (a ((href . "https://example.test/")) "Next")
                  " or " (a ((href . "https://example.test/y")) "Y")
                  " in " (b nil "bold") ".")))
    (let ((emacsvox-eww-autospeak t)
          (emacsvox-eww-el-nav-history nil))
      (dolist (step '((a "Next") (a "Y") (b "bold")))
        (let* ((tag (car step))
               (word (cadr step))
               (wire (car (emacsvox-test--eww-output
                           (lambda ()
                             (funcall-interactively #'emacsvox-eww-next-element
                                                    tag))))))
          (should (looking-at word))
          (should (string-match-p word wire))
          (should (memq tag (emacsvox-eww-here-tags)))
          (should-not (get-text-property (+ (point) (length word)) tag)))))))

(ert-deftest emacsvox-eww-element-skips-rendered-separators ()
  "A heading starts on its words, even after unwrapped text outside a paragraph."
  (with-temp-buffer
    (emacsvox-test--eww-page '(div nil "Preface" (h2 nil "Section") "After"))
    (let ((emacsvox-eww-autospeak nil)
          (emacsvox-eww-el-nav-history nil))
      (emacsvox-eww-next-element 'h)
      (should (looking-at "Section"))
      (should-not (get-text-property (1- (point)) 'h)))))

(ert-deftest emacsvox-eww-wraps-do-not-create-extra-navigation-stops ()
  "A filled heading or paragraph is one destination in either direction."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let ((eww-mode-hook nil)) (eww-mode))
      (let ((shr-width 19)
            (shr-use-fonts nil)
            (shr-fill-text t)
            (inhibit-read-only t)
            (emacsvox-eww-autospeak t)
            (emacsvox-eww-el-nav-history nil))
        (shr-insert-document
         '(div nil (p nil "Intro")
               (h1 nil "Several words in a heading spread over many lines")
               (p nil "One paragraph with " (b nil "bold type") " and a final word.")
               (p nil "Following paragraph")
               (h2 nil "Last heading")))
        (goto-char (point-min))
        (search-forward "Several")
        (should-not (search-forward "lines" (pos-eol) t))
        (goto-char (point-min))
        (dolist (step '(("." "Several" "lines") ("." "Last" "heading")
                        ("," "Several" "lines") ("]" "One" "word")
                        ("]" "Following" "paragraph") ("[" "One" "word")))
          (let ((wire (car (emacsvox-test--eww-output
                            (lambda ()
                              (call-interactively (key-binding (kbd (car step)))))))))
            (should (looking-at (cadr step)))
            (should (string-match-p (cadr step) wire))
            (should (string-match-p (caddr step) wire))))))))

(ert-deftest emacsvox-eww-link-navigation-at-boundaries ()
  "An unsuccessful link command must leave the boundary message alone."
  (with-temp-buffer
    (emacsvox-test--eww-page
     '(div nil (p nil "Before")
           (a ((href . "https://example.invalid/last")) "Only link")
           (p nil "After")))
    (let ((emacsvox-eww-a-speaker nil))
      (let ((wire (car (emacsvox-test--eww-output
                        (lambda () (call-interactively (key-binding "f")))))))
        (should (looking-at "Only"))
        (should (string-match-p "Only link" wire))
        (should-not (string-match-p "example\\|After" wire)))
      (dolist (key '("f" "b"))
        (let ((origin (point)))
          (pcase-let ((`(,wire ,plans)
                       (emacsvox-test--eww-output
                        (lambda () (call-interactively (key-binding key))))))
            (should (= (point) origin))
            (should-not plans)
            (should (string-empty-p wire)))))
      (goto-char (point-min))
      (should-not (cadr (emacsvox-test--eww-output
                         (lambda () (call-interactively (key-binding "b"))))))
      (search-forward "After")
      (backward-char 2)
      (let ((emacsvox-eww-a-speaker (lambda () (ert-fail "No link to read"))))
        (call-interactively (key-binding "f"))))))

(ert-deftest emacsvox-eww-adjacent-single-letter-links-are-separate-stops ()
  "Visit adjacent links, even when their addresses are the same."
  (with-temp-buffer
    (emacsvox-test--eww-page
     '(p nil "First " (a ((href . "https://example.invalid/same")) "X")
         (a ((href . "https://example.invalid/same")) "Y")
         (a ((href . "https://example.invalid/third")) "Z") " Last"))
    (dolist (step '(("f" "X" "same") ("f" "Y" "same") ("f" "Z" "third")
                    ("b" "Y" "same") ("b" "X" "same")))
      (let* ((key (car step))
             (wire (car (emacsvox-test--eww-output
                         (lambda () (call-interactively (key-binding key)))))))
        (should (looking-at (cadr step)))
        (should (equal (shr-url-at-point nil)
                       (concat "https://example.invalid/" (caddr step))))
        (should (string-match-p (cadr step) wire))
        (should-not (string-match-p "XY\\|YZ\\|Last\\|example" wire))))))

(ert-deftest emacsvox-eww-adjacent-inline-elements-have-separate-destinations ()
  "Structural jumps distinguish adjacent anchors and emphasis in either direction."
  (with-temp-buffer
    (emacsvox-test--eww-page
     '(p nil "See " (a ((name . "chapter")) "Here")
         (a ((href . "https://example.invalid/same")) "First")
         (a ((href . "https://example.invalid/same")) "Second")
         " and " (b nil "apple") (b nil "pear") "."))
    (let ((emacsvox-eww-autospeak t)
          (emacsvox-eww-el-nav-history nil))
      (dolist (step '((a "Here" "First") (a "First" "Second")
                      (a "Second" "First") (a "First" "Second" back)
                      (a "Here" "First" back)
                      (b "apple" "pear") (b "pear" "apple")
                      (b "apple" "pear" back)))
        (let* ((tag (car step))
               (move (if (cadddr step) #'emacsvox-eww-previous-element
                       #'emacsvox-eww-next-element))
               (wire (car (emacsvox-test--eww-output
                           (lambda () (funcall-interactively move tag))))))
          (should (looking-at (cadr step)))
          (should (memq tag (emacsvox-eww-here-tags)))
          (should (string-match-p (cadr step) wire))
          (should-not (string-match-p (caddr step) wire)))))))

(ert-deftest emacsvox-eww-current-element-reviews-at-point-once ()
  "Meta-Space reviews the enclosing element without making another jump."
  (with-temp-buffer
    (emacsvox-test--eww-page
     '(div nil (h1 nil "Chapter A") (p nil "Intro " (b nil "detail") " ends")
           (h2 nil "Chapter B") (p nil "Final words")))
    (dolist (auto '(nil t))
      (dolist (case '(("Chapter A" nil "Chapter A" "Intro")
                      ("Chapter A" h2 "Chapter A" "Chapter B")
                      ("detail" nil "detail" "Intro")
                      ("detail" p "Intro" "Chapter B")
                      ("Final" p "Final words" "Chapter")))
        (goto-char (point-min))
        (search-forward (car case))
        (backward-char)
        (let* ((emacsvox-eww-el-nav-history (cadr case))
               (emacsvox-eww-autospeak auto)
               (origin (point))
               (result (emacsvox-test--eww-output
                        (lambda () (call-interactively (key-binding (kbd "M-SPC"))))))
               (wire (car result))
               (context (emacsvox-aural-concrete-plan-context (car (cadr result)))))
          (should (= (point) origin))
          (should (eq emacsvox-eww-el-nav-history (cadr case)))
          (should (string-match "select-object" wire))
          (should (string-match (nth 2 case) wire (match-end 0)))
          (should-not (string-match-p (nth 2 case) wire (match-end 0)))
          (should-not (string-match-p (nth 3 case) wire))
          (should (eq (plist-get context :module) 'eww))
          (should (eq (plist-get context :occasion) 'inspection)))))
    (goto-char (point-max))
    (let ((emacsvox-eww-el-nav-history 'p))
      (should-error (call-interactively (key-binding (kbd "M-SPC")))
                    :type 'user-error))))

(ert-deftest emacsvox-eww-structural-prefix-applies-in-either-direction ()
  "A single prefix reverses automatic reading for one successful jump."
  (with-temp-buffer
    (emacsvox-test--eww-page
     '(div nil (h1 nil "First") (h2 nil "Middle") (h3 nil "Last")))
    (dolist (key '("." "," "N" "P"))
      (dolist (auto '(nil t))
        (dolist (prefix '(nil (4) (16) 3 16 - -1 0))
          (goto-char (if (member key '("." "N")) (point-min) (point-max)))
          (unless (bobp) (search-backward "Last"))
          (let* ((current-prefix-arg prefix)
                 (emacsvox-eww-autospeak auto)
                 (emacsvox-eww-el-nav-history 'h)
                 (wire (car (emacsvox-test--eww-output
                             (lambda () (call-interactively (key-binding key)))))))
            (should (looking-at "Middle"))
            (should (eq (and (string-match-p "Middle" wire) t)
                        (if prefix (not auto) auto)))
            (should (eq emacsvox-eww-autospeak
                        (if (equal prefix '(16)) (not auto) auto)))))))))

(ert-deftest emacsvox-eww-structural-prefix-keeps-explicit-requests ()
  "Lisp can request speech and a failed jump cannot change autospeak."
  (with-temp-buffer
    (emacsvox-test--eww-page '(div nil (h1 nil "First") (h2 nil "Last")))
    (let ((emacsvox-eww-el-nav-history nil))
      (dolist (auto '(nil t))
        (goto-char (point-min))
        (let* ((emacsvox-eww-autospeak auto)
               (wire (car (emacsvox-test--eww-output
                           (lambda () (emacsvox-eww-next-h 'speak))))))
          (should (string-match-p "Last" wire))
          (let ((current-prefix-arg '(16)))
            (emacsvox-test--eww-output
             (lambda () (call-interactively (key-binding ".")))))
          (should (eq emacsvox-eww-autospeak auto)))))))

(ert-deftest emacsvox-eww-structural-feedback-follows-the-move ()
  "Stop before the existing cue and present only successful destinations."
  (with-temp-buffer
    (emacsvox-test--eww-page
     '(div nil (h1 nil "First") (p nil "Body") (h2 nil "Second")))
    (let ((emacsvox-eww-autospeak t)
          (emacsvox-eww-el-nav-history nil)
          (voice-lock-mode t))
      (dolist (step '(("." "section" "Second" 2)
                      ("[" "paragraph" "Body" nil)
                      ("," "section" "First" 1)
                      ("M-SPC" "select-object" "First" 1)))
        (let* ((key (car step))
               (inspect (equal key "M-SPC"))
               (result (emacsvox-test--eww-output
                        (lambda () (call-interactively (key-binding (kbd key))))))
               (wire (car result))
               (plan (car (cadr result)))
               (facts (emacsvox-aural-concrete-plan-facts plan))
               (context (emacsvox-aural-concrete-plan-context plan)))
          (should (string-match "^s$" wire))
          (should (string-match (cadr step) wire (match-end 0)))
          (should (string-match-p (caddr step) wire (match-end 0)))
          (should (eq (plist-get context :module) 'eww))
          (should (eq (plist-get context :occasion)
                      (if inspect 'inspection 'navigation)))
          (should (eq (and (memq 'focus-entered (plist-get facts :events)) t)
                      (not inspect)))
          (when (cadddr step)
            (should (eq (plist-get facts :role) 'heading))
            (should (eq (plist-get facts :level) (cadddr step)))
            (should (eq (emacsvox-aural-concrete-content-voice-request
                         (emacsvox-aural-concrete-plan-content plan))
                        (if (= (cadddr step) 1) 'heading-1 'heading-2))))))
      (let ((wire (car (emacsvox-test--eww-output
                        (lambda () (call-interactively (key-binding ",")))))))
        (should-not (string-match-p "section\\|First" wire)))
      (let* ((emacsvox-eww-autospeak nil)
             (wire (car (emacsvox-test--eww-output
                         (lambda () (call-interactively (key-binding ".")))))))
        (should (string-match-p "section" wire))
        (should-not (string-match-p "Second" wire))))))

(ert-deftest emacsvox-eww-list-item-navigation-reads-content ()
  "Read the whole item, including wrapped text and a second paragraph."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let ((eww-mode-hook nil)) (eww-mode))
      (let ((shr-width 23)
            (shr-use-fonts nil)
            (shr-fill-text t)
            (inhibit-read-only t)
            (emacsvox-eww-autospeak t)
            (emacsvox-eww-el-nav-history nil))
        (shr-insert-document
         '(div nil (p nil "Start")
               (ol ((start . "12"))
                   (li nil "Words in an item with " (b nil "emphasis") " and a tail.")
                   (li nil "Second entry"))
               (ul nil (li nil (p nil "Another") (p nil "Continuation"))
                   (li nil "Last entry"))
               (p nil "Outside")))
        (goto-char (point-min))
        (dolist (step '(("o" "12" "tail" "Second")
                        ("o" "Second" "entry" "Another")
                        ("o" "Another" "Continuation" "Last")
                        ("o" "Last" "entry" "Outside")
                        ("O" "Another" "Continuation" "Last")
                        ("O" "Second" "entry" "Another")
                        ("O" "12" "tail" "Second")))
          (let ((wire (car (emacsvox-test--eww-output
                            (lambda () (call-interactively (key-binding (car step))))))))
            (should (get-text-property (point) 'shr-continuation-indentation))
            (should (string-match-p (nth 1 step) wire))
            (should (string-match-p (nth 2 step) wire))
            (should-not (string-match-p (nth 3 step) wire))
            (should (eq emacsvox-eww-el-nav-history 'li))))
        (search-forward "Second")
        (emacsvox-test--eww-output (lambda () (call-interactively (key-binding "O"))))
        (should (looking-at "12 "))))))

(ert-deftest emacsvox-eww-list-item-navigation-keeps-siblings-separate ()
  "A child has its own stop and never includes the next sibling's text."
  (with-temp-buffer
    (emacsvox-test--eww-page
     '(div nil (p nil "Start")
           (ul nil (li nil "Parent" (ul nil (li nil "Child") (li nil "Sibling"))
                       "Parent continues")
               (li nil "Last"))))
    (let ((emacsvox-eww-autospeak t)
          (emacsvox-eww-el-nav-history nil))
      (dolist (step '(("o" "Parent" "Last") ("o" "Child" "Sibling")
                      ("o" "Sibling" "Parent continues") ("o" "Last" "Sibling")
                      ("O" "Sibling" "Last") ("O" "Child" "Sibling")
                      ("O" "Parent" "Last")))
        (let ((wire (car (emacsvox-test--eww-output
                          (lambda () (call-interactively (key-binding (car step))))))))
          (should (string-match-p (cadr step) wire))
          (should-not (string-match-p (caddr step) wire)))))))

(ert-deftest emacsvox-eww-first-mark-also-stores-an-org-link ()
  "A fresh EWW session can create a mark before visiting an Org file."
  ;; Other tests already use Org, so check startup order in a child.
  (ert-with-temp-directory directory
    (with-temp-buffer
      (let ((status
             (call-process
              (expand-file-name invocation-name invocation-directory) nil t nil
              "-Q" "--batch" "-L" (file-name-directory (locate-library "emacsvox-preamble"))
              "--eval" (prin1-to-string
                         `(setq load-prefer-newer t emacsvox-eww-marks-file
                                ,(expand-file-name "marks" directory)))
              "-l" "emacsvox-preamble" "-l" (symbol-file 'emacsvox-eww-add-mark)
              "--eval"
              (prin1-to-string
               '(progn
                  (setq-default emacsvox-use-icons nil emacsvox-speak-messages nil)
                  (setq emacsvox-play-program nil)
                  (with-temp-buffer
                    (setq-local eww-data '(:url "file:///example/book.html"))
                    (insert "Book")
                    (let ((noninteractive nil))
                      (emacsvox-eww-add-mark "Test")
                      (backward-char)
                      (emacsvox-eww-add-mark "Test"))
                    (unless (= 1 (cl-count '("ebook:Test" "Test") org-stored-links
                                           :test #'equal))
                      (error "Expected one stored link, got %S" org-stored-links))
                    (setq emacsvox-eww-marks nil)
                    (unless (= (emacsvox-eww-mark-point
                                (gethash "Test" (emacsvox-eww-marks-load)))
                               (point))
                      (error "Incorrect saved position"))))))))
        (ert-info ((buffer-string)) (should (zerop status)))))))

(ert-deftest emacsvox-eww-mark-deletion-announces-only-one-success ()
  "A prefix deletes an existing mark once.  Unknown names never report success."
  (ert-with-temp-directory directory
    (let ((emacsvox-eww-marks-file (expand-file-name "marks" directory))
          (emacsvox-eww-marks (make-hash-table :test #'equal)))
      (puthash "Example" (make-emacsvox-eww-mark
                          :type 'local-file :name "Example" :point 1
                          :book "/example/book.html")
               emacsvox-eww-marks)
      (with-temp-buffer
        (let ((wire (car (emacsvox-test--eww-output
                          (lambda ()
                            (let ((noninteractive nil))
                              (funcall-interactively #'emacsvox-eww-open-mark
                                                     "Example" '(4))))))))
          (should (string-match "delete-object" wire))
          (should-not (string-match-p "delete-object" wire (match-end 0))))
        (should-not (gethash "Example" emacsvox-eww-marks))
        (setq emacsvox-eww-marks nil)
        (should (hash-table-empty-p (emacsvox-eww-marks-load)))
        (let ((wire (car (emacsvox-test--eww-output
                          (lambda ()
                            (should-error (emacsvox-eww-delete-mark "Missing") :type 'user-error)
                            (should-error (emacsvox-eww-open-mark "Missing") :type 'user-error))))))
          (should-not (string-match-p "delete-object" wire)))))))

(ert-deftest emacsvox-eww-mark-changes-keep-the-old-position-on-save-error ()
  "The current mark survives an unsuccessful write to the marks file."
  (let* ((emacsvox-eww-marks (make-hash-table :test #'equal))
         (mark (make-emacsvox-eww-mark :type 'epub :point 23 :name "Place"
                                       :book "/example/book.epub")))
    (puthash "Place" mark emacsvox-eww-marks)
    (cl-letf (((symbol-function 'emacsvox--persist-variable)
               (lambda (&rest _) (signal 'file-error '("Write failed")))))
      (with-temp-buffer
        (setq-local eww-data '(:url "file:///example/new.html"))
        (should-error (emacsvox-eww-add-mark "Place") :type 'file-error)
        (should (equal (gethash "Place" emacsvox-eww-marks) mark))
        (should-error (emacsvox-eww-add-mark "New") :type 'file-error)
        (should-not (gethash "New" emacsvox-eww-marks)))
      (should-error (emacsvox-eww-delete-mark "Place") :type 'file-error)
      (should (equal (gethash "Place" emacsvox-eww-marks) mark)))))

(ert-deftest emacsvox-eww-local-mark-matches-only-its-rendered-file ()
  "Ignore an HTTPS suffix collision, a short URL and an unfinished load."
  (save-window-excursion
    (let ((mark (make-emacsvox-eww-mark :type 'local-file
                  :book "/example.invalid/book.html" :name "Place" :point 6))
          (eww-mode-hook nil)
          (emacsvox-use-icons nil)
          (tts-quiet t))
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (eww-mode)
        (let ((inhibit-read-only t)) (insert "Text saved"))
        (goto-char (point-min))
        (dolist (url '("https://example.invalid/book.html" "cid:x"))
          (setq-local eww-data (list :url url :source "Other book"))
          (setq-local list-buffers-directory url)
          (should-not (emacsvox-eww-jump-to-mark mark))
          (should (bobp)))
        (setq-local eww-data '(:url "file:///example.invalid/book.html" :title ""))
        (should-not (emacsvox-eww-jump-to-mark mark))
        (setq-local list-buffers-directory (eww-current-url))
        (emacsvox-test--eww-output
         (lambda () (should (emacsvox-eww-jump-to-mark mark))))
        (should (looking-at "saved"))))))

(ert-deftest emacsvox-eww-local-mark-open-failure-does-not-claim-a-later-page ()
  "Leave unrelated page actions intact after an error or quit."
  (let ((emacsvox-eww-marks (make-hash-table :test #'equal)))
    (puthash "Place" (make-emacsvox-eww-mark :type 'local-file
                      :book "/example/no-book.html" :point 17) emacsvox-eww-marks)
    (dolist (exit '(error quit))
      (let ((emacsvox-eww-post-hook (list #'ignore)))
        (cl-letf (((symbol-function 'eww-open-file)
                   (lambda (&rest _) (signal exit '("Cancelled")))))
          (should (eq exit (condition-case failure
                               (emacsvox-eww-open-mark "Place")
                             ((error quit) (car failure)))))
          (should (equal emacsvox-eww-post-hook (list #'ignore))))))))

(ert-deftest emacsvox-eww-local-mark-open-reads-the-landing-once ()
  "Read the saved line once, including when a new HTML page opens."
  (skip-unless (and (display-graphic-p) (libxml-available-p)))
  (ert-with-temp-directory directory
    (save-window-excursion
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (let ((eww-mode-hook nil)
              (eww-auto-rename-buffer nil) (emacsvox-eww-rename-buffer nil)
              (eww-retrieve-command nil) (emacsvox-eww-post-hook nil)
              (emacsvox-eww-marks (make-hash-table :test #'equal))
              (book (expand-file-name "test book.html" directory))
              (other (expand-file-name "other.html" directory)))
          (eww-mode)
          (with-temp-file book
            (insert "<html><body><h1>Beginning</h1><p>Saved place</p><p>Later</p></body></html>"))
          (with-temp-file other (insert "<html><body>Other page</body></html>"))
          (emacsvox-test--eww-output (lambda () (eww-open-file book)))
          (goto-char (point-min))
          (search-forward "Saved")
          (puthash "Place" (make-emacsvox-eww-mark :type 'local-file :book book
                            :point (match-beginning 0)) emacsvox-eww-marks)
          (emacsvox-test--eww-output (lambda () (eww-open-file other)))
          (let ((wire (car (emacsvox-test--eww-output
                            (lambda () (emacsvox-eww-open-mark "Place"))))))
            (should (looking-at "Saved"))
            (should (string-match "large-movement" wire))
            (should (string-match "Saved" wire (match-end 0)))
            (should-not (string-match-p "Saved" wire (match-end 0)))
            (should-not (string-match-p (rx (or "Beginning" "Later")) wire))
            (should-not emacsvox-eww-post-hook)))))))

(ert-deftest emacsvox-eww-parent-item-includes-text-after-nested-lists ()
  "Each jump reads all and only the words of the item at its stop."
  (with-temp-buffer
    (emacsvox-test--eww-page
     '(div nil (p nil "Start")
           (ol nil (li nil "Parent"
                       (ul nil (li nil "Child" (ol nil (li nil "Grandson")) "Childtail"))
                       (p nil "Middle")
                       (ol nil (li nil "Another"))
                       (p nil (b nil "Tail") " Protected"))
               (li nil "Last"))
           (p nil "Outside")))
    (save-excursion
      (search-forward "Protected")
      (overlay-put (make-overlay (match-beginning 0) (match-end 0)) 'secret t))
    (let ((emacsvox-eww-autospeak t)
          (emacsvox-eww-el-nav-history nil)
          (voice-lock-mode t))
      (pcase-dolist
          (`(,key . ,words)
           '(("o" "Parent" "Middle" "Tail" "Protected")
             ("o" "Child" "Childtail") ("o" "Grandson") ("o" "Another") ("o" "Last")
             ("O" "Another") ("O" "Grandson") ("O" "Child" "Childtail")
             ("O" "Parent" "Middle" "Tail" "Protected")))
        (let* ((result (emacsvox-test--command-output
                        (lambda () (interactive) (call-interactively (key-binding key)))))
               (wire (car result))
               (case-fold-search nil)
               (start 0) found)
          (should (get-text-property (point) 'shr-continuation-indentation))
          (while (string-match
                  (regexp-opt '("Parent" "Middle" "Tail" "Childtail" "Child" "Grandson"
                                "Another" "Last" "Protected"))
                  wire start)
            (push (match-string 0 wire) found)
            (setq start (match-end 0)))
          (should (equal words (nreverse found)))
          (should-not (string-search "Outside" (prin1-to-string result)))
          (should-not (string-search "Protected" (prin1-to-string (cdr result)))))))))

(ert-deftest emacsvox-eww-structural-cues-follow-the-element-on-repeat ()
  "Use the destination's cue for direct and repeated jumps in both directions."
  (dolist (case '((h5 emacsvox-eww-next-h5 section 5)
                  (h6 emacsvox-eww-next-h6 section 6)
                  (p "]" paragraph)
                  (li "o" item)))
    (ert-info ((symbol-name (car case)))
      (with-temp-buffer
        (emacsvox-test--eww-page
         '(div nil (h1 nil "Start")
               (h5 nil "First") (h5 nil "Second")
               (h6 nil "First") (h6 nil "Second")
               (p nil "First") (p nil "Second")
               (ul nil (li nil "First") (li nil "Second"))))
        (let ((emacsvox-eww-autospeak t)
              (emacsvox-eww-el-nav-history nil)
              (cue (symbol-name (nth 2 case))))
          (dolist (step (list (cons (cadr case) "First") '("N" . "Second")
                              '("P" . "First") '("P" . nil)))
            (let* ((key (car step))
                   (cmd (if (stringp key) (key-binding (kbd key)) key))
                   (result (emacsvox-test--eww-output
                            (lambda () (call-interactively cmd))))
                   (wire (car result)))
              (should (eq emacsvox-eww-el-nav-history (car case)))
              (if (not (cdr step))
                  (should-not (string-match-p cue wire))
                (should (string-match "^s$" wire))
                (should (string-match cue wire (match-end 0)))
                (should-not (string-match-p cue wire (match-end 0)))
                (should (string-match-p (cdr step) wire (match-end 0)))
                (when (nth 3 case)
                  (should (eq (nth 3 case)
                              (plist-get (emacsvox-aural-concrete-plan-facts
                                          (car (cadr result))) :level))))))))))))

(ert-deftest emacsvox-eww-inspects-tags-and-empty-separators ()
  "Colon reports the enclosing tags or explains an empty result."
  (with-temp-buffer
    (emacsvox-test--eww-page '(div nil (p nil "First") (p nil "Second")))
    (dolist (gap '(t nil t))
      (goto-char (point-min))
      (search-forward "Fir")
      (when gap (goto-char (point-max)))
      (let* ((start (point))
             (standard-output #'ignore)
             (result (emacsvox-test--eww-output
                      (lambda () (call-interactively (key-binding ":")))))
             (wire (car result))
             (plan (car (cadr result))))
        (should (= start (point)))
        (if gap
            (progn
              (should (string-match "No element here" wire))
              (should-not (string-match-p "No element here" wire (match-end 0)))
              (should (memq 'operation-failed
                            (plist-get (emacsvox-aural-concrete-plan-facts plan) :events))))
          (should (string-match-p "div" wire))
          (should (string-match-p "\\bp\\b" wire)))
        (let ((context (emacsvox-aural-concrete-plan-context plan)))
          (should (eq (plist-get context :module) 'eww))
          (should (eq (plist-get context :occasion) 'inspection)))))))

(ert-deftest emacsvox-eww-large-element-jumps-keep-their-cue-before-scroll ()
  "A screenful keeps the destination cue on direct and repeated jumps."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (emacsvox-test--eww-page
       '(div nil "Start"
             (h5 nil "First heading") (h5 nil "Second heading")
             (p nil "First paragraph") (p nil "Second paragraph")
             (ul nil (li nil "First item") (li nil "Second item"))))
      (let ((ems--large-text-size 6)
            (emacsvox-eww-autospeak t)
            (emacsvox-eww-el-nav-history nil))
        (pcase-dolist
            (`(,key ,cue ,word)
             '((emacsvox-eww-next-h5 "section" "First") ("N" "section" "Second")
               ("]" "paragraph" "First") ("N" "paragraph" "Second")
               ("o" "item" "First") ("N" "item" "Second") ("P" "item" "First")
               ("M-SPC" "select-object" "First")))
          (let* ((command (if (stringp key) (key-binding (kbd key)) key))
                 (output (emacsvox-test--eww-output
                          (lambda () (call-interactively command))))
                 (wire (car output))
                 (plan (car (cadr output))))
            (should (string-match (concat "/" cue "\\.") wire))
            (should (string-match "/scroll\\." wire (match-end 0)))
            (should (string-match-p word wire (match-end 0)))
            (should-not (string-match-p (if (equal word "First") "Second" "First") wire))
            (let ((inspect (equal key "M-SPC"))
                  (context (emacsvox-aural-concrete-plan-context plan))
                  (facts (emacsvox-aural-concrete-plan-facts plan)))
              (should (eq (plist-get context :occasion)
                          (if inspect 'inspection 'navigation)))
              (should (eq (and (memq 'focus-entered (plist-get facts :events)) t)
                          (not inspect))))))))))

(ert-deftest emacsvox-eww-mark-confirmations-keep-their-sound ()
  "On a shared speaker, stop before the cue and confirm each change once."
  (skip-unless (display-graphic-p))
  (require 'ol)
  (ert-with-temp-directory directory
    (with-temp-buffer
      (let ((eww-mode-hook nil)) (eww-mode))
      (let ((emacsvox-eww-marks-file (expand-file-name "marks" directory))
            (emacsvox-eww-marks (make-hash-table :test #'equal))
            (org-stored-links nil)
            (eww-data '(:url "file:///example/book.html" :title "Book")))
        (dolist (mode '(shared muted filtered))
          (dolist (op '(add delete))
            (ert-info ((format "%s %s" mode op))
              (let* ((added (eq op 'add))
                     (icon (if added "mark-object" "delete-object"))
                     (result
                      (emacsvox-test--eww-output
                       (lambda ()
                         (let ((emacsvox-last-message nil)
                               (inhibit-message nil)
                               (emacsvox-speak-messages (not (eq mode 'muted)))
                               (ems--message-filter (if (eq mode 'filtered) "Sample"
                                                      ems--message-filter))
                               (tts-notify-process tts-speaker-process))
                           (if added
                               (funcall-interactively #'emacsvox-eww-add-mark "Sample")
                             (funcall-interactively #'emacsvox-eww-open-mark "Sample" '(4)))))))
                     (wire (car result)))
                (should (eq added (not (null (gethash "Sample" emacsvox-eww-marks)))))
                (should (string-match icon wire))
                (should-not (string-match-p icon wire (match-end 0)))
                (should-not (string-match-p "^s$" wire (match-end 0)))
                (if (eq mode 'shared)
                    (progn
                      (should (string-match "Sample" wire (match-end 0)))
                      (should-not (string-match-p "Sample" wire (match-end 0)))
                      (let* ((plan (car (last (cadr result))))
                             (context (emacsvox-aural-concrete-plan-context plan)))
                        (should (eq (plist-get context :module) 'eww))
                        (should (eq (plist-get context :occasion) 'state-change))
                        (should (memq 'operation-completed
                                      (plist-get (emacsvox-aural-concrete-plan-facts plan)
                                                 :events)))))
                  (should-not (string-search "Sample" wire)))))))))))

(defun emacsvox-test--eww-filter-choices (command)
  "Collect COMMAND's first completion choices before it alters the page."
  (catch 'choices
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_prompt choices &rest _)
                 (throw 'choices (all-completions "" choices)))))
      (call-interactively command))))

(ert-deftest emacsvox-eww-filter-choices-follow-page-and-history ()
  "Offer only fields from the displayed page, including after Back."
  (skip-unless (libxml-available-p))
  (ert-with-temp-directory directory
    (save-window-excursion
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (let ((eww-mode-hook nil)
              (eww-auto-rename-buffer nil) (emacsvox-eww-rename-buffer nil)
              (eww-retrieve-command nil) (emacsvox-eww-post-hook nil)
              (first (expand-file-name "one.html" directory))
              (second (expand-file-name "two.html" directory)))
          (eww-mode)
          (cl-labels
              ((page (path label tag)
                 (with-temp-file path
                   (insert
                    (format (concat "<html><head><title>%s</title></head><body>"
                                    "<%s id='%s' role='%s' class='%s' property='%s'"
                                    " itemprop='%s'>Example</%s></body></html>")
                            label tag label label label label label tag))))
               (check (label tag other)
                 (dolist (command '(eww-view-dom-having-id
                                    eww-view-dom-having-role
                                    eww-view-dom-having-class
                                    eww-view-dom-having-property
                                    eww-view-dom-having-itemprop))
                   (should (equal (emacsvox-test--eww-filter-choices command)
                                  (list label))))
                 (let ((elements (emacsvox-test--eww-filter-choices
                                  'eww-view-dom-having-elements)))
                   (should (member tag elements))
                   (should-not (member other elements)))))
            (page first "one" "h2")
            (page second "two" "p")
            (emacsvox-test--eww-output
             (lambda ()
               (eww-open-file first)
               (check "one" "h2" "p")
               (eww-open-file second)
               (check "two" "p" "h2")
               (call-interactively #'eww-back-url)
               (check "one" "h2" "p")
               (call-interactively #'eww-forward-url)
               (check "two" "p" "h2")))))))))

(defun emacsvox-test--eww-filter-page (body check)
  "Open an HTML page containing BODY and run CHECK in its EWW buffer."
  (unless (libxml-available-p) (ert-skip "EWW needs libxml"))
  (ert-with-temp-directory directory
    (save-window-excursion
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (let ((eww-mode-hook '(emacsvox-eww--setup-renderers))
              (eww-retrieve-command nil) (emacsvox-eww-post-hook nil) (eww-auto-rename-buffer nil)
              (emacsvox-eww-rename-buffer nil)
              (page (expand-file-name "filter.html" directory)))
          (eww-mode)
          (with-temp-file page
            (insert "<html><head><title>Example</title></head><body>"
                    body "</body></html>"))
          (emacsvox-test--eww-output (lambda () (eww-open-file page)))
          (funcall check))))))

(defun emacsvox-test--eww-filter (key answers &optional multi)
  "Run the filter on KEY with ANSWERS from its offered choices.
With MULTI, supply a universal prefix.  Return speech and plans."
  (let ((command (if (symbolp key) key (key-binding (kbd key))))
        (current-prefix-arg (and multi '(4))))
    (prog1
        (emacsvox-test--eww-output
         (lambda ()
           (cl-letf (((symbol-function 'completing-read)
                      (lambda (_prompt choices &rest _)
                        (should answers)
                        (let ((value (pop answers)))
                          (should (or (string-empty-p value) (member value choices)))
                          value))))
             (call-interactively command))))
      (should-not answers))))

(ert-deftest emacsvox-eww-filter-empty-choice-keeps-the-page ()
  "An empty first choice preserves the view and never opens a second prompt."
  (emacsvox-test--eww-filter-page
   (concat "<p id='one' class='text' role='note' property='part' itemprop='word'>"
           "Alpha</p><p>Beta</p>")
   (lambda ()
     (search-forward "Bet")
     (let ((here (point)) (data eww-data) (history (copy-tree eww-history))
           (position eww-history-position) (header header-line-format))
       (cl-letf (((symbol-function 'read-from-minibuffer)
                  (lambda (&rest _) (ert-fail "Unexpected text prompt"))))
         (dolist (key '("C" "I" "R" "A" "E" "M" "M-c" "M-i" "M-r" "M-e" "M-a"
                        eww-view-dom-having-property eww-view-dom-not-having-property
                        eww-view-dom-having-itemprop eww-view-dom-not-having-itemprop))
           (dolist (multi '(nil t))
             (dolist (answers (if (member key '("A" "M-a")) '(("") ("id" "")) '((""))))
               (ert-info ((format "Filter %S, prefix %S, answers %S" key multi answers))
                 (let ((result (emacsvox-test--eww-filter key answers multi)))
                   (should-not (cadr result))
                   (should-not (string-match-p "Alpha\\|Beta\\|Filtering failed" (car result))))
                 (should (= here (point)))
                 (should (eq data eww-data))
                 (should (equal header header-line-format))
                 (should (equal history eww-history))
                 (should (= position eww-history-position))
                 (should (equal (split-string (buffer-string)) '("Alpha" "Beta"))))))))))))

(ert-deftest emacsvox-eww-filter-empty-value-finishes-complete-choices ()
  "Only completed attribute pairs count toward a multiple selection."
  (dolist (key '("A" "M-a"))
    (emacsvox-test--eww-filter-page
     "<p id='one'>Alpha</p><p class='two'>Beta</p>"
     (lambda ()
       (let ((words (if (equal key "A") '("Alpha") '("Beta"))))
         (emacsvox-test--eww-filter key '("id" "one" "class" "") t)
         (should (equal words (split-string (buffer-string)))))))))

(ert-deftest emacsvox-eww-filter-keeps-nested-text-once ()
  "Retain a matched child in its parent and keep identical siblings."
  (dolist (choice '(("C" ("box")) ("E" ("div")) ("E" ("div" "p" "") t)
                    ("M" ("div") t) (eww-display-dom-by-class)))
    (ert-info ((format "Filter %S" choice))
      (emacsvox-test--eww-filter-page
       (concat "<div class='box'>First<div class='box'><p class='box'>"
               "Inside</p></div>Tail</div>"
               "<div class='box'>Inside</div><div class='box'>Inside</div>"
               "<div class='box'>Final</div>")
       (lambda ()
         (let* ((key (car choice))
                (result
                 (cond
                  ((symbolp key)
                   (emacsvox-test--eww-output (lambda () (funcall key "box"))))
                  ((equal key "M")
                   (cl-letf (((symbol-function 'read-from-minibuffer)
                              (lambda (&rest _) "Inside\\|Final")))
                     (apply #'emacsvox-test--eww-filter choice)))
                  (t (apply #'emacsvox-test--eww-filter choice))))
                (words (if (equal key "M")
                           '("Final" "Inside" "Inside" "First" "Inside" "Tail")
                         '("First" "Inside" "Tail" "Inside" "Inside" "Final"))))
           (should (equal words (split-string (buffer-string))))
           (when (display-graphic-p)
             (should (= 3 (1- (length (split-string (car result) "Inside" nil)))))
             (should (string-search "Tail" (car result))))))))))

(ert-deftest emacsvox-eww-filter-multiple-attributes ()
  "Select or exclude rows matching either pair, with a repeated choice."
  (dolist (key '("A" "M-a"))
    (emacsvox-test--eww-filter-page
     (concat "<p id='one'>Alpha</p><p class='two'>Beta</p>"
             "<p id='three'>Gamma</p>")
     (lambda ()
       (let* ((result (emacsvox-test--eww-filter
                       key '("id" "one" "class" "two" "id" "one" "") t))
              (words (if (equal key "A") '("Alpha" "Beta") '("Gamma"))))
         (should (equal words (split-string (buffer-string))))
         (when (display-graphic-p)
           (dolist (word '("Alpha" "Beta" "Gamma"))
             (should (eq (and (member word words) t)
                         (and (string-search word (car result)) t))))))))))

(ert-deftest emacsvox-eww-filter-attributes-within-a-filtered-page ()
  "Use the visible HTML tree and leave earlier views in history."
  (dolist (key '("A" "M-a"))
    (emacsvox-test--eww-filter-page
     "<p id='one'>Alpha</p><p id='two'>Beta</p><div>Footer</div>"
     (lambda ()
       (emacsvox-test--eww-filter "E" '("p"))
       (should (equal (split-string (buffer-string)) '("Alpha" "Beta")))
       (search-forward "Be")
       (let* ((here (point))
              (result (emacsvox-test--eww-filter key '("id" "one")))
              (word (if (equal key "A") "Alpha" "Beta")))
         (should (equal (split-string (buffer-string)) (list word)))
         (when (display-graphic-p)
           (should (string-search word (car result)))
           (should-not (string-search "Footer" (car result))))
         (emacsvox-test--eww-output
          (lambda () (call-interactively #'emacsvox-eww-restore)))
         (should (= here (point)))
         (should (equal (split-string (buffer-string)) '("Alpha" "Beta"))))))))

(ert-deftest emacsvox-eww-filter-literal-choices ()
  "Use the complete selected value, including case and regexp punctuation."
  (dolist (entry '(("I" "a.b") ("I" "[n") ("C" "item") ("R" "tab")
                   (eww-view-dom-having-property "name")
                   (eww-view-dom-having-itemprop "ref")
                   ("I" "a.b" "[n" "")))
    (emacsvox-test--eww-filter-page
     (concat "<p id='a.b' class='card item' role='tab' "
             "property='name' itemprop='ref'>Alpha</p>"
             "<p id='axb' class='itemized' role='tablist' "
             "property='name2' itemprop='prefix'>Beta</p>"
             "<p id='A.B' class='Item'>Gamma</p><p id='[n'>Delta</p>")
     (lambda ()
       (let* ((multi (cddr entry))
              (wire (car (emacsvox-test--eww-filter (car entry) (cdr entry) multi)))
              (words (cond (multi '("Alpha" "Delta"))
                           ((equal (cadr entry) "[n") '("Delta"))
                           (t '("Alpha")))))
         (should (equal (split-string (buffer-string)) words))
         (when (display-graphic-p)
           (dolist (word words) (should (string-search word wire)))
           (should-not (string-match-p "Beta\\|Gamma" wire)))))))
  ;; The separate Lisp interface deliberately accepts regular expressions.
  (emacsvox-test--eww-filter-page
   "<p id='a.b'>Alpha</p><p id='axb'>Beta</p>"
   (lambda ()
     (emacsvox-test--eww-output (lambda () (eww-display-dom-by-id "a.b")))
     (should (equal (split-string (buffer-string)) '("Alpha" "Beta"))))))

(ert-deftest emacsvox-eww-filter-preserves-the-header ()
  "Keep the chosen header format and identify the filtered view once."
  (dolist (format '("Custom %t" nil))
    (emacsvox-test--eww-filter-page
     "<p id='one'>Alpha</p><p id='two'>Beta</p>"
     (lambda ()
       (let ((eww-header-line-format format))
         (eww-update-header-line-format)
         (emacsvox-test--eww-filter "E" '("p"))
         (should (equal eww-header-line-format format))
         (emacsvox-test--eww-filter "I" '("two"))
         (should (equal (emacsvox-eww-current-title) "Example: Filtered"))
         (if (not format)
             (should-not header-line-format)
           (when (display-graphic-p)
             (let ((wire (car (emacsvox-test--eww-output
                               (lambda () (call-interactively #'emacsvox-speak-header-line))))))
               (should (string-search "Custom" wire))
               (should (string-search "Example" wire))
               (should (= 2 (length (split-string wire "Filtered"))))))))))))

(ert-deftest emacsvox-eww-alternate-link-respects-disabled-headers ()
  "Finish rendering a page offering an RSS feed with or without a header."
  (skip-unless (libxml-available-p))
  (ert-with-temp-directory directory
    (let ((page (expand-file-name "alternate.html" directory)))
      (with-temp-file page
        (insert "<html><head><title>Guide</title>"
                "<link rel='alternate' type='application/rss+xml' href='updates.atom'>"
                "</head><body><p>Article</p></body></html>"))
      (save-window-excursion
        (dolist (format '(nil "" "Heading %t"))
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (let* ((eww-mode-hook nil) (eww-retrieve-command nil)
                   (eww-auto-rename-buffer nil) (emacsvox-eww-rename-buffer nil)
                   (emacsvox-eww-post-hook nil) (eww-header-line-format format)
                   (this-command 'eww-open-file)
                   finished
                   (eww-after-render-hook
                    (list #'emacsvox-eww-after-render-hook (lambda () (setq finished t)))))
              (eww-mode)
              (let ((wire (car (emacsvox-test--eww-output
                                (lambda () (funcall-interactively 'eww-open-file page))))))
                (should finished)
                (should (string-search "Article" (buffer-string)))
                (if (not (length> format 0))
                    (should-not (length> header-line-format 0))
                  (should (eq (get-text-property 0 'auditory-icon header-line-format)
                              'mark-object))
                  (when (display-graphic-p)
                    (should (string-search "mark-object" wire))
                    (should (string-search "Guide" wire))))))))))))

(ert-deftest emacsvox-eww-filter-abort-preserves-page-and-history ()
  "A renderer failure or quit must not replace the page with a partial result."
  (dolist (attempt '((error) (error "Filtering failed.") (quit)))
    (emacsvox-test--eww-filter-page
     (concat "<p id='one'>First</p><p id='two'>Second</p>"
             "<p><a href='next.html'>Last</a></p>")
     (lambda ()
       (emacsvox-test--eww-filter "I" '("one"))
       (emacsvox-test--eww-output
        (lambda () (call-interactively #'emacsvox-eww-restore)))
       (search-forward "Sec")
       (let* ((abort (car attempt))
              (here (point)) (text (buffer-string)) (title header-line-format)
              (page (copy-tree eww-data)) (history (copy-tree eww-history))
              (position eww-history-position)
              (modified (buffer-modified-p))
              (emacsvox-eww-filter-renderers
               (cons (cons 'p (lambda (node)
                                (if (equal (dom-attr node 'id) "two")
                                    (progn
                                      (insert "Partial")
                                      (signal abort '("Example renderer failure")))
                                  (shr-tag-p node))))
                     emacsvox-eww-filter-renderers))
              (result
               (condition-case nil
                   (emacsvox-test--eww-output
                    (lambda ()
                      (let ((emacsvox-speak-messages t)
                            (inhibit-message nil)
                            (emacsvox-last-message (cadr attempt))
                            (tts-notify-process tts-speaker-process))
                        (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "p")))
                          (call-interactively (key-binding "E"))
                          (when (display-graphic-p)
                            (should (equal emacsvox-last-message "Filtering failed.")))))))
                 (quit 'quit))))
         (if (eq abort 'quit)
             (should (eq 'quit result))
           (should-not (string-match-p "Partial\\|open-object\\|renderer failure"
                                       (car result)))
           ;; Batch Emacs has no echo area for message speech.
           (when (display-graphic-p)
             (should (string-match "Filtering failed" (car result)))
             (should-not (string-match-p "Filtering failed" (car result) (match-end 0)))
             (let* ((plan (car (cadr result)))
                    (context (emacsvox-aural-concrete-plan-context plan)))
               (should (eq 'eww (plist-get context :module)))
               (should (memq 'operation-failed
                             (plist-get (emacsvox-aural-concrete-plan-facts plan) :events))))))
         (should (= here (point)))
         (should (equal-including-properties text (buffer-string)))
         (should (equal title header-line-format))
         (should (equal page eww-data))
         (should (equal history eww-history))
         (should (= position eww-history-position))
         (should (eq modified (buffer-modified-p)))
         (should buffer-read-only)
         (emacsvox-test--eww-output (lambda () (call-interactively #'eww-forward-url)))
         (should (equal (split-string (buffer-string)) '("First"))))))))

(ert-deftest emacsvox-eww-dive-follows-the-innermost-div ()
  "Focus on a nested section or its parent, then return to the same text."
  (let ((shr-width 22) (shr-use-fonts nil))
    (emacsvox-test--eww-filter-page
     (concat "<div><p>Intro</p><div><p>Target words that wrap onto another row."
             "</p></div><p>Tail</p></div>"
             "<div><div><p>Early</p></div><p>Later</p></div><p>Outside</p>")
     (lambda ()
       (let ((buffer (current-buffer)) (text (buffer-string)))
         (pcase-dolist (`(,needle ,wrap ,start ,exclude)
                        '(("Target" nil "Target" "Intro")
                          ("Target" t "Target" "Tail")
                          ("Tail" nil "Intro" "Early")
                          ("Early" nil "Early" "Later")
                          ("Later" nil "Early" "Outside")))
           (goto-char (point-min))
           (search-forward needle)
           (backward-char)
           (when wrap
             (end-of-line)
             (should (looking-at "\n[a-z]")))
           (let* ((here (point))
                  (wire (car (emacsvox-test--eww-output
                              (lambda () (call-interactively (key-binding (kbd "C-d"))))))))
             (should (eq buffer (current-buffer)))
             (should (string-prefix-p start (string-trim (buffer-string))))
             (should (string-search needle (buffer-string)))
             (should-not (string-search exclude (buffer-string)))
             (when (display-graphic-p)
               (should (string-search start wire))
               (should-not (string-search exclude wire)))
             (emacsvox-test--eww-output
              (lambda () (call-interactively (key-binding (kbd "DEL")))))
             (should (= here (point)))
             (should (equal (buffer-string) text)))))))))

(ert-deftest emacsvox-eww-dive-requires-a-renderable-section ()
  "A div marker without a source node must not open an empty view."
  (emacsvox-test--eww-filter-page
   "<div><p>Visible</p></div>"
   (lambda ()
     (search-forward "Vis")
     (let ((inhibit-read-only t) (page eww-data) (here (point)))
       (remove-text-properties (point-min) (point-max) '(eww-dom nil))
       (should (memq 'div (emacsvox-eww-here-tags)))
       (should-error (call-interactively (key-binding (kbd "C-d"))) :type 'user-error)
       (should (eq page eww-data))
       (should (= here (point)))
       (should (string-search "Visible" (buffer-string)))))))

(ert-deftest emacsvox-eww-media-keys-reach-the-nearest-playable-link ()
  "Visit each clip in page order.  Semicolon must play that clip."
  (let ((shr-use-xwidgets-for-media nil)
        (shr-use-fonts nil))
    (emacsvox-test--eww-filter-page
     (concat "<p>Start</p><p>One <video src='first.mp4'></video></p>"
             "<p>Two <audio src='second.ogg'></audio>"
             "<audio><source src='third.ogg' type='audio/ogg'></audio></p><p>End</p>")
     (lambda ()
       (let ((next (key-binding (kbd ";")))
             (previous (key-binding (kbd "M-;")))
             played)
         (cl-letf (((symbol-function 'emacsvox-empv-play-url)
                    (lambda (url) (setq played (file-name-nondirectory url)))))
           (cl-labels
               ((visit (command clip)
                  (emacsvox-test--eww-output (lambda () (call-interactively command)))
                  (should (looking-at "\\[\\(video\\|audio\\)\\]"))
                  (should (eq (key-binding (kbd ";")) 'emacsvox-eww-play-audio/video))
                  (setq played nil)
                  (emacsvox-test--eww-output
                   (lambda () (call-interactively (key-binding (kbd ";")))))
                  (should (equal played clip)))
                (boundary (command)
                  (let ((start (point)))
                    (should-error (call-interactively command) :type 'user-error)
                    (should (= start (point))))))
             (visit next "first.mp4")
             (forward-char 2)
             (boundary previous)
             (visit next "second.ogg")
             (visit next "third.ogg")
             (boundary next)
             (goto-char (point-max))
             (visit previous "third.ogg")
             (forward-char 2)
             (visit previous "second.ogg")
             (visit previous "first.mp4")
             (boundary previous))))))))

(ert-deftest emacsvox-eww-media-skips-missing-and-blank-sources ()
  "A placeholder with no source must never offer the page itself for playback."
  (let ((shr-use-xwidgets-for-media nil))
    (emacsvox-test--eww-filter-page
     (concat "<p>Start</p><p><audio></audio><video src=' '></video></p>"
             "<p>Clip <audio src='real.ogg'></audio></p>")
     (lambda ()
       (let ((next (key-binding (kbd ";"))))
         (dolist (name '("audio" "video"))
           (search-forward name)
           (should-not (eq (key-binding (kbd ";")) 'emacsvox-eww-play-audio/video)))
         (goto-char (point-min))
         (emacsvox-test--eww-output (lambda () (call-interactively next)))
         (should (equal (file-name-nondirectory (get-text-property (point) 'shr-url))
                        "real.ogg")))))))

(ert-deftest emacsvox-eww-media-play-requires-an-actual-destination ()
  "Refuse an empty media tag and still play a regular link on request."
  (emacsvox-test--eww-filter-page
   "<p>Start</p><audio></audio><p><a href='track.mp3'>Sound</a></p>"
   (lambda ()
     (let (played)
       (cl-letf (((symbol-function 'emacsvox-empv-play-url)
                  (lambda (url) (push (file-name-nondirectory url) played))))
         (dolist (word '("Sta" "[aud" "Soun"))
           (search-forward word)
           (let ((wire (car (emacsvox-test--eww-output
                             (lambda ()
                               (call-interactively #'emacsvox-eww-play-audio/video))))))
             (if (equal word "Soun")
                 (progn
                   (should (equal played '("track.mp3")))
                   (should (string-match-p "button" wire)))
               (should-not played)
               (should-not (string-match-p "button" wire))))))))))

(ert-deftest emacsvox-eww-exclusions-keep-unrelated-controls-and-line-breaks ()
  "Removing a paragraph keeps other content, including empty HTML elements."
  (let ((shr-inhibit-images t) (shr-use-fonts nil))
    (emacsvox-test--eww-filter-page
     (concat "<p id='extra'>Discard</p><p>Before<br>After</p>"
             "<img alt='Picture' src='small.png'><audio src='clip.ogg'></audio>"
             "<form><input type='text' value='Editable'>"
             "<input type='password' value='MaskedValue'></form><p>End</p>")
     (lambda ()
       (let* ((result (emacsvox-test--eww-filter "M-i" '("extra")))
              (dom (emacsvox-eww-current-dom)))
         (should-not (string-search "Discard" (buffer-string)))
         (should (string-search "Before\nAfter" (buffer-string)))
         (should (equal (mapcar (lambda (tag) (length (dom-by-tag dom tag)))
                                '(br img audio input))
                        '(1 1 1 2)))
         (save-excursion
           (should (search-forward "Editable" nil t))
           (should (get-text-property (1- (point)) 'eww-form)))
         (when (display-graphic-p)
           (dolist (word '("Picture" "Editable" "hidden password"))
             (should (string-search word (car result))))
           (should-not (string-match-p "Discard\\|MaskedValue" (car result))))
         (emacsvox-test--eww-filter "M-e" '("img"))
         (should-not (dom-by-tag (emacsvox-eww-current-dom) 'img))
         (should (string-search "Editable" (buffer-string))))))))

(ert-deftest emacsvox-eww-filter-offers-each-class-without-blank-choices ()
  "Offer the same class names that filtering can recognise."
  (dolist (key '("C" "M-c" "A" "M-a"))
    (emacsvox-test--eww-filter-page
     (concat "<p class='  red&#9;blue&#10;green  red  '>Selected</p>"
             "<p class='blueberry'>Other</p>")
     (lambda ()
       (emacsvox-eww-prepare-eww)
       (should (equal (sort (copy-sequence eww-class-cache) #'string-lessp)
                      '("blue" "blueberry" "green" "red")))
       (let* ((answers (if (member key '("A" "M-a")) '("class" "blue") '("blue")))
              (result (emacsvox-test--eww-filter key answers))
              (words (if (member key '("C" "A")) '("Selected" "Other") '("Other" "Selected"))))
         (should (equal (split-string (buffer-string)) (list (car words))))
         (when (display-graphic-p)
           (should (string-search (car words) (car result)))
           (should-not (string-search (cadr words) (car result)))))))))

(ert-deftest emacsvox-eww-filter-matches-the-offered-attribute-value ()
  "Positive and negative filters agree on a complete multiword value."
  (pcase-dolist
      (`(,key ,answers ,expected)
       '(("R" ("switch button") "Combined")
         ("A" ("role" "switch button") "Combined")
         ("A" ("role" "button") "Single")
         ("M-r" ("button") "Combined")
         ("M-r" ("switch button") "Single")
         ("M-a" ("role" "switch button") "Single")
         (eww-view-dom-not-having-itemprop ("author editor") "Single")
         (eww-view-dom-not-having-property ("first second") "Single")))
    (emacsvox-test--eww-filter-page
     (concat "<p role='switch button' itemprop='author editor' property='first second'>"
             "Combined</p><p role='button' itemprop='author' property='first'>Single</p>")
     (lambda ()
       (let ((result (emacsvox-test--eww-filter key answers)))
         (should (equal (split-string (buffer-string)) (list expected)))
         (when (display-graphic-p)
           (should (string-search expected (car result)))
           (should-not (string-search (if (equal expected "Single") "Combined" "Single")
                                      (car result)))))))))

(ert-deftest emacsvox-eww-field-refresh-keeps-masks-and-explicit-voices ()
  "Pasted words retain their speech settings after EWW pads the field."
  (require 'emacsvox-test-speech)
  (let ((shr-width 70) (shr-use-fonts nil)
        (select-enable-primary nil) (select-enable-clipboard nil)
        (interprogram-paste-function nil))
    (dolist (property '(secret emacsvox-aural--password-source))
      (emacsvox-test--eww-filter-page
       "<form><p>Fruit <input type='text' name='fruit' size='30'></p></form>"
       (lambda ()
         (let* ((start (text-property-any (point-min) (point-max) 'local-map eww-text-map))
                (voice-lock-mode t)
                (value (concat "Red " (propertize "Pear" property
                                                 (if (eq property 'secret) t 'completion-prefix))
                               " " (propertize "Lime" 'personality 'inaudible)
                               " " (propertize "Jam" 'personality 'voice-animate)))
                (kill-ring (list value))
                (kill-ring-yank-pointer kill-ring))
           (goto-char start)
           (dolist (command '(yank self-insert-command))
             (let ((last-command-event ?s))
               (emacsvox-test--command-output command))
             (when (bound-and-true-p eww--change-tracker-id)
               (eww--track-changes eww--change-tracker-id))
             (let* ((result (emacsvox-test--command-output #'emacsvox-speak-line))
                    (wire (car result)))
               (should (equal (buffer-substring-no-properties start (+ start (length value))) value))
               (should (string-search "Red" wire))
               (should (string-search "Jam" wire))
               (should (string-search "Pear" wire))
               (should-not (string-search "Pear" (format "%S" (cdr result))))
               (should-not (string-search "Lime" wire))
               (should (eq (get-text-property (+ start 4) property)
                           (get-text-property 4 property value)))
               (should (eq (get-text-property (+ start 14) 'personality) 'voice-animate))))))))))

(ert-deftest emacsvox-eww-field-refresh-keeps-the-mask-on-its-own-word ()
  "Formatting taken from the first letter must not hide the rest of a field."
  (require 'emacsvox-test-speech)
  (emacsvox-test--eww-filter-page
   "<form><p>Fruit <input type='text' name='fruit' value='Pear Jam' size='20'></p></form>"
   (lambda ()
     (let ((start (text-property-any (point-min) (point-max) 'local-map eww-text-map)))
       (goto-char (+ start 8))
       (put-text-property start (+ start 4) 'secret t)
       (when (bound-and-true-p eww--change-tracker-id)
         (eww--track-changes eww--change-tracker-id))
       (let ((result (emacsvox-test--command-output #'emacsvox-speak-line)))
         (should (string-search "Jam" (car result)))
         (should (string-search "Pear" (car result)))
         (should-not (string-search "Pear" (format "%S" (cdr result)))))))))

(ert-deftest emacsvox-eww-field-properties-mask-only-the-marked-words ()
  "Keep a marked word visible on copy but leave it out of saved feedback."
  (require 'emacsvox-test-speech)
  (require 'descr-text)
  (unless (fboundp 'emacsvox-show-property-at-point) (load "emacsvox-wizards"))
  (dolist (kind '(text overlay public))
    (emacsvox-test--eww-filter-page
     "<form><p>Fruit <input name='fruit' type='text' value='Red Pear Jam' size='24'></p></form>"
     (lambda ()
       (let* ((start (text-property-any (point-min) (point-max) 'local-map eww-text-map))
              (expected (if (eq kind 'public) "Red Pear Jam" "Red hidden password Jam"))
              (emacsvox-speak-messages t)
              (select-enable-primary nil) (select-enable-clipboard nil)
              (interprogram-cut-function nil))
         (goto-char (1+ start))
         (pcase kind
           ('text (put-text-property (+ start 4) (+ start 8) 'secret t))
           ('overlay (overlay-put (make-overlay (+ start 4) (+ start 8)) 'secret t)))
         (when (bound-and-true-p eww--change-tracker-id)
           (eww--track-changes eww--change-tracker-id))
         (dolist (property '(field eww-form))
           (let* ((completing-read-function (lambda (&rest _) (symbol-name property)))
                  (emacsvox-last-message nil) (kill-ring nil) (kill-ring-yank-pointer nil)
                  (result (emacsvox-test--command-output #'emacsvox-show-property-at-point)))
             (should (string-search "Red Pear Jam" (car kill-ring)))
             (should (string-search expected (emacsvox-aural--replay-copy (car kill-ring))))
             (when (display-graphic-p)
               (should (string-search "Red Pear Jam" (car result)))
               (unless (eq kind 'public)
                 (emacsvox-test--check-live-only result "Pear")))
             (should (equal "Red Pear Jam" (plist-get (get-text-property start property) :value)))))
         (let ((source (current-buffer)))
           (with-temp-buffer
             (let ((output (current-buffer)))
               (save-current-buffer (describe-text-properties (1+ start) output source)))
             (goto-char (point-min))
             (search-forward "eww-form")
             ;; A narrow window stores the whole value on a Show button.
             (let ((report (if (search-forward "[Show]" (line-end-position) t)
                               (let (text)
                                 (cl-letf (((symbol-function 'pp-display-expression)
                                            (lambda (value &rest _)
                                              (with-temp-buffer
                                                (let ((standard-output (current-buffer)))
                                                  (pp value)
                                                  (setq text (buffer-string)))))))
                                   (button-activate (button-at (1- (point)))))
                                 text)
                             (buffer-string))))
               (should (string-search "Red Pear Jam" report))
               (should (string-search expected (emacsvox-aural--replay-copy report)))))))))))

(ert-deftest emacsvox-eww-field-properties-during-a-delete ()
  "Do not copy a deleted word while EWW still has the old field value."
  (require 'emacsvox-test-speech)
  (require 'descr-text)
  (unless (fboundp 'emacsvox-show-property-at-point) (load "emacsvox-wizards"))
  (emacsvox-test--eww-filter-page
   "<form><p>Fruit <input name='fruit' type='text' value='Red Pear Jam' size='24'></p></form>"
   (lambda ()
     (let* ((start (text-property-any (point-min) (point-max) 'local-map eww-text-map))
            (source (current-buffer))
            (emacsvox-speak-messages t)
            (completing-read-function (lambda (&rest _) "field"))
            (select-enable-primary nil) (select-enable-clipboard nil)
            (interprogram-cut-function nil) (kill-ring nil) (kill-ring-yank-pointer nil))
       (goto-char (1+ start))
       (put-text-property (+ start 4) (+ start 8) 'secret t)
       (when (bound-and-true-p eww--change-tracker-id)
         (eww--track-changes eww--change-tracker-id))
       (delete-region (+ start 4) (+ start 9))
       (let* ((cached (plist-get (get-text-property start 'field) :value))
              (expected (if (equal cached "Red Jam") "Red Jam" "Update pending"))
              (result (emacsvox-test--command-output #'emacsvox-show-property-at-point)))
         (should (string-search expected (car kill-ring)))
         (should-not (string-search "Pear" (prin1-to-string (cons kill-ring result))))
         (with-temp-buffer
           (let ((output (current-buffer)))
             (save-current-buffer (describe-text-properties (1+ start) output source)))
           (should-not (string-search "Pear" (prin1-to-string (buffer-string))))))
       (when (bound-and-true-p eww--change-tracker-id)
         (eww--track-changes eww--change-tracker-id))
       (emacsvox-test--command-output #'emacsvox-show-property-at-point)
       (should (string-search "Red Jam" (car kill-ring)))))))

(ert-deftest emacsvox-eww-field-properties-allow-for-textarea-padding ()
  "Match each line of the property to the original part of a padded field."
  (require 'emacsvox-test-speech)
  (unless (fboundp 'emacsvox-show-property-at-point) (load "emacsvox-wizards"))
  (emacsvox-test--eww-filter-page
   "<form><textarea cols='24' rows='3' name='fruit'>Red\nPear Jam</textarea></form>"
   (lambda ()
     (let ((completing-read-function (lambda (&rest _) "eww-form"))
           (emacsvox-speak-messages t) (emacsvox-last-message nil)
           (select-enable-primary nil) (select-enable-clipboard nil)
           (interprogram-cut-function nil) (kill-ring nil) (kill-ring-yank-pointer nil))
       (goto-char (point-min))
       (search-forward "Pear")
       (overlay-put (make-overlay (- (point) 4) (point)) 'secret t)
       (search-backward "Red")
       (let ((out (emacsvox-test--command-output #'emacsvox-show-property-at-point)))
         (when (display-graphic-p) (emacsvox-test--check-live-only out "Pear"))
         (should (string-search "Red\nPear Jam" (car kill-ring)))
         (should (string-search "Red\nhidden password Jam"
                                (emacsvox-aural--replay-copy (car kill-ring)))))))))

(ert-deftest emacsvox-eww-immediate-review-of-a-password-edit-is-masked ()
  "Review the line before EWW's next display update and after it."
  (let ((shr-width 70) (shr-use-fonts nil))
    (dolist (type '("password" "text"))
      (dolist (method '(fill paste))
        (ert-info ((format "%s %s" type method))
          (emacsvox-test--eww-filter-page
           (format "<form><p>Name <input name='user' type='%s' size='20'></p></form><p>End</p>" type)
           (lambda ()
             (let* ((private (equal type "password"))
                    (value (if private "SampleValue" "Alex"))
                    (start (text-property-any (point-min) (point-max) 'local-map eww-text-map))
                    (kill-ring (list value))
                    (kill-ring-yank-pointer kill-ring)
                    (select-enable-clipboard nil)
                    (select-enable-primary nil)
                    output)
               (goto-char start)
               (setq output
                     (emacsvox-test--eww-output
                      (lambda ()
                        (if (eq method 'paste)
                            (call-interactively #'yank)
                          (cl-letf (((symbol-function 'read-char)
                                     (lambda (&rest _) (if private ?p ?u)))
                                    ((symbol-function 'url-user-for-url) (lambda (_) value))
                                    ((symbol-function 'url-password-for-url) (lambda (_) value)))
                            (call-interactively (key-binding [C-return]))))
                        (call-interactively #'emacsvox-speak-line))))
               (should (equal value (buffer-substring-no-properties start (+ start (length value)))))
               (when (bound-and-true-p eww--change-tracker-id)
                 (eww--track-changes eww--change-tracker-id))
               (dolist (result (list output (emacsvox-test--eww-output #'emacsvox-speak-line)))
                 (should (string-search "Name" (car result)))
                 (should-not (string-search "SampleValue" (car result)))
                 (should (string-search (if private "hidden password" "Alex") (car result))))))))))))

(ert-deftest emacsvox-eww-media-line-preserves-identity-across-password ()
  "Keep the media destination on both sides of a masked password field."
  (let ((shr-use-xwidgets-for-media nil) (shr-width 72) (shr-use-fonts nil))
    (emacsvox-test--eww-filter-page
     (concat "<p>Start</p><form><p>Unlock "
             "<input type='password' name='key' value='Fjord' size='5'> "
             "<audio src='intro.ogg'></audio></p></form>")
     (lambda ()
       (let* ((jump (key-binding (kbd ";")))
              (output (emacsvox-test--eww-output (lambda () (call-interactively jump))))
              (wire (car output)) (plans (cadr output))
              (id (list 'eww-media 'audio (point))))
         (should (string-search "Unlock" wire))
         (should (string-search "hidden password" wire))
         (should (string-search "Press semicolon" wire))
         (should-not (string-search "Fjord" (prin1-to-string output)))
         (should (equal (delete-dups (mapcar #'emacsvox-aural-concrete-plan-object-id plans))
                        (list id))))))))

(ert-deftest emacsvox-eww-media-hint-follows-the-line-on-the-main-speaker ()
  "Deliver the movement cue, the destination and its hint together."
  (let ((shr-use-xwidgets-for-media nil) (shr-width 64) (shr-use-fonts nil))
    (emacsvox-test--eww-filter-page
     (concat "<p>Start</p><p>First <video src='one.mp4'></video></p>"
             "<p>Second <audio src='two.ogg'></audio></p><p>End</p>")
     (lambda ()
       (let ((next (key-binding (kbd ";"))) ids)
         (dolist (step (list (list next "First" 'video) (list next "Second" 'audio t)
                             (list (key-binding (kbd "M-;")) "First" 'video)))
           (let* ((output (emacsvox-test--eww-output
                           (lambda ()
                             (let ((tts-notify-process
                                    (when (nth 3 step)
                                      (make-pipe-process :name "eww-hint" :noquery t))))
                               (unwind-protect (call-interactively (car step))
                                 (when tts-notify-process
                                   (emacsvox-aural-flush-pending-deliveries tts-notify-process)
                                   (delete-process tts-notify-process)))))))
                  (wire (car output))
                  (plans (cadr output))
                  (id (list 'eww-media (nth 2 step) (point))))
             (should (string-match "^s$" wire))
             (should-not (string-match-p "^s$" wire (match-end 0)))
             (should (string-match "large-movement" wire (match-end 0)))
             (should (string-match (cadr step) wire (match-end 0)))
             (should (string-match "Press semicolon" wire (match-end 0)))
             (should (string-match "to play" wire (match-end 0)))
             (should-not (string-match-p "Press" wire (match-end 0)))
             (should (= 1 (cl-count "d" (split-string wire "\n") :test #'equal)))
             (should (memq 'focus-entered
                           (plist-get (emacsvox-aural-concrete-plan-facts (car plans))
                                      :events)))
             (should (eq 'navigation
                         (plist-get (emacsvox-aural-concrete-plan-context (car plans))
                                    :occasion)))
             (dolist (plan plans)
               (should (eq 'eww (plist-get (emacsvox-aural-concrete-plan-context plan)
                                           :module)))
               (should (equal id (emacsvox-aural-concrete-plan-object-id plan))))
             (push id ids)))
         (should (equal (car ids) (nth 2 ids)))
         (should-not (equal (car ids) (cadr ids))))))))

(ert-deftest emacsvox-eww-restore-keeps-the-original-page-and-position ()
  "Restore the entire page from a filter, then go forward to the result."
  (skip-unless (libxml-available-p))
  (ert-with-temp-directory directory
    (save-window-excursion
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (let ((eww-mode-hook nil)
              (eww-auto-rename-buffer nil) (emacsvox-eww-rename-buffer nil)
              (eww-retrieve-command nil) (emacsvox-eww-post-hook nil)
              (page (expand-file-name "example.html" directory))
              (other (expand-file-name "other.html" directory))
              position)
          (eww-mode)
          (with-temp-file other
            (insert "<html><head><title>Other</title></head><body>Old page</body></html>"))
          (with-temp-file page
            (insert "<html><head><title>News</title></head><body>"
                    "<p id='keep'>Article</p><p id='drop'>Footer</p></body></html>"))
          (emacsvox-test--eww-output
           (lambda ()
             (eww-open-file other)
             (eww-open-file page)
             (search-forward "Foo")
             (setq position (point))
             (cl-letf (((symbol-function 'completing-read)
                        (lambda (_prompt choices &rest _)
                          (should (member "drop" choices))
                          "keep")))
               (call-interactively #'eww-view-dom-having-id))))
          (should (string-search "Article" (buffer-string)))
          (should-not (string-search "Footer" (buffer-string)))
          (should (equal (emacsvox-test--eww-filter-choices 'eww-view-dom-having-id)
                         '("keep")))
          (let ((wire (car (emacsvox-test--eww-output
                            (lambda () (call-interactively #'emacsvox-eww-restore))))))
            (should (equal (emacsvox-eww-current-title) "News"))
            (should (string-search "Footer" (buffer-string)))
            (should (= position (point)))
            (when (display-graphic-p)
              (should (string-search "News" wire))
              (should-not (string-search "Other" wire))))
          (emacsvox-test--eww-output
           (lambda () (call-interactively #'eww-forward-url)))
          (should (string-search "Article" (buffer-string)))
          (should-not (string-search "Footer" (buffer-string)))
          (should (equal (emacsvox-test--eww-filter-choices 'eww-view-dom-having-id)
                         '("keep"))))))))

(ert-deftest emacsvox-eww-restore-with-no-history-leaves-page-intact ()
  "At the history boundary keep the current page without a reload."
  (with-temp-buffer
    (let ((eww-mode-hook nil))
      (eww-mode))
    (let ((page (list :title "Only" :url "file:///example.html"))
          reloaded)
      (setq-local eww-data page)
      (cl-letf (((symbol-function 'eww-reload)
                 (lambda (&rest _) (setq reloaded t))))
        (should-error (call-interactively #'emacsvox-eww-restore) :type 'user-error))
      (should-not reloaded)
      (should (eq page eww-data)))))

(defun emacsvox-test--eww-open-article (directory &optional short)
  "Visit two local pages from DIRECTORY, ending on a long or SHORT article."
  (let ((first (expand-file-name "old.html" directory))
        (page (expand-file-name "news.html" directory))
        (eww-mode-hook nil)
        (eww-auto-rename-buffer nil) (emacsvox-eww-rename-buffer nil)
        (eww-retrieve-command nil) (emacsvox-eww-post-hook nil))
    (eww-mode)
    (with-temp-file first
      (insert "<html><head><title>Other</title></head><body>Old page</body></html>"))
    (with-temp-file page
      (insert "<html><head><title>News</title></head><body>"
              "<nav><p id='menu'>Site menu</p></nav><article>"
              "<p id='article'>Local story. ")
      (unless short
        (dotimes (_ 20) (insert "This article has enough words for extraction. ")))
      (insert "</p></article><footer>Related links</footer></body></html>"))
    (emacsvox-test--eww-output
     (lambda () (eww-open-file first) (eww-open-file page)))))

(defun emacsvox-test--eww-check-reading (result first-word)
  "Check one opening sound before FIRST-WORD and EWW reading plans in RESULT."
  (pcase-let* ((`(,wire ,plans) result)
               (stop (string-search "s\n" wire))
               (open (string-search "open-object" wire))
               (speech (string-search first-word wire)))
    (should (and stop open speech (< stop open speech)))
    (should (= 1 (cl-count-if (lambda (line) (string-search "open-object" line))
                              (split-string wire "\n"))))
    (should-not (string-search "s\n" wire open))
    (should
     (cl-some (lambda (plan)
                (let ((context (emacsvox-aural-concrete-plan-context plan)))
                  (and (eq 'eww (plist-get context :module))
                       (eq 'continuous (plist-get context :occasion)))))
              plans))))

(ert-deftest emacsvox-eww-text-filter-finishes-the-matching-passage ()
  "Keep one opening sound and the matching words in the requested order."
  (dolist (reverse '(nil t))
    (emacsvox-test--eww-filter-page
     "<p>Match one</p><p>Excluded</p><p>Match two</p>"
     (lambda ()
       (let* ((current-prefix-arg (and reverse '(4)))
              (result
               (emacsvox-test--eww-output
                (lambda ()
                  (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "p"))
                            ((symbol-function 'read-from-minibuffer) (lambda (&rest _) "Match")))
                    (call-interactively (key-binding "M"))))))
              (wire (car result)) (first (if reverse "two" "one")))
         (emacsvox-test--eww-check-reading result first)
         (should (string-match first wire))
         (should (string-match-p (if reverse "one" "two") wire (match-end 0)))
         (should-not (string-match-p "Filtered\\|Excluded" wire))
         (should (string-suffix-p ": Filtered" (emacsvox-eww-current-title))))))))

(ert-deftest emacsvox-eww-filter-reads-with-one-opening-sound ()
  "An ID filter reads the selected passage after its cue."
  (skip-unless (display-graphic-p))
  (emacsvox-test--eww-filter-page
   "<p id='story'>First <strong>word</strong></p><p>Excluded</p>"
   (lambda ()
     (let ((result (emacsvox-test--eww-filter "I" '("story"))))
       (emacsvox-test--eww-check-reading result "First")
       (should (string-search "word" (car result)))
       (should-not (string-search "Excluded" (car result)))))))

(ert-deftest emacsvox-eww-readable-reports-only-a-new-view ()
  "Do not interrupt a failed extraction or keep fields from the full page."
  (skip-unless (libxml-available-p))
  (ert-with-temp-directory directory
    (save-window-excursion
      (dolist (short (if (fboundp 'eww-readable-dom) '(t nil) '(nil)))
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (emacsvox-test--eww-open-article directory short)
          (should (member "menu" (emacsvox-test--eww-filter-choices
                                  'eww-view-dom-having-id)))
          (let* ((result (emacsvox-test--eww-output
                          (lambda () (call-interactively #'eww-readable))))
                 (wire (car result)))
            (if short
                (progn
                  (should-not (plist-get eww-data :readable))
                  (should (string-search
                           "Site menu" (string-clean-whitespace (buffer-string))))
                  (should-not (string-search "open-object" wire))
                  (should-not (string-search "Local" wire)))
              (should (plist-get eww-data :readable))
              (when (display-graphic-p)
                (emacsvox-test--eww-check-reading result "Local"))
              (should (string-search "Local" wire))
              (should-not (string-search "menu" wire))
              (should (equal (emacsvox-test--eww-filter-choices
                              'eww-view-dom-having-id)
                             '("article"))))))))))

(ert-deftest emacsvox-eww-restore-readable-in-place-stays-on-the-article ()
  "Without article history, restore the full page locally and keep its point."
  (skip-unless (libxml-available-p))
  (ert-with-temp-directory directory
    (save-window-excursion
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (emacsvox-test--eww-open-article directory)
        (goto-char (point-min))
        (search-forward "menu")
        (let* ((eww-readable-adds-to-history nil)
               (position (point)) (address (eww-current-url))
               (saved (length eww-history)))
          (emacsvox-test--eww-output (lambda () (call-interactively #'eww-readable)))
          (should (plist-get eww-data :readable))
          (should-not (string-search "menu" (buffer-string)))
          (let ((wire (car (emacsvox-test--eww-output
                            (lambda () (call-interactively #'emacsvox-eww-restore))))))
            (should (equal address (eww-current-url)))
            (should (string-search "menu" (buffer-string)))
            (should (= position (point)))
            (should-not (plist-get eww-data :readable))
            (should-not (string-search "Local story" wire))
            (when (display-graphic-p)
              (should (string-search "News" wire))
              (should-not (string-search "Other" wire))))
          (should (= saved (length eww-history)))
          (emacsvox-test--eww-output (lambda () (call-interactively #'eww-back-url)))
          (should (equal "Other" (emacsvox-eww-current-title))))))))

(ert-deftest emacsvox-eww-history-restores-text-without-an-html-document ()
  "Back to plain text restores the line and clears the old HTML fields."
  (skip-unless (libxml-available-p))
  (ert-with-temp-directory directory
    (save-window-excursion
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (let ((eww-mode-hook nil)
              (eww-auto-rename-buffer nil) (emacsvox-eww-rename-buffer nil)
              (eww-header-line-format "%u")
              (eww-retrieve-command nil) (emacsvox-eww-post-hook nil)
              (plain (expand-file-name "notes.txt" directory))
              (page (expand-file-name "article.html" directory)))
          (eww-mode)
          (with-temp-file plain (insert "First line\nReading here\n"))
          (with-temp-file page
            (insert "<html><head><title>News</title></head><body>"
                    "<p id='story'>Story</p></body></html>"))
          (emacsvox-test--eww-output
           (lambda ()
             (eww-open-file plain)
             (goto-char (point-min))
             (forward-line)
             (eww-open-file page)))
          (should (equal (emacsvox-test--eww-filter-choices 'eww-view-dom-having-id)
                         '("story")))
          (let ((wire (car (emacsvox-test--eww-output
                            (lambda () (call-interactively #'eww-back-url))))))
            (should (looking-at "Reading here"))
            (should-not (emacsvox-eww-current-dom))
            (should-not eww-id-cache)
            (when (display-graphic-p)
              (should (string-search "notes.txt" wire))))
          (emacsvox-test--eww-output (lambda () (call-interactively #'eww-forward-url)))
          (should (equal (emacsvox-test--eww-filter-choices 'eww-view-dom-having-id)
                         '("story"))))))))

(ert-deftest emacsvox-eww-history-updates-only-automatic-buffer-names ()
  "Back and Forward keep buffer feedback in step with the visible page."
  (skip-unless (libxml-available-p))
  (ert-with-temp-directory directory
    (save-window-excursion
      (dolist (rename '(auto off manual))
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (let ((eww-mode-hook nil)
                (eww-auto-rename-buffer nil)
                (emacsvox-eww-rename-buffer (not (eq rename 'off)))
                (eww-retrieve-command nil) (emacsvox-eww-post-hook nil)
                (first (expand-file-name "start.html" directory))
                (second (expand-file-name "next.html" directory))
                (start (generate-new-buffer-name "First story"))
                (next (generate-new-buffer-name "Next story"))
                (initial (buffer-name)))
            (eww-mode)
            (dolist (pair (list (cons first start) (cons second next)))
              (with-temp-file (car pair)
                (insert (format "<html><head><title>%s</title></head><body>News</body></html>"
                                (cdr pair)))))
            (emacsvox-test--eww-output
             (lambda ()
               (eww-open-file first)
               (should (equal (buffer-name) (if (eq rename 'off) initial start)))
               (eww-open-file second)
               (when (eq rename 'manual)
                 (setq initial (rename-buffer "Reading list" t)))
               (call-interactively #'eww-back-url)
               (should (equal (emacsvox-eww-current-title) start))
               (should (equal (buffer-name) (if (eq rename 'auto) start initial)))
               (when (eq rename 'auto)
                 (let ((wire (car (emacsvox-test--eww-output
                                   (lambda ()
                                     (call-interactively #'emacsvox-speak-mode-line))))))
                   (should (string-search start wire))
                   (should-not (string-search next wire))))
               (call-interactively #'eww-forward-url)
               (should (equal (emacsvox-eww-current-title) next))
               (should (equal (buffer-name) (if (eq rename 'auto) next initial)))))))))))

(ert-deftest emacsvox-eww-reload-does-not-silence-the-next-page ()
  "A local, failed or pending reload leaves another buffer's title audible."
  (skip-unless (and (display-graphic-p) (libxml-available-p)))
  (ert-with-temp-directory directory
    (save-window-excursion
      (dolist (kind '(local failed pending))
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (emacsvox-test--eww-open-article directory)
          (let ((eww-header-line-format "%t ")
                (eww-auto-rename-buffer nil) (emacsvox-eww-rename-buffer nil)
                (emacsvox-eww-post-hook nil)
                (eww-retrieve-command nil)
                callback arguments)
            (when (eq kind 'pending)
              (plist-put eww-data :url "https://example.invalid/news"))
            (when (eq kind 'failed)
              (plist-put eww-data :dom nil))
            (let ((current-prefix-arg (unless (eq kind 'pending) '(4))))
              (cl-letf (((symbol-function 'eww-retrieve)
                         (lambda (_url function args)
                           (setq callback function arguments args))))
                (if (eq kind 'failed)
                    (should-error (call-interactively #'eww-reload))
                  (call-interactively #'eww-reload))))
            (with-temp-buffer
              (switch-to-buffer (current-buffer))
              (eww-mode)
              (let ((wire (car (emacsvox-test--eww-output
                                (lambda ()
                                  (eww-open-file
                                   (expand-file-name "old.html" directory)))))))
                (should (string-search "Other" wire))))
            (when (eq kind 'pending)
              (should callback)
              (switch-to-buffer (current-buffer))
              (let ((wire (car (emacsvox-test--eww-output
                                (lambda ()
                                  (with-temp-buffer
                                    (insert "Content-type: text/html\n\n"
                                            "<html><head><title>Updated</title></head>"
                                            "<body>New copy</body></html>")
                                    (goto-char (point-min))
                                    (apply callback nil arguments)))))))
                (should (equal "Updated" (emacsvox-eww-current-title)))
                (should-not (string-search "Updated" wire))))))))))

(defun emacsvox-test--eww-check-page-title (result title)
  "Check the spoken destination and navigation plan in RESULT for TITLE."
  (pcase-let ((`(,wire ,plans) result))
    (should (= (cl-count-if (lambda (s) (string-search "open-object" s))
                            (split-string wire "\n")) 1))
    (should-not (string-search "untitled" wire))
    (let ((stop (string-search "s\n" wire))
          (open (string-search "open-object" wire))
          (item (string-search "item.ogg" wire))
          (speech (string-search title wire)))
      (should (and stop open item speech (< stop open item speech))))
    (should (= (cl-count-if (lambda (s) (string-search title s))
                            (split-string wire "\n")) 1))
    (should (cl-some
             (lambda (plan)
               (let ((context (emacsvox-aural-concrete-plan-context plan)))
                 (and (eq 'eww (plist-get context :module))
                      (eq 'navigation (plist-get context :occasion))
                      (memq 'focus-entered
                            (plist-get (emacsvox-aural-concrete-plan-facts plan)
                                       :events)))))
             plans))))

(ert-deftest emacsvox-eww-related-pages-announce-the-rendered-title-once ()
  "Next, Previous, Up and Top announce one heading even if retrieval waits."
  (skip-unless (and (display-graphic-p) (libxml-available-p)))
  (ert-with-temp-directory directory
    (save-window-excursion
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (let ((eww-mode-hook nil) (eww-header-line-format "%t ")
              (eww-auto-rename-buffer nil) (emacsvox-eww-rename-buffer nil)
              (eww-retrieve-command nil) (emacsvox-eww-post-hook nil)
              (first (expand-file-name "first.html" directory))
              (second (expand-file-name "second.html" directory)))
          (eww-mode)
          (with-temp-file first
            (insert "<html><head><title>First</title>")
            (dolist (rel '("next" "prev" "up" "start"))
              (insert (format "<link rel='%s' href='second.html'>" rel)))
            (insert "</head><body>Introduction</body></html>"))
          (with-temp-file second
            (insert "<html><head><title>Second</title></head><body>Story</body></html>"))
          (dolist (delay '(nil t))
            (dolist (command '(eww-next-url eww-previous-url eww-up-url eww-top-url))
              (emacsvox-test--eww-output (lambda () (eww-open-file first)))
              (let ((fetch (symbol-function 'eww-retrieve)) pending result)
                (cl-letf (((symbol-function 'eww-retrieve)
                           (lambda (&rest args)
                             (if delay (setq pending args) (apply fetch args)))))
                  (setq result (emacsvox-test--eww-output
                                (lambda () (call-interactively command)))))
                (when delay
                  (should pending)
                  (should-not (string-search "untitled" (car result)))
                  (should-not (string-search "First" (car result)))
                  (setq result (emacsvox-test--eww-output
                                (lambda () (apply fetch pending)))))
                (emacsvox-test--eww-check-page-title result "Second"))
              (emacsvox-test--eww-check-page-title
               (emacsvox-test--eww-output (lambda () (call-interactively #'eww-back-url)))
               "First")
              (emacsvox-test--eww-check-page-title
               (emacsvox-test--eww-output (lambda () (call-interactively #'eww-forward-url)))
               "Second"))))))))

(ert-deftest emacsvox-eww-marks-save-keeps-unsaved-edits-and-working-marks ()
  "Periodic saves skip unsaved edits.  Explicit changes report the conflict."
  (ert-with-temp-directory directory
    (let* ((noninteractive nil)
           (emacsvox-eww-marks-file (expand-file-name "eww-marks" directory))
           (emacsvox-eww-marks (make-hash-table :test #'equal))
           (mark (make-emacsvox-eww-mark :type 'epub :book "book.epub"
                                         :point 12 :name "Place"))
           (editor (find-file-noselect emacsvox-eww-marks-file)))
      (unwind-protect
          (progn
            (puthash "Place" mark emacsvox-eww-marks)
            (with-current-buffer editor (insert ";; Manual edits\n"))
            (emacsvox-eww-marks-save)
            (should-error (emacsvox-eww-delete-mark "Place") :type 'user-error)
            (should (eq (gethash "Place" emacsvox-eww-marks) mark))
            (should-not (file-exists-p emacsvox-eww-marks-file))
            (with-current-buffer editor
              (should (buffer-modified-p))
              (should (equal (buffer-string) ";; Manual edits\n"))
              (save-buffer))
            (with-temp-file emacsvox-eww-marks-file (insert ";; Newer marks\n"))
            (let ((err (should-error (emacsvox-eww-delete-mark "Place") :type 'user-error)))
              (should (equal (error-message-string err) "EWW marks file changed on disk")))
            (should (eq (gethash "Place" emacsvox-eww-marks) mark))
            (should (equal (with-current-buffer editor (buffer-string)) ";; Manual edits\n"))
            (with-temp-buffer
              (insert-file-contents emacsvox-eww-marks-file)
              (should (equal (buffer-string) ";; Newer marks\n"))))
        (when (buffer-live-p editor)
          (with-current-buffer editor (set-buffer-modified-p nil) (kill-buffer)))))))

(ert-deftest emacsvox-eww-bookmarks-and-history-announce-destinations-once ()
  "Read list entries and finished pages, including deferred bookmark visits."
  (skip-unless (and (display-graphic-p) (libxml-available-p)))
  (require 'emacsvox-test-speech)
  (let ((lists '("*eww bookmarks*" "*eww history*")))
    (when (cl-some #'get-buffer lists)
      (ert-skip "This check needs unused EWW lists"))
    (ert-with-temp-directory eww-bookmarks-directory
      (save-window-excursion
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (let* ((eww-mode-hook nil) (eww-header-line-format "%t ")
                 (eww-auto-rename-buffer nil) (emacsvox-eww-rename-buffer nil)
                 (eww-retrieve-command nil) (emacsvox-eww-post-hook nil)
                 (emacsvox-speak-messages nil)
                 (eww-bookmarks
                  (cl-loop for title in '("Apples" "Mango")
                           for path = (expand-file-name (concat title ".html")
                                                        eww-bookmarks-directory)
                           do (with-temp-file path
                                (insert "<html><head><title>" title "</title></head>"
                                        "<body>Chapter contents</body></html>"))
                           collect (list :url (concat "file://" path) :title title))))
            (unwind-protect
                (progn
                  (eww-write-bookmarks)
                  (eww-mode)
                  (emacsvox-test--eww-output
                   (lambda () (eww-browse-url (plist-get (car eww-bookmarks) :url))))
                  (dolist (delay '(nil t))
                    (let ((row (emacsvox-test--command-output 'eww-list-bookmarks)))
                      (should (string-search "Apples" (car row)))
                      (should (= 1 (length (cadr row)))))
                    (dolist (cmd '(eww-bookmark-browse eww-next-bookmark eww-previous-bookmark))
                      (let ((fetch (symbol-function 'eww-retrieve)) pending out)
                        (cl-letf (((symbol-function 'eww-retrieve)
                                   (lambda (&rest args)
                                     (if delay (setq pending args) (apply fetch args)))))
                          (setq out (emacsvox-test--command-output cmd)))
                        (when delay
                          (should pending)
                          (should-not (cadr out))
                          (setq out (emacsvox-test--eww-output (lambda () (apply fetch pending)))))
                        (should (= 1 (length (cadr out))))
                        (should (string-search (if (eq cmd 'eww-bookmark-browse)
                                                   "open-object" "select-object")
                                               (car out)))
                        (should (string-search (if (eq cmd 'eww-next-bookmark)
                                                   "Mango" "Apples")
                                               (car out)))
                        (should-not (string-search "Chapter" (car out)))))
                    (let ((row (emacsvox-test--command-output 'eww-list-histories)))
                      (should (string-search "Mango" (car row)))
                      (should (= 1 (length (cadr row))))
                      (should-not (string-search "Chapter" (prin1-to-string row))))
                    (forward-line 1)
                    (emacsvox-test--eww-check-page-title
                     (emacsvox-test--command-output 'eww-history-browse) "Apples")))
              (dolist (name lists)
                (when-let* ((list-buffer (get-buffer name))) (kill-buffer list-buffer))))))))))

(ert-deftest emacsvox-eww-history-list-keeps-private-titles-live-only ()
  "Leave marked text and the saved page out of records for the history list."
  (require 'emacsvox-test-speech)
  (skip-unless (not (get-buffer "*eww history*")))
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (eww-mode)
      (setq-local eww-history (list (list :title (concat "Red " (propertize "Pears" 'secret t))
                                          :text "Saved page contents" :url "https://example.test/")))
      (unwind-protect
          (let ((out (emacsvox-test--command-output 'eww-list-histories)))
            (emacsvox-test--check-live-only out "Pears")
            (should-not (string-search "Saved page contents" (prin1-to-string out))))
        (when-let* ((buf (get-buffer "*eww history*"))) (kill-buffer buf))))))

(ert-deftest emacsvox-eww-bookmark-edit-cues-match-the-saved-list ()
  "Do not confirm a declined bookmark or a deletion that left the list intact."
  (require 'emacsvox-test-speech)
  (skip-unless (not (get-buffer "*eww bookmarks*")))
  (ert-with-temp-directory eww-bookmarks-directory
    (save-window-excursion
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (eww-mode)
        (setq-local eww-data '(:title "Fruit" :url "https://example.test/fruit"))
        (let ((eww-bookmarks nil) (eww-bookmark-kill-ring nil)
              (emacsvox-speak-messages nil) accept)
          (unwind-protect
              (progn
                (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) accept)))
                  (should-not (cadr (emacsvox-test--command-output 'eww-add-bookmark)))
                  (should-not eww-bookmarks)
                  (setq accept t)
                  (should (string-search "mark-object"
                                         (car (emacsvox-test--command-output 'eww-add-bookmark)))))
                (eww-list-bookmarks)
                ;; Re-reading replaces the entries without rebuilding the rows.
                (eww-read-bookmarks)
                (should-not (cadr (emacsvox-test--command-output 'eww-bookmark-kill)))
                (should eww-bookmark-kill-ring)
                (eww-list-bookmarks)
                (should (string-search "delete-object"
                                       (car (emacsvox-test--command-output 'eww-bookmark-kill))))
                (eww-read-bookmarks)
                (should-not eww-bookmarks))
            (when-let* ((buf (get-buffer "*eww bookmarks*"))) (kill-buffer buf))))))))

(defun emacsvox-test--eww-form-page ()
  "Render a local form with real EWW input properties."
  (let ((shr-external-rendering-functions
         '((form . eww-tag-form) (input . eww-tag-input) (select . eww-tag-select))))
    (emacsvox-test--eww-page
     '(div nil (p nil "First")
           (form nil
                 (input ((type . "hidden") (name . "token") (value . "Internal")))
                 (input ((type . "checkbox") (name . "notice"))) "Notify" (br nil)
                 (input ((type . "radio") (name . "fruit") (value . "a") (checked . "checked")))
                 "Apples" (br nil)
                 (input ((type . "radio") (name . "fruit") (value . "b"))) "Plums" (br nil)
                 (select ((name . "pick"))
                         (option ((value . "1")) "Melon") (option ((value . "2")) "Lemon"))
                 (input ((type . "text") (value . "Red Pears") (size . "14")))
                 (input ((type . "password") (value . "Private") (size . "10")))
                 (input ((type . "submit") (value . "Save"))))
           (p nil "Following")))))

(ert-deftest emacsvox-eww-tab-reads-one-control-and-protects-field-values ()
  "Move both ways through controls without reading adjacent or hidden values."
  (require 'emacsvox-test-speech)
  (with-temp-buffer
    (emacsvox-test--eww-form-page)
    (save-excursion
      (search-forward "Pears")
      (overlay-put (make-overlay (match-beginning 0) (match-end 0)) 'secret t))
    (let ((labels '("Notify unchecked" "Apples checked" "Plums unchecked" "Melon"
                    "Red Pears" "hidden password" "Save")))
      (dolist (cmd '(shr-next-link shr-previous-link))
        (dolist (label (if (eq cmd 'shr-next-link) labels (cdr (reverse labels))))
          (let* ((out (emacsvox-test--command-output cmd)) (wire (car out)))
            (should (string-search label wire))
            (should-not (string-match-p "Internal\\|Private\\|Following" (prin1-to-string out)))
            (when (equal label "Red Pears")
              (emacsvox-test--check-live-only out "Pears"))
            (dolist (other (remove label labels))
              (should-not (string-search other wire)))))))))

(ert-deftest emacsvox-eww-form-actions-confirm-only-changes ()
  "Read a changed control once.  Leave cancellation and reselection quiet."
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (emacsvox-test--eww-form-page)
      (let ((last-nonmenu-event nil) (emacsvox-speak-messages nil))
        (dolist (label '("Notify checked" "Notify unchecked" nil "Plums checked"))
          (unless (equal label "Notify unchecked") (shr-next-link))
          (let ((out (emacsvox-test--command-output 'eww-toggle-checkbox)))
            (if (null label)
                (should-not (cadr out))
              (should (= 1 (length (cadr out))))
              (should (string-search "button" (car out)))
              (should (string-search label (car out))))))
        (shr-next-link)
        (dolist (choice '(nil 1 2 2))
          (let* ((before (plist-get (get-text-property (point) 'eww-form) :value))
                 (out (cl-letf (((symbol-function 'popup-menu)
                                 (lambda (menu &rest _)
                                   (when choice (call-interactively (aref (nth choice menu) 1))))))
                        (emacsvox-test--command-output 'eww-change-select))))
            (if (and (equal choice 2) (equal before "1"))
                (progn
                  (should (= 1 (length (cadr out))))
                  (should (string-search "button" (car out)))
                  (should (string-search "Lemon" (car out))))
              (should-not (cadr out)))))
        (should (looking-at "Lemon"))))))

(ert-deftest emacsvox-eww-link-jump-reads-the-anchor-and-keeps-the-page ()
  "A fragment keeps the page available for later navigation, even in Emacs 30."
  (require 'emacsvox-test-speech)
  (emacsvox-test--eww-filter-page
   (concat "<p>Intro</p><p><a href='#target'>Next</a> <a href='#missing'>Missing</a></p>"
           "<h2 id='target'>Pears</h2><p>End</p>")
   (lambda ()
     (let ((last-nonmenu-event nil) (emacsvox-we-url-executor nil)
           (emacsvox-speak-messages nil) (dom (emacsvox-eww-current-dom)))
       (save-excursion
         (search-forward "Pears")
         (overlay-put (make-overlay (match-beginning 0) (match-end 0)) 'secret t))
       (dolist (label '("Intro" "Missing" "Next"))
         (goto-char (point-min))
         (search-forward label)
         (backward-char)
         (let ((out (emacsvox-test--command-output 'eww-follow-link)))
           (if (equal label "Next")
               (progn
                 (should (looking-at "Pears"))
                 (should (string-search "button" (car out)))
                 (should (= 1 (length (cadr out))))
                 (emacsvox-test--check-live-only out "Pears"))
             (should-not (cadr out))))
         (should (eq dom (emacsvox-eww-current-dom)))
         (should (equal "Example" (emacsvox-eww-current-title)))
         (emacsvox-eww-prepare-eww))
       (should (string-suffix-p "#target" (eww-current-url)))
       (emacsvox-test--eww-output (lambda () (eww-back-url)))
       (should (string-suffix-p "#missing" (eww-current-url)))
       (should (eq dom (emacsvox-eww-current-dom)))))))

(ert-deftest emacsvox-eww-link-opens-a-different-page-once ()
  "Keep the link cue with the title for immediate and deferred retrieval."
  (skip-unless (display-graphic-p))
  (ert-with-temp-directory directory
    (let ((other (expand-file-name "other.html" directory))
          (eww-header-line-format "%t ") (emacsvox-we-url-executor nil)
          (last-nonmenu-event nil))
      (with-temp-file other
        (insert "<html><head><title>Destination</title></head><body>Other</body></html>"))
      (dolist (delay '(nil t))
        (emacsvox-test--eww-filter-page
         (concat "<p>Start <a href='file://" other "'>Open</a></p>")
         (lambda ()
           (search-forward "Open")
           (backward-char)
           (let ((fetch (symbol-function 'eww-retrieve)) pending out)
             (cl-letf (((symbol-function 'eww-retrieve)
                        (lambda (&rest args)
                          (if delay (setq pending args) (apply fetch args)))))
               (setq out (emacsvox-test--eww-output
                          (lambda () (call-interactively #'eww-follow-link)))))
             (when delay
               (should pending)
               (should-not (cadr out))
               (setq out (emacsvox-test--eww-output (lambda () (apply fetch pending)))))
             (should (= 1 (length (cadr out))))
             (should (string-search "button" (car out)))
             (should (string-search "Destination" (car out)))
             (should-not (string-search "Example" (car out)))
             (should (equal "Destination" (emacsvox-eww-current-title))))))))))

(ert-deftest emacsvox-eww-marks-browse-keeps-drafts-and-reads-the-first-mark ()
  "Only an untouched marks list can be refreshed in place."
  (require 'emacsvox-test-speech)
  (skip-when (get-buffer "EWW Marks"))
  (let ((emacsvox-eww-marks (make-hash-table :test #'equal))
        (emacsvox-eww--marks-buffer nil)
        (draft (generate-new-buffer "EWW Marks"))
        (emacsvox-speak-messages nil)
        browser other undo)
    (save-window-excursion
      (unwind-protect
          (progn
            (with-current-buffer draft
              (buffer-enable-undo)
              (insert "Unsaved notes")
              (setq undo buffer-undo-list))
            (puthash (concat "Red " (propertize "Pears" 'secret t))
                     (make-emacsvox-eww-mark :name "Red Pears") emacsvox-eww-marks)
            (let ((out (emacsvox-test--command-output 'emacsvox-eww-marks-browse)))
              (setq browser (current-buffer))
              (should-not (eq draft browser))
              (should (string-search "/select-object." (car out)))
              (should (string-search "EWW Marks Browser" (car out)))
              (emacsvox-test--check-live-only out "Pears")
              (should (equal (button-label (button-at (point))) "Red Pears")))
            (with-current-buffer draft
              (should (equal "Unsaved notes" (buffer-string)))
              (should (eq undo buffer-undo-list))
              (should (buffer-modified-p)))
            (goto-char (point-max))
            (clrhash emacsvox-eww-marks)
            (let ((out (emacsvox-test--command-output 'emacsvox-eww-marks-browse)))
              (should (eq browser (current-buffer)))
              (should (zerop (buffer-size)))
              (should (string-search "No Emacsvox EWW Marks" (car out))))
            (let ((inhibit-read-only t)) (insert "Edited list"))
            (set-buffer-modified-p nil)
            (setq other (emacsvox-eww-marks-browse))
            (should-not (eq other browser))
            (should (equal "Edited list" (with-current-buffer browser (buffer-string)))))
        (dolist (buffer (list other browser draft))
          (when (buffer-live-p buffer) (kill-buffer buffer)))))))

(ert-deftest emacsvox-eww-default-name-keeps-an-unrelated-draft ()
  "Preserve the draft and the supplied HTML, then reuse the real page."
  (skip-unless (libxml-available-p))
  (skip-when (get-buffer "*eww*"))
  (ert-with-temp-directory directory
    (let ((file (expand-file-name "fruit.html" directory))
          (draft (generate-new-buffer "*eww*"))
          (data (generate-new-buffer " *Local page*"))
          (eww-auto-rename-buffer nil) (emacsvox-eww-rename-buffer nil)
          (eww-mode-hook nil) (eww-retrieve-command nil)
          (emacsvox-eww-post-hook nil) (emacsvox-we-xsl-p nil)
          (emacsvox-speak-messages nil) (tts-quiet t)
          page undo)
      (save-window-excursion
        (unwind-protect
            (progn
              (with-temp-file file (insert "<html><body>Melon</body></html>"))
              (with-current-buffer data
                (insert "Content-Type: text/html; charset=utf-8\n\n<html><body>Apple</body></html>")
                (goto-char (point-min)))
              (switch-to-buffer draft)
              (buffer-enable-undo)
              (insert "Unsaved notes")
              (setq undo buffer-undo-list)
              (eww (browse-url-file-url file) nil data)
              (setq page (current-buffer))
              (should (derived-mode-p 'eww-mode))
              (should-not (eq draft page))
              (should (string-search "Apple" (buffer-string)))
              (eww-open-file file)
              (should (eq page (current-buffer)))
              (should (string-search "Melon" (buffer-string)))
              (with-current-buffer draft
                (should (equal (buffer-string) "Unsaved notes"))
                (should (eq undo buffer-undo-list))
                (should (buffer-modified-p))))
          (dolist (buffer (list page draft data))
            (when (buffer-live-p buffer) (kill-buffer buffer))))))))

(provide 'emacsvox-eww-tests)
;;; emacsvox-eww-tests.el ends here

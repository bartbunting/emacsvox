;;; emacsvox-ffap-tests.el --- FFAP advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated FFAP advice.

;;; Code:

(require 'cl-lib)
(require 'ert)

(let ((module
       (expand-file-name
        "../lisp/integrations/emacsvox-ffap.el"
        (file-name-directory (or load-file-name buffer-file-name)))))
  ;; Exercise source even when a compiled integration module exists.
  (load module nil nil))

(defconst emacsvox-test--ffap-targets
  '(find-file-at-point ffap ffap-alternate-file ffap-alternate-file-other-window ffap-at-mouse
    ffap-dired-other-frame ffap-dired-other-window
    ffap-list-directory ffap-literally
    ffap-next ffap-next-url
    ffap-other-frame ffap-other-tab ffap-other-window
    ffap-read-only ffap-read-only-other-frame
    ffap-read-only-other-tab ffap-read-only-other-window)
  "FFAP commands using generated native advice.")

(ert-deftest emacsvox-ffap-advice-is-directly-registered ()
  "Migrated FFAP advice uses native advice directly."
  (dolist (target emacsvox-test--ffap-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-around" target))))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-ffap-feedback-is-target-aware ()
  "A programmatic call keeps its result and the outer marker."
  (let ((ems--interactive-fn-name 'ffap-other-window))
    (cl-letf (((symbol-function 'emacsvox-ffap--visit-window)
               (lambda (&rest _) (ert-fail "Unexpected report"))))
      (should (eq (current-buffer)
                  (emacsvox--advice-ffap-other-frame-around #'current-buffer)))
      (should (eq ems--interactive-fn-name 'ffap-other-window)))))

(require 'ffap)
(require 'emacsvox-test-speech)

(ert-deftest emacsvox-ffap-no-visits-on-empty-search ()
  "Repeated searches and wrapped searches leave the source in place."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (rename-buffer "FruitList" t)
      (let ((source (current-buffer)))
        (dolist (command '(ffap-next ffap-next-url))
          (dolist (prefix '(nil (4) (16) (64)))
            (let* ((emacsvox-speak-messages (null prefix))
                   ;; In batch ffap-next-url calls ffap-next without
                   ;; reading its interactive prefix.
                   (wrap (and (member prefix '((16) (64)))
                              (or (not noninteractive) (eq command 'ffap-next))))
                   (expected (if wrap "No files or URLs found"
                               "No more files or URLs found"))
                   (out (emacsvox-test--command-output command prefix 2)))
              (should (eq source (window-buffer)))
              (should (= (length (cadr out)) 2))
              (should (string-search expected (car out)))
              (should-not (string-search "/open-object." (car out)))
              (should-not (string-search "FruitList" (car out)))
              (dolist (plan (cadr out))
                (should (equal expected
                               (emacsvox-aural-concrete-content-text
                                (emacsvox-aural-concrete-plan-content plan))))))))))))

(ert-deftest emacsvox-ffap-browser-does-not-open-source ()
  "An external URL handoff can succeed without selecting a buffer."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let* (calls result
             (url "https://example.invalid/")
             (ffap-url-fetcher (lambda (name) (push name calls) result))
             (source (current-buffer)))
        (insert "See " url)
        (cl-letf (((symbol-function 'ffap-prompter) (lambda (&rest _) url)))
          (dolist (response (list 'browser source (list source)))
            (setq result response)
            (dolist (command '(find-file-at-point ffap ffap-next-url ffap-other-window ffap-read-only))
              (goto-char 1)
              (let ((out (emacsvox-test--command-output command)))
                (should (equal (pop calls) url))
                (should-not calls)
                (should (eq source (window-buffer)))
                (should-not (string-search "/open-object." (car out)))))))))))

(ert-deftest emacsvox-ffap-handlers-can-select-without-returning-a-buffer ()
  "Read the buffer selected by a custom file or URL handler."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let* ((source (current-buffer))
             (target (generate-new-buffer "KiwiNotes"))
             (file (make-temp-file "ffap-fruit"))
             (url "https://example.invalid/")
             (ffap-file-finder (lambda (_) (switch-to-buffer target) nil))
             (ffap-url-fetcher (lambda (_) (switch-to-buffer target) 'browser)))
        (unwind-protect
            (progn
              (insert "Fruit " file "\nSee " url)
              (dolist (command '(find-file-at-point ffap ffap-next ffap-next-url))
                (switch-to-buffer source)
                (goto-char 1)
                (cl-letf (((symbol-function 'ffap-prompter)
                           (lambda (&rest _)
                             (if (eq command 'ffap-next-url) url file))))
                  (let* ((out (emacsvox-test--command-output command))
                         (wire (car out))
                         (cue (string-search "/open-object." wire)))
                    (should (eq (window-buffer) target))
                    (should cue)
                    (should (string-search "KiwiNotes" wire cue))
                    (should-not (string-search "fundamental" wire cue))
                    (should-not (string-search "/open-object." wire (1+ cue)))))))
          (kill-buffer target)
          (delete-file file))))))

(ert-deftest emacsvox-ffap-opens-the-selected-file-once ()
  "An ordinary visit must not interrupt its opening sound."
  (let* ((root (make-temp-file "ffap-test" t))
         (file (expand-file-name "Peaches.txt" root)))
    (unwind-protect
        (save-window-excursion
          (write-region "Fruit" nil file nil 'silent)
          (when (display-graphic-p)
            (with-current-buffer (find-file-noselect file)
              (setq-local header-line-format "Citrus header")))
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (insert "See " file)
            (let ((source (current-buffer)))
              (cl-letf (((symbol-function 'ffap-prompter) (lambda (&rest _) file)))
                (dolist (command '(find-file-at-point ffap ffap-other-window ffap-next ffap-read-only))
                  (switch-to-buffer source)
                  (goto-char 1)
                  (let* ((out (emacsvox-test--command-output command))
                         (wire (car out))
                         (cue (string-search "/open-object." wire)))
                    (should (equal file buffer-file-name))
                    (should cue)
                    (should (string-search "Peaches" wire cue))
                    (when (display-graphic-p)
                      (should (string-search "Citrus header" wire
                                             (string-search "Peaches" wire cue))))
                    (should-not (string-search "/open-object." wire (1+ cue)))
                    (should-not (string-search "\ns\n" wire cue))
                    (should (eq 'ffap
                                (plist-get
                                 (emacsvox-aural-concrete-plan-context
                                  (car (last (nth 1 out))))
                                 :module)))))))))
      (when-let* ((buffer (find-buffer-visiting file))) (kill-buffer buffer))
      (delete-directory root t))))

(ert-deftest emacsvox-ffap-graphical-prefix-leaves-one-visit ()
  "With a prefix FFAP calls the file finder interactively."
  (skip-unless (display-graphic-p))
  (let* ((root (make-temp-file "ffap-prefix-" t))
         (file (expand-file-name "Berry.txt" root)))
    (unwind-protect
        (save-window-excursion
          (write-region "Fruit" nil file nil 'silent)
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (setq default-directory (file-name-as-directory root))
            (let ((use-dialog-box nil) (last-nonmenu-event ?f)
                  (source (current-buffer)))
              (dolist (ffap-require-prefix '(nil t))
                (switch-to-buffer source)
                (let* ((unread-command-events (append "Berry.txt" '(13 7 7)))
                       (wire (cl-letf (((symbol-function 'ffap-prompter)
                                        (lambda (&rest _)
                                          (ert-fail "Expected the file finder"))))
                               (car (emacsvox-test--command-output
                                     'ffap (unless ffap-require-prefix '(4))))))
                       ;; Disregard the opening sound of the prompt itself.
                       (close (string-search "/close-object." wire))
                       (cue (and close (string-search "/open-object." wire close))))
                  (should (equal file buffer-file-name))
                  (should cue)
                  (should (string-search "Berry.txt" wire cue))
                  (should-not (string-search "/open-object." wire (1+ cue))))))))
      (when-let* ((buffer (find-buffer-visiting file))) (kill-buffer buffer))
      (delete-directory root t))))

(ert-deftest emacsvox-ffap-graphical-directory-reads-the-displayed-window ()
  "Listing a directory leaves point in the original window."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (rename-buffer "FruitList" t)
      (let ((use-dialog-box nil) (last-nonmenu-event ?f)
            (root (make-temp-file "ffap-dir" t))
            (unread-command-events '(13 7 7))
            (source (selected-window)))
        (unwind-protect
            (progn
              (setq default-directory (file-name-as-directory root))
              (insert default-directory)
              (goto-char 3)
              (let* ((out (emacsvox-test--command-output 'ffap-list-directory))
                     (wire (car out))
                     (cue (string-search "/open-object." wire)))
                (should (eq source (selected-window)))
                (should (get-buffer-window "*Directory*"))
                (should cue)
                (should (string-search "Directory" wire cue))
                (should-not (string-search "FruitList" wire cue))))
          (when-let* ((buffer (get-buffer "*Directory*"))) (kill-buffer buffer))
          (delete-directory root t))))))

(provide 'emacsvox-ffap-tests)
;;; emacsvox-ffap-tests.el ends here

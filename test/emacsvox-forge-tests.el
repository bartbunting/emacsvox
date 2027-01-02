;;; emacsvox-forge-tests.el --- Forge advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'package)
(package-initialize)
(require 'forge)
(require 'forge-commands)
(require 'forge-issue)
(require 'forge-post)
(require 'emacsvox-test-speech)
(load (expand-file-name "../lisp/integrations/emacsvox-forge.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-forge-advice-is-current-and-direct ()
  "Current Forge targets use native advice directly."
  (dolist (target emacsvox-forge--advice-targets)
    (should (fboundp target))
    (should (advice-member-p #'emacsvox-forge--open target))))

(ert-deftest emacsvox-forge-visit-reads-the-marked-topic-and-state ()
  "Read the newly displayed issue, including its title, once."
  (save-window-excursion
    (with-temp-buffer
      (let ((issue-buffer (current-buffer))
            (topic (forge-issue :id "fixture-1" :number 1 :slug "#1"
                                :title "Pears and apples" :state 'open :status 'unread))
            (default-directory temporary-file-directory)
            (enable-local-variables nil) (magit-mode-hook nil)
            (forge-issue-headers-hook nil))
        (oset topic posts nil)
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (magit-section-mode)
          (let ((inhibit-read-only t))
            (magit-insert-section (root)
              (magit-insert-section (issue topic)
                (insert "#1  Pears and apples\n"))))
          (goto-char 1)
          (search-forward "Pears")
          (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)
          (cl-letf (((symbol-function 'forge-topic-at-point) (lambda (&rest _) topic))
                    ((symbol-function 'closql-reload) #'identity)
                    ((symbol-function 'forge-insert-post)
                     (lambda (&rest _) (insert "State: open\n")))
                    ((symbol-function 'forge-topic-setup-buffer)
                     (lambda (item)
                       (switch-to-buffer issue-buffer)
                       (forge-issue-mode)
                       (setq-local forge-buffer-topic item)
                       (let ((inhibit-read-only t))
                         (forge-topic-refresh-buffer)
                         (goto-char 1)))))
            (let ((out (emacsvox-test--command-output 'forge-visit-this-topic)))
              (should (= 1 (length (cadr out))))
              (should (string-search "open" (car out)))
              (emacsvox-test--check-live-only out "Pears"))
            (with-current-buffer issue-buffer
              (let ((inhibit-read-only t))
                (erase-buffer)
                (forge-topic-refresh-buffer))
              (should (string-search "Pears and apples" header-line-format))
              (should-not (string-search "Pears" (emacsvox-aural--feedback-copy
                                                  header-line-format))))))))))

(ert-deftest emacsvox-forge-reply-preserves-the-quoted-runs ()
  "Keep a visible mark and a mute in a quoted region or full post."
  (dolist (region '(nil t))
    (save-window-excursion
      (with-temp-buffer
        (let ((draft (current-buffer)) (transient-mark-mode t) (voice-lock-mode t)
              (enable-local-variables nil) (magit-mode-hook nil)
              (forge-post-mode-hook nil) (forge-edit-post-hook nil)
              (default-directory temporary-file-directory))
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (forge-issue-mode)
            (setq-local forge-buffer-topic (forge-issue :id "fixture-1"))
            (let ((inhibit-read-only t))
              (magit-insert-section (root)
                (magit-insert-section (post forge-buffer-topic)
                  (magit-insert-heading "First comment")
                  (insert "One Peach " (propertize "Mute" 'personality 'inaudible)
                          " Lime.\n\nSecond line.\n"))))
            (goto-char 1)
            (search-forward "Peach")
            (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)
            (beginning-of-line)
            (when region (push-mark (pos-eol) t t))
            (cl-letf (((symbol-function 'forge--setup-post-buffer)
                       (lambda (_obj _submit _file _header _bindings quote)
                         (switch-to-buffer draft)
                         (forge-post-mode)
                         (magit-set-header-line-format "Reply to issue")
                         (insert "Earlier draft")
                         (funcall quote)
                         (run-hooks 'forge-edit-post-hook))))
              (let ((out (emacsvox-test--command-output 'forge-create-post (unless region '(4)))))
                (should (string-search "Reply to issue" (car out)))
                (should-not (string-search "Earlier draft" (car out))))))
          (should (equal (buffer-string)
                         (concat "Earlier draft\n> One Peach Mute Lime.\n"
                                 (unless region "> \n> Second line.\n") "\n")))
          (goto-char 1)
          (forward-line)
          (let ((out (emacsvox-test--command-output 'emacsvox-speak-line)))
            (emacsvox-test--check-live-only out "Peach")
            (should (string-search "Lime" (car out)))
            (should-not (string-search "Mute" (car out)))))))))

(ert-deftest emacsvox-forge-external-issue-template-leaves-source-quiet ()
  "A link handed to the browser does not open an issue draft."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert "Old source line")
      (let (opened)
        (cl-letf (((symbol-function 'forge--read-topic-template) (lambda (&rest _) "external"))
                  ((symbol-function 'forge-sql1) (lambda (&rest _) "https://example.invalid/"))
                  ((symbol-function 'forge-get-repository) #'ignore)
                  ((symbol-function 'forge--format) (lambda (&rest _) "not-a-discussion"))
                  ((symbol-function 'browse-url) (lambda (url) (setq opened url))))
          (let ((out (emacsvox-test--command-output 'forge-create-issue)))
            (should (equal opened "https://example.invalid/"))
            (should-not (cadr out))))))))

(provide 'emacsvox-forge-tests)
;;; emacsvox-forge-tests.el ends here

;;; emacsvox-magit-tests.el --- Magit advice tests -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'package)
(package-initialize)
(require 'magit)
(require 'magit-blame)
(require 'magit-files)
(require 'magit-repos)
(require 'git-commit)
(require 'git-rebase)
(require 'emacsvox-advice)
(require 'emacsvox-test-speech)
(require 'magit-extras)

(let* ((directory
        (expand-file-name
         "../lisp/integrations/magit/"
         (file-name-directory (or load-file-name buffer-file-name))))
       (extension
        (if (equal (getenv "EMACSVOX_MAGIT_TEST_LOAD") "compiled")
            ".elc" ".el")))
  ;; Select all definition modules explicitly, even when newer byte-code
  ;; exists beside the source.  The facade remains the activation owner.
  (dolist (source (directory-files directory t "\\`emacsvox-magit-.+\\.el\\'"))
    (load (concat (file-name-sans-extension source) extension) nil t t))
  (load (expand-file-name (concat "emacsvox-magit" extension) directory) nil t t))

(ert-deftest emacsvox-magit-confirmation-prompt-uses-main-speech ()
  "Both short and long file confirmations speak on the main stream."
  (dolist (slow '(nil t))
    (let* ((magit-no-confirm nil)
           (magit-slow-confirm slow)
           (global-map (copy-keymap global-map))
           (minibuffer-setup-hook '(emacsvox-minibuffer-setup-hook))
           (minibuffer-exit-hook nil)
           (pre-command-hook nil)
           (post-command-hook nil)
           (emacsvox-minibuffer-dictionary (make-hash-table :test #'equal))
           (emacsvox-speak-messages t)
           (emacsvox-last-message nil)
           speech notifications opening-speech opening-notifications result)
      (cl-letf (((symbol-function 'emacsvox-icon) #'ignore)
                ((symbol-function 'tts-stop) #'ignore)
                ((symbol-function 'tts-speak)
                 (lambda (text) (push text speech)))
                ((symbol-function 'tts-notify)
                 (lambda (text &rest _) (push text notifications)))
                ((symbol-function 'emacsvox-test--confirm-file)
                 (lambda ()
                   (interactive)
                   (setq result
                         (magit-confirm-files 'trash '("example.txt")
                                              nil nil t)))))
        (add-hook 'minibuffer-setup-hook
                  (lambda ()
                    (setq opening-speech (copy-sequence speech)
                          opening-notifications (copy-sequence notifications)))
                  t)
        (define-key global-map (kbd "C-c q") #'emacsvox-test--confirm-file)
        (save-window-excursion
          (let ((noninteractive nil)
                (use-dialog-box nil)
                (y-or-n-p-use-read-key nil))
            (execute-kbd-macro
             (vconcat (kbd "C-c q") (kbd (if slow "n o RET" "n")))))))
      (should-not result)
      (should-not opening-notifications)
      (should (= 1 (length opening-speech)))
      (should (string-match-p "Trash.*example.txt.*(" (car opening-speech))))))

(ert-deftest emacsvox-magit-current-targets-exist ()
  "Every retained Magit advice target exists."
  (dolist (target emacsvox-magit--simple-advice-targets)
    (should (fboundp target)))
  (dolist (target emacsvox-magit--section-movement-targets)
    (should (fboundp target)))
  (should (fboundp 'magit-diff-show-or-scroll-up))
  (dolist
      (target
       (append
        (mapcar #'car emacsvox-magit--rebase-action-targets)
        (mapcar #'car emacsvox-magit--rebase-view-targets)
        '(git-rebase-backward-line forward-line)))
    (should (fboundp target))))

(ert-deftest emacsvox-magit-repository-list-command-surface-is-covered ()
  "Every current repository-list command has dedicated feedback."
  (should (= (length emacsvox-magit--repolist-around-advice) 7))
  (should (= (length emacsvox-magit--repolist-after-advice) 1))
  (dolist
      (entry
       (append
        emacsvox-magit--repolist-around-advice
        emacsvox-magit--repolist-after-advice))
    (pcase-let ((`(,target ,function) entry))
      (should (fboundp target))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(defun emacsvox-magit-test--repolist (body)
  "Call BODY with a real repository list built from synthetic paths."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (magit-repolist-mode)
      (setq-local magit-repolist-columns
                  '(("Name" 12 magit-repolist-column-ident ())
                    ("Path" 30 magit-repolist-column-path ())))
      (let ((magit-repolist-sort-key '("Name")) (emacsvox-speak-messages nil))
        (cl-letf (((symbol-function 'magit-list-repos)
                   (lambda () (list "/src/Lime/" "/src/Pears/" "/src/Plum/"))))
          (magit-repolist-setup-1)
          (magit-repolist-refresh)
          (goto-char (point-min))
          (funcall body))))))

(ert-deftest emacsvox-magit-repository-tags-follow-the-mark-and-the-next-row ()
  (emacsvox-magit-test--repolist
   (lambda ()
     (let* ((out (emacsvox-test--command-output 'magit-repolist-mark))
            (facts (emacsvox-aural-concrete-plan-facts (car (cadr out)))))
       (should (equal (magit-repolist--marked-repos ?*) '("/src/Lime/")))
       (should (equal (tabulated-list-get-id) "/src/Pears/"))
       (should (equal (plist-get facts :events) '(entry-marked)))
       (should (string-search "Marked Lime" (car out)))
       (should (string-search "Pears" (car out))))
     (goto-char (point-min))
     (dolist (case '((magit-repolist-mark "Pears") (magit-repolist-unmark "Plum")))
       (let* ((out (emacsvox-test--command-output (car case)))
              (facts (emacsvox-aural-concrete-plan-facts (car (cadr out)))))
         (should (equal (plist-get facts :events) '(focus-entered)))
         (should (string-search (cadr case) (car out)))
         (should-not (string-match-p "Marked\\|Unmarked\\|mark-object" (car out)))))
     (goto-char (point-min))
     (let ((out (emacsvox-test--command-output 'magit-repolist-unmark)))
       (should-not (magit-repolist--marked-repos ?*))
       (should (string-search "Unmarked Lime" (car out))))
     (goto-char (point-max))
     (dolist (command '(magit-repolist-mark magit-repolist-unmark))
       (should-not (cadr (emacsvox-test--command-output command)))))))

(ert-deftest emacsvox-magit-repository-redraw-keeps-the-right-private-fields ()
  (emacsvox-magit-test--repolist
   (lambda ()
     (save-excursion
       (search-forward "Pears")
       (overlay-put (make-overlay (- (point) 5) (point)) 'secret t))
     (emacsvox-test--check-live-only
      (emacsvox-test--command-output 'magit-repolist-mark) "Pears")
     (setq tabulated-list-sort-key '("Name" . t))
     (let* ((emacsvox-speak-messages t)
            (out (emacsvox-test--command-output 'revert-buffer)))
       (emacsvox-test--check-live-only out "Pears")
       (should (= (length (cadr out)) 1))
       (should (string-search "Refreshed repositories" (car out))))
     (should (equal (tabulated-list-get-id) "/src/Pears/"))
     (let ((out (emacsvox-test--command-output 'magit-repolist-mark)))
       (emacsvox-test--check-live-only out "Pears")
       (should (string-search "Lime" (nth 2 out)))))))

(ert-deftest emacsvox-magit-repository-redraw-follows-id-across-sorting ()
  (emacsvox-magit-test--repolist
   (lambda ()
     (cl-letf (((symbol-function 'magit-list-repos)
                (lambda () (list "/src/one/Pears/" "/src/two/Pears/"))))
       (magit-repolist-refresh)
       (goto-char (point-min))
       (search-forward "Pears")
       (let ((id (tabulated-list-get-id)))
         (overlay-put (make-overlay (- (point) 5) (point)) 'secret t)
         (setq tabulated-list-sort-key '("Name" . t))
         (let ((out (emacsvox-test--command-output 'revert-buffer)))
           (should (equal (tabulated-list-get-id) id))
           (emacsvox-test--check-live-only out "Pears"))
         (goto-char (point-min))
         (should-not (equal (tabulated-list-get-id) id))
         (let ((out (emacsvox-test--command-output 'revert-buffer)))
           (should (string-search "Pears" (nth 2 out)))))))))

(ert-deftest emacsvox-magit-repository-list-reads-the-selected-window ()
  (emacsvox-magit-test--repolist
   (lambda ()
     (let ((list-buffer (current-buffer)))
       (with-temp-buffer
         (switch-to-buffer (current-buffer))
         (insert "Previous view")
         (cl-letf (((symbol-function 'magit-repolist-setup)
                    (lambda (&rest _)
                      (with-current-buffer list-buffer
                        (switch-to-buffer list-buffer)))))
           (let ((out (emacsvox-test--command-output 'magit-list-repositories)))
             (should (eq list-buffer (window-buffer)))
             (should (string-search "Lime" (car out)))
             (should-not (string-search "Previous view" (car out))))))))))

(ert-deftest emacsvox-magit-repository-status-keeps-name-masks-after-uniquifying ()
  (emacsvox-magit-test--repolist
   (lambda ()
     (search-forward "Pears")
     (overlay-put (make-overlay (- (point) 5) (point)) 'secret t)
     (let ((status (generate-new-buffer "magit: Pears")))
       (unwind-protect
           (cl-letf (((symbol-function 'magit-status-setup-buffer)
                      (lambda (dir &rest _)
                        (switch-to-buffer status)
                        (setq default-directory dir major-mode 'magit-status-mode)
                        (insert "Recent commits"))))
             (let ((out (emacsvox-test--command-output 'magit-repolist-status)))
               (should (string-search "Recent commits" (car out)))
               (should-not (string-search "Pears" (prin1-to-string (cdr out)))))
             (with-current-buffer status
               (rename-buffer "magit: Pears<test>" t)
               (should-not (string-search "Pears" (emacsvox-aural--feedback-buffer-name)))
               (should (string-search "Pears" (emacsvox-aural--spoken-buffer-name)))))
         (kill-buffer status))))))

(ert-deftest emacsvox-magit-repository-tag-is-silent-programmatically ()
  "Programmatic repository tagging preserves behavior without feedback."
  (let ((calls 0)
        (ems--interactive-fn-name nil))
    (cl-letf
        (((symbol-function 'emacsvox-magit--submit-text)
          (lambda (&rest _) (ert-fail "Programmatic tag produced feedback"))))
      (should
       (eq
        (emacsvox--advice-magit-repolist-unmark-around
         (lambda () (cl-incf calls) 'unmarked))
        'unmarked)))
    (should (= calls 1))))

(ert-deftest emacsvox-magit-repository-fetch-has-aggregate-lifecycle ()
  "Repository fetch reports one aggregate start and completion."
  (let ((ems--interactive-fn-name 'magit-repolist-fetch)
        calls)
    (cl-letf
        (((symbol-function 'emacsvox-magit--submit-text)
          (lambda (&rest arguments) (push arguments calls))))
      (should
       (eq
        (emacsvox--advice-magit-repolist-fetch-around
         (lambda (repositories)
           (should (equal repositories '("one" "two")))
           (dotimes (i 2)
             (emacsvox--message-around
              #'identity (list (format "(%d/2) Fetching in %s..." (1+ i) default-directory)))
             (emacsvox--advice-magit-process-finish-around #'identity 0))
           'fetched)
        '("one" "two"))
        'fetched)))
    (setq calls (nreverse calls))
    (should
     (equal
      (mapcar #'car calls)
      '("Fetching 2 repositories"
        "Fetched 2 repositories")))
    (should
     (equal
      (nth 1 (car calls))
      '(:role vcs-view :vcs-view-kind repositories
        :vcs-operation fetch)))))

(ert-deftest emacsvox-magit-repository-fetch-reports-and-resignals-failure ()
  "Repository fetch failure is announced and the original error is preserved."
  (let ((ems--interactive-fn-name 'magit-repolist-fetch)
        calls)
    (cl-letf
        (((symbol-function 'emacsvox-magit--submit-text)
          (lambda (&rest arguments) (push arguments calls))))
      (should-error
       (emacsvox--advice-magit-repolist-fetch-around
        (lambda (_repositories) (error "network unavailable"))
        'all)
       :type 'error))
    (setq calls (nreverse calls))
    (should
     (equal
      (mapcar #'car calls)
      '("Failed to fetch all displayed repositories")))
    (should
     (equal
      (nth 1 (car calls))
      '(:role vcs-view :vcs-view-kind repositories
        :vcs-operation fetch :events (operation-failed))))))

(ert-deftest emacsvox-magit-commit-command-surface-is-covered ()
  "Every commit-specific command family has dedicated feedback."
  (should (= (length emacsvox-magit--commit-history-targets) 4))
  (should (= (length emacsvox-magit--commit-trailer-targets) 10))
  (should (= (length emacsvox-magit--commit-insertion-targets) 2))
  (should (= (length emacsvox-magit--commit-around-advice) 18))
  (should (= (length emacsvox-magit--commit-after-advice) 1))
  (dolist
      (entry
       (append
        emacsvox-magit--commit-around-advice
        emacsvox-magit--commit-after-advice))
    (pcase-let ((`(,target ,function) entry))
      (should (fboundp target))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-magit-commit-content-preserves-faces-and-hides-comments ()
  "Commit feedback retains source faces but excludes Git instructions."
  (with-temp-buffer
    (setq comment-start "#")
    (insert
     (propertize "Summary" 'face 'git-commit-summary)
     "\n\nBody\n"
     "# Changes to be committed:\n# file")
    (let ((content (emacsvox-magit--commit-message-content)))
      (should (equal content "Summary\n\nBody"))
      (should
       (eq
        (get-text-property 0 'face content)
        'git-commit-summary)))))

(ert-deftest emacsvox-magit-commit-history-reports-restored-message ()
  "History navigation reports the operation and restored commit message."
  (with-temp-buffer
    (setq comment-start "#")
    (insert "old")
    (let ((ems--interactive-fn-name 'git-commit-prev-message)
          calls)
      (cl-letf
          (((symbol-function 'emacsvox-aural-submit)
            (lambda (content &rest arguments)
              (push (cons content arguments) calls))))
        (should
         (eq
          (emacsvox--advice-git-commit-prev-message-around
           (lambda (_count)
             (erase-buffer)
             (insert
              (propertize "restored" 'face 'git-commit-summary))
             'restored)
           1)
          'restored)))
      (pcase-let* ((`((,content . ,arguments)) calls)
                   (actions
                    (plist-get arguments :compatibility-actions)))
        (should (equal content "Previous message. restored"))
        (should
         (eq
          (get-text-property (length "Previous message. ") 'face content)
          'git-commit-summary))
        (should
         (equal
          (plist-get arguments :facts)
          '(:role vcs-commit-message
            :vcs-operation previous-message
            :events (focus-entered))))
        (should
         (equal
          (mapcar
           #'emacsvox-aural-compatibility-action-value actions)
          '(select-object)))))))

(ert-deftest emacsvox-magit-commit-history-no-op-is-accurate ()
  "Unavailable commit history is not announced as restored content."
  (with-temp-buffer
    (insert "unchanged")
    (let ((ems--interactive-fn-name 'git-commit-next-message)
          calls)
      (cl-letf
          (((symbol-function 'emacsvox-magit--submit-text)
            (lambda (&rest arguments) (push arguments calls))))
        (emacsvox--advice-git-commit-next-message-around
         (lambda (_count) 'empty)
         1))
      (should
       (equal
        calls
        '(("No next message available."
           (:role vcs-commit-message
            :vcs-operation next-message
            :events (operation-failed))
           navigation warn-user)))))))

(ert-deftest emacsvox-magit-commit-save-checks-the-write-and-the-recalled-draft ()
  "Read the saved draft once, retaining marks through explicit and automatic saves."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let ((log-edit-comment-ring (make-ring 5)) (log-edit-comment-ring-index nil)
            (log-edit-last-comment-match nil)
            (git-commit-use-local-message-ring nil) (git-commit-setup-hook nil)
            (emacsvox-speak-messages t) (emacsvox-last-message nil))
        (git-commit-mode 1)
        (setq-local comment-start "#")
        (insert "# Comment\nLime Pears\n# More\nPeach\n# ---- >8 ----\nCut\n")
        (goto-char (point-min))
        (search-forward "Pears")
        (overlay-put (make-overlay (- (point) 5) (point)) 'secret t)
        (let ((out (emacsvox-test--command-output 'git-commit-save-message)))
          (should (equal (ring-elements log-edit-comment-ring) '("Lime Pears\nPeach\n")))
          (should (= 1 (length (cadr out))))
          (should (string-search "Saved commit message" (car out))))
        (erase-buffer)
        (insert (propertize "Orange" 'secret t) "\n\n# Instructions")
        (let ((out (emacsvox-test--command-output 'git-commit-prev-message)))
          (should (= 1 (length (cadr out))))
          (should (string-search "Previous message" (car out)))
          (should (string-search "Peach" (nth 2 out)))
          (should-not (string-search "Instructions" (car out)))
          (emacsvox-test--check-live-only out "Pears"))
        (let ((out (emacsvox-test--command-output 'git-commit-next-message)))
          (should (= 1 (length (cadr out))))
          (should (string-search "Next message" (car out)))
          (emacsvox-test--check-live-only out "Orange"))
        (dolist (case '((git-commit-search-message-backward "Pears")
                        (git-commit-search-message-forward "Orange")))
          (cl-letf (((symbol-function 'read-string) (lambda (&rest _) (cadr case))))
            (let ((out (emacsvox-test--command-output (car case))))
              (should (= 1 (length (cadr out))))
              (emacsvox-test--check-live-only out (cadr case)))))
        (erase-buffer)
        (insert "  \n# Instructions\n")
        (let ((out (emacsvox-test--command-output 'git-commit-save-message)))
          (should (= (ring-length log-edit-comment-ring) 2))
          (should (= 1 (length (cadr out))))
          (should (string-search "Commit message was not saved" (car out))))))))

(ert-deftest emacsvox-magit-commit-trailer-reports-inserted-identity ()
  "Trailer insertion reports its exact token and identity."
  (with-temp-buffer
    (insert "Summary")
    (let ((ems--interactive-fn-name 'git-commit-signoff)
          calls)
      (cl-letf
          (((symbol-function 'emacsvox-magit--submit-text)
            (lambda (&rest arguments) (push arguments calls))))
        (should
         (eq
          (emacsvox--advice-git-commit-signoff-around
           (lambda (_name _mail)
             (goto-char (point-max))
             (insert "\n\nSigned-off-by: Bart <bart@example.com>")
             'inserted)
           "Bart" "bart@example.com")
          'inserted)))
      (should
       (equal
        calls
        '(("Signed-off-by: Bart <bart@example.com>"
           (:role vcs-commit-message
            :vcs-operation signoff
            :events (operation-completed))
           state-change open-object)))))))

(ert-deftest emacsvox-magit-commit-lifecycle-hooks-are-distinct ()
  "Commit start, confirmed finish, and cancel have separate feedback."
  (with-temp-buffer
    (setq git-commit-mode t)
    (let (calls)
      (cl-letf
          (((symbol-function 'emacsvox-magit--submit-text)
            (lambda (&rest arguments) (push arguments calls))))
        (emacsvox-magit-enable-commit-feedback)
        (should
         (memq
          #'emacsvox-magit--commit-finish-feedback
          git-commit-post-finish-hook))
        (should
         (memq
          #'emacsvox-magit--commit-cancel-feedback
          with-editor-post-cancel-hook))
        (let ((ems--interactive-fn-name 'with-editor-finish))
          (emacsvox-magit--commit-finish-feedback))
        (let ((ems--interactive-fn-name 'with-editor-cancel))
          (emacsvox-magit--commit-cancel-feedback)))
      (should
       (equal
        (mapcar #'car (nreverse calls))
        '("Editing Git commit message"
          "Created Git commit"
          "Canceled Git commit"))))))

(ert-deftest emacsvox-magit-end-to-end-vocabulary-is-registered ()
  "Every top-level Magit presentation category has registered intent."
  (dolist
      (id
       '(vcs-section vcs-view vcs-blame-chunk vcs-process
         vcs-rebase-entry vcs-commit-message vcs-repository
         section-kind vcs-view-kind vcs-operation vcs-rebase-action
         staged unstaged entry-staged entry-unstaged
         vcs-view-opened vcs-view-closed vcs-commit-displayed
         vcs-diff-scrolled))
    (should (emacsvox-aural-semantic id))))

(ert-deftest emacsvox-magit-all-interface-modes-own-semantic-context ()
  "Magit major and auxiliary modes should identify their aural module."
  (dolist
      (mode
       '(magit-status-mode magit-process-mode magit-refs-mode
         magit-repolist-mode git-rebase-mode))
    (with-temp-buffer
      (setq major-mode mode)
      (emacsvox-magit-enable-aural-context)
      (should (eq emacsvox-aural-module 'magit))))
  (with-temp-buffer
    (setq-local emacsvox-aural-module 'python)
    (setq magit-blame-mode t)
    (emacsvox-magit--update-blame-context)
    (should (eq emacsvox-aural-module 'magit))
    (setq magit-blob-mode t)
    (emacsvox-magit--update-blob-context)
    (setq magit-blame-mode nil)
    (emacsvox-magit--update-blame-context)
    (should (eq emacsvox-aural-module 'magit))
    (setq magit-blob-mode nil)
    (emacsvox-magit--update-blob-context)
    (should (eq emacsvox-aural-module 'python)))
  (with-temp-buffer
    (should-not (local-variable-p 'emacsvox-aural-module))
    (setq git-commit-mode t)
    (emacsvox-magit--update-commit-context)
    (should (eq emacsvox-aural-module 'magit))
    (setq git-commit-mode nil)
    (emacsvox-magit--update-commit-context)
    (should-not (local-variable-p 'emacsvox-aural-module))))

(ert-deftest emacsvox-magit-section-movement-uses-central-hook ()
  "All central section movements produce exactly one native line submission."
  (with-temp-buffer
    (insert "Unstaged changes")
    (goto-char (point-min))
    (emacsvox-magit-enable-aural-context)
    (should
     (memq
      #'emacsvox-magit--section-moved
      magit-section-movement-hook))
    (should
     (memq
      #'emacsvox-magit--section-moved
      magit-mouse-set-point-hook))
    (let (calls)
      (cl-letf
        (((symbol-function 'emacsvox-aural-submit)
            (lambda (content &rest arguments)
              (push (cons content arguments) calls))))
        (let ((ems--interactive-fn-name 'magit-section-forward))
          (emacsvox-magit--section-moved
           '(:type unstaged :hidden nil)))
        (should (= (length calls) 1))
        (should
         (equal
          (plist-get (cdar calls) :facts)
          '(:role vcs-section :section-kind unstaged
            :events (focus-entered) :visibility expanded)))
        (let ((ems--interactive-fn-name 'magit-stage))
          (emacsvox-magit--section-moved
           '(:type staged :hidden nil)))
        (let ((ems--interactive-fn-name nil))
          (emacsvox-magit--section-moved
           '(:type staged :hidden nil))))
      (should (= (length calls) 1)))))

(ert-deftest emacsvox-magit-line-content-presents-visual-semantics ()
  "Margin content and fringe state replace Magit's visual carriers."
  (with-temp-buffer
    (insert "abc123 Commit subject")
    (goto-char (point-min))
    (let* ((note (propertize " reviewed" 'personality voice-annotate))
           (margin
            (propertize " 2026-08-24 " 'personality voice-smoothen))
           (display-content
            (concat
             (propertize
              "fringe" 'display '(left-fringe magit-fringe-bitmap> fringe))
             note
             (propertize
              "o" 'display `((margin right-margin) ,margin)))))
      (cl-letf (((symbol-function 'ems--display-props-get)
                 (lambda () display-content)))
        (let ((content (emacsvox-magit--line-content 'folded)))
          (should
           (equal
            (substring-no-properties content)
            "abc123 Commit subject reviewed, 2026-08-24, collapsed"))
          (should
           (eq
            (get-text-property
             (string-match-p "reviewed" content) 'personality content)
            voice-annotate))
          (should
           (eq
            (get-text-property
             (string-match-p "2026" content) 'personality content)
            voice-smoothen))
          (should
           (eq
            (get-text-property
             (string-match-p "collapsed" content) 'personality content)
            'voice-annotate)))
        (should
         (equal
          (substring-no-properties (emacsvox-magit--line-content 'expanded))
          "abc123 Commit subject reviewed, 2026-08-24, expanded"))
        (should
         (equal
          (substring-no-properties (emacsvox-magit--line-content))
          "abc123 Commit subject reviewed, 2026-08-24"))))))

(ert-deftest emacsvox-magit-navigation-names-fringe-visibility ()
  "Navigating to a fringe-marked section names its current visibility."
  (with-temp-buffer
    (insert "Unmerged into origin/master")
    (goto-char (point-min))
    (let (calls)
      (cl-letf
          (((symbol-function 'ems--display-props-get)
            (lambda ()
              (propertize
               "fringe" 'display
               '(left-fringe magit-fringe-bitmap> fringe))))
           ((symbol-function 'emacsvox-aural-submit)
            (lambda (content &rest arguments)
              (push (cons content arguments) calls))))
        (emacsvox-magit-present-line
         'select-object 'navigation 'magit-next-line
         '(:type unpushed :hidden t)))
      (pcase-let ((`((,content . ,arguments)) calls))
        (should
         (equal
          (substring-no-properties content)
          "Unmerged into origin/master, collapsed"))
        (should
         (equal
          (plist-get arguments :facts)
          '(:role vcs-section :section-kind unpushed
            :events (focus-entered) :visibility folded)))))))

(ert-deftest emacsvox-magit-line-content-finds-margin-away-from-point ()
  "Margin metadata is presented even when point is outside its overlay."
  (with-temp-buffer
    (insert "abc123 Commit subject")
    (let ((overlay (make-overlay (1+ (point-min)) (point-max) nil t)))
      (overlay-put
       overlay 'before-string
       (propertize
        "o" 'display
        '((margin right-margin) "Ada, two days ago")))
      (goto-char (point-min))
      (should (string-empty-p (ems--display-props-get)))
      (should
       (equal
        (substring-no-properties (emacsvox-magit--line-content))
        "abc123 Commit subject, Ada, two days ago")))))

(ert-deftest emacsvox-magit-line-content-discards-empty-margin-backing ()
  "A section heading never speaks Magit's blank margin backing character."
  (with-temp-buffer
    (insert "Unmerged into origin/master (2)")
    (let ((fringe (make-overlay (point-min) (point-max)))
          (margin (make-overlay (1+ (point-min)) (point-max))))
      (overlay-put
       fringe 'before-string
       (propertize
        "fringe" 'display '(left-fringe magit-fringe-bitmapv fringe)))
      (overlay-put
       margin 'before-string
       (propertize "o" 'display '((margin right-margin) " ")))
      (goto-char (point-min))
      (should
       (equal
        (substring-no-properties (emacsvox-magit--line-content 'expanded))
        "Unmerged into origin/master (2), expanded")))))

(ert-deftest emacsvox-magit-blank-line-discards-empty-margin-backing ()
  "A blank row never consists of Magit's margin backing character."
  (with-temp-buffer
    (insert "Commit\n\n")
    (goto-char (1- (point-max)))
    (let ((margin (make-overlay (point) (point-max))))
      (overlay-put
       margin 'before-string
       (propertize "o" 'display '((margin right-margin) " ")))
      (should (string-empty-p (buffer-substring
                               (line-beginning-position)
                               (line-end-position))))
      (should
       (string-empty-p
        (substring-no-properties (emacsvox-magit--line-content)))))))

(ert-deftest emacsvox-magit-section-jumpers-are-covered ()
  "Every current generated Magit section jumper has navigation feedback."
  (should (= (length emacsvox-magit--section-jump-targets) 15))
  (dolist (target emacsvox-magit--section-jump-targets)
    (should (fboundp target))
    (should
     (memq target emacsvox-magit--navigation-targets))))

(ert-deftest emacsvox-magit-jump-distinguishes-motion-expansion-and-missing-targets ()
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (magit-section-mode)
      (emacsvox-magit-enable-aural-context)
      (let ((inhibit-read-only t) (emacsvox-speak-messages t) (emacsvox-last-message nil))
        (magit-insert-section (status)
          (magit-insert-section (untracked nil t)
            (magit-insert-heading "Untracked files")
            (insert "Lime.txt\n"))
          (magit-insert-section (unstaged)
            (magit-insert-heading "Unstaged changes")
            (insert "Plum.txt\n")))
        (goto-char (point-min))
        (should-not (cadr (emacsvox-test--command-output 'magit-section-up)))
        (should-not (cadr (emacsvox-test--command-output 'magit-jump-to-untracked)))
        (let* ((out (emacsvox-test--command-output 'magit-jump-to-untracked '(4)))
               (facts (emacsvox-aural-concrete-plan-facts (car (cadr out)))))
          (should (equal (plist-get facts :events) '(visibility-changed)))
          (should (eq (plist-get facts :visibility) 'expanded)))
        (should-not (cadr (emacsvox-test--command-output 'magit-jump-to-untracked '(4))))
        (let ((out (emacsvox-test--command-output 'magit-jump-to-unstaged)))
          (should (= (length (cadr out)) 1))
          (should (string-search "Unstaged changes" (car out))))
        (let ((out (emacsvox-test--command-output 'magit-jump-to-staged)))
          (should (looking-at "Unstaged changes"))
          (should-not (string-search "Unstaged changes" (car out)))
          (when (display-graphic-p)
            (should (string-search "Staged changes" (car out)))))))))

(ert-deftest emacsvox-magit-view-kinds-cover-the-interface ()
  "Every distinct Magit interface family should expose a view kind."
  (dolist
      (entry
       '((magit-status-mode . status)
         (magit-process-mode . process)
         (magit-revision-mode . commit)
         (magit-refs-mode . refs)
         (magit-log-mode . log)
         (magit-diff-mode . diff)
         (magit-repolist-mode . repositories)
         (git-rebase-mode . rebase)))
    (with-temp-buffer
      (setq major-mode (car entry))
      (should
       (eq
        (emacsvox-magit-current-view-kind)
        (cdr entry)))))
  (with-temp-buffer
    (setq magit-blame-mode t)
    (should (eq (emacsvox-magit-current-view-kind) 'blame)))
  (with-temp-buffer
    (setq magit-blob-mode t)
    (should (eq (emacsvox-magit-current-view-kind) 'blob)))
  (with-temp-buffer
    (setq git-commit-mode t)
    (should (eq (emacsvox-magit-current-view-kind) 'commit))))

(ert-deftest emacsvox-magit-central-setup-presents-refreshed-view ()
  "Nested Magit view commands present content after setup and refresh finish."
  (let ((buffer (generate-new-buffer " *emacsvox-magit-log*"))
        (ems--interactive-fn-name 'magit-log-current)
        calls)
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (setq major-mode 'magit-log-mode)
            (insert
             (propertize
              "abc Subject" 'face 'magit-log-author)))
          (cl-letf
              (((symbol-function 'emacsvox-aural-submit)
                (lambda (content &rest arguments)
                  (push (cons content arguments) calls))))
            (should
             (eq
              (emacsvox--advice-magit-setup-buffer-internal-around
               (lambda (&rest _) buffer)
               'magit-log-mode nil nil)
              buffer)))
          (pcase-let* ((`((,content . ,arguments)) calls)
                       (actions
                        (plist-get arguments :compatibility-actions)))
            (should (equal content "Log view. abc Subject"))
            (should
             (eq
              (get-text-property (length "Log view. ") 'face content)
              'magit-log-author))
            (should
             (equal
              (plist-get arguments :facts)
              '(:role vcs-view :vcs-view-kind log
                :events (vcs-view-opened)
                :vcs-operation magit-log-current)))
            (should
             (equal
              (mapcar
               #'emacsvox-aural-compatibility-action-value actions)
              '(open-object)))))
      (kill-buffer buffer))))

(ert-deftest emacsvox-magit-central-display-respects-suppression ()
  "Direct displays announce once, while internal and noselect displays do not."
  (let ((buffer (generate-new-buffer " *emacsvox-magit-diff*"))
        calls)
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (setq major-mode 'magit-diff-mode)
            (insert "diff content"))
          (cl-letf
              (((symbol-function 'emacsvox-magit--present-opened-buffer)
                (lambda (&rest arguments) (push arguments calls))))
            (let ((ems--interactive-fn-name 'magit-diff-range)
                  (magit-display-buffer-noselect nil)
                  (emacsvox-magit--setting-up-buffer nil))
              (should
               (eq
                (emacsvox--advice-magit-display-buffer-around
                 (lambda (&rest _) 'displayed)
                 buffer)
                'displayed)))
            (let ((ems--interactive-fn-name 'magit-diff-range)
                  (magit-display-buffer-noselect t)
                  (emacsvox-magit--setting-up-buffer nil))
              (emacsvox--advice-magit-display-buffer-around
               #'ignore buffer))
            (let ((ems--interactive-fn-name 'magit-diff-range)
                  (magit-display-buffer-noselect nil)
                  (emacsvox-magit--setting-up-buffer t))
              (emacsvox--advice-magit-display-buffer-around
               #'ignore buffer))
            (let ((ems--interactive-fn-name 'magit-show-commit)
                  (magit-display-buffer-noselect nil)
                  (emacsvox-magit--setting-up-buffer nil))
              (emacsvox--advice-magit-display-buffer-around
               #'ignore buffer)))
          (should
           (equal calls `((,buffer magit-diff-range)))))
      (kill-buffer buffer))))

(ert-deftest emacsvox-magit-rebase-command-surface-is-covered ()
  "Every current Git Rebase command family should have dedicated feedback."
  (should (= (length emacsvox-magit--rebase-action-targets) 21))
  (should (= (length emacsvox-magit--rebase-view-targets) 3))
  (dolist
      (target
       (append
        (mapcar #'car emacsvox-magit--rebase-action-targets)
        (mapcar #'car emacsvox-magit--rebase-view-targets)
        '(git-rebase-backward-line forward-line)))
    (should (where-is-internal target git-rebase-mode-map)))
  (with-temp-buffer
    (emacsvox-magit-enable-rebase-feedback)
    (should
     (memq
      #'emacsvox-magit--rebase-finish-feedback
      with-editor-post-finish-hook))
    (should
     (memq
      #'emacsvox-magit--rebase-cancel-feedback
      with-editor-post-cancel-hook))))

(ert-deftest emacsvox-magit-rebase-facts-preserve-action-variants ()
  "Rebase facts distinguish fixup and merge message policies."
  (dolist
      (entry
       '(("pick abc # subject" . pick)
         ("fixup -c abc # subject" . fixup-edit-message)
         ("fixup -C abc # subject" . fixup-use-message)
         ("merge -c abc label # subject" . merge-edit-message)
         ("merge -C abc label # subject" . merge-use-message)))
    (with-temp-buffer
      (setq comment-start "#")
      (setq git-rebase-comment-re "^#")
      (insert (car entry))
      (should
       (equal
        (emacsvox-magit-rebase-facts 'inspect 'focus-entered)
        (list
         :role 'vcs-rebase-entry
         :vcs-operation 'inspect
         :vcs-rebase-action (cdr entry)
         :events '(focus-entered)))))))

(ert-deftest emacsvox-magit-rebase-edit-announces-operation-and-focus ()
  "A rebase edit reports both the operation and current focused entry."
  (with-temp-buffer
    (setq comment-start "#")
    (setq git-rebase-comment-re "^#")
    (insert
     (propertize "pick" 'face 'git-rebase-action)
     (propertize " abc # subject" 'face 'git-rebase-description))
    (goto-char (point-min))
    (let ((ems--interactive-fn-name 'git-rebase-squash)
          calls)
      (cl-letf
          (((symbol-function 'emacsvox-aural-submit)
            (lambda (content &rest arguments)
              (push (cons content arguments) calls))))
        (should
         (eq
          (emacsvox--advice-git-rebase-squash-around
           (lambda ()
             (delete-region (point-min) (+ (point-min) 4))
             (goto-char (point-min))
             (insert (propertize "squash" 'face 'git-rebase-action))
             'changed))
          'changed)))
      (pcase-let* ((`((,content . ,arguments)) calls)
                   (facts (plist-get arguments :facts))
                   (actions
                    (plist-get arguments :compatibility-actions)))
        (should (equal content "Squash. squash abc # subject"))
        (should
         (eq (get-text-property 0 'personality content) 'voice-annotate))
        (should
         (eq
          (get-text-property (length "Squash. ") 'face content)
          'git-rebase-action))
        (should
         (equal
          facts
          '(:role vcs-rebase-entry
            :vcs-operation squash
            :vcs-rebase-action squash
            :events (operation-completed))))
        (should (eq (plist-get arguments :occasion) 'state-change))
        (should
         (equal
          (mapcar
           #'emacsvox-aural-compatibility-action-value actions)
          '(select-object)))))))

(ert-deftest emacsvox-magit-rebase-no-op-is-not-reported-as-success ()
  "A rebase command that makes no edit reports failure and preserves its result."
  (with-temp-buffer
    (setq comment-start "#")
    (setq git-rebase-comment-re "^#")
    (insert "pick abc # subject")
    (let ((ems--interactive-fn-name 'git-rebase-drop)
          calls)
      (cl-letf
          (((symbol-function 'emacsvox-magit--present-rebase-line)
            (lambda (&rest arguments) (push arguments calls))))
        (should
         (eq
          (emacsvox--advice-git-rebase-drop-around
           (lambda () 'unchanged))
          'unchanged)))
      (should
       (equal
        calls
        '((drop operation-failed state-change warn-user
           "No drop change")))))))

(defun emacsvox-magit-test--plan (text body)
  "Run BODY in an isolated Git Rebase buffer containing TEXT."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert text "\n\n# Instructions\n")
      (goto-char (point-min))
      (let ((with-editor-emacsclient-executable nil)
            (git-rebase-auto-advance nil) (git-rebase-show-instructions t))
        (cl-letf (((symbol-function 'magit-get) #'ignore)
                  ((symbol-function 'magit-git-version>=) (lambda (&rest _) t)))
          (git-rebase-mode)
          (funcall body))))))

(ert-deftest emacsvox-magit-rebase-moves-require-a-new-position ()
  (emacsvox-magit-test--plan
   "pick 1122334 # Lime\npick 2233445 # Pears"
   (lambda ()
     (should-not (cadr (emacsvox-test--command-output 'git-rebase-backward-line)))
     (should (string-search "Pears" (car (emacsvox-test--command-output 'forward-line))))
     (should (string-search "Lime" (car (emacsvox-test--command-output 'git-rebase-backward-line))))
     (goto-char (point-max))
     (should-not (cadr (emacsvox-test--command-output 'forward-line)))))
  (with-temp-buffer
    (insert "First\nSecond")
    (goto-char (point-min))
    (should-not (cadr (emacsvox-test--command-output 'forward-line)))
    (should (looking-at "Second"))))

(ert-deftest emacsvox-magit-rebase-action-preserves-each-subject-on-rewrite ()
  (emacsvox-magit-test--plan
   "pick 1122334 # Lime\npick 2233445 # Red Pears\npick 3344556 # Pears"
   (lambda ()
     (save-excursion
       (search-forward "Pears")
       (overlay-put (make-overlay (- (point) 5) (point)) 'secret t))
     (let* ((git-rebase-auto-advance t)
            (out (emacsvox-test--command-output 'git-rebase-pick)))
       (should (looking-at "pick 2233445"))
       (should (string-search "No pick change" (car out)))
       (emacsvox-test--check-live-only out "Pears"))
     (let ((transient-mark-mode t))
       (set-mark (pos-eol 2))
       (let* ((out (emacsvox-test--command-output 'git-rebase-drop))
              (facts (emacsvox-aural-concrete-plan-facts (car (cadr out)))))
         (should (equal (plist-get facts :events) '(operation-completed)))
         (should (looking-at "drop 2233445 # Red Pears\ndrop 3344556 # Pears"))
         (should (string-search "Red" (nth 2 out)))
         (emacsvox-test--check-live-only out "Pears")))
     (deactivate-mark)
     (let ((out (emacsvox-test--command-output 'forward-line)))
       (should (string-search "Pears" (nth 2 out))))
     (emacsvox-test--check-live-only
      (emacsvox-test--command-output 'git-rebase-backward-line) "Pears"))))

(ert-deftest emacsvox-magit-rebase-label-keeps-input-and-subject-marks ()
  (skip-unless (display-graphic-p))
  (emacsvox-magit-test--plan
   "label Pears # Peach"
   (lambda ()
     (save-excursion
       (while (re-search-forward "Pears\\|Peach" nil t)
         (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)))
     (let ((unread-command-events (list 13)) (minibuffer-history nil))
       (let ((out (emacsvox-test--command-output 'git-rebase-label)))
         (emacsvox-test--check-live-only out "Pears")
         (emacsvox-test--check-live-only out "Peach")))
     (let ((unread-command-events (list 13)) (minibuffer-history nil))
       (minibuffer-with-setup-hook
           (lambda ()
             (goto-char (point-max))
             (insert "Lime")
             (overlay-put (make-overlay (- (point) 4) (point)) 'secret t))
         (let ((out (emacsvox-test--command-output 'git-rebase-label)))
           (should (looking-at "label PearsLime"))
           (emacsvox-test--check-live-only out "Pears")
           (emacsvox-test--check-live-only out "Lime")))))))

(ert-deftest emacsvox-magit-rebase-completion-feedback-is-user-driven ()
  "Rebase finish and cancel hooks are silent unless invoked interactively."
  (let (calls)
    (cl-letf
        (((symbol-function 'emacsvox-magit--submit-text)
          (lambda (&rest arguments) (push arguments calls))))
      (let ((ems--interactive-fn-name nil))
        (emacsvox-magit--rebase-finish-feedback)
        (emacsvox-magit--rebase-cancel-feedback))
      (let ((ems--interactive-fn-name 'with-editor-finish))
        (emacsvox-magit--rebase-finish-feedback))
      (let ((ems--interactive-fn-name 'with-editor-cancel))
        (emacsvox-magit--rebase-cancel-feedback)))
    (should (= (length calls) 2))
    (should
     (equal
      (mapcar #'car (nreverse calls))
      '("Submitted interactive rebase"
        "Canceled interactive rebase")))))

(ert-deftest emacsvox-magit-face-inventory-is-current ()
  "Every current Magit and Git editing face should be classified."
  (let ((configured
         (sort
          (append
           (mapcar #'car emacsvox-magit--face-voice-map)
           emacsvox-magit--unvoiced-faces
           nil)
          (lambda (a b) (string< (symbol-name a) (symbol-name b)))))
        (current
         (sort
          (seq-filter
           (lambda (face)
             (let ((name (symbol-name face)))
               (or
                (string-prefix-p "magit-" name)
                (string-prefix-p "git-rebase-" name)
                (string-prefix-p "git-commit-" name))))
           (face-list))
          (lambda (a b) (string< (symbol-name a) (symbol-name b))))))
    (should (equal configured current))
    (should (= (length configured) 126))
    (should
     (= (length configured)
        (length (delete-dups (copy-sequence configured)))))))

(ert-deftest emacsvox-magit-face-voices-are-explicit ()
  "All content-bearing Magit faces resolve to their declared personalities."
  (dolist (entry emacsvox-magit--face-voice-map)
    (should
     (eq
      (voice-setup-get-voice-for-face (car entry))
      (cadr entry))))
  (dolist (face emacsvox-magit--unvoiced-faces)
    (should-not (voice-setup-get-voice-for-face face)))
  (should-not
   (plist-get
    (voice-setup-face-mapping-diagnostic
     'magit-diff-added-highlight)
    :conflict)))

(ert-deftest emacsvox-magit-removed-targets-are-not-recreated ()
  "Do not install phantom advice for removed Magit commands."
  (dolist
      (target
       '(magit-mark-item
         magit-ignore-file
         magit-ignore-item
         magit-ignore-item-locally
         magit-stage-file
         magit-unstage-file
         magit-blame-toggle-headings))
    (should-not (fboundp target))))

(ert-deftest emacsvox-magit-advice-is-directly-registered ()
  "Magit advice uses native advice directly."
  (dolist (target emacsvox-magit--simple-advice-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (should (fboundp function))
      (should (advice-member-p function target))))
  (dolist (target emacsvox-magit--copy-targets)
    (should
     (advice-member-p
      (intern (format "emacsvox--advice-%s-around" target))
      target)))
  (dolist (target emacsvox-magit--destination-targets)
    (should
     (advice-member-p
      (intern (format "emacsvox--advice-%s-around" target))
      target)))
  (dolist (target emacsvox-magit--browse-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-around" target))))
      (should (fboundp function))
      (should (advice-member-p function target))))
  (dolist (entry emacsvox-magit--log-select-advice)
    (pcase-let ((`(,target ,function) entry))
      (should (advice-member-p function target))))
  (should
   (advice-member-p
    #'emacsvox--advice-magit-diff-show-or-scroll-up-around
    'magit-diff-show-or-scroll-up))
  (should
   (advice-member-p
    #'emacsvox--advice-magit-diff-show-or-scroll-down-around
    'magit-diff-show-or-scroll-down))
  (dolist (target (append emacsvox-magit--navigation-targets
                          emacsvox-magit--blame-navigation-targets
                          emacsvox-magit--section-movement-targets
                          emacsvox-magit--reference-navigation-targets))
    (should
     (advice-member-p
      (intern (format "emacsvox--advice-%s-around" target))
      target)))
  (should
   (advice-member-p
    #'emacsvox--advice-magit-setup-buffer-internal-around
    'magit-setup-buffer-internal))
  (should
   (advice-member-p
    #'emacsvox--advice-magit-display-buffer-around
    'magit-display-buffer))
  (dolist
      (entry
       '((magit-run-git emacsvox--advice-magit-run-git-around)
         (magit-git emacsvox--advice-magit-git-around)
         (magit-run-git-with-input
          emacsvox--advice-magit-run-git-with-input-around)
         (magit-start-process
          emacsvox--advice-magit-start-process-around)
         (magit-process-kill
          emacsvox--advice-magit-process-kill-around)
         (magit-diff-refresh
          emacsvox--advice-magit-diff-refresh-around)
         (magit-log-refresh
          emacsvox--advice-magit-log-refresh-around)
         (magit-mouse-toggle-section
          emacsvox--advice-magit-mouse-toggle-section-around)
         (magit-patch-save
          emacsvox--advice-magit-patch-save-around)
         (magit-do-async-shell-command
          emacsvox--advice-magit-do-async-shell-command-around)))
    (pcase-let ((`(,target ,function) entry))
      (should (advice-member-p function target))))
  (dolist (target (append '(git-rebase-backward-line)
                          (mapcar #'car emacsvox-magit--rebase-action-targets)
                          (mapcar #'car emacsvox-magit--rebase-view-targets)))
    (should
     (advice-member-p
      (intern (format "emacsvox--advice-%s-around" target))
      target)))
  (should
   (advice-member-p
    #'emacsvox--advice-git-rebase-forward-line-around
    'forward-line)))

(ert-deftest emacsvox-magit-diff-scroll-calls-original-once ()
  "Diff scrolling calls once, preserves its result, and announces motion."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert "a\nb")
      (goto-char (point-min))
      (let ((ems--interactive-fn-name 'magit-diff-show-or-scroll-up)
            (calls 0)
            events)
        (cl-letf
            (((symbol-function 'scroll-up)
              (lambda (&rest _)
                (forward-line 1)))
             ((symbol-function 'emacsvox-aural-submit)
              (lambda (content &rest arguments)
                (push
                 (list
                  content
                  (plist-get arguments :facts)
                  (mapcar
                   #'emacsvox-aural-compatibility-action-value
                   (plist-get arguments :compatibility-actions)))
                 events))))
          (should
           (eq
            'scrolled
            (emacsvox--advice-magit-diff-show-or-scroll-up-around
             (lambda ()
               (cl-incf calls)
               (scroll-up)
               'scrolled)))))
        (should (= calls 1))
        (should
         (equal
          events
          '(("b"
             (:role vcs-view :vcs-view-kind diff
              :events (vcs-diff-scrolled))
             (scroll)))))))))

(ert-deftest emacsvox-magit-diff-scroll-noninteractive-calls-once ()
  "A noninteractive diff call has no duplicate invocation."
  (let ((calls 0)
        (ems--interactive-fn-name nil))
    (should
     (eq
      'result
      (emacsvox--advice-magit-diff-show-or-scroll-up-around
       (lambda () (cl-incf calls) 'result))))
    (should (= calls 1))))

(ert-deftest emacsvox-magit-diff-display-is-not-misreported-as-scroll ()
  "Confirm the view only when a revision was displayed."
  (save-window-excursion
    (with-temp-buffer
      (let ((magit-post-display-buffer-hook nil)
            (magit-pre-display-buffer-hook nil)
            (magit-display-buffer-function #'display-buffer)
            (magit-display-buffer-noselect t)
            calls)
        (setq major-mode 'magit-revision-mode)
        (cl-letf (((symbol-function 'emacsvox-aural-submit)
                   (lambda (content &rest arguments)
                     (push (list content (plist-get arguments :facts)
                                 (mapcar #'emacsvox-aural-compatibility-action-value
                                         (plist-get arguments :compatibility-actions)))
                           calls))))
          (dolist (show '(nil t))
            (let ((ems--interactive-fn-name 'magit-diff-show-or-scroll-down))
              (should
               (eq (emacsvox--advice-magit-diff-show-or-scroll-down-around
                    (lambda ()
                      (when show (magit-display-buffer (current-buffer)))
                      'done))
                   'done)))
            (unless show (should-not calls)))
          (should (equal calls '(("Displayed commit in other window"
                                  (:role vcs-view :vcs-view-kind commit
                                   :events (vcs-commit-displayed))
                                  (open-object))))))))))

(ert-deftest emacsvox-magit-rebase-noncommit-line-cannot-display-a-commit ()
  (emacsvox-magit-test--plan
   "label Lime"
   (lambda ()
     (dolist (target (mapcar #'car emacsvox-magit--rebase-view-targets))
       (should-not (cadr (emacsvox-test--command-output target)))))))

(ert-deftest emacsvox-magit-diff-unchanged-scroll-is-quiet ()
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert "A single line")
      (goto-char (point-min))
      (let ((ems--interactive-fn-name 'magit-diff-show-or-scroll-up))
        (cl-letf (((symbol-function 'scroll-up) #'ignore)
                  ((symbol-function 'emacsvox-aural-submit) #'ert-fail)
                  ((symbol-function 'emacsvox-aural-submit-actions) #'ert-fail))
          (emacsvox--advice-magit-diff-show-or-scroll-up-around
           (lambda () (scroll-up))))))))

(ert-deftest emacsvox-magit-rebase-scroll-reads-the-page-in-the-other-window ()
  "Read the actual scrolled revision while leaving the plan selected."
  (skip-unless (display-graphic-p))
  (emacsvox-magit-test--plan
   "pick 1122334 # Lime"
   (lambda ()
     (delete-other-windows)
     (let ((plan (selected-window)) (window (split-window-below)))
       (with-temp-buffer
         (let ((revision (current-buffer)))
           (setq major-mode 'magit-revision-mode)
           (setq-local magit-buffer-revision "1122334" magit-buffer-revision-oid "1234")
           (insert "Pears\n")
           (overlay-put (make-overlay 1 6) 'secret t)
           (dotimes (n 150) (insert (format "Line %d\n" n)))
           (goto-char (point-min))
           (set-window-buffer window revision)
           (redisplay t)
           (cl-letf (((symbol-function 'magit-get-mode-buffer) (lambda (&rest _) revision))
                     ((symbol-function 'magit-rev-parse) (lambda (&rest _) "1234")))
             (with-selected-window plan
               (let* ((out (emacsvox-test--command-output 'git-rebase-show-or-scroll-up))
                      (facts (emacsvox-aural-concrete-plan-facts (car (cadr out)))))
                 (should (equal (plist-get facts :events) '(vcs-diff-scrolled)))
                 (should (string-search "Line " (car out)))
                 (should (> (window-start window) 1)))
               (let ((out (emacsvox-test--command-output 'git-rebase-show-or-scroll-down)))
                 (should (eq (selected-window) plan))
                 (should (= (window-start window) 1))
                 (should-not (string-search "Displayed commit" (car out)))
                 (emacsvox-test--check-live-only out "Pears"))))))))))

(ert-deftest emacsvox-magit-reference-navigation-is-accurate ()
  "Reference navigation distinguishes movement from an exhausted search."
  (with-temp-buffer
    (insert "first\nsecond")
    (goto-char (point-min))
    (let ((ems--interactive-fn-name 'magit-next-reference)
          calls)
      (cl-letf
          (((symbol-function 'emacsvox-aural-submit)
            (lambda (content &rest arguments)
              (push
               (list
                content
                (plist-get arguments :facts)
                (mapcar
                 #'emacsvox-aural-compatibility-action-value
                 (plist-get arguments :compatibility-actions)))
               calls))))
        (emacsvox-magit--call-reference-navigation
         (lambda (&rest _) (forward-line 1))
         'magit-next-reference nil)
        (should
         (equal
          calls
          '(("second"
             (:role vcs-view :vcs-view-kind other
              :events (focus-entered)
              :vcs-operation magit-next-reference)
             (select-object)))))))))

(ert-deftest emacsvox-magit-reference-boundary-is-not-selection ()
  "An exhausted reference search reports a boundary, not movement."
  (with-temp-buffer
    (let ((ems--interactive-fn-name 'magit-previous-reference)
          message-state
          calls)
      (cl-letf
          (((symbol-function 'emacsvox-aural-submit)
            (lambda (content &rest arguments)
              (push
               (list
                content
                (plist-get arguments :facts)
                (mapcar
                 #'emacsvox-aural-compatibility-action-value
                 (plist-get arguments :compatibility-actions)))
               calls))))
        (emacsvox-magit--call-reference-navigation
         (lambda (&rest _)
           (setq
            message-state
            (list emacsvox-speak-messages inhibit-message))
           'boundary)
         'magit-previous-reference nil)
        (should (equal message-state '(nil t)))
        (should
         (equal
          calls
          '(("No more references"
             (:role vcs-view :vcs-view-kind other
              :events (operation-failed)
              :vcs-operation magit-previous-reference)
             (warn-user)))))))))

(ert-deftest emacsvox-magit-blob-navigation-identifies-revision ()
  "Changing blobs speaks the selected revision, file, and source line."
  (with-temp-buffer
    (insert "source line")
    (setq-local magit-buffer-revision "abc123")
    (setq-local magit-buffer-file-name "lisp/example.el")
    (should
     (equal
      (substring-no-properties (emacsvox-magit--blob-summary))
      "abc123, lisp/example.el. source line"))))

(ert-deftest emacsvox-magit-copy-feedback-reports-the-value ()
  "Copying a concise Magit value speaks it in one native transaction."
  (let ((ems--interactive-fn-name 'magit-copy-section-value)
        (kill-ring '("abc123"))
        calls)
    (cl-letf
        (((symbol-function 'emacsvox-aural-submit)
          (lambda (content &rest arguments)
            (push
             (list
              content
              (plist-get arguments :facts)
              (mapcar
               #'emacsvox-aural-compatibility-action-value
               (plist-get arguments :compatibility-actions)))
             calls))))
      (should
       (eq
        (emacsvox-magit--call-copy-command
         (lambda (&rest _) (kill-new "abc123") 'copied)
         'magit-copy-section-value nil)
        'copied))
      (should
       (equal
        (mapcar
         (lambda (call)
           (cons (substring-no-properties (car call)) (cdr call)))
         calls)
        '(("Copied. abc123"
           (:role vcs-view :vcs-view-kind other
            :events (operation-completed)
            :vcs-operation magit-copy-section-value)
           (mark-object))))))))

(ert-deftest emacsvox-magit-copy-feedback-summarizes-large-content ()
  "Copy feedback does not unexpectedly speak a large patch."
  (should (equal (emacsvox-magit--copied-content "one\ntwo\nthree") "Copied 3 lines"))
  (should (equal (emacsvox-magit--copied-content "one\n") "Copied 1 line"))
  (should (equal (emacsvox-magit--copied-content (make-string 201 ?x))
                 "Copied 201 characters")))

(ert-deftest emacsvox-magit-process-kill-reports-interrupt ()
  "The first process-kill request is identified as an interrupt."
  (let ((ems--interactive-fn-name 'magit-process-kill)
        calls)
    (cl-letf
        (((symbol-function 'magit-section-value-if)
          (lambda (_) 'fake-process))
         ((symbol-function 'process-status)
          (lambda (_) 'run))
         ((symbol-function 'process-get)
          (lambda (&rest _) nil))
         ((symbol-function 'emacsvox-aural-submit)
          (lambda (content &rest arguments)
            (push
             (list
              content
              (plist-get arguments :facts)
              (mapcar
               #'emacsvox-aural-compatibility-action-value
               (plist-get arguments :compatibility-actions)))
             calls))))
      (should
       (eq
        (emacsvox-magit--call-process-kill
         (lambda (&rest _) 'interrupted)
         nil)
        'interrupted))
      (should
       (equal
        calls
        '(("Interrupted process"
           (:role vcs-process :events (operation-completed)
            :vcs-operation interrupt)
           (close-object))))))))

(ert-deftest emacsvox-magit-process-kill-reports-no-target ()
  "Process kill reports the absence of a running process as failure."
  (let ((ems--interactive-fn-name 'magit-process-kill)
        calls)
    (cl-letf
        (((symbol-function 'magit-section-value-if)
          (lambda (_) nil))
         ((symbol-function 'emacsvox-aural-submit)
          (lambda (content &rest arguments)
            (push
             (list
              content
              (plist-get arguments :facts)
              (mapcar
               #'emacsvox-aural-compatibility-action-value
               (plist-get arguments :compatibility-actions)))
             calls))))
      (emacsvox-magit--call-process-kill
       (lambda (&rest _) 'no-process)
       nil)
      (should
       (equal
        calls
        '(("No process at point"
           (:role vcs-process :events (operation-failed)
            :vcs-operation interrupt)
           (warn-user))))))))

(ert-deftest emacsvox-magit-section-description-is-native ()
  "Section inspection submits concise identity and semantic context."
  (let ((ems--interactive-fn-name 'magit-describe-section)
        calls)
    (cl-letf
        (((symbol-function 'magit-describe-section-briefly)
          (lambda (&rest _) "#<magit-file-section README>"))
         ((symbol-function 'emacsvox-aural-submit)
          (lambda (content &rest arguments)
            (push
             (list
              content
              (plist-get arguments :facts)
              (plist-get arguments :occasion)
              (mapcar
               #'emacsvox-aural-compatibility-action-value
               (plist-get arguments :compatibility-actions)))
             calls))))
      (emacsvox-magit--describe-section
       (lambda (section) (magit-describe-section-briefly section))
       '(:type file))
      (should
       (equal
        calls
        '(("#<magit-file-section README>"
           (:role vcs-section :section-kind file
            :events (operation-completed)
            :visibility expanded
            :vcs-operation magit-describe-section)
           notification
           (help))))))))

(ert-deftest emacsvox-magit-semantic-occasions-pass-runtime-validation ()
  "Every Magit semantic family accepts its runtime occasions."
  (dolist
      (entry
       '(((:role vcs-section :section-kind file
           :events (focus-entered))
          navigation)
         ((:role vcs-section :section-kind file
           :events (visibility-changed))
          state-change)
         ((:role vcs-section :section-kind file
           :events (operation-completed))
          notification)
         ((:role vcs-view :vcs-view-kind status
           :events (vcs-view-opened))
          navigation)
         ((:role vcs-view :vcs-view-kind status
           :events (vcs-view-opened))
          state-change)
         ((:role vcs-view :vcs-view-kind diff
           :events (operation-completed))
          state-change)
         ((:role vcs-view :vcs-view-kind diff
           :events (operation-completed))
          notification)
         ((:role vcs-blame-chunk :events (focus-entered))
          navigation)
         ((:role vcs-blame-chunk :events (operation-completed))
          inspection)
         ((:role vcs-process :events (operation-completed))
          notification)
         ((:role vcs-rebase-entry :vcs-rebase-action pick
           :events (operation-completed))
          state-change)
         ((:role vcs-rebase-entry :events (focus-entered))
          navigation)
         ((:role vcs-commit-message :events (focus-entered))
          navigation)
         ((:role vcs-commit-message :events (operation-completed))
          state-change)
         ((:role vcs-repository :events (entry-marked))
          state-change)
         ((:role vcs-repository :events (operation-completed))
          notification)))
    (pcase-let ((`(,facts ,occasion) entry))
      (should
       (emacsvox-aural-input-p
        (emacsvox-aural-normalize-input
         facts
         (list :module 'magit :occasion occasion)))))))

(ert-deftest emacsvox-magit-visibility-fragment-replaces-fallback-cue ()
  "The visibility fragment and compatibility fallback produce one cue."
  (let ((emacsvox-aural-active-scheme 'default)
        (emacsvox-aural-enabled-feature-fragments
         '(magit-section-visibility-cues))
        (emacsvox-aural-user-rules nil)
        (emacsvox-aural-session-rules nil)
        (emacsvox-aural-buffer-rules nil)
        submission)
    (cl-letf (((symbol-function 'tts-speak) #'ignore))
      (setq
       submission
       (emacsvox-magit--submit-text
        "expanded section"
        '(:role vcs-section :section-kind file
          :events (visibility-changed)
          :visibility expanded)
        'state-change 'open-object)))
    (let* ((plans (emacsvox-aural-submission-plans submission))
           (plan (car plans)))
      (should (= (length plans) 1))
      (should-not (emacsvox-aural-concrete-plan-after plan))
      (should
       (equal
        (mapcar
         #'emacsvox-aural-concrete-action-id
         (emacsvox-aural-concrete-plan-before plan))
        '(workflow-magit-section-expanded-cue)))
      (should
       (equal
        (mapcar
         #'emacsvox-aural-concrete-action-cue
         (emacsvox-aural-concrete-plan-before plan))
        '(open-object))))))

(ert-deftest emacsvox-magit-destination-command-presents-selected-buffer ()
  "A file destination outside Magit receives explicit view feedback."
  (let ((destination (generate-new-buffer "destination.el"))
        (ems--interactive-fn-name 'magit-diff-visit-file)
        calls)
    (unwind-protect
        (progn
          (with-current-buffer destination
            (emacs-lisp-mode)
            (insert "(message \"destination\")"))
          (cl-letf
              (((symbol-function 'selected-window)
                (lambda () 'fake-window))
               ((symbol-function 'window-buffer)
                (lambda (_) destination))
               ((symbol-function 'emacsvox-aural-submit)
                (lambda (content &rest arguments)
                  (push
                   (list
                    (substring-no-properties content)
                    (plist-get arguments :facts)
                    (mapcar
                     #'emacsvox-aural-compatibility-action-value
                     (plist-get arguments :compatibility-actions)))
                   calls))))
            (should
             (eq
              (emacsvox-magit--call-destination-command
               (lambda (&rest _) 'visited)
               'magit-diff-visit-file nil)
              'visited))
            (should
             (equal
              calls
              '(("destination.el, elisp. (message \"destination\")"
                 (:role vcs-view :vcs-view-kind other
                  :events (vcs-view-opened)
                  :vcs-operation magit-diff-visit-file)
                 (open-object)))))))
      (kill-buffer destination))))

(ert-deftest emacsvox-magit-browse-command-identifies-opened-url ()
  "Opening a URL from Magit receives explicit native feedback."
  (let ((ems--interactive-fn-name 'magit-browse-thing)
        calls)
    (cl-letf
        (((symbol-function 'thing-at-point)
          (lambda (&rest _) "https://example.com/change/1"))
         ((symbol-function 'emacsvox-magit--submit-text)
          (lambda (&rest arguments) (push arguments calls))))
      (should
       (eq
        (emacsvox-magit--call-browse-command
         (lambda (&rest _) 'opened)
         'magit-browse-thing nil)
        'opened)))
    (should
     (equal
      calls
      '(("Opened link in browser. https://example.com/change/1"
         (:role vcs-view :vcs-view-kind other
          :events (operation-completed)
          :vcs-operation magit-browse-thing)
         state-change open-object))))))

(ert-deftest emacsvox-magit-browse-keeps-address-marks ()
  "The browser gets Magit's URL.  Speech respects marks on the displayed part."
  (dolist (command '(magit-browse-thing magit-visit-thing))
    (dolist (scheme '("https://" ""))
      (with-temp-buffer
        (magit-section-mode)
        (let* ((inhibit-read-only t) (voice-lock-mode t)
               (path "www.example.invalid/Pears/Peach/Mute/report")
               (url (concat "https://" path))
               opened)
          (insert "See <URL:" scheme path ">")
          (goto-char (point-min))
          (search-forward "Pears")
          (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)
          (save-excursion
            (search-forward "Peach")
            (put-text-property (match-beginning 0) (point)
                               'emacsvox-aural--password-source 'concealed-text)
            (search-forward "Mute")
            (put-text-property (match-beginning 0) (point) 'personality 'inaudible))
          (cl-letf (((symbol-function 'browse-url)
                     (lambda (address &rest _) (push address opened))))
            (let ((out (emacsvox-test--command-output command)))
              (should (equal opened (list url)))
              (should (= 1 (length (cadr out))))
              (emacsvox-test--check-live-only out "Pears")
              (should-not (string-search "Peach" (prin1-to-string out)))
              (should-not (string-search "Mute" (car out)))
              (should (string-search "https://" (car out)))
              (should (string-search "report" (nth 2 out))))))))))

(ert-deftest emacsvox-magit-log-selection-identifies-commit ()
  "A log selection without a downstream operation reports its commit."
  (let ((ems--interactive-fn-name 'magit-log-select-pick)
        calls)
    (cl-letf
        (((symbol-function 'magit-commit-at-point)
          (lambda () "abc123"))
         ((symbol-function 'emacsvox-aural-submit)
          (lambda (content &rest arguments)
            (push
             (list
              content
              (plist-get arguments :facts)
              (mapcar
               #'emacsvox-aural-compatibility-action-value
               (plist-get arguments :compatibility-actions)))
             calls))))
      (should
       (eq
        (emacsvox--advice-magit-log-select-pick-around
         (lambda (&rest _) 'selected))
        'selected))
      (should
       (equal
        calls
        '(("Selected commit abc123"
           (:role vcs-view :vcs-view-kind log
            :vcs-operation magit-log-select-pick
            :events (operation-completed))
           (select-object))))))))

(ert-deftest emacsvox-magit-log-selection-enriches-downstream-operation ()
  "A log-selection callback supplies commit identity to process feedback."
  (let ((emacsvox-magit--operation-detail "commit abc123"))
    (should
     (equal
      (emacsvox-magit--operation-label 'magit-log-select-pick)
      "log select pick, commit abc123"))))

(ert-deftest emacsvox-magit-specialized-blame-entry-is-distinct ()
  "A specialized blame command identifies the chosen blame direction."
  (let ((ems--interactive-fn-name 'magit-blame-removal)
        calls)
    (cl-letf
        (((symbol-function 'emacsvox-aural-submit)
          (lambda (content &rest arguments)
            (push
             (list
              content
              (plist-get arguments :facts)
              (mapcar
               #'emacsvox-aural-compatibility-action-value
               (plist-get arguments :compatibility-actions)))
             calls))))
      (emacsvox--advice-magit-blame-removal-after)
      (should
       (equal
        calls
        '(("Blaming line removals"
           (:role vcs-view :vcs-view-kind blame
            :events (vcs-view-opened)
            :vcs-operation magit-blame-removal)
           (open-object))))))))

(ert-deftest emacsvox-magit-diff-context-reports-effective-value ()
  "Changing diff context reports the effective count and current line."
  (with-temp-buffer
    (insert "current diff line")
    (let ((ems--interactive-fn-name 'magit-diff-more-context)
          calls)
      (cl-letf
          (((symbol-function 'magit-diff-get-context)
            (lambda () 7))
           ((symbol-function 'emacsvox-aural-submit)
            (lambda (content &rest arguments)
              (push
               (list
                (substring-no-properties content)
                (plist-get arguments :facts)
                (mapcar
                 #'emacsvox-aural-compatibility-action-value
                 (plist-get arguments :compatibility-actions)))
               calls))))
        (emacsvox--advice-magit-diff-more-context-after)
        (should
         (equal
          calls
          '(("Diff context is 7 lines. current diff line"
             (:role vcs-view :vcs-view-kind other
              :events (operation-completed)
              :vcs-operation magit-diff-more-context)
             (task-done)))))))))

(ert-deftest emacsvox-magit-log-limit-reports-all-or-count ()
  "Log-limit descriptions reflect the effective argument."
  (cl-letf
      (((symbol-function 'magit-log-get-commit-limit)
        (lambda () nil)))
    (should
     (equal
      (emacsvox-magit--view-setting-description
       'magit-log-toggle-commit-limit)
      "Showing all commits")))
  (cl-letf
      (((symbol-function 'magit-log-get-commit-limit)
        (lambda () 128)))
    (should
     (equal
      (emacsvox-magit--view-setting-description
       'magit-log-half-commit-limit)
      "Showing up to 128 commits"))))

(ert-deftest emacsvox-magit-refresh-distinguishes-menu-from-application ()
  "Opening a refresh transient is silent here; applying it is presented."
  (with-temp-buffer
    (insert "selected commit")
    (let ((ems--interactive-fn-name 'magit-log-refresh)
          (transient-current-command nil)
          calls)
      (cl-letf
          (((symbol-function 'emacsvox-aural-submit)
            (lambda (&rest _)
              (push 'submitted calls))))
        (should
         (eq
          (emacsvox-magit--call-transient-refresh
           (lambda (&rest _) 'menu)
           'magit-log-refresh nil)
          'menu))
        (should-not calls)
        (should (eq ems--interactive-fn-name 'magit-log-refresh))))
    (let ((ems--interactive-fn-name 'magit-log-refresh)
          (transient-current-command 'magit-log-refresh)
          calls)
      (cl-letf
          (((symbol-function 'emacsvox-aural-submit)
            (lambda (content &rest arguments)
              (push
               (list
                (substring-no-properties content)
                (plist-get arguments :facts)
                (mapcar
                 #'emacsvox-aural-compatibility-action-value
                 (plist-get arguments :compatibility-actions)))
               calls))))
        (should
         (eq
          (emacsvox-magit--call-transient-refresh
           (lambda (&rest _) 'refreshed)
           'magit-log-refresh nil)
          'refreshed))
        (should
         (equal
          calls
          '(("Refreshed Other view. selected commit"
             (:role vcs-view :vcs-view-kind other
              :events (refresh-completed)
              :vcs-operation magit-log-refresh)
             (task-done)))))))))

(ert-deftest emacsvox-magit-mouse-movement-uses-section-feedback ()
  "Mouse point selection is owned by the central section movement hook."
  (with-temp-buffer
    (insert "clicked section")
    (let ((ems--interactive-fn-name 'magit-mouse-set-point)
          calls)
      (cl-letf
          (((symbol-function 'emacsvox-aural-submit)
            (lambda (content &rest arguments)
              (push
               (list
                content
                (plist-get arguments :facts))
               calls))))
        (emacsvox-magit--section-moved
         '(:type commit :hidden nil))
        (should
         (equal
          calls
          '(("clicked section"
             (:role vcs-section :section-kind commit
              :events (focus-entered)
              :visibility expanded)))))))))

(ert-deftest emacsvox-magit-patch-export-identifies-file ()
  "Saving a patch reports the actual destination."
  (let ((ems--interactive-fn-name 'magit-patch-save)
        calls)
    (cl-letf
        (((symbol-function 'emacsvox-aural-submit)
          (lambda (content &rest arguments)
            (push
             (list
              content
              (plist-get arguments :facts)
              (mapcar
               #'emacsvox-aural-compatibility-action-value
               (plist-get arguments :compatibility-actions)))
             calls))))
      (should
       (eq
        (emacsvox--advice-magit-patch-save-around
         (lambda (&rest _) 'saved)
         "/tmp/topic.patch")
        'saved))
      (should
       (equal
        calls
        '(("Saved patch to /tmp/topic.patch"
           (:role vcs-view :vcs-view-kind diff
            :events (operation-completed)
            :vcs-operation magit-patch-save)
           (save-object))))))))

(ert-deftest emacsvox-magit-shell-handoff-identifies-file ()
  "A Dired shell handoff reports that it started and for which file."
  (let ((ems--interactive-fn-name 'magit-do-async-shell-command)
        calls)
    (cl-letf
        (((symbol-function 'emacsvox-aural-submit)
          (lambda (content &rest arguments)
            (push
             (list
              content
              (plist-get arguments :facts)
              (mapcar
               #'emacsvox-aural-compatibility-action-value
               (plist-get arguments :compatibility-actions)))
             calls))))
      (emacsvox--advice-magit-do-async-shell-command-around
       (lambda (&rest _) 'started)
       "/src/README")
      (should
       (equal
        calls
        '(("Started shell command for README"
           (:role vcs-view :vcs-view-kind other
            :vcs-operation magit-do-async-shell-command)
           (progress))))))))

(ert-deftest emacsvox-magit-conflict-choice-is-explicit ()
  "Conflict resolution descriptions identify the version kept."
  (should
   (equal
    (emacsvox-magit--view-setting-description
     'magit-smerge-keep-upper)
    "Kept upper conflict version"))
  (should
   (equal
    (emacsvox-magit--view-setting-description
     'magit-smerge-keep-all)
    "Kept all conflict version")))

(ert-deftest emacsvox-magit-stage-facts-express-intent ()
  "Staging and section visibility have explicit semantic facts."
  (should
   (equal
    (emacsvox-magit-section-facts
     'magit-stage '(:type file :hidden nil))
    '(:role vcs-section
      :section-kind file
      :events (entry-staged)
      :states (staged)
      :visibility expanded)))
  (should
   (equal
    (emacsvox-magit-section-facts
     'magit-section-toggle
     '(:type hunk :hidden t)
     'visibility-changed)
    '(:role vcs-section
      :section-kind hunk
      :events (visibility-changed)
      :visibility folded))))

(ert-deftest emacsvox-magit-line-feedback-is-one-native-submission ()
  "Magit line text, source voice, and cue share one native submission."
  (with-temp-buffer
    (insert (propertize "modified file" 'face 'magit-filename))
    (goto-char (point-min))
    (let (calls)
      (cl-letf
          (((symbol-function 'emacsvox-aural-submit)
            (lambda (content &rest arguments)
              (push (cons content arguments) calls)
              'submission)))
        (should
         (eq
          (emacsvox-magit-present-line
           'select-object 'state-change
           'magit-file-unstage '(:type file :hidden nil))
          'submission)))
      (pcase-let* ((`((,content . ,arguments)) calls)
                   (actions
                    (plist-get arguments :compatibility-actions)))
        (should (equal content "modified file"))
        (should
         (eq (get-text-property 0 'face content) 'magit-filename))
        (should
         (equal
          (plist-get arguments :facts)
          '(:role vcs-section :section-kind file
            :events (entry-unstaged) :states (unstaged)
            :visibility expanded)))
        (should (eq (plist-get arguments :module) 'magit))
        (should (eq (plist-get arguments :occasion) 'state-change))
        (should
         (equal
          (mapcar
           #'emacsvox-aural-compatibility-action-value actions)
          '(select-object)))))))

(ert-deftest emacsvox-magit-blame-navigation-uses-one-native-submission ()
  "Blame content and its overlapping cues are submitted together."
  (with-temp-buffer
    (insert
     (propertize
      "deadbeef" 'personality 'voice-lighten
      'after-string " Author"))
    (goto-char (point-min))
    (let (calls)
      (cl-letf
          (((symbol-function 'emacsvox-aural-submit)
            (lambda (content &rest arguments)
              (push (cons content arguments) calls)
              'submission)))
        (should
         (eq
          (emacsvox-magit-blame-speak 'large-movement)
          'submission)))
      (should (= (length calls) 1))
      (pcase-let* ((`(,content . ,arguments) (car calls))
                   (actions
                    (plist-get arguments :compatibility-actions)))
        (should (equal content "deadbeef Author"))
        (should
         (eq
          (get-text-property 0 'personality content)
          'voice-lighten))
        (should
         (equal
          (plist-get arguments :facts)
          '(:role vcs-blame-chunk :events (focus-entered))))
        (should (eq (plist-get arguments :module) 'magit))
        (should (eq (plist-get arguments :occasion) 'navigation))
        (should
         (equal
          (mapcar
           #'emacsvox-aural-compatibility-action-value actions)
          '(left large-movement)))
        (should
         (equal
          (mapcar
           #'emacsvox-aural-compatibility-action-phase actions)
          '(before before)))))))

(ert-deftest emacsvox-magit-blame-advice-adds-movement-cue ()
  "Report the new chunk once and give no success cue beyond either end."
  (with-temp-buffer
    (insert "First\nMiddle\nLast\n")
    (pcase-dolist (`(,beg ,end ,rev) '((1 7 "a") (7 14 "b") (14 19 "a")))
      (overlay-put (make-overlay beg end) 'magit-blame-chunk
                   (magit-blame-chunk :orig-rev rev)))
    (goto-char (point-min))
    (should (equal (should-error (emacsvox-test--command-output 'magit-blame-previous-chunk))
                   '(user-error "No more chunks")))
    (should (bobp))
    (pcase-dolist (`(,cmd ,line)
                   '((magit-blame-next-chunk "Middle")
                     (magit-blame-previous-chunk "First")
                     (magit-blame-next-chunk-same-commit "Last")
                     (magit-blame-previous-chunk-same-commit "First")
                     (magit-blame-next-chunk-same-commit "Last")))
      (let ((out (emacsvox-test--command-output cmd)))
        (should (= (length (cadr out)) 1))
        (should (string-search "large-movement" (car out)))
        (should (string-search line (car out)))))
    (dotimes (_ 2)
      (should (equal (should-error (emacsvox-test--command-output 'magit-blame-next-chunk))
                     '(user-error "No more chunks")))
      (should (looking-at "Last")))
    (let ((out (emacsvox-test--command-output 'magit-blame-previous-chunk-same-commit)))
      (should (bobp))
      (should (string-search "First" (car out))))
    (goto-char (point-max))
    (dolist (command '(magit-blame-previous-chunk-same-commit magit-blame-next-chunk-same-commit))
      (should (equal (should-error (emacsvox-test--command-output command))
                     '(user-error "No more chunks")))
      (should (eobp)))
    (emacsvox-test--command-output 'magit-blame-previous-chunk)
    (should (looking-at "Last"))))

(ert-deftest emacsvox-magit-empty-blame-is-an-action-only-submission ()
  "An empty blame line still presents its cues through native policy."
  (with-temp-buffer
    (let (calls)
      (cl-letf
          (((symbol-function 'emacsvox-aural-submit)
            (lambda (&rest _)
              (ert-fail "Empty blame content used native submission")))
           ((symbol-function 'emacsvox-aural-submit-actions)
            (lambda (&rest arguments)
              (push arguments calls)
              'submission)))
        (emacsvox-magit-blame-speak 'large-movement))
      (pcase-let* ((`(,arguments) calls)
                   (actions
                    (plist-get arguments :compatibility-actions)))
        (should
         (equal
          (plist-get arguments :facts)
          '(:role vcs-blame-chunk :events (focus-entered))))
        (should (eq (plist-get arguments :module) 'magit))
        (should (eq (plist-get arguments :occasion) 'navigation))
        (should
         (equal
          (mapcar
           #'emacsvox-aural-compatibility-action-value actions)
          '(left large-movement)))))))

(ert-deftest emacsvox-magit-native-blame-presents-one-transaction ()
  "Blame navigation preserves voice, order, and icon policy."
  (dolist (icons-enabled '(t nil))
    (dolist (face-presentation '(t nil))
      (dolist (voice-lock-enabled '(t nil))
        (with-temp-buffer
          (insert (propertize "deadbeef" 'face 'magit-blame-hash))
          (goto-char (point-min))
          (let ((emacsvox-aural-active-scheme 'default)
                (emacsvox-aural-enabled-feature-fragments nil)
                (emacsvox-aural-user-rules nil)
                (emacsvox-aural-session-rules nil)
                (emacsvox-aural-buffer-rules nil)
                (emacsvox-aural-presentation-history nil)
                (emacsvox-aural-presentation-history-limit 20)
                (emacsvox-aural--presentation-sequence 0)
                (emacsvox-aural--submission-sequence 0)
                (emacsvox-aural-plan-presented-hook nil)
                (emacsvox-use-icons icons-enabled)
                (emacsvox-aural-face-presentation-enabled
                 face-presentation)
                (voice-lock-mode voice-lock-enabled)
                events
                submission)
            (cl-letf
                (((symbol-function 'tts-speak)
                  (lambda (prepared)
                    (with-temp-buffer
                      (insert prepared)
                      (tts-audio-format (point-min) (point-max)))))
                 ((symbol-function 'emacsvox-queue-resource)
                  (lambda (_resource) (push 'cue events)))
                 ((symbol-function 'tts-voice-reset-code)
                  (lambda () "RESET"))
                 ((symbol-function 'tts--protocol-queue-code) #'ignore)
                 ((symbol-function 'tts--protocol-queue-text)
                  (lambda (text) (push (list 'text text) events)))
                 ((symbol-function 'tts--protocol-silence) #'ignore))
              (setq
               submission
               (emacsvox-magit-blame-speak 'large-movement)))
            (should (emacsvox-aural-submission-p submission))
            (should
             (equal
              (nreverse events)
              (if icons-enabled
                  '(cue cue (text "deadbeef"))
                '((text "deadbeef")))))
            (should (= (length emacsvox-aural-presentation-history) 1))
            (should
             (= (emacsvox-aural-presentation-record-transaction-id
                 (emacsvox-aural-last-presentation))
                1))
            (let* ((plans (emacsvox-aural-submission-plans submission))
                   (plan (car plans))
                   (context
                    (emacsvox-aural-concrete-plan-context plan))
                   (content
                    (emacsvox-aural-concrete-plan-content plan)))
              (should (= (length plans) 1))
              (should
               (eq
                (plist-get context :icons-enabled)
                icons-enabled))
              (should
               (eq
                (plist-get context :face-presentation-enabled)
                face-presentation))
              (should
               (eq
                (plist-get context :voice-lock-enabled)
                voice-lock-enabled))
              (should
               (equal
                (mapcar
                 #'emacsvox-aural-concrete-action-cue
                 (emacsvox-aural-concrete-plan-before plan))
                (and icons-enabled '(left large-movement))))
              (should
               (equal
                (mapcar
                 #'emacsvox-aural-concrete-action-cue
                 (emacsvox-aural-concrete-plan-after plan))
                nil))
              (should
               (eq
                (emacsvox-aural-concrete-content-voice-request content)
                (if voice-lock-enabled
                    'monotone-extra 'default))))))))))

(ert-deftest emacsvox-magit-view-and-process-facts-express-intent ()
  "Magit view lifecycle and process completion use distinct semantics."
  (should
   (equal
    (emacsvox-magit-view-facts 'diff 'vcs-diff-scrolled)
    '(:role vcs-view :vcs-view-kind diff
      :events (vcs-diff-scrolled))))
  (should
   (equal
    (emacsvox-magit-process-facts t)
    '(:role vcs-process :events (operation-failed)))))

(ert-deftest emacsvox-magit-programmatic-section-visibility-is-silent ()
  "Only a command that changes the displayed folds should speak."
  (with-temp-buffer
    (magit-section-mode)
    (let ((inhibit-read-only t) events)
      (magit-insert-section (root)
        (magit-insert-section (file "sample.txt")
          (magit-insert-heading "sample.txt")
          (magit-insert-section (body)
            (magit-insert-heading "Hunk")
            (insert "+content\n"))))
      (goto-char (point-min))
      (let ((section (magit-current-section)))
        (cl-letf (((symbol-function 'emacsvox-aural-submit)
                   (lambda (&rest _) (push 'text events)))
                  ((symbol-function 'emacsvox-aural-submit-actions)
                   (lambda (&rest _) (push 'action events))))
          (magit-section-hide section)
          (magit-section-show-children section)
          (should-not events)
          (funcall-interactively #'magit-section-hide section)
          (should (invisible-p (line-beginning-position 2)))
          (funcall-interactively #'magit-section-hide section)
          (should (equal events '(action)))
          (funcall-interactively #'magit-section-show-children section)
          (should-not (invisible-p (line-beginning-position 2)))
          (funcall-interactively #'magit-section-show-children section)
          (funcall-interactively #'magit-section-show-headings section)
          (should (equal events '(text action)))
          (magit-section-hide (car (oref section children)))
          (funcall-interactively #'magit-section-show-headings section)
          (should-not (invisible-p (line-beginning-position 3)))
          (should (equal events '(text text action))))))))

(ert-deftest emacsvox-magit-process-feedback-is-asynchronous-and-accurate ()
  "Only asynchronous Magit completion gets feedback, using its true result."
  (let (events)
    (cl-letf
        (((symbol-function 'processp)
          (lambda (value) (eq value 'failed-process)))
         ((symbol-function 'process-get)
          (lambda (&rest _) nil))
         ((symbol-function 'process-status)
          (lambda (_) 'exit))
         ((symbol-function 'process-exit-status)
          (lambda (_) 1))
         ((symbol-function 'emacsvox-aural-submit-actions)
          (lambda (&rest arguments)
            (push
             (list
              (mapcar
               #'emacsvox-aural-compatibility-action-value
               (plist-get arguments :compatibility-actions))
              (plist-get arguments :facts))
             events))))
      (emacsvox--advice-magit-process-finish-after 0)
      (should-not events)
      (emacsvox--advice-magit-process-finish-after 'failed-process)
      (should
       (equal
        events
        '(((warn-user)
           (:role vcs-process :events (operation-failed)))))))))

(ert-deftest emacsvox-magit-synchronous-operation-has-one-lifecycle ()
  "A synchronous Git boundary reports start and its actual exit status."
  (let ((ems--interactive-fn-name 'magit-branch-delete)
        calls)
    (cl-letf
        (((symbol-function 'emacsvox-aural-submit)
          (lambda (content &rest arguments)
            (push
             (list
              content
              (plist-get arguments :facts)
              (mapcar
               #'emacsvox-aural-compatibility-action-value
               (plist-get arguments :compatibility-actions)))
             calls))))
      (should
       (zerop
        (emacsvox-magit--call-synchronous-operation
         (lambda (&rest _) 0)
         '("branch" "--delete" "topic"))))
      (should-not ems--interactive-fn-name)
      (should
       (equal
        (nreverse calls)
        '(("Started branch delete"
           (:role vcs-view :vcs-view-kind other
            :vcs-operation magit-branch-delete)
           (progress))
          ("Completed branch delete"
           (:role vcs-view :vcs-view-kind other
            :vcs-operation magit-branch-delete
            :events (operation-completed))
           (task-done))))))))

(ert-deftest emacsvox-magit-synchronous-operation-reports-failure ()
  "A nonzero exit and a signaled error are failures, never completions."
  (dolist
      (case
       `((7 7)
         (error
          ,(lambda (&rest _)
             (signal 'magit-git-error '("deliberate failure"))))))
    (let ((ems--interactive-fn-name 'magit-reset-hard)
          calls)
      (cl-letf
          (((symbol-function 'emacsvox-aural-submit)
            (lambda (content &rest _)
              (push content calls))))
        (pcase-let ((`(,kind ,value) case))
          (if (eq kind 'error)
              (should-error
               (emacsvox-magit--call-synchronous-operation value nil)
               :type 'magit-git-error)
            (should
             (equal
              (emacsvox-magit--call-synchronous-operation
               (lambda (&rest _) value)
               nil)
              value))))
        (should
         (equal
          (nreverse calls)
          '("Started reset hard" "Failed reset hard")))))))

(ert-deftest emacsvox-magit-dedicated-operation-retains-ownership ()
  "A command with specific feedback bypasses the generic Git boundary."
  (let ((ems--interactive-fn-name 'magit-stage)
        (called 0))
    (cl-letf
        (((symbol-function 'emacsvox-aural-submit)
          (lambda (&rest _)
            (ert-fail "Generic operation feedback was submitted"))))
      (should
       (eq
        (emacsvox-magit--call-synchronous-operation
         (lambda (&rest _)
           (cl-incf called)
           'specific-result)
         nil)
        'specific-result))
      (should (= called 1))
      (should (eq ems--interactive-fn-name 'magit-stage)))))

(ert-deftest emacsvox-magit-remote-input-defers-to-asynchronous-boundary ()
  "Remote input operations leave lifecycle ownership to their process."
  (let ((ems--interactive-fn-name 'magit-apply-patch)
        marker-at-call)
    (cl-letf
        (((symbol-function 'file-remote-p)
          (lambda (&rest _) "/ssh:example:"))
         ((symbol-function 'emacsvox-aural-submit)
          (lambda (&rest _)
            (ert-fail "Synchronous operation feedback was submitted"))))
      (should
       (eq
        (emacsvox--advice-magit-run-git-with-input-around
         (lambda (&rest _)
           (setq marker-at-call ems--interactive-fn-name)
           'remote-result)
         "apply")
        'remote-result))
      (should (eq marker-at-call 'magit-apply-patch))
      (should (eq ems--interactive-fn-name 'magit-apply-patch)))))

(ert-deftest emacsvox-magit-asynchronous-operation-carries-identity ()
  "An asynchronous process retains its initiating command until completion."
  (let ((ems--interactive-fn-name 'magit-push-current-to-pushremote)
        properties
        calls)
    (cl-letf
        (((symbol-function 'process-put)
          (lambda (_process property value)
            (push (cons property value) properties)))
         ((symbol-function 'emacsvox-aural-submit)
          (lambda (content &rest arguments)
            (push (list content (plist-get arguments :facts)) calls))))
      (should
       (eq
        (emacsvox--advice-magit-start-process-around
         (lambda (&rest _) 'fake-process)
         "git" nil "push")
        'fake-process))
      (should-not ems--interactive-fn-name)
      (should
       (equal
        properties
        '((emacsvox-magit-operation-label
           . "push current to pushremote")
          (emacsvox-magit-operation
           . magit-push-current-to-pushremote))))
      (should
       (equal
        calls
        '(("Started push current to pushremote"
           (:role vcs-view :vcs-view-kind other
            :vcs-operation magit-push-current-to-pushremote))))))))

(ert-deftest emacsvox-magit-process-completion-uses-operation-identity ()
  "Process completion reports the operation stored at dispatch time."
  (let (calls)
    (cl-letf
        (((symbol-function 'processp)
          (lambda (value) (eq value 'fake-process)))
         ((symbol-function 'process-status)
          (lambda (_) 'exit))
         ((symbol-function 'process-exit-status)
          (lambda (_) 0))
         ((symbol-function 'process-get)
          (lambda (_process property)
            (pcase property
              ('emacsvox-magit-operation
               'magit-push-current-to-pushremote)
              ('emacsvox-magit-operation-label
               "push current to pushremote"))))
         ((symbol-function 'emacsvox-aural-submit)
          (lambda (content &rest arguments)
            (push
             (list
              content
              (plist-get arguments :facts)
              (mapcar
               #'emacsvox-aural-compatibility-action-value
               (plist-get arguments :compatibility-actions)))
             calls))))
      (emacsvox--advice-magit-process-finish-after 'fake-process)
      (should
       (equal
        calls
        '(("Completed push current to pushremote"
           (:role vcs-process :events (operation-completed)
            :vcs-operation magit-push-current-to-pushremote)
           (task-done))))))))

(ert-deftest emacsvox-magit-special-feedback-has-accurate-semantics ()
  "Commit display and diff cycling are not reported as section expansion."
  (let (events)
    (cl-letf
        (((symbol-function 'emacsvox-aural-submit-actions)
          (lambda (&rest arguments)
            (push
             (list
              (mapcar
               #'emacsvox-aural-compatibility-action-value
               (plist-get arguments :compatibility-actions))
              (plist-get arguments :facts)
              (plist-get arguments :occasion))
             events))))
      (let ((ems--interactive-fn-name 'magit-show-commit))
        (emacsvox--advice-magit-show-commit-after))
      (emacsvox-magit--present-fold 'magit-section-cycle-diffs nil))
    (should
     (equal
      (nreverse events)
      '(((open-object)
         (:role vcs-view :vcs-view-kind commit
          :events (vcs-view-opened))
         navigation)
        ((large-movement)
         (:role vcs-view :vcs-view-kind diff
          :events (visibility-changed))
         state-change))))))

(ert-deftest emacsvox-magit-diff-feedback-has-view-context ()
  "Diff scrolling keeps its compatibility output inside one view submission."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert "a\nb")
      (goto-char (point-min))
      (let ((ems--interactive-fn-name 'magit-diff-show-or-scroll-up)
            events)
        (cl-letf
            (((symbol-function 'scroll-up)
              (lambda (&rest _)
                (forward-line 1)))
             ((symbol-function 'emacsvox-aural-submit)
              (lambda (content &rest arguments)
                (push
                 (list
                  content
                  (plist-get arguments :facts)
                  (plist-get arguments :occasion)
                  (mapcar
                   #'emacsvox-aural-compatibility-action-value
                   (plist-get arguments :compatibility-actions)))
                 events))))
          (emacsvox--advice-magit-diff-show-or-scroll-up-around
           (lambda () (scroll-up))))
        (should
         (equal
          (nreverse events)
          '(("b"
             (:role vcs-view :vcs-view-kind diff
              :events (vcs-diff-scrolled))
             navigation
             (scroll)))))))))

;;; Regression coverage against real Magit commands and Git repositories:

(defvar emacsvox-magit-test--calls nil)

(defun emacsvox-magit-test--capture (content &rest arguments)
  (push (cons content arguments) emacsvox-magit-test--calls))

(defun emacsvox-magit-test--git (&rest arguments)
  (with-temp-buffer
    (should (zerop (apply #'process-file "git" nil t nil arguments)))
    (string-trim (buffer-string))))

(defun emacsvox-magit-test--wait-for-output ()
  "Let Magit run pending process filters and sentinels between checks."
  ;; In graphical Emacs 30, polling alone can leave the sentinel of an
  ;; exited Git process pending after a Blame session until redisplay.
  (if (display-graphic-p) (sit-for 0.05) (accept-process-output nil 0.05)))

(defmacro emacsvox-magit-test--with-repository (&rest body)
  "Run BODY in an isolated Git repository, capturing speech submissions."
  (declare (indent 0))
  `(let* ((directory (file-name-as-directory (make-temp-file "emacsvox-magit-" t)))
          (default-directory directory)
          (process-environment (append '("GIT_CONFIG_GLOBAL=/dev/null"
                                         "GIT_CONFIG_NOSYSTEM=1")
                                       process-environment))
          ;; These Git commands need no editor.  Use With-Editor's fallback
          ;; so a real asynchronous checkout can run without a server socket.
          (with-editor-emacsclient-executable nil)
          (magit-auto-revert-mode nil)
          (magit-save-repository-buffers nil)
          (magit-pre-call-git-hook nil)
          (magit-credential-hook nil)
          (magit-process-raise-error nil)
          (magit-inhibit-refresh t)
          (magit-wip-mode nil)
          (emacsvox-magit-test--calls nil))
     (unwind-protect
         (progn
           (emacsvox-magit-test--git "init" "-q" "-b" "main")
           (emacsvox-magit-test--git "config" "user.name" "Speech Test")
           (emacsvox-magit-test--git "config" "user.email" "test@example.invalid")
           (write-region "initial\n" nil "sample.txt" nil 'silent)
           (emacsvox-magit-test--git "add" "sample.txt")
           (emacsvox-magit-test--git "commit" "-qm" "Fixture")
           (with-temp-buffer
             (cl-letf (((symbol-function 'emacsvox-aural-submit)
                        #'emacsvox-magit-test--capture)
                       ((symbol-function 'emacsvox-aural-submit-actions)
                        (lambda (&rest args)
                          (apply #'emacsvox-magit-test--capture nil args))))
               ,@body)))
       (dolist (buffer (buffer-list))
         (when (with-current-buffer buffer
                 (string-prefix-p directory default-directory))
           (with-current-buffer buffer (set-buffer-modified-p nil))
           (kill-buffer buffer)))
       (delete-directory directory t))))

(defmacro emacsvox-magit-test--with-visit (&rest body)
  "Run BODY at a changed file in Status with real speech submissions."
  (declare (indent 0))
  `(let ((submit (symbol-function 'emacsvox-aural-submit))
         (actions (symbol-function 'emacsvox-aural-submit-actions)))
     (emacsvox-magit-test--with-repository
       (save-window-excursion
         (write-region "First line\n" nil "Peach.txt" nil 'silent)
         (emacsvox-magit-test--git "add" "Peach.txt")
         (emacsvox-magit-test--git "commit" "-qm" "First harvest")
         (write-region "Lemon tree\n" nil "Peach.txt" nil 'silent)
         (emacsvox-magit-test--git "commit" "-qam" "Second harvest")
         (write-region "Red Pears harvest\n" nil "Peach.txt" nil 'silent)
         (let* ((magit-inhibit-refresh nil)
                (emacsvox-speak-messages nil)
                (status (magit-status-setup-buffer directory)))
           (switch-to-buffer status)
           (delete-other-windows)
           (let ((file (magit-get-section '((file . "Peach.txt") (unstaged) (status)))))
             (magit-section-show file)
             (goto-char (oref file start)))
           (cl-letf (((symbol-function 'emacsvox-aural-submit) submit)
                     ((symbol-function 'emacsvox-aural-submit-actions) actions))
             ,@body))))))

(ert-deftest emacsvox-magit-diff-visit-keeps-marked-file-name ()
  "Protect the file in the selected buffer and its recorded source label."
  (emacsvox-magit-test--with-visit
    (search-forward "Peach")
    (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)
    (search-forward "Lemon")
    (dolist (step '((magit-diff-visit-file "Lemon")
                    (magit-blob-previous "First")
                    (magit-blob-next "Lemon")
                    (magit-blob-visit-file nil)))
      (let ((out (emacsvox-test--command-output (car step))))
        (emacsvox-test--check-live-only out "Peach")
        (should (string-search ".txt" (nth 2 out)))
        (should-not (string-search "Peach" (emacsvox-aural--feedback-buffer-name)))
        (when (cadr step) (should (string-search (cadr step) (car out))))))
    (should (equal buffer-file-name (expand-file-name "Peach.txt" directory)))
    (should-not (text-properties-at 0 buffer-file-name))
    (switch-to-buffer status)
    (search-forward "Pears")
    (let ((out (emacsvox-test--command-output 'magit-diff-visit-file-other-window)))
      (emacsvox-test--check-live-only out "Peach")
      (should (string-search "harvest" (nth 2 out))))))

(ert-deftest emacsvox-magit-diff-visit-reads-the-selected-side ()
  "Use the matching old or new diff row only for the spoken destination."
  (emacsvox-magit-test--with-visit
    (let ((text-mode-hook (cons (lambda () (setq-local voice-lock-mode t)) text-mode-hook))
          (magit-diff-visit-previous-blob t))
      (save-excursion
        (dolist (word '("Lemon" "Red" "Pears"))
          (search-forward word)
          (if (equal word "Red")
              (with-silent-modifications
                (put-text-property (match-beginning 0) (point) 'personality 'inaudible))
            (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t))))
      (pcase-dolist
          (`(,needle ,command ,word ,rest)
           '(("Pears" magit-diff-visit-file "Pears" "harvest")
             ("Lemon" magit-diff-visit-file-other-window "Lemon" "tree")
             ("Lemon" magit-diff-visit-worktree-file "Pears" "harvest")
             ("@@" magit-diff-visit-file "Pears" "harvest")
             ("Peach.txt" magit-diff-visit-file "Pears" "harvest")))
        (switch-to-buffer status)
        (delete-other-windows)
        (goto-char (point-min))
        (search-forward needle)
        (let ((out (emacsvox-test--command-output command)))
          (emacsvox-test--check-live-only out word)
          (should (string-search rest (nth 2 out)))
          (should-not (string-search "Red" (car out)))
          (should (= 1 (length (nth 1 out))))
          (should-not (buffer-modified-p))
          (should-not (emacsvox-aural--masked-completion-p (pos-bol) (pos-eol))))))))

(ert-deftest emacsvox-magit-diff-visit-respects-an-edited-destination ()
  "Don't apply the diff's marks by column to a different source line."
  (emacsvox-magit-test--with-visit
    (search-forward "Pears")
    (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)
    (let ((file (find-file-noselect "Peach.txt")))
      (with-current-buffer file
        (goto-char (point-min))
        (search-forward "Pears")
        (replace-match "Grape" t t)
        (search-forward "harvest")
        (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t))
      (let ((out (emacsvox-test--command-output 'magit-diff-visit-file)))
        (should (eq (window-buffer) file))
        (should (buffer-modified-p file))
        (should (string-search "Grape" (nth 2 out)))
        (should-not (string-search "Pears" (car out)))
        (emacsvox-test--check-live-only out "harvest")))))

(ert-deftest emacsvox-magit-revision-subject-keeps-log-marks ()
  "Keep the selected subject's marks on refresh and when returning to it."
  (emacsvox-magit-test--with-visit
    (let* ((magit-log-auto-show nil)
           (magit-revision-use-dedicated-buffers nil)
           (log (magit-log-setup-buffer '("HEAD") nil nil)))
      (switch-to-buffer log)
      (goto-char (point-min))
      (search-forward "First harvest")
      (overlay-put (make-overlay (- (point) 7) (point)) 'secret t)
      (backward-char)
      (emacsvox-test--command-output 'magit-show-commit)
      (set-buffer (window-buffer))
      (should (derived-mode-p 'magit-revision-mode))
      (cl-labels ((subject ()
                    (goto-char (point-min))
                    (emacsvox-test--command-output 'magit-jump-to-revision-message)))
        (emacsvox-test--check-live-only (subject) "harvest")
        (magit-refresh-buffer)
        (emacsvox-test--check-live-only (subject) "harvest")
        (switch-to-buffer log)
        (goto-char (point-min))
        (search-forward "Second harvest")
        (backward-char)
        (emacsvox-test--command-output 'magit-show-commit)
        (set-buffer (window-buffer))
        (should (string-search "Second harvest" (nth 2 (subject))))
        (emacsvox-test--command-output 'magit-go-backward)
        (emacsvox-test--check-live-only (subject) "harvest")))))

(ert-deftest emacsvox-magit-revision-visits-and-history-read-the-final-row-once ()
  "Identify a hash-only header and wait for history to restore point."
  (emacsvox-magit-test--with-visit
    (let* ((magit-log-auto-show nil)
           (magit-revision-use-dedicated-buffers nil)
           (log (magit-log-setup-buffer '("HEAD") nil nil))
           (submit-text (symbol-function 'emacsvox-aural-submit)))
      (cl-labels
          ((visit (command word)
             (let ((count 0))
               (cl-letf (((symbol-function 'emacsvox-aural-submit)
                          (lambda (&rest args)
                            (cl-incf count)
                            (apply submit-text args))))
                 (let ((out (emacsvox-test--command-output command)))
                   (set-buffer (window-buffer))
                   (should (derived-mode-p 'magit-revision-mode))
                   (should (string-search word (car out)))
                   (should (= count 1))
                   (should (= 1 (length (nth 1 out))))
                   out))))
           (open (word)
             (switch-to-buffer log)
             (goto-char (point-min))
             (search-forward word)
             (backward-char)
             (visit 'magit-show-commit word)))
        (open "First")
        (should-not (string-empty-p magit-buffer-revision-oid))
        (visit 'magit-jump-to-revision-message "First")
        (visit 'magit-jump-to-revision-headers "First")
        (visit 'magit-jump-to-revision-diff "Peach.txt")
        (open "Second")
        (let ((out (visit 'magit-go-backward "First")))
          (should (string-search "Peach.txt" (car out))))
        (visit 'magit-go-forward "Second")
        (goto-char (point-min))
        (search-forward "[back]")
        (backward-char)
        (visit 'push-button "First")
        (goto-char (point-min))
        (search-forward "[forward]")
        (backward-char)
        (visit 'push-button "Second")))))

(ert-deftest emacsvox-magit-transient-actions-report-the-selected-command ()
  "Opening a Log or Diff through its menu supplies the action's command name."
  (emacsvox-magit-test--with-visit
    (let ((transient-show-menu nil)
          (transient-history nil) (transient-save-history nil)
          (transient-values nil) (transient-history-file nil)
          (magit-log-auto-show nil))
      (pcase-dolist
          (`(,keys ,target ,mode ,label)
           '(("l l" magit-log-current magit-log-mode "Log view")
             ("l a" magit-log-all magit-log-mode "Log view")
             ("d u" magit-diff-unstaged magit-diff-mode "Diff view")
             ("d w" magit-diff-working-tree magit-diff-mode "Diff view")))
        (switch-to-buffer status)
        (delete-other-windows)
        (unwind-protect
            (let ((out (emacsvox-test--command-output
                        (lambda () (interactive) (execute-kbd-macro (kbd keys))))))
              (should (eq mode (buffer-local-value 'major-mode (window-buffer))))
              (should (string-search label (car out)))
              (should (string-search (format ":vcs-operation %s" target) (nth 2 out))))
          (when transient--prefix (transient-quit-all)))))))

(ert-deftest emacsvox-magit-anonymous-view-keeps-captured-values-private ()
  "A binding can open the log without supplying a command name."
  (emacsvox-magit-test--with-visit
    (let* ((private (propertize "Orchard" 'secret t))
           (magit-log-auto-show nil)
           (out (emacsvox-test--command-output
                 (lambda () (interactive)
                   (when (stringp private) (magit-log-current))))))
      (should (eq (buffer-local-value 'major-mode (window-buffer)) 'magit-log-mode))
      (should (string-search "Log view" (car out)))
      (should-not (string-search ":vcs-operation" (nth 2 out)))
      (should-not (string-search private (prin1-to-string out))))))

(ert-deftest emacsvox-magit-anonymous-commands-keep-git-results ()
  "Report foreground and background results without retaining a closure."
  (emacsvox-magit-test--with-repository
    (let ((name "foreground"))
      (should (zerop (funcall-interactively
                      (lambda () (interactive) (magit-run-git "branch" name))))))
    (let* ((name "background")
           (process (funcall-interactively
                     (lambda () (interactive) (magit-run-git-async "branch" name)))))
      (should (processp process))
      (should-not (process-get process 'emacsvox-magit-operation))
      (with-timeout (5 (ert-fail "Branch process did not finish"))
        (while (eq magit-this-process process) (emacsvox-magit-test--wait-for-output)))
      (should (zerop (process-exit-status process))))
    ;; The same branch cannot be created twice.
    (should-not (zerop (funcall-interactively
                        (lambda () (interactive) (magit-run-git "branch" "foreground")))))
    (should (equal (emacsvox-magit-test--git "branch" "--format=%(refname:short)")
                   "background\nforeground\nmain"))
    (should (equal (mapcar #'car (reverse emacsvox-magit-test--calls))
                   '("Started Magit command" "Completed Magit command"
                     "Started Magit command" "Completed Magit command"
                     "Started Magit command" "Failed Magit command")))
    (dolist (call emacsvox-magit-test--calls)
      (should-not (plist-member (plist-get (cdr call) :facts) :vcs-operation)))))

(ert-deftest emacsvox-magit-transient-help-keeps-command-descriptions ()
  "Menus and actions retain the help Magit supplies through Transient."
  (dolist (command '(magit-blame magit-blame-addition magit-blame-echo
                     magit-blame-quit magit-log-refresh magit-diff-refresh
                     magit-toggle-margin magit-jump-to-unstaged magit-blob-next))
    (ert-info ((symbol-name command))
      (let ((first-line (car (split-string (documentation command t) "\n"))))
        (should (string-match-p "[[:alpha:]]" first-line))
        (should-not (string-match-p "advice" first-line))))))

(ert-deftest emacsvox-magit-blame-menu-distinguishes-starting-from-choosing ()
  "Opening the menu is separate from starting Blame or its echo variant."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-transient)
  (emacsvox-magit-test--with-visit
    (find-file "sample.txt")
    (use-local-map (copy-keymap (current-local-map)))
    (keymap-local-set "<f8>" #'magit-blame)
    (let ((transient-show-menu t)
          (transient-history nil) (transient-save-history nil)
          (transient-values nil) (transient-history-file nil))
      (pcase-dolist (`(,key ,text ,read-only)
                     '(("b" "Blaming line additions" t)
                       ("m" "Entering Magit Blame" nil)))
        (unwind-protect
            (let ((menu (emacsvox-test--command-output
                         (lambda () (interactive) (execute-kbd-macro (kbd "<f8>"))))))
              (should transient--prefix)
              (should-not magit-blame-mode)
              (should (string-search "Show the commits" (car menu)))
              (should-not (string-search "Entering Magit Blame" (car menu)))
              (let ((out (emacsvox-test--command-output
                          (lambda () (interactive) (execute-kbd-macro (kbd key))))))
                (should magit-blame-mode)
                (should (eq buffer-read-only read-only))
                (should (string-search text (car out)))
                (should (= 1 (length (nth 1 out))))))
          (when transient--prefix (transient-quit-all))
          (when magit-blame-mode
            (with-timeout (5 (ert-fail "Blame did not finish"))
              (while (or (process-live-p magit-blame-process)
                         (not (magit-blame-chunk-at (point-min))))
                (emacsvox-magit-test--wait-for-output)))
            (magit-blame-quit)))))))

(ert-deftest emacsvox-magit-refresh-keeps-log-subject-on-the-same-commit ()
  "Moving the branch changes the decorations and the position of the subject."
  (emacsvox-magit-test--with-visit
    (let ((magit-log-auto-show nil))
      (switch-to-buffer (magit-log-setup-buffer '("HEAD") nil nil))
      (goto-char (point-min))
      (search-forward "Second harvest")
      (overlay-put (make-overlay (- (point) 7) (point)) 'secret t)
      (beginning-of-line)
      (emacsvox-magit-test--git "commit" "--allow-empty" "-qm" "Another harvest")
      (emacsvox-test--check-live-only (emacsvox-test--command-output 'magit-refresh) "harvest")
      (should (string-search "Second" (emacsvox-magit--line-content)))
      (should-not (buffer-modified-p))
      (emacsvox-test--check-live-only (emacsvox-test--command-output 'magit-refresh) "harvest")
      (goto-char (point-min))
      (search-forward "Another harvest")
      (should (string-search "Another harvest"
                             (nth 2 (emacsvox-test--command-output 'move-beginning-of-line)))))))

(ert-deftest emacsvox-magit-refresh-keeps-revision-diff-and-ref-marks ()
  "Refresh each view and read the same row again after Magit recreates it."
  (emacsvox-magit-test--with-visit
    (cl-labels ((check (word)
                  (goto-char (point-min))
                  (search-forward word)
                  (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)
                  (beginning-of-line)
                  (emacsvox-test--check-live-only
                   (emacsvox-test--command-output 'magit-refresh) word)
                  (should-not (buffer-modified-p))
                  (end-of-line)
                  (emacsvox-test--check-live-only
                   (emacsvox-test--command-output 'move-beginning-of-line) word)))
      (magit-show-commit "HEAD")
      (set-buffer (window-buffer))
      (should (derived-mode-p 'magit-revision-mode))
      (check "First")
      (check "Second")
      (switch-to-buffer status)
      (magit-diff-unstaged)
      (set-buffer (window-buffer))
      (should (derived-mode-p 'magit-diff-mode))
      (check "Pears")
      (emacsvox-magit-test--git "branch" "Grape")
      (switch-to-buffer (magit-refs-setup-buffer "HEAD" nil))
      (check "Grape"))))

(ert-deftest emacsvox-magit-refresh-keeps-concealed-and-muted-words-out-of-speech ()
  "Respect private, muted and concealed words sharing a single changed line."
  (emacsvox-magit-test--with-visit
    (magit-diff-unstaged)
    (set-buffer (window-buffer))
    (let ((voice-lock-mode t))
      (goto-char (point-min))
      (search-forward "Red")
      (with-silent-modifications
        (put-text-property (match-beginning 0) (point) 'personality 'inaudible)
        (search-forward "Pears")
        (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)
        (search-forward "harvest")
        (put-text-property (match-beginning 0) (point)
                           'emacsvox-aural--password-source 'concealed-text))
      (beginning-of-line)
      (dolist (command '(magit-refresh magit-refresh-all))
        (let ((out (emacsvox-test--command-output command)))
          (emacsvox-test--check-live-only out "Pears")
          (should-not (string-search "Red" (car out)))
          (should-not (string-search "harvest" (car out))))))))

(ert-deftest emacsvox-magit-real-staging-and-unstaging-identify-files ()
  (emacsvox-magit-test--with-repository
    (write-region "modified\n" nil "sample.txt" nil 'silent)
    (funcall-interactively #'magit-stage-files '("sample.txt"))
    (should (equal (emacsvox-magit-test--git "diff" "--cached" "--name-only")
                   "sample.txt"))
    (should (equal (mapcar #'car emacsvox-magit-test--calls) '("Staged sample.txt")))
    (should (equal (plist-get (plist-get (cdar emacsvox-magit-test--calls) :facts)
                              :events) '(entry-staged)))
    (setq emacsvox-magit-test--calls nil)
    (funcall-interactively #'magit-unstage-files '("sample.txt"))
    (should (string-empty-p (emacsvox-magit-test--git "diff" "--cached" "--name-only")))
    (should (equal (mapcar #'car emacsvox-magit-test--calls) '("Unstaged sample.txt")))
    (should (equal (plist-get (plist-get (cdar emacsvox-magit-test--calls) :facts)
                              :events) '(entry-unstaged)))))

(defun emacsvox-magit-test--check-staging-destination (command)
  "Run COMMAND and check that speech describes the refreshed destination once."
  (setq emacsvox-magit-test--calls nil)
  (let ((key (kbd (if (eq command 'magit-stage) "s" "u"))))
    (should (eq (key-binding key) command))
    (execute-kbd-macro key))
  (redisplay t)
  (should (= (length emacsvox-magit-test--calls) 1))
  (let* ((call (car emacsvox-magit-test--calls))
         (line (buffer-substring-no-properties
                (line-beginning-position) (line-end-position)))
         (facts (plist-get (cdr call) :facts)))
    (should-not (string-empty-p line))
    (should (string-prefix-p line (substring-no-properties (car call))))
    (should (eq (plist-get (cdr call) :occasion) 'navigation))
    (should (equal (plist-get facts :events) '(focus-entered)))
    (should (eq (plist-get facts :section-kind)
                (oref (magit-current-section) type)))
    (should-not (plist-get facts :states))))

(ert-deftest emacsvox-magit-status-refresh-keeps-the-mark-on-the-same-file-and-hunk ()
  (save-window-excursion
    (emacsvox-magit-test--with-repository
      (write-region "initial\n" nil "other.txt" nil 'silent)
      (emacsvox-magit-test--git "add" "other.txt")
      (emacsvox-magit-test--git "commit" "-qm" "Second file")
      (dolist (file '("sample.txt" "other.txt"))
        (write-region "Pears\n" nil file nil 'silent))
      (let ((magit-inhibit-refresh nil))
        (switch-to-buffer (magit-status-setup-buffer directory))
        (cl-labels
            ((file (name state)
               (let ((section (magit-get-section (list (cons 'file name) (list state) '(status)))))
                 (should section)
                 (magit-section-show section)
                 (goto-char (oref section start))))
             (review ()
               (emacsvox-aural--feedback-copy
                (emacsvox-aural-source-substring (pos-bol) (pos-eol)))))
          (file "sample.txt" 'unstaged)
          (save-excursion
            (search-forward "sample")
            (overlay-put (make-overlay (- (point) 6) (point)) 'secret t)
            (search-forward "+Pears")
            (overlay-put (make-overlay (- (point) 5) (point)) 'secret t))
          (dolist (step '((magit-refresh unstaged) (magit-stage staged) (magit-unstage unstaged)))
            (call-interactively (car step))
            (file "sample.txt" (cadr step))
            (should (string-search "sample.txt" (emacsvox-magit--line-content)))
            (should (string-search ".txt" (review)))
            (should-not (string-search "sample" (review)))
            (save-excursion
              (search-forward "+Pears")
              (should-not (string-search "Pears" (review)))
              (file "other.txt" 'unstaged)
              (search-forward "+Pears")
              (should (string-search "Pears" (review))))))))))

(ert-deftest emacsvox-magit-status-restores-a-lazily-drawn-untracked-file ()
  (save-window-excursion
    (emacsvox-magit-test--with-repository
      (write-region "new\n" nil "Pears.txt" nil 'silent)
      (emacsvox-magit-test--git "add" "Pears.txt")
      (let ((magit-inhibit-refresh nil))
        (switch-to-buffer (magit-status-setup-buffer directory))
        (goto-char (oref (magit-get-section '((file . "Pears.txt") (staged) (status))) start))
        (search-forward "Pears")
        (overlay-put (make-overlay (- (point) 5) (point)) 'secret t)
        (call-interactively 'magit-unstage)
        (magit-refresh)
        (let ((section (magit-get-section '((untracked) (status)))))
          (should (oref section hidden))
          (should-not (oref section children))
          (magit-section-show section))
        (goto-char (oref (magit-get-section '((file . "Pears.txt") (untracked) (status))) start))
        (let ((content (emacsvox-magit--line-content)))
          (should (string-search "Pears.txt" content))
          (should-not (string-search "Pears" (emacsvox-aural--feedback-copy content))))))))

(ert-deftest emacsvox-magit-real-staging-speaks-next-file-and-final-destination ()
  "Staging a middle file and removing the last file speak the refreshed point."
  (save-window-excursion
    (emacsvox-magit-test--with-repository
      (dolist (file '("01-first.txt" "02-middle.txt" "03-last.txt"))
        (write-region "new\n" nil file nil 'silent))
      (let ((magit-inhibit-refresh nil))
        (switch-to-buffer (magit-status-setup-buffer directory))
        (magit-section-show (magit-get-section '((untracked) (status))))
        (dolist (file '("02-middle.txt" "03-last.txt" "01-first.txt"))
          (let ((section (magit-get-section `((file . ,file) (untracked) (status)))))
            (should section)
            (goto-char (oref section start))
            (emacsvox-magit-test--check-staging-destination 'magit-stage)
            (should-not (magit-get-section `((file . ,file) (untracked) (status))))
            (should (member file (magit-staged-files)))))
        (should-not (magit-get-section '((untracked) (status))))))))

(ert-deftest emacsvox-magit-real-unstaging-speaks-refreshed-destination ()
  "Unstaging reads the reached section without labelling it as unstaged."
  (save-window-excursion
    (emacsvox-magit-test--with-repository
      (write-region "modified\n" nil "sample.txt" nil 'silent)
      (emacsvox-magit-test--git "add" "sample.txt")
      (let ((magit-inhibit-refresh nil))
        (switch-to-buffer (magit-status-setup-buffer directory))
        (let ((section (magit-get-section '((file . "sample.txt") (staged) (status)))))
          (should section)
          (goto-char (oref section start)))
        (emacsvox-magit-test--check-staging-destination 'magit-unstage)
        (should-not (magit-staged-files))
        (should (equal (magit-unstaged-files) '("sample.txt")))))))

(ert-deftest emacsvox-magit-real-hunk-staging-speaks-remaining-hunk ()
  "Hunk staging and unstaging speak the destination after a real refresh."
  (save-window-excursion
    (emacsvox-magit-test--with-repository
      (with-temp-file "sample.txt"
        (dotimes (i 30) (insert (format "line %d\n" i))))
      (emacsvox-magit-test--git "add" "sample.txt")
      (emacsvox-magit-test--git "commit" "-qm" "Two hunk fixture")
      (with-temp-file "sample.txt"
        (dotimes (i 30)
          (insert (if (memq i '(2 25)) (format "changed %d\n" i)
                    (format "line %d\n" i)))))
      (let ((magit-inhibit-refresh nil))
        (switch-to-buffer (magit-status-setup-buffer directory))
        (let ((file (magit-get-section '((file . "sample.txt") (unstaged) (status)))))
          (should file)
          (magit-section-show file)
          (should (= (length (oref file children)) 2))
          (goto-char (oref (car (oref file children)) start)))
        (emacsvox-magit-test--check-staging-destination 'magit-stage)
        (should (eq (oref (magit-current-section) type) 'hunk))
        (should (string-match-p "changed 2\n"
                                (emacsvox-magit-test--git "diff" "--cached")))
        (should-not (string-match-p "changed 25"
                                    (emacsvox-magit-test--git "diff" "--cached")))
        (should (string-match-p "changed 25"
                                (emacsvox-magit-test--git "diff")))
        (let ((file (magit-get-section '((file . "sample.txt") (staged) (status)))))
          (should file)
          (magit-section-show file)
          (goto-char (oref (car (oref file children)) start)))
        (emacsvox-magit-test--check-staging-destination 'magit-unstage)
        (should-not (magit-staged-files))
        (should (string-match-p "changed 2\n"
                                (emacsvox-magit-test--git "diff")))))))

(defun emacsvox-magit-test--staging-messages (failed)
  "Check the lock error for a FAILED command and return its outcome."
  (let ((texts (mapcar #'car emacsvox-magit-test--calls)))
    (when (and failed (display-graphic-p))
      (should (= 2 (length texts)))
      (should (string-prefix-p "Git error:" (nth 1 texts)))
      (should (string-search "index.lock" (nth 1 texts)))
      (setq texts (list (car texts))))
    texts))

(ert-deftest emacsvox-magit-real-staging-view-keeps-failure-and-no-change-feedback ()
  "Unsuccessful staging in a Magit view still reports the outcome explicitly."
  (dolist (failure '(nil t))
    (save-window-excursion
      (emacsvox-magit-test--with-repository
        (when failure
          (write-region "modified\n" nil "sample.txt" nil 'silent)
          (write-region "" nil ".git/index.lock" nil 'silent))
        (let ((magit-inhibit-refresh nil))
          (switch-to-buffer (magit-status-setup-buffer directory))
          (setq emacsvox-magit-test--calls nil)
          (if failure
              (let ((emacsvox-speak-messages t))
                (funcall-interactively #'magit-stage-modified))
            ;; A command that returns without invoking Git has no outcome
            ;; to treat as successful, even in a populated Magit view.
            (let ((ems--interactive-fn-name 'magit-stage))
              (emacsvox-magit--call-checked-operation
               #'ignore 'magit-stage nil)))
          (should (equal (emacsvox-magit-test--staging-messages failure)
                         (list (if failure "Failed to stage changes"
                                 "No changes staged"))))
          (should (eq (plist-get (cdar emacsvox-magit-test--calls) :occasion)
                      'state-change))
          (should-not (magit-staged-files)))))))

(ert-deftest emacsvox-magit-real-file-buffer-staging-keeps-confirmation ()
  "File commands retain outcome feedback when there is no Magit destination."
  (emacsvox-magit-test--with-repository
    (write-region "modified\n" nil "sample.txt" nil 'silent)
    (let ((buffer-file-name (expand-file-name "sample.txt")))
      (funcall-interactively #'magit-file-stage)
      (should (equal (mapcar #'car emacsvox-magit-test--calls)
                     (list (concat "Staged " buffer-file-name))))
      (setq emacsvox-magit-test--calls nil)
      (funcall-interactively #'magit-file-unstage)
      (should (equal (mapcar #'car emacsvox-magit-test--calls)
                     (list (concat "Unstaged " buffer-file-name)))))))

(ert-deftest emacsvox-magit-failed-staging-preserves-the-original-file-mark ()
  (save-window-excursion
    (emacsvox-magit-test--with-repository
      (write-region "modified\n" nil "sample.txt" nil 'silent)
      (write-region "" nil ".git/index.lock" nil 'silent)
      (let ((magit-inhibit-refresh nil))
        (switch-to-buffer (magit-status-setup-buffer directory))
        (goto-char (point-min))
        (search-forward "sample")
        (overlay-put (make-overlay (- (point) 6) (point)) 'secret t)
        (setq emacsvox-magit-test--calls nil)
        (call-interactively 'magit-stage)
        (should (string-empty-p (emacsvox-magit-test--git "diff" "--cached" "--name-only")))
        (let ((text (caar emacsvox-magit-test--calls)))
          (should (equal text "Failed to stage sample.txt"))
          (should-not (string-search "sample" (emacsvox-aural--feedback-copy text))))))))

(ert-deftest emacsvox-magit-real-stage-failure-never-emits-staged ()
  (emacsvox-magit-test--with-repository
    (write-region "modified\n" nil "sample.txt" nil 'silent)
    (write-region "" nil ".git/index.lock" nil 'silent)
    (let ((emacsvox-speak-messages t))
      (funcall-interactively #'magit-stage-modified))
    (should (string-empty-p (emacsvox-magit-test--git "diff" "--cached" "--name-only")))
    (should (equal (emacsvox-magit-test--staging-messages t) '("Failed to stage changes")))
    (let ((facts (plist-get (cdar emacsvox-magit-test--calls) :facts)))
      (should (equal (plist-get facts :events) '(operation-failed)))
      (should-not (plist-get facts :states)))))

(ert-deftest emacsvox-magit-real-stage-error-is-preserved ()
  (emacsvox-magit-test--with-repository
    (write-region "modified\n" nil "sample.txt" nil 'silent)
    (write-region "" nil ".git/index.lock" nil 'silent)
    (let ((magit-process-raise-error t))
      (should-error (funcall-interactively #'magit-stage-files '("sample.txt"))
                    :type 'magit-git-error))
    (should (equal (mapcar #'car emacsvox-magit-test--calls)
                   '("Failed to stage sample.txt")))))

(ert-deftest emacsvox-magit-nested-staging-has-one-owner ()
  (emacsvox-magit-test--with-repository
    (write-region "modified\n" nil "sample.txt" nil 'silent)
    (let ((ems--interactive-fn-name 'magit-stage))
      (emacsvox-magit--call-checked-operation
       (lambda () (funcall-interactively #'magit-stage-files '("sample.txt")))
       'magit-stage nil))
    (should (= (length emacsvox-magit-test--calls) 1))
    (should (equal (plist-get (plist-get (cdar emacsvox-magit-test--calls) :facts)
                              :events) '(entry-staged)))))

(ert-deftest emacsvox-magit-programmatic-staging-remains-silent ()
  (emacsvox-magit-test--with-repository
    (write-region "modified\n" nil "sample.txt" nil 'silent)
    (magit-stage-files '("sample.txt"))
    (should (equal (emacsvox-magit-test--git "diff" "--cached" "--name-only")
                   "sample.txt"))
    (should-not emacsvox-magit-test--calls)))

(ert-deftest emacsvox-magit-real-checkout-rename-and-stash-are-spoken ()
  (emacsvox-magit-test--with-repository
    (emacsvox-magit-test--git "branch" "topic")
    (funcall-interactively #'magit-branch-checkout "topic")
    (should (equal (emacsvox-magit-test--git "branch" "--show-current") "topic"))
    (should (equal (mapcar #'car (reverse emacsvox-magit-test--calls))
                   '("Started branch checkout" "Completed branch checkout")))
    (setq emacsvox-magit-test--calls nil)
    (funcall-interactively #'magit-branch-rename "topic" "renamed")
    (should (equal (emacsvox-magit-test--git "branch" "--show-current") "renamed"))
    (should (equal (mapcar #'car (reverse emacsvox-magit-test--calls))
                   '("Started branch rename" "Completed branch rename")))
    (setq emacsvox-magit-test--calls nil)
    (write-region "modified\n" nil "sample.txt" nil 'silent)
    (funcall-interactively #'magit-stash-both "Saved work")
    (should (string-match-p "Saved work" (emacsvox-magit-test--git "stash" "list")))
    (should (string-empty-p (emacsvox-magit-test--git "diff" "--name-only")))
    (should (equal (mapcar #'car (reverse emacsvox-magit-test--calls))
                   '("Started stash both" "Completed stash both")))))

(ert-deftest emacsvox-magit-checked-operation-retains-earlier-failures ()
  (let ((ems--interactive-fn-name 'magit-branch-rename)
        (emacsvox-magit-test--calls nil))
    (cl-letf (((symbol-function 'emacsvox-aural-submit) #'emacsvox-magit-test--capture))
      (should
       (eq 'original-result
           (emacsvox-magit--call-checked-operation
            (lambda (&rest _)
              (emacsvox--advice-magit-process-finish-around #'identity 1)
              (emacsvox--advice-magit-process-finish-around #'identity 0)
              'original-result)
            'magit-branch-rename '("old" "new")))))
    (should (equal (mapcar #'car (reverse emacsvox-magit-test--calls))
                   '("Started branch rename" "Failed branch rename")))))

(ert-deftest emacsvox-magit-real-remote-rename-remove-and-noop ()
  (emacsvox-magit-test--with-repository
    (emacsvox-magit-test--git "remote" "add" "origin" directory)
    (funcall-interactively #'magit-remote-rename "origin" "upstream")
    (should (equal (emacsvox-magit-test--git "remote") "upstream"))
    (should (equal (mapcar #'car (reverse emacsvox-magit-test--calls))
                   '("Started remote rename" "Completed remote rename")))
    (setq emacsvox-magit-test--calls nil)
    (funcall-interactively #'magit-remote-rename "upstream" "upstream")
    (should (equal (caar emacsvox-magit-test--calls) "No change for remote rename"))
    (should-not (plist-get (plist-get (cdar emacsvox-magit-test--calls) :facts) :events))
    (setq emacsvox-magit-test--calls nil)
    (funcall-interactively #'magit-remote-remove "upstream")
    (should (string-empty-p (emacsvox-magit-test--git "remote")))
    (should (equal (mapcar #'car (reverse emacsvox-magit-test--calls))
                   '("Started remote remove" "Completed remote remove")))))

(ert-deftest emacsvox-magit-unowned-process-retains-its-progress ()
  "A process without command feedback still reports its own start and finish."
  (skip-unless (display-graphic-p))
  (emacsvox-magit-test--with-repository
    (let ((emacsvox-speak-messages t)
          (emacsvox-last-message nil)
          (ems--interactive-fn-name nil))
      (let ((process (magit-run-git-async "status" "--short")))
        (with-timeout (5 (ert-fail "Status process did not finish"))
          (while (eq magit-this-process process) (emacsvox-magit-test--wait-for-output)))
        (let ((lines (delq nil (mapcar #'car (reverse emacsvox-magit-test--calls)))))
          (should (= 2 (length lines)))
          (should (string-suffix-p " status --short" (car lines)))
          (should (equal (cadr lines) (concat (capitalize (process-name process)) " finished"))))))))

(ert-deftest emacsvox-magit-new-branch-keeps-asynchronous-lifecycle ()
  (emacsvox-magit-test--with-repository
    (funcall-interactively #'magit-branch-checkout "created" "main")
    (let ((process magit-this-process))
      (should-not (process-get process 'emacsvox-magit-collected))
      (with-timeout (5 (ert-fail "Checkout process did not finish"))
        (while (eq magit-this-process process) (emacsvox-magit-test--wait-for-output)))
      (should (equal (emacsvox-magit-test--git "branch" "--show-current") "created"))
      (should (equal (mapcar #'car (reverse emacsvox-magit-test--calls))
                     '("Started branch checkout" "Completed branch checkout")))
      (should (eq (plist-get (cdar emacsvox-magit-test--calls) :lane) 'notification)))))

(ert-deftest emacsvox-magit-waited-process-has-one-command-result ()
  (emacsvox-magit-test--with-repository
    (let ((ems--interactive-fn-name 'magit-remote-remove)
          process)
      (emacsvox-magit--call-checked-operation
       (lambda ()
         ;; Exercise the start-and-wait lifecycle used by remote Git calls.
         (setq process (magit-start-process "git" nil "status" "--short"))
         (set-process-sentinel process #'ignore)
         (with-timeout (5 (ert-fail "Git process did not finish"))
           (while (process-live-p process) (accept-process-output process 0.05))))
       'magit-remote-remove nil)
      (should (equal (process-get process 'emacsvox-magit-collected) [1 nil]))
      ;; A delayed sentinel still updates Magit but produces no second result.
      (magit-process-sentinel process "finished\n"))
    (should (equal (mapcar #'car (reverse emacsvox-magit-test--calls))
                   '("Started remote remove" "Completed remote remove")))
    (should (eq (plist-get (cdar emacsvox-magit-test--calls) :lane) 'main))))

(ert-deftest emacsvox-magit-fetch-preserves-other-progress-messages ()
  "Handle only Magit's repeated fetch banners and preserve the original result."
  (let ((ems--interactive-fn-name 'magit-repolist-fetch)
        seen)
    (let ((emacsvox--message-presenter
           (lambda (_args result) (push result seen) t)))
      (cl-letf (((symbol-function 'emacsvox-magit--submit-text) #'ignore))
        (emacsvox--advice-magit-repolist-fetch-around
         (lambda (_repositories)
           (let* ((default-directory "/example/repo [a]/")
                  (banner (concat "(1/1) Fetching in " default-directory "...")))
             (dolist (text (list banner "Checking remote" (concat banner "done")
                                 "(1/1) Fetching in /other/...done"))
               (should (equal (emacsvox--message-around #'identity (list text)) text)))))
         'all)))
    (should (equal (nreverse seen) '("Checking remote" "(1/1) Fetching in /other/...done")))))

(defun emacsvox-magit-test--failed-fetch-messages ()
  "Return summary messages after checking the error in a real echo area."
  (let ((texts (mapcar #'car (reverse emacsvox-magit-test--calls))))
    (when (display-graphic-p)
      (should (= 3 (length texts)))
      (should (string-prefix-p "Git error:" (nth 1 texts)))
      (setq texts (list (car texts) (nth 2 texts))))
    texts))

(ert-deftest emacsvox-magit-real-fetch-reports-partial-failure ()
  (emacsvox-magit-test--with-repository
    (emacsvox-magit-test--git "remote" "add" "origin"
                             (expand-file-name "missing-remote.git"))
    (let ((other (expand-file-name "second/"))
          (emacsvox-speak-messages t))
      (make-directory other)
      (let ((default-directory other)) (emacsvox-magit-test--git "init" "-q"))
      (funcall-interactively #'magit-repolist-fetch (list directory other)))
    (should (equal (emacsvox-magit-test--failed-fetch-messages)
                   '("Fetching 2 repositories" "Fetched 1 of 2 repositories; 1 failed")))
    (should (equal (plist-get (plist-get (cdar emacsvox-magit-test--calls) :facts)
                              :events) '(operation-failed)))))

(ert-deftest emacsvox-magit-real-fetch-failure-is-never-success ()
  (emacsvox-magit-test--with-repository
    (emacsvox-magit-test--git "remote" "add" "origin"
                             (expand-file-name "missing-remote.git"))
    (let ((emacsvox-speak-messages t))
      (funcall-interactively #'magit-repolist-fetch (list directory)))
    (should (equal (emacsvox-magit-test--failed-fetch-messages)
                   '("Fetching 1 repository" "Failed to fetch 1 repository")))))

(ert-deftest emacsvox-magit-real-fetch-success-is-confirmed ()
  (emacsvox-magit-test--with-repository
    (funcall-interactively #'magit-repolist-fetch (list directory))
    (should (equal (mapcar #'car (reverse emacsvox-magit-test--calls))
                   '("Fetching 1 repository" "Fetched 1 repository")))))

(defmacro emacsvox-magit-test--with-sections (&rest body)
  "Run BODY in a displayed section tree with two commit rows."
  (declare (indent 0))
  `(save-window-excursion
     (with-temp-buffer
       (switch-to-buffer (current-buffer))
       (magit-section-mode)
       (emacsvox-magit-enable-aural-context)
       (let ((inhibit-read-only t))
         (magit-insert-section (root)
           (magit-insert-section (recent)
             (magit-insert-heading "Recent commits")
             (magit-insert-section (commit "123456789")
               (insert (propertize "123456789" 'font-lock-face 'magit-hash)
                       " First commit\n")
               (magit-insert-heading))
             (magit-insert-section (commit "abcdef123")
               (insert (propertize "abcdef123" 'font-lock-face 'magit-hash)
                       " Second commit\n")
               (magit-insert-heading))
             (insert "\n"))))
       (goto-char (point-min))
       ,@body)))

(ert-deftest emacsvox-magit-level-one-reports-actual-collapse ()
  (emacsvox-magit-test--with-sections
    (let (call)
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (lambda (text &rest args) (setq call (cons text args)))))
        (funcall-interactively #'magit-section-show-level-1))
      (should (oref (magit-current-section) hidden))
      (should (string-prefix-p "Collapsed." (car call)))
      (should (eq (plist-get (plist-get (cdr call) :facts) :visibility) 'folded))
      (should (eq (emacsvox-aural-compatibility-action-value
                   (car (plist-get (cdr call) :compatibility-actions))) 'close-object))
      (should-not (cadr (emacsvox-test--command-output 'magit-section-show-level-1)))
      (should-not (cadr (emacsvox-test--command-output 'magit-section-cycle-diffs))))))

(ert-deftest emacsvox-magit-show-children-distinguishes-hidden-bodies ()
  (with-temp-buffer
    (magit-section-mode)
    (let ((inhibit-read-only t) call)
      (magit-insert-section (root)
        (magit-insert-section (file "sample.txt")
          (magit-insert-heading "sample.txt")
          (magit-insert-section (body)
            (magit-insert-heading "Hunk")
            (insert "+content\n"))))
      (goto-char (point-min))
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (lambda (text &rest args) (setq call (cons text args)))))
        (funcall-interactively #'magit-section-show-children (magit-current-section) 0))
      (should (string-prefix-p "Headings shown." (car call)))
      (should (eq (plist-get (plist-get (cdr call) :facts) :visibility) 'expanded))
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (lambda (text &rest args) (setq call (cons text args)))))
        (funcall-interactively #'magit-section-show-headings (magit-current-section)))
      ;; Follow actual visibility even when Magit's implementation differs
      ;; from the show-headings command's advertised behavior.
      (should (string-prefix-p "Expanded." (car call))))))

(ert-deftest emacsvox-magit-copy-observes-only-accepted-content ()
  "Copy a section with clipboard sharing and a filter active."
  (dolist (case '(normal rejected transformed save-first))
    (ert-info ((symbol-name case))
      (save-window-excursion
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (magit-section-mode)
          (let ((inhibit-read-only t))
            (magit-insert-section (root)
              (magit-insert-section (file "Reed")
                (magit-insert-heading "Reed"))))
          (goto-char (point-min))
          (let* ((emacsvox-speak-messages t) (emacsvox-last-message nil)
                 (save-interprogram-paste-before-kill (eq case 'save-first))
                 (kill-ring (list "Older")) (kill-ring-yank-pointer kill-ring)
                 (kill-transform-function
                  (pcase case ('rejected #'ignore) ('transformed #'downcase)))
                 (reads 0) writes
                 (interprogram-paste-function
                  (lambda () (cl-incf reads) "Other clipboard"))
                 (interprogram-cut-function (lambda (value) (push value writes)))
                 (output (emacsvox-test--command-output 'magit-copy-section-value))
                 (wire (car output)) (plans (cadr output))
                 (rejected (eq case 'rejected))
                 (value (if (eq case 'transformed) "reed" "Reed")))
            (should (equal reads (if save-interprogram-paste-before-kill 1 0)))
            (should (equal writes (unless rejected (list value))))
            (should (equal (car kill-ring) (if rejected "Older" value)))
            (should (eq kill-ring-yank-pointer kill-ring))
            (should (= (length plans) 1))
            (let ((facts (emacsvox-aural-concrete-plan-facts (car plans))))
              (should (equal (plist-get facts :events)
                             (if rejected '(operation-failed) '(operation-completed))))
              (should (eq (plist-get facts :vcs-operation) 'magit-copy-section-value)))
            (dolist (s (cons wire (cddr output)))
              (should-not (string-search "Older" s))
              (should-not (string-search "Other clipboard" s)))
            (should (string-search (if rejected "Nothing to copy here" value) wire))
            (should (string-search (if rejected "warn-user" "mark-object") wire))))))))

(ert-deftest emacsvox-magit-copy-file-keeps-just-the-marked-part ()
  (with-temp-buffer
    (magit-section-mode)
    (let ((inhibit-read-only t) (kill-ring nil) (kill-ring-yank-pointer nil)
          (interprogram-cut-function nil) (interprogram-paste-function nil))
      (magit-insert-section (root)
        (magit-insert-section (file "Pears.txt")
          (magit-insert-heading "renamed    Pears.txt.old -> Pears.txt")))
      (goto-char (point-max))
      (search-backward "Pears")
      (overlay-put (make-overlay (point) (+ (point) 5)) 'secret t)
      (let ((out (emacsvox-test--command-output 'magit-copy-section-value)))
        (emacsvox-test--check-live-only out "Pears")
        (should (string-search ".txt" (nth 2 out)))
        (should (equal (car kill-ring) "Pears.txt"))
        (should-not (string-search "Pears" (emacsvox-aural--feedback-copy (car kill-ring))))))))

(ert-deftest emacsvox-magit-copy-revision-protects-the-stack-even-when-copy-fails ()
  (emacsvox-magit-test--with-repository
    (let* ((full (emacsvox-magit-test--git "rev-parse" "HEAD"))
           (short (emacsvox-magit-test--git "rev-parse" "--short" "HEAD"))
           (kill-ring nil) (kill-ring-yank-pointer nil)
           (interprogram-cut-function nil) (interprogram-paste-function nil)
           (magit-revision-stack nil) (magit-revision-history nil)
           (magit-pop-revision-stack-format '("%h " "%H" nil)))
      (magit-section-mode)
      (let ((inhibit-read-only t))
        (magit-insert-section (root)
          (magit-insert-section (commit short)
            (magit-insert-heading (concat short " Fixture")))))
      (goto-char (point-min))
      (overlay-put (make-overlay (point) (+ (point) (length short))) 'secret t)
      (dolist (magit-copy-revision-abbreviated '(nil t))
        (let ((kill-transform-function #'ignore))
          (call-interactively 'magit-copy-section-value))
        (should-not kill-ring)
        (should (equal (caar magit-revision-stack)
                       (if magit-copy-revision-abbreviated short full)))
        (with-temp-buffer
          (setq-local comment-start "#" git-commit-mode t)
          (insert full "\n\nSee ")
          (call-interactively 'magit-pop-revision-stack)
          (let ((review (emacsvox-aural--feedback-copy (buffer-string))))
            (should (string-prefix-p full review))
            (should-not (string-search short review (length full)))
            (should (string-search short (buffer-string) (length full)))
            (should (string-search full (buffer-string) (length full)))))))))

(ert-deftest emacsvox-magit-copy-region-counts-lines-once ()
  "A final newline ends the last selected line."
  (dolist (command '(magit-copy-section-value magit-copy-buffer-revision))
    (emacsvox-magit-test--with-sections
      (let* ((transient-mark-mode t) (select-active-regions nil)
             (interprogram-cut-function nil) (interprogram-paste-function nil)
             (kill-ring nil) (kill-ring-yank-pointer nil))
        (forward-line 1)
        (push-mark (save-excursion (forward-line 2) (point)) t t)
        (let ((output (emacsvox-test--command-output command)))
          (should (equal (car kill-ring) "123456789 First commit\nabcdef123 Second commit\n"))
          (should (string-search "Copied 2 lines" (car output)))
          (should (= 1 (length (cadr output)))))))))

(ert-deftest emacsvox-magit-copy-filtered-hunk-keeps-source-protection ()
  "Copy only the requested side of a hunk and review the actual entry."
  (dolist (case '(overlay text removed part stripped))
    (ert-info ((symbol-name case))
      (save-window-excursion
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (magit-section-mode)
          (let ((inhibit-read-only t))
            (magit-insert-section (root)
              (magit-insert-section (file "path")
                (magit-insert-heading "path")
                (magit-insert-section (hunk "@@ -1,2 +1,2 @@")
                  (magit-insert-heading "@@ -1,2 +1,2 @@")
                  (insert " context\n-Old line\n+New Reed line\n after\n")))))
          (goto-char (point-min))
          (search-forward "Reed")
          (if (eq case 'text)
              (with-silent-modifications (put-text-property (- (point) 4) (point) 'secret ?*))
            (overlay-put (make-overlay (- (point) 4) (point)) 'secret ?*))
          (let* ((transient-mark-mode t) (select-active-regions nil)
                 (interprogram-cut-function nil) (interprogram-paste-function nil)
                 (kill-transform-function (and (eq case 'stripped) #'substring-no-properties))
                 (kill-ring nil) (kill-ring-yank-pointer nil)
                 (end (line-end-position)) (removed (eq case 'removed)))
            (goto-char (if (eq case 'part) (- (point) 4) (line-beginning-position 0)))
            (push-mark end t t)
            (should (magit-section-internal-region-p))
            (dolist (command '(magit-copy-section-value emacsvox-speak-current-kill))
              (let ((out (emacsvox-test--command-output
                          command (and (eq command 'magit-copy-section-value)
                                       (if removed -1 1)))))
                (should (equal (car kill-ring)
                               (pcase case
                                 ('removed "Old line\n") ('part "Reed line")
                                 (_ "New Reed line"))))
                (should (string-search
                         (cond ((not removed) "Reed")
                               ((eq command 'magit-copy-section-value) "Copied 1 line")
                               (t "Old"))
                         (car out)))
                (should (string-search "line" (car out)))
                (if removed
                    (should-not (string-search "Reed" (prin1-to-string out)))
                  (emacsvox-test--check-live-only out "Reed"))))))))))

(ert-deftest emacsvox-magit-copy-empty-heading-does-not-claim-old-kill ()
  (emacsvox-magit-test--with-sections
    (let ((kill-ring '("unrelated old text"))
          (emacsvox-magit-test--calls nil))
      (cl-letf (((symbol-function 'emacsvox-aural-submit) #'emacsvox-magit-test--capture))
        (funcall-interactively #'magit-copy-section-value nil))
      (should (equal kill-ring '("unrelated old text")))
      (should (equal (mapcar #'car emacsvox-magit-test--calls) '("Nothing to copy here"))))))

(ert-deftest emacsvox-magit-recopying-identical-content-is-acknowledged ()
  (let ((kill-ring '("same"))
        (kill-do-not-save-duplicates t)
        (ems--interactive-fn-name 'magit-copy-section-value)
        (emacsvox-magit-test--calls nil))
    (cl-letf (((symbol-function 'emacsvox-aural-submit) #'emacsvox-magit-test--capture))
      (emacsvox-magit--call-copy-command
       (lambda () (kill-new "same")) 'magit-copy-section-value nil))
    (should (equal (mapcar #'car emacsvox-magit-test--calls) '("Copied. same")))))

(ert-deftest emacsvox-magit-blank-navigation-uses-core-tone-without-icon ()
  (dolist (case '(("" empty line-empty) ("  " whitespace-only line-whitespace)))
    (emacsvox-magit-test--with-sections
      (goto-char (point-max))
      (forward-line -1)
      (let ((inhibit-read-only t)) (insert (car case)))
      (forward-line -1)
      (let ((emacsvox-use-icons t)
            submission)
        (cl-letf (((symbol-function 'tts-stop) #'ignore)
                  ((symbol-function 'emacsvox-queue-resource) #'ignore)
                  ((symbol-function 'tts-tone) #'ignore))
          (let ((submit (symbol-function 'emacsvox-aural-submit-actions)))
            (cl-letf (((symbol-function 'emacsvox-aural-submit-actions)
                       (lambda (&rest args)
                         (setq submission (apply submit args)))))
              (funcall-interactively #'magit-next-line 1 nil))))
        (let* ((plan (car (emacsvox-aural-submission-plans submission)))
               (actions (emacsvox-aural-concrete-plan-before plan)))
          (should (eq (emacsvox-aural-submission-lane submission) 'main))
          (should (eq (emacsvox-aural-submission-interruption-policy submission) 'lane))
          (should (= (length actions) 1))
          (should (eq (emacsvox-aural-concrete-action-tone (car actions)) (nth 2 case))))))))

(ert-deftest emacsvox-magit-hash-voice-survives-forward-and-backward-highlighting ()
  (dolist (voice '(inaudible voice-lighten))
    (emacsvox-magit-test--with-sections
      (setq-local voice-setup-local-map (make-hash-table :test #'eq))
      (puthash 'magit-hash voice voice-setup-local-map)
      (forward-line 1)
      (magit-section-update-highlight t)
      (let (styles)
        (cl-letf (((symbol-function 'tts-stop) #'ignore)
                  ((symbol-function 'emacsvox-aural-submit)
                   (lambda (text &rest _)
                     (push (emacsvox-aural--string-style text 0) styles))))
          (dolist (command '(magit-next-line magit-previous-line))
            (magit-section-pre-command-hook)
            (funcall-interactively command 1 nil)
            (magit-section-post-command-hook)))
        (should (equal styles (list voice voice))))
      (should-not (get-text-property (point) 'personality))
      ;; Explicit line/region reading uses captured overlay faces as well.
      (let* ((text (emacsvox-aural-source-substring
                    (line-beginning-position) (line-end-position)))
             (snapshot (emacsvox-aural--string-face-snapshot text 0)))
        (should (eq (emacsvox-aural--string-style text 0 snapshot) voice))))))

(ert-deftest emacsvox-magit-untracked-file-voices-survive-navigation ()
  "File voices agree before and after Magit's post-command highlighting."
  (save-window-excursion
    (emacsvox-magit-test--with-repository
      (write-region "first\n" nil "01-first.txt" nil 'silent)
      (write-region "second\n" nil "02-second.txt" nil 'silent)
      (switch-to-buffer (magit-status-setup-buffer directory))
      (goto-char (point-min))
      (search-forward "Untracked files")
      (beginning-of-line)
      (magit-section-show (magit-current-section))
      (magit-section-update-highlight t)
      (font-lock-ensure)
      (redisplay t)
      (let (spoken read-back)
        (cl-letf (((symbol-function 'tts-stop) #'ignore)
                  ((symbol-function 'emacsvox-aural-submit)
                   (lambda (text &rest _)
                     (push (list (substring-no-properties text)
                                 (emacsvox-aural--string-style text 0))
                           spoken))))
          (dolist (command '(magit-next-line magit-next-line magit-previous-line))
            (magit-section-pre-command-hook)
            (funcall-interactively command 1 nil)
            (magit-section-post-command-hook)
            (font-lock-ensure)
            (redisplay t)
            ;; Explicit reading also captures the current highlight overlay.
            (let* ((text (emacsvox-aural-source-substring
                          (line-beginning-position) (line-end-position)))
                   (snapshot (emacsvox-aural--string-face-snapshot text 0)))
              (push (emacsvox-aural--string-style text 0 snapshot) read-back))))
        (should (equal (nreverse spoken)
                       '(("01-first.txt" voice-bolden)
                         ("02-second.txt" voice-bolden)
                         ("01-first.txt" voice-bolden))))
        (should (equal read-back '(voice-bolden voice-bolden voice-bolden)))))))

(ert-deftest emacsvox-magit-other-highlights-keep-the-source-voice ()
  "Loading Magit must leave highlights in an ordinary buffer alone."
  (with-temp-buffer
    (insert (propertize "Red" 'personality 'voice-animate) " Pear")
    (let ((overlay (make-overlay (point-min) (point-max))))
      (overlay-put overlay 'emacsvox--fallback-voice 'voice-bolden)
      (overlay-put overlay 'face 'highlight)
      (should (eq (get-text-property 1 'personality) 'voice-animate))
      (should (eq (get-text-property 5 'personality) 'voice-bolden))
      (delete-overlay overlay)
      (should (eq (get-text-property 1 'personality) 'voice-animate))
      (should-not (get-text-property 5 'personality)))))

(ert-deftest emacsvox-magit-highlighting-preserves-deliberate-personalities ()
  (dolist (face '(magit-section-highlight
                  magit-diff-file-heading-highlight
                  magit-diff-file-heading-selection))
    (emacsvox-magit-test--with-sections
      (forward-line 1)
      (let ((inhibit-read-only t))
        (put-text-property (point) (+ 2 (point)) 'personality 'voice-animate))
      (magit-section-update-highlight t)
      (let ((overlay (car magit-section-highlight-overlays)))
        (overlay-put overlay 'font-lock-face face)
        ;; Font Lock can later copy font-lock-face into face outside Magit.
        (overlay-put overlay 'face face)
        (move-overlay overlay (1+ (point)) (line-end-position))
        (should (eq (get-text-property (1+ (point)) 'personality) 'voice-animate))
        (delete-overlay overlay))
      (should (eq (get-text-property (point) 'personality) 'voice-animate))
      (should (eq (get-text-property (1+ (point)) 'personality) 'voice-animate)))))

(ert-deftest emacsvox-magit-completion-and-entry-have-independent-lanes ()
  (let ((process (make-process :name "emacsvox-magit-test" :command '("true")
                               :sentinel #'ignore :noquery t))
        (emacsvox-use-icons t))
    (unwind-protect
        (progn
          (while (process-live-p process) (accept-process-output process 0.05))
          (process-put process 'emacsvox-magit-operation 'magit-fetch)
          (process-put process 'emacsvox-magit-operation-label "fetch")
          (cl-letf (((symbol-function 'tts-speak) #'ignore)
                    ((symbol-function 'tts-stop) #'ignore)
                    ((symbol-function 'emacsvox-queue-resource) #'ignore))
            (let ((submission (emacsvox--advice-magit-process-finish-after process)))
              (should (eq (emacsvox-aural-submission-lane submission) 'notification))
              (should (eq (emacsvox-aural-submission-interruption-policy submission) 'none))
              (should (eq (emacsvox-aural-concrete-action-cue
                           (car (emacsvox-aural-concrete-plan-before
                                 (car (emacsvox-aural-submission-plans submission)))))
                          'task-done)))
            (with-temp-buffer
              (insert "Head: main")
              (let* ((ems--interactive-fn-name 'magit-status)
                     (submission (emacsvox--advice-magit-status-after)))
                (should (eq (emacsvox-aural-submission-lane submission) 'main))
                (should (eq (emacsvox-aural-submission-interruption-policy submission) 'lane))))))
      (when (process-live-p process) (delete-process process)))))

(ert-deftest emacsvox-magit-observer-ignores-unrelated-process-completion ()
  (let* ((process (make-pipe-process :name "emacsvox-magit-unrelated"
                                    :sentinel #'ignore :noquery t))
         (emacsvox-magit--git-results (vector 0 nil)))
    (unwind-protect
        (progn
          (emacsvox--advice-magit-process-finish-around #'identity process)
          (should (equal emacsvox-magit--git-results [0 nil]))
          (process-put process 'emacsvox-magit-collected emacsvox-magit--git-results)
          (dotimes (_ 2)
            (emacsvox--advice-magit-process-finish-around #'identity process))
          (should (equal emacsvox-magit--git-results [1 nil])))
      (delete-process process))))

(ert-deftest emacsvox-magit-transient-by-movement-navigation ()
  "A real Magit menu uses section-only and item-only speech in all styles."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-transient)
  (let ((directory (make-temp-file "emacsvox-magit-menu-" t)))
    (unwind-protect
        (save-window-excursion
          (should (zerop (call-process "git" nil nil nil "-C" directory "init" "-q")))
          (let ((default-directory (file-name-as-directory directory))
                (emacsvox-speak-messages nil)
                (emacsvox-transient-section-announcement-order 'by-movement)
                (emacsvox-transient-verbose-descriptions nil)
                (transient-show-menu 0) speech cues)
            (cl-letf (((symbol-function 'tts-speak) #'ignore)
                      ((symbol-function 'tts-stop) #'ignore)
                      ((symbol-function 'tts-letter) (lambda (text) (push text speech)))
                      ((symbol-function 'emacsvox-icon) #'ignore)
                      ((symbol-function 'emacsvox-aural-submit-actions) #'ignore)
                      ((symbol-function 'emacsvox-aural-submit)
                       (lambda (text &rest args)
                         (push text speech)
                         (push (mapcar #'emacsvox-aural-compatibility-action-value
                                       (plist-get args :compatibility-actions)) cues))))
              (magit-status-setup-buffer directory)
              (local-set-key (kbd "<f8>") #'magit-dispatch)
              (dolist (style '(continuous section-wrap section-stop))
                (let ((emacsvox-transient-navigation-style style))
                  (unwind-protect
                      (progn
                        (execute-kbd-macro (kbd "<f8>"))
                        (transient--show)
                        (let ((bindings (mapcar #'key-binding
                                                (mapcar #'kbd '("RET" "<return>" "C-j" "M-RET")))))
                          (execute-kbd-macro (kbd "<down> <right>"))
                          (should (equal bindings (mapcar #'key-binding
                                                        (mapcar #'kbd '("RET" "<return>" "C-j" "M-RET"))))))
                        (let ((position (window-point transient--window)) heading choice command)
                          (with-selected-window transient--window
                            (let* ((sections (emacsvox-transient--sections))
                                   (section (emacsvox-transient--section-at (point) sections))
                                   (button (button-at (point)))
                                   (object (button-get button 'button-data)))
                              (setq heading (emacsvox-transient--section-text section sections)
                                    choice (emacsvox-transient--choice-text object)
                                    command (oref object command))))
                          (should (equal (car speech) heading))
                          (should (equal (car cues) '(section)))
                          (should (commandp command))
                          (execute-kbd-macro (kbd "C-u 0 <down>"))
                          (should (= position (window-point transient--window)))
                          (should (equal (car speech) choice))
                          (execute-kbd-macro (kbd "C-c l"))
                          (should (equal (car speech) choice))
                          (setq speech nil)
                          (execute-kbd-macro (kbd "M-f M-f C-c w M-b"))
                          (let ((words (split-string choice "[[:space:]]+" t)))
                            (should (equal (reverse speech)
                                           (list (nth 0 words) (nth 1 words)
                                                 (nth 1 words) (nth 0 words)))))
                          (setq speech nil)
                          (execute-kbd-macro (kbd "C-c c C-f C-b C-c c"))
                          (let ((first (char-to-string (aref choice 0)))
                                (second (char-to-string (aref choice 1))))
                            (should (equal (reverse speech) (list first second first first))))
                          (should (= position (window-point transient--window)))
                          (with-selected-window transient--window
                            (should (eq command (oref (button-get (button-at (point)) 'button-data) command)))))
                        (execute-kbd-macro (kbd "<left>"))
                        (should (string-match-p "1 of [0-9]+ sections" (car speech))))
                    (when transient--prefix (execute-kbd-macro (kbd "C-g")))))))))
      (dolist (buffer (buffer-list))
        (when (and (buffer-live-p buffer)
                   (string-prefix-p (file-name-as-directory directory)
                                    (buffer-local-value 'default-directory buffer)))
          (kill-buffer buffer)))
      (delete-directory directory t))))

(ert-deftest emacsvox-magit-brief-description-keeps-the-prefix-and-heading-marks ()
  "Speak one description, including a marked parent only for identity."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (magit-section-mode)
      (let ((inhibit-read-only t) (emacsvox-speak-messages t)
            (inhibit-message nil) (emacsvox-last-message nil))
        (magit-insert-section (root)
          (magit-insert-section (file "Pears.txt")
            (magit-insert-heading "modified   Pears.txt")
            (magit-insert-section (body)
              (magit-insert-heading "Lines"))))
        (goto-char (point-min))
        (search-forward "Pears")
        (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)
        (dolist (prefix '(nil (4)))
          (let ((out (emacsvox-test--command-output 'magit-describe-section-briefly prefix)))
            (emacsvox-test--check-live-only out "Pears")
            (should (= 1 (length (cadr out))))
            (should (string-search ".txt" (nth 2 out)))
            (if prefix (should (string-search "(file ." (car out)))
              (should-not (string-search "(file ." (car out))))))
        (let ((voice-lock-mode t))
          (save-excursion
            (search-forward ".")
            (put-text-property (point) (+ (point) 3) 'personality 'inaudible))
          (let ((wire (car (emacsvox-test--command-output 'magit-describe-section-briefly))))
            (should (string-search "Pears." wire))
            (should-not (string-search "txt" wire))))
        (forward-line)
        (let ((out (emacsvox-test--command-output 'magit-describe-section-briefly '(4))))
          (emacsvox-test--check-live-only out "Pears")
          (should (= 1 (length (cadr out)))))
        (should-not (string-search "Pears" (magit-describe-section-briefly)))
        (let ((out (emacsvox-test--command-output 'magit-describe-section)))
          (should (= 1 (length (cadr out))))
          (should (string-search "body" (car out))))))))

(ert-deftest emacsvox-magit-help-describes-the-section-that-inserted-the-row ()
  "Help, speech and recorded feedback follow Magit's choice of parent."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (magit-section-mode)
      (let ((inhibit-read-only t) (emacsvox-speak-messages t))
        (magit-insert-section (root)
          (magit-insert-section (file "Pears.txt")
            (magit-insert-heading "modified   Pears.txt")
            (magit-insert-section (body)
              (magit-insert-heading "Lines"))))
        (goto-char (point-min))
        (search-forward "Pears")
        (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)
        (oset (magit-current-section) inserter
              '((magit-status-sections-hook magit-insert-unstaged-changes)))
        (forward-line)
        (let ((out (emacsvox-test--command-output 'magit-describe-section)))
          (emacsvox-test--check-live-only out "Pears")
          (should (= 1 (length (cadr out))))
          (should (string-search ".txt" (nth 2 out))))
        (with-current-buffer (help-buffer)
          (goto-char (point-min))
          (should (search-forward "Pears.txt" (pos-eol) t))
          (should-not (string-search "Pears" (emacsvox-aural--feedback-copy
                                             (emacsvox-aural-source-substring
                                              (pos-bol) (pos-eol))))))))))

(ert-deftest emacsvox-magit-section-cycle-delegates-control-tab ()
  "Let the tab bar report a delegated switch and leave the section alone."
  (emacsvox-magit-test--with-sections
    (let ((section (magit-current-section)) called)
      (cl-letf (((symbol-function 'this-command-keys) (lambda () [C-tab]))
                ((symbol-function 'global-key-binding) (lambda (&rest _) 'tab-next))
                ((symbol-function 'tab-bar-switch-to-next-tab)
                 (lambda (&optional _)
                   (setq called (ems-interactive-p 'tab-bar-switch-to-next-tab))))
                ((symbol-function 'emacsvox-aural-submit)
                 (lambda (&rest _) (ert-fail "Reported a visibility change"))))
        (funcall-interactively #'magit-section-cycle section)
        (should called)
        (should-not (oref section hidden))))))

(ert-deftest emacsvox-magit-empty-fetch-has-no-start ()
  "An empty list has one result and no progress cue."
  (emacsvox-magit-test--repolist
   (lambda ()
     (let ((magit-no-confirm t) (magit-credential-hook nil))
       (narrow-to-region (point-min) (point-min))
       (let ((out (emacsvox-test--command-output 'magit-repolist-fetch)))
         (should (= 1 (length (cadr out))))
         (should (string-search "No repositories fetched" (car out)))
         (should-not (string-search "progress" (car out))))))))

(ert-deftest emacsvox-magit-fetch-keeps-marked-paths-through-progress-and-refresh ()
  "Report one aggregate operation while preserving marks on both banners."
  (emacsvox-magit-test--repolist
   (lambda ()
     (search-forward "Pears")
     (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)
     (magit-repolist-mark)
     (let ((emacsvox-speak-messages t) (magit-credential-hook nil)
           (message-log-max 1000) (inhibit-message nil))
       (cl-letf (((symbol-function 'magit-run-git)
                  (lambda (&rest _)
                    (should (equal default-directory "/src/Pears/"))
                    (emacsvox--advice-magit-process-finish-around #'identity 0)
                    (magit-repolist-refresh))))
         (let ((out (emacsvox-test--command-output 'magit-repolist-fetch)))
           (should (= 2 (length (cadr out))))
           (should (string-search "Fetching 1 repository" (car out)))
           (should (string-search "Fetched 1 repository" (car out)))
           (when (display-graphic-p)
             (with-current-buffer (messages-buffer)
               (save-excursion
                 (goto-char (point-max))
                 (dotimes (_ 2)
                   (should (search-backward "Fetching in /src/Pears/" nil t))
                   (let ((line (emacsvox-aural-source-substring (pos-bol) (pos-eol))))
                     (should-not (string-search "Pears" (emacsvox-aural--feedback-copy line))))))))))))))

(ert-deftest emacsvox-magit-empty-repository-list-opens-no-file ()
  "Do not report a visit when the repository loop did no work."
  (emacsvox-magit-test--repolist
   (lambda ()
     (narrow-to-region (point-min) (point-min))
     (cl-letf (((symbol-function 'emacsvox-magit--submit-text)
                (lambda (&rest _) (ert-fail "Reported an empty visit"))))
       (funcall-interactively #'magit-repolist-find-file-other-frame 'all "sample.txt")))))

(ert-deftest emacsvox-magit-repository-visit-keeps-file-and-directory-marks ()
  "Carry prompt and row marks to the opened file and its qualified title."
  (skip-unless (display-graphic-p))
  (with-temp-buffer
    (let ((visited (current-buffer)) (minibuffer-history nil)
          (kill-ring nil) (kill-ring-yank-pointer nil)
          (interprogram-paste-function nil) (interprogram-cut-function nil))
      (emacsvox-magit-test--repolist
       (lambda ()
         (search-forward "Pears")
         (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)
         (magit-repolist-mark)
         (cl-letf (((symbol-function 'find-file-other-frame)
                    (lambda (file)
                      (should (equal-including-properties file "Peach.txt"))
                      (should (equal default-directory "/src/Pears/"))
                      (let ((path (expand-file-name file)))
                        (with-current-buffer visited (setq-local buffer-file-name path)))
                      visited)))
           (minibuffer-with-setup-hook
               (lambda ()
                 (insert "Peach.txt")
                 (overlay-put (make-overlay (- (point) 9) (- (point) 4)) 'secret t)
                 (setq unread-command-events (list 13)))
             (let ((out (emacsvox-test--command-output 'magit-repolist-find-file-other-frame)))
               (should (string-search "Opened Peach.txt in 1 repository" (car out)))
               (emacsvox-test--check-live-only out "Peach"))))))
      (rename-buffer "Peach.txt<Pears>" t)
      (let ((out (emacsvox-test--command-output 'emacsvox-speak-buffer-filename)))
        (dolist (word '("Peach" "Pears"))
          (emacsvox-test--check-live-only out word)
          (should-not (string-search word (emacsvox-aural--feedback-buffer-name)))
          (should-not (string-search word (emacsvox-aural--feedback-copy (car kill-ring))))))
      (should (equal (car kill-ring) buffer-file-name))
      (should (equal-including-properties buffer-file-name "/src/Pears/Peach.txt")))))

(ert-deftest emacsvox-magit-child-folds-follow-the-visible-bodies ()
  "Only newly exposed and concealed bodies get a cue, even under a folded parent."
  (with-temp-buffer
    (magit-section-mode)
    (let ((inhibit-read-only t))
      (magit-insert-section (root)
        (magit-insert-section (file "Pears")
          (magit-insert-heading "Pears")
          (magit-insert-section (body 1)
            (magit-insert-heading "Apple")
            (insert "+One\n"))
          (magit-insert-section (body 2)
            (magit-insert-heading "Berry")
            (insert "+Two\n"))))
      (goto-char (point-min))
      (overlay-put (make-overlay 1 6) 'secret t)
      (cl-labels ((hidden (line) (invisible-p (line-beginning-position line)))
                  (check (cmd icon label)
                    (let ((out (emacsvox-test--command-output cmd)))
                      (should (= 1 (length (cadr out))))
                      (should (string-search icon (car out)))
                      (should (string-search label (car out)))
                      (emacsvox-test--check-live-only out "Pears")
                      (should-not (string-match-p "One\\|Two" (car out))))))
        (magit-section-hide (magit-current-section))
        (should-not (cadr (emacsvox-test--command-output 'magit-section-hide-children)))
        (check 'magit-section-show "/open-object." "Headings shown")
        (should-not (hidden 2))
        (should (hidden 3))
        (should-not (cadr (emacsvox-test--command-output 'magit-section-show)))
        (magit-section-show-children (magit-current-section))
        (should-not (hidden 3))
        (check 'magit-section-hide-children "/close-object." "Headings shown")
        (should (hidden 3))
        (should-not (cadr (emacsvox-test--command-output 'magit-section-hide-children)))
        (magit-section-show (car (oref (magit-current-section) children)))
        (should-not (hidden 3))
        (should (hidden 5))
        (let ((out (emacsvox-test--command-output 'magit-section-toggle-children)))
          (should (eq (hidden 3) (hidden 5)))
          (should (= 1 (length (cadr out))))
          (should (string-search (if (hidden 3) "/close-object." "/open-object.") (car out)))
          (emacsvox-test--check-live-only out "Pears"))))))

(provide 'emacsvox-magit-tests)
;;; emacsvox-magit-tests.el ends here

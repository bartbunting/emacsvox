;;; emacsvox-rg-tests.el --- rg advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'package)
(package-initialize)
(require 'rg)
(require 'emacsvox-test-speech)
(require 'emacsvox-compile)
(load (expand-file-name "../lisp/integrations/emacsvox-rg.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-rg-advice-is-current-and-direct ()
  "Current rg targets use native advice directly."
  (dolist (entry emacsvox-rg--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp target))
      (should (advice-member-p function target)))))

(defun emacsvox-test--rg-search (word action &optional grouped json flags quiet)
  "Search two files for WORD and call ACTION with the output in the results.
Use GROUPED filenames, JSON output and extra FLAGS.  Mute messages if QUIET."
  (unless (executable-find "rg") (ert-skip "Requires ripgrep"))
  (let* ((directory (file-name-as-directory (make-temp-file "rg-test-" t)))
         (rg-buffer-name (file-name-nondirectory (directory-file-name directory)))
         (rg-history nil) (rg-show-header nil)
         (rg-use-json-output json) (rg-group-result grouped)
         (rg-command-line-flags flags)
         (compilation-ask-about-save nil)
         (compilation-finish-functions nil)
         (old-directory (default-value 'compilation-directory))
         (next-error-last-buffer nil)
         process result
         (compilation-start-hook
          (list (lambda (proc)
                  (setq process proc result (process-buffer proc))
                  (with-current-buffer result
                    (setq-local emacsvox-speak-messages (not quiet)))))))
    (unwind-protect
        (save-window-excursion
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (setq default-directory directory
                  buffer-file-name (expand-file-name "first.txt" directory))
            (with-temp-file buffer-file-name (insert "Red Pears\nGold Pears\n"))
            (with-temp-file (expand-file-name "second.txt" directory)
              (insert "Yellow Pears\n"))
            (insert word)
            (set-buffer-modified-p nil)
            (goto-char (point-min))
            (let ((output
                   (emacsvox-test--command-output
                    (lambda ()
                      (interactive)
                      (call-interactively #'rg-dwim)
                      (should (processp process))
                      (with-timeout (8 (ert-fail "rg did not finish"))
                        (while (memq process compilation-in-progress)
                          (accept-process-output nil 0.05))))
                    '(4))))
              (pop-to-buffer result)
              (font-lock-ensure)
              (funcall action output))))
      (when (and process (process-live-p process)) (delete-process process))
      (when (buffer-live-p result) (kill-buffer result))
      (setq-default compilation-directory old-directory)
      (delete-directory directory t))))

(ert-deftest emacsvox-rg-reports-the-search-only-on-exit ()
  "One search has one result, even for empty JSON or a failed command."
  (dolist (case '(("Pears" t nil 3 "3 matches found" operation-completed)
                  ("Zucchini" t nil 0 "no matches found" operation-completed)
                  ("Zucchini" nil nil 0 "no matches found" operation-completed)
                  ("Pears" t ("--no-such-test-flag") 0 "code 2" operation-failed)
                  ("Pears" t nil 3 nil operation-completed)))
    (pcase-let ((`(,word ,json ,flags ,count ,text ,event) case))
      (ert-info ((format "rg case %S" case))
        (emacsvox-test--rg-search
         word
         (lambda (out)
           (should (= rg-hit-count count))
           (should (length= (cadr out) 1))
           (let* ((plan (caadr out))
                  (facts (emacsvox-aural-concrete-plan-facts plan))
                  (context (emacsvox-aural-concrete-plan-context plan)))
             (should (eq (plist-get context :module) 'rg))
             (should-not (plist-get facts :code-operation-kind))
             (should (equal (plist-get facts :events) (list event))))
           (should (string-search (if flags "/warn-user." "/task-done.") (car out)))
           (if text
               (should (string-search text (car out)))
             (should-not (string-match-p "^q " (car out)))))
         t json flags (not text))))))

(ert-deftest emacsvox-rg-respects-custom-search-commands ()
  "Exit code one need not mean no matches after editing the command."
  (with-temp-buffer
    (rg-mode)
    (rg-process-setup)
    (setq-local rg-cur-search (rg-search-create :full-command "exit 1")
                compilation--start-time (float-time)
                emacsvox-speak-messages t)
    (let ((inhibit-read-only t)) (insert "Command failed\n"))
    (let* ((compilation-finish-functions nil)
           (out (emacsvox-test--command-output
                 (lambda () (interactive)
                   (compilation-handle-exit 'exit 1 "exited with code 1\n")))))
      (should (string-search "code 1" (car out)))
      (should (string-search "/warn-user." (car out))))))

(ert-deftest emacsvox-rg-save-speaks-only-the-renamed-result ()
  "Save the last result from an unrelated buffer without changing focus."
  (let* ((rg-buffer-name (make-temp-name "FruitSearch"))
         (name (rg-buffer-name))
         result)
    (unwind-protect
        (save-window-excursion
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (setq-local header-line-format "Other task")
            (should-not (cadr (emacsvox-test--command-output #'rg-save-search)))
            (setq result (generate-new-buffer name))
            (with-current-buffer result (rg-mode))
            (let* ((out (emacsvox-test--command-output #'rg-save-search))
                   (context (emacsvox-aural-concrete-plan-context (caadr out))))
              (should-not (equal name (buffer-name result)))
              (should (string-search rg-buffer-name (car out)))
              (should-not (string-search "Other task" (car out)))
              (should (string-search "/select-object." (car out)))
              (should (eq (plist-get context :module) 'rg))
              (should (equal (plist-get context :source-buffer-name)
                             (buffer-name result)))
              (should (eq (window-buffer) (current-buffer))))
            (pop-to-buffer result)
            (setq-local header-line-format (propertize "Peaches" 'secret t))
            (let* ((save (lambda () (interactive)
                           (funcall-interactively #'rg-save-search-as-name "Peaches")))
                   (out (emacsvox-test--command-output save)))
              (should (string-search "Peaches" (buffer-name)))
              (should (string-search rg-buffer-name (car out)))
              (dolist (part (list (car out) (nth 2 out) (nth 3 out)))
                (should-not (string-search "Peaches" part)))
              (should-not (cadr (emacsvox-test--command-output save))))))
      (when (buffer-live-p result) (kill-buffer result)))))

(defun emacsvox-test--rg-file-step (command)
  "Check the line and cue at the destination of COMMAND and return its identity."
  (let* ((before (pos-bol))
         (out (emacsvox-test--command-output command))
         (wire (car out))
         (plan (caadr out)))
    (should-not (= before (pos-bol)))
    (let ((row (thing-at-point 'line t)))
      (should (string-match (rx (group (or "Red" "Gold" "Yellow")) " Pears") row))
      (let* ((colour (match-string 1 row))
             (file (if (equal colour "Yellow") "second.txt" "first.txt")))
        (should (< (string-search file wire) (string-search colour wire)))
        (should (= 2 (length (split-string wire (regexp-quote file)))))))
    (should (string-search "Pears" wire))
    (should (string-search "/select-object." wire))
    (should-not (string-match-p "^s$" wire (string-search "/select-object." wire)))
    (should (eq (plist-get (emacsvox-aural-concrete-plan-context plan) :module) 'rg))
    (should (memq 'focus-entered
                  (plist-get (emacsvox-aural-concrete-plan-facts plan) :events)))
    (should (emacsvox-aural-concrete-plan-object-id plan))))

(defun emacsvox-test--rg-file-boundary (command)
  "Check that COMMAND does not confirm a file when it cannot advance."
  (if (not rg-group-result)
      (should-error (emacsvox-test--command-output command) :type 'user-error)
    (let* ((before (pos-bol))
           (wire (car (emacsvox-test--command-output command))))
      (should (= before (pos-bol)))
      (should-not (string-search "/select-object." wire))
      (should-not (string-search "Pears" wire))
      (should-not (string-search "default-directory" wire))
      (should (string-search (cond ((zerop rg-hit-count) "No matches")
                                   ((eq command 'rg-next-file) "No next file")
                                   (t "No previous file"))
                             wire)))))

(ert-deftest emacsvox-rg-file-keys-confirm-only-a-new-destination ()
  "Follow grouped and ungrouped results and check the actual file steps."
  (dolist (grouped '(t nil))
    (emacsvox-test--rg-search
     "Pears"
     (lambda (_)
       (let* ((next (key-binding (kbd "M-N")))
              (prev (key-binding (kbd "M-P")))
              (first (emacsvox-test--rg-file-step next))
              (first-row (pos-bol))
              (last (emacsvox-test--rg-file-step next)))
         (should-not (equal first last))
         (emacsvox-test--rg-file-boundary next)
         ;; Ungrouped results can go back to the last match in the file.
         (let ((back (emacsvox-test--rg-file-step prev)))
           (should (eq (= first-row (pos-bol)) (equal first back)))
           (should-not (equal last back)))
         (emacsvox-test--rg-file-boundary prev)))
     grouped t))
  (emacsvox-test--rg-search
   "Zucchini"
   (lambda (_)
     (dolist (cmd '(rg-next-file rg-prev-file))
       (emacsvox-test--rg-file-boundary cmd)))
   t t))

(ert-deftest emacsvox-rg-grouped-file-speech-follows-the-visible-heading ()
  "Preserve speech marks and identify each file even with messages off."
  (dolist (json '(t nil))
    (emacsvox-test--rg-search
     "Pears"
     (lambda (_)
       (let ((inhibit-read-only t))
         (save-excursion
           (goto-char (point-min))
           (re-search-forward "^File: \\(first\\)\\.txt")
           (put-text-property (match-beginning 1) (match-end 1) 'secret t)))
       (let ((out (emacsvox-test--command-output 'rg-next-file)))
         (should (string-search "hidden password" (car out)))
         (should (string-search "txt" (car out)))
         (should (string-search "Red" (car out)))
         (should (= 1 (length (cadr out))))
         (dolist (part (list (car out) (nth 2 out) (nth 3 out)))
           (should-not (string-search "first.txt" part))))
       (emacsvox-test--rg-file-step 'rg-next-file)
       (dotimes (_ 2) (emacsvox-test--rg-file-boundary 'rg-next-file)))
     t json '("--sort=path") t)))

(provide 'emacsvox-rg-tests)
;;; emacsvox-rg-tests.el ends here

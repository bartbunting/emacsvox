;;; emacsvox-diff-mode-tests.el --- Diff Mode advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated Diff Mode advice.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'emacsvox-test-speech)
(require 'emacsvox-compile)

(let ((module
       (expand-file-name
        "../lisp/integrations/emacsvox-diff-mode.el"
        (file-name-directory (or load-file-name buffer-file-name)))))
  ;; Exercise source even when a compiled integration module exists.
  (load module nil nil))

(ert-deftest emacsvox-diff-mode-advice-is-directly-registered ()
  "Each movement uses native advice."
  (dolist (target '(diff-next-complex-hunk diff-hunk-prev diff-hunk-next
                    diff-file-next diff-file-prev diff-goto-source))
    (should (advice-member-p 'emacsvox target))))

(ert-deftest emacsvox-diff-mode-feedback-is-target-aware ()
  "Only the outer movement reads the resulting hunk or file header."
  (with-temp-buffer
    (insert "--- a/Pears\n+++ b/Pears\n@@ -1 +1 @@ First\n-Old\n+New\n"
            "@@ -3 +3,2 @@ Second\n-Old\n+New\n+Extra\n"
            "--- a/Basket\n+++ b/Basket\n@@ -4 +4 @@ Third\n-Red\n+Green\n")
    (diff-mode)
    (setq-local diff-refine nil)
    (goto-char (point-min))
    (search-forward "Second")
    (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)
    (goto-char (point-min))
    (font-lock-ensure)
    (pcase-dolist (`(,command ,word)
                   '((diff-hunk-next "First") (diff-hunk-next "Second")
                     (diff-hunk-prev "First") (diff-file-next "Basket")
                     (diff-file-prev "Pears") (diff-next-complex-hunk "Second")))
      (let* ((out (emacsvox-test--command-output command)) (wire (car out)))
        (should (= 1 (length (cadr out))))
        (should (string-search word (buffer-substring (pos-bol) (pos-eol))))
        (should (< (string-search "/large-movement." wire) (string-search word wire)))
        (should-not (string-match "^s$" wire (string-search "/large-movement." wire)))
        (when (equal word "Second") (emacsvox-test--check-live-only out word))))
    (goto-char (point-max))
    (should-not (cadr (emacsvox-test--command-output 'diff-next-complex-hunk)))))

(defun emacsvox-test--diff-visit (patch-text)
  "Read both versions in PATCH-TEXT once, and skip an unmatched hunk."
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert patch-text)
      (diff-mode)
      (setq-local diff-refine nil)
      (let* ((dir (make-temp-file "diff-test" t))
             (default-directory (file-name-as-directory dir))
             (old (expand-file-name "Pears.txt.orig")) (new (expand-file-name "Pears.txt"))
             (patch (current-buffer)) (next-error-last-buffer patch)
             (diff-jump-to-old-file nil) (vc-handled-backends nil) (last-input-event 13)
             (next-error-highlight nil) (next-error-highlight-no-select nil))
        (unwind-protect
            (progn
              (write-region "Old Plum\n" nil old nil 'silent)
              (write-region "New Peach\n" nil new nil 'silent)
              (goto-char (point-min))
              (while (re-search-forward (rx (or "Pears" "Peach" "Plum")) nil t)
                (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t))
              (pcase-dolist (`(,needle ,word ,prefix)
                             '(("New" "Peach" nil) ("Old" "Plum" (4))))
                (switch-to-buffer patch)
                (goto-char (point-min))
                (search-forward needle)
                (let ((out (emacsvox-test--command-output 'diff-goto-source prefix)))
                  (should (equal buffer-file-name (if prefix old new)))
                  (should (= 1 (length (cadr out))))
                  (should (string-search "/large-movement." (car out)))
                  (emacsvox-test--check-live-only out word)
                  (should-not (string-search "Pears" (prin1-to-string (cdr out))))
                  (should-not (buffer-modified-p))))
              (switch-to-buffer patch)
              (delete-other-windows)
              (goto-char (point-min))
              (let* ((selected (selected-window))
                     (out (emacsvox-test--command-output 'next-error-no-select)))
                (should (eq selected (selected-window)))
                (should (get-buffer-window patch))
                (should (= 1 (length (cadr out))))
                (emacsvox-test--check-live-only out "Peach")
                (should (string-search "/select-object." (car out)))
                (should-not (string-search "Pears" (prin1-to-string (cdr out)))))
              (switch-to-buffer patch)
              (goto-char (point-min))
              (search-forward "White")
              (should-not (cadr (emacsvox-test--command-output 'diff-goto-source)))
              (should (equal new buffer-file-name)))
          (dolist (file (list old new))
            (when-let* ((buffer (get-file-buffer file))) (kill-buffer buffer)))
          (delete-directory dir t))))))

(ert-deftest emacsvox-diff-mode-old-and-new-sources ()
  "A source visit keeps marks through unified, context and normal diffs."
  (emacsvox-test--diff-visit
   (concat "--- a/Pears.txt.orig\n+++ b/Pears.txt\n@@ -1 +1 @@ First\n"
           "-Old Plum\n+New Peach\n@@ -40 +40 @@ Stale\n-Black\n+White\n"))
  (emacsvox-test--diff-visit
   (concat "*** a/Pears.txt.orig\n--- b/Pears.txt\n"
           "***************\n*** 1 ****\n! Old Plum\n--- 1 ----\n! New Peach\n"
           "***************\n*** 40 ****\n! Black\n--- 40 ----\n! White\n"))
  (emacsvox-test--diff-visit
   (concat "diff Pears.txt.orig Pears.txt\n1c1\n< Old Plum\n---\n> New Peach\n"
           "40c40\n< Black\n---\n> White\n")))

(ert-deftest emacsvox-diff-mode-graphical-missing-path ()
  "Protect the suggested file while allowing a different destination."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert "--- a/Pears.txt\n+++ b/Pears.txt\n@@ -1 +1 @@\n-Blue\n+Green\n")
      (diff-mode)
      (setq-local diff-refine nil)
      (let* ((dir (make-temp-file "diff-choose" t))
             (default-directory (file-name-as-directory dir))
             (file (expand-file-name "Basket.txt"))
             (diff-jump-to-old-file nil) (vc-handled-backends nil) (last-input-event 13)
             (unread-command-events '(13 7 7))
             (use-dialog-box nil) (use-file-dialog nil) (file-name-history nil))
        (unwind-protect
            (progn
              (write-region "Green\n" nil file nil 'silent)
              (goto-char (point-min))
              (search-forward "b/")
              (overlay-put (make-overlay (point) (+ 5 (point))) 'secret t)
              (search-forward "Green")
              (minibuffer-with-setup-hook
                  (lambda ()
                    (delete-minibuffer-contents)
                    (insert file))
                (let ((out (emacsvox-test--command-output 'diff-goto-source)))
                  (should (equal file buffer-file-name))
                  (emacsvox-test--check-live-only out "Pears")
                  (should (string-search "/large-movement." (car out))))))
          (when-let* ((buffer (get-file-buffer file))) (kill-buffer buffer))
          (delete-directory dir t))))))

(provide 'emacsvox-diff-mode-tests)
;;; emacsvox-diff-mode-tests.el ends here

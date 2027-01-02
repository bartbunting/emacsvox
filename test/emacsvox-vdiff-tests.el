;;; emacsvox-vdiff-tests.el --- VDiff advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'emacsvox-test-speech)
(require 'package)
(package-initialize)
(require 'vdiff)
(load (expand-file-name "../lisp/integrations/emacsvox-vdiff.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-vdiff-advice-is-current-and-direct ()
  "Current VDiff targets use native advice directly."
  (dolist (entry emacsvox-vdiff--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp target))
      (should (advice-member-p function target)))))

(defun emacsvox-test--vdiff-wait ()
  "Wait for the comparison process and its sentinel."
  (let ((limit (+ (float-time) 5))
        (buffer (vdiff-session-process-buffer vdiff--session)))
    (while (and (get-buffer-process buffer) (< (float-time) limit))
      (accept-process-output nil 0.02))
    (should-not (get-buffer-process buffer))))

(defun emacsvox-test--vdiff (first second check &optional folds)
  "Compare FIRST with SECOND and run CHECK in the first buffer.
Enable FOLDS only for the fold checks."
  (unless (executable-find "diff") (ert-skip "VDiff requires diff"))
  (save-window-excursion
    (let ((a (generate-new-buffer " *First*")) (b (generate-new-buffer " *Second*"))
          (vdiff-disable-folding (not folds)) (vdiff-fold-padding 2)
          (vdiff-min-fold-size 3) (vdiff-auto-refine nil)
          (vdiff--testing-mode nil) (vdiff--last-command nil)
          (emacsvox-speak-messages nil) (transient-mark-mode t))
      (unwind-protect
          (progn
            (dolist (buf (list a b))
              (with-current-buffer buf
                (setq-local voice-lock-mode t)
                (insert (if (eq buf a) first second))
                (goto-char 1)
                (while (re-search-forward (rx (or "Pears" "Peach")) nil t)
                  (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t))
                (goto-char 1)
                (when (search-forward "Mute" nil t)
                  (put-text-property (match-beginning 0) (point) 'personality 'inaudible))
                (goto-char 1)))
            (switch-to-buffer a)
            (vdiff-buffers a b)
            (emacsvox-test--vdiff-wait)
            (funcall check a b))
        (when (and (buffer-live-p a) (buffer-local-value 'vdiff--session a))
          (with-current-buffer a
            (emacsvox-test--vdiff-wait)
            (vdiff-quit)))
        (dolist (buf (list a b)) (when (buffer-live-p buf) (kill-buffer buf)))))))

(ert-deftest emacsvox-vdiff-hunks-and-boundaries ()
  "Review both changes with their own marks and stop at the actual boundary."
  (emacsvox-test--vdiff
   "Start\nOld Pears Mute\nOther\n" "Start\nNew Peach\nOther\n"
   (lambda (a _b)
     (let ((out (emacsvox-test--command-output 'vdiff-next-hunk)))
       (should (= 1 (length (cadr out))))
       (should (string-search "/large-movement." (car out)))
       (should-not (string-search "Mute" (car out)))
       (emacsvox-test--check-live-only out "Pears"))
     (forward-char 3)
     (emacsvox-test--check-live-only
      (emacsvox-test--command-output 'emacsvox-vdiff-speak-this-hunk) "Pears")
     (emacsvox-test--check-live-only
      (emacsvox-test--command-output 'emacsvox-vdiff-speak-other-hunk) "Peach")
     (should (eq a (current-buffer)))
     (should (string-search "/large-movement."
                            (car (emacsvox-test--command-output 'vdiff-next-hunk))))
     (should (eobp))
     (should-not (cadr (emacsvox-test--command-output 'vdiff-next-hunk)))
     (emacsvox-test--command-output 'vdiff-previous-hunk)
     (should (string-search "Start" (car (emacsvox-test--command-output 'vdiff-previous-hunk))))
     (should (bobp))
     (should-not (cadr (emacsvox-test--command-output 'vdiff-previous-hunk))))))

(ert-deftest emacsvox-vdiff-transfer-and-step ()
  "Confirm only a real edit and read the next hunk once after stepping."
  (emacsvox-test--vdiff
   "Start\nOld\nExtra Pears Mute\nMiddle\nYellow\nEnd\n"
   "Start\nNew\nOther Peach\nMiddle\nGreen\nEnd\n"
   (lambda (_a b)
     (let ((hooks (copy-sequence (buffer-local-value 'after-change-functions b))))
       (should-not (cadr (emacsvox-test--command-output 'vdiff-send-changes)))
       (emacsvox-test--vdiff-wait)
       (forward-line 2)
       (forward-char 2)
       (set-mark (+ (point) 8))
       (let ((out (emacsvox-test--command-output 'vdiff-send-changes)))
         (should (= 1 (length (cadr out))))
         (should (string-search "/task-done." (car out))))
       (emacsvox-test--vdiff-wait)
       (with-current-buffer b
         (should (equal hooks after-change-functions))
         (goto-char 1)
         (should (search-forward "New\nExtra Pears Mute\n"))
         (forward-line -1)
         (let ((out (emacsvox-test--command-output 'emacsvox-speak-line)))
           (emacsvox-test--check-live-only out "Pears")
           (should-not (string-search "Mute" (car out)))))
       (goto-char 1)
       (forward-line 1)
       (let* ((out (emacsvox-test--command-output 'vdiff-receive-changes-and-step))
              (wire (car out)))
         (should (= 1 (length (cadr out))))
         (should (< (string-search "/task-done." wire)
                    (string-search "Yellow" wire)
                    (string-search "/large-movement." wire)))
         (should (looking-at "Yellow"))
         (should (string-search "New\nExtra Pears" (buffer-string))))))))

(ert-deftest emacsvox-vdiff-addition-and-rejected-copy ()
  "Read the missing side correctly.  Restore marks only on a successful copy."
  (emacsvox-test--vdiff
   "Start\nExtra Pears\nEnd\n" "Start\nEnd\n"
   (lambda (_a b)
     (forward-line 1)
     (should (string-search "Deletion"
                            (car (emacsvox-test--command-output 'emacsvox-vdiff-speak-other-hunk))))
     (let ((hooks (copy-sequence (buffer-local-value 'after-change-functions b))))
       (with-current-buffer b (setq buffer-read-only t))
       (should-error (emacsvox-test--command-output 'vdiff-send-changes) :type 'buffer-read-only)
       (with-current-buffer b
         (should (equal after-change-functions hooks))
         (setq buffer-read-only nil)))
     (should (string-search "/task-done." (car (emacsvox-test--command-output 'vdiff-send-changes))))
     (emacsvox-test--vdiff-wait)
     (with-current-buffer b
       (goto-char 1)
       (forward-line 1)
       (emacsvox-test--check-live-only
        (emacsvox-test--command-output 'emacsvox-speak-line) "Pears")))))

(ert-deftest emacsvox-vdiff-fold-preview ()
  "Read only the displayed preview.  Opening reveals the rest once."
  (let ((intro (concat "Top\nSecond\n   Pears Mute " (make-string 240 ?a)
                       " Tail\n" (make-string 14 ?\n))))
    (emacsvox-test--vdiff
     (concat intro "Old\n") (concat intro "New\n")
     (lambda (a _b)
       (should-not (cadr (emacsvox-test--command-output 'vdiff-close-fold)))
       (dolist (cmd '(vdiff-next-fold emacsvox-speak-line emacsvox-speak-overlay-properties))
         (let ((out (emacsvox-test--command-output cmd)))
           (should (string-search "lines" (car out)))
           (emacsvox-test--check-live-only out "Pears")
           (should-not (string-search "Mute" (car out)))
           (should-not (string-search "Tail" (prin1-to-string out)))))
       (let ((out (emacsvox-test--command-output 'vdiff-open-fold)))
         (should (= 1 (length (cadr out))))
         (should (< (string-search "/open-object." (car out)) (string-search "Tail" (car out))))
         (should-not (cadr (emacsvox-test--command-output 'vdiff-open-fold))))
       (let ((out (emacsvox-test--command-output 'vdiff-close-all-folds)))
         (should (= 1 (length (cadr out))))
         (should (string-search "/close-object." (car out)))
         (should-not (string-search "Tail" (car out)))
         (should-not (cadr (emacsvox-test--command-output 'vdiff-close-all-folds))))
       (vdiff-quit)
       (with-current-buffer a
         (goto-char 1)
         (forward-line 2)
         (should (string-search "Tail" (car (emacsvox-test--command-output 'emacsvox-speak-line))))))
     t)))

(ert-deftest emacsvox-vdiff-toggle-reports-the-folds-that-changed ()
  "An inversion can open and close folds in the same command."
  (let ((intro (concat "Top\nSecond\nPears Mute\n" (make-string 14 ?\n)))
        (middle (concat "Third\nFourth\nPlum\n" (make-string 16 ?\n))))
    (emacsvox-test--vdiff
     (concat intro "Old\n" middle "Old2\n")
     (concat intro "New\n" middle "New2\n")
     (lambda (_a b)
       (should-not (cadr (emacsvox-test--command-output 'vdiff-toggle-fold)))
       (emacsvox-test--command-output 'vdiff-next-fold)
       (pcase-dolist (`(,cmd ,icon ,open)
                      '((vdiff-toggle-fold "open" t)
                        (vdiff-toggle-all-folds "modified" nil)
                        (vdiff-toggle-fold "open" t)
                        (vdiff-toggle-all-folds "close" nil)
                        (vdiff-toggle-all-folds "open" t)
                        (vdiff-toggle-fold "close" nil)))
         (let ((out (emacsvox-test--command-output cmd)) (pos (point)))
           (dolist (buffer (list (current-buffer) b))
             (with-current-buffer buffer
               (should (eq open (not (get-char-property pos 'display))))))
           (should (= 1 (length (cadr out))))
           (should (string-search (concat "/" icon "-object.") (car out)))
           (should (eq open (not (string-search "lines" (car out)))))
           (should-not (string-search "Mute" (car out)))
           (emacsvox-test--check-live-only out "Pears"))))
     t)))

(provide 'emacsvox-vdiff-tests)
;;; emacsvox-vdiff-tests.el ends here

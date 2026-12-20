;;; emacsvox-filtertext-tests.el --- FilterText commands -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Code:

(require 'ert)
(require 'emacsvox-test-speech)
(require 'emacsvox-filtertext)

(ert-deftest emacsvox-filtertext-preserves-unrelated-buffer ()
  "A name collision must leave the other buffer and its edits alone."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let* ((name (buffer-name))
             (other (generate-new-buffer (concat "filter-" name)))
             output)
        (unwind-protect
            (progn
              (should (equal (buffer-name other) (concat "filter-" name)))
              (with-current-buffer other (insert "Independent draft"))
              (insert "Selected\nIgnored")
              (goto-char 1)
              (push-mark 9 t)
              (emacsvox-test--command-output 'emacsvox-filtertext)
              (setq output (current-buffer))
              (with-current-buffer other
                (should (equal (buffer-string) "Independent draft"))
                (should (buffer-modified-p))
                (should (eq major-mode 'fundamental-mode)))
              (should (derived-mode-p 'emacsvox-filtertext-mode))
              (should (equal "Selected" (buffer-string))))
          (when (buffer-live-p other) (kill-buffer other))
          (when (buffer-live-p output) (kill-buffer output)))))))

(ert-deftest emacsvox-filtertext-leaves-file-backed-results-alone ()
  "A result saved to a file can become an independent draft."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let ((source (current-buffer)) first second)
        (unwind-protect
            (progn
              (insert "First Second")
              (goto-char 1)
              (push-mark 6 t)
              (emacsvox-test--command-output 'emacsvox-filtertext)
              (setq first (current-buffer))
              (should (equal (buffer-string) "First"))
              (setq buffer-file-name
                    (expand-file-name "result.txt" temporary-file-directory))
              (insert "Draft ")
              (switch-to-buffer source)
              (goto-char 7)
              (push-mark (point-max) t)
              (emacsvox-test--command-output 'emacsvox-filtertext)
              (setq second (current-buffer))
              (should (equal (buffer-string) "Second"))
              (with-current-buffer first
                (should (equal (buffer-string) "Draft First"))))
          (when (buffer-live-p first)
            (with-current-buffer first (setq buffer-file-name nil))
            (kill-buffer first))
          (when (buffer-live-p second) (kill-buffer second)))))))

(ert-deftest emacsvox-filtertext-reviews-visible-result-with-its-voices ()
  "The plain result keeps speech marks on the copy and after revert."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let ((emacsvox-aural-presentation-history-limit 6) output)
        (unwind-protect
            (progn
              (insert "Public " (propertize "Oranges" 'secret t)
                      " " (propertize "Plums" 'personality 'inaudible)
                      " " (propertize "Red" 'personality 'voice-animate)
                      " " (propertize "Mango" 'invisible t)
                      "\nAnother row")
              (push-mark 1 t)
              (emacsvox-test--command-output 'emacsvox-filtertext)
              (setq output (current-buffer))
              (let ((voice-lock-mode t))
                (dotimes (pass 2)
                  (when (= pass 1)
                    (delete-region 1 (point-max))
                    (let* ((emacsvox-speak-messages nil)
                           (out (emacsvox-test--command-output 'emacsvox-filtertext-revert)))
                      (should (= 1 (point)))
                      (should (string-search "Mango" (car out)))
                      (should (string-search "hidden password" (car out)))
                      (should-not (string-search "Oranges" (prin1-to-string out)))
                      (should-not (string-search "Plums" (car out)))))
                  (should (equal (buffer-substring-no-properties 1 (pos-eol))
                                 "Public Oranges Plums Red Mango"))
                  (should-not (invisible-p (1- (pos-eol))))
                  (let* ((out (emacsvox-test--command-output 'emacsvox-speak-line))
                         (plans (emacsvox-aural-presentation-record-effective-plans
                                 (car (read (nth 2 out))))))
                    (should (string-search "Mango" (car out)))
                    (should (string-search "hidden password" (car out)))
                    (should-not (string-search "Plums" (car out)))
                    (should-not (string-search "Oranges" (prin1-to-string out)))
                    (should
                     (cl-some
                      (lambda (plan)
                        (let ((c (emacsvox-aural-concrete-plan-content plan)))
                          (and (eq 'animate (emacsvox-aural-concrete-content-voice-request c))
                               (equal "Red" (emacsvox-aural-concrete-content-text c)))))
                      plans))))))
          (when (buffer-live-p output) (kill-buffer output)))))))

(ert-deftest emacsvox-filtertext-keeps-edited-and-filtered-results ()
  "Reuse an untouched result only.  Preserve an old result even after C-x ~."
  (dolist (change '(edited filtered marked-clean untouched))
    (save-window-excursion
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (let ((source (current-buffer)) first second)
          (unwind-protect
              (progn
                (insert "Garden\nMarket\n")
                (push-mark 1 t)
                (emacsvox-test--command-output 'emacsvox-filtertext)
                (setq first (current-buffer))
                (pcase change
                  ('edited (insert "Extra "))
                  ('filtered (keep-lines "Garden" (point-min) (point-max)))
                  ('marked-clean
                   (flush-lines "Garden" (point-min) (point-max))
                   (set-buffer-modified-p nil)))
                (let ((text (buffer-string)) (pos (point)) (dirty (buffer-modified-p)))
                  (switch-to-buffer source)
                  (goto-char 1)
                  (push-mark (pos-eol) t)
                  (emacsvox-test--command-output 'emacsvox-filtertext)
                  (setq second (current-buffer))
                  (should (equal "Garden" (buffer-string)))
                  (if (eq change 'untouched)
                      (should (eq first second))
                    (should-not (eq first second))
                    (with-current-buffer first
                      (should (equal text (buffer-string)))
                      (should (eq dirty (buffer-modified-p)))
                      (should (= pos (point)))
                      (let* ((emacsvox-speak-messages t)
                             (out (emacsvox-test--command-output (key-binding "r")))
                             (wire (car out)))
                        (should (equal "Garden\nMarket\n" (buffer-string)))
                        (should (= 1 (point)))
                        (should (string-search "/unmodified-object." wire))
                        (should (string-search "Garden" wire))
                        (should-not (string-search "Market" wire))
                        (should-not (string-search "Reverted filtered text" wire))
                        (should (= 1 (length (cadr out)))))))))
            (dolist (buffer (list first second))
              (when (buffer-live-p buffer) (kill-buffer buffer)))))))))

(provide 'emacsvox-filtertext-tests)
;;; emacsvox-filtertext-tests.el ends here

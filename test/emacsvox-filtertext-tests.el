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

(provide 'emacsvox-filtertext-tests)
;;; emacsvox-filtertext-tests.el ends here

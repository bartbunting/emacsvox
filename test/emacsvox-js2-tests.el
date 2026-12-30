;;; emacsvox-js2-tests.el --- JS2 advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'emacsvox-test-speech)
(require 'package)
(package-initialize)
(require 'js2-mode)
(load (expand-file-name "../lisp/integrations/emacsvox-js2.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-js2-advice-is-current-and-direct ()
  "Current JS2 targets use native advice directly."
  (dolist (entry emacsvox-js2--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp target))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-js2-next-error-keeps-no-errors-audible ()
  "Neither JS2 nor Next Error should announce a jump on a clean parse."
  (require 'emacsvox-compile)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert "function sum(x) {\n  return x + 42;\n}\n")
      (js2-mode)
      (js2-reparse t)
      (should-not (js2-have-errors-p))
      (should (eq next-error-function #'js2-next-error))
      (goto-char (point-min))
      (forward-line)
      (let ((next-error-last-buffer (current-buffer)) (next-error-verbose t)
            (next-error-hook nil) (inhibit-message nil) (emacsvox-speak-messages t))
        (dolist (command '(js2-next-error next-error previous-error))
          (let* ((emacsvox-last-message nil)
                 (out (emacsvox-test--command-output command))
                 (wire (car out)))
            (should (looking-at "  return"))
            (when (display-graphic-p)
              (should (string-search "No errors" wire)))
            (should-not (string-search "locus from" wire))
            (should-not (string-search "/large-movement." wire))
            (should-not (string-search "return" wire))))))))

(ert-deftest emacsvox-js2-next-error-requires-an-accessible-diagnostic ()
  "Read a real destination, and skip positions clipped by narrowing."
  (require 'emacsvox-compile)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert "function sum(x) {\n  let Pears = ;\n  return 14;\n}\n")
      (js2-mode)
      (js2-reparse t)
      (should (js2-errors))
      (goto-char 1)
      (search-forward "Pears")
      (overlay-put (make-overlay (- (point) 5) (point)) 'secret t)
      (let ((next-error-last-buffer (current-buffer)) (next-error-verbose nil)
            (next-error-hook nil) (emacsvox-speak-messages nil))
        (dolist (command '(js2-next-error next-error))
          (goto-char (point-min))
          (let ((out (emacsvox-test--command-output command)))
            (should (= 2 (line-number-at-pos)))
            (emacsvox-test--check-live-only out "Pears")
            (should (= 1 (length (nth 1 out)))))
          (save-restriction
            (narrow-to-region 1 10)
            (goto-char 1)
            (should-not (nth 1 (emacsvox-test--command-output command)))))))))

(ert-deftest emacsvox-js2-next-error-in-another-buffer ()
  "JS2 moves in its own buffer even when the caller keeps focus."
  (require 'emacsvox-compile)
  (save-window-excursion
    (with-temp-buffer
      (insert "function sum(x) {\n  let Pears = ;\n  return 14;\n}\n")
      (js2-mode)
      (js2-reparse t)
      (goto-char 1)
      (search-forward "Pears")
      (overlay-put (make-overlay (- (point) 5) (point)) 'secret t)
      (let ((source (current-buffer)) (next-error-hook nil) (next-error-verbose nil))
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (delete-other-windows)
          (insert "Unrelated text")
          (dolist (shown '(nil t))
            (when shown (set-window-buffer (split-window-below) source))
            (dolist (cmd '(next-error previous-error next-error-no-select))
              (with-current-buffer source (goto-char 1))
              (let* ((next-error-last-buffer source)
                     (window (selected-window))
                     (out (emacsvox-test--command-output cmd)))
                (should (eq window (selected-window)))
                (should (eq (current-buffer) (window-buffer)))
                (should (with-current-buffer source (= 2 (line-number-at-pos))))
                (emacsvox-test--check-live-only out "Pears")
                (should-not (string-search "Unrelated" (car out)))
                (should (string-search "/select-object." (car out)))))))))))

(ert-deftest emacsvox-js2-mark-preserves-the-header-and-selection ()
  "Mark the actual function and keep its cue with its heading."
  (with-temp-buffer
    (insert "function Pears() {\n  return 14;\n}\n")
    (js2-mode)
    (js2-reparse t)
    (goto-char (point-min))
    (search-forward "Pears")
    (overlay-put (make-overlay (- (point) 5) (point)) 'secret t)
    (forward-line)
    (let ((out (emacsvox-test--command-output #'js2-mark-defun)))
      (should (bobp))
      (should (= (mark t) (1- (point-max))))
      (emacsvox-test--check-live-only out "Pears")
      (should (string-search "/mark-object." (car out)))
      (should (= 1 (length (nth 1 out)))))))

(provide 'emacsvox-js2-tests)
;;; emacsvox-js2-tests.el ends here

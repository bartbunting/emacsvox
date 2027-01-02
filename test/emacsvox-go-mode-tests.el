;;; emacsvox-go-mode-tests.el --- Go mode advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'emacsvox-test-speech)
(require 'package)
(package-initialize)
(require 'go-mode)
(require 'xref)
(load (expand-file-name "../lisp/integrations/emacsvox-go-mode.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-go-mode-advice-is-current-and-direct ()
  "Current Go mode targets use native advice directly."
  (dolist (entry emacsvox-go-mode--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp target))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-go-mode-navigation-preserves-misses ()
  "Keep the native explanation audible when Go cannot find a target."
  (with-temp-buffer
    (go-mode)
    (insert "func orange() {}\n")
    (goto-char (point-min))
    (let ((emacsvox-speak-messages t) (inhibit-message nil))
      (cl-letf (((symbol-function 'godef--call) (lambda (_) '("godef: no object"))))
        (dolist (command '(go-goto-imports godef-jump godef-jump-other-window))
          (let* ((emacsvox-last-message nil)
                 (wire (car (emacsvox-test--command-output command))))
            (should (bobp))
            (should-not (string-search "select-object" wire))
            (should-not (string-search "orange" wire))
            (when (display-graphic-p)
              (should (string-search (if (eq command 'go-goto-imports)
                                         "package declaration" "no object")
                                     wire)))))))))

(ert-deftest emacsvox-go-mode-definition-jumps-read-the-new-buffer ()
  "Read the Go definition at the reported position in either window."
  (let ((file (make-temp-file "go-target" nil ".go" "package main\nfunc Pears() {}\n"))
        (emacsvox-speak-messages nil) (emacsvox-show-point nil)
        (xref--history (xref--make-xref-history)))
    (unwind-protect
        (save-window-excursion
          (dolist (command '(godef-jump godef-jump-other-window))
            (with-temp-buffer
              (switch-to-buffer (current-buffer))
              (go-mode)
              (insert "func caller() { Pears() }\n")
              (let ((origin (selected-window)))
                (cl-letf (((symbol-function 'godef--call)
                           (lambda (_) (list (concat file ":2:6")))))
                  (let ((out (emacsvox-test--command-output command)))
                    (should (eq (eq (selected-window) origin) (eq command 'godef-jump)))
                    (should (looking-at "Pears"))
                    (should (string-search "Pears" (car out)))
                    (should-not (string-search "caller" (car out)))
                    (should (string-search "select-object" (car out)))))))))
      (when-let* ((buffer (get-file-buffer file))) (kill-buffer buffer))
      (delete-file file))))

(ert-deftest emacsvox-go-mode-import-navigation-follows-point ()
  "Read the line Go selects after an import once."
  (with-temp-buffer
    (go-mode)
    (insert "package main\nimport \"fmt\"\nfunc orange() {}\n")
    (goto-char (point-min))
    (let ((out (emacsvox-test--command-output #'go-goto-imports)))
      (should (looking-at "func orange"))
      (should (= 1 (length (nth 1 out))))
      (should (string-search "orange" (car out)))
      (should (string-search "select-object" (car out))))
    (should-not (nth 1 (emacsvox-test--command-output #'go-goto-imports)))))

(ert-deftest emacsvox-go-mode-import-feedback-follows-the-edit ()
  "Read the inserted or uncommented import without moving the caller."
  (dolist (imports '("" "import ()\n" "import \"io\"\n" "import (\n  \"io\"\n)\n"
                     "// import \"Pears\"\n" "import (\n  // \"Pears\"\n)\n"))
    (ert-info (imports)
      (with-temp-buffer
        (go-mode)
        (insert "package main\n" imports "func main() {\nprintln(\"orange\")\n}\n")
        (forward-line -2)
        (let ((emacsvox-speak-messages nil))
          (cl-letf (((symbol-function 'go-packages) (lambda () '("Pears")))
                    ((symbol-function 'completing-read)
                     (lambda (&rest _) (propertize "Pears" 'secret t))))
            (let ((out (emacsvox-test--command-output #'go-import-add)))
              (should (looking-at "println"))
              (should (= 1 (length (nth 1 out))))
              (should (string-search "select-object" (car out)))
              (should-not (string-search "orange" (car out)))
              (should-not (string-search "//" (buffer-string)))
              (if (string-search "//" imports)
                  (should (string-search "Pears" (car out)))
                (emacsvox-test--check-live-only out "Pears")))))))))

(ert-deftest emacsvox-go-mode-failed-import-keeps-the-explanation ()
  "Never confirm an import when no package declaration exists."
  (with-temp-buffer
    (go-mode)
    (insert "func orange() {}\n")
    (goto-char (point-min))
    (let ((emacsvox-speak-messages t) (inhibit-message nil))
      (cl-letf (((symbol-function 'go-packages) (lambda () '("Pears")))
                ((symbol-function 'completing-read) (lambda (&rest _) "Pears")))
        (let ((wire (car (emacsvox-test--command-output #'go-import-add))))
          (should (equal (buffer-string) "func orange() {}\n"))
          (should-not (string-search "select-object" wire))
          (when (display-graphic-p)
            (should (string-search "Could not find a place" wire))))))))

(ert-deftest emacsvox-go-mode-formatting-follows-the-tool-status ()
  "Report success only when the formatter exits cleanly."
  (skip-unless (executable-find "diff"))
  (skip-when (or (get-buffer "*Gofmt Errors*") (get-buffer "*Gofmt patch*")))
  (save-window-excursion
    (unwind-protect
        (with-temp-buffer
          (go-mode)
          (insert "package main\n")
          (let ((emacsvox-speak-messages nil))
            (dolist (gofmt-show-errors '(echo nil buffer))
              (dolist (result '(1 0))
                (cl-letf (((symbol-function 'process-file) (lambda (&rest _) result)))
                  (let ((wire (car (emacsvox-test--command-output #'gofmt))))
                    (if (zerop result)
                        (should (string-search "task-done" wire))
                      (should-not (string-search "task-done" wire)))))))))
      (when-let* ((buffer (get-buffer "*Gofmt Errors*"))) (kill-buffer buffer)))))

(ert-deftest emacsvox-go-mode-documentation-waits-for-a-result ()
  "Wait for the requested documentation and stay quiet for empty queries."
  (let ((godoc-reuse-buffer nil) (emacsvox-speak-messages nil)
        (query (make-temp-name "fruit")) proc)
    (save-window-excursion
      (cl-letf (((symbol-function 'godoc--read-query) (lambda () "")))
        (should-not (nth 1 (emacsvox-test--command-output #'godoc))))
      (dolist (code '(0 1))
        (unwind-protect
            (cl-letf (((symbol-function 'godoc--read-query) (lambda () query))
                      ((symbol-function 'start-process-shell-command)
                       (lambda (name buffer _command)
                         (setq proc
                               (start-process
                                name buffer (expand-file-name invocation-name invocation-directory)
                                "-Q" "--batch" "--eval" (format "(kill-emacs %d)" code))))))
              (let ((launch (emacsvox-test--command-output #'godoc)))
                (should-not (string-search "task-done" (car launch))))
              (let* ((out (emacsvox-test--command-output
                           (lambda () (interactive)
                             (with-timeout (10 (ert-fail "Godoc did not finish"))
                               (while (process-live-p proc) (accept-process-output proc 0.1))))))
                     (wire (car out)))
                (if (zerop code)
                    (should (string-search "task-done" wire))
                  (should-not (string-search "task-done" wire)))))
          (when (and proc (process-live-p proc)) (delete-process proc))
          (when-let* ((buffer (get-buffer (godoc--buffer-name query))))
            (kill-buffer buffer)))))))

(provide 'emacsvox-go-mode-tests)
;;; emacsvox-go-mode-tests.el ends here

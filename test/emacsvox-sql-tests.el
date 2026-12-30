;;; emacsvox-sql-tests.el --- SQL advice tests -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'ert)
(require 'sql)
(require 'emacsvox-test-speech)

(load
 (expand-file-name "../lisp/integrations/emacsvox-sql.el"
                   (file-name-directory (or load-file-name buffer-file-name)))
 nil nil)

(ert-deftest emacsvox-sql-advice-is-directly-registered ()
  (dolist (target '(sql-send-region sql-send-buffer))
    (let ((function (intern (format "emacsvox--advice-%s-around" target))))
      (should (commandp target))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-sql-defers-optional-sqlplus-advice ()
  (dolist (target emacsvox-sql--sqlplus-targets)
    (should-not (fboundp target))
    (should
     (fboundp (intern (format "emacsvox--advice-%s-after" target))))))

(ert-deftest emacsvox-sql-send-region-runs-once ()
  (let ((ems--interactive-fn-name 'sql-send-region) (calls 0) events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push icon events))))
      (should
       (eq 'result
           (emacsvox--advice-sql-send-region-around
            (lambda (&rest args)
              (setq calls (1+ calls))
              (should (equal args '(2 7)))
              'result)
            2 7))))
    (should (= calls 1))
    (should (equal (nreverse events) '(select-object mark-object)))))

(ert-deftest emacsvox-sql-programmatic-send-runs-once-quietly ()
  (let ((calls 0) events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (&rest args) (push args events))))
      (should
       (eq 'result
           (emacsvox--advice-sql-send-buffer-around
            (lambda () (setq calls (1+ calls)) 'result)))))
    (should (= calls 1))
    (should-not events)))

(ert-deftest emacsvox-sql-statement-motion-reads-the-final-line-once ()
  (with-temp-buffer
    (sql-mode)
    (sql-set-product 'postgres)
    (insert "SELECT 'Lime';\n-- Example\nSELECT 'Pears';\n\nSELECT 'Orange';\n")
    (goto-char (point-min))
    (search-forward "Pears")
    (overlay-put (make-overlay (- (point) 5) (point)) 'secret t)
    (dolist (example '((15 "C-M-e" 42) (30 "C-M-a" 27) (61 "C-M-e" 61)))
      (goto-char (car example))
      (set-match-data nil)
      (let ((out (emacsvox-test--command-output (key-binding (kbd (cadr example))))))
        (should (= (point) (nth 2 example)))
        (if (= (point) (car example))
            (should-not (cadr out))
          (emacsvox-test--check-live-only out "Pears")
          (should (= (length (cadr out)) 1))
          (should (string-search "large-movement" (car out))))))))

(defun emacsvox-test--sql-session (test)
  "Run TEST in a SQL source buffer with a private interpreter pipe."
  (save-window-excursion
    (with-temp-buffer
      (let ((shell (generate-new-buffer "*SQL Test*"))
            (sql-input-ring-file-name nil)
            (sql-connection nil)
            (emacsvox-speak-messages nil) process)
        (unwind-protect
            (progn
              (switch-to-buffer (current-buffer))
              (delete-other-windows)
              (sql-mode)
              (sql-set-product 'postgres)
              (setq-local sql-buffer (buffer-name shell))
              (with-current-buffer shell
                (let ((sql-interactive-product 'postgres))
                  (sql-interactive-mode))
                (setq process (make-pipe-process :name "sql-test" :buffer shell :noquery t)))
              (should (sql-buffer-live-p shell 'postgres))
              (cl-letf (((symbol-function 'sql-get-login)
                         (lambda (&rest _) (ert-fail "Unexpected login"))))
                (funcall test shell)))
          (when process (delete-process process))
          (kill-buffer shell))))))

(ert-deftest emacsvox-sql-distinguishes-displaying-and-visiting-the-shell ()
  (emacsvox-test--sql-session
   (lambda (shell)
     (let ((editor (current-buffer)) (sql-display-sqli-buffer-function t))
       (let ((out (emacsvox-test--command-output 'sql-show-sqli-buffer)))
         (should (get-buffer-window shell))
         (should (eq (window-buffer) editor))
         (should (string-search "open-object" (car out))))
       (should-not (cadr (emacsvox-test--command-output 'sql-show-sqli-buffer)))
       (let ((out (emacsvox-test--command-output 'sql-postgres)))
         (should (eq (window-buffer) shell))
         (should (string-search "SQL Test" (car out))))
       (should-not (cadr (emacsvox-test--command-output 'sql-product-interactive)))))))

(provide 'emacsvox-sql-tests)

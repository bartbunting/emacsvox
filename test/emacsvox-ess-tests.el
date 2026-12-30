;;; emacsvox-ess-tests.el --- ESS advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'emacsvox-test-speech)
(require 'package)
(package-initialize)
(dolist (feature '(ess-site ess-mode ess-inf ess-help))
  (require feature nil t))
(load (expand-file-name "../lisp/integrations/emacsvox-ess.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-ess-advice-is-current-and-direct ()
  "Current ESS targets use native advice directly."
  (dolist (entry emacsvox-ess--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp target))
      (should (advice-member-p function target))))
  (dolist (target emacsvox-ess--removed-targets)
    (should-not (fboundp target))))

(ert-deftest emacsvox-ess-function-keys-follow-the-result ()
  "Read the actual destination, selected lines and narrowing once."
  (with-temp-buffer
    (let ((ess-mode-hook nil) (ess-use-flymake nil)) (ess-r-mode))
    (insert "Pears <- function(x) {\n  x + 2\n}\n\nApple <- function() 2\n")
    (overlay-put (make-overlay 1 6) 'secret t)
    (let ((transient-mark-mode t))
      (dolist (cmd (list (key-binding (kbd "C-M-a")) 'ess-beginning-of-function))
        (goto-char 26)
        (let ((out (emacsvox-test--command-output cmd)))
          (should (= (point) 1))
          (should (string-search "/large-movement." (car out)))
          (emacsvox-test--check-live-only out "Pears"))
        (should-not (cadr (emacsvox-test--command-output cmd))))
      (goto-char 26)
      (let ((out (emacsvox-test--command-output (key-binding (kbd "C-M-e")))))
        (should (> (point) 26))
        (should (string-search "/large-movement." (car out))))
      (goto-char 26)
      (let ((out (emacsvox-test--command-output (key-binding (kbd "C-M-h")))))
        (should (= 3 (count-lines (point) (mark))))
        (should (string-search "3 lines" (car out))))
      (deactivate-mark)
      (goto-char 26)
      (let ((cmd (key-binding (kbd "C-x n d"))))
        (should (string-search "Narrowed to 3 lines"
                               (car (emacsvox-test--command-output cmd))))
        (should-not (string-search "/mark-object."
                                   (car (emacsvox-test--command-output cmd))))))))

(ert-deftest emacsvox-ess-tab-reports-the-edit-or-completion ()
  "Indent and complete through the R binding, including an unchanged line."
  (with-temp-buffer
    (let ((ess-mode-hook nil) (ess-use-flymake nil)) (ess-r-mode))
    (let ((tab-always-indent t) (ess-tab-complete-in-script nil)
          (ess-first-tab-never-complete nil) (calls 0)
          (tab (key-binding (kbd "TAB"))))
      (insert "f <- function() {\nApple + 1\n}\n")
      (goto-char 1) (forward-line 1) (end-of-line)
      (let ((out (emacsvox-test--command-output tab)))
        (should (> (current-indentation) 0))
        (should (string-search "Apple" (car out)))
        (should-not (string-search "/complete." (car out))))
      (should-not (cadr (emacsvox-test--command-output tab)))
      (erase-buffer) (insert "x <- App")
      (let ((tab-always-indent 'complete)
            (completion-at-point-functions
             (list (lambda ()
                     (cl-incf calls)
                     (list (- (point) 3) (point) '("Apple"))))))
        (let ((out (emacsvox-test--command-output tab)))
          (should (equal "x <- Apple" (buffer-string)))
          (should (string-search "Apple" (car out)))
          (should (string-search "/complete." (car out)))
          (should (= 1 calls)))))))

(ert-deftest emacsvox-ess-indent-block-requires-a-change ()
  "Do not repeat the progress report or claim another edit on a second pass."
  (dolist (cmd '(ess-indent-exp ess-indent-or-complete))
    (with-temp-buffer
      (let ((ess-mode-hook nil) (ess-use-flymake nil)) (ess-r-mode))
      (insert "f <- function() {\nx + 1\n}\n")
      (let ((transient-mark-mode t) (emacsvox-speak-messages t) (inhibit-message nil))
        (if (eq cmd 'ess-indent-exp) (goto-char 17)
          (goto-char 1) (push-mark (point-max) t t))
        (let ((wire (car (emacsvox-test--command-output cmd))))
          (should (string-search "/fill-object." wire))
          (should-not (string-match "^s$" wire (string-search "/fill-object." wire)))
          (should-not (string-search "/time." wire))
          (should-not (string-search "Indenting region" wire)))
        (should-not (cadr (emacsvox-test--command-output cmd)))))))

(ert-deftest emacsvox-ess-feedback-is-target-aware ()
  "Only the matching interactive ESS evaluator provides feedback."
  (let ((ems--interactive-fn-name 'ess-eval-buffer)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push icon events))))
      (emacsvox--advice-ess-eval-region-after)
      (emacsvox--advice-ess-eval-buffer-after))
    (should (equal events '(select-object)))))

(ert-deftest emacsvox-ess-assignment-replaces-whitespace-and-toggles ()
  "Echo only the actual edit, including a replacement that shrinks the line."
  (with-temp-buffer
    (let ((ess-mode-hook nil) (ess-use-flymake nil)) (ess-r-mode))
    (let ((ess-assign-list '(" <- ")) (last-input-event ?_) (last-command-event ?_)
          (emacsvox-word-echo nil))
      (dolist (cmd '(ess-insert-assign ess-smart-underscore))
        (dolist (emacsvox-character-echo '(nil t))
          (erase-buffer)
          (insert "Apple     ")
          (let ((out (emacsvox-test--command-output cmd)))
            (should (equal "Apple <- " (buffer-string)))
            (should (eq (and (cadr out) t) emacsvox-character-echo))
            (should-not (string-search "Apple" (car out))))
          (let ((out (emacsvox-test--command-output cmd)))
            (should (equal "Apple_" (buffer-string)))
            (should-not (string-search "Apple" (car out)))
            (when (display-graphic-p)
              (should (eq (and (cadr out) t) emacsvox-character-echo)))))))))

(ert-deftest emacsvox-ess-smart-underscore-calls-original-once ()
  "Native smart-underscore advice does not duplicate insertion."
  (with-temp-buffer
    (let ((ems--interactive-fn-name 'ess-smart-underscore)
          (ess-language "S") (emacsvox-character-echo t)
          (calls 0)
          spoken)
      (cl-letf (((symbol-function 'tts-speak)
                 (lambda (text) (setq spoken text))))
        (should
         (eq 'result
             (emacsvox--advice-ess-smart-underscore-around
              (lambda (&rest _)
                (cl-incf calls)
                (insert "__")
                'result))))
      (should (= calls 1))
      (should (equal (buffer-string) "__"))
      (should (equal spoken "__"))))))

(provide 'emacsvox-ess-tests)
;;; emacsvox-ess-tests.el ends here

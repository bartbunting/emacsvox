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

(ert-deftest emacsvox-ess-help-follows-the-window-and-protects-the-topic ()
  "Check Help in both windows and keep a discarded error page out of success feedback."
  (save-window-excursion
    (with-temp-buffer
      (let ((ess-mode-hook nil) (ess-use-flymake nil)) (ess-r-mode))
      (insert "Pears(item)\n")
      (overlay-put (make-overlay 1 6) 'secret t)
      (let* ((source (current-buffer))
             (ess-current-process-name "ESS-test")
             (title "*help[ESS-test](Pears)*")
             (ess-help-kill-bogus-buffers t) (ess-help-own-frame nil)
             (emacsvox-speak-messages t) (inhibit-message nil)
             (doc (concat "Pears(number)\n" (make-string 180 ?x))))
        (cl-letf (((symbol-function 'ess-force-buffer-current) #'ignore)
                  ((symbol-function 'ess-find-help-file) (lambda (&rest _) "Pears"))
                  ((symbol-function 'ess-process-get) #'ignore)
                  ((symbol-function 'ess--help-major-mode) #'ess-help-mode)
                  ((symbol-function 'ess--flush-help-into-current-buffer)
                   (lambda (&rest _) (insert doc) (goto-char 1))))
          (dolist (ess-help-pop-to-buffer '(nil t))
            (switch-to-buffer source) (delete-other-windows)
            (goto-char (if ess-help-pop-to-buffer 9 3))
            (let ((out (emacsvox-test--command-output 'ess-display-help-on-object))
                  (window (get-buffer-window title)) line status)
              (unwind-protect
                  (progn
                    (should (window-live-p window))
                    (should (eq ess-help-pop-to-buffer (eq window (selected-window))))
                    (should (string-search "/help." (car out)))
                    (with-selected-window window
                      (should-not (string-search "Pears" (emacsvox-aural--feedback-buffer-name)))
                      (goto-char 1)
                      (setq line (emacsvox-test--command-output 'emacsvox-speak-line)
                            status (emacsvox-test--command-output 'emacsvox-speak-mode-line))))
                ;; A live buffer reference prints its actual name until it closes.
                (when (get-buffer title) (kill-buffer title)))
              (emacsvox-test--check-live-only line "Pears")
              (emacsvox-test--check-live-only status "Pears")
              (when ess-help-pop-to-buffer
                (emacsvox-test--check-live-only out "Pears"))))
          (switch-to-buffer source) (goto-char 3)
          (setq doc "No documentation for Pears\n")
          (let ((out (emacsvox-test--command-output 'ess-display-help-on-object)))
            (should-not (get-buffer title))
            (should-not (string-search "/help." (car out)))
            (when (display-graphic-p)
              (emacsvox-test--check-live-only out "Pears"))))))))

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

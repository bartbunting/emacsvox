;;; emacsvox-dumb-jump-tests.el --- Dumb Jump advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'ert-x)
(require 'package)
(package-initialize)
(require 'dumb-jump)
(require 'emacsvox-test-speech)
(load (expand-file-name "../lisp/integrations/emacsvox-dumb-jump.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-dumb-jump-feedback-is-target-aware ()
  "Use Dumb Jump's destination hook only during an explicit jump."
  (should (memq #'emacsvox-dumb-jump--destination dumb-jump-after-jump-hook))
  (dolist (command emacsvox-dumb-jump--commands)
    (should (commandp command))
    (let ((ems--interactive-fn-name command) events)
      (cl-letf (((symbol-function 'emacsvox-icon)
                 (lambda (icon) (push icon events)))
                ((symbol-function 'emacsvox-speak-line)
                 (lambda () (push 'line events))))
        (let ((ems--interactive-fn-name 'other))
          (emacsvox-dumb-jump--destination))
        (emacsvox-dumb-jump--destination)
        (emacsvox-dumb-jump--destination))
      (should (equal (nreverse events) '(line large-movement))))))

(ert-deftest emacsvox-dumb-jump-visits-and-previews ()
  "A preview or failed lookup should leave the native message intact."
  (save-window-excursion
    (let* ((file (make-temp-file "orchard" nil ".el" ";; Orchard\n(defun Pears () 42)\n"))
           (info (list :symbol "Pears" :lang "elisp" :ctx-type "symbol"
                       :root (file-name-directory file) :results nil))
           (xref--history (xref--make-xref-history))
           (xref-history-storage #'xref-global-history)
           (dumb-jump-quiet nil)
           (emacsvox-speak-messages t))
      (unwind-protect
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (insert "Original Apples.")
            (goto-char (point-min))
            (cl-letf (((symbol-function 'dumb-jump-get-results) (lambda (&rest _) info)))
              (let ((out (emacsvox-test--command-output #'dumb-jump-go)))
                (when (display-graphic-p) (should (string-search "not found" (car out))))
                (should-not (string-search "Apples" (car out))))
              (setf (plist-get info :results)
                    (list (list :path file :context "(defun Pears () 42)"
                                :line 2 :target "Pears")))
              (let ((out (emacsvox-test--command-output #'dumb-jump-go '(4))))
                (when (display-graphic-p) (should (string-search "Pears" (car out))))
                (should-not (string-search "Apples" (car out))))
              (dolist (command '(dumb-jump-go-current-window dumb-jump-go-other-window))
                (let ((out (emacsvox-test--command-output command)))
                  (should (equal (buffer-file-name) file))
                  (should (string-search "defun" (car out))))
                (let ((back (emacsvox-test--command-output #'dumb-jump-back)))
                  (should (string-search "Apples" (car back)))))))
        (when-let* ((buffer (find-buffer-visiting file))) (kill-buffer buffer))
        (delete-file file)))))

(ert-deftest emacsvox-dumb-jump-previews-and-choices-keep-matching-marks ()
  "Check the source before trimming indentation for a preview or choice."
  (skip-unless (fboundp 'dumb-jump--format-result))
  (ert-with-temp-directory root
    (with-temp-buffer
      (let* ((buffer-file-name (expand-file-name "fruit.py" root))
             (context "    Apple Pear Plum")
             (result (list :path buffer-file-name :line 2 :context context))
             (stale (list :path buffer-file-name :line 2 :context "    Apple Lime Kiwi")))
        (insert "Start\n" context "\n")
        (goto-char (point-min))
        (search-forward "Pear")
        (let ((ov (make-overlay (- (point) 4) (point))))
          (overlay-put ov 'secret t)
          (overlay-put ov 'invisible t))
        (search-forward "Plum")
        (put-text-property (- (point) 4) (point) 'personality 'inaudible)
        (narrow-to-region 1 6)
        (goto-char 3)
        (with-temp-buffer
          (setq-local voice-lock-mode t)
          (insert (dumb-jump--format-result root result) "\n"
                  (dumb-jump--format-result root stale))
          (goto-char (point-min))
          (let ((out (emacsvox-test--command-output #'emacsvox-speak-line)))
            (emacsvox-test--check-live-only out "Pear")
            (should (string-search "Apple" (car out)))
            (should-not (string-search "Plum" (car out))))
          (forward-line 1)
          (should (string-search "Lime Kiwi"
                                 (nth 2 (emacsvox-test--command-output #'emacsvox-speak-line))))
          (when (display-graphic-p)
            (let* ((emacsvox-speak-messages t) (emacsvox-last-message nil)
                   (out (emacsvox-test--command-output
                         (lambda ()
                           (interactive)
                           (dumb-jump--show-preview (dumb-jump--format-result root result))))))
              (emacsvox-test--check-live-only out "Pear")
              (should-not (string-search "Pear" emacsvox-last-message))
              (should-not (string-search "Plum" (car out))))))
        (should (equal-including-properties (plist-get result :context) "    Apple Pear Plum"))
        (should (= (point) 3))
        (should (= (point-max) 6))))))

(provide 'emacsvox-dumb-jump-tests)
;;; emacsvox-dumb-jump-tests.el ends here

;;; emacsvox-dumb-jump-tests.el --- Dumb Jump advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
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

(provide 'emacsvox-dumb-jump-tests)
;;; emacsvox-dumb-jump-tests.el ends here

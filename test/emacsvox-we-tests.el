;;; emacsvox-we-tests.el --- Web extraction advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(mapc #'require '(url url-cookie url-history url-http))
(load (expand-file-name "../lisp/integrations/emacsvox-we.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-we-url-advice-is-current-and-direct ()
  "Current URL targets use native advice directly."
  (dolist (target emacsvox-we--url-advice-targets)
    (let ((function (intern (format "emacsvox--advice-%s-around" target))))
      (should (fboundp target))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-we-url-advice-preserves-result ()
  "URL advice calls its original once and preserves the return value."
  (let ((calls 0))
    (should
     (eq 'saved
         (emacsvox--advice-url-history-save-history-around
          (lambda (&rest _)
            (cl-incf calls)
            'saved)
          "history-file")))
    (should (= calls 1))))

(ert-deftest emacsvox-we-link-prefix-respects-the-executor ()
  "A prefix reaches a custom handler only when it accepts a second argument."
  (require 'emacsvox-eww)
  (require 'emacsvox-bookshare)
  (with-temp-buffer
    (let ((eww-mode-hook nil)
          (emacsvox-speak-messages nil)
          (tts-quiet t)
          (url "file:///example/book.xml#chapter")
          calls)
      (eww-mode)
      (let ((inhibit-read-only t)) (insert (propertize "Chapter" 'shr-url url)))
      (goto-char (point-min))
      (setq-local emacsvox-we-url-executor #'emacsvox-bookshare-url-executor)
      (cl-letf (((symbol-function 'emacsvox-bookshare-extract-and-view)
                 (lambda (target) (push (list target) calls))))
        (let ((current-prefix-arg '(4)))
          (call-interactively #'emacsvox-we-url-expand-and-execute)))
      (setq emacsvox-we-url-executor
            (lambda (target &rest args) (push (cons target args) calls)))
      (dolist (current-prefix-arg '(nil (4) -2))
        (call-interactively #'emacsvox-we-url-expand-and-execute))
      (should (equal (nreverse calls)
                     (list (list url) (list url) (list url '(4)) (list url -2)))))))

(ert-deftest emacsvox-we-count-releases-the-transform-on-success-and-error ()
  "Reading a count consumes its result, even when a count is missing."
  (dolist (text '("3" ""))
    (let ((result (generate-new-buffer " *sample count*")))
      (unwind-protect
          (progn
            (with-current-buffer result (insert text) (goto-char (point-min)))
            (cl-letf (((symbol-function 'emacsvox-xslt-url) (lambda (&rest _) result)))
              (if (string-empty-p text)
                  (should-error (emacsvox-we-count-tables "file:///test"))
                (should (= 3 (emacsvox-we-count-tables "file:///test")))))
            (should-not (buffer-live-p result)))
        (when (buffer-live-p result) (kill-buffer result))))))

(provide 'emacsvox-we-tests)
;;; emacsvox-we-tests.el ends here

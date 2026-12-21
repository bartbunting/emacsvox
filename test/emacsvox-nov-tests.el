;;; emacsvox-nov-tests.el --- Nov advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'ert-x)
(require 'emacsvox-test-speech)
(require 'package)
(package-initialize)
(require 'nov)
(load (expand-file-name "../lisp/integrations/emacsvox-nov.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-nov-advice-is-current-and-direct ()
  "Current Nov targets use native advice directly."
  (dolist (entry emacsvox-nov--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp target))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-nov-follows-the-link-destination ()
  "Start at the internal target and leave a web handoff to the browser."
  (skip-unless (libxml-available-p))
  (ert-with-temp-directory directory
    (let ((chapter (expand-file-name "one.xhtml" directory))
          (last-nonmenu-event nil)
          (emacsvox-speak-messages nil)
          (nov-variable-pitch nil) opened)
      (with-temp-file chapter
        (insert "<html><body><p>Seed</p><p id='fruit'>Pears Green Mint</p>"
                "<p><a href='#fruit'>Return</a></p></body></html>"))
      (save-window-excursion
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (setq-local major-mode 'nov-mode
                      nov-epub-version "3.0"
                      nov-documents (vector (cons 'one chapter))
                      nov-documents-index 0
                      voice-lock-mode t
                      nov-post-html-render-hook
                      (list (lambda ()
                              (save-excursion
                                (goto-char (point-min))
                                (search-forward "Green")
                                (put-text-property (match-beginning 0) (point) 'secret t)
                                (search-forward "Mint")
                                (put-text-property (match-beginning 0) (point)
                                                   'personality 'inaudible)))))
          (nov-render-document)
          (search-forward "Return")
          (backward-char)
          (let* ((out (emacsvox-test--command-output 'nov-browse-url))
                 (wire (car out)))
            (should (looking-at "Pears"))
            (should (string-search "Pears" wire))
            (should-not (string-search "Seed" wire))
            (should-not (string-search "Mint" wire))
            (should (< (string-search "open-object" wire) (string-search "Pears" wire)))
            (should-not (string-search "\ns\n" wire (string-search "open-object" wire)))
            (emacsvox-test--check-live-only out "Green"))
          (put-text-property (point) (1+ (point)) 'shr-url "https://example.invalid/")
          (cl-letf (((symbol-function 'browse-url)
                     (lambda (url &rest _) (setq opened url))))
            (let ((out (emacsvox-test--command-output 'nov-browse-url)))
              (should (equal opened "https://example.invalid/"))
              (should-not (string-search "open-object" (car out)))
              (should-not (string-search "Seed" (car out))))))))))

(ert-deftest emacsvox-nov-scroll-back-reads-the-visible-end-of-the-chapter ()
  "Delete at the start of a chapter displays the end of the previous one."
  (skip-unless (display-graphic-p))
  (skip-unless (libxml-available-p))
  (ert-with-temp-directory directory
    (let ((chapter (expand-file-name "one.xhtml" directory))
          (nov-variable-pitch nil) (emacsvox-speak-messages nil))
      (with-temp-file chapter
        (insert "<html><body><p>Beginning</p>")
        (dotimes (_ (* 2 (window-body-height))) (insert "<p>Middle</p>"))
        (insert "<p>Final words</p></body></html>"))
      (save-window-excursion
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (setq-local major-mode 'nov-mode
                      nov-epub-version "3.0"
                      nov-documents (vector (cons 'one chapter) (cons 'two chapter))
                      nov-documents-index 1)
          (insert "Next chapter")
          (goto-char (point-min))
          (redisplay t)
          (let ((wire (car (emacsvox-test--command-output 'nov-scroll-down))))
            (should (= nov-documents-index 0))
            (should (pos-visible-in-window-p (point-max)))
            (should-not (string-search "Beginning" wire))
            (should (< (string-search "scroll" wire) (string-search "Final words" wire))))
          (let ((wire (car (emacsvox-test--command-output 'nov-previous-document))))
            (should-not (string-search "open-object" wire))
            (should-not (string-search "Beginning" wire))))))))

(provide 'emacsvox-nov-tests)
;;; emacsvox-nov-tests.el ends here

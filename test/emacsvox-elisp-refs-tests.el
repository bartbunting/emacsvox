;;; emacsvox-elisp-refs-tests.el --- Elisp Refs advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'package)
(package-initialize)
(require 'ert-x)
(require 'emacsvox-test-speech)
(require 'elisp-refs)
(load (expand-file-name "../lisp/integrations/emacsvox-elisp-refs.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-elisp-refs-advice-is-current-and-direct ()
  "Current Elisp Refs targets use native advice directly."
  (dolist (target emacsvox-elisp-refs--advice-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (should (fboundp target))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-elisp-refs-feedback-is-target-aware ()
  "Only the matching interactive Elisp Refs command speaks."
  (let ((ems--interactive-fn-name 'elisp-refs-next-match)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push icon events)))
              ((symbol-function 'emacsvox-speak-line)
               (lambda () (push 'line events))))
      (emacsvox--advice-elisp-refs-prev-match-after)
      (emacsvox--advice-elisp-refs-next-match-after))
    (should (equal (nreverse events) '(select-object line)))))

(ert-deftest emacsvox-elisp-refs-displayed-lines-follow-verified-source ()
  "Carry explicit marks through unindentation, leaving stale lines alone."
  (ert-with-temp-directory dir
    (with-temp-buffer
      (let* ((file (expand-file-name "Garden.el" dir))
             (elisp-refs--highlighting-buffer nil)
             (emacsvox-speak-messages nil)
             copy)
        (insert ";; Test\n\t(list \"Apple Pear Plum\")\n  (list \"Blue\")\n")
        (write-region (point-min) (point-max) file nil 'quiet)
        (setq-local buffer-file-name file)
        (goto-char 1)
        (search-forward "Apple")
        (overlay-put (make-overlay (- (point) 5) (point)) 'invisible t)
        (search-forward "Pear")
        (overlay-put (make-overlay (- (point) 4) (point)) 'secret t)
        (search-forward "Plum")
        (put-text-property (- (point) 4) (point) 'personality 'inaudible)
        (search-forward "Blue")
        (replace-match (propertize "Grey" 'personality 'inaudible) t t)
        (narrow-to-region 1 4)
        (goto-char 2)
        (set-buffer-modified-p nil)
        (unwind-protect
            (let (rows)
              (setq copy (elisp-refs--contents-buffer file))
              (with-current-buffer copy
                (goto-char (point-min))
                (dotimes (_ 2)
                  (forward-line 1)
                  (back-to-indentation)
                  (push (elisp-refs--containing-lines copy (point) (pos-eol)) rows)))
              (with-temp-buffer
                (insert "Results\n" (mapconcat #'identity (nreverse rows) "\n") "\n")
                (goto-char (point-min))
                (elisp-refs-mode)
                (let* ((voice-lock-mode t)
                       (out (emacsvox-test--command-output #'elisp-refs-next-match)))
                  (should (string-search "Apple" (car out)))
                  (emacsvox-test--check-live-only out "Pear")
                  (should-not (string-search "Plum" (car out)))
                  (should (string-search
                           "Blue" (car (emacsvox-test--command-output
                                        #'elisp-refs-next-match)))))))
          (dolist (buffer (list copy elisp-refs--highlighting-buffer))
            (when (buffer-live-p buffer) (kill-buffer buffer))))
        (should (= 4 (point-max)))
        (should (= 2 (point)))
        (should-not (buffer-modified-p))))))

(provide 'emacsvox-elisp-refs-tests)
;;; emacsvox-elisp-refs-tests.el ends here

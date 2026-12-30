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
    (should (commandp target))
    (should (advice-member-p 'emacsvox target))))

(ert-deftest emacsvox-elisp-refs-feedback-is-target-aware ()
  "Only the matching interactive Elisp Refs command speaks."
  (with-temp-buffer
    (insert "Results\n" (propertize "Example" 'elisp-refs-start-pos 10) "\n")
    (goto-char 1)
    (let ((ems--interactive-fn-name 'elisp-refs-prev-match))
      (cl-letf (((symbol-function 'emacsvox-speak--present-physical-line)
                 (lambda (&rest _) (ert-fail "Nested movement spoke"))))
        (elisp-refs-next-match))
      (should (= (line-number-at-pos) 2))
      (should (eq ems--interactive-fn-name 'elisp-refs-prev-match)))))

(ert-deftest emacsvox-elisp-refs-visits-the-requested-line ()
  "Read a source line once in either window, skipping stale positions."
  (save-window-excursion
    (let* ((file (make-temp-file "refs" nil ".el"
                                 ";; Test\n\t(list\n\t \"Pear\")\n(list \"Grey\")\n(list \"Orange\")\n"))
           (source (find-file-noselect file))
           (copy (elisp-refs--contents-buffer file))
           (elisp-refs--highlighting-buffer nil)
           (emacsvox-speak-messages nil)
           (emacsvox-show-point nil))
      (unwind-protect
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (let ((results (current-buffer)))
              (with-current-buffer source
                (goto-char (point-min))
                (search-forward "Pear")
                (overlay-put (make-overlay (- (point) 4) (point)) 'secret t))
              (insert "Results\n"
                      (with-current-buffer copy
                        (goto-char (point-min))
                        (forward-line 1)
                        (back-to-indentation)
                        (elisp-refs--containing-lines copy (point) (pos-eol 2)))
                      "\n")
              (goto-char 1)
              (elisp-refs-mode)
              (let ((wire (car (emacsvox-test--command-output #'elisp-refs-next-match))))
                (should (< (string-search "/select-object." wire) (string-search "list" wire)))
                (should-not (string-match "^s$" wire (string-search "/select-object." wire))))
              (forward-line 1)
              (dolist (case '(valid narrowed shortened))
                (with-current-buffer source
                  (widen)
                  (goto-char (point-min))
                  (pcase case
                    ('narrowed (narrow-to-region (pos-bol 4) (point-max)))
                    ('shortened (delete-region (point-min) (pos-bol 4)))))
                (dolist (command '(elisp-refs-visit-match-other-window elisp-refs-visit-match))
                  (switch-to-buffer results)
                  (delete-other-windows)
                  (let ((window (selected-window))
                        (out (emacsvox-test--command-output command)))
                    (should (eq source (window-buffer)))
                    (should (eq (eq window (selected-window)) (eq command 'elisp-refs-visit-match)))
                    (if (eq case 'valid)
                        (progn
                          (should (= (line-number-at-pos) 3))
                          (emacsvox-test--check-live-only out "Pear")
                          (should (string-search "/select-object." (car out)))
                          (should (= 1 (length (cadr out)))))
                      (should-not (cadr out))))))))
        (with-current-buffer source (set-buffer-modified-p nil))
        (dolist (buf (list source copy elisp-refs--highlighting-buffer))
          (when (buffer-live-p buf) (kill-buffer buf)))
        (delete-file file)))))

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

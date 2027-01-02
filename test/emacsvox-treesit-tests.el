;;; emacsvox-treesit-tests.el --- Treesit advice tests -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'ert)
(require 'treesit)
(require 'emacsvox-test-speech)
(load
 (expand-file-name "../lisp/integrations/emacsvox-treesit.el"
                   (file-name-directory (or load-file-name buffer-file-name)))
 nil nil)

(ert-deftest emacsvox-treesit-advice-is-directly-registered ()
  (dolist
      (target
       '(treesit-end-of-defun
         treesit-beginning-of-defun
         treesit-forward-sexp))
    (should (commandp target))
    (should (advice-member-p 'emacsvox target))))

(ert-deftest emacsvox-treesit-feedback-is-target-aware ()
  "Read an interactive movement once and keep a repeated boundary quiet."
  (with-temp-buffer
    (insert "First " (propertize "Pear" 'secret t) "\nSecond")
    (let ((emacsvox-speak-messages nil)
          (treesit-defun-skipper nil))
      (cl-letf (((symbol-function 'treesit-beginning-of-thing)
                 (lambda (&rest _) (goto-char (point-min)) t)))
        (let* ((out (emacsvox-test--command-output #'treesit-beginning-of-defun))
               (wire (car out)))
          (should (bobp))
          (emacsvox-test--check-live-only out "Pear")
          (should (< (string-search "/large-movement." wire) (string-search "Pear" wire)))
          (should (length= (nth 1 out) 1)))
        (should-not (nth 1 (emacsvox-test--command-output #'treesit-beginning-of-defun)))
        (goto-char (point-max))
        (should-not (nth 1 (emacsvox-test--command-output
                            (lambda () (interactive) (treesit-beginning-of-defun 1)))))
        (should (bobp))))))

(ert-deftest emacsvox-treesit-inspect-reads-fresh-node-as-text ()
  "Read the node immediately on entry and treat a percent sign literally."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert "x % 4")
      (goto-char (point-min))
      (let ((emacsvox-speak-messages t)
            (emacsvox-last-message nil)
            (mode-line-misc-info nil))
        (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t))
                  ((symbol-function 'treesit-inspect-node-at-point)
                   (lambda (&optional _arg)
                     (setq treesit--inspect-name
                           (if (bobp) "identifier" "operator %%")))))
          (should (string-search "identifier"
                                 (car (emacsvox-test--command-output #'emacsvox-treesit-inspect))))
          (should treesit-inspect-mode)
          (forward-char 2)
          (let ((out (emacsvox-test--command-output #'emacsvox-treesit-inspect)))
            (should (string-search "operator" (car out)))
            (should (equal "operator %" (current-message)))
            (should-not (string-search "identifier" (car out)))))))))

(ert-deftest emacsvox-treesit-anonymous-node-keeps-named-voice ()
  "The explorer marks anonymous syntax nodes with an overlay."
  (with-temp-buffer
    (insert "break")
    (overlay-put (make-overlay (point-min) (point-max))
                 'face 'treesit-explorer-anonymous-node)
    (let* ((voice-lock-mode t)
           (text (emacsvox-aural-prepare-text
                  (emacsvox-aural-source-substring (point-min) (point-max))))
           (plan (get-text-property 0 emacsvox-aural-concrete-plan-property text))
           (request (car (emacsvox-aural--build-structured-timeline
                          1 2 (list (list plan "break" nil))))))
      (should (equal (plist-get (aref (plist-get request :spans) 0) :logical_voice_id)
                     "smoothen")))))

(provide 'emacsvox-treesit-tests)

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
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (should (commandp target))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-treesit-feedback-is-target-aware ()
  (let ((ems--interactive-fn-name 'treesit-beginning-of-defun) events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push icon events)))
              ((symbol-function 'emacsvox-speak-line)
               (lambda () (push 'line events))))
      (emacsvox--advice-treesit-end-of-defun-after)
      (emacsvox--advice-treesit-beginning-of-defun-after)
      (emacsvox--advice-treesit-forward-sexp-after))
    (should
     (equal (nreverse events) '(large-movement line)))))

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

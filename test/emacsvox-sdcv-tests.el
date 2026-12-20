;;; emacsvox-sdcv-tests.el --- SDCV advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'ert-x)
(require 'cl-lib)
(require 'package)
(package-initialize)
(require 'sdcv)
(cl-letf (((symbol-function 'shell-command-to-string)
           (lambda (&rest _) "[]")))
  (load (expand-file-name "../lisp/integrations/emacsvox-sdcv.el"
                          (file-name-directory
                           (or load-file-name buffer-file-name)))
        nil nil))

(ert-deftest emacsvox-sdcv-advice-is-current-and-direct ()
  "Current SDCV targets use native advice directly."
  (dolist (entry emacsvox-sdcv--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp target))
      (should (advice-member-p function target))))
  (should
   (advice-member-p
    #'emacsvox--advice-sdcv-quit-after
    'sdcv-quit)))

(ert-deftest emacsvox-sdcv-quit-feedback-is-target-aware ()
  "SDCV quit feedback is limited to its interactive command."
  (let (events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push icon events)))
              ((symbol-function 'emacsvox-speak-mode-line)
               (lambda () (push 'mode-line events))))
      (let ((ems--interactive-fn-name 'other-command))
        (emacsvox--advice-sdcv-quit-after))
      (should-not events)
      (let ((ems--interactive-fn-name 'sdcv-quit))
        (emacsvox--advice-sdcv-quit-after))
      (should (equal (nreverse events) '(close-object mode-line))))))

(defun emacsvox-test--sdcv-with-result (test)
  "Run TEST with an isolated SDCV result buffer and no audio."
  (require 'emacsvox-test-speech)
  (let* ((sdcv-buffer-name (generate-new-buffer-name "*SDCV test*"))
         (sdcv-current-translate-object nil)
         (sdcv-previous-window-configuration nil)
         (sdcv-word-pronounce nil)
         (sdcv-popup-function #'ignore)
         (sdcv-dictionary-complete-list nil)
         (sdcv-dictionary-simple-list nil))
    (unwind-protect
        (save-window-excursion
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (insert "Pear")
            (goto-char 1)
            (funcall test)))
      (when-let* ((result (get-buffer sdcv-buffer-name)))
        (when-let* ((proc (get-buffer-process result))) (delete-process proc))
        (kill-buffer result)))))

(ert-deftest emacsvox-sdcv-graphical-query-belongs-to-its-own-lookup ()
  "Finish a search after a different popup and read the real result."
  (skip-unless (and (display-graphic-p) (executable-find "sh")))
  (dolist (kind '(word selection overlay fold))
    (ert-info ((symbol-name kind))
      (emacsvox-test--sdcv-with-result
       (lambda ()
         (pcase kind
           ('overlay (overlay-put (make-overlay 1 5) 'secret t))
           ('fold (put-text-property 1 5 'invisible t))
           (_ (put-text-property 1 5 'secret t)))
         (when (memq kind '(selection overlay))
           (set-mark 5)
           (activate-mark))
         (let ((start (symbol-function 'start-process))
               (emacsvox-last-message nil) (emacsvox-speak-messages t)
               (inhibit-message nil) proc query search review)
           (cl-letf (((symbol-function 'start-process)
                      (lambda (name buffer program &rest args)
                        (should (equal program "sdcv"))
                        (setq query (car (last args))
                              proc (funcall start name buffer "sh" "-c"
                                            "printf 'Found 1 item\\n-->Fruit\\n-->Pear\\n\\nPearly green\\n'"))))
                     ((symbol-function 'shell-command-to-string)
                      (lambda (_) "Found 1 item\n-->Other\n-->Plum\n")))
             (with-current-buffer (get-buffer-create sdcv-buffer-name)
               (sdcv-mode)
               (setq-local emacsvox-speak-messages t))
             (setq search
                   (emacsvox-test--command-output
                    (lambda ()
                      (interactive)
                      (call-interactively #'sdcv-search-pointer)
                      (should (processp proc))
                      (sdcv-search-simple "Plum")
                      (with-timeout (5 (ert-fail "Lookup timed out"))
                        ;; A process can exit before its sentinel has run.
                        (while (not (with-current-buffer sdcv-buffer-name buffer-read-only))
                          (accept-process-output nil 0.05)))))))
           (should (equal query "Pear"))
           (should (equal (buffer-name (window-buffer)) sdcv-buffer-name))
           (set-buffer (window-buffer))
           (goto-char (point-min))
           (forward-line)
           (should (looking-at "-->Pear"))
           (setq review (emacsvox-test--command-output #'emacsvox-speak-line))
           (should-not (string-search "Plum" (car search)))
           (dolist (out (list search review))
             (if (eq kind 'fold)
                 (should (string-search "Pear" (car out)))
               (should (string-search "hidden password" (car out)))
               (dolist (part (list (car out) (nth 2 out) (nth 3 out)))
                 (should-not (string-search "Pear" part)))))
           (forward-line 2)
           (should (string-search
                    "Pearly green"
                    (car (emacsvox-test--command-output #'emacsvox-speak-line))))))))))

(ert-deftest emacsvox-sdcv-popup-preserves-marked-spans ()
  "A visible result keeps just the masks and explicit voices of the query."
  (emacsvox-test--sdcv-with-result
   (lambda ()
     (goto-char (point-max))
     (insert " " (propertize "Orchard" 'personality 'inaudible)
             " " (propertize "Guide" 'personality 'voice-animate))
     (overlay-put (make-overlay 1 5) 'secret t)
     (set-mark 1)
     (activate-mark)
     (let* (result
            (sdcv-popup-function (lambda (s) (setq result s))))
       (cl-letf (((symbol-function 'shell-command-to-string)
                  (lambda (_) "Found one\n-->Fruit\n-->Pear Orchard Guide\n")))
         (emacsvox-test--command-output #'sdcv-search-pointer+))
       (should (equal result "-->Fruit\n-->Pear Orchard Guide\n"))
       (with-temp-buffer
         (insert result)
         (goto-char 1)
         (forward-line)
         (setq-local voice-lock-mode t)
         (should (eq 'voice-animate (get-text-property (string-match "Guide" result)
                                                        'personality result)))
         (let ((out (emacsvox-test--command-output #'emacsvox-speak-line)))
           (should (string-search "Guide" (car out)))
           (should (string-search "hidden password" (car out)))
           (should-not (string-search "Orchard" (car out)))
           (dolist (part (list (car out) (nth 2 out) (nth 3 out)))
             (should-not (string-search "Pear" part)))))))))

(provide 'emacsvox-sdcv-tests)
;;; emacsvox-sdcv-tests.el ends here

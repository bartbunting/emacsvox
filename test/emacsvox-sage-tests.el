;;; emacsvox-sage-tests.el --- Sage advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'package)
(require 'emacsvox-preamble)
(package-initialize)
(mapc #'require '(sage-shell-mode sage-shell-blocks))

(defvar emacsvox-test--sage-load-icons nil
  "Auditory icons attempted while loading the Sage integration.")

(let (load-icons)
  (cl-letf
      (((symbol-function 'emacsvox-icon)
        (lambda (icon)
          (push icon load-icons))))
    (load
     (expand-file-name
      "../lisp/integrations/emacsvox-sage.el"
      (file-name-directory (or load-file-name buffer-file-name)))
     nil nil))
  (setq
   emacsvox-test--sage-load-icons
   (nreverse load-icons)))

(ert-deftest emacsvox-sage-load-is-audio-hermetic ()
  "Loading the Sage integration does not produce user feedback."
  (should-not emacsvox-test--sage-load-icons))

(ert-deftest emacsvox-sage-advice-is-current-and-direct ()
  "Current Sage targets use native advice directly."
  (dolist (entry emacsvox-sage--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp target))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-sage-delete-calls-original-once ()
  "Sage deletion advice preserves feedback order and calls once."
  (with-temp-buffer
    (insert "xy")
    (goto-char (point-min))
    (let ((ems--interactive-fn-name 'sage-shell:delchar-or-maybe-eof)
          (calls 0)
          events)
      (cl-letf
          (((symbol-function 'emacsvox-speak-edit-operation)
            (lambda (operation)
              (push (list 'edit operation) events)))
           ((symbol-function 'emacsvox-speak-char)
            (lambda (&rest _) (push 'character events))))
        (should
         (eq 'deleted
             (emacsvox--advice-sage-shell:delchar-or-maybe-eof-around
              (lambda (argument)
                (cl-incf calls)
                (push (list 'original argument) events)
                'deleted)
              1)))
        (should (= calls 1))
        (should
         (equal
          (nreverse events)
          '((edit deletion) character (original 1))))))))

(ert-deftest emacsvox-sage-delete-keeps-eof-free-of-edit-feedback ()
  "The Sage EOF branch reports EOF without presenting a deletion."
  (with-temp-buffer
    (insert "xy")
    (goto-char (point-max))
    (let ((ems--interactive-fn-name 'sage-shell:delchar-or-maybe-eof)
          (calls 0)
          events)
      (cl-letf
          (((symbol-function 'message)
            (lambda (format-string &rest arguments)
              (push
               (list 'message
                     (apply #'format format-string arguments))
               events)))
           ((symbol-function 'emacsvox-speak-edit-operation)
            (lambda (operation)
              (push (list 'edit operation) events)))
           ((symbol-function 'emacsvox-speak-char)
            (lambda (&rest _) (push 'character events))))
        (should
         (eq
          (emacsvox--advice-sage-shell:delchar-or-maybe-eof-around
           (lambda (&rest arguments)
             (cl-incf calls)
             (push (cons 'original arguments) events)
             'eof)
           nil)
          'eof)))
      (should (= calls 1))
      (should
       (equal
        (nreverse events)
        '((message "Sending EOF to comint process")
          (original nil)))))))

(ert-deftest emacsvox-sage-copy-reports-the-process-output ()
  "Check a real Sage copy from a synthetic process with and without a prefix."
  (require 'emacsvox-test-speech)
  (with-temp-buffer
    (comint-mode)
    (insert "sage: print()\n")
    (setq-local comint-last-input-end (copy-marker (point)))
    (insert "First Reed Last\nsage: ")
    (let* ((process (make-pipe-process :name "sage-test" :buffer (current-buffer)
                                       :noquery t))
           (sage-shell:process-buffer (current-buffer))
           (sage-shell:use-prompt-toolkit nil)
           (command 'sage-shell:copy-previous-output-to-kill-ring)
           (expected "First Reed Last"))
      (unwind-protect
          (progn
            (set-marker (process-mark process) (point))
            (let ((wire (car (emacsvox-test--check-copy 'sage command expected 2))))
              (should (string-search "q {First Reed Last " wire)))
            (emacsvox-test--check-copy 'sage command nil)
            (goto-char (point-min))
            (search-forward "Reed")
            (overlay-put (make-overlay (- (point) 4) (point)) 'secret ?*)
            ;; An editor buffer can ask to copy output from a separate shell.
            (with-temp-buffer
              (let ((out (emacsvox-test--check-copy 'sage command expected)))
                (should (string-search "First" (car out)))
                (should (string-search "Last" (car out)))
                (dolist (text (cons (car out) (cddr out)))
                  (should-not (string-search "Reed" text)))))
            (let ((sage-shell:process-buffer nil) (kill-ring (list "Older"))
                  (interprogram-paste-function (lambda () (ert-fail "Clipboard read"))))
              (should-not (cadr (emacsvox-test--command-output command)))
              (should (equal kill-ring '("Older")))))
        (delete-process process)))))

(provide 'emacsvox-sage-tests)
;;; emacsvox-sage-tests.el ends here

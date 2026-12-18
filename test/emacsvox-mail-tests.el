;;; emacsvox-mail-tests.el --- Mail advice migration tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Focused coverage for the native Mail advice in emacsvox-advice.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'emacsvox-speak)

(let ((module
       (expand-file-name
        "../lisp/core/emacsvox-advice.el"
        (file-name-directory (or load-file-name buffer-file-name)))))
  ;; Exercise the source under test even when a compiled core module exists.
  (load module nil nil))

;; Define the advised autoloads after registration.  This is the path that
;; produced `ad-handle-definition' warnings with the legacy advice.
(require 'sendmail)

(defconst emacsvox-test--mail-compose-targets
  '(mail mail-other-window mail-other-frame)
  "Mail composition commands converted to shared native advice.")

(defconst emacsvox-test--mail-field-targets
  '(mail-text mail-subject mail-cc mail-bcc
    mail-to mail-reply-to mail-fcc)
  "Mail field commands converted to per-target native advice.")

(defconst emacsvox-test--mail-action-targets
  '(mail-signature mail-send-and-exit expand-mail-aliases)
  "Mail actions converted to per-target native advice.")

(defun emacsvox-test--mail-field-advice-function (target)
  "Return the native Emacsvox Mail advice function for TARGET."
  (intern (format "emacsvox--advice-%s-after" target)))

(ert-deftest emacsvox-mail-converted-advice-is-directly-registered ()
  "Every converted Mail advice uses native advice directly."
  (should (advice-member-p #'emacsvox--advice-compose-mail-around 'compose-mail))
  (dolist (target emacsvox-test--mail-compose-targets)
    (should
     (advice-member-p #'emacsvox--mail-compose-around target)))
  (dolist (target emacsvox-test--mail-field-targets)
    (let ((function (emacsvox-test--mail-field-advice-function target)))
      (should (fboundp function))
      (should (advice-member-p function target))))
  (dolist (target emacsvox-test--mail-action-targets)
    (let ((function (emacsvox-test--mail-field-advice-function target)))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-mail-draft-opening ()
  "The outer command reads the actual field with a single opening sound."
  (require 'emacsvox-test-speech)
  (skip-when (get-buffer "*mail*"))
  (dolist (command '(compose-mail mail mail-other-window programmatic subject))
    (ert-info ((symbol-name command))
      (save-window-excursion
        (let ((mail-user-agent 'sendmail-user-agent)
              (user-mail-address "reader@example.invalid")
              (user-full-name "Test Reader")
              (auto-save-default nil)
              (mail-setup-hook (and (eq command 'subject) (list #'mail-subject)))
              (mail-signature nil) (mail-default-headers nil)
              (emacsvox-speak-messages nil))
          (unwind-protect
              (pcase-let ((`(,wire (,plan) . ,_)
                           (emacsvox-test--command-output
                            (pcase command
                              ('programmatic (lambda () (interactive) (mail)))
                              ('subject 'mail)
                              (_ command)))))
                (should (eq major-mode 'mail-mode))
                (let ((field (if (eq command 'subject) "Subject:" "To:")))
                  (should (looking-back (concat "^" field " *") (line-beginning-position)))
                  (should (string-search field wire (string-search "open-object" wire))))
                (should-not (string-search "From:" wire))
                (should (= 1 (cl-count-if
                              (lambda (line) (string-match-p "/open-object\\.ogg" line))
                              (split-string wire "\n"))))
                (let ((facts (emacsvox-aural-concrete-plan-facts plan)))
                  (should (eq (plist-get facts :mail-view-kind) 'compose))
                  (should (equal (plist-get facts :events) '(mail-view-opened)))))
            (when-let* ((draft (get-buffer "*mail*")))
              (with-current-buffer draft
                (set-buffer-modified-p nil)
                (kill-buffer draft)))))))))

(ert-deftest emacsvox-mail-field-advice-preserves-interactive-check ()
  "Field feedback occurs once interactively and not programmatically."
  (let ((function
         (emacsvox-test--mail-field-advice-function 'mail-subject))
        events)
    (cl-letf (((symbol-function 'emacsvox-speak-line)
               (lambda () (push 'speak-line events))))
      (let ((ems--interactive-fn-name nil))
        (funcall function))
      (let ((ems--interactive-fn-name 'mail-subject))
        (funcall function)
        (funcall function)))
    (should (equal events '(speak-line)))))

(ert-deftest emacsvox-mail-signature-feedback-is-target-aware ()
  "Only interactive signature insertion reports that the message was signed."
  (let ((ems--interactive-fn-name 'mail-signature)
        events)
    (cl-letf (((symbol-function 'message)
               (lambda (text) (push (list 'message text) events))))
      (emacsvox--advice-mail-send-and-exit-after)
      (emacsvox--advice-mail-signature-after))
    (should
     (equal events '((message "Signed your message"))))))

(ert-deftest emacsvox-mail-send-feedback-preserves-order ()
  "Sending mail cues closure before speaking the resulting mode line."
  (let ((ems--interactive-fn-name 'mail-send-and-exit)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'emacsvox-speak-mode-line)
               (lambda () (push 'speak-mode-line events))))
      (emacsvox--advice-mail-send-and-exit-after))
    (should
     (equal
      (nreverse events)
      '((icon close-object) speak-mode-line)))))

(ert-deftest emacsvox-expand-mail-aliases-speaks-expanded-address ()
  "Interactive alias expansion reports the address before its selection cue."
  (with-temp-buffer
    (insert "To: person@example.com")
    (let ((ems--interactive-fn-name 'expand-mail-aliases)
          events)
      (cl-letf (((symbol-function 'message)
                 (lambda (format-string &rest arguments)
                   (push
                    (list 'message
                          (apply #'format format-string arguments))
                    events)))
                ((symbol-function 'emacsvox-icon)
                 (lambda (icon) (push (list 'icon icon) events))))
        (emacsvox--advice-expand-mail-aliases-after))
      (should
       (equal
        (nreverse events)
        '((message " person@example.com")
          (icon select-object)))))))

(provide 'emacsvox-mail-tests)
;;; emacsvox-mail-tests.el ends here

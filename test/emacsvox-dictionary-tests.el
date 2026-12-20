;;; emacsvox-dictionary-tests.el --- Dictionary advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated Dictionary advice.

;;; Code:

(require 'ert)
(require 'ert-x)
(require 'cl-lib)
(require 'dictionary)

(let ((module
       (expand-file-name
        "../lisp/integrations/emacsvox-dictionary.el"
        (file-name-directory (or load-file-name buffer-file-name)))))
  ;; Exercise source even when a compiled integration module exists.
  (load module nil nil))

(defconst emacsvox-test--dictionary-after-targets
  '(dictionary
    dictionary-select-dictionary
    dictionary-select-strategy
    dictionary-search
    dictionary-lookup-definition
    dictionary-match-words
    dictionary-previous)
  "Current Emacs 31 Dictionary targets using direct after advice.")

(ert-deftest emacsvox-dictionary-advice-is-directly-registered ()
  "Dictionary advice is attached directly to current Emacs 31 targets."
  (dolist (target emacsvox-test--dictionary-after-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (should (fboundp target))
      (should (fboundp function))
      (should (advice-member-p function target))))
  (should (advice-member-p #'emacsvox--advice-dictionary-close-around 'dictionary-close))
  (should-not (fboundp 'dictionary-prev-link))
  (should-not (fboundp 'dictionary-next-link))
  (should
   (eq (lookup-key dictionary-mode-map "n") 'forward-button))
  (should
   (eq (lookup-key dictionary-mode-map "p") 'backward-button)))

(ert-deftest emacsvox-dictionary-selection-feedback-is-target-aware ()
  "Only the matching Dictionary selection command produces feedback."
  (let ((ems--interactive-fn-name 'dictionary-select-strategy)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'message)
               (lambda (format-string &rest arguments)
                 (push (apply #'format format-string arguments) events))))
      (emacsvox--advice-dictionary-select-dictionary-after)
      (emacsvox--advice-dictionary-select-strategy-after))
    (should
     (equal
      (nreverse events)
      '((icon select-object) "Selected strategy")))))

(ert-deftest emacsvox-dictionary-search-feedback-is-target-aware ()
  "Only the matching Dictionary search operation cues and speaks."
  (let ((ems--interactive-fn-name 'dictionary-lookup-definition)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'emacsvox-speak-line)
               (lambda () (push 'line events))))
      (emacsvox--advice-dictionary-search-after "word")
      (emacsvox--advice-dictionary-lookup-definition-after))
    (should
     (equal
      (nreverse events)
      '((icon search-hit) line)))))

(ert-deftest emacsvox-dictionary-graphical-close-follows-the-restored-window ()
  "Read the restored draft after Dictionary's recursive close hook."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (with-temp-buffer
      (rename-buffer "Orchard" t)
      (switch-to-buffer (current-buffer))
      (setq-local header-line-format "Fruit harvest")
      (let ((draft (current-buffer))
            (dictionary-use-single-buffer nil)
            (dictionary-connection nil)
            (emacsvox-speak-messages nil)
            result)
        (cl-letf (((symbol-function 'dictionary-check-connection) #'ignore)
                  ((symbol-function 'dictionary-connection-close) #'ignore))
          (unwind-protect
              (progn
                (should-not (cadr (emacsvox-test--command-output #'dictionary-close)))
                (let* ((out (emacsvox-test--command-output #'dictionary))
                       (wire (car out)))
                  (setq result (current-buffer))
                  (should (derived-mode-p 'dictionary-mode))
                  (should (string-search "Dictionary" wire))
                  (should (string-search "/open-object." wire))
                  (should-not (string-match-p "^s$" wire (string-search "/open-object." wire))))
                (let* ((out (emacsvox-test--command-output (key-binding (kbd "q"))))
                       (wire (car out)))
                  (should-not (buffer-live-p result))
                  (should (eq draft (window-buffer)))
                  (should (string-search "/close-object." wire))
                  (should (string-search "Orchard" wire))
                  (should (string-search "Fruit harvest" wire))
                  (should-not (string-search "Dictionary" wire))
                  (should-not (string-match-p "^s$" wire (string-search "/close-object." wire)))
                  (should (cl-every
                           (lambda (plan)
                             (eq 'dictionary
                                 (plist-get (emacsvox-aural-concrete-plan-context plan) :module)))
                           (cadr out)))))
            (when (buffer-live-p result) (kill-buffer result))))))))

(provide 'emacsvox-dictionary-tests)
;;; emacsvox-dictionary-tests.el ends here

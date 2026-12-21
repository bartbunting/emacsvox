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

(defun emacsvox-test--with-dictionary (action)
  "Run ACTION with Dictionary's own commands and a local reply reader."
  (require 'emacsvox-test-speech)
  (let ((dictionary-use-single-buffer nil)
        (dictionary-default-dictionary "*")
        (dictionary-default-strategy ".")
        (dictionary-connection nil)
        (emacsvox-speak-messages nil)
        replies result)
    (save-window-excursion
      (cl-letf (((symbol-function 'dictionary-check-connection) #'ignore)
                ((symbol-function 'dictionary-connection-close) #'ignore)
                ((symbol-function 'dictionary-send-command) #'ignore)
                ((symbol-function 'dictionary-read-reply)
                 (lambda () (or (pop replies) (ert-fail "Missing reply"))))
                ((symbol-function 'dictionary-read-answer)
                 (lambda () (or (pop replies) (ert-fail "Missing answer")))))
        (unwind-protect
            (progn
              (dictionary)
              (setq result (current-buffer))
              (funcall action
                       (lambda (key &rest lines)
                         (setq replies lines)
                         (prog1
                             (emacsvox-test--command-output
                              (if (stringp key) (key-binding (kbd key)) key))
                           (should-not replies)))))
          (when (buffer-live-p result) (kill-buffer result)))))))

(ert-deftest emacsvox-dictionary-choosers-have-not-made-a-selection ()
  "Use D and M to open the lists and Return to make the actual choices."
  (emacsvox-test--with-dictionary
   (lambda (run)
     (pcase-dolist
         (`(,key ,setting ,before ,after ,question ,find ,code ,answer)
          '(("D" dictionary-default-dictionary "*" "fruit" "default dictionary" "Orchard"
             "110 1 database" "fruit \"Orchard trees\"")
            ("M" dictionary-default-strategy "." "prefix" "search strategy" "Match"
             "111 1 strategy" "prefix \"Match prefixes\"")))
       (let* ((emacsvox-speak-messages (equal key "M"))
              (out (funcall run key code answer))
              (plan (car (last (cadr out)))))
         (should (equal before (symbol-value setting)))
         (should (string-search question (car out)))
         (should-not (string-search "Selected" (car out)))
         (should (string-search "/select-object." (car out)))
         (should (eq 'dictionary
                     (plist-get (emacsvox-aural-concrete-plan-context plan) :module)))
         (should (eq 'heading
                     (plist-get (emacsvox-aural-concrete-plan-facts plan) :role)))
         (should (memq 'focus-entered
                       (plist-get (emacsvox-aural-concrete-plan-facts plan) :events)))
         (should (emacsvox-aural-concrete-plan-object-id plan))
         (search-forward find)
         (let* ((out (funcall run "RET"))
                (wire (car out)))
           (should (equal after (symbol-value setting)))
           (should (string-search find wire))
           (should (= 1 (cl-count-if
                         (lambda (line) (string-search "/button." line))
                         (split-string wire "\n"))))
           (should-not (string-search "has been selected" wire))))))))

(ert-deftest emacsvox-dictionary-special-choices-have-names ()
  "Speak readable names for punctuation-only identifiers."
  (emacsvox-test--with-dictionary
   (lambda (run)
     (pcase-dolist
         (`(,key ,setting ,after ,name ,code ,answer)
          '(("D" dictionary-default-dictionary "!" "first matching dictionary"
             "110 1 database" "fruit \"Orchard trees\"")
            ("D" dictionary-default-dictionary "*" "All dictionaries"
             "110 1 database" "fruit \"Orchard trees\"")
            ("M" dictionary-default-strategy "." "servers default"
             "111 1 strategy" "prefix \"Match prefixes\"")))
       (funcall run key code answer)
       (search-forward name)
       (backward-char)
       (let ((wire (car (funcall run "RET"))))
         (should (equal after (symbol-value setting)))
         (should (string-search name wire))
         (should (string-search "/button." wire)))))))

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

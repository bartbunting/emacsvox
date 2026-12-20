;;; emacsvox-yasnippet-tests.el --- Yasnippet advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'emacsvox-test-speech)
(require 'package)
(package-initialize)
(require 'yasnippet)
(load (expand-file-name "../lisp/integrations/emacsvox-yasnippet.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-yasnippet-advice-is-current-and-direct ()
  "Every Yasnippet target exists and uses native advice directly."
  (dolist (target emacsvox-yasnippet--advice-targets)
    (let ((function (intern (format "emacsvox--advice-%s-around" target))))
      (should (fboundp target))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-yasnippet-insert-feedback-is-target-aware ()
  "Only interactive insertion gives a selection and destination."
  (let ((yas--tables (make-hash-table)) (yas--menu-table (make-hash-table))
        (yas--direct-keymaps nil) (yas-snippet-dirs nil) (yas-use-menu nil))
    (yas-define-snippets 'text-mode '(("veg" "Name: ${1:Carrot}" "Vegetables")))
    (dolist (direct '(t nil))
      (with-temp-buffer
        (text-mode)
        (yas-minor-mode 1)
        (let* ((command (if direct 'yas-insert-snippet
                          (lambda () (interactive) (yas-insert-snippet))))
               (wire (car (emacsvox-test--command-output command))))
          (should (equal (buffer-substring (pos-bol) (pos-eol)) "Name: Carrot"))
          (if direct
              (progn
                (should (string-search "/select-object." wire))
                (should (string-search "Carrot" wire)))
            (should-not (string-search "/select-object." wire))))))))

(ert-deftest emacsvox-yasnippet-move-speaks-one-destination ()
  "Check the actual Tab bindings, field voice and final exit."
  (let ((yas--tables (make-hash-table)) (yas--menu-table (make-hash-table))
        (yas--direct-keymaps nil) (yas-snippet-dirs nil)
        (yas-triggers-in-field nil) (yas-use-menu nil)
        (emacsvox-aural-presentation-history-limit 6))
    (yas-define-snippets
     'text-mode '(("veg" "Name: ${1:Carrot}\nType: ${2:Orange}\nDone $0" "Vegetables")))
    (with-temp-buffer
      (text-mode)
      (setq-local voice-lock-mode t)
      (yas-minor-mode 1)
      (insert "veg")
      (dolist (step '(("TAB" "Carrot" state-change)
                      ("TAB" "Orange" navigation)
                      ("<backtab>" "Carrot" navigation)
                      ("TAB" "Orange" navigation)
                      ("TAB" "Done" navigation)))
        (pcase-let* ((`(,key ,word ,occasion) step)
                     (command (key-binding (kbd key)))
                     (out (emacsvox-test--command-output command))
                     (plans (cadr out)) (plan (car plans))
                     (facts (emacsvox-aural-concrete-plan-facts plan)))
          (ert-info ((format "%s to %s" command word))
            (should (looking-at-p (if (equal "Done" word) "$" word)))
            (should (string-search word (car out)))
            (should (= 2 (length (split-string (car out) "/select-object\\."))))
            (should (= 1 (length plans)))
            (should (eq 'yasnippet
                        (plist-get (emacsvox-aural-concrete-plan-context plan) :module)))
            (should (eq occasion (plist-get (emacsvox-aural-concrete-plan-context plan) :occasion)))
            (should (equal (list 'yasnippet 'position (point))
                           (emacsvox-aural-concrete-plan-object-id plan)))
            (should (memq (if (eq occasion 'state-change) 'object-changed 'focus-entered)
                          (plist-get facts :events)))
            (if (equal "Done" word)
                (should-not (eq 'field (plist-get facts :role)))
              (should (eq 'field (plist-get facts :role)))
              (should (eq 'voice-animate (get-char-property (point) 'personality)))
              (should (cl-some
                       (lambda (part)
                         (let ((c (emacsvox-aural-concrete-plan-content part)))
                           (and (eq 'animate (emacsvox-aural-concrete-content-voice-request c))
                                (string-search (substring word 1)
                                               (emacsvox-aural-concrete-content-text c)))))
                       (emacsvox-aural-presentation-record-effective-plans
                        (car (read (nth 2 out)))))))))))))

(ert-deftest emacsvox-yasnippet-no-template-does-not-claim-a-selection ()
  "Leave a failed expansion to the fallback and the native message."
  (let ((yas--tables (make-hash-table)) (yas-snippet-dirs nil)
        (yas-fallback-behavior 'return-nil)
        (emacsvox-speak-messages t) (emacsvox-last-message nil))
    (with-temp-buffer
      (text-mode)
      (yas-minor-mode 1)
      (insert "Unrelated")
      (dolist (command '(yas-expand yas-insert-snippet))
        (let ((wire (car (emacsvox-test--command-output command))))
          (should-not (string-search "/select-object." wire))
          (should-not (string-search "Unrelated" wire))
          ;; In batch there is no echo area for automatic message speech.
          (when (and (not noninteractive) (eq command 'yas-insert-snippet))
            (should (string-search "No snippets" wire)))))
      ;; A fallback can edit the buffer and return a non-nil value.
      (let* ((yas-fallback-behavior '(apply insert " text"))
             (wire (car (emacsvox-test--command-output 'yas-expand))))
        (should (equal (buffer-string) "Unrelated text"))
        (should-not (string-search "/select-object." wire))))))

(ert-deftest emacsvox-yasnippet-expansion-without-fields-is-an-edit ()
  "A plain snippet has no active field after expansion."
  (let ((yas--tables (make-hash-table)) (yas--menu-table (make-hash-table))
        (yas--direct-keymaps nil) (yas-snippet-dirs nil) (yas-use-menu nil))
    (yas-define-snippets 'text-mode '(("veg" "Carrot" "Vegetables")))
    (with-temp-buffer
      (text-mode)
      (yas-minor-mode 1)
      (insert "veg")
      (let* ((out (emacsvox-test--command-output 'yas-expand))
             (plan (car (cadr out))))
        ;; The point voice can put the final letter in its own speech run.
        (should
         (equal "Carrot"
                (mapconcat
                 (lambda (part)
                   (emacsvox-aural-concrete-content-text
                    (emacsvox-aural-concrete-plan-content part)))
                 (emacsvox-aural-presentation-record-effective-plans
                  (car (read (nth 2 out)))) "")))
        (should (string-search "/select-object." (car out)))
        (should (eq 'edit (plist-get (emacsvox-aural-concrete-plan-context plan) :occasion)))
        (should-not (eq 'field (plist-get (emacsvox-aural-concrete-plan-facts plan) :role)))))))

(provide 'emacsvox-yasnippet-tests)
;;; emacsvox-yasnippet-tests.el ends here

;;; emacsvox-proced-tests.el --- Proced advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated Proced advice.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'proced)

(let ((module
       (expand-file-name
        "../lisp/integrations/emacsvox-proced.el"
        (file-name-directory (or load-file-name buffer-file-name)))))
  ;; Exercise source even when a compiled integration module exists.
  (load module nil nil))

(defconst emacsvox-test--proced-advice
  '((proced-mark :before emacsvox--advice-proced-mark-before)
    (proced-unmark :before emacsvox--advice-proced-unmark-before)
    (proced-mark-all :after emacsvox--advice-proced-mark-all-after)
    (proced-unmark-all :after emacsvox--advice-proced-unmark-all-after)
    (proced :around emacsvox--advice-proced-around)
    (proced-update :around emacsvox--advice-proced-update-around)
    (proced-sort-pcpu :after emacsvox--advice-proced-sort-pcpu-after)
    (proced-sort-start :after emacsvox--advice-proced-sort-start-after)
    (proced-sort-time :after emacsvox--advice-proced-sort-time-after)
    (proced-sort-interactive
     :after emacsvox--advice-proced-sort-interactive-after)
    (proced-sort-user :after emacsvox--advice-proced-sort-user-after)
    (proced-sort-pmem :after emacsvox--advice-proced-sort-pmem-after)
    (proced-sort-pid :after emacsvox--advice-proced-sort-pid-after))
  "Native advice registrations in the Proced integration.")

(ert-deftest emacsvox-proced-advice-is-directly-registered ()
  "Proced advice uses native advice directly."
  (dolist (entry emacsvox-test--proced-advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-proced-mark-feedback-is-target-aware ()
  "Only the matching interactive mark command produces feedback."
  (let ((ems--interactive-fn-name 'proced-unmark)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'emacsvox-proced-speak-this-field)
               (lambda () (push 'speak-field events))))
      (emacsvox--advice-proced-mark-before)
      (emacsvox--advice-proced-unmark-before))
    (should
     (equal
      (nreverse events)
      '((icon deselect-object) speak-field)))))

(ert-deftest emacsvox-proced-update-preserves-result-and-feedback-order ()
  "Interactive update runs once, refreshes caches, then gives feedback."
  (let ((ems--interactive-fn-name 'proced-update)
        events)
    (cl-letf (((symbol-function 'emacsvox-proced-update-fields)
               (lambda () (push 'update-fields events)))
              ((symbol-function 'emacsvox-proced-update-process-cache)
               (lambda () (push 'update-process-cache events)))
              ((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'emacsvox-speak-mode-line)
               (lambda ()
                 (interactive)
                 (push 'speak-mode-line events))))
      (should
       (eq
        'original-result
        (emacsvox--advice-proced-update-around
         (lambda (&rest _)
           (push (list 'original emacsvox-speak-messages) events)
           'original-result)
         t nil)))
      (should
       (equal
        (nreverse events)
        '((original nil)
          update-fields
          update-process-cache
          (icon open-object)
          speak-mode-line))))))

(ert-deftest emacsvox-proced-update-is-quiet-programmatically ()
  "Programmatic update runs once and refreshes caches without feedback."
  (let ((calls 0)
        events)
    (cl-letf (((symbol-function 'emacsvox-proced-update-fields)
               (lambda () (push 'update-fields events)))
              ((symbol-function 'emacsvox-proced-update-process-cache)
               (lambda () (push 'update-process-cache events)))
              ((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'emacsvox-speak-mode-line)
               (lambda ()
                 (interactive)
                 (push 'speak-mode-line events))))
      (should
       (eq
        'original-result
        (emacsvox--advice-proced-update-around
         (lambda (&rest _)
           (cl-incf calls)
           'original-result))))
      (should (= calls 1))
      (should
       (equal
        (nreverse events)
        '(update-fields update-process-cache))))))

(ert-deftest emacsvox-proced-sort-feedback-is-target-aware ()
  "Only the matching interactive sort command produces feedback."
  (let ((ems--interactive-fn-name 'proced-sort-pcpu)
        events)
    (cl-letf (((symbol-function 'emacsvox-proced-speak-this-field)
               (lambda () (push 'speak-field events)))
              ((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events))))
      (emacsvox--advice-proced-sort-user-after)
      (emacsvox--advice-proced-sort-pcpu-after))
    (should
     (equal
      (nreverse events)
      '(speak-field (icon task-done))))))

(defun emacsvox-proced-test--listing (&optional format)
  "Build a Proced listing with synthetic attributes and optional FORMAT."
  (let ((proced-auto-update-interval nil)) (proced-mode))
  (setq-local proced-format (or format '(user pid args))
              proced-filter 'all proced-sort 'pid proced-descend nil
              proced-process-alist
              '((11 (user . "sky") (pid . 11) (comm . "fox") (args . "fox a")
                    (vsize . 100) (ttname . "tty1") (state . "R"))
                (22 (user . "sky") (pid . 22) (comm . "fox") (args . "fox b"))
                (33 (user . "sky") (pid . 33) (comm . "owl") (args . "owl"))))
  (proced-update nil t)
  (goto-char (point-min)))

(ert-deftest emacsvox-proced-jump-selects-the-requested-row ()
  "Use the printed process order from any starting row."
  (with-temp-buffer
    (emacsvox-proced-test--listing)
    (dolist (choice '(("fox b" . 22) ("owl" . 33) ("fox a" . 11)))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt candidates &rest _)
                   (should (test-completion (car choice) candidates))
                   (car choice))))
        (call-interactively (key-binding "j")))
      (should (equal (proced-pid-at-point) (cdr choice))))))

(ert-deftest emacsvox-proced-stays-on-process-at-either-boundary ()
  "Leave point on the same field when a movement cannot succeed."
  (with-temp-buffer
    (emacsvox-proced-test--listing)
    (forward-char 3)
    (let ((before (point)))
      (should-error (call-interactively (key-binding "p")) :type 'user-error)
      (should (= (point) before)))
    (call-interactively (key-binding "n"))
    (should (eq (proced-pid-at-point) 22))
    (call-interactively (key-binding "n"))
    (should (eq (proced-pid-at-point) 33))
    (let ((before (point)))
      (should-error (call-interactively (key-binding "n")) :type 'user-error)
      (should (= (point) before)))
    (call-interactively (key-binding "p"))
    (should (eq (proced-pid-at-point) 22))))

(ert-deftest emacsvox-proced-listing-without-args-still-supports-jump ()
  "The displayed format need not include an Args column."
  (with-temp-buffer
    (emacsvox-proced-test--listing '(user pid comm))
    (should-not (member "fox a" emacsvox-proced-process-cache))
    (emacsvox-proced-jump-to-process "owl")
    (should (eq (proced-pid-at-point) 33))))

(ert-deftest emacsvox-proced-empty-list-has-no-jump-target ()
  "Updating an empty result succeeds and never offers a previous row."
  (with-temp-buffer
    (emacsvox-proced-test--listing)
    (cl-letf (((symbol-function 'proced-process-attributes) (lambda (&rest _) nil))
              ((symbol-function 'completing-read)
               (lambda (&rest _) (ert-fail "Empty list offered a choice"))))
      (proced-update t t)
      (should-not emacsvox-proced-process-cache)
      (dolist (key '("j" "n" "p"))
        (should-error (call-interactively (key-binding key)) :type 'user-error)
        (should (bobp))))))

(ert-deftest emacsvox-proced-identical-commands-have-distinct-jump-targets ()
  "Two rows with the same command stay individually addressable."
  (with-temp-buffer
    (emacsvox-proced-test--listing)
    (setq-local proced-process-alist
                '((10 (user . "a") (pid . 10) (args . "sleep"))
                  (20 (user . "a") (pid . 20) (args . "sleep"))))
    (proced-update nil t)
    (let ((choices emacsvox-proced-process-cache))
      (should (= 2 (length choices)))
      (should-not (equal (car choices) (cadr choices)))
      (dolist (pid '(20 10))
        (cl-letf (((symbol-function 'completing-read)
                   (lambda (_prompt names &rest _)
                     (substring-no-properties
                      (seq-find (lambda (name)
                                  (string-match-p (number-to-string pid) name))
                                names)))))
          (call-interactively (key-binding "j")))
        (should (= (proced-pid-at-point) pid))))))

(ert-deftest emacsvox-proced-does-not-jump-to-replacement-process ()
  "A refresh during completion cannot redirect a jump to another PID."
  (with-temp-buffer
    (emacsvox-proced-test--listing)
    (let ((buffer (current-buffer)))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _)
                   (with-current-buffer buffer
                     (setq-local proced-process-alist
                                 '((11 (user . "sky") (pid . 11) (args . "fox a"))
                                   (44 (user . "sky") (pid . 44) (args . "owl"))))
                     (proced-update nil t)
                     (goto-char (point-min)))
                   "owl")))
        (should-error (call-interactively (key-binding "j")) :type 'user-error)
        (should (eq (proced-pid-at-point) 11))))))

(ert-deftest emacsvox-proced-does-not-shadow-literal-command-names ()
  "A command can already contain the PID suffix used for duplicates."
  (with-temp-buffer
    (emacsvox-proced-test--listing)
    (setq-local proced-process-alist
                '((10 (user . "a") (pid . 10) (args . "sleep"))
                  (20 (user . "a") (pid . 20) (args . "sleep"))
                  (30 (user . "a") (pid . 30) (args . "sleep (PID 20)"))))
    (proced-update nil t)
    (emacsvox-proced-jump-to-process "sleep (PID 20)")
    (should (= (proced-pid-at-point) 30))))

(ert-deftest emacsvox-proced-navigation-identifies-the-process-field ()
  "Speak each process once even when its arguments are unavailable."
  (with-temp-buffer
    (emacsvox-proced-test--listing)
    (setq-local proced-process-alist
                '((11 (user . "a") (pid . 11) (args . "demo"))
                  (22 (user . "b") (pid . 22) (comm . "solo"))
                  (33 (user . "c") (pid . 33))))
    (proced-update nil t)
    (goto-char (point-min))
    (let ((emacsvox-speak-messages t)
          (inhibit-message nil)
          speech)
      (cl-letf (((symbol-function 'tts-speak) (lambda (text) (push text speech)))
                ((symbol-function 'tts-notify) (lambda (&rest _) (ert-fail "Duplicate"))))
        (call-interactively (key-binding "n"))
        (call-interactively (key-binding "n"))
        (emacsvox-proced-jump-to-process "demo"))
      (should (equal (nreverse (copy-sequence speech))
                     '("Command: solo" "PID: 33" "Args: demo")))
      (let* ((plan (emacsvox-aural-concrete-plan-at 0 (car speech)))
             (context (emacsvox-aural-concrete-plan-context plan))
             (facts (emacsvox-aural-concrete-plan-facts plan)))
        (should (eq (plist-get context :module) 'proced))
        (should (eq (plist-get context :occasion) 'navigation))
        (should (eq (plist-get facts :role) 'field))
        (should (eq (plist-get facts :field-kind) 'args))
        (should (memq 'focus-entered (plist-get facts :events)))))))

(provide 'emacsvox-proced-tests)
;;; emacsvox-proced-tests.el ends here

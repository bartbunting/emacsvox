;;; emacsvox-calculator-tests.el --- Calculator advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated Calculator advice.

;;; Code:

(require 'ert)
(require 'calculator)
(require 'emacsvox-test-speech)

(let ((module
       (expand-file-name
        "../lisp/integrations/emacsvox-calculator.el"
        (file-name-directory (or load-file-name buffer-file-name)))))
  ;; Exercise source even when a compiled integration module exists.
  (load module nil nil))

(defconst emacsvox-test--calculator-around-targets
  '(calculator
    calculator-digit
    calculator-decimal
    calculator-exp
    calculator-op
    calculator-op-or-exp
    calculator-open-paren
    calculator-close-paren
    calculator-saved-up
    calculator-saved-down
    calculator-saved-move
    calculator-save-on-list
    calculator-clear-saved
    calculator-enter
    calculator-clear
    calculator-paste
    calculator-get-register
    calculator-set-register
    calculator-backspace
    calculator-copy
    calculator-quit)
  "Current Emacs 31 Calculator targets using direct around advice.")

(defconst emacsvox-test--calculator-after-targets
  '(calculator-update-display)
  "Current Emacs 31 Calculator targets using direct after advice.")

(ert-deftest emacsvox-calculator-advice-is-directly-registered ()
  "Calculator advice is attached directly to current Emacs 31 targets."
  (dolist (target emacsvox-test--calculator-around-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-around" target))))
      (should (fboundp target))
      (should (fboundp function))
      (should (advice-member-p function target))))
  (dolist (target emacsvox-test--calculator-after-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (should (fboundp target))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-calculator-launch-calls-original-once ()
  "Calculator launch preserves its result and suppresses the header once."
  (let ((ems--interactive-fn-name 'calculator)
        (header-line-format 'header)
        calls)
    (should
     (eq
      'result
      (emacsvox--advice-calculator-around
       (lambda ()
         (push header-line-format calls)
         'result))))
    (should (equal calls '(nil)))))

(ert-deftest emacsvox-calculator-selection-calls-original-once ()
  "A failed selection preserves the command result and stays quiet."
  (let ((ems--interactive-fn-name 'calculator-op) (calls 0))
    (cl-letf (((symbol-function 'emacsvox-icon) (lambda (&rest _) (ert-fail "False success"))))
      (should (eq 'result
                  (emacsvox--advice-calculator-op-around
                   (lambda () (cl-incf calls) 'result)))))
    (should (= 1 calls))))

(ert-deftest emacsvox-calculator-copy-reports-the-result-once ()
  "Exercise the calculator's copy key before and after entering a sum."
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (let ((calculator-electric-mode nil) (calculator-restart-other-mode nil)
          (calculator-buffer nil) (calculator-saved-list nil)
          (emacsvox-speak-messages nil) (tts-quiet t))
      (unwind-protect
          (progn
            (calculator)
            (let ((command (key-binding (kbd "k")))
                  (kill-ring (list "Older")) (interprogram-cut-function nil)
                  (interprogram-paste-function (lambda () (ert-fail "Clipboard read"))))
              (should (eq command 'calculator-copy))
              (let ((wire (car (emacsvox-test--command-output command))))
                (should-not (string-match-p "mark-object\\|delete-object\\|Older" wire))
                (should (equal kill-ring '("Older"))))
              (execute-kbd-macro "42+3")
              (emacsvox-test--check-copy 'calculator command nil)
              (dolist (filtered '(nil t))
                (let* ((kill-transform-function
                        (and filtered (lambda (s) (concat "Result" s))))
                       (expected (if filtered "Result45" "45"))
                       (out (emacsvox-test--check-copy 'calculator command expected))
                       (wire (car out)))
                  (should (string-search (concat "q {" expected " ") wire))
                  (should (= 2 (length (split-string wire "^q "))))
                  (should-not (string-search "Calc" wire))))))
        (when (buffer-live-p calculator-buffer)
          (kill-buffer calculator-buffer))))))

(defmacro emacsvox-calculator-test--session (&rest body)
  "Exercise BODY with an isolated calculator and kill ring."
  (declare (indent 0))
  `(save-window-excursion
     (skip-when (get-buffer "*calculator*"))
     (delete-other-windows)
     (let* ((calculator-electric-mode nil) (calculator-restart-other-mode nil)
            (calculator-buffer nil) (calculator-saved-list nil) (calculator-saved-ptr 0)
            (calculator-registers nil) (calculator-deg nil) (calculator-input-radix nil)
            (calculator-radix-grouping-mode t) (calculator-radix-grouping-digits 4)
            (calculator-eng-extra nil) (calculator-number-digits 3)
            (calculator-output-radix nil) (calculator-display-fragile nil)
            (calculator-curnum nil) (calculator-stack nil) (calculator-stack-display nil)
            (calculator-last-opXY nil) (calculator-displayers (copy-tree calculator-displayers))
            (kill-ring (list "531970")) (kill-ring-yank-pointer kill-ring)
            (interprogram-cut-function nil) (interprogram-paste-function nil)
            (emacsvox-speak-messages nil))
       (unwind-protect (progn ,@body)
         (when (buffer-live-p calculator-buffer) (kill-buffer calculator-buffer))))))

(ert-deftest emacsvox-calculator-welcomes-once-and-ignores-background-redraws ()
  (emacsvox-calculator-test--session
    (let ((emacsvox-speak-messages t) (inhibit-message nil))
      (let ((out (emacsvox-test--command-output #'calculator)))
        (should (eq (window-buffer) calculator-buffer))
        (should (string-search "open-object" (car out)))
        (should (string-search "pocket calculator" (car out)))
        (should (= 1 (length (cadr out)))))
      (should-not (cadr (emacsvox-test--command-output
                         (lambda () (interactive) (calculator-update-display t)))))
      (let ((out (emacsvox-test--command-output #'calculator-quit)))
        (should-not (buffer-live-p calculator-buffer))
        (should (string-search "close-object" (car out))))
      ;; Emacs 30 unconditionally tries to select the old calculator buffer.
      (when (>= emacs-major-version 31)
        (should-not (cadr (emacsvox-test--command-output #'calculator-quit)))))))

(ert-deftest emacsvox-calculator-electric-loop-delivers-before-the-next-key ()
  (emacsvox-calculator-test--session
    (let* ((calculator-electric-mode t) (emacsvox-speak-messages t)
           (inhibit-message nil) (unread-command-events (string-to-list "7+6=q"))
           (out (emacsvox-test--command-output #'calculator))
           (wire (car out)))
      (should (string-search "open-object" wire))
      (should (string-search "13 " wire))
      (should (string-search "close-object" wire))
      (should-not (string-search "{key " wire))
      (should-not (buffer-live-p calculator-buffer)))))

(defun emacsvox-calculator-test--key (key)
  "Invoke the real Calculator binding for KEY with its input event."
  (let* ((sequence (kbd key))
         (last-command-event (aref sequence (1- (length sequence)))))
    (cl-letf (((symbol-function 'calculator-last-input)
               (lambda (&optional keys) (or keys sequence))))
      (emacsvox-test--command-output (key-binding sequence)))))

(ert-deftest emacsvox-calculator-input-follows-character-echo ()
  (emacsvox-calculator-test--session
    (calculator)
    (let ((emacsvox-word-echo nil))
      (dolist (emacsvox-character-echo '(nil t))
        (calculator-reset)
        (pcase-dolist (`(,key ,expect)
                       '(("0" "l {0}") ("9" "l {9}") ("." "q {dot ")
                         ("." nil) ("e" "l {e}") ("-" "q {dash ")
                         ("5" "l {5}") ("+" "q {plus ")))
          (let ((wire (car (emacsvox-calculator-test--key key))))
            (should-not (string-match-p "Calc\\|read-only" wire))
            (if (and expect emacsvox-character-echo (not noninteractive))
                (should (string-search expect wire))
              (should-not (string-match-p "^[lq] " wire)))))))))

(ert-deftest emacsvox-calculator-reductions-can-shorten-the-display ()
  (emacsvox-calculator-test--session
    (calculator)
    (let ((emacsvox-character-echo nil))
      (execute-kbd-macro "1234+5678")
      (let ((out (emacsvox-calculator-test--key "+")))
        (should (string-search "6912" (car out)))
        (should (= 1 (length (cadr out)))))
      (calculator-reset)
      (execute-kbd-macro "[4")
      (let ((out (emacsvox-calculator-test--key "]")))
        (should (= 4 (car calculator-stack)))
        (should (string-search "q {4 " (car out)))
        (should (= 1 (length (cadr out))))))))

(ert-deftest emacsvox-calculator-backspace-reports-the-removed-entry ()
  (emacsvox-calculator-test--session
    (calculator)
    (should-not (cadr (emacsvox-calculator-test--key "DEL")))
    (execute-kbd-macro "76")
    (let ((out (emacsvox-calculator-test--key "DEL")))
      (should (equal calculator-curnum "7"))
      (should (= 1 (length (cadr out))))
      (should (string-search "q {6 " (car out))))
    (execute-kbd-macro "+")
    (let ((out (emacsvox-calculator-test--key "DEL")))
      (should (= 7 (car calculator-stack)))
      (should (string-search "q {plus " (car out))))
    (calculator-reset)
    (execute-kbd-macro "123 ")
    (let ((out (emacsvox-calculator-test--key "DEL")))
      (should (= 1 (length calculator-saved-list)))
      (should-not calculator-stack)
      (should (string-search "q {123 " (car out)))
      (should-not (string-match-p "bracket\\|space\\|Calc" (car out))))))

(ert-deftest emacsvox-calculator-backspace-respects-protected-digits ()
  (emacsvox-calculator-test--session
    (calculator)
    (let ((voice-lock-mode t))
      (execute-kbd-macro "97")
      (overlay-put (make-overlay (1- (point)) (point)) 'secret t)
      (let ((wire (car (emacsvox-calculator-test--key "DEL"))))
        (should (string-search "q {dot " wire))
        (should-not (string-search "q {7 " wire)))
      (overlay-put (make-overlay (1- (point)) (point)) 'personality 'inaudible)
      (let ((out (emacsvox-calculator-test--key "DEL")))
        (should (= 1 (length (cadr out))))
        (should-not (string-match-p "^[lq] " (car out)))))))

(ert-deftest emacsvox-calculator-speaks-results-without-the-prompt ()
  (emacsvox-calculator-test--session
    (calculator)
    (execute-kbd-macro "6+")
    (dolist (key '("*" "RET" "SPC"))
      (should-not (cadr (emacsvox-calculator-test--key key))))
    (should-not calculator-saved-list)
    (execute-kbd-macro "4")
    (dolist (key '("=" "RET"))
      (let ((out (emacsvox-calculator-test--key key)))
        (should (= 10 (car calculator-stack)))
        (should (= 1 (length (cadr out))))
        (should (string-search "q {10 " (car out)))
        (should-not (string-match-p "Calc\\|greater than" (car out)))))))

(ert-deftest emacsvox-calculator-confirms-only-real-list-changes ()
  (emacsvox-calculator-test--session
    (calculator)
    (dolist (key '("C-d" "C-c" "C-p" "C-n"))
      (should-not (cadr (emacsvox-calculator-test--key key))))
    (execute-kbd-macro "28 43")
    (let ((out (emacsvox-calculator-test--key "SPC")))
      (should (string-search "save-object" (car out)))
      (should (= 1 (length (cadr out))))
      (should (= 2 (length calculator-saved-list))))
    (should-not (cadr (emacsvox-calculator-test--key "C-n")))
    (let ((out (emacsvox-calculator-test--key "C-p")))
      (should (string-search "select-object" (car out)))
      (should (string-search "q {28 " (car out)))
      (should (= 1 (length (cadr out)))))
    (should (string-search "43 " (car (emacsvox-test--command-output #'calculator-saved-move -1))))
    (should (string-search "delete-object" (car (emacsvox-calculator-test--key "C-c"))))
    (should-not calculator-saved-list)
    (should-not (cadr (emacsvox-calculator-test--key "C-c")))
    (should (string-search "delete-object" (car (emacsvox-calculator-test--key "C-d"))))
    (should-not calculator-stack)))

(ert-deftest emacsvox-calculator-confirms-an-accepted-value ()
  (emacsvox-calculator-test--session
    (calculator)
    (let ((out (emacsvox-calculator-test--key "p")))
      (should (string-search "531970" (car out)))
      (should (string-search "yank-object" (car out)))
      (should (= 1 (length (cadr out)))))
    (let ((calculator-registers '((?a . 4901.0))))
      (dolist (letter '(?b ?a))
        (let* ((unread-command-events (list letter))
               (out (emacsvox-test--command-output #'calculator-get-register)))
          (if (= letter ?b)
              (should-not (string-search "yank-object" (car out)))
            (should (string-search "yank-object" (car out)))
            (should (string-search "4901" (car out)))))))))

(ert-deftest emacsvox-calculator-protects-answers-copies-and-saved-entries ()
  (emacsvox-calculator-test--session
    (calculator)
    (setcar kill-ring (propertize "531970" 'secret t))
    (emacsvox-test--check-live-only (emacsvox-calculator-test--key "p") "531970")
    (execute-kbd-macro "+1")
    (dolist (key '("=" "SPC" "k"))
      (emacsvox-test--check-live-only (emacsvox-calculator-test--key key) "531971"))
    (should (emacsvox-aural--marked-string-p (car kill-ring)))
    (let ((kill-transform-function (lambda (s) (concat "Value" (substring-no-properties s)))))
      (emacsvox-test--check-live-only (emacsvox-calculator-test--key "k") "Value531971"))
    (execute-kbd-macro "531971")
    (let ((out (emacsvox-calculator-test--key "SPC")))
      (should (string-search "531971" (nth 2 out))))
    (emacsvox-test--check-live-only (emacsvox-calculator-test--key "C-p") "531971")
    (should (string-search "531971" (nth 2 (emacsvox-calculator-test--key "C-n"))))
    (emacsvox-test--check-live-only (emacsvox-calculator-test--key "l") "1063942")
    (emacsvox-test--check-live-only (emacsvox-calculator-test--key "v") "531971")))

(ert-deftest emacsvox-calculator-conceals-or-mutes-the-derived-number ()
  (emacsvox-calculator-test--session
    (calculator)
    (let ((voice-lock-mode t))
      (dolist (properties '((emacsvox-aural--password-source concealed) (personality inaudible)))
        (setcar kill-ring (apply #'propertize "1786" properties))
        (calculator-reset)
        (should-not (string-search "1786" (car (emacsvox-calculator-test--key "p"))))
        (execute-kbd-macro "*2")
        (dolist (key '("=" "k"))
          (let ((wire (car (emacsvox-calculator-test--key key))))
            (should-not (string-search "3572" wire))
            (when (plist-member properties 'personality)
              (should-not (string-match-p "^[lq] " wire)))))
        (should (equal "3572" (car kill-ring)))
        (should (get-text-property 0 (car properties) (car kill-ring)))))))

(ert-deftest emacsvox-calculator-protects-visible-digits-and-repeated-operations ()
  (emacsvox-calculator-test--session
    (calculator)
    (execute-kbd-macro "10000000+73867481")
    (overlay-put (make-overlay (- (point) 3) (point)) 'secret t)
    (emacsvox-test--check-live-only (emacsvox-calculator-test--key "=") "83867481")
    (execute-kbd-macro "20000000")
    (emacsvox-test--check-live-only (emacsvox-calculator-test--key ">") "93867481")
    (execute-kbd-macro "12+6")
    (let ((out (emacsvox-calculator-test--key "=")))
      (should (string-search "18 " (car out)))
      (should (string-search "18" (nth 2 out))))))

(ert-deftest emacsvox-calculator-preserves-register-marks-until-replacement ()
  (emacsvox-calculator-test--session
    (calculator)
    (let ((emacsvox-speak-messages t) (inhibit-message nil) (message-log-max 1000)
          (voice-lock-mode t))
      (dolist (props '((secret t) (personality inaudible) nil))
        (setcar kill-ring (apply #'propertize "63801954" props))
        (calculator-paste nil)
        (let* ((unread-command-events (list ?a))
               (out (emacsvox-test--command-output #'calculator-set-register)))
          (should (= 63801954 (cdr (assq ?a calculator-registers))))
          (should (string-search "save-object" (car out)))
          (should (string-search "Register a" (car out)))
          (should-not (string-search "Calc=" (car out)))
          (pcase (car props)
            ('secret
             (emacsvox-test--check-live-only out "63801954")
             (with-current-buffer (messages-buffer)
               (save-excursion
                 (goto-char (point-max))
                 (should (search-backward "[a] := 63801954" nil t))
                 (should (emacsvox-aural--marked-at-p (1- (line-end-position)))))))
            ('personality (should-not (string-search "63801954" (car out))))
            (_ (should (string-search "63801954" (nth 2 out))))))
        (let* (preview
               (register--read-with-preview-function
                (lambda (&rest _)
                  (setq preview (funcall register-preview-function (assq ?a register-alist)))
                  ?a))
               (out (emacsvox-test--command-output #'calculator-get-register)))
          (should (string-search "63801954" preview))
          (pcase (car props)
            ('secret
             (should (emacsvox-aural--marked-string-p preview))
             (emacsvox-test--check-live-only out "63801954"))
            ('personality
             (should (text-property-any 0 (length preview) 'personality 'inaudible preview))
             (should-not (string-search "63801954" (car out))))
            (_ (should-not (emacsvox-aural--marked-string-p preview))
               (should (string-search "63801954" (nth 2 out))))))))))

(ert-deftest emacsvox-calculator-announces-the-final-number-format-once ()
  (emacsvox-calculator-test--session
    (calculator)
    (let ((inhibit-message nil))
      (dolist (emacsvox-speak-messages '(t nil))
        (calculator-reset)
        (execute-kbd-macro "7=")
        (pcase-dolist
            (`(,key ,expected)
             '(("B" "Binary  111") ("B" nil) ("i O" "Input Octal")
               ("o X" "Output Hexadecimal") ("'" "Digit grouping off")
               ("{" "5 digits per group") ("}" "4 digits per group")
               ("'" "Digit grouping on") ("D" "Decimal  7") ("D" "Degrees")
               ("D" "Radians") ("{" "2 decimal places") ("}" "3 decimal places")
               ("'" "Engineering notation") ("\"" "Standard display")))
          (let ((out (emacsvox-calculator-test--key key)))
            (if (not expected)
                (should-not (cadr out))
              (should (= 1 (length (cadr out))))
              (should (string-search expected (car out)))
              (should-not (string-match-p "Calc\\|greater than" (car out))))))))))

(provide 'emacsvox-calculator-tests)
;;; emacsvox-calculator-tests.el ends here

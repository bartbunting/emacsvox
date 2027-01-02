;;; emacsvox-yaml-tests.el --- YAML advice tests -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'package)
(package-initialize)
(require 'yaml-mode)
(require 'emacsvox-test-speech)

(load
 (expand-file-name
  "../lisp/integrations/emacsvox-yaml.el"
  (file-name-directory (or load-file-name buffer-file-name)))
 nil nil)

(ert-deftest emacsvox-yaml-current-target-contracts ()
  "Every advised YAML target exists with its current arguments."
  (dolist
      (entry
       '((yaml-indent-line nil)
         (yaml-narrow-to-block-literal nil)
         (yaml-mode nil)
         (yaml-fill-paragraph (&optional justify region))
         (yaml-electric-backspace (arg))
         (yaml-electric-bar-and-angle (arg))
         (yaml-electric-dash-and-dot (arg))))
    (pcase-let ((`(,target ,arguments) entry))
      (should (equal (help-function-arglist target t) arguments)))))

(ert-deftest emacsvox-yaml-advice-is-directly-registered ()
  "YAML advice uses native advice directly."
  (dolist (entry emacsvox-yaml--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-yaml-backspace-reports-the-removal ()
  "Read the removed characters even near a protected value."
  (emacsvox-test--backspace-cases #'yaml-mode 'yaml)
  (with-temp-buffer
    (yaml-mode)
    (insert "aQcde")
    (goto-char 4)
    (overlay-put (make-overlay 2 3) 'secret ?*)
    (pcase-let ((`(,wire ,_ ,history ,diagnostics)
                 (emacsvox-test--command-output (key-binding (kbd "DEL")))))
      (should (equal "aQde" (buffer-string)))
      (should (string-search "q {c " wire))
      (should-not (string-match-p "^[ql] {.*Q" wire))
      (dolist (copy (list history diagnostics))
        (should-not (string-search "\"Q\"" copy))))))

(ert-deftest emacsvox-yaml-backspace-distinguishes-indent-changes ()
  "Report the final indentation after Backspace, including signed counts."
  (dolist (case '(("    last" 0 "    last" nil)
                  ("    last" -1 "      last" "Indent 6")
                  ("   last" 0 "  last" "Indent 2")
                  ("    last" nil "  last" "Indent 2")
                  ("  last" 2 "last" "Indent 0")
                  (" last" nil "last" "Indent 0")))
    (ert-info ((format "%S" case))
      (with-temp-buffer
        (yaml-mode)
        (setq-local yaml-indent-offset 2)
        (insert (car case))
        (back-to-indentation)
        (let* ((before (current-indentation))
               (out (emacsvox-test--command-output (key-binding (kbd "DEL"))
                                                    (nth 1 case)))
               (wire (car out)) (plans (cadr out)))
          (should (equal (buffer-string) (nth 2 case)))
          (if (not (nth 3 case))
              (progn (should-not plans) (should-not (string-match-p "^[tql] " wire)))
            (should (= 1 (length plans)))
            (let ((facts (emacsvox-aural-concrete-plan-facts (car plans))))
              (should (eq 'indentation (plist-get facts :syntax-role)))
              (should (memq 'object-changed (plist-get facts :events)))
              (should (string-search (concat "q {" (nth 3 case) " ") wire))
              (if (< (current-indentation) before)
                  (progn
                    (should (eq 'dedent-line (plist-get facts :code-edit-kind)))
                    (should (eq 'deletion (plist-get facts :edit-operation)))
                    (should (string-match-p "^t [0-9]+" wire)))
                (should (eq 'indent-line (plist-get facts :code-edit-kind)))
                (should-not (plist-get facts :edit-operation))
                (should-not (string-match-p "^t " wire))))))))))

(ert-deftest emacsvox-yaml-backspace-calls-original-once ()
  "A custom function can ignore the count or leave the text alone."
  (with-temp-buffer
    (yaml-mode)
    (insert "abc")
    (let* (calls
           (yaml-backspace-function
            (lambda (arg) (push arg calls) (delete-char -1) 'deleted)))
      (emacsvox-test--check-deletion 'yaml (key-binding (kbd "DEL")) 2 "ab" "c")
      (should (equal calls '(2)))
      (setq yaml-backspace-function (lambda (_) 'unchanged))
      (emacsvox-test--check-deletion 'yaml (key-binding (kbd "DEL")) 1 "ab" nil)
      (should (eq 'unchanged (call-interactively #'yaml-electric-backspace))))))

(ert-deftest emacsvox-yaml-backspace-is-quiet-programmatically ()
  "Programmatic electric backspace calls once without edit feedback."
  (with-temp-buffer
    (insert "ab")
    (let ((ems--interactive-fn-name nil)
          (calls 0)
          feedback)
      (cl-letf
          (((symbol-function 'emacsvox-aural-submit)
            (lambda (&rest _) (setq feedback t)))
           ((symbol-function 'emacsvox-aural-submit-actions)
            (lambda (&rest _) (setq feedback t)))
           ((symbol-function 'emacsvox-speak-edit-operation)
            (lambda (&rest _) (setq feedback t)))
           ((symbol-function 'emacsvox-speak-this-char)
            (lambda (&rest _) (setq feedback t))))
        (should
         (eq
          (emacsvox--advice-yaml-electric-backspace-around
           (lambda (arg)
             (cl-incf calls)
             (should (= arg 3))
             'programmatic-result)
           3)
          'programmatic-result)))
      (should (= calls 1))
      (should-not feedback))))

(ert-deftest emacsvox-yaml-electric-typing-follows-echo ()
  "Ordinary punctuation uses typing echo once, including after a repeated key."
  (with-temp-buffer
    (yaml-mode)
    (let ((post-self-insert-hook '(emacsvox-post-self-insert-hook))
          (electric-pair-mode nil) (emacsvox-word-echo nil))
      (dolist (event '(?| ?> ?. ?-))
        (let ((cmd (key-binding (vector event)))
              (last-input-event event) (last-command-event event))
          (dolist (emacsvox-character-echo '(nil t))
            (dolist (at-start '(nil t))
              (erase-buffer)
              (insert "    Fruit: Apple ")
              (when at-start (goto-char 1))
              (dolist (count '(nil 0 2))
                (let* ((before (point))
                       (out (emacsvox-test--command-output cmd count)))
                  (should (= (point) (+ before (prefix-numeric-value count))))
                  (should-not (string-search "Apple" (car out)))
                  (should (= (length (cadr out))
                             (if (and (not noninteractive) emacsvox-character-echo
                                      (not (eq count 0)))
                                 1 0))))))))))))

(ert-deftest emacsvox-yaml-block-cue-follows-the-key ()
  "Keep the new line's usual cue without stopping or echoing a second key."
  (with-temp-buffer
    (yaml-mode)
    (let ((post-self-insert-hook '(emacsvox-post-self-insert-hook))
          (electric-pair-mode nil) (emacsvox-word-echo nil)
          (yaml-indent-offset 2) (yaml-block-literal-electric-alist '((?| . "") (?> . "-"))))
      (dolist (event '(?| ?>))
        (let ((last-command-event event) (last-input-event event))
          (dolist (emacsvox-character-echo '(nil t))
            (erase-buffer) (insert "Fruit: ")
            (let* ((out (emacsvox-test--command-output (key-binding (vector event))))
                   (wire (car out))
                   (echo (and (not noninteractive) emacsvox-character-echo)))
              (should (equal (buffer-string)
                             (if (eq event ?|) "Fruit: |\n  " "Fruit: >-\n  ")))
              (should (= (length (cadr out)) (if echo 2 1)))
              (should-not (string-search "newline" wire))
              (when echo
                (let ((position (string-search (if (eq event ?|) "pipe" "greater than") wire)))
                  (should position)
                  (should-not (string-match "^s$" wire position)))))))))))

(ert-deftest emacsvox-yaml-fill-cues-only-a-changed-block ()
  "Check both the mode command and the usual paragraph key."
  (dolist (command '(yaml-fill-paragraph fill-paragraph))
    (with-temp-buffer
      (yaml-mode)
      (insert "Fruit: |\n  apple Pears cheese peach banana\nBanana: 2\n")
      (goto-char 1) (search-forward "Pears")
      (overlay-put (make-overlay (- (point) 5) (point)) 'secret t)
      (let ((fill-column 20) (emacsvox-speak-messages nil) (emacsvox-show-point nil))
        (should (string-search "/fill-object." (car (emacsvox-test--command-output command))))
        (should (equal (buffer-string) "Fruit: |\n  apple Pears cheese\n  peach banana\nBanana: 2\n"))
        (should-not (cadr (emacsvox-test--command-output command)))
        (emacsvox-test--check-live-only
         (emacsvox-test--command-output 'emacsvox-speak-line) "Pears")))))

(ert-deftest emacsvox-yaml-indent-follows-the-line ()
  "Read a changed line once, including movement to its indentation."
  (with-temp-buffer
    (yaml-mode)
    (insert "Name: test\nFruit:\nPears\n")
    (goto-char 1)
    (let ((last-command nil) (yaml-indent-offset 2) (emacsvox-show-point nil))
      (should-not (cadr (emacsvox-test--command-output 'yaml-indent-line)))
      (forward-line 2)
      (overlay-put (make-overlay (point) (pos-eol)) 'secret t)
      (dotimes (_ 2)
        (beginning-of-line)
        (emacsvox-test--check-live-only
         (emacsvox-test--command-output 'yaml-indent-line) "Pears")
        (should (= (current-column) 2))
        (should-not (cadr (emacsvox-test--command-output 'yaml-indent-line)))))))

(ert-deftest emacsvox-yaml-narrow-reports-the-visible-lines ()
  "Use the restriction cue only when the accessible block changes."
  (with-temp-buffer
    (yaml-mode)
    (insert "Fruit: |\n  Pears\n  Apples\nOther: Peach\n")
    (goto-char 1) (forward-line 1)
    (let ((cmd 'yaml-narrow-to-block-literal) (emacsvox-speak-messages nil))
      (let ((wire (car (emacsvox-test--command-output cmd))))
        (should (equal "  Pears\n  Apples\n" (buffer-string)))
        (should (string-search "Narrowed to 2 lines" wire))
        (should (string-search "/mark-object." wire)))
      (should-not (string-search "/mark-object." (car (emacsvox-test--command-output cmd))))
      (widen)
      (goto-char 1)
      (let ((wire (car (emacsvox-test--command-output cmd))))
        (should (string-search "Whole buffer accessible" wire))
        (should-not (string-search "/mark-object." wire))))))

(provide 'emacsvox-yaml-tests)
;;; emacsvox-yaml-tests.el ends here

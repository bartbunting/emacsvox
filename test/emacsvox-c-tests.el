;;; emacsvox-c-tests.el --- C mode advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated CC Mode advice.

;;; Code:

(require 'ert)
(require 'emacsvox-test-speech)
(require 'cc-mode)
(require 'cc-awk)

(let ((module
       (expand-file-name
        "../lisp/integrations/emacsvox-c.el"
        (file-name-directory (or load-file-name buffer-file-name)))))
  ;; Exercise source even when a compiled integration module exists.
  (load module nil nil))

(ert-deftest emacsvox-c-obsolete-targets-remain-absent ()
  "The integration must not recreate commands absent from Emacs 31."
  (dolist (target '(c-awk-end-of-defunm c-toggle-auto-state))
    (should-not (fboundp target))))

(ert-deftest emacsvox-c-emacs31-awk-targets-and-bindings-exist ()
  "Current AWK navigation commands and bindings are available."
  (dolist (target '(c-awk-beginning-of-defun c-awk-end-of-defun))
    (should (fboundp target)))
  (with-temp-buffer
    (awk-mode)
    (should
     (eq (key-binding (kbd "C-M-a")) 'c-awk-beginning-of-defun))
    (should (eq (key-binding (kbd "C-M-e")) 'c-awk-end-of-defun))))

(ert-deftest emacsvox-c-custom-navigation-bindings-are-installed ()
  "Emacsvox C statement navigation retains its established bindings."
  (with-temp-buffer
    (c-mode)
    (should
     (eq (key-binding (kbd "C-c s")) 'emacsvox-c-speak-semantics))
    (should (eq (key-binding (kbd "M-n")) 'c-next-statement))
    (should (eq (key-binding (kbd "M-p")) 'c-previous-statement))))

(ert-deftest emacsvox-c-deletion-advice-is-directly-registered ()
  "CC Mode deletion and electric feedback uses native advice."
  (dolist (target '(c-electric-backspace c-electric-delete-forward c-electric-delete
                    c-hungry-delete-backwards c-hungry-delete-forward c-hungry-backspace))
    (let ((function (intern (format "emacsvox--advice-%s-around" target))))
      (should (fboundp function))
      (should (advice-member-p function target))))
  (should (advice-member-p #'emacsvox--advice-c-electric-semi&comma-after
                           'c-electric-semi&comma)))

(ert-deftest emacsvox-c-deletion-backspace ()
  "Exercise the actual DEL binding with counts, selections and protected text."
  (emacsvox-test--backspace-cases #'c-mode 'c))

(ert-deftest emacsvox-c-deletion-follows-direction-and-selection ()
  "Forward deletion can ignore an active region that Backspace would remove."
  (dolist (case '(("C-d" nil "abcYZ" "X") ("C-d" -1 "abXYZ" "c")
                  ("C-d" 0 "abcXYZ" nil) ("C-d" 2 "abcZ" "XY")
                  (c-hungry-delete-forward nil "abcYZ" "X")
                  (c-hungry-backspace nil "abc" "Deleted selection")
                  (c-electric-delete -2 "abcZ" "XY")))
    (ert-info ((format "%S" case))
      (with-temp-buffer
        (c-mode)
        (insert "abcXYZ")
        (goto-char 4)
        (let* ((transient-mark-mode t) (delete-active-region t)
               (command (if (stringp (car case)) (key-binding (kbd (car case)))
                          (car case))))
          (push-mark (point-max) t t)
          (emacsvox-test--check-deletion
           'c command (nth 1 case) (nth 2 case) (nth 3 case)))))))

(ert-deftest emacsvox-c-deletion-hungry-whitespace ()
  "Deleting a run of whitespace gives one result at the resulting column."
  (dolist (command '(c-electric-backspace c-electric-delete-forward c-hungry-backspace
                     c-hungry-delete-backwards c-hungry-delete-forward))
    (dolist (spaces '("    " " \t  " "  \n  "))
      (ert-info ((format "%S %S" command spaces))
        (with-temp-buffer
          (c-mode)
          (setq-local c-hungry-delete-key t)
          (insert "abcd" spaces "ABCD")
          (goto-char (if (memq command '(c-electric-delete-forward c-hungry-delete-forward))
                         5 (+ 5 (length spaces))))
          (emacsvox-test--check-deletion 'c command nil "abcdABCD" "Column 4"))))))

(ert-deftest emacsvox-c-deletion-hungry-feedback-choice ()
  "C uses the same choice for both directions of hungry deletion."
  (dolist (choice '((column "Column 4") (count "3 characters") (cue-only muted)))
    (dolist (key '("DEL" "C-d"))
      (with-temp-buffer
        (c-mode)
        (setq-local c-hungry-delete-key t)
        (insert "abcd \t Y")
        (goto-char (if (equal key "DEL") 8 5))
        (let ((emacsvox-whitespace-deletion-feedback (car choice)))
          (emacsvox-test--check-deletion
           'c (key-binding (kbd key)) nil "abcdY" (cadr choice)))))))

(ert-deftest emacsvox-c-deletion-distinguishes-untabifying ()
  "Distinguish untabifying one tab from consuming whitespace ending in a tab."
  (dolist (kind '(single hungry protected folded))
    (ert-info ((format "%s" kind))
      (with-temp-buffer
        (c-mode)
        (setq-local c-hungry-delete-key (not (eq kind 'single))
                    tab-width 8 backward-delete-char-untabify-method 'untabify)
        (insert "abcd \t")
        (when (eq kind 'protected) (put-text-property 5 6 'secret ?*))
        (when (eq kind 'folded) (overlay-put (make-overlay 6 7) 'invisible t))
        (emacsvox-test--check-deletion
         'c (key-binding (kbd "DEL")) nil
         (if (eq kind 'single) "abcd   " "abcd")
         (pcase kind ('single "tab") (_ "Column 4")))))))

(ert-deftest emacsvox-c-deletion-no-change-or-failure ()
  "A custom deletion can do nothing or fail without an edit cue."
  (with-temp-buffer
    (c-mode)
    (insert "ab")
    (goto-char 2)
    (let ((c-hungry-delete-key nil) calls feedback)
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (lambda (&rest _) (push 'speech feedback)))
                ((symbol-function 'emacsvox-aural-submit-actions)
                 (lambda (&rest _) (push 'cue feedback)))
                ((symbol-function 'emacsvox-speak-this-char)
                 (lambda (&rest _) (push 'letter feedback)))
                ((symbol-function 'emacsvox-speak-edit-operation)
                 (lambda (&rest _) (push 'edit feedback))))
        (let ((c-delete-function (lambda (count) (push count calls) 'unchanged)))
          (should (eq 'unchanged (call-interactively #'c-electric-delete-forward)))
          (should (equal calls '(1))))
        (goto-char (point-max))
        (should-error (call-interactively #'c-hungry-delete-forward) :type 'end-of-buffer)
        (c-electric-backspace 1)
        (should (equal (buffer-string) "a"))
        (should-not feedback)))))

(defconst emacsvox-test--c-navigation-targets
  '(c-up-conditional
    c-forward-conditional
    c-backward-conditional
    c-beginning-of-statement
    c-end-of-statement
    c-mark-function
    c-beginning-of-defun
    c-end-of-defun
    c-scope-operator
    c-awk-beginning-of-defun
    c-awk-end-of-defun
    c-up-conditional-with-else
    c-down-conditional-with-else
    c-down-conditional)
  "CC Mode navigation commands with direct advice.")

(ert-deftest emacsvox-c-statement-commands-use-the-prefix-once ()
  "The ordinary and universal prefixes reach the same statement with one cue."
  (with-temp-buffer
    (c-mode)
    (insert "int main(void)\n{\n  int a = 1;\n  int b = 2;\n  int c = 3;\n  int d = 4;\n  int "
            (propertize "Pears" 'secret t) " = 5;\n  return 0;\n}\n")
    (goto-char (point-min))
    (forward-line 2)
    (back-to-indentation)
    (let ((start (point)))
      (dolist (prefix '(4 (4)))
        (let* ((out (emacsvox-test--command-output #'c-next-statement prefix))
               (wire (car out)))
          (should (looking-at "int Pears"))
          (emacsvox-test--check-live-only out "Pears")
          (should (= 1 (length (nth 1 out))))
          (should (< (string-search "/item." wire) (string-search "Pears" wire))))
        (let ((out (emacsvox-test--command-output #'c-previous-statement prefix)))
          (should (= start (point)))
          (should (string-search "int a" (car out)))
          (should (= 1 (length (nth 1 out))))))
      (emacsvox-test--command-output #'c-previous-statement '-)
      (should (looking-at "int b"))
      (emacsvox-test--command-output #'c-next-statement -1)
      (should (= (point) start))
      (should-not (nth 1 (emacsvox-test--command-output #'c-next-statement 0)))
      (should (= (point) start)))))

(ert-deftest emacsvox-c-closing-brace-describes-its-opening-line ()
  "Read the matching C heading at end of buffer, with and without a newline."
  (dolist (separator '(" " "\n"))
    (dolist (suffix '("" "\n"))
      (with-temp-buffer
        (c-mode)
        (insert "int garden(int Pears)" separator "{\n  return 3;\n}" suffix)
        (goto-char (point-min))
        (search-forward "Pears")
        (overlay-put (make-overlay (- (point) 5) (point)) 'secret t)
        (search-forward "}")
        (let* ((start (point))
               (out (emacsvox-test--command-output #'emacsvox-c-speak-semantics)))
          (should (= start (point)))
          (should (string-search "function definition" (car out)))
          (should-not (string-search "definitionint" (car out)))
          (should (string-search "int garden" (car out)))
          (emacsvox-test--check-live-only out "Pears"))))))

(ert-deftest emacsvox-c-statement-boundary-reports-failure-once ()
  "A blocked move leaves point alone and includes context without a pause."
  (with-temp-buffer
    (c-mode)
    (insert "int apple;")
    (goto-char (point-min))
    (let ((out (emacsvox-test--command-output #'c-previous-statement)))
      (should (bobp))
      (should (string-search "Cannot move" (car out)))
      (should (string-search "topmost" (car out)))
      (should-not (string-search "/item." (car out)))
      (should-not (string-search "/large-movement." (car out)))
      (should (= 1 (length (nth 1 out)))))))

(ert-deftest emacsvox-c-navigation-advice-is-directly-registered ()
  "CC Mode navigation advice uses native advice directly."
  (dolist (target emacsvox-test--c-navigation-targets)
    (should (fboundp target))
    (should (advice-member-p 'emacsvox target))))

(ert-deftest emacsvox-c-navigation-feedback-is-target-aware ()
  "The interactive movement gets one cue.  Its programmatic use stays quiet."
  (with-temp-buffer
    (c-mode)
    (insert "#if RED\nint apple;\n#endif\nint " (propertize "Pears" 'secret t) ";\n")
    (goto-char 1)
    (let* ((out (emacsvox-test--command-output #'c-forward-conditional))
           (wire (car out)))
      (should (looking-at "int Pears"))
      (emacsvox-test--check-live-only out "Pears")
      (should (= 1 (length (nth 1 out))))
      (should (< (string-search "/large-movement." wire) (string-search "Pears" wire))))
    (goto-char 1)
    (should-not (nth 1 (emacsvox-test--command-output
                        (lambda () (interactive) (c-forward-conditional 1)))))
    (should (looking-at "int Pears"))
    (goto-char 1)
    (should-not (nth 1 (emacsvox-test--command-output #'c-beginning-of-defun)))
    (should (bobp))))

(ert-deftest emacsvox-c-conditional-feedback-preserves-reference-order ()
  "Conditional descent speaks the destination before its cue."
  (with-temp-buffer
    (c-mode)
    (insert "#if RED\nint apple;\n#else\nint pear;\n#endif\n")
    (goto-char 1)
    (let* ((out (emacsvox-test--command-output #'c-down-conditional-with-else))
           (wire (car out)))
      (should (looking-at "int apple"))
      (should (= 1 (length (nth 1 out))))
      (should (< (string-search "apple" wire) (string-search "/large-movement." wire))))))

(ert-deftest emacsvox-c-statements-and-functions-read-the-destination-once ()
  "Keep a statement, function or selection cue with the destination."
  (with-temp-buffer
    (c-mode)
    (insert "int garden(void)\n{\n  int apple;\n  return 3;\n}\n")
    (dolist (item '((c-end-of-statement "item" "apple")
                    (c-beginning-of-defun "paragraph" "garden")
                    (c-mark-function "mark-object" "garden")))
      (goto-char (point-min))
      (forward-line 2)
      (back-to-indentation)
      (let* ((out (emacsvox-test--command-output (car item)))
             (wire (car out)))
        (should (= 1 (length (nth 1 out))))
        (should (< (string-search (format "/%s." (nth 1 item)) wire)
                   (string-search (nth 2 item) wire)))))))

(defconst emacsvox-test--c-formatting-after-targets
  '(c-indent-defun
    c-indent-command
    c-backslash-region
    c-context-line-break
    c-context-open-line
    c-indent-new-comment-line
    c-indent-line-or-region
    c-indent-exp
    c-fill-paragraph
    c-toggle-auto-hungry-state
    c-toggle-auto-newline
    c-toggle-electric-state
    c-toggle-hungry-state
    c-toggle-parse-state-debug
    c-toggle-syntactic-indentation)
  "CC Mode formatting and toggle commands with direct after advice.")

(ert-deftest emacsvox-c-formatting-advice-is-directly-registered ()
  "CC Mode formatting advice uses native advice directly."
  (dolist (target emacsvox-test--c-formatting-after-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (should (fboundp target))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-c-context-line-feedback-preserves-reference-order ()
  "Contextual line insertion speaks before its opening cue."
  (let ((ems--interactive-fn-name 'c-context-open-line)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'emacsvox-speak-line)
               (lambda (&rest _) (push 'line events))))
      (emacsvox--advice-c-context-line-break-after)
      (emacsvox--advice-c-context-open-line-after))
    (should
     (equal
      (nreverse events)
      '(line (icon open-object))))))

(ert-deftest emacsvox-c-toggle-feedback-is-target-aware ()
  "Only the matching interactive CC Mode toggle is announced."
  (let ((ems--interactive-fn-name 'c-toggle-electric-state)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'message)
               (lambda (format-string &rest arguments)
                 (push
                  (list 'message
                        (apply #'format format-string arguments))
                  events))))
      (emacsvox--advice-c-toggle-auto-newline-after)
      (emacsvox--advice-c-toggle-electric-state-after))
    (should
     (equal
      (nreverse events)
      '((icon button) (message "Toggled c-toggle-electric-state"))))))

(ert-deftest emacsvox-c-backslash-region-speaks-post-command-region ()
  "Backslash feedback uses the current point and mark after the command."
  (with-temp-buffer
    (insert "alpha")
    (goto-char 2)
    (set-mark 5)
    (let ((ems--interactive-fn-name 'c-backslash-region)
          events)
      (cl-letf (((symbol-function 'emacsvox-icon)
                 (lambda (icon) (push (list 'icon icon) events)))
                ((symbol-function 'emacsvox-speak-region)
                 (lambda (start end)
                   (push (list 'region start end) events))))
        (emacsvox--advice-c-backslash-region-after))
      (should
       (equal
        (nreverse events)
        '((icon task-done) (region 2 5)))))))

(provide 'emacsvox-c-tests)
;;; emacsvox-c-tests.el ends here

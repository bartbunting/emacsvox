;;; emacsvox-supercite-tests.el --- Supercite advice tests -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'ert)
(require 'supercite)
(require 'emacsvox-test-speech)
(load
 (expand-file-name "../lisp/integrations/emacsvox-supercite.el"
                   (file-name-directory (or load-file-name buffer-file-name)))
 nil nil)

(ert-deftest emacsvox-supercite-advice-is-directly-registered ()
  (dolist (cmd '(sc-cite-region sc-recite-region sc-uncite-region))
    (should (advice-member-p #'emacsvox-supercite--edit-region cmd)))
  (dolist (cmd '(sc-insert-citation sc-insert-reference))
    (should (advice-member-p #'emacsvox-supercite--insert cmd)))
  (should (advice-member-p #'emacsvox--advice-sc-open-line-after 'sc-open-line)))

(ert-deftest emacsvox-supercite-reports-the-original-selection ()
  "Count selected lines before citation changes their length."
  (dolist (messages '(nil t))
    (dolist (sample '((sc-cite-region "A\nB\nC\nD\n" "Cited 4 selected lines")
                      (sc-recite-region "Joe> A\nJoe> B\n" "Re-cited 2 selected lines")
                      (sc-recite-region "Brown> A\nBrown> B\n" "No change")
                      (sc-uncite-region "Joe> A\nJoe> B\nJoe> C\n" "Uncited 3 selected lines")
                      (sc-uncite-region "Joe> A" "Uncited 1 selected line")
                      (sc-uncite-region "A\nB\n" "No change")
                      (sc-cite-region "" "No change")))
      (pcase-let ((`(,command ,input ,expected) sample))
        (with-temp-buffer
          (let ((sc-auto-fill-region-p nil)
                (sc-mail-info '(("sc-citation" . "Brown> ")))
                (emacsvox-speak-messages messages)
                (transient-mark-mode t))
            (insert input)
            (push-mark (point-min) t t)
            (cl-letf (((symbol-function 'sc-select-attribution) #'ignore))
              (let ((text (car (emacsvox-test--command-output command))))
                (should (= 1 (1- (length (split-string text expected)))))
                (should (= (if (equal expected "No change") 0 1)
                           (1- (length (split-string text "mark-object")))))))))))))

(ert-deftest emacsvox-supercite-citation-preserves-point-mark-and-voices ()
  "Review only the inserted prefix, including when point is inside the line."
  (with-temp-buffer
    (let* ((voice-lock-mode t)
           (citation (concat (propertize "Brown" 'secret t)
                             (propertize "Plum" 'personality 'inaudible) "> "))
           (sc-mail-info (list (cons "sc-citation" citation))))
      (insert "An unrelated sentence")
      (goto-char 5)
      (push-mark 10 t t)
      (let ((out (emacsvox-test--command-output #'sc-insert-citation)))
        (should (= (+ 5 (length citation)) (point)))
        (should (= (+ 10 (length citation)) (mark t)))
        (should (string-search "yank-object" (car out)))
        (should-not (string-search "unrelated" (car out)))
        (should-not (string-search "Plum" (car out)))
        (emacsvox-test--check-live-only out "Brown")))))

(ert-deftest emacsvox-supercite-reference-obeys-the-paste-limit ()
  "Keep an empty style quiet and leave neighbouring text out of the paste."
  (dolist (sample '((0 100 "Reference") (0 5 "Pasted 9 characters") (1 100 nil)))
    (pcase-let ((`(,style ,limit ,expected) sample))
      (with-temp-buffer
        (let ((sc-electric-references-p nil)
              (sc-rewrite-header-list '((insert "Reference") (sc-no-header)))
              (sc-eref-style style)
              (ems--large-text-size limit))
          (insert "Oranges")
          (goto-char 1)
          (let ((text (car (emacsvox-test--command-output #'sc-insert-reference))))
            (should-not (mark t))
            (should-not (string-search "Oranges" text))
            (if expected
                (progn
                  (should (string-search expected text))
                  (should (= 1 (1- (length (split-string text "yank-object"))))))
              (should (string-empty-p text)))))))))

(ert-deftest emacsvox-supercite-electric-reference-reads-the-insertion-once ()
  "Keep the preview while choosing and the actual paste on acceptance."
  (skip-unless (display-graphic-p))
  (let ((sc-electric-bufname (generate-new-buffer-name " *sc-test* ")))
    (save-window-excursion
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (let ((sc-rewrite-header-list '((insert "Reference")))
              (sc-preferred-header-style 0)
              (emacsvox-speak-messages t)
              (unread-command-events (append (kbd "RET") '(7 7))))
          (insert "Oranges")
          (goto-char 1)
          (let ((text (car (emacsvox-test--command-output #'sc-insert-reference '(4)))))
            (should (equal "ReferenceOranges" (buffer-string)))
            (should (= 1 (1- (length (split-string text "Ref header")))))
            (should (= 1 (1- (length (split-string text "yank-object")))))
            (should (string-search "Reference" text))
            (should-not (string-search "Oranges" text))))))))

(ert-deftest emacsvox-supercite-open-line-reports-the-count ()
  (with-temp-buffer
    (insert "Brown> Apples")
    (should (string-empty-p (car (emacsvox-test--command-output #'sc-open-line 0))))
    (let ((text (car (emacsvox-test--command-output #'sc-open-line 3))))
      (should (string-search "3 line breaks" text))
      (should (= 1 (1- (length (split-string text "open-object"))))))))

(ert-deftest emacsvox-supercite-programmatic-reference-runs-once-quietly ()
  (let ((calls 0) (ems--interactive-fn-name nil))
    (cl-letf (((symbol-function 'emacsvox--present-yank)
               (lambda (&rest _) (ert-fail "Spoke an internal call"))))
      (should (eq 'result (emacsvox-supercite--insert
                           (lambda (arg)
                             (cl-incf calls)
                             (should (= arg 2))
                             'result)
                           2))))
    (should (= calls 1))))

(provide 'emacsvox-supercite-tests)

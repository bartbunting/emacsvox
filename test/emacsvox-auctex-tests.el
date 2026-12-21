;;; emacsvox-auctex-tests.el --- AUCTeX advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'package)
(package-initialize)
(require 'tex-site)
(require 'latex)
(load (expand-file-name "../lisp/integrations/emacsvox-auctex.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-auctex-advice-is-current-and-direct ()
  "Every retained AUCTeX target exists and uses native advice directly."
  (dolist (entry emacsvox-auctex--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp target))
      (should (advice-member-p function target))))
  (dolist
      (removed
       '(LaTeX-format-paragraph
         LaTeX-format-region
         TeX-comment-region
         TeX-un-comment
         TeX-un-comment-region
         TeX-comment-paragraph))
    (should-not (fboundp removed))))

(ert-deftest emacsvox-auctex-typing-honours-character-echo ()
  "Test self insertion, direct insertion and language-specific quotes."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-test-speech)
  (dolist (echo '(nil t))
    (pcase-dolist
        (`(,key ,before ,prefix ,electric ,after ,spoken)
         '((?$ "Apple" nil nil "Apple$" "dollar")
           (?$ "Apple" 3 nil "Apple$$$" "dollar")
           (?$ "Apple" nil ("$" . "$") "Apple$$" "dollar")
           (?\" "Apple " nil nil "Apple ``" "Opening quote")
           (?\" "Apple" nil nil "Apple''" "Closing quote")
           (?\" "Apple" (4) nil "Apple\"\"\"\"" "quotes")
           (?\" "Apple " nil local "Apple <<" "Opening quote")
           (?\" "Apple\"" nil second "Apple''" "Closing quote")))
      (ert-info ((format "%S %S %S %S" echo key before electric))
        (with-temp-buffer
          (let ((TeX-master t) (TeX-parse-self nil) (TeX-auto-save nil))
            (LaTeX-mode))
          (setq-local emacsvox-character-echo echo emacsvox-speak-messages nil
                      TeX-electric-math (and (consp electric) electric)
                      TeX-quote-after-quote (eq electric 'second))
          (when (eq electric 'local)
            (setq-local TeX-open-quote "<<" TeX-close-quote ">>"))
          (insert before)
          (let* ((last-command-event key)
                 (command (if (eq key ?$) 'TeX-insert-dollar 'TeX-insert-quote))
                 (out (emacsvox-test--command-output command prefix)))
            (should (equal (buffer-string) after))
            (should (= (if echo 1 0) (length (nth 1 out))))
            (if echo
                (should (string-search spoken (car out)))
              (should-not (string-match-p "^q " (car out))))))))))

(ert-deftest emacsvox-auctex-unwrapping-does-not-type-the-final-letter ()
  "An electric dollar can remove both delimiters from a selection."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-test-speech)
  (with-temp-buffer
    (let ((TeX-master t) (TeX-parse-self nil) (TeX-auto-save nil))
      (LaTeX-mode))
    (setq-local emacsvox-character-echo t TeX-electric-math '("$" . "$"))
    (insert "\\[Apple\\]")
    (let ((last-command 'TeX-insert-dollar) (last-command-event ?$)
          (transient-mark-mode t))
      (push-mark (point-min) t t)
      (let ((out (emacsvox-test--command-output 'TeX-insert-dollar)))
        (should (equal (buffer-string) "Apple"))
        (should-not (string-match-p "^[lq] " (car out)))))))

(ert-deftest emacsvox-auctex-insert-macro-calls-original-once ()
  "Macro insertion calls once and preserves its result."
  (with-temp-buffer
    (let ((calls 0))
      (cl-letf (((symbol-function 'emacsvox-speak-region) #'ignore))
        (should
         (eq
          'inserted
          (emacsvox--advice-TeX-insert-macro-around
           (lambda (symbol)
             (cl-incf calls)
             (should (eq symbol 'section))
             (insert "section")
             'inserted)
           'section))))
      (should (= calls 1)))))

(ert-deftest emacsvox-auctex-insert-font-reports-the-command ()
  "Inserting a template keeps point inside the empty braces."
  (require 'emacsvox-test-speech)
  (with-temp-buffer
    (let ((TeX-master t) (TeX-parse-self nil) (TeX-auto-save nil))
      (LaTeX-mode))
    (setq-local emacsvox-speak-messages nil)
    (insert "Fruit ")
    (let* ((unread-command-events (list ?\C-b))
           (out (emacsvox-test--command-output 'TeX-font)))
      (should (equal (buffer-string) "Fruit \\textbf{}"))
      (should (eq ?} (char-after)))
      (should (string-search "textbf" (car out)))
      (should-not (string-search "Fruit" (car out)))
      (emacsvox-auctex-test--edit out 'TeX-font))))

(defun emacsvox-auctex-test--edit (out command)
  "Check the single edit by COMMAND recorded in OUT."
  (let* ((plans (nth 1 out))
         (context (emacsvox-aural-concrete-plan-context (car plans)))
         (facts (emacsvox-aural-concrete-plan-facts (car plans))))
    (should (= 1 (length plans)))
    (should (eq 'auctex (plist-get context :module)))
    (should (eq 'edit (plist-get context :occasion)))
    (should (eq 'code-construct (plist-get facts :role)))
    (should (eq command (plist-get facts :code-edit-kind)))
    (should (memq 'object-changed (plist-get facts :events)))))

(ert-deftest emacsvox-auctex-item-and-macro-each-speak-once ()
  "LaTeX uses a macro internally to make a list item."
  (require 'emacsvox-test-speech)
  (let ((TeX-master t) (TeX-parse-self nil) (TeX-auto-save nil))
    (with-temp-buffer
      (LaTeX-mode)
      (setq-local emacsvox-speak-messages nil)
      (insert "Fruit")
      (let* ((out (emacsvox-test--command-output 'LaTeX-insert-item))
             (wire (car out)))
        (should (string-suffix-p "\\item " (buffer-string)))
        (should (= 1 (cl-count-if (lambda (s) (string-match-p "^q .*item" s))
                                  (split-string wire "\n"))))
        (emacsvox-auctex-test--edit out 'LaTeX-insert-item))
      (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "apple")))
        (let ((out (emacsvox-test--command-output 'TeX-insert-macro)))
          (should (string-suffix-p "\\apple{}" (buffer-string)))
          (should (string-search "apple" (car out)))
          (emacsvox-auctex-test--edit out 'TeX-insert-macro))))))

(ert-deftest emacsvox-auctex-formats-the-same-selection-in-either-direction ()
  "Use the complete edited span, including the command and protected content."
  (require 'emacsvox-test-speech)
  (dolist (command '(TeX-font TeX-insert-macro))
    (dolist (forward '(nil t))
      (with-temp-buffer
        (let ((TeX-master t) (TeX-parse-self nil) (TeX-auto-save nil))
          (LaTeX-mode))
        (setq-local voice-lock-mode t emacsvox-speak-messages nil)
        (insert "Earlier ")
        (let ((start (point)) (transient-mark-mode t))
          (insert "Apple " (propertize "Pear" 'secret t) " "
                  (propertize "Plum" 'personality 'inaudible) " Orange")
          (let ((end (point)))
            (insert " Later")
            (goto-char (if forward end start))
            (push-mark (if forward start end) t t))
          (let ((unread-command-events (when (eq command 'TeX-font) (list ?\C-b)))
                (name (if (eq command 'TeX-font) "textbf" "fruit")))
            (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) name)))
              (let* ((out (emacsvox-test--command-output command))
                     (wire (car out)))
                (should (equal (buffer-string)
                               (concat "Earlier \\" name "{Apple Pear Plum Orange} Later")))
                (dolist (word (list name "Apple" "hidden password" "Orange"))
                  (should (string-search word wire)))
                (should-not (string-match-p "Earlier\\|Later\\|Plum" wire))
                (dolist (part (cons wire (cddr out)))
                  (should-not (string-search "Pear" part)))
                (emacsvox-auctex-test--edit out command)))))))))

(ert-deftest emacsvox-auctex-environment-reports-the-opening ()
  "Follow AUCTeX's opening position for insertion and modification."
  (require 'emacsvox-test-speech)
  (dolist (prefix '(nil (4)))
    (with-temp-buffer
      (let ((TeX-master t) (TeX-parse-self nil) (TeX-auto-save nil))
        (LaTeX-mode))
      (setq-local emacsvox-speak-messages nil)
      (when prefix
        (insert "\\begin{fruit}\nApple\nPear\n\\end{fruit}")
        (search-backward "ear"))
      (let ((name (if prefix "center" "itemize")))
        (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) name)))
          (let* ((out (emacsvox-test--command-output 'LaTeX-environment prefix))
                 (wire (car out)))
            (should (string-search "/open-object." wire))
            (should (string-search "begin" wire))
            (should (string-search name wire))
            (should-not (string-match-p "Apple\\|Pear\\|fruit" wire))
            (when prefix (should (looking-at "ear")))
            (emacsvox-auctex-test--edit out 'LaTeX-environment)))))))

(ert-deftest emacsvox-auctex-font-help-is-not-an-edit ()
  "An unknown font key can move to a much shorter Help buffer."
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let ((TeX-master t) (TeX-parse-self nil) (TeX-auto-save nil))
        (LaTeX-mode))
      (setq-local emacsvox-speak-messages nil)
      (insert (make-string 3400 ?x))
      (let* ((source (current-buffer))
             (unread-command-events (list ??))
             (out (emacsvox-test--command-output 'TeX-font)))
        (should (with-current-buffer source (= (point-max) 3401)))
        (should (get-buffer "*Help*"))
        (dolist (plan (nth 1 out))
          (should-not
           (eq 'edit (plist-get (emacsvox-aural-concrete-plan-context plan)
                                :occasion))))))))

(ert-deftest emacsvox-auctex-delete-font-reads-the-resulting-line ()
  "The font list can request replacement without a prefix."
  (require 'emacsvox-test-speech)
  (with-temp-buffer
    (let ((TeX-master t) (TeX-parse-self nil) (TeX-auto-save nil))
      (LaTeX-mode))
    (setq-local emacsvox-speak-messages nil)
    (insert "Fruit \\textbf{Pear} and Melon")
    (search-backward "ar}")
    (let* ((unread-command-events (list ?\C-d))
           (out (emacsvox-test--command-output 'TeX-font)))
      (should (equal (buffer-string) "Fruit Pear and Melon"))
      (dolist (word '("Fruit" "Pear" "Melon"))
        (should (string-search word (car out))))
      (emacsvox-auctex-test--edit out 'TeX-font))))

(ert-deftest emacsvox-auctex-close-copies-only-the-matching-names-speech ()
  "Read the generated end tag and check a reopened environment too."
  (require 'emacsvox-test-speech)
  (dolist (prefix '(nil (4)))
    (with-temp-buffer
      (let ((TeX-master t) (TeX-parse-self nil) (TeX-auto-save nil))
        (LaTeX-mode))
      (setq-local voice-lock-mode t emacsvox-speak-messages nil)
      (insert "\\begin{fruitpearjam}\n\\begin{"
              (propertize "fruit" 'personality 'voice-animate)
              "pear" (propertize "jam" 'personality 'inaudible) "}\nOrange\n")
      (save-excursion
        (search-backward "pear")
        (overlay-put (make-overlay (point) (+ 4 (point))) 'secret t)
        (search-backward "fruit")
        (overlay-put (make-overlay (point) (+ 5 (point))) 'invisible t))
      (let* ((before (point))
             (out (emacsvox-test--command-output 'LaTeX-close-environment prefix))
             (results (list out)))
        (should (string-search "/close-object." (car out)))
        (should (string-search "end" (car out)))
        (should (eq (and prefix t) (and (string-search "begin" (car out)) t)))
        (should-not (string-search "Orange" (car out)))
        (goto-char before)
        (dotimes (_ (if prefix 2 1))
          (search-forward "fruit")
          (should (looking-at "pearjam}"))
          (should (eq 'voice-animate (get-text-property (1- (point)) 'personality)))
          (push (emacsvox-test--command-output 'emacsvox-speak-line) results))
        (dolist (result results)
          (should (string-search "fruit" (car result)))
          (should (string-search "hidden password" (car result)))
          (should-not (string-search "jam" (car result)))
          (dolist (part (cons (car result) (nthcdr 2 result)))
            (should-not (string-search "pear" part))))
        (goto-char 1)
        (should (string-search "fruitpearjam"
                               (car (emacsvox-test--command-output 'emacsvox-speak-line))))
        (emacsvox-auctex-test--edit out 'LaTeX-close-environment)))))

(ert-deftest emacsvox-auctex-word-command-uses-a-numeric-prefix ()
  "Control u means four and a bare minus means one word back."
  (with-temp-buffer
    (insert "Apple Pear Plum Melon Orange")
    (goto-char 1)
    (let ((current-prefix-arg '(4)))
      (call-interactively 'emacsvox-auctex-end-of-word))
    (should (looking-at " Orange"))
    (let ((current-prefix-arg '-))
      (call-interactively 'emacsvox-auctex-end-of-word))
    (should (looking-at "Melon"))))

(ert-deftest emacsvox-auctex-ties-adjacent-words-on-one-line ()
  "A universal prefix replaces four gaps and reads the joined words."
  (require 'emacsvox-test-speech)
  (with-temp-buffer
    (let ((TeX-master t) (TeX-parse-self nil) (TeX-auto-save nil))
      (LaTeX-mode))
    (setq-local voice-lock-mode t emacsvox-speak-messages nil)
    (insert "Earlier Apple\t" (propertize "Pear" 'secret t)
            "  " (propertize "Plum" 'personality 'inaudible) " Melon Orange Later")
    (goto-char 11)
    (let* ((command 'emacsvox-auctex-tex-tie-current-word)
           (out (emacsvox-test--command-output command '(4)))
           (wire (car out)))
      (should (equal (buffer-string) "Earlier Apple~Pear~Plum~Melon~Orange Later"))
      (should (looking-at " Later"))
      (dolist (word '("/modified-object." "Apple" "hidden password" "Orange"))
        (should (string-search word wire)))
      (should-not (string-match-p "Earlier\\|Plum\\|Later" wire))
      (dolist (part (cons wire (cddr out)))
        (should-not (string-search "Pear" part)))
      (emacsvox-auctex-test--edit out command))))

(ert-deftest emacsvox-auctex-lacheck-receives-one-visited-file ()
  "A space in a filename must not give the checker a second file."
  (with-temp-buffer
    (let ((file (expand-file-name "Fruit Catalogue.tex"))
          commands)
      (cl-letf (((symbol-function 'compile)
                 (lambda (command &rest _)
                   (push (split-string-shell-command command) commands))))
        (let ((buffer-file-name file))
          (call-interactively 'emacsvox-auctex-lacheck-buffer-file))
        (should (equal commands (list (list "lacheck" file))))
        (should-error (call-interactively 'emacsvox-auctex-lacheck-buffer-file)
                      :type 'user-error)
        (should (= 1 (length commands)))))))

(provide 'emacsvox-auctex-tests)
;;; emacsvox-auctex-tests.el ends here

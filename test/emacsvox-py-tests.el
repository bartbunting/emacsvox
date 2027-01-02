;;; emacsvox-py-tests.el --- Python Mode advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'cl-lib)
(require 'ert)
(require 'package)
(package-initialize)
(require 'python-mode)
(require 'emacsvox-test-speech)
(defvar emacsvox-comint-autospeak)
(load (expand-file-name "../lisp/integrations/emacsvox-py.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-py-current-advice-is-direct ()
  "Every available Python Mode target uses native advice directly."
  (dolist (entry emacsvox-py--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (when (fboundp target)
        (should (advice-member-p function target))))))

(ert-deftest emacsvox-py-electric-deletions-follow-the-edit ()
  "Both electric commands can ignore the supplied count."
  (dolist (case '((back "abcXYZ" 4 -2 "abXYZ" "c")
                  (back "abcXYZ" 4 0 "abXYZ" "c")
                  (back "abcXYZ" 1 nil "abcXYZ" nil)
                  (back "a b" 3 nil "ab" "space")
                  (back "a\tb" 3 nil "ab" "tab")
                  (back "a?b" 3 2 "ab" "question mark")
                  (back "aQb" 3 nil "ab" "Q" secret)
                  (back "aQb" 3 nil "ab" "Deleted hidden text" fold)
                  (back "aQb" 3 nil "ab" muted mute)
                  (back "a()b" 3 nil "ab" "()" pair)
                  (back "a()b" 3 nil "ab" "()" protected-pair)
                  (back "abc" 2 2 "a" "Deleted selection" region)
                  (next "abcXYZ" 4 2 "abcYZ" "X")
                  (next "abcXYZ" 7 nil "abcXYZ" nil)
                  (next "a b" 2 nil "ab" "space")
                  (next "a\tb" 2 nil "ab" "tab")
                  (next "aQb" 2 nil "ab" "Q" secret)
                  (next "aQb" 2 nil "ab" "Deleted hidden text" fold)
                  (next "aQb" 2 nil "ab" muted mute)
                  (next "abc" 2 nil "a" "Deleted selection" region)
                  (next "abc" 2 (4) "ac" "b" region)))
    (ert-info ((format "%S" case))
      (pcase-let ((`(,direction ,text ,pos ,prefix ,result ,label . ,_) case)
                  (kind (nth 6 case))
                  (transient-mark-mode t))
        (with-temp-buffer
          (python-mode)
          (use-local-map (copy-keymap (current-local-map)))
          (py-electric-backspace-mode 1)
          (insert text)
          (goto-char pos)
          (setq-local voice-lock-mode t tts-punctuation-mode 'none)
          (pcase kind
            ('secret (overlay-put (make-overlay 2 3) 'secret ?*))
            ('fold (overlay-put (make-overlay 2 3) 'invisible t))
            ('mute (put-text-property 2 3 'personality 'inaudible))
            ((or 'pair 'protected-pair)
             (setq-local electric-pair-mode t)
             (when (eq kind 'protected-pair)
               (overlay-put (make-overlay 3 4) 'secret ?*)))
            ('region (push-mark (point-max) t t)))
          (let* ((cmd (if (eq direction 'back) (key-binding (kbd "<backspace>"))
                        'py-electric-delete))
                 (facts (emacsvox-test--check-deletion 'python cmd prefix result label)))
            (when facts
              (should (eq (if (equal label "Deleted selection")
                              'delete-selection 'delete-character)
                          (plist-get facts :code-edit-kind))))))))))

(ert-deftest emacsvox-py-electric-dedent-needs-a-containing-block ()
  "Read a real enclosing header after the indentation, without interrupting it."
  (dolist (case '(("    hi()" 0 nil)
                  ("if earlier:\n    pass\nnoop\n    hi()" 0 nil)
                  ("if ready:\n    hi()" 0 "ready")
                  ("if ready:\n    if nested:\n        hi()" 4 "nested")))
    (ert-info ((format "%S" case))
      (with-temp-buffer
        (python-mode)
        (setq-local py-indent-offset 4)
        (insert (car case))
        (back-to-indentation)
        (pcase-let* ((`(,wire ,plans . ,_)
                      (emacsvox-test--command-output 'py-electric-backspace))
                     (indent (format "Indent %d" (nth 1 case)))
                     (header (nth 2 case))
                     (facts (emacsvox-aural-concrete-plan-facts (car plans))))
          (should (= (current-indentation) (nth 1 case)))
          (should (eq (plist-get facts :syntax-role) 'indentation))
          (should (string-search indent wire))
          (should-not (string-match-p "^q {.*hi" wire))
          (if header
              (progn
                (should (string-search "close-object" wire))
                (should (< (string-search indent wire) (string-search header wire)))
                (should-not (string-match-p "^s$" (substring wire (string-search indent wire))))
                (should (eq 'block (plist-get (emacsvox-aural-concrete-plan-facts
                                               (car (last plans))) :syntax-role))))
            (should-not (string-search "close-object" wire))
            (should (= (length plans) 1))))))))

(ert-deftest emacsvox-py-execution-feedback-is-started-not-completed ()
  "Executing Python code reports submission rather than false completion."
  (let ((ems--interactive-fn-name 'py-execute-buffer)
        submissions)
    (cl-letf
        (((symbol-function 'emacsvox-py--submit-actions)
          (lambda (&rest arguments)
            (push arguments submissions))))
      (emacsvox--advice-py-execute-region-after)
      (emacsvox--advice-py-execute-buffer-after))
    (should
     (equal
      submissions
      '(((:role code-operation :events (operation-started)
          :code-operation-kind py-execute-buffer)
         state-change))))))

(ert-deftest emacsvox-py-indentation-feedback-is-native ()
  "Read the original block in either direction, even after the mark moves."
  (dolist (case '((py-shift-region-left nil "    x\n    y\n" "x\ny\n"
                   "Left shifted block containing 2 lines" shift-left)
                  (py-shift-region-right nil "x\ny\nz\n" "    x\n    y\n    z\n"
                   "Right shifted block containing 3 lines" shift-right)
                  (py-shift-region-right -1 "    x\n" "x\n"
                   "Left shifted block containing 1 line" shift-left)
                  (py-indent-region nil "def a():\n       x\n       y\n"
                   "def a():\n    x\n    y\n" "Indented region containing 3 lines" indent-region)
                  (py-comment-region (4) "## x\n## y\n" "x\ny\n"
                   "Uncommented block containing 2 lines" uncomment-region)
                  (py-shift-region-left nil "x\ny\n" "x\ny\n" nil nil)
                  (py-indent-region nil "def a():\n    x\n" "def a():\n    x\n" nil nil)))
    (pcase-let ((`(,cmd ,prefix ,input ,result ,text ,kind) case))
      (dolist (backwards '(nil t))
        (with-temp-buffer
          (python-mode)
          (setq-local py-indent-offset 4)
          (insert input)
          (if backwards
              (progn (goto-char (point-min)) (push-mark (point-max) t t))
            (push-mark (point-min) t t))
          (let* ((transient-mark-mode t)
                 (emacsvox-speak-messages nil)
                 (out (emacsvox-test--command-output cmd prefix))
                 (plans (cadr out)))
            (should (equal result (buffer-string)))
            (if (not text)
                (should-not plans)
              (should (= 1 (length plans)))
              (should (string-search text (car out)))
              (should (eq kind
                          (plist-get (emacsvox-aural-concrete-plan-facts (car plans))
                                     :code-edit-kind))))))))))

(ert-deftest emacsvox-py-tab-follows-the-completed-range ()
  "Tab may restore point after a fast completion or the normal provider."
  (save-window-excursion
    (dolist (provider '(fast fallback neither))
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (python-mode)
        (insert "values = App")
        (let* ((py-do-completion-p t)
               (py-verbose-p nil)
               (emacsvox-speak-messages nil)
               (fast 0) (fallback 0)
               (completion-at-point-functions
                (list (lambda ()
                        (cl-incf fallback)
                        (when (eq provider 'fallback)
                          (list (- (point) 3) (point) '("Apple")))))))
          (cl-letf (((symbol-function 'py-fast-complete)
                     (lambda ()
                       (cl-incf fast)
                       (when (eq provider 'fast)
                         (completion-in-region (- (point) 3) (point) '("Apple"))))))
            (let ((out (emacsvox-test--command-output #'py-indent-or-complete)))
              (should (= fast 1))
              (should (= fallback (if (eq provider 'fast) 0 1)))
              (if (eq provider 'neither)
                  (should-not (cadr out))
                (should (equal "values = Apple" (buffer-string)))
                (should (= 1 (length (cadr out))))
                (should (string-search "Apple" (car out)))
                (should-not (string-search "values" (car out)))))))))))

(ert-deftest emacsvox-py-tab-distinguishes-indentation-and-no-change ()
  "Use the column for a line, the block size for a region and no false moves."
  (save-window-excursion
    (dolist (region '(nil t))
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (python-mode)
        (setq-local py-indent-offset 4)
        (insert "def one():\nvalue = 1\n")
        (goto-char (point-min))
        (if region (push-mark (point-max) t t) (forward-line 1))
        (let* ((transient-mark-mode t)
               (out (emacsvox-test--command-output #'py-indent-or-complete)))
          (should (equal (buffer-string) "def one():\n    value = 1\n"))
          (should (= (length (cadr out)) 1))
          (should (string-search (if region "containing 2 lines" "Column 4")
                                 (car out)))
          (if region
              (progn (goto-char (point-min)) (push-mark (point-max) t t))
            (beginning-of-line))
          (should-not (cadr (emacsvox-test--command-output #'py-indent-or-complete))))))))

(ert-deftest emacsvox-py-fill-needs-an-edit ()
  "Cue a reformatted comment and stay quiet on ordinary code."
  (with-temp-buffer
    (python-mode)
    (insert "x = 1")
    (should-not (cadr (emacsvox-test--command-output #'py-fill-paragraph)))
    (erase-buffer)
    (insert "# A fruit seller takes a selection of fruit to a busy market every day.")
    (goto-char 5)
    (let* ((fill-column 23) (py-comment-fill-column 20)
           (out (emacsvox-test--command-output #'py-fill-paragraph)))
      (should (> (count-lines (point-min) (point-max)) 1))
      (should (string-search "fill-object" (car out))))))

(ert-deftest emacsvox-py-process-filter-calls-original-once ()
  "Process output passes explicit arguments once and preserves its result."
  (with-temp-buffer
    (let ((calls 0)
          received
          (emacsvox-comint-autospeak nil))
      (should
       (eq
        'filtered
        (emacsvox--advice-py-process-filter-around
         (lambda (process output)
           (cl-incf calls)
           (setq received (list process output))
           'filtered)
         'process "output")))
      (should (= calls 1))
      (should (equal received '(process "output"))))))

(ert-deftest emacsvox-py-navigation-is-one-semantic-line-presentation ()
  "Read the destination once and stay quiet at a boundary."
  (with-temp-buffer
    (python-mode)
    (insert "def orchard():\n    apples = 1\n    return apples\n")
    (dolist (case '((py-beginning-of-def function) (py-forward-statement statement)))
      (let* ((out (emacsvox-test--command-output (car case)))
             (plans (cadr out)))
        (should (= 1 (length plans)))
        (should (string-search "orchard" (car out)))
        (should (eq (cadr case)
                    (plist-get (emacsvox-aural-concrete-plan-facts (car plans))
                               :syntax-role)))))
    (goto-char (point-min))
    (dolist (cmd '(py-beginning-of-def py-backward-statement py-backward-indent))
      (should-not (cadr (emacsvox-test--command-output cmd))))
    (goto-char (point-max))
    (dolist (cmd '(py-forward-assignment py-forward-statement))
      (should-not (cadr (emacsvox-test--command-output cmd))))))

(ert-deftest emacsvox-py-identifier-follows-each-component ()
  "Read exactly the part crossed in a mixed-case name, including the last."
  (with-temp-buffer
    (python-mode)
    (insert "PearsBucket")
    (overlay-put (make-overlay 1 6) 'secret t)
    (goto-char 1)
    (dolist (case '((py-forward-into-nomenclature 6 "Pears" "Bucket")
                    (py-forward-into-nomenclature 12 "Bucket" "Pears")
                    (py-backward-into-nomenclature 6 "Bucket" "Pears")
                    (py-backward-into-nomenclature 1 "Pears" "Bucket")))
      (pcase-let* ((`(,cmd ,end ,word ,other) case)
                   (out (emacsvox-test--command-output cmd)))
        (should (= end (point)))
        (should (string-search word (car out)))
        (should-not (string-search other (car out)))
        (when (equal word "Pears") (emacsvox-test--check-live-only out word))))
    (should-not (cadr (emacsvox-test--command-output #'py-backward-into-nomenclature)))))

(ert-deftest emacsvox-py-match-paren-respects-typing-echo ()
  "The prefix form inserts a percent sign instead of moving."
  (with-temp-buffer
    (python-mode)
    (insert "unrelated")
    (let ((emacsvox-word-echo nil) (last-command-event ?%))
      (dolist (emacsvox-character-echo '(nil t))
        (let ((wire (car (emacsvox-test--command-output #'py-match-paren '(4)))))
          (should (eq (char-before) ?%))
          (should-not (string-search "unrelated" wire))
          (when (display-graphic-p)
            (should (eq emacsvox-character-echo
                        (and (string-search "percent" wire) t)))))))))

(ert-deftest emacsvox-py-mark-feedback-is-native-and-not-duplicated ()
  "A generated mark command has one advice entry and one selection submission."
  (should
   (= 1
      (cl-count
       'py-mark-def-or-class emacsvox-py--advice
       :key #'car)))
  (with-temp-buffer
    (insert "def one():\n    pass\n")
    (goto-char (point-max))
    (set-mark (point-min))
    (activate-mark)
    (let ((ems--interactive-fn-name 'py-mark-def-or-class)
          submission)
      (cl-letf
          (((symbol-function 'emacsvox-py--submit-message)
            (lambda (&rest arguments)
              (setq submission arguments))))
        (emacsvox--advice-py-mark-def-or-class-after))
      (should
       (equal
        submission
        '("Marked block containing 2 lines"
          (:role code-construct :events (code-selection-created)
           :syntax-role construct)
          state-change))))))

(ert-deftest emacsvox-py-mark-checks-the-selection ()
  "Read the block size only when the command selected text."
  (with-temp-buffer
    (python-mode)
    (insert "class Tree:\n    def fruit(self):\n        return 1\n")
    (search-backward "return")
    (let ((out (emacsvox-test--command-output #'py-mark-class)))
      (should (= (count-lines (region-beginning) (region-end)) 3))
      (should (string-search "Marked block containing 3 lines" (car out)))
      (should (= 1 (length (cadr out)))))
    (deactivate-mark)
    (goto-char (point-min))
    (should-not (cadr (emacsvox-test--command-output #'py-mark-if-block)))
    (should (= (mark t) (point)))))

(ert-deftest emacsvox-py-visible-process-output-is-native ()
  "Visible Python Mode process output is submitted from the process buffer."
  (let* ((buffer (generate-new-buffer " *emacsvox-py-output*"))
         (process
          (make-pipe-process
           :name "emacsvox-py-output"
           :buffer buffer
           :noquery t))
         (emacsvox-comint-autospeak t)
         submission)
    (unwind-protect
        (cl-letf
            (((symbol-function 'get-buffer-window)
              (lambda (&rest _) (selected-window)))
             ((symbol-function 'emacsvox-py--submit-text)
              (lambda (&rest arguments)
                (setq submission arguments))))
          (should
           (eq
            'filtered
            (emacsvox--advice-py-process-filter-around
             (lambda (_process output)
               (with-current-buffer buffer
                 (goto-char (point-max))
                 (insert output))
               'filtered)
             process "result\n"))))
      (when (process-live-p process)
        (delete-process process))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))
    (should
     (equal
      submission
      '("result\n"
        (:role command-output
         :events (command-output-received)
         :command-interaction-kind repl)
        continuous)))))

(ert-deftest emacsvox-py-help-content-is-native ()
  "Read only this reply and its Help cue, leaving the source selected."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (setq-local voice-lock-mode t)
      (insert "Draft only\nPears")
      (goto-char (point-max))
      (overlay-put (make-overlay (- (point) 5) (point)) 'secret t)
      (backward-char 2)
      (let ((source (current-buffer))
            (py-output-buffer (generate-new-buffer " *Python output*"))
            (py-result "Previous result")
            (emacsvox-speak-messages nil))
        (unwind-protect
            (progn
              (with-current-buffer py-output-buffer (insert "Old transcript\n"))
              (cl-letf (((symbol-function 'py--help-at-point-intern)
                         (lambda (&rest _)
                           (setq py-result "Python 3\nHelp on Pears\nPears returns fruit. Mute")
                           (with-current-buffer py-output-buffer
                             (insert py-result)
                             (put-text-property (- (point) 4) (point) 'personality 'inaudible))
                           (display-buffer py-output-buffer))))
                (let* ((out (emacsvox-test--command-output #'py-help-at-point))
                       (wire (car out)))
                  (should (eq source (window-buffer)))
                  (should (string-search "returns fruit" wire))
                  (should-not (string-match-p "Draft\\|Old transcript\\|Python 3\\|Mute" wire))
                  (emacsvox-test--check-live-only out "Pears")
                  (should (= 1 (length (cadr out))))
                  (should (eq 'documentation
                              (plist-get (emacsvox-aural-concrete-plan-facts (caadr out))
                                         :syntax-role)))))
              (cl-letf (((symbol-function 'py--help-at-point-intern) #'ignore))
                (should-not (cadr (emacsvox-test--command-output #'py-help-at-point)))))
          (kill-buffer py-output-buffer))))))

(ert-deftest emacsvox-py-shell-distinguishes-reuse-and-selection ()
  "Announce a new or selected interpreter without reading the source."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let ((shell (generate-new-buffer "*Orchard interpreter*"))
            (source (current-buffer))
            (emacsvox-speak-messages nil))
        (unwind-protect
            (dolist (case '(start reuse select))
              (switch-to-buffer source)
              (let* ((out (emacsvox-test--command-output
                           (lambda ()
                             (interactive)
                             (let ((ems--interactive-fn-name 'py-shell))
                               (should
                                (eq shell
                                    (emacsvox--advice-py-shell-around
                                     (lambda ()
                                       (pcase case
                                         ('start (make-pipe-process :name "py-test"
                                                                    :buffer shell :noquery t))
                                         ('select (switch-to-buffer shell)))
                                       shell)))))))))
                (if (eq case 'reuse)
                    (should-not (cadr out))
                  (should (string-search "Orchard interpreter" (car out))))))
          (kill-buffer shell))))))

(provide 'emacsvox-py-tests)
;;; emacsvox-py-tests.el ends here

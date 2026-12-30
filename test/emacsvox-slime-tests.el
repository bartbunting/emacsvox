;;; emacsvox-slime-tests.el --- Slime advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'emacsvox-test-speech)
(require 'package)
(package-initialize)
(require 'slime)
(slime-setup '(slime-fancy slime-asdf))
(load (expand-file-name "../lisp/integrations/emacsvox-slime.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-slime-advice-is-current-and-direct ()
  "Current Slime targets use native advice directly."
  (dolist (entry emacsvox-slime--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp target))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-slime-completion-calls-original-once ()
  "Slime completion advice preserves the result and calls once."
  (with-temp-buffer
    (insert "cl")
    (let ((ems--interactive-fn-name 'slime-complete-symbol)
          (calls 0))
      (cl-letf (((symbol-function 'tts-speak) #'ignore)
                ((symbol-function 'emacsvox-speak-completions-if-available)
                 #'ignore))
        (should
         (eq 'completed
             (emacsvox--advice-slime-complete-symbol-around
              (lambda ()
                (cl-incf calls)
                (insert "ear")
                'completed))))
        (should (= calls 1))))))

(defun emacsvox-test--slime-repl ()
  "Set up SLIME with one earlier prompt and no connection or saved history."
  (let ((slime-repl-history-file nil)) (slime-repl-mode))
  (slime-reset-repl-markers)
  (cl-letf (((symbol-function 'slime-lisp-package-prompt-string) (lambda () "FRUIT")))
    (slime-repl-insert-prompt)
    (insert (propertize "(old Peach)\n" 'slime-repl-old-input 1) "32\n")
    (save-excursion
      (search-backward "Peach")
      (overlay-put (make-overlay (point) (+ (point) 5)) 'secret t))
    (slime-mark-input-start)
    (slime-mark-output-start)
    (slime-repl-insert-prompt))
  (setq-local voice-lock-mode t))

(ert-deftest emacsvox-slime-history-protects-multiline-matches ()
  "Keep speech marks through prefix matching, including replacement from mark."
  (dolist (prefix '(nil (4)))
    (with-temp-buffer
      (emacsvox-test--slime-repl)
      (let* ((search "Pears. +Mute")
             (slime-repl-input-history (list (concat search "\nApple")
                                             (concat search "\nOrange")))
             (slime-repl-history-pattern nil) (slime-repl-input-history-position -1)
             (slime-repl-wrap-history nil) (last-command nil)
             (slime-repl-history-use-mark nil)
             (emacsvox-speak-messages t) (inhibit-message nil))
        (when prefix (insert "Kept ") (set-mark (point)))
        (let ((from (point)))
          (insert "Pears. +" (propertize "Mute" 'personality 'inaudible))
          (overlay-put (make-overlay from (+ from 5)) 'secret t))
        (dolist (suffix '("Apple" "Orange"))
          (let ((out (emacsvox-test--command-output #'slime-repl-previous-input prefix)))
            (should (equal (slime-repl-current-input)
                           (concat (when prefix "Kept ") search "\n" suffix)))
            (should (equal slime-repl-history-pattern (concat "^" (regexp-quote search))))
            (should (string-search suffix (nth 2 out)))
            (should (string-search "large-movement" (car out)))
            (should-not (string-search "History item" (car out)))
            (should-not (string-search "Mute" (car out)))
            (emacsvox-test--check-live-only out "Pears")
            (setq last-command 'slime-repl-history-replace)))
        (let ((out (emacsvox-test--command-output #'slime-repl-previous-input prefix)))
          (should-not (string-search "large-movement" (car out)))
          (should-not (string-search "Orange" (car out)))
          (when (display-graphic-p)
            (should (string-search "Beginning of history" (car out)))
            (should-not (string-search "Pears" (prin1-to-string (cdr out))))
            (should-not (string-search "Mute" (car out)))))))))

(ert-deftest emacsvox-slime-return-keeps-to-this-interaction ()
  "Distinguish recalls and incomplete forms from submitted input and results."
  (save-window-excursion
    (dolist (kind '(incomplete pending closing blank result recall))
      (ert-info ((symbol-name kind))
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (emacsvox-test--slime-repl)
          (let ((source (current-buffer)) (slime-repl-input-history nil)
                (slime-repl-read-mode nil) (slime-repl-return-hooks nil)
                (emacsvox-speak-messages t) (inhibit-message nil) sent)
            (pcase kind
              ((or 'incomplete 'closing) (insert "(+ 120 1"))
              ((or 'pending 'result) (insert "(+ 120 1)"))
              ('recall (search-backward "Peach")))
            (cl-letf (((symbol-function 'slime-check-connected) #'ignore)
                      ((symbol-function 'slime-output-buffer) (lambda (&rest _) source))
                      ((symbol-function 'slime-lisp-package-prompt-string) (lambda () "FRUIT"))
                      ((symbol-function 'slime-repl-send-string)
                       (lambda (text &rest _)
                         (setq sent text)
                         (when (eq kind 'result)
                           (slime-repl-insert-result
                            (list :values (propertize "Pears" 'secret t) "121"))))))
              (let* ((command (if (eq kind 'closing)
                                  #'slime-repl-closing-return #'slime-repl-return))
                     (out (emacsvox-test--command-output command))
                     (wire (car out)))
                (if (eq kind 'recall)
                    (emacsvox-test--check-live-only out "Peach")
                  (should-not (string-search "Peach" wire)))
                (if (memq kind '(recall incomplete))
                    (progn
                      (should-not sent)
                      (should-not (string-search "close-object" wire))
                      (when (and (eq kind 'incomplete) (display-graphic-p))
                        (should (string-search "input not complete" wire))))
                  (should (equal sent (if (eq kind 'blank) "\n" "(+ 120 1)\n")))
                  (should (string-search "close-object" wire))
                  (should-not (string-search "120" wire))
                  (should-not (string-search "FRUIT" wire))
                  (when (eq kind 'result)
                    (emacsvox-test--check-live-only out "Pears")
                    (should (string-search "121" wire))))))))))))

(ert-deftest emacsvox-slime-literal-shortcut-obeys-typing-echo ()
  "Use ordinary typing echo when a comma edits the current expression."
  (with-temp-buffer
    (emacsvox-test--slime-repl)
    (insert "(orange")
    (let ((emacsvox-word-echo nil)
          (last-command-event slime-repl-shortcut-dispatch-char))
      (dolist (emacsvox-character-echo '(nil t))
        (let ((wire (car (emacsvox-test--command-output #'slime-handle-repl-shortcut))))
          (should (eq (char-before) last-command-event))
          (should-not (string-search "close-object" wire))
          (should-not (string-search "orange" wire))
          (when (display-graphic-p)
            (if emacsvox-character-echo
                (should (string-search "comma" wire))
              (should-not (string-search "comma" wire)))))))))

(ert-deftest emacsvox-slime-package-feedback-uses-the-new-prompt ()
  "Read the changed prompt without replaying drafts or another buffer."
  (save-window-excursion
    (with-temp-buffer
      (let ((slime-dispatching-connection
             (make-pipe-process :name "slime-package" :buffer (current-buffer) :noquery t)))
        (setf (slime-lisp-package) "FRUIT"
              (slime-lisp-package-prompt-string) "FRUIT")
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (emacsvox-test--slime-repl)
          (insert "Draft")
          (let ((repl (current-buffer)) (answer (propertize "Pears" 'secret t))
                (emacsvox-speak-messages nil))
            (cl-letf (((symbol-function 'slime-output-buffer) (lambda (&rest _) repl))
                      ((symbol-function 'slime-current-package) (lambda () nil))
                      ((symbol-function 'slime-read-package-name) (lambda (&rest _) answer))
                      ((symbol-function 'slime-repl-shortcut-eval)
                       (lambda (&rest _) (list answer answer)))
                      ((symbol-function 'completing-read) (lambda (&rest _) "change-package")))
              (let ((out (emacsvox-test--command-output #'slime-repl-set-package)))
                (should (equal (slime-repl-current-input) "Draft"))
                (should (eobp))
                (should-not (string-search "Draft" (car out)))
                (emacsvox-test--check-live-only out "Pears"))
              (should-not (nth 1 (emacsvox-test--command-output #'slime-repl-set-package)))
              (goto-char slime-repl-input-start-mark)
              (setq answer "Plum")
              (let ((out (emacsvox-test--command-output #'slime-handle-repl-shortcut)))
                (should (string-search "Plum" (car out)))
                (should (= 1 (length (nth 1 out)))))
              (with-temp-buffer
                (switch-to-buffer (current-buffer))
                (insert "Alternate")
                (setq answer "Cherry")
                (let ((wire (car (emacsvox-test--command-output #'slime-repl-set-package))))
                  (should (string-search "Cherry" wire))
                  (should-not (string-search "Alternate" wire))
                  (should-not (string-search "Draft" wire)))))))))))

(ert-deftest emacsvox-slime-definitions-and-prompts-speak-once ()
  "A delegated definition move or prompt jump has one destination."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (lisp-mode)
      (insert "(defun apple ()\n  (print 1))\n(defun orange ()\n  (print 2))\n")
      (let ((emacsvox-speak-messages nil))
        (let ((out (emacsvox-test--command-output #'slime-beginning-of-defun)))
          (should (= 1 (length (nth 1 out))))
          (should (string-search "orange" (car out))))
        (goto-char (point-min))
        (should-not (nth 1 (emacsvox-test--command-output #'slime-beginning-of-defun)))
        (goto-char (point-max))
        (should-not (nth 1 (emacsvox-test--command-output #'slime-end-of-defun)))))
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (emacsvox-test--slime-repl)
      (dolist (command '(slime-repl-previous-prompt slime-repl-beginning-of-defun
                         slime-beginning-of-defun))
        (goto-char (point-max))
        (let ((out (emacsvox-test--command-output command)))
          (should (= 1 (length (nth 1 out))))
          (emacsvox-test--check-live-only out "Peach")
          (should-not (nth 1 (emacsvox-test--command-output command)))))
      (let ((out (emacsvox-test--command-output #'slime-repl-next-prompt)))
        (should (string-search "large-movement" (car out)))
        (should-not (nth 1 (emacsvox-test--command-output #'slime-repl-next-prompt)))))))

(ert-deftest emacsvox-slime-xref-rows-stop-at-the-last-match ()
  "Read each selected result and stay quiet at the boundary."
  (with-temp-buffer
    (let ((slime-xref-next-line-show nil))
      (insert "Header\n" (propertize "apple" 'slime-location '(:error "Missing")) "\n"
              (propertize "orange" 'slime-location '(:error "Broken")) "\n")
      (goto-char (point-min))
      (dolist (word '("apple" "orange"))
        (let ((out (emacsvox-test--command-output #'slime-xref-next-line)))
          (should (= 1 (length (nth 1 out))))
          (should (string-search word (car out)))))
      (should-not (nth 1 (emacsvox-test--command-output #'slime-xref-next-line)))
      (should (string-search "apple" (car (emacsvox-test--command-output #'slime-xref-prev-line))))
      (should-not (nth 1 (emacsvox-test--command-output #'slime-xref-prev-line))))))

(provide 'emacsvox-slime-tests)
;;; emacsvox-slime-tests.el ends here

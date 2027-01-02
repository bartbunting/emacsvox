;;; emacsvox-cider-tests.el --- CIDER advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'ert-x)
(require 'emacsvox-test-speech)
(require 'package)
(package-initialize)
(dolist (feature
         '(cider cider-apropos cider-browse-ns cider-classpath cider-connection
           cider-debug cider-doc cider-eval cider-format cider-inspector
           cider-mode cider-popup cider-repl cider-scratch cider-selector
           cider-stacktrace))
  (require feature))
(load (expand-file-name "../lisp/integrations/emacsvox-cider.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-cider-advice-is-current-and-direct ()
  "Current CIDER targets use native advice directly."
  (dolist (entry emacsvox-cider--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp target))
      (should (advice-member-p function target))))
  (dolist (removed '(cider-visit-error-buffer
                     cider-assoc-buffer-with-connection
                     cider-assoc-project-with-connection
                     cider-close-nrepl-session
                     cider-connection-browser
                     cider-connections-goto-connection
                     cider-debug-defun
                     cider-display-connection-info
                     cider-insert-form-in-repl
                     cider-inspect-defun
                     cider-inspect-form
                     cider-inspect-read-and-inspect
                     -repl-clear-banners))
    (should-not (fboundp removed))))

(ert-deftest emacsvox-cider-feedback-is-target-aware ()
  "Only the matching interactive CIDER command provides feedback."
  (let ((ems--interactive-fn-name 'cider-format-buffer)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push icon events))))
      (emacsvox--advice-cider-format-region-after)
      (emacsvox--advice-cider-format-buffer-after))
    (should (equal events '(task-done)))))

(ert-deftest emacsvox-cider-pretty-printing-uses-current-state ()
  "Pretty-printing feedback uses the CIDER boolean directly."
  (let ((cider-repl-use-pretty-printing t)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push icon events)))
              ((symbol-function 'message)
               (lambda (&rest _) nil)))
      (emacsvox-cider--pretty-printing-feedback))
    (should (equal events '(on)))))

(ert-deftest emacsvox-cider-repl-separates-error-and-output-voices ()
  "Check the voice requested for text emitted through CIDER's REPL."
  (with-temp-buffer
    (cider-repl-mode)
    (cider-repl-reset-markers)
    (cider-repl-emit-stdout (current-buffer) "Result\n")
    (cider-repl-emit-stderr (current-buffer) "Problem\n")
    (let* ((voice-lock-mode t)
           (text (emacsvox-aural-source-substring (point-min) (point-max)))
           (prepared (emacsvox-aural-prepare-text text)))
      (dolist (sample '(("Result" bolden-medium) ("Problem" animate)))
        (let* ((pos (string-search (car sample) prepared))
               (plan (get-text-property pos emacsvox-aural-concrete-plan-property prepared)))
          (should (eq (emacsvox-aural-concrete-content-voice-request
                       (emacsvox-aural-concrete-plan-content plan))
                      (cadr sample))))))))

(defun emacsvox-test--cider-repl ()
  "Set up an offline REPL with one old prompt and an active input area."
  (cider-repl-mode)
  (cider-repl-reset-markers)
  (let ((cider-repl-prompt-function (lambda (ns) (concat ns "> "))))
    (cider-repl--insert-prompt "fruit")
    (insert "(old " (propertize "Peach" 'secret t) ")\n18\n")
    (cider-repl--mark-input-start)
    (cider-repl--insert-prompt "garden"))
  (setq-local voice-lock-mode t))

(ert-deftest emacsvox-cider-history-search-protects-the-prefix ()
  "Keep a prefix protected in both the history status and consecutive matches."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (emacsvox-test--cider-repl)
      (let* ((prefix "Pears. +Mute")
             (cider-repl-input-history (list (concat prefix " Apple") (concat prefix " Fig")))
             (cider-repl-history-pattern nil) (cider-repl-input-history-position -1)
             (cider-repl-wrap-history nil) (last-command nil)
             (inhibit-message nil) (emacsvox-speak-messages t))
        (insert "Pears. +" (propertize "Mute" 'personality 'inaudible))
        (overlay-put (make-overlay cider-repl-input-start-mark
                                   (+ cider-repl-input-start-mark 5))
                     'secret t)
        (dolist (suffix '("Apple" "Fig"))
          (let ((out (emacsvox-test--command-output #'cider-repl-previous-input)))
            (should (equal (cider-repl--current-input) (concat prefix " " suffix)))
            (should (equal cider-repl-history-pattern (concat "^" (regexp-quote prefix))))
            (emacsvox-test--check-live-only out "Pears")
            (should-not (string-search "Mute" (car out)))
            (should (string-search suffix (nth 2 out)))
            (setq last-command 'cider-repl--history-replace)))
        (when (display-graphic-p)
          (let ((out (emacsvox-test--command-output #'cider-repl-previous-input)))
            (should (string-search "Beginning of history" (car out)))
            (should-not (string-search "Pears" (prin1-to-string (cdr out))))
            (should-not (string-search "Mute" (car out)))))))))

(ert-deftest emacsvox-cider-current-session-history-keeps-speech-marks ()
  "Remember speech marks in this session without changing the saved text."
  (with-temp-buffer
    (emacsvox-test--cider-repl)
    (let ((cider-repl-input-history nil) (cider-repl-history-pattern nil)
          (cider-repl-input-history-position -1) (last-command nil))
      (insert "(list " (propertize "Pears" 'secret t) " "
              (propertize "Mute" 'personality 'inaudible) " Apple)")
      (let ((input (cider-repl--current-input)) sent)
        ;; CIDER ignores duplicate entries.  A protected submission
        ;; must keep its marks even when the previous one was plain.
        (setq cider-repl-input-history (list (copy-sequence input)))
        (cl-letf (((symbol-function 'cider-nrepl-send-eval-request)
                   (lambda (text &rest _) (setq sent text))))
          (cider-repl--send-input t))
        (should (equal-including-properties sent "(list Pears Mute Apple)"))
        (should (equal cider-repl-input-history (list input)))
        (ert-with-temp-file file
          (cider-repl--history-write file)
          (with-temp-buffer
            (insert-file-contents file)
            (should (equal-including-properties (list input) (read (current-buffer)))))))
      (cider-repl--insert-prompt "garden")
      (let ((out (emacsvox-test--command-output #'cider-repl-backward-input)))
        (emacsvox-test--check-live-only out "Pears")
        (should-not (string-search "Mute" (car out)))
        (should (string-search "Apple" (nth 2 out)))))))

(ert-deftest emacsvox-cider-repl-prompts-stop-at-the-edge ()
  "Read the destination with one cue, and stay quiet at both ends."
  (with-temp-buffer
    (emacsvox-test--cider-repl)
    (dolist (pair '((cider-repl-previous-prompt . "fruit")
                    (cider-repl-next-prompt . "garden")))
      (let* ((out (emacsvox-test--command-output (car pair)))
             (wire (car out)))
        (should (= 1 (length (nth 1 out))))
        (should (< (string-search "/large-movement." wire) (string-search (cdr pair) wire)))
        (when (eq (car pair) 'cider-repl-previous-prompt)
          (emacsvox-test--check-live-only out "Peach"))
        (should-not (nth 1 (emacsvox-test--command-output (car pair))))))))

(ert-deftest emacsvox-cider-inspection-stops-at-the-last-cause ()
  "Only a change of cause or inspected object gets a movement cue."
  (with-temp-buffer
    (let ((cider-error-buffer (current-buffer))
          (cider-inspector-skip-uninteresting nil))
      (insert (propertize "Cause one\n" 'cause 0)
              (propertize "Cause Pears\n" 'cause 1 'secret t 'cider-value-idx 1))
      (dolist (command '(cider-stacktrace-next-cause cider-inspector-next-inspectable-object))
        (goto-char (point-min))
        (let ((out (emacsvox-test--command-output command)))
          (emacsvox-test--check-live-only out "Pears")
          (should (= 1 (length (nth 1 out))))
          (should (string-search "/select-object." (car out)))
          (should-not (nth 1 (emacsvox-test--command-output command))))))))

(ert-deftest emacsvox-cider-recall-reads-whole-input-once ()
  "Include the first line on recall and keep the boundary message clear."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (emacsvox-test--cider-repl)
      (let ((cider-repl-input-history (list (concat "(fruit " (propertize "Pears" 'secret t)
                                                    "\n   Apple)")))
            (cider-repl-history-pattern nil) (cider-repl-input-history-position -1)
            (cider-repl-wrap-history nil) (last-command nil)
            (inhibit-message nil) (emacsvox-speak-messages t))
        (let ((out (emacsvox-test--command-output #'cider-repl-backward-input)))
          (emacsvox-test--check-live-only out "Pears")
          (should (string-search "Apple" (car out)))
          (should-not (string-search "History item" (car out)))
          (should (= 1 (length (nth 1 out)))))
        (setq last-command 'cider-repl--history-replace)
        (let ((out (emacsvox-test--command-output #'cider-repl-backward-input)))
          (when (display-graphic-p)
            (should (string-search "Beginning of history" (car out))))
          (should-not (string-search "Apple" (car out)))
          (should-not (string-search "/large-movement." (car out))))))))

(ert-deftest emacsvox-cider-return-keeps-to-this-interaction ()
  "An unfinished form or a pending evaluation cannot replay the transcript."
  (save-window-excursion
    (dolist (case '(incomplete pending closing blank result recall))
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (emacsvox-test--cider-repl)
        (let ((cider-repl-input-history nil)
              (emacsvox-speak-messages t) (inhibit-message nil)
              (cider-repl-prompt-function (lambda (_) "garden> ")))
          (pcase case
            ((or 'incomplete 'closing) (insert "(inc 120"))
            ((or 'pending 'result) (insert "(inc 120)"))
            ('recall
             (goto-char (point-min))
             (search-forward "(old")
             (put-text-property (match-beginning 0) (pos-eol) 'cider-old-input 1)))
          (cl-letf (((symbol-function 'cider-nrepl-send-eval-request)
                     (lambda (_input &rest _)
                       (when (eq case 'result)
                         (cider-repl-emit-result (current-buffer) "121" nil)
                         (cider-repl-emit-prompt (current-buffer))))))
            (let* ((target (if (eq case 'closing) #'cider-repl-closing-return #'cider-repl-return))
                   (out (emacsvox-test--command-output target))
                   (wire (car out)))
              (should-not (string-search "fruit" wire))
              (if (eq case 'recall)
                  (emacsvox-test--check-live-only out "Peach")
                (should-not (string-search "Peach" wire)))
              (pcase case
                ('incomplete
                 (should-not (string-search "/close-object." wire))
                 (when (display-graphic-p)
                   (should (string-search "input not complete" wire))))
                ((or 'pending 'closing)
                 (should (string-search "/close-object." wire))
                 (should-not (string-search "120" wire)))
                ('blank (should (string-search "garden" wire)))
                ('result
                 (should (string-search "121" wire))
                 (should-not (string-search "120" wire)))))))))))

(provide 'emacsvox-cider-tests)
;;; emacsvox-cider-tests.el ends here

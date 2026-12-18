;;; emacsvox-eshell-tests.el --- Eshell advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated Eshell advice.

;;; Code:

(require 'ert)
(require 'eshell)
(require 'esh-mode)
(require 'em-hist)
(require 'em-prompt)
(require 'esh-arg)
(require 'em-cmpl)
(require 'em-rebind)
(require 'emacsvox-test-speech)

;; Bind EAT's state dynamically even when running without the package.
(defvar eat-terminal)
(defvar emacsvox-eat--eshell-output-owned-p)

(let ((module
       (expand-file-name
        "../lisp/integrations/emacsvox-eshell.el"
        (file-name-directory (or load-file-name buffer-file-name)))))
  ;; Exercise source even when a compiled integration module exists.
  (load module nil nil))

(defconst emacsvox-test--eshell-selection-after-targets
  '(eshell
    eshell-next-input
    eshell-previous-input
    eshell-next-matching-input
    eshell-previous-matching-input
    eshell-next-matching-input-from-input
    eshell-previous-matching-input-from-input
    eshell-next-prompt
    eshell-previous-prompt
    eshell-forward-matching-input
    eshell-backward-matching-input
    eshell-insert-buffer-name
    eshell-insert-process
    eshell-insert-envvar
    eshell-forward-argument
    eshell-backward-argument
    eshell-copy-old-input
    eshell-get-next-from-history)
  "Eshell selection and movement commands with direct after advice.")

(defconst emacsvox-test--eshell-editing-advice
  '((eshell-delchar-or-maybe-eof
     :around emacsvox--advice-eshell-delchar-or-maybe-eof-around)
    (eshell-delete-backward-char
     :around emacsvox--advice-eshell-delete-backward-char-around)
    (eshell-show-output
     :after emacsvox--advice-eshell-show-output-after)
    (eshell-mark-output
     :after emacsvox--advice-eshell-mark-output-after)
    (eshell-delete-output
     :after emacsvox--advice-eshell-delete-output-after)
    (eshell-kill-input
     :around emacsvox--advice-eshell-kill-input-around)
    (eshell-complete-lisp-symbol
     :around emacsvox--advice-eshell-complete-lisp-symbol-around))
  "Current Eshell editing commands and their direct advice.")

(ert-deftest emacsvox-eshell-selection-advice-is-directly-registered ()
  "Eshell selection advice uses native advice directly."
  (dolist (target emacsvox-test--eshell-selection-after-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (should (fboundp target))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-eshell-history-feedback-is-target-aware ()
  "Only matching interactive Eshell history movement gives feedback."
  (let ((ems--interactive-fn-name 'eshell-next-input)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'eshell-skip-prompt)
               (lambda () (push 'skip-prompt events)))
              ((symbol-function 'emacsvox-speak-line)
               (lambda (&rest arguments)
                 (push (cons 'line arguments) events))))
      (emacsvox--advice-eshell-previous-input-after)
      (emacsvox--advice-eshell-next-input-after))
    (should
     (equal
      (nreverse events)
      '((icon select-object) skip-prompt (line 1))))))

(ert-deftest emacsvox-eshell-insert-process-has-one-feedback-path ()
  "Process insertion produces one selection cue and one spoken line."
  (let ((ems--interactive-fn-name 'eshell-insert-process)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'emacsvox-speak-line)
               (lambda (&rest _) (push 'line events))))
      (emacsvox--advice-eshell-insert-process-after))
    (should
     (equal
      (nreverse events)
      '((icon select-object) line)))))

(ert-deftest emacsvox-eshell-editing-advice-is-directly-registered ()
  "Eshell editing advice is attached directly to current targets."
  (dolist (entry emacsvox-test--eshell-editing-advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp target))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-eshell-emacs31-replacement-targets-and-bindings-exist ()
  "Emacs 31 Eshell uses the current line, completion, and output commands."
  (should (fboundp 'eshell-delete-output))
  (should (eq (symbol-function 'eshell-kill-output) 'eshell-delete-output))
  (should (eq (symbol-function 'eshell-bol) 'beginning-of-line))
  (should (eq (symbol-function 'eshell-pcomplete) 'completion-at-point))
  (should-not (fboundp 'emacsvox--advice-eshell-kill-output-after))
  (with-temp-buffer
    (cl-letf (((symbol-function 'tts-speak) #'ignore)
              ((symbol-function 'emacsvox-icon) #'ignore))
      (eshell-mode))
    (should (eq (key-binding (kbd "C-a")) 'move-beginning-of-line))
    (should (eq (key-binding (kbd "TAB")) 'completion-at-point))
    (should (eq (key-binding (kbd "C-c C-o")) 'eshell-delete-output))))

(ert-deftest emacsvox-eshell-optional-toggle-targets-remain-absent ()
  "Loading Eshell support does not create optional toggle commands."
  (should-not (featurep 'eshell-toggle))
  (should-not (fboundp 'eshell-toggle))
  (should-not (fboundp 'eshell-toggle-cd)))

(defun emacsvox-test--eshell-input (text offset)
  "Set up Eshell's optional input bindings at OFFSET into TEXT."
  (insert "Test $ ")
  (setq-local eshell-last-output-end (copy-marker (point))
              eshell-foreground-command nil eshell-remap-previous-input nil
              voice-lock-mode t tts-punctuation-mode 'none)
  (insert text)
  (goto-char (+ eshell-last-output-end offset))
  (eshell-setup-input-keymap)
  (use-local-map eshell-input-keymap))

(ert-deftest emacsvox-eshell-rebound-input-deletion ()
  "Read what each input binding removes, and keep prompt text out."
  (dolist (case '(("<backspace>" "abcXYZ" 3 -1 "abcYZ" "X")
                  ("<backspace>" "abcXYZ" 3 2 "aXYZ" "bc")
                  ("<backspace>" "abcXYZ" 3 0 "abcXYZ" nil)
                  ("<backspace>" "aQb" 2 nil "ab" "dot" secret)
                  ("<backspace>" "aQb" 2 nil "ab" "Deleted hidden text" fold)
                  ("<backspace>" "aQb" 2 nil "ab" muted mute)
                  ("C-d" "abcXYZ" 3 -1 "abXYZ" "c")
                  ("C-d" "abcXYZ" 3 2 "abcZ" "XY")
                  ("C-d" "abcXYZ" 3 0 "abcXYZ" nil)
                  ("C-d" "aQb" 1 nil "ab" "dot" secret)
                  ("C-d" "aQb" 1 nil "ab" "Deleted hidden text" fold)
                  ("C-d" "aQb" 1 nil "ab" muted mute)))
    (ert-info ((format "%S" case))
      (with-temp-buffer
        (emacsvox-test--eshell-input (nth 1 case) (nth 2 case))
        (let ((start (1+ eshell-last-output-end)) (kill-ring nil)
              (interprogram-cut-function nil))
          (pcase (nth 6 case)
            ('secret (overlay-put (make-overlay start (1+ start)) 'secret ?*))
            ('fold (overlay-put (make-overlay start (1+ start)) 'invisible t))
            ('mute (put-text-property start (1+ start) 'personality 'inaudible)))
          (let ((facts (emacsvox-test--check-deletion
                        'eshell (key-binding (kbd (car case))) (nth 3 case)
                        (concat "Test $ " (nth 4 case)) (nth 5 case))))
            (when facts
              (should (eq 'command-input (plist-get facts :role)))
              (should (eq 'shell (plist-get facts :command-interaction-kind))))))))))

(ert-deftest emacsvox-eshell-rebound-input-boundaries ()
  "An input boundary cannot confirm either deletion or EOF."
  (dolist (key '("<backspace>" "C-d"))
    (with-temp-buffer
      (emacsvox-test--eshell-input "abc" (if (equal key "C-d") 3 0))
      (let ((emacsvox-speak-messages nil) (ring-bell-function #'ignore)
            calls)
        (cl-letf (((symbol-function 'process-send-eof)
                   (lambda (&rest _) (push 'eof calls)))
                  ((symbol-function 'message)
                   (lambda (&rest args) (push args calls))))
          (pcase-let ((`(,wire ,plans . ,_)
                       (emacsvox-test--command-output (key-binding (kbd key)))))
            (should (equal "Test $ abc" (buffer-string)))
            (should-not (string-match-p "EOF" (format "%S%s" calls wire)))
            (should (string-search (if (equal key "C-d")
                                       "End of input" "Beginning of input") wire))
            (should (= 1 (length plans)))
            (dolist (plan plans)
              (let ((facts (emacsvox-aural-concrete-plan-facts plan)))
                (should (eq 'input-boundary (plist-get facts :command-operation)))
                (should (equal '(operation-failed) (plist-get facts :events))))
              (should-not (eq 'deletion (plist-get (emacsvox-aural-concrete-plan-facts plan)
                                                   :edit-operation))))))))))

(ert-deftest emacsvox-eshell-rebound-exit-follows-the-selected-buffer ()
  "Confirm an actual kill or burial.  A veto leaves the shell selected."
  (save-window-excursion
    (dolist (outcome '(killed buried kept))
      (let ((draft (generate-new-buffer "Test draft"))
            (shell (generate-new-buffer "*Test Eshell*"))
            (eshell-kill-on-exit (not (eq outcome 'buried)))
            (emacsvox-speak-messages nil))
        (unwind-protect
            (progn
              (switch-to-buffer draft)
              (setq-local header-line-format "Weekly notes")
              (switch-to-buffer shell)
              (emacsvox-test--eshell-input "" 0)
              (when (eq outcome 'kept)
                (setq-local kill-buffer-query-functions (list #'ignore)))
              (pcase-let ((`(,wire ,plans . ,_)
                           (emacsvox-test--command-output (key-binding (kbd "C-d")))))
                (should-not (string-search "EOF" wire))
                (should (eq (buffer-live-p shell) (not (eq outcome 'killed))))
                (if (eq outcome 'kept)
                    (progn (should (eq shell (window-buffer)))
                           (should-not (string-search "close-object" wire))
                           (should-not plans))
                  (should (eq (window-buffer) draft))
                  (should (string-search "/close-object." wire))
                  (should (< (string-search "/close-object." wire)
                             (string-search (buffer-name draft) wire)
                             (string-search "Weekly notes" wire)))
                  (should (equal '(destination-buffer destination-header)
                                 (mapcar #'emacsvox-aural-concrete-plan-object-id plans)))
                  (should-not (string-search "/close-object." wire
                                             (1+ (string-search "/close-object." wire))))
                  (dolist (plan plans)
                    (should (eq 'eshell
                                (plist-get (emacsvox-aural-concrete-plan-context plan) :module)))
                    (should (equal '(focus-entered)
                                   (plist-get (emacsvox-aural-concrete-plan-facts plan)
                                              :events)))))))
          (when (buffer-live-p shell)
            (with-current-buffer shell (setq-local kill-buffer-query-functions nil))
            (kill-buffer shell))
          (kill-buffer draft))))))

(ert-deftest emacsvox-eshell-rebound-eof-confirms-success-only ()
  "Run Control d on an empty input line with a foreground command."
  (with-temp-buffer
    (emacsvox-test--eshell-input "" 0)
    (setq-local eshell-foreground-command '(command (test-process)))
    (let ((emacsvox-speak-messages t) (inhibit-message nil)
          (command (key-binding (kbd "C-d")))
          calls)
      (should (eq command 'eshell-delchar-or-maybe-eof))
      (cl-letf (((symbol-function 'process-send-eof)
                 (lambda () (push 'sent calls) 'sent)))
        (dotimes (_ 2)
          (pcase-let* ((`(,wire ,plans . ,_) (emacsvox-test--command-output command))
                       (plan (car plans)))
            (should (string-search "Sent EOF" wire))
            (should (= 1 (length plans)))
            (should (eq 'eshell (plist-get (emacsvox-aural-concrete-plan-context plan)
                                           :module)))
            (let ((facts (emacsvox-aural-concrete-plan-facts plan)))
              (should (equal '(command-process-signalled) (plist-get facts :events)))
              (should (eq 'send-eof (plist-get facts :command-operation)))
              (should (eq 'command-interaction (plist-get facts :role)))))))
      (should (equal calls '(sent sent)))
      (cl-letf (((symbol-function 'process-send-eof)
                 (lambda () (user-error "Send failed")))
                ((symbol-function 'emacsvox-aural-submit)
                 (lambda (&rest _) (push 'spoke calls)))
                ((symbol-function 'message)
                 (lambda (&rest _) (push 'message calls))))
        (should-error (call-interactively command) :type 'user-error)
        (should (equal calls '(sent sent)))))))

(defun emacsvox-test--eshell-output (text)
  "Insert one command with output TEXT followed by unfinished input."
  (use-local-map eshell-mode-map)
  (setq-local eshell-modules-list '(eshell-prompt))
  (insert (propertize "Test $ " 'field 'prompt 'rear-nonsticky t))
  (setq-local eshell-last-input-start (copy-marker (point)))
  (insert "Previous command\n")
  (setq-local eshell-last-input-end (copy-marker (point)))
  (insert text)
  (setq-local eshell-last-output-start (copy-marker (point)))
  (insert (propertize "Test $ " 'field 'prompt 'rear-nonsticky t))
  (setq-local eshell-last-output-end (copy-marker (point)))
  (insert "Draft"))

(ert-deftest emacsvox-eshell-kill-input-reports-only-the-actual-range ()
  "Confirm one kill from a draft or an earlier line without reading ahead."
  (save-window-excursion
    (dolist (case '(draft earlier empty protected))
      (ert-info ((symbol-name case))
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (emacsvox-test--eshell-output "Pears\n")
          (let ((kill-ring (list "old")) (interprogram-cut-function nil))
            (pcase case
              ('draft (goto-char (+ 3 eshell-last-output-end)))
              ('earlier (goto-char (+ 3 eshell-last-input-end)))
              ('empty (goto-char eshell-last-output-end))
              ('protected (overlay-put (make-overlay eshell-last-output-end (point)) 'secret ?*)))
            (pcase-let ((`(,wire ,plans ,history ,log)
                         (emacsvox-test--command-output (key-binding (kbd "C-c C-u")))))
              (if (eq case 'empty)
                  (progn
                    (should-not plans)
                    (should-not (string-search "delete-object" wire)))
                (should (string-search "delete-object" wire))
                (should-not (string-match-p "^t \\|Test\\|Pears" wire))
                (dolist (record (list wire history log))
                  (should-not (string-search "Draft" record)))
                (if (eq case 'protected)
                    (should (equal (car kill-ring) "Draft"))
                  (let ((part (if (eq case 'draft) "Dra" "Pea")))
                    (should (equal (car kill-ring) part))
                    (should (string-search part wire))))
                (should (= (length plans) 1))
                (let* ((plan (car plans))
                       (facts (emacsvox-aural-concrete-plan-facts plan)))
                  (should (eq 'eshell (plist-get (emacsvox-aural-concrete-plan-context plan)
                                                 :module)))
                  (should (eq (if (eq case 'earlier) 'command-interaction 'command-input)
                              (plist-get facts :role)))
                  (should (eq 'kill-input (plist-get facts :command-operation)))
                  (should (equal '(object-changed) (plist-get facts :events))))))))))))

(ert-deftest emacsvox-eshell-review-follows-output-and-keeps-mark ()
  "Review the last output even when the mark is missing or in the draft."
  (save-window-excursion
    (dolist (case '(("C-c C-r" nil) ("C-M-l" old) ("C-c C-r" draft)
                    ("C-c C-r" nil (4)) ("C-c C-r" draft nil protected)))
      (ert-info ((format "%S" case))
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (emacsvox-test--eshell-output "Apples\nBananas\n")
          (let* ((start (marker-position eshell-last-input-end))
                 (end (marker-position eshell-last-output-start))
                 (mark (pcase (nth 1 case) ('old (point-min)) ('draft (point-max)))))
            (when mark (push-mark mark t))
            (when (nth 3 case)
              (overlay-put (make-overlay start (+ start 6)) 'secret ?*))
            (pcase-let ((`(,wire ,plans ,history ,diagnostics)
                         (emacsvox-test--command-output (key-binding (kbd (car case)))
                                                        (nth 2 case))))
              (should (= (point) start))
              (should (equal mark (mark t)))
              (when (nth 2 case)
                (should (= start (point-min)))
                (should (= end (point-max))))
              (should (string-search "large-movement" wire))
              (should (string-search "Bananas" wire))
              (unless (nth 3 case) (should (string-search "Apples" wire)))
              (dolist (record (list wire history diagnostics))
                (should-not (string-match-p "Previous\\|Draft" record))
                (when (nth 3 case) (should-not (string-search "Apples" record))))
              (should plans)
              (dolist (plan plans)
                (should (eq 'eshell (plist-get (emacsvox-aural-concrete-plan-context plan)
                                               :module)))
                (let ((facts (emacsvox-aural-concrete-plan-facts plan)))
                  (should (eq 'command-output (plist-get facts :role)))
                  (should (eq 'output-navigation (plist-get facts :command-operation))))))))))))

(ert-deftest emacsvox-eshell-mark-output-stops-before-the-prompt ()
  "Keep the first prompt and the draft outside the marked passage."
  (save-window-excursion
    (dolist (text '("" "Apples"))
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (emacsvox-test--eshell-output text)
        (let* ((emacsvox-speak-messages nil)
               (wire (car (emacsvox-test--command-output (key-binding (kbd "C-c M-o"))))))
          (should (= (point) eshell-last-input-end))
          (should (= (mark t) eshell-last-output-start))
          (should-not (string-match-p "Test\\|Draft" wire))
          (if (string-empty-p text)
              (should-not (string-search "mark-object" wire))
            (should (string-search "mark-object" wire))
            (should (string-search "pples" wire))))))))

(ert-deftest emacsvox-eshell-review-long-output-stays-in-the-window ()
  "The windowful fallback starts at output and keeps the movement cue."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (emacsvox-test--eshell-output
       (concat "First result\n"
               (apply #'concat (make-list (+ 20 (window-body-height)) "More output\n"))
               "Final result\n"))
      (redisplay t)
      (let* ((ems--large-text-size 50)
             (wire (car (emacsvox-test--command-output (key-binding (kbd "C-c C-r"))))))
        (should (string-search "First result" wire))
        (should (< (string-search "large-movement" wire) (string-search "scroll" wire)))
        (should-not (string-search "Final result" wire))
        (should (= (point) eshell-last-input-end))))))

(ert-deftest emacsvox-eshell-output-feedback-is-target-aware ()
  "Only matching interactive output deletion produces its feedback."
  (let ((ems--interactive-fn-name 'eshell-delete-output)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'message)
               (lambda (format-string &rest arguments)
                 (push
                  (list 'message (apply #'format format-string arguments))
                  events))))
      (emacsvox--advice-eshell-show-output-after)
      (emacsvox--advice-eshell-delete-output-after))
    (should
     (equal
      (nreverse events)
      '((icon delete-object) (message "Flushed output"))))))

(ert-deftest emacsvox-eshell-output-defers-to-active-eat-terminal ()
  "Generic Eshell output never duplicates an active EAT screen observer."
  (with-temp-buffer
    (let ((eat-terminal 'embedded-terminal)
          (emacsvox-eat--eshell-output-owned-p nil)
          calls)
      (cl-letf (((symbol-function 'eat-term-live-p)
                 (lambda (terminal)
                   (should (eq terminal eat-terminal))
                   t))
                ((symbol-function 'emacsvox-speak-region)
                 (lambda (&rest arguments) (push arguments calls))))
        (emacsvox-eshell-speak-output)
        (should-not calls)
        (setq eat-terminal nil)
        (setq emacsvox-eat--eshell-output-owned-p t)
        (emacsvox-eshell-speak-output)
        (should-not calls)
        (setq emacsvox-eat--eshell-output-owned-p nil)
        (emacsvox-eshell-speak-output)
        (should (= (length calls) 1))))))

(ert-deftest emacsvox-eshell-dead-eat-terminal-restores-generic-output ()
  "A stale EAT terminal value cannot suppress ordinary Eshell output."
  (with-temp-buffer
    (let ((eat-terminal 'dead-terminal)
          (emacsvox-eat--eshell-output-owned-p nil)
          checked calls)
      (cl-letf (((symbol-function 'eat-term-live-p)
                 (lambda (terminal) (setq checked terminal) nil))
                ((symbol-function 'emacsvox-speak-region)
                 (lambda (&rest arguments) (push arguments calls))))
        (emacsvox-eshell-speak-output))
      (should (eq checked 'dead-terminal))
      (should (= (length calls) 1)))))

(ert-deftest emacsvox-eshell-completion-calls-original-once ()
  "Eshell Lisp completion preserves the result and speaks inserted text."
  (with-temp-buffer
    (insert "ec")
    (let ((ems--interactive-fn-name 'eshell-complete-lisp-symbol)
          (calls 0)
          events)
      (cl-letf (((symbol-function 'tts-speak)
                 (lambda (text) (push (list 'speak text) events)))
                ((symbol-function 'emacsvox-speak-completions-if-available)
                 (lambda () (push 'completions events))))
        (should
         (eq
          (emacsvox--advice-eshell-complete-lisp-symbol-around
           (lambda (&rest _)
             (cl-incf calls)
             (insert "ho")
             'completed))
          'completed)))
      (should (= calls 1))
      (should (equal (nreverse events) '((speak "echo")))))))

(provide 'emacsvox-eshell-tests)
;;; emacsvox-eshell-tests.el ends here

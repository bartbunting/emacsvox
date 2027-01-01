;;; emacsvox-comint-tests.el --- Comint advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated Comint advice.

;;; Code:

(require 'ert)
(require 'comint)
(require 'shell)
(require 'emacsvox-test-speech)

(let ((module
       (expand-file-name
        "../lisp/integrations/emacsvox-comint.el"
        (file-name-directory (or load-file-name buffer-file-name)))))
  ;; Exercise source even when a compiled integration module exists.
  (load module nil nil))

(ert-deftest emacsvox-shell-vertical-structural-arrows-stay-put ()
  "Shell arrows leave point and draft text intact without changing Lisp keys."
  (save-window-excursion
    (with-temp-buffer
      (shell-mode)
      (switch-to-buffer (current-buffer))
      (insert "(echo draft)")
      (dolist (case '(("C-M-<down>" . 1) ("C-M-<up>" . 7)))
        (goto-char (cdr case))
        (execute-kbd-macro (kbd (car case)))
        (should (= (point) (cdr case)))
        (should (equal (buffer-string) "(echo draft)")))))
  (with-temp-buffer
    (emacs-lisp-mode)
    (should (eq (key-binding (kbd "C-M-<down>")) #'down-list))
    (should (eq (key-binding (kbd "C-M-<up>")) #'backward-up-list))))

(defconst emacsvox-test--comint-removed-targets
  '(comint-dynamic-complete comint-kill-output)
  "Comint commands absent from Emacs 31.")

(ert-deftest emacsvox-comint-obsolete-targets-remain-absent ()
  "The integration must not recreate commands removed before Emacs 31."
  (dolist (target emacsvox-test--comint-removed-targets)
    (should-not (fboundp target))))

(ert-deftest emacsvox-comint-emacs31-replacement-targets-exist ()
  "Current completion and output-deletion facilities are available."
  (dolist (target
           '(completion-at-point
             comint-completion-at-point
             comint-delete-output))
    (should (fboundp target)))
  (with-temp-buffer
    (comint-mode)
    (should
     (equal completion-at-point-functions
            '(comint-completion-at-point t)))
    (should (eq (key-binding (kbd "TAB")) 'indent-for-tab-command))
    (should (eq (key-binding (kbd "C-c C-o")) 'comint-delete-output))))

(ert-deftest emacsvox-comint-registers-command-semantic-vocabulary ()
  "Shell migration facts are registered before integrations submit them."
  (dolist
      (entry
       '((command-interaction role)
         (command-input role)
         (command-output role)
         (command-prompt role)
         (command-interaction-kind attribute)
         (command-operation attribute)
         (command-input-origin attribute)
         (command-submitted event)
         (command-output-received event)
         (command-prompt-ready event)
         (command-process-signalled event)
         (command-process-exited event)
         (command-exit-status attribute)))
    (pcase-let ((`(,id ,kind) entry))
      (let ((semantic (emacsvox-aural-semantic id)))
        (should semantic)
        (should (eq (emacsvox-aural-semantic-kind semantic) kind))))))

(ert-deftest emacsvox-comint-context-distinguishes-shell-from-shared-comint ()
  "Shell buffers and generic Comint buffers expose distinct module context."
  (with-temp-buffer
    (comint-mode)
    (should (eq emacsvox-aural-module 'comint))
    (should
     (equal
      (emacsvox-comint-facts
       'command-input 'focus-entered 'history-navigation
       '(:command-input-origin history))
      '(:role command-input
        :command-interaction-kind repl
        :events (focus-entered)
        :command-operation history-navigation
        :command-input-origin history))))
  (with-temp-buffer
    (shell-mode)
    (should (eq emacsvox-aural-module 'shell))
    (should
     (equal
      (emacsvox-comint-facts 'command-prompt 'command-prompt-ready)
      '(:role command-prompt
        :command-interaction-kind shell
        :events (command-prompt-ready))))))

(defconst emacsvox-test--comint-navigation-history-after-targets
  '(comint-history-isearch-backward
    comint-history-isearch-backward-regexp
    comint-show-output
    comint-show-maximum-output
    comint-copy-old-input)
  "Comint navigation and history commands with direct after advice.")

(defconst emacsvox-test--comint-history-around-targets
  '(comint-next-input
    comint-next-matching-input
    comint-previous-input
    comint-previous-matching-input
    comint-next-matching-input-from-input
    comint-previous-matching-input-from-input
    comint-get-next-from-history
    comint-restore-input)
  "Comint history commands with direct around advice.")

(ert-deftest emacsvox-comint-navigation-history-advice-is-directly-registered ()
  "Comint navigation and history advice uses native advice directly."
  (dolist (target emacsvox-test--comint-navigation-history-after-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (should (fboundp target))
      (should (fboundp function))
      (should (advice-member-p function target))))
  (dolist (target emacsvox-test--comint-history-around-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-around" target))))
      (should (fboundp target))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-comint-navigation-feedback-is-target-aware ()
  "Do not speak for Lisp callers or for a Shell motion at the boundary."
  (emacsvox-test--with-comint-output
   'shell-mode "Apples\nTest $ "
   (lambda ()
     (insert "; echo Lime")
     (should-not (nth 1 (emacsvox-test--command-output 'shell-forward-command)))
     (let ((end (point)))
       (should-not (nth 1 (emacsvox-test--command-output
                           (lambda () (interactive) (shell-backward-command 1)))))
       (should (< (point) end)))
     (let ((out (emacsvox-test--command-output 'shell-backward-command)))
       (should (= (point) (process-mark (get-buffer-process (current-buffer)))))
       (should (= 1 (length (nth 1 out))))
       (should (< (string-search "/item." (car out)) (string-search "Lime" (car out)))))
     (should-not (nth 1 (emacsvox-test--command-output 'shell-backward-command)))
     (let ((out (emacsvox-test--command-output 'shell-forward-command nil 2)))
       (should (= (point) (point-max)))
       (should (= 1 (length (nth 1 out)))))
     (let* ((last-command nil)
            (out (emacsvox-test--command-output 'comint-bol-or-process-mark)))
       (should (string-search "select-object" (car out)))
       (should-not (nth 1 (emacsvox-test--command-output 'comint-bol-or-process-mark)))))))

(ert-deftest emacsvox-comint-prompt-feedback-follows-the-last-move ()
  "Report the selected command once, with no cue on a repeated boundary."
  (dolist (mode '(comint-mode shell-mode))
    (emacsvox-test--with-comint-output
     mode "Result\nTest $ "
     (lambda ()
       (let* ((process (get-buffer-process (current-buffer)))
              (voice-lock-mode t)
              (start (marker-position comint-last-input-start)))
         (overlay-put (make-overlay start (+ start 8)) 'secret t)
         (put-text-property (+ start 9) (+ start 16) 'personality 'inaudible)
         (comint-send-input)
         (comint-output-filter process "Next\nTest $ ")
         (goto-char (point-max))
         (should-not (nth 1 (emacsvox-test--command-output 'comint-next-prompt)))
         (let* ((out (emacsvox-test--command-output 'comint-previous-prompt nil 2))
                (wire (car out))
                (facts (emacsvox-aural-concrete-plan-facts (car (nth 1 out)))))
           (should (= start (point)))
           (should (= 1 (length (nth 1 out))))
           (should (eq 'prompt-navigation (plist-get facts :command-operation)))
           (should (< (string-search "/item." wire) (string-search "Previous" wire)))
           (should-not (string-match-p "Draft\\|Test\\|command" wire))
           (emacsvox-test--check-live-only out "Previous"))
         (should-not (nth 1 (emacsvox-test--command-output 'comint-previous-prompt)))
         (let ((out (emacsvox-test--command-output 'comint-next-prompt 2)))
           (should (= (point-max) (point)))
           (should (string-search "Test" (car out)))))))))

(ert-deftest emacsvox-comint-navigation-has-one-semantic-boundary ()
  "Shell command navigation queues its cue alongside speech in one transaction."
  (with-temp-buffer
    (shell-mode)
    (let ((ems--interactive-fn-name 'shell-forward-command)
          boundaries
          events)
      (cl-letf
          (((symbol-function 'emacsvox-aural-call-with-submission)
            (lambda (function &rest arguments)
              (push
               (list
                (plist-get arguments :facts)
                (plist-get arguments :module)
                (plist-get arguments :occasion))
               boundaries)
              (apply function (plist-get arguments :arguments))))
           ((symbol-function 'emacsvox-speak--present-physical-line)
            (lambda (argument actions)
              (push
               (list
                'line argument
                (mapcar
                 (lambda (action)
                   (list
                    (emacsvox-aural-compatibility-action-value action)
                    (emacsvox-aural-compatibility-action-phase action)))
                 actions))
               events)))
           ((symbol-function 'emacsvox-icon)
            (lambda (icon)
              (ert-fail (format "Escaped Comint icon: %S" icon)))))
        (insert "echo Pears; echo Lime")
        (goto-char (point-min))
        (shell-forward-command 1)
        (should (looking-at " echo Lime")))
      (should
       (equal
        boundaries
        '(((:role command-input
            :command-interaction-kind shell
            :events (focus-entered)
            :command-operation command-navigation
            :command-input-origin current)
           shell navigation))))
      (should
       (equal
        (nreverse events)
        '((line nil ((item before)))))))))

(ert-deftest emacsvox-comint-history-navigation-keeps-line-cue-phases ()
  "History line cues enter the same physical-line submission in order."
  (dolist
      (case
       '((comint-history-isearch-backward select-object before)
         (comint-history-isearch-backward-regexp select-object before)))
    (pcase-let ((`(,target ,icon ,phase) case))
      (let ((ems--interactive-fn-name target)
            (comint-save-input-ring-index 0)
            (comint-input-ring-index 0)
            observed)
        (cl-letf
            (((symbol-function 'comint-bol-or-process-mark) #'ignore)
             ((symbol-function 'comint-line-beginning-position)
              (lambda () (point)))
             ((symbol-function 'comint-bol) #'ignore)
             ((symbol-function 'emacsvox-comint--present-line-feedback)
              (lambda (facts occasion value action-phase &optional argument)
                (setq
                 observed
                 (list facts occasion value action-phase argument)))))
          (funcall
           (intern (format "emacsvox--advice-%s-after" target))))
        (should (eq (nth 1 observed) 'navigation))
        (should (eq (nth 2 observed) icon))
        (should (eq (nth 3 observed) phase))
        (should (= (nth 4 observed) 1))
        (should
         (eq
          (plist-get (car observed) :command-operation)
          'history-navigation))))))

(ert-deftest emacsvox-comint-history-navigation-silences-position-message ()
  "Leave unrelated messages and the command return value alone."
  (let ((ems--interactive-fn-name 'comint-next-input)
        (emacsvox-speak-messages t) (inhibit-message nil) events)
    (cl-letf (((symbol-function 'message)
               (lambda (format-string &rest arguments)
                 (push (list (apply #'format format-string arguments)
                             inhibit-message emacsvox-speak-messages)
                       events)))
              ((symbol-function 'emacsvox-comint--present-history)
               (lambda (target)
                 (push (list target inhibit-message emacsvox-speak-messages) events))))
      (should
       (eq (emacsvox--advice-comint-next-input-around
            (lambda (index)
              (message "History item: %d" index)
              (message "Input restored")
              (message "Still connected")
              'stock-result)
            3)
           'stock-result)))
    (should (equal (nreverse events)
                   '(("History item: 3" t nil)
                     ("Input restored" nil nil)
                     ("Still connected" nil t)
                     (comint-next-input nil t))))))

(ert-deftest emacsvox-comint-history-navigation-preserves-errors ()
  "History errors escape message silencing and do not speak stale input."
  (let ((ems--interactive-fn-name 'comint-previous-input)
        (emacsvox-speak-messages t)
        (inhibit-message nil)
        feedback)
    (cl-letf
        (((symbol-function 'emacsvox-comint--present-history)
          (lambda (&rest _) (setq feedback t))))
      (should-error
       (emacsvox--advice-comint-previous-input-around
        (lambda (&rest _) (user-error "No history")))
       :type 'user-error))
    (should-not feedback)
    (should-not inhibit-message)
    (should emacsvox-speak-messages)))

(ert-deftest emacsvox-comint-history-navigation-leaves-internal-calls-alone ()
  "Noninteractive history calls retain stock messages and skip feedback."
  (let ((ems--interactive-fn-name 'other-command)
        (emacsvox-speak-messages t)
        (inhibit-message nil)
        feedback)
    (cl-letf
        (((symbol-function 'emacsvox-comint--present-history)
          (lambda (&rest _) (setq feedback t))))
      (should
       (equal
        (emacsvox--advice-comint-next-matching-input-around
         (lambda (&rest arguments)
           (list arguments inhibit-message emacsvox-speak-messages))
         "match" 2)
        '(("match" 2) nil t))))
    (should-not feedback)))

(ert-deftest emacsvox-comint-navigation-keeps-line-cue-phases ()
  "Maximum output puts the scroll cue before the destination line."
  (let ((ems--interactive-fn-name 'comint-show-maximum-output) observed)
    (cl-letf (((symbol-function 'emacsvox-comint--present-line-feedback)
               (lambda (facts occasion icon phase &optional arg)
                 (setq observed (list (plist-get facts :command-operation)
                                      occasion icon phase arg)))))
      (emacsvox--advice-comint-show-maximum-output-after))
    (should (equal observed '(output-navigation navigation scroll before nil)))))

(defun emacsvox-test--with-comint-output (mode output function)
  "Run FUNCTION in MODE with OUTPUT from the last command and a draft."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (funcall mode)
      (setq-local comint-prompt-regexp "^Test \\$ "
                  comint-input-sender #'ignore comint-process-echoes nil
                  comint-input-ring-file-name nil emacsvox-comint-autospeak nil)
      (let ((process (make-pipe-process :name "test-comint" :buffer (current-buffer)
                                        :noquery t :sentinel #'ignore)))
        (unwind-protect
            (progn
              (comint-output-filter process "Test $ ")
              (when output
                (insert "Previous command")
                (comint-send-input)
                (comint-output-filter process output))
              (insert "Draft text")
              (funcall function))
          (delete-process process))))))

(ert-deftest emacsvox-comint-copy-input-reads-just-the-insertion ()
  "Leave a draft after the copied text and retain marks in the copy."
  (dolist (mode '(shell-mode comint-mode))
    (dolist (case '(field regexp different empty))
      (ert-info ((format "%s %s" mode case))
        (emacsvox-test--with-comint-output
         mode "Result\nTest $ "
         (lambda ()
           (let* ((voice-lock-mode t)
                  (comint-use-prompt-regexp (eq case 'regexp))
                  (comint-get-old-input
                   (pcase case
                     ('empty (lambda () ""))
                     ('different (lambda () "Other"))
                     (_ comint-get-old-input)))
                  (start (marker-position comint-last-input-start))
                  (prompt (marker-position (process-mark (get-buffer-process (current-buffer))))))
             (goto-char start)
             (overlay-put (make-overlay start (+ start 8)) 'secret t)
             (search-forward "command")
             (put-text-property (match-beginning 0) (point) 'personality 'inaudible)
             (let* ((out (emacsvox-test--command-output 'comint-copy-old-input))
                    (wire (car out))
                    (text (buffer-substring-no-properties prompt (point))))
               (should (looking-at "Draft text"))
               (should-not (string-match-p "Test\\|Draft\\|command" wire))
               (if (eq case 'empty)
                   (progn (should (string-empty-p text)) (should-not (nth 1 out)))
                 (should (= 1 (length (nth 1 out))))
                 (should (string-search "yank-object" wire))
                 (should (eq 'copy-input (plist-get (emacsvox-aural-concrete-plan-facts
                                                     (car (nth 1 out))) :command-operation)))
                 (if (eq case 'different)
                     (progn
                       (should (equal text "Other"))
                       (should (string-search "Other" wire))
                       (should-not (emacsvox-aural--marked-at-p prompt)))
                   (should (equal text "Previous command"))
                   (emacsvox-test--check-live-only out "Previous")
                   (should (emacsvox-aural--marked-at-p prompt))
                   (should (eq 'inaudible (get-text-property (1- (point)) 'personality)))
                   (should-not (get-text-property (point) 'personality))))))))))))

(ert-deftest emacsvox-comint-resubmitted-input-retains-marks ()
  "Sending a previous field keeps its text intact and private on recall."
  (dolist (mode '(shell-mode comint-mode))
    (emacsvox-test--with-comint-output
     mode "Result\nTest $ "
     (lambda ()
       (let* ((comint-input-ring (make-ring 3))
              (voice-lock-mode t)
              (start (marker-position comint-last-input-start))
              sent
              (comint-input-sender (lambda (_process input) (setq sent input))))
         (goto-char start)
         (overlay-put (make-overlay start (+ start 8)) 'secret t)
         (search-forward "command")
         (put-text-property (match-beginning 0) (point) 'personality 'inaudible)
         (emacsvox-test--command-output 'comint-send-input)
         (should (equal "Previous command" sent))
         (should (equal (ring-elements comint-input-ring) (list sent)))
         (should (emacsvox-aural--marked-at-p comint-last-input-start))
         (goto-char (point-max))
         (let ((out (emacsvox-test--command-output 'comint-previous-input)))
           (emacsvox-test--check-live-only out "Previous")
           (should-not (string-search "command" (car out)))))))))

(ert-deftest emacsvox-comint-clear-cues-only-a-real-deletion ()
  "Read the surviving command line with one cue after a successful clear."
  (dolist (mode '(shell-mode comint-mode))
    (emacsvox-test--with-comint-output
     mode "Apples\nTest $ "
     (lambda ()
       (overlay-put (make-overlay (- (point-max) 10) (- (point-max) 5)) 'secret t)
       (let* ((out (emacsvox-test--command-output 'comint-clear-buffer))
              (wire (car out))
              (facts (emacsvox-aural-concrete-plan-facts (car (nth 1 out)))))
         (should (equal "Test $ Draft text" (buffer-string)))
         (should (eq 'clear-buffer (plist-get facts :command-operation)))
         (should (= 1 (length (nth 1 out))))
         (should (< (string-search "delete-object" wire) (string-search "Draft" wire)))
         (should-not (string-search "Apples" wire))
         (emacsvox-test--check-live-only out "Draft"))
       (should-not (nth 1 (emacsvox-test--command-output 'comint-clear-buffer)))
       (should (equal "Test $ Draft text" (buffer-string)))))))

(ert-deftest emacsvox-comint-review-reads-only-the-last-output ()
  "Use the result boundaries even when the old point is inside the output."
  (dolist (case '(draft previous repeat protected regexp))
    (ert-info ((symbol-name case))
      (emacsvox-test--with-comint-output
       'shell-mode "Apples\nBananas\nTest $ "
       (lambda ()
         (pcase case
           ('previous (goto-char (1+ comint-last-input-end)))
           ('repeat (goto-char comint-last-input-end))
           ('protected
            (overlay-put (make-overlay comint-last-input-end (+ comint-last-input-end 6))
                         'secret ?*))
           ('regexp (setq-local comint-use-prompt-regexp t)))
         (let ((old (point)))
           (pcase-let ((`(,wire ,plans ,history ,diagnostics)
                        (emacsvox-test--command-output (key-binding (kbd "C-c C-r")))))
             (should (= old (mark t)))
             (unless (eq case 'regexp) (should (= (point) comint-last-input-end)))
             (should (< (string-search "large-movement" wire) (string-search "Bananas" wire)))
             (should (string-search "Apples" wire))
             (dolist (record (list wire history diagnostics))
               (dolist (word '("Test $" "Draft" "Previous command"))
                 (should-not (string-search word record))))
             (when (eq case 'protected)
               (emacsvox-test--check-live-only (list wire plans history diagnostics) "Apples"))
             (should plans)
             (dolist (plan plans)
               (should (eq 'shell (plist-get (emacsvox-aural-concrete-plan-context plan)
                                             :module)))
               (let ((facts (emacsvox-aural-concrete-plan-facts plan)))
                 (should (eq 'command-output (plist-get facts :role)))
                 (should (eq 'output-navigation (plist-get facts :command-operation))))))))))))

(ert-deftest emacsvox-comint-review-preserves-partial-results ()
  "Read an unfinished line and a result joined to a known prompt."
  (dolist (output '("PearsTest $ " "Pears" "Pears\n"))
    (emacsvox-test--with-comint-output
     'comint-mode output
     (lambda ()
       (let ((wire (car (emacsvox-test--command-output (key-binding (kbd "C-c C-r"))))))
         (should (string-search "Pears" wire))
         (should-not (string-match-p "Draft\\|Test" wire)))))))

(ert-deftest emacsvox-comint-review-keeps-empty-results-out-of-the-draft ()
  "A silent command or a new prompt has no result to review."
  (dolist (mode '(shell-mode comint-mode))
    (dolist (output '(nil "" "Test $ "))
      (emacsvox-test--with-comint-output
       mode output
       (lambda ()
         (let ((emacsvox-speak-messages nil))
           (dotimes (_ 2)
             (let ((old (point)))
               (pcase-let ((`(,wire ,plans . ,_)
                            (emacsvox-test--command-output (key-binding (kbd "C-c C-r")))))
                 (should (= old (mark t)))
                 (should (string-search "No output" wire))
                 (should-not (string-match-p "Test\\|Draft\\|Previous\\|large-movement" wire))
                 (should (= 1 (length plans)))
                 (let ((facts (emacsvox-aural-concrete-plan-facts (car plans))))
                   (should (eq 'output-navigation (plist-get facts :command-operation)))
                   (should (equal '(operation-failed) (plist-get facts :events)))))))))))))

(ert-deftest emacsvox-comint-review-respects-narrowing ()
  "Keep review inside the accessible part of a result."
  (emacsvox-test--with-comint-output
   'shell-mode "Apples\nBananas\nCherries\nTest $ "
   (lambda ()
     ;; Field-based motion requires the original input end to be accessible.
     (setq-local comint-use-prompt-regexp t)
     (narrow-to-region (+ comint-last-input-end 7) (+ comint-last-input-end 15))
     (let ((wire (car (emacsvox-test--command-output (key-binding (kbd "C-c C-r"))))))
       (should (string-search "Bananas" wire))
       (should-not (string-match-p "Apples\\|Cherries" wire))))))

(ert-deftest emacsvox-comint-review-bounds-large-results ()
  "Read one screen from the result with the usual movement and scroll cues."
  (skip-unless (display-graphic-p))
  (emacsvox-test--with-comint-output
   'shell-mode
   (concat "First result\n"
           (apply #'concat (make-list (+ 20 (window-body-height)) "More output\n"))
           "Final result\nTest $ ")
   (lambda ()
     (redisplay t)
     (let* ((ems--large-text-size 50)
            (wire (car (emacsvox-test--command-output (key-binding (kbd "C-c C-r"))))))
       (should (string-search "First result" wire))
       (should (< (string-search "large-movement" wire) (string-search "scroll" wire)))
       (should-not (string-match-p "Final result\\|Draft" wire))
       (should (= (point) comint-last-input-end))))))

(ert-deftest emacsvox-comint-blank-output-has-a-line-condition ()
  "A result that is just a line break gets both navigation and line feedback."
  (dolist (mode '(shell-mode comint-mode))
    (emacsvox-test--with-comint-output
     mode "\nTest $ "
     (lambda ()
       (pcase-let ((`(,wire (,plan) . ,_)
                    (emacsvox-test--command-output (key-binding (kbd "C-c C-r")))))
         (should (string-search "large-movement" wire))
         (should-not (string-match-p "No output\\|Test\\|Draft" wire))
         (let ((facts (emacsvox-aural-concrete-plan-facts plan)))
           (should (eq 'command-output (plist-get facts :role)))
           (should (eq 'empty (plist-get facts :line-condition)))))))))

(ert-deftest emacsvox-comint-clear-empty-output-keeps-the-draft-and-ring ()
  "An empty result or an earlier clear leaves no output to copy."
  (dolist (mode '(shell-mode comint-mode))
    (dolist (text '(nil "" "Apples\n" "*** output flushed ***\n"))
      (ert-info ((format "%S %S" mode text))
        (emacsvox-test--with-comint-output
         mode (and text (concat text "Test $ "))
         (lambda ()
           (let ((kill-ring (list "old")) (interprogram-cut-function nil)
                 (emacsvox-speak-messages nil)
                 (clear (key-binding (kbd "C-c C-o"))))
             (when (and text (not (string-empty-p text)))
               (emacsvox-test--command-output clear '(4))
               (should (equal kill-ring (list text "old"))))
             (let ((before (buffer-string)) (here (point)) (ring (copy-sequence kill-ring)))
               (dolist (prefix '(nil (4)))
                 (pcase-let ((`(,wire (,plan) . ,_)
                              (emacsvox-test--command-output clear prefix)))
                   (should (equal (buffer-string) before))
                   (should (= here (point)))
                   (should (equal ring kill-ring))
                   (should (string-search "No output" wire))
                   (should-not (string-search "delete-object" wire))
                   (should (equal '(operation-failed)
                                  (plist-get (emacsvox-aural-concrete-plan-facts plan)
                                             :events)))))
               (let ((wire (car (emacsvox-test--command-output (key-binding (kbd "C-c C-r"))))))
                 (should (string-search "No output" wire))
                 (should-not (string-search "flushed" wire)))))))))))

(ert-deftest emacsvox-comint-narrowing-must-include-output-and-prompt-to-clear ()
  "Refuse a partial clear without touching the draft, point, mark or kill ring."
  (dolist (mode '(shell-mode comint-mode))
    (dolist (prefix '(nil (4)))
      (dolist (cut '(start end prompt neither))
        (ert-info ((format "%S %S %S" mode prefix cut))
          (emacsvox-test--with-comint-output
           mode "Apples\nBananas\nTest $ "
           (lambda ()
             (let* ((kill-ring (list "old")) (interprogram-cut-function nil)
                    (emacsvox-speak-messages nil)
                    (whole (buffer-string))
                    (start (marker-position comint-last-input-end))
                    (end (marker-position (process-mark (get-buffer-process (current-buffer))))))
               (narrow-to-region (if (eq cut 'start) (1+ start) start)
                                 (pcase cut ('end (+ start 9)) ('prompt (1- end)) (_ end)))
               (goto-char (+ start 3))
               (set-mark (+ start 4))
               (pcase-let ((`(,wire (,plan) . ,_)
                            (emacsvox-test--command-output (key-binding (kbd "C-c C-o"))
                                                           prefix)))
                 (should (buffer-narrowed-p))
                 (if (eq cut 'neither)
                     (progn
                       (should (string-search "Output cleared" wire))
                       (should (equal kill-ring
                                      (if prefix '("Apples\nBananas\n" "old") '("old"))))
                       (widen)
                       (should (string-suffix-p "*** output flushed ***\nTest $ Draft text"
                                                (buffer-string))))
                   (should (= (point) (+ start 3)))
                   (should (= (mark t) (+ start 4)))
                   (widen)
                   (should (equal whole (buffer-string)))
                   (should (equal kill-ring '("old")))
                   (should (string-search "Widen to clear output" wire))
                   (should-not (string-match-p "delete-object\\|Apples\\|Draft" wire))
                   (should (equal '(operation-failed)
                                  (plist-get (emacsvox-aural-concrete-plan-facts plan)
                                             :events)))))))))))))

(ert-deftest emacsvox-comint-clear-includes-the-result-beside-a-known-prompt ()
  "Copy through the last byte without changing the following prompt."
  (dolist (mode '(shell-mode comint-mode))
    (dolist (text '("Pears" "Apples\nPears"))
      (dolist (prefix '(nil (4)))
        (ert-info ((format "%S %S %S" mode text prefix))
          (emacsvox-test--with-comint-output
           mode (concat text "Test $ ")
           (lambda ()
             (let ((kill-ring (list "old")) (interprogram-cut-function nil)
                   (emacsvox-comint-autospeak t))
               (pcase-let ((`(,wire (,plan) . ,_)
                            (emacsvox-test--command-output (key-binding (kbd "C-c C-o"))
                                                           prefix)))
                 (should (string-suffix-p "*** output flushed ***\nTest $ Draft text"
                                          (buffer-string)))
                 (should (equal kill-ring (if prefix (list text "old") '("old"))))
                 (should (string-search "Output cleared" wire))
                 (should-not (string-match-p "Pears\\|Test\\|Draft" wire))
                 (should (eq 'delete-output
                             (plist-get (emacsvox-aural-concrete-plan-facts plan)
                                        :command-operation))))))))))))

(ert-deftest emacsvox-shell-prompt-change-keeps-the-new-prefix ()
  "A longer prompt can end with the old one, even after a split write."
  (pcase-dolist (`(,limit ,change)
                 '((8192 "export PS1='New Test $ '")
                   (4 "export PS1='New Test $ '")
                   (8192 "true; PS1='New Test $ '")
                   (4 "true && declare -x PS1='New Test $ '")
                   (8192 "builtin printf -v PS1 'New Test $ '")
                   (4 "PS1='Test $ '; printf -v PS1 'New Test $ '")))
    (emacsvox-test--with-comint-output
     'shell-mode nil
     (lambda ()
       (let ((proc (get-buffer-process (current-buffer)))
             (emacsvox-comint-autospeak t)
             (emacsvox-comint--pending-string-limit limit)
             (comint-prompt-regexp "^[^$\n]*[$] *")
             (kill-ring (list "old"))
             (interprogram-cut-function nil))
         (delete-region (process-mark proc) (point-max))
         (cl-labels
             ((run (input &rest chunks)
                (goto-char (point-max))
                (insert input)
                (emacsvox-test--command-output
                 (lambda ()
                   (interactive)
                   (call-interactively (key-binding (kbd "RET")))
                   (dolist (chunk chunks) (comint-output-filter proc chunk)))))
              (review ()
                (car (emacsvox-test--command-output (key-binding (kbd "C-c C-r")))))
              (clear ()
                (car (emacsvox-test--command-output (key-binding (kbd "C-c C-o")) '(4)))))
           (dolist (input (list change ""))
             (let* ((result (run input "New " "Test $ "))
                    (facts (mapcar #'emacsvox-aural-concrete-plan-facts (cadr result))))
               (should (string-match-p "New Test" (car result)))
               (should (seq-some (lambda (f) (eq 'command-prompt (plist-get f :role))) facts))
               (should-not (seq-some (lambda (f) (eq 'command-output (plist-get f :role))) facts))
               (should (string-search "No output" (review)))
               (should (string-search "No output" (clear)))
               (should (equal kill-ring '("old")))
               (should (string-suffix-p "New Test $ " (buffer-string)))))
           ;; Quoted assignments are ordinary output.
           (let ((wire (car (run "printf '%s' 'Pears; PS1=Example'"
                                 "Pears; PS1=ExampleNew Test $ "))))
             (should (string-search "Pears" wire))
             (should-not (string-search "New" wire)))
           (should-not (string-search "New" (review)))
           (should (string-search "Output cleared" (clear)))
           (should (equal kill-ring '("Pears; PS1=Example" "old")))
           (should (string-suffix-p "New Test $ " (buffer-string)))
           ;; Keep the changed prompt's line intact, but let the word
           ;; before it through to speech.  The next command is ordinary.
           (run "PS1='Pink New Test $ '; printf Apples" "ApplesPink New Test $ ")
           (should (string-search "Apples" (review)))
           (should (string-search "No output" (clear)))
           (should (string-suffix-p "ApplesPink New Test $ " (buffer-string)))
           (run "printf 'PearsNew '" "PearsNew Pink New Test $ ")
           (should (string-search "Output cleared" (clear)))
           (should (equal kill-ring '("PearsNew " "Pears; PS1=Example" "old")))))))))

(ert-deftest emacsvox-shell-directory-name-is-part-of-the-prompt ()
  "A longer directory can end with the old directory's name."
  (pcase-dolist (`(,limit ,speak) '((8192 t) (4 t) (8192 nil)))
    (emacsvox-test--with-comint-output
     'shell-mode nil
     (lambda ()
       (let ((proc (get-buffer-process (current-buffer)))
             (emacsvox-comint-autospeak speak)
             (emacsvox-comint--pending-string-limit limit)
             (comint-prompt-regexp "^[^$\n]*[$] *")
             (kill-ring '("old"))
             (interprogram-cut-function nil)
             (dirtrack-procfs-mode nil)
             (shell-dirtrack-mode nil))
         (delete-region (process-mark proc) (point-max))
         (cl-labels
             ((run (input directory &rest chunks)
                (goto-char (point-max))
                (insert input)
                (emacsvox-test--command-output
                 (lambda ()
                   (interactive)
                   (call-interactively (key-binding (kbd "RET")))
                   (setq default-directory directory)
                   (dolist (chunk chunks) (comint-output-filter proc chunk)))))
              (clear ()
                (emacsvox-test--command-output (key-binding (kbd "C-c C-o")) '(4))))
           (run "cd Garden" "/Garden/" "Garden$ ")
           (let ((wire (car (run "cd ../RoseGarden" "/RoseGarden/" "Rose" "Garden$ "))))
             (if speak (should (string-search "RoseGarden" wire))
               (should-not (string-search "RoseGarden" wire))))
           (clear)
           (should (equal kill-ring '("old")))
           (should (string-suffix-p "RoseGarden$ " (buffer-string)))
           (run "printf Apple" "/RoseGarden/" "AppleRoseGarden$ ")
           (clear)
           (should (equal kill-ring '("Apple" "old")))
           (should (string-suffix-p "RoseGarden$ " (buffer-string)))
           ;; A filter can recognise a marked name only on the last write.
           (let* ((comint-output-filter-functions
                   (list (lambda (_)
                           (save-excursion
                             (goto-char comint-last-input-end)
                             (when (looking-at "PearsRoseGarden")
                               (overlay-put (make-overlay (point) (+ (point) 5))
                                            'secret t))))))
                  (out (run "cd .." "/PearsRoseGarden/" "Pears" "RoseGarden$ ")))
             (when speak (emacsvox-test--check-live-only out "Pears"))
             (should-not (string-search "Pears" emacsvox-comint--last-prompt))
             (clear)
             (should (equal kill-ring '("Apple" "old")))
             (should (string-suffix-p "PearsRoseGarden$ " (buffer-string))))))))))

(ert-deftest emacsvox-comint-clear-protects-an-uncertain-last-line ()
  "Keep the final line if the prompt was not repeated or could have changed."
  (dolist (case '(new-prompt reset-prompt unfinished))
    (ert-info ((symbol-name case))
      (emacsvox-test--with-comint-output
       'shell-mode (pcase case
                     ('new-prompt "Apples\nPearsNew $ ")
                     ('reset-prompt "Apples\nPearsNew Test $ ")
                     ('unfinished "Apples\nPears"))
       (lambda ()
         (let ((kill-ring (list "old")) (interprogram-cut-function nil))
           (when (eq case 'reset-prompt)
             (save-excursion
               (goto-char comint-last-input-start)
               (insert "PS1='New Test $ '; ")))
           (let* ((end (process-mark (get-buffer-process (current-buffer))))
                  (tail (save-excursion
                          (goto-char end)
                          (forward-line 0)
                          (buffer-substring-no-properties (point) (point-max))))
                  (wire (car (emacsvox-test--command-output (key-binding (kbd "C-c C-o"))
                                                            '(4)))))
             (should (equal kill-ring '("Apples\n" "old")))
             (should (string-suffix-p tail (buffer-string)))
             (should (string-match-p "Pears" tail))
             (should (string-search "Output cleared" wire)))))))))

(ert-deftest emacsvox-comint-copy-after-clear-skips-the-flush-notice ()
  "If another result arrives, copy only that part, including a protected word."
  (emacsvox-test--with-comint-output
   'shell-mode "Apples\n"
   (lambda ()
     (let ((kill-ring (list "old")) (interprogram-cut-function nil)
           (interprogram-paste-function nil)
           (clear (key-binding (kbd "C-c C-o")))
           (proc (get-buffer-process (current-buffer))))
       (emacsvox-test--command-output clear '(4))
       (let ((start (marker-position (process-mark proc))))
         (comint-output-filter proc "Pears\nTest $ ")
         (overlay-put (make-overlay start (+ start 5)) 'secret ?*)
         (let ((wire (car (emacsvox-test--command-output clear '(4)))))
           (should (equal kill-ring '("Pears\n" "Apples\n" "old")))
           (should (string-search "Output cleared" wire))
           (should-not (string-search "Pears" wire))
           (emacsvox-test--check-live-only
            (emacsvox-test--command-output 'emacsvox-speak-current-kill) "Pears")))))))

(ert-deftest emacsvox-comint-clear-output-reports-one-change ()
  "Deleting output must not turn a successful change into a speech error."
  (dolist (mode '(shell-mode comint-mode))
    (dolist (auto '(nil t))
      (emacsvox-test--with-comint-output
       mode "Apples\nBananas\nTest $ "
       (lambda ()
         (let ((emacsvox-comint-autospeak auto)
               (kill-ring (list "old"))
               (interprogram-cut-function nil))
           (pcase-let ((`(,wire ,plans . ,_)
                        (emacsvox-test--command-output (key-binding (kbd "C-c C-o"))
                                                       (and auto '(4)))))
             (should (string-suffix-p "Test $ Draft text" (buffer-string)))
             (should-not (string-search "Apples" (buffer-string)))
             (should (equal (car kill-ring) (if auto "Apples\nBananas\n" "old")))
             (should (eq auto emacsvox-comint-autospeak))
             (should (string-search "Output cleared" wire))
             (should-not (string-match-p "Draft\\|Test" wire))
             (should (string-search "delete-object" wire))
             (should-not (string-match-p "Apples\\|Bananas\\|/item\\." wire))
             (should (= 1 (length plans)))
             (let* ((plan (car plans))
                    (ctx (emacsvox-aural-concrete-plan-context plan))
                    (facts (emacsvox-aural-concrete-plan-facts plan)))
               (should (eq (if (eq mode 'shell-mode) 'shell 'comint) (plist-get ctx :module)))
               (should (eq 'state-change (plist-get ctx :occasion)))
               (should (eq 'command-interaction (plist-get facts :role)))
               (should (eq 'delete-output (plist-get facts :command-operation)))
               (should (equal '(object-changed) (plist-get facts :events)))))))))))

(ert-deftest emacsvox-comint-accumulate-confirms-the-completed-line ()
  "After splitting the draft, confirm just the part above the new line."
  (dolist (case '(split second empty secret))
    (ert-info ((symbol-name case))
      (emacsvox-test--with-comint-output
       'shell-mode "Apples\nTest $ "
       (lambda ()
         (let* ((start (- (point-max) 10))
                (command (key-binding (kbd "C-c SPC"))))
           (goto-char (+ start 5))
           (pcase case
             ('second (insert "\nNext"))
             ('empty (insert "\n"))
             ('secret (overlay-put (make-overlay (+ start 1) (+ start 4)) 'secret ?*)))
           (pcase-let ((`(,wire ,plans ,history ,log)
                        (emacsvox-test--command-output command)))
             (should (string-suffix-p "\n text" (buffer-string)))
             (should (= (point) comint-accum-marker))
             (should (string-search "select-object" wire))
             (should-not (string-match-p "Test\\| text" wire))
             (pcase case
               ('split (should (string-search "Draft" wire)))
               ('empty (should (string-match-p "^t " wire))
                       (should-not (string-search "Draft" wire)))
               ('second (should (string-search "Next" wire))
                        (should-not (string-search "Draft" wire)))
               ('secret (emacsvox-test--check-live-only (list wire plans history log) "raf")))
             (should (= 1 (length plans)))
             (let ((facts (emacsvox-aural-concrete-plan-facts (car plans))))
               (should (eq 'accumulate (plist-get facts :command-operation)))
               (should (eq 'accumulated (plist-get facts :command-input-origin)))
               (should (equal '(object-changed) (plist-get facts :events)))))))))))

(ert-deftest emacsvox-comint-accumulate-leaves-failures-alone ()
  "No line is added or announced when editing is disallowed."
  (emacsvox-test--with-comint-output
   'comint-mode "Apples\nTest $ "
   (lambda ()
     (let* ((buffer-read-only t) presented
            (emacsvox-aural-plan-presented-hook
             (list (lambda (plan) (push plan presented)))))
       (should-error (call-interactively (key-binding (kbd "C-c SPC"))) :type 'buffer-read-only)
       (should (string-suffix-p "Draft text" (buffer-string)))
       (should-not presented)))))

(ert-deftest emacsvox-comint-output-process-advice-is-directly-registered ()
  "Comint output and subprocess advice uses native advice directly."
  (dolist
      (entry
       '((comint-delete-output
          :around emacsvox--advice-comint-delete-output-around)
         (comint-clear-buffer
          :around emacsvox--advice-comint-clear-buffer-around)
         (shell-dirstack-message
          :around emacsvox--advice-shell-dirstack-message-around)
         (comint-output-filter
          :around emacsvox--advice-comint-output-filter-around)
         (comint-quit-subjob
          :after emacsvox--advice-comint-quit-subjob-after)
         (comint-stop-subjob
          :after emacsvox--advice-comint-stop-subjob-after)
         (comint-interrupt-subjob
          :after emacsvox--advice-comint-interrupt-subjob-after)))
    (pcase-let ((`(,target ,where ,function) entry))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-comint-dirstack-message-calls-original-once ()
  "Shell directory-stack reporting preserves one silenced call."
  (let ((calls 0))
    (should
     (eq
      (emacsvox--advice-shell-dirstack-message-around
       (lambda ()
         (cl-incf calls)
         'dirstack-result))
      'dirstack-result))
    (should (= calls 1))))

(defun emacsvox-test--comint-output-chunk
    (buffer process-marker raw-output &optional inserted-output)
  "Run one advised process output chunk in BUFFER.
PROCESS-MARKER is advanced past INSERTED-OUTPUT, which defaults to RAW-OUTPUT."
  (cl-letf (((symbol-function 'process-buffer)
             (lambda (process)
               (should (eq process 'test-process))
               buffer))
            ((symbol-function 'process-mark)
             (lambda (process)
               (should (eq process 'test-process))
               process-marker)))
    (emacsvox--advice-comint-output-filter-around
     (lambda (process output)
       (should (eq process 'test-process))
       (should (equal output raw-output))
       (with-current-buffer buffer
         (goto-char process-marker)
         (insert (or inserted-output raw-output))
         (set-marker process-marker (point)))
       'filter-result)
     'test-process raw-output)))

(ert-deftest emacsvox-comint-output-filter-calls-original-once ()
  "Each process chunk is inserted once before normalized aural submission."
  (with-temp-buffer
    (let ((output-buffer (current-buffer))
          (process-marker (copy-marker (point-min)))
          (emacsvox-comint-output-monitor t)
          (emacsvox-comint-autospeak t)
          (comint-prompt-regexp "\\`never-a-prompt\\'")
          events)
      (cl-letf (((symbol-function 'emacsvox-comint--submit)
                 (lambda (content facts occasion &rest _)
                   (push (list 'submit content facts occasion) events))))
        (should
         (eq
          (emacsvox-test--comint-output-chunk
           output-buffer process-marker "ordinary output\n")
          'filter-result)))
      (should
       (equal
        (nreverse events)
        '((submit
           "ordinary output\n"
           (:role command-output
            :command-interaction-kind repl
            :events (command-output-received))
           continuous)))))))

(ert-deftest emacsvox-comint-output-waits-for-logical-line-boundaries ()
  "Partial process chunks produce one logical output presentation."
  (with-temp-buffer
    (let ((buffer (current-buffer))
          (process-marker (copy-marker (point-min)))
          (emacsvox-comint-output-monitor t)
          (emacsvox-comint-autospeak t)
          (comint-prompt-regexp "\\`never-a-prompt\\'")
          events)
      (cl-letf (((symbol-function 'emacsvox-comint--submit)
                 (lambda (content &rest _)
                   (push content events))))
        (emacsvox-test--comint-output-chunk buffer process-marker "par")
        (should-not events)
        (should (equal emacsvox-comint--pending-output "par"))
        (emacsvox-test--comint-output-chunk
         buffer process-marker "tial\nsecond")
        (should (equal events '("partial\n")))
        (should (equal emacsvox-comint--pending-output "second"))))))

(ert-deftest emacsvox-comint-output-separates-trailing-prompt ()
  "Output and a prompt in one process chunk become separate ordered events."
  (with-temp-buffer
    (let ((buffer (current-buffer))
          (process-marker (copy-marker (point-min)))
          (emacsvox-comint-output-monitor t)
          (emacsvox-comint-autospeak t)
          (comint-prompt-regexp "[$] ")
          events)
      (cl-letf
          (((symbol-function 'emacsvox-comint--submit)
            (lambda (content &rest _)
              (push (list 'output content) events)))
           ((symbol-function 'emacsvox-comint--present-feedback)
            (lambda (facts occasion icon function &rest arguments)
              (push (list 'prompt facts occasion icon) events)
              (apply function arguments))))
        (emacsvox-test--comint-output-chunk
         buffer process-marker "result\n$ "))
      (should
       (equal
        (nreverse events)
        '((output "result\n")
          (prompt
           (:role command-prompt
            :command-interaction-kind repl
            :events (command-prompt-ready))
           notification item))))
      (should (equal emacsvox-comint--last-prompt "$ "))
      (should (equal emacsvox-comint--pending-output "")))))

(ert-deftest emacsvox-comint-output-reassembles-a-split-prompt ()
  "A prompt split across process chunks produces one prompt event."
  (with-temp-buffer
    (let ((buffer (current-buffer))
          (process-marker (copy-marker (point-min)))
          (emacsvox-comint-output-monitor t)
          (emacsvox-comint-autospeak t)
          (comint-prompt-regexp "[$] ")
          events)
      (cl-letf
          (((symbol-function 'emacsvox-comint--submit)
            (lambda (&rest _) (push 'output events)))
           ((symbol-function 'emacsvox-comint--present-feedback)
            (lambda (_facts _occasion icon function &rest arguments)
              (push icon events)
              (apply function arguments))))
        (emacsvox-test--comint-output-chunk buffer process-marker "$")
        (should-not events)
        (emacsvox-test--comint-output-chunk buffer process-marker " "))
      (should (equal events '(item)))
      (should (equal emacsvox-comint--pending-output "")))))

(ert-deftest emacsvox-comint-long-output-preserves-text-and-final-prompt ()
  "Long Unicode lines retain their properties and logical output boundary."
  (dolist (tail '("" "unfinished λ" "SHELL> "))
    (with-temp-buffer
      (let* ((comint-prompt-regexp "SHELL> ")
             (line (propertize (make-string 32768 ?λ) 'face 'bold))
             (result (emacsvox-comint--partition-output
                      (concat line "\n" tail) nil)))
        (should (equal (plist-get result :output) (concat line "\n")))
        (should (eq (get-text-property 0 'face (plist-get result :output)) 'bold))
        (if (equal tail "SHELL> ")
            (progn
              (should (equal (plist-get result :prompt) tail))
              (should (equal emacsvox-comint--pending-output "")))
          (should-not (plist-get result :prompt))
          (should (equal emacsvox-comint--pending-output tail)))))))

(ert-deftest emacsvox-comint-long-output-stays-silent-with-autospeak-off ()
  "Silent process output still inserts a complete long line without feedback."
  (with-temp-buffer
    (let* ((buffer (current-buffer))
           (process-marker (copy-marker (point-min)))
           (emacsvox-comint-autospeak nil)
           (emacsvox-comint-output-monitor t)
           (comint-prompt-regexp "SHELL> ")
           (text (concat (make-string 32768 ?a) "\n")))
      (cl-letf (((symbol-function 'emacsvox-comint--submit)
                 (lambda (&rest _) (ert-fail "Unexpected output speech"))))
        (emacsvox-test--comint-output-chunk buffer process-marker text))
      (should (equal (buffer-string) text))
      (should (equal emacsvox-comint--pending-output "")))))

(ert-deftest emacsvox-comint-long-stream-emits-once-without-losing-text ()
  "Growing unfinished output uses owned storage and emits one complete line."
  (with-temp-buffer
    (let ((comint-prompt-regexp "SHELL> ")
          (chunk (propertize (make-string 4096 ?λ) 'face 'bold)))
      (dotimes (_ 256)
        (should (string-empty-p
                 (plist-get (emacsvox-comint--partition-output chunk nil) :output))))
      (should (= (length (emacsvox-comint--pending-output-text)) (* 256 4096)))
      (let ((accumulator emacsvox-comint--pending-buffer)
            (result (emacsvox-comint--partition-output "\nSHELL> " nil)))
        (should (= (length (plist-get result :output)) (1+ (* 256 4096))))
        (should (eq (get-text-property 0 'face (plist-get result :output)) 'bold))
        (should (equal (plist-get result :prompt) "SHELL> "))
        (should (equal (emacsvox-comint--pending-output-text) ""))
        (should-not (buffer-live-p accumulator))))))

(ert-deftest emacsvox-comint-read-only-prompt-across-output-chunks ()
  "Speak a split line without removing protection from the real transcript."
  (let ((comint-prompt-read-only t))
    (emacsvox-test--with-comint-output
     'comint-mode nil
     (lambda ()
       (let* ((process (get-buffer-process (current-buffer)))
              (emacsvox-comint-autospeak t)
              (emacsvox-comint--pending-string-limit 4)
              (out (emacsvox-test--command-output
                    (lambda ()
                      (interactive)
                      (comint-output-filter process "Cedar")
                      (comint-output-filter process " tree\nTest $ ")))))
         (should (string-search "Cedar tree" (car out)))
         (should (equal "Test $ Cedar tree\nTest $ Draft text" (buffer-string)))
         (should-not (get-text-property (process-mark process) 'read-only))
         (let ((start (- (marker-position (process-mark process)) 7)))
           (should (get-text-property start 'read-only))
           (should-error (delete-region start (1+ start)) :type 'text-read-only)))))))

(ert-deftest emacsvox-comint-accumulator-preserves-chunk-and-prompt-semantics ()
  "Short and incremental assembly agree across all divisions of sample output."
  (dolist (case `((,(concat (make-string 40 ?λ) "\nSHELL> ") nil "SHELL> ")
                  (,(concat (make-string 40 ?a) "$ ") "$ " "[$] ")
                  (,(concat (make-string 40 ?a) "\nunfinished") nil "SHELL> ")
                  (,(concat (make-string 40 ?a) "\n$   ") nil "[$] *")))
    (dotimes (cut (1+ (length (car case))))
      (let (observed)
        (dolist (limit '(8 8192))
          (with-temp-buffer
            (let ((emacsvox-comint--pending-string-limit limit)
                  (emacsvox-comint--last-prompt (nth 1 case))
                  (comint-prompt-regexp (nth 2 case))
                  events)
              (dolist (piece (list (substring (car case) 0 cut) (substring (car case) cut)))
                (let ((result (emacsvox-comint--partition-output piece nil)))
                  (push (list (plist-get result :output) (plist-get result :prompt)
                              (emacsvox-comint--pending-output-text)
                              emacsvox-comint--last-prompt emacsvox-comint--prompt-awaiting-padding)
                        events)))
              (push events observed))))
        (should (equal (car observed) (cadr observed)))))))

(ert-deftest emacsvox-comint-accumulator-cleanup-covers-output-lifecycle ()
  "Replacement, flush, silence, mode changes and buffer death release storage."
  (dolist (operation '(replace flush silent change-mode kill))
    (let ((owner (generate-new-buffer " *comint-accumulator-test*")) accumulator)
      (unwind-protect
          (with-current-buffer owner
            (let ((emacsvox-comint--pending-string-limit 8)
                  (comint-prompt-regexp "SHELL> ")
                  (emacsvox-comint-autospeak t)
                  (emacsvox-comint-output-monitor t)
                  spoken)
              (emacsvox-comint--partition-output "long unfinished output" nil)
              (setq accumulator emacsvox-comint--pending-buffer)
              (should (buffer-live-p accumulator))
              (cl-letf (((symbol-function 'emacsvox-comint--submit)
                         (lambda (text &rest _) (push text spoken))))
                (pcase operation
                  ('replace (emacsvox-comint--partition-output "new\n" t))
                  ('flush
                   (emacsvox-comint--flush-pending-output)
                   (should (equal spoken '("long unfinished output"))))
                  ('silent
                   (setq emacsvox-comint-autospeak nil)
                   (emacsvox-comint--present-process-output "more" "more")
                   (should-not spoken))
                  ('change-mode (fundamental-mode))
                  ('kill (kill-buffer owner))))
              (should-not (buffer-live-p accumulator))))
        (when (buffer-live-p owner) (kill-buffer owner))
        (when (buffer-live-p accumulator) (kill-buffer accumulator))))))

(ert-deftest emacsvox-comint-known-prompt-delimits-non-newline-output ()
  "A known prompt preserves preceding output that has no final newline."
  (with-temp-buffer
    (let ((buffer (current-buffer))
          (process-marker (copy-marker (point-min)))
          (emacsvox-comint-output-monitor t)
          (emacsvox-comint-autospeak t)
          (emacsvox-comint--last-prompt "$ ")
          (comint-prompt-regexp "[$] ")
          events)
      (cl-letf
          (((symbol-function 'emacsvox-comint--submit)
            (lambda (content &rest _)
              (push (list 'output content) events)))
           ((symbol-function 'emacsvox-comint--present-feedback)
            (lambda (_facts _occasion icon function &rest arguments)
              (push (list 'prompt icon) events)
              (apply function arguments))))
        (emacsvox-test--comint-output-chunk
         buffer process-marker "value")
        (should-not events)
        (emacsvox-test--comint-output-chunk
         buffer process-marker "$ "))
      (should
       (equal
        (nreverse events)
        '((output "value") (prompt item)))))))

(ert-deftest emacsvox-comint-carriage-return-replaces-pending-progress ()
  "Carriage-motion output does not speak every overwritten progress value."
  (with-temp-buffer
    (let ((buffer (current-buffer))
          (process-marker (copy-marker (point-min)))
          (emacsvox-comint-output-monitor t)
          (emacsvox-comint-autospeak t)
          (emacsvox-comint--last-prompt "$ ")
          (comint-prompt-regexp "[$] ")
          events)
      (cl-letf
          (((symbol-function 'emacsvox-comint--submit)
            (lambda (content &rest _) (push content events)))
           ((symbol-function 'emacsvox-comint--present-feedback)
            (lambda (_facts _occasion _icon function &rest arguments)
              (apply function arguments))))
        (emacsvox-test--comint-output-chunk
         buffer process-marker "10 percent")
        ;; Model the normalized text left by Comint carriage motion.
        (emacsvox-test--comint-output-chunk
         buffer process-marker "\r20 percent" "20 percent")
        (emacsvox-test--comint-output-chunk
         buffer process-marker "$ "))
      (should (equal events '("20 percent"))))))

(ert-deftest emacsvox-comint-output-submits-normalized-buffer-text ()
  "Autospeech uses post-filter buffer text rather than raw terminal escapes."
  (with-temp-buffer
    (let ((buffer (current-buffer))
          (process-marker (copy-marker (point-min)))
          (emacsvox-comint-output-monitor t)
          (emacsvox-comint-autospeak t)
          (comint-prompt-regexp "\\`never-a-prompt\\'")
          events)
      (cl-letf (((symbol-function 'emacsvox-comint--submit)
                 (lambda (content &rest _) (push content events))))
        (emacsvox-test--comint-output-chunk
         buffer process-marker "\e[31merror\e[0m\n" "error\n"))
      (should (equal events '("error\n"))))))

(ert-deftest emacsvox-comint-output-does-not-backlog-ineligible-speech ()
  "Disabled or unmonitored output is discarded instead of spoken later."
  (with-temp-buffer
    (let ((buffer (current-buffer))
          (process-marker (copy-marker (point-min)))
          (emacsvox-comint-output-monitor nil)
          (emacsvox-comint-autospeak t)
          (comint-prompt-regexp "\\`never-a-prompt\\'")
          events)
      (cl-letf
          (((symbol-function 'window-buffer)
            (lambda (&optional _window) (get-buffer-create " *elsewhere*")))
           ((symbol-function 'emacsvox-comint--submit)
            (lambda (&rest _) (push 'submit events))))
        (emacsvox-test--comint-output-chunk
         buffer process-marker "hidden partial")
        (should-not events)
        (should (equal emacsvox-comint--pending-output ""))
        (setq emacsvox-comint-output-monitor t)
        (emacsvox-test--comint-output-chunk
         buffer process-marker "visible\n"))
      (should (equal events '(submit))))))

(ert-deftest emacsvox-comint-output-survives-a-killed-process-buffer ()
  "A process buffer killed by the original filter does not cause feedback errors."
  (let ((buffer (generate-new-buffer " *emacsvox-dead-comint*"))
        process-marker)
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (setq process-marker (copy-marker (point-min))))
          (cl-letf (((symbol-function 'process-buffer)
                     (lambda (_process) buffer))
                    ((symbol-function 'process-mark)
                     (lambda (_process) process-marker)))
            (should
             (eq
              (emacsvox--advice-comint-output-filter-around
               (lambda (&rest _)
                 (kill-buffer buffer)
                 'filter-result)
               'test-process "final")
              'filter-result))))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(defun emacsvox-test--wait-for-shell-question ()
  "Wait for Shell to finish presenting or discarding a pending question."
  (should emacsvox-comint--question-timer)
  (let ((limit (+ (float-time) 2)))
    (while (and emacsvox-comint--question-timer (< (float-time) limit))
      (accept-process-output nil 0.025)))
  (should-not emacsvox-comint--question-timer))

(ert-deftest emacsvox-shell-questions-without-newlines ()
  "Read one waiting question before the answer, with current speech marks."
  (dolist (emacsvox-comint--pending-string-limit '(8192 3))
    (emacsvox-test--with-comint-output
     'shell-mode nil
     (lambda ()
       (let* ((process (get-buffer-process (current-buffer)))
              (emacsvox-comint-autospeak t)
              (emacsvox-comint-output-monitor nil)
              (out (emacsvox-test--command-output
                    (lambda ()
                      (interactive)
                      (comint-output-filter process "Starting\nChoose ")
                      (should-not emacsvox-comint--question-timer)
                      (let ((start (marker-position (process-mark process))))
                        (comint-output-filter process "Pears Mute: ")
                        (overlay-put (make-overlay start (+ start 5)) 'secret t)
                        (overlay-put (make-overlay (+ start 6) (+ start 10))
                                     'personality 'inaudible))
                      (emacsvox-test--wait-for-shell-question))))
              (wire (car out)))
         (should (length= (split-string wire "Choose") 2))
         (should (< (string-search "Starting" wire) (string-search "Choose" wire)))
         (should-not (string-search "Mute" wire))
         (should-not (string-search "Draft" wire))
         (emacsvox-test--check-live-only out "Pears")
         (let ((next (car (emacsvox-test--command-output
                           (lambda ()
                             (interactive)
                             (comint-output-filter process "Ready?")
                             (emacsvox-test--wait-for-shell-question)
                             (comint-output-filter process "\nDone\nTest $ "))))))
           (should (length= (split-string next "Ready") 2))
           (should (< (string-search "Ready" next) (string-search "Done" next)))
           (should-not (string-match-p "Choose\\|Pears\\|Draft" next)))
         (should-not emacsvox-comint--pending-start)
         (should-not emacsvox-comint--pending-buffer))))))

(ert-deftest emacsvox-shell-discard-obsolete-questions ()
  "Respect input, focus, narrowing and output that arrives before the pause."
  (dolist (case '(input focus monitor off narrowed changed newline continuation other))
    (ert-info ((symbol-name case))
      (emacsvox-test--with-comint-output
       (if (eq case 'other) 'comint-mode 'shell-mode) nil
       (lambda ()
         (let* ((process (get-buffer-process (current-buffer)))
                (emacsvox-comint-autospeak (not (eq case 'off)))
                (emacsvox-comint-output-monitor (eq case 'monitor))
                (out (emacsvox-test--command-output
                      (lambda ()
                        (interactive)
                        (comint-output-filter process "Pick: ")
                        (pcase case
                          ((or 'off 'other) (should-not emacsvox-comint--question-timer))
                          ('input
                           (should emacsvox-comint--question-timer)
                           (run-hooks 'pre-command-hook))
                          ((or 'focus 'monitor)
                           (save-window-excursion
                             (let ((source (current-buffer)))
                               (with-temp-buffer
                                 (set-window-buffer (selected-window) (current-buffer))
                                 (with-current-buffer source
                                   (emacsvox-test--wait-for-shell-question))))))
                          ('narrowed
                           (save-restriction
                             (narrow-to-region (process-mark process) (point-max))
                             (emacsvox-test--wait-for-shell-question)))
                          ('changed
                           (goto-char (point-max)) (insert "typing")
                           (emacsvox-test--wait-for-shell-question))
                          ('newline (comint-output-filter process "\n"))
                          ('continuation (comint-output-filter process "Peach\n"))))))
                (wire (car out)))
           (should-not emacsvox-comint--question-timer)
           (if (memq case '(monitor newline continuation))
               (should (length= (split-string wire "Pick") 2))
             (should-not (string-search "Pick" wire)))
           (when (eq case 'continuation)
             (should (string-search "Peach" wire))
             (should (length= (cadr out) 1)))))))))

(ert-deftest emacsvox-comint-output-follows-the-selected-frame-between-commands ()
  "Keep delayed Shell speech with the visible frame and respect explicit origins."
  (require 'emacsvox-frame-speech)
  (emacsvox-test--with-comint-output
   'shell-mode nil
   (lambda ()
     (let* ((frame (selected-frame))
            (source (get-buffer-process (current-buffer)))
            (desktop (make-pipe-process :name "desktop" :noquery t))
            (attached (make-pipe-process :name "attached" :noquery t))
            (tts-speaker-process desktop) (tts-notify-process nil)
            (tts-program "log-null") (tts-quiet nil)
            (emacsvox-play-program nil) (emacsvox-use-icons nil)
            (emacsvox-comint-autospeak t) (emacsvox-comint-output-monitor nil)
            (emacsvox-aural--pending-deliveries (make-hash-table :test #'equal))
            (emacsvox-aural-presentation-history nil)
            packets)
       (unwind-protect
           (cl-letf (((symbol-function 'tts-voice-reset-code) (lambda () ""))
                     ((symbol-function 'process-send-string)
                      (lambda (proc text) (push (cons proc text) packets))))
             (emacsvox-frame-speech-attach frame attached)
             (cl-flet ((destinations
                        (word)
                        (dolist (worker (list desktop attached))
                          (emacsvox-aural-flush-pending-deliveries worker))
                        (cl-loop for (worker . text) in packets
                                 when (string-search word text) collect worker)))
               (comint-output-filter source "Pears\n")
               (should (equal (destinations "Pears") (list attached)))
               (emacsvox-frame-speech-call nil #'comint-output-filter source "Plums\n")
               (should (equal (destinations "Plums") (list desktop)))
               (save-window-excursion
                 (with-temp-buffer
                   (set-window-buffer (selected-window) (current-buffer))
                   (with-current-buffer (process-buffer source)
                     (let ((emacsvox-comint-output-monitor t))
                       (comint-output-filter source "Apples\n")))))
               (should (equal (destinations "Apples") (list desktop)))
               (dolist (emacsvox-comint--pending-string-limit '(8192 3))
                 (setq packets nil)
                 ;; The first line finishes where it started, including
                 ;; when the same write starts another line or prompt.
                 (comint-output-filter source "Mand")
                 (emacsvox-frame-speech-call nil #'comint-output-filter source "arin\nMelon\n")
                 (emacsvox-frame-speech-call nil #'comint-output-filter source "Apri")
                 (comint-output-filter source "cot\nLime\n")
                 (should (equal (destinations "Mandarin") (list attached)))
                 (should (equal (destinations "Melon") (list desktop)))
                 (should (equal (destinations "Apricot") (list desktop)))
                 (should (equal (destinations "Lime") (list attached)))
                 (setq emacsvox-comint--read-next-prompt t)
                 (comint-output-filter source "T")
                 (emacsvox-frame-speech-call nil #'comint-output-filter source "est $ ")
                 (should (equal (destinations "Test") (list attached)))
                 (comint-output-filter source "Pine")
                 (emacsvox-frame-speech-detach frame)
                 (comint-output-filter source "apple\nOrange\n")
                 (should-not (destinations "Pine"))
                 (should-not (destinations "apple"))
                 (should (equal (destinations "Orange") (list desktop)))
                 (emacsvox-frame-speech-attach frame attached))

               (comint-output-filter source "Pick: ")
               (emacsvox-test--wait-for-shell-question)
               (should (equal (destinations "Pick") (list attached)))
               (comint-output-filter source "Ready?")
               (emacsvox-frame-speech-detach frame)
               (emacsvox-test--wait-for-shell-question)
               (should-not (destinations "Ready"))
               (emacsvox-frame-speech-attach frame attached)
               (comint-output-filter source "Olive")
               (emacsvox-frame-speech-detach frame)
               (emacsvox-comint--flush-pending-output)
               (should-not (destinations "Olive"))
               (emacsvox-frame-speech-attach frame attached)
               (comint-output-filter source "Cherries")
               (delete-process source)
               (emacsvox-comint--handle-process-exit source "closed")
               (should (equal (destinations "Cherries") (list attached)))))
         (emacsvox-frame-speech-detach frame)
         (delete-process desktop)
         (delete-process attached))))))

(ert-deftest emacsvox-comint-process-exit-flushes-output-and-announces-once ()
  "Terminal process state flushes partial output before one close event."
  (let ((buffer (generate-new-buffer " *emacsvox-comint-exit*"))
        process
        (original-calls 0)
        events)
    (unwind-protect
        (progn
          (setq process
                (make-pipe-process
                 :name "emacsvox-comint-exit"
                 :buffer buffer
                 :noquery t))
          (with-current-buffer buffer
            (comint-mode)
            (setq-local emacsvox-comint-autospeak t)
            (setq-local emacsvox-comint-output-monitor t)
            (setq-local emacsvox-comint--pending-output "final partial")
            (set-process-sentinel
             process
             (lambda (_process _event) (cl-incf original-calls)))
            (emacsvox-comint-install-process-sentinel))
          (let ((wrapper (process-sentinel process)))
            (cl-letf
                (((symbol-function 'process-status)
                  (lambda (candidate)
                    (should (eq candidate process))
                    'exit))
                 ((symbol-function 'process-exit-status)
                  (lambda (candidate)
                    (should (eq candidate process))
                    0))
                 ((symbol-function 'emacsvox-comint--submit)
                  (lambda (content facts occasion &rest _)
                    (setq
                     events
                     (append
                      events
                      (list (list 'output content facts occasion))))))
                 ((symbol-function 'emacsvox-comint--present-feedback)
                  (lambda (facts occasion icon function &rest arguments)
                    (setq
                     events
                     (append
                      events
                      (list (list 'exit facts occasion icon))))
                    (apply function arguments))))
              (funcall wrapper process "finished\n")
              (funcall wrapper process "finished\n"))))
          (with-current-buffer buffer
            (should (equal emacsvox-comint--pending-output "")))
          (should (= original-calls 2))
          (should
           (equal
            events
            '((output
               "final partial"
               (:role command-output
                :command-interaction-kind repl
                :events (command-output-received))
               continuous)
              (exit
               (:role command-interaction
                :command-interaction-kind repl
                :events (command-process-exited)
                :command-operation process-exit
                :command-exit-status 0)
               notification close-object))))
      (when (processp process)
        (set-process-sentinel process nil)
        (ignore-errors (delete-process process)))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest emacsvox-comint-process-sentinel-wraps-a-nil-sentinel-once ()
  "Lifecycle installation handles processes without an existing sentinel."
  (let ((buffer (generate-new-buffer " *emacsvox-comint-sentinel*"))
        process)
    (unwind-protect
        (progn
          (setq process
                (make-pipe-process
                 :name "emacsvox-comint-sentinel"
                 :buffer buffer
                 :noquery t))
          (set-process-sentinel process nil)
          (with-current-buffer buffer
            (comint-mode)
            (emacsvox-comint-install-process-sentinel)
            (let ((installed (process-sentinel process)))
              (should (functionp installed))
              (emacsvox-comint-install-process-sentinel)
              (should (eq (process-sentinel process) installed)))))
      (when (processp process)
        (set-process-sentinel process nil)
        (ignore-errors (delete-process process)))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest emacsvox-comint-failed-process-uses-warning-cue ()
  "A signalled command process is distinct from a normal session close."
  (let ((buffer (generate-new-buffer " *emacsvox-comint-failure*"))
        process
        icons)
    (unwind-protect
        (progn
          (setq process
                (make-pipe-process
                 :name "emacsvox-comint-failure"
                 :buffer buffer
                 :noquery t))
          (with-current-buffer buffer
            (comint-mode)
            (setq-local emacsvox-comint-autospeak t)
            (setq-local emacsvox-comint-output-monitor t))
          (cl-letf
              (((symbol-function 'process-status)
                (lambda (_process) 'signal))
               ((symbol-function 'process-exit-status)
                (lambda (_process) 9))
               ((symbol-function 'emacsvox-comint--present-feedback)
                (lambda (_facts _occasion icon function &rest arguments)
                  (push icon icons)
                  (apply function arguments))))
            (emacsvox-comint--handle-process-exit process "killed\n"))
          (should (equal icons '(warn-user))))
      (when (processp process)
        (set-process-sentinel process nil)
        (ignore-errors (delete-process process)))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest emacsvox-comint-split-prompt-drives-procfs-tracking-once ()
  "Directory tracking follows the logical prompt, even with autospeak off."
  (with-temp-buffer
    (shell-mode)
    (let ((emacsvox-comint-autospeak nil)
          (comint-prompt-regexp "[$] ")
          (dirtrack-procfs-mode t)
          (calls 0))
      (cl-letf (((symbol-function 'emacsvox-shell-dirtrack-procfs)
                 (lambda (&optional output)
                   (cl-incf calls)
                   output)))
        (emacsvox-comint--present-process-output "$" "$")
        (should (= calls 1))
        (emacsvox-comint--present-process-output " " " "))
      (should (= calls 1))
      (should (equal emacsvox-comint--last-prompt "$ "))
      (should (equal emacsvox-comint--pending-output "")))))

(ert-deftest emacsvox-shell-procfs-tracking-updates-only-at-a-new-directory ()
  "Procfs tracking changes directory once and preserves its filter argument."
  (with-temp-buffer
    (shell-mode)
    (let ((default-directory "/old/")
          changed-to)
      (cl-letf
          (((symbol-function 'emacsvox-shell--procfs-directory)
            (lambda () "/new/"))
           ((symbol-function 'file-equal-p)
            (lambda (left right)
              (equal left right)))
           ((symbol-function 'cd)
            (lambda (directory)
              (setq changed-to directory
                    default-directory directory))))
        (should
         (equal
          (emacsvox-shell-dirtrack-procfs "unchanged output")
          "unchanged output"))
        (should (equal changed-to "/new/"))
        (setq changed-to nil)
        (emacsvox-shell-dirtrack-procfs)
        (should-not changed-to)))))

(ert-deftest emacsvox-shell-remote-buffers-retain-stock-directory-tracking ()
  "A remote Shell buffer does not replace Shell's own directory tracker."
  (with-temp-buffer
    (cl-letf (((symbol-function 'file-remote-p)
               (lambda (&rest _) "/mock:")))
      (shell-mode))
    (should shell-dirtrack-mode)
    (should-not dirtrack-procfs-mode)
    (should-not
     (memq
      #'emacsvox-shell-dirtrack-procfs
      comint-preoutput-filter-functions))))

(ert-deftest emacsvox-shell-procfs-mode-refuses-an-ineligible-shell ()
  "Manually enabling procfs tracking cannot disable a safe fallback."
  (with-temp-buffer
    (shell-mode)
    (shell-dirtrack-mode 1)
    (cl-letf (((symbol-function
                'emacsvox-shell--procfs-dirtrack-available-p)
               (lambda () nil)))
      (dirtrack-procfs-mode 1))
    (should-not dirtrack-procfs-mode)
    (should shell-dirtrack-mode)))

(ert-deftest emacsvox-comint-completion-history-advice-is-directly-registered ()
  "Comint completion and history-display advice uses native advice directly."
  (dolist
      (entry
       '((comint-dynamic-list-completions
          :around
          emacsvox--advice-comint-dynamic-list-completions-around)
         (comint-dynamic-list-input-ring
          :around
          emacsvox--advice-comint-dynamic-list-input-ring-around)
         (comint-dynamic-list-filename-completions
          :after
          emacsvox--advice-comint-dynamic-list-filename-completions-after)))
    (pcase-let ((`(,target ,where ,function) entry))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-comint-completion-list-layers-on-stock-display ()
  "The accessible list preserves the stock UI without blocking for a key."
  (let ((calls 0)
        events)
    (unwind-protect
        (with-temp-buffer
          (cl-letf (((symbol-function 'display-completion-list)
                     (lambda (completions)
                       (push (list 'display completions) events)))
                    ((symbol-function 'emacsvox-comint--submit)
                     (lambda (text facts occasion &optional icon &rest _)
                       (push
                        (list 'submit text facts occasion icon)
                        events)
                       'completion-result)))
            (should
             (eq
              (emacsvox--advice-comint-dynamic-list-completions-around
               (lambda (completions common-substring)
                 (cl-incf calls)
                 (should (equal common-substring "a"))
                 (with-output-to-temp-buffer "*Completions*"
                   (display-completion-list
                    (sort completions #'string-lessp)))
                 'stock-result)
               (list "zeta" "alpha") "a")
              'stock-result))))
      (when-let* ((buffer (get-buffer "*Completions*")))
        (kill-buffer buffer)))
    (should (= calls 1))
    (should
     (equal
      (nreverse events)
      '((display ("alpha" "zeta"))
        (submit
         "alpha"
         (:role command-interaction
          :command-interaction-kind repl
          :events (focus-entered)
         :command-operation completion)
         navigation help))))))

(ert-deftest emacsvox-comint-input-ring-layers-on-stock-history-ui ()
  "Interactive history uses the stock completion buffer and speaks one entry."
  (let ((comint-input-ring (make-ring 3))
        (ems--interactive-fn-name 'comint-dynamic-list-input-ring)
        (origin (current-buffer))
        (calls 0)
        events)
    (ring-insert comint-input-ring "older")
    (ring-insert comint-input-ring "newer\ncontinued")
    (unwind-protect
        (cl-letf
            (((symbol-function 'emacsvox-comint--submit)
              (lambda (content facts occasion &optional icon &rest _)
                (push (list content facts occasion icon) events))))
          (should
           (eq
            (emacsvox--advice-comint-dynamic-list-input-ring-around
             (lambda ()
               (cl-incf calls)
               (with-output-to-temp-buffer " *Input History*"
                 (display-completion-list
                  (list "newer\ncontinued" "older")))
               ;; The Emacs 31 implementation changes the Lisp current buffer
               ;; while constructing its history UI.
               (set-buffer " *Input History*")
               ;; The advice supplies this event without waiting for input.
               (should
                (eq (read-event) 'emacsvox-comint-nonblocking))
               'stock-history))
            'stock-history)))
      (when-let* ((buffer (get-buffer " *Input History*")))
        (kill-buffer buffer)))
    (should (= calls 1))
    (should (eq (current-buffer) origin))
    (should
     (equal
      events
      '(("newer\ncontinued"
         (:role command-input
          :command-interaction-kind repl
          :events (focus-entered)
          :command-operation history-navigation
          :command-input-origin history)
         navigation help))))))

(ert-deftest emacsvox-comint-input-ring-selects-one-display-path ()
  "Input history replaces the stock UI only for interactive calls."
  (let ((comint-input-ring (make-ring 1))
        (calls 0)
        messages)
    (should
     (eq
      (emacsvox--advice-comint-dynamic-list-input-ring-around
       (lambda ()
         (cl-incf calls)
         'stock-history))
      'stock-history))
    (let ((ems--interactive-fn-name 'comint-dynamic-list-input-ring))
      (cl-letf (((symbol-function 'message)
                 (lambda (format-string &rest arguments)
                   (let ((text (apply #'format format-string arguments)))
                     (push text messages)
                     text))))
        (should
         (equal
          (emacsvox--advice-comint-dynamic-list-input-ring-around
           (lambda ()
             (cl-incf calls)
             'unexpected-stock-history))
          "No history"))))
    (should (= calls 1))
    (should (equal messages '("No history")))))

(ert-deftest emacsvox-comint-input-advice-is-directly-registered ()
  "Comint input advice uses native advice directly."
  (dolist
      (entry
       '((comint-magic-space
          :around emacsvox--advice-comint-magic-space-around)
         (comint-insert-previous-argument
          :around emacsvox--advice-comint-insert-previous-argument-around)
         (comint-delchar-or-maybe-eof
          :around emacsvox--advice-comint-delchar-or-maybe-eof-around)
         (comint-send-eof
          :after emacsvox--advice-comint-send-eof-after)
         (comint-accumulate
          :after emacsvox--advice-comint-accumulate-after)
         (comint-send-input
          :after emacsvox--advice-comint-send-input-after)
         (comint-kill-input
          :around emacsvox--advice-comint-kill-input-around)))
    (pcase-let ((`(,target ,where ,function) entry))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-comint-send-input-announces-one-semantic-lifecycle-event ()
  "Submitting input stops stale speech and cues one frozen command event."
  (with-temp-buffer
    (comint-mode)
    (let ((ems--interactive-fn-name 'comint-send-input)
          (emacsvox-comint--prompt-awaiting-padding t)
          boundaries
          events)
      (cl-letf
          (((symbol-function 'emacsvox-aural-call-with-submission)
            (lambda (function &rest arguments)
              (push
               (list
                (plist-get arguments :facts)
                (plist-get arguments :module)
                (plist-get arguments :occasion))
               boundaries)
              (apply function (plist-get arguments :arguments))))
           ((symbol-function 'tts-stop)
            (lambda (&rest arguments)
              (push (cons 'stop arguments) events)))
           ((symbol-function 'emacsvox-icon)
            (lambda (icon) (push (list 'icon icon) events))))
        (emacsvox--advice-comint-send-input-after))
      (should-not emacsvox-comint--prompt-awaiting-padding)
      (should
       (equal
        boundaries
        '(((:role command-input
            :command-interaction-kind repl
            :events (command-submitted)
            :command-operation submit
            :command-input-origin current)
           comint state-change))))
      (should
       (equal
        (nreverse events)
        '((stop all) (icon more)))))))

(ert-deftest emacsvox-comint-command-lifecycle-is-ordered-and-singular ()
  "One command produces one submit, output, and prompt presentation in order."
  (with-temp-buffer
    (shell-mode)
    (let ((ems--interactive-fn-name 'comint-send-input)
          (emacsvox-comint-autospeak t)
          (emacsvox-comint-output-monitor t)
          (comint-prompt-regexp "[$] ")
          events)
      (cl-letf
          (((symbol-function 'tts-stop)
            (lambda (&rest arguments)
              (push (cons 'stop arguments) events)))
           ((symbol-function 'emacsvox-aural-call-with-submission)
            (lambda (function &rest arguments)
              (push
               (list
                'boundary
                (plist-get arguments :facts)
                (plist-get arguments :module)
                (plist-get arguments :occasion))
               events)
              (apply function (plist-get arguments :arguments))))
           ((symbol-function 'emacsvox-aural-submit)
            (lambda (content &rest arguments)
              (push
               (list
                'submission
                content
                (plist-get arguments :facts)
                (plist-get arguments :module)
                (plist-get arguments :occasion))
               events)))
           ((symbol-function 'emacsvox-icon)
            (lambda (icon)
              (push (list 'icon icon) events))))
        (emacsvox--advice-comint-send-input-after)
        (emacsvox-comint--present-process-output
         "result\n$ " "result\n$ "))
      (should
       (equal
        (nreverse events)
        '((stop all)
          (boundary
           (:role command-input
            :command-interaction-kind shell
            :events (command-submitted)
            :command-operation submit
            :command-input-origin current)
           shell state-change)
          (icon more)
          (submission
           "result\n"
           (:role command-output
            :command-interaction-kind shell
            :events (command-output-received))
           shell continuous)
          (boundary
           (:role command-prompt
            :command-interaction-kind shell
            :events (command-prompt-ready))
           shell notification)
          (icon item)))))))

(ert-deftest emacsvox-comint-magic-space-obeys-typing-echo ()
  "An ordinary space reads at most one word and stays inside the input."
  (emacsvox-test--with-comint-output
   'shell-mode nil
   (lambda ()
     (let ((mark (process-mark (get-buffer-process (current-buffer))))
           (noninteractive nil)
           (post-self-insert-hook '(emacsvox-post-self-insert-hook))
           (last-command-event ?\s))
       (dolist (word '(nil t))
         (dolist (character '(nil t))
           (dolist (input '("" "Apple" "Apple "))
             (let ((emacsvox-word-echo word) (emacsvox-character-echo character))
               (delete-region mark (point-max))
               (insert input)
               (let* ((out (emacsvox-test--command-output #'comint-magic-space 2))
                      (wire (car out))
                      (completed (and word (equal input "Apple"))))
                 (should (string-suffix-p (concat input "  ") (buffer-string)))
                 (should-not (string-search "Test" wire))
                 (should (= (if completed 1 0) (- (length (split-string wire "Apple")) 1)))
                 (should (= (if (and character (not completed)) 1 0)
                            (- (length (split-string wire "space")) 1))))))))))))

(ert-deftest emacsvox-comint-history-expansion-reports-the-edit-once ()
  "A replacement can be the same length as its history reference."
  (emacsvox-test--with-comint-output
   'shell-mode nil
   (lambda ()
     (let ((mark (process-mark (get-buffer-process (current-buffer))))
           (comint-input-autoexpand t)
           (comint-input-ring (make-ring 4))
           (noninteractive nil)
           (post-self-insert-hook '(emacsvox-post-self-insert-hook))
           (last-command-event ?\s)
           (emacsvox-word-echo t) (emacsvox-character-echo t))
       (dolist (input '("id" "echo Pears"))
         (ring-insert comint-input-ring
                      (if (equal input "id") input
                        (concat "echo " (propertize "Pears" 'secret t))))
         (dolist (command '(comint-replace-by-expanded-history comint-magic-space))
           (delete-region mark (point-max))
           (insert "!!")
           (let* ((out (emacsvox-test--command-output command))
                  (wire (car out)))
             (should (equal (buffer-substring-no-properties mark (point-max))
                            (if (eq command 'comint-magic-space) (concat input " ") input)))
             (should (string-search "complete" wire))
             (should (= 1 (- (length (split-string wire input)) 1)))
             (should-not (string-match-p "space\\|History item" wire))
             (when (equal input "echo Pears")
               (emacsvox-test--check-live-only out "Pears"))
             (should (and emacsvox-word-echo emacsvox-character-echo)))))))))

(ert-deftest emacsvox-comint-history-expansion-keeps-the-native-failure ()
  "Do not claim completion or echo the failed reference over the result."
  (emacsvox-test--with-comint-output
   'shell-mode nil
   (lambda ()
     (let ((mark (process-mark (get-buffer-process (current-buffer))))
           (comint-input-autoexpand t)
           (comint-input-ring (make-ring 4))
           (noninteractive nil) (inhibit-message nil)
           (post-self-insert-hook '(emacsvox-post-self-insert-hook))
           (last-command-event ?\s)
           (emacsvox-word-echo t) (emacsvox-character-echo t))
       (ring-insert comint-input-ring "Apple")
       (dolist (input '("!Pears" "!! !Pears"))
         (dolist (speak '(t nil))
           (delete-region mark (point-max))
           (insert input)
           (let* ((emacsvox-last-message nil)
                  (emacsvox-speak-messages speak)
                  (out (emacsvox-test--command-output #'comint-magic-space))
                  (wire (car out)))
             (should (string-suffix-p "!Pears " (buffer-string)))
             (should-not (string-search "complete" wire))
             (if speak
                 (progn (should (= 2 (length (split-string wire "Not found"))))
                        (should-not (string-search "Pears" wire)))
               (should-not (string-search "Not found" wire))))))))))

(ert-deftest emacsvox-comint-magic-space-calls-original-once ()
  "Interactive magic space preserves one original call and its result."
  (with-temp-buffer
    (insert "word")
    (let ((ems--interactive-fn-name 'comint-magic-space)
          (post-self-insert-hook '(emacsvox-post-self-insert-hook))
          (noninteractive nil) (last-command-event ?\s)
          (emacsvox-word-echo t)
          (calls 0)
          events)
      (cl-letf (((symbol-function 'emacsvox-speak-word)
                 (lambda () (push 'word events))))
        (should
         (eq
          (emacsvox--advice-comint-magic-space-around
           (lambda (argument)
             (cl-incf calls)
             (self-insert-command argument)
             'magic-result)
           1)
          'magic-result)))
      (should (= calls 1))
      (should (equal events '(word))))))

(ert-deftest emacsvox-comint-magic-space-programmatic-call-runs-once ()
  "Programmatic magic space remains quiet and calls the original once."
  (with-temp-buffer
    (let ((ems--interactive-fn-name nil)
          (calls 0)
          events)
      (cl-letf (((symbol-function 'emacsvox-speak-word)
                 (lambda () (push 'word events)))
                ((symbol-function 'emacsvox-icon)
                 (lambda (icon) (push icon events))))
        (should
         (eq
          (emacsvox--advice-comint-magic-space-around
           (lambda (_argument)
             (cl-incf calls)
             'programmatic-result)
           1)
          'programmatic-result)))
      (should (= calls 1))
      (should-not events))))

(ert-deftest emacsvox-comint-draft-retains-explicit-speech-properties ()
  "Recall another command and return to a draft with protected or voiced text."
  (dolist (mode '(shell-mode comint-mode))
    (dolist (kind '(secret overlay multiline mute voice regexp search))
      (ert-info ((format "%s, %s" mode kind))
        (emacsvox-test--with-comint-output
         mode "Result\nTest $ "
         (lambda ()
           (let ((comint-input-ring (make-ring 2))
                 (comint-use-prompt-regexp (eq kind 'regexp))
                 (emacsvox-speak-messages nil)
                 (voice-lock-mode t)
                 (last-command nil))
             (ring-insert comint-input-ring "echo Public")
             (insert (if (eq kind 'multiline) "\nNext " " "))
             (let ((start (point)))
               (insert "Blue")
               (pcase kind
                 ('overlay (overlay-put (make-overlay start (point)) 'secret ?*))
                 ('voice (put-text-property start (point) 'personality 'voice-animate))
                 ('mute (put-text-property start (point) 'personality 'inaudible))
                 (_ (put-text-property start (point) 'secret ?*)))
               (let ((before (buffer-substring-no-properties (point-min) (point-max))))
                 (if (eq kind 'search)
                     (progn (comint-goto-input 0) (comint-goto-input nil))
                   (emacsvox-test--command-output (key-binding (kbd "M-p")))
                   (should (string-suffix-p "echo Public" (buffer-string)))
                   (pcase-let ((`(,wire ,_ ,history ,log)
                                (emacsvox-test--command-output (key-binding (kbd "M-n")))))
                     (if (eq kind 'mute)
                         (should-not (string-search "Blue" wire))
                       (should (string-search "Blue" wire)))
                     (unless (memq kind '(mute voice))
                       (dolist (record (list history log))
                         (should-not (string-search "Blue" record))))))
                 (should (equal before (buffer-substring-no-properties (point-min) (point-max)))))
               (pcase-let ((`(,wire ,_ ,history ,log)
                            (emacsvox-test--command-output #'emacsvox-speak-line)))
                 (pcase kind
                   ('voice
                    (should (eq 'voice-animate (get-text-property start 'personality)))
                    (should (string-search "Blue" wire)))
                   ('mute (should-not (string-search "Blue" wire)))
                   (_ (emacsvox-test--check-live-only (list wire nil history log) "Blue"))))
               (insert-and-inherit "More")
               (should-not (get-text-property (1- (point)) 'emacsvox-aural--password-source))
               (should-not (get-text-property (1- (point)) 'personality))))))))))

(ert-deftest emacsvox-comint-draft-keeps-the-readers-text-and-leaves-overlays-behind ()
  "A temporary voice or a different draft must not mark restored text."
  (dolist (custom '(nil t))
    (emacsvox-test--with-comint-output
     'comint-mode nil
     (lambda ()
       (let* ((comint-input-ring (make-ring 2))
              (comint-get-old-input
               (if custom (lambda () "Other text") comint-get-old-input))
              (overlay (make-overlay (- (point-max) 4) (point-max))))
         (if custom
             (overlay-put overlay 'secret ?*)
           (overlay-put overlay 'personality 'voice-animate))
         (ring-insert comint-input-ring "Public")
         (emacsvox-test--command-output (key-binding (kbd "M-p")))
         (delete-overlay overlay)
         (let ((wire (car (emacsvox-test--command-output (key-binding (kbd "M-n"))))))
           (should (string-search (if custom "Other text" "Draft text") wire))
           (should-not (get-text-property (1- (point)) 'personality))
           (should-not (get-text-property (1- (point)) 'emacsvox-aural--password-source))))))))

(ert-deftest emacsvox-comint-history-empty-entry ()
  "An empty history match still gets the item cue and keeps the draft."
  (emacsvox-test--with-comint-output
   'comint-mode nil
   (lambda ()
     (let ((comint-input-ring (make-ring 2)))
       (ring-insert comint-input-ring "Other")
       (ring-insert comint-input-ring "")
       (cl-letf (((symbol-function 'comint-regexp-arg) (lambda (&rest _) '("^$" 1))))
         (let ((out (emacsvox-test--command-output 'comint-previous-matching-input)))
           (should (eq 0 comint-input-ring-index))
           (should (equal "Test $ " (buffer-string)))
           (should (= 1 (length (cadr out))))
           (should (string-search "/item." (car out)))
           (should-not (string-match-p "Draft\\|Other\\|Input restored" (car out)))))
       (should (string-search
                "Draft text" (car (emacsvox-test--command-output 'comint-restore-input))))))))

(ert-deftest emacsvox-comint-history-direct-restoration-needs-a-draft ()
  "The direct command confirms restoration once, even with messages off."
  (emacsvox-test--with-comint-output
   'comint-mode nil
   (lambda ()
     (let ((comint-input-ring (make-ring 2)) (emacsvox-speak-messages nil))
       (ring-insert comint-input-ring "echo Oranges")
       (emacsvox-test--command-output (key-binding (kbd "M-p")))
       (pcase-let ((`(,wire ,plans . ,_) (emacsvox-test--command-output #'comint-restore-input)))
         (should (string-suffix-p "Draft text" (buffer-string)))
         (should (< (string-search "/item." wire)
                    (string-search "Input restored" wire)
                    (string-search "Draft text" wire)))
         (should-not (string-search "Oranges" wire))
         (should (= 1 (length plans)))
         (should (eq 'current
                     (plist-get (emacsvox-aural-concrete-plan-facts (car plans))
                                :command-input-origin))))
       (pcase-let ((`(,wire ,plans . ,_) (emacsvox-test--command-output #'comint-restore-input)))
         (should-not plans)
         (should-not (string-match-p "/item\\.\\|Draft text\\|Input restored" wire)))))))

(ert-deftest emacsvox-comint-history-fetch-needs-an-earlier-choice ()
  "Never describe the current draft as a successful recall."
  (emacsvox-test--with-comint-output
   'shell-mode "Apples\nTest $ "
   (lambda ()
     (let ((command (key-binding (kbd "C-c C-x")))
           (comint-save-input-ring-index nil)
           (emacsvox-speak-messages t)
           (comint-input-ring (make-ring 3)))
       (ring-insert comint-input-ring "echo Gold")
       (ring-insert comint-input-ring "echo Mint")
       (dolist (enabled '(t nil))
         (let ((emacsvox-speak-messages enabled))
           (dotimes (_ 2)
             (pcase-let ((`(,wire ,plans . ,_) (emacsvox-test--command-output command)))
               (should (string-suffix-p "Draft text" (buffer-string)))
               (should-not (string-match-p "Draft\\|/item\\." wire))
               (should (string-search "No previous history command" wire))
               (should (= 1 (length plans)))
               (let ((facts (emacsvox-aural-concrete-plan-facts (car plans))))
                 (should (equal '(operation-failed) (plist-get facts :events)))
                 (should (eq 'history-navigation (plist-get facts :command-operation))))))))
       (setq comint-save-input-ring-index 1)
       (pcase-let ((`(,wire ,plans . ,_) (emacsvox-test--command-output command)))
         (should (string-suffix-p "echo Gold" (buffer-string)))
         (should (string-search "echo Gold" wire))
         (should (string-search "/item." wire))
         (should (eq 'history
                     (plist-get (emacsvox-aural-concrete-plan-facts (car (last plans)))
                                :command-input-origin))))))))

(ert-deftest emacsvox-comint-history-reads-the-whole-input-once ()
  "Recall every line, including text beyond point after matching a prefix."
  (dolist (mode '(shell-mode comint-mode))
    (dolist (keys '(("M-p" "M-n" "item") ("C-c M-r" "C-c M-s" "select-object")))
      (emacsvox-test--with-comint-output
       mode "Old output\nTest $ "
       (lambda ()
         (let ((comint-input-ring (make-ring 2))
               (comint-move-point-for-matching-input 'after-input)
               (emacsvox-speak-messages t) (last-command nil))
           (ring-insert comint-input-ring "Draft text earlier")
           (ring-insert comint-input-ring
                        (concat "Draft text copied\nSecond " (propertize "Private" 'secret ?*)
                                "\nThird"))
           (insert "\nUnfinished")
           (forward-line -1)
           (end-of-line)
           (pcase-let ((`(,wire ,plans ,history ,log)
                        (emacsvox-test--command-output (key-binding (kbd (car keys))))))
             (should (= 1 (length plans)))
             (should (< (string-search (concat "/" (nth 2 keys) ".") wire)
                        (string-search "Draft text copied" wire)
                        (string-search "Second" wire)
                        (string-search "Third" wire)))
             (should-not (string-match-p "Test \\|Unfinished\\|History item\\|Old output" wire))
             (emacsvox-test--check-live-only (list wire plans history log) "Private"))
           (setq last-command (key-binding (kbd (car keys))))
           (pcase-let ((`(,wire ,plans . ,_)
                        (emacsvox-test--command-output (key-binding (kbd (cadr keys))))))
             (should (= 1 (length plans)))
             (should (string-suffix-p "Draft text\nUnfinished" (buffer-string)))
             (should (< (string-search "Input restored" wire)
                        (string-search "Draft text" wire)
                        (string-search "Unfinished" wire)))
             (should-not (string-match-p "Test \\|History item\\|Third" wire)))))))))

(ert-deftest emacsvox-comint-history-identifies-an-empty-restored-input ()
  "Name an empty draft even when Comint prints no restoration message."
  (emacsvox-test--with-comint-output
   'shell-mode nil
   (lambda ()
     (let ((comint-input-ring (make-ring 1))
           (emacsvox-speak-messages nil))
       (comint-delete-input)
       (ring-insert comint-input-ring "echo First")
       (emacsvox-test--command-output (key-binding (kbd "M-p")))
       (pcase-let ((`(,wire ,plans . ,_)
                    (emacsvox-test--command-output (key-binding (kbd "M-n")))))
         (should (equal "Test $ " (buffer-string)))
         (should-not (string-match-p "First\\|Test " wire))
         (should (string-search "Input restored" wire))
         (should (= 1 (length plans)))
         (should (eq 'current
                     (plist-get (emacsvox-aural-concrete-plan-facts (car plans))
                                :command-input-origin))))))))

(ert-deftest emacsvox-comint-history-distinguishes-restored-input ()
  "A restored draft is current input even when it matches a history prefix."
  (dolist (keys '(("M-p" "M-n") ("C-c M-r" "C-c M-s")))
    (emacsvox-test--with-comint-output
     'comint-mode "Apples\nTest $ "
     (lambda ()
       (let ((comint-input-ring (make-ring 3))
             (emacsvox-speak-messages nil)
             (last-command nil))
         (ring-insert comint-input-ring "Draft text earlier")
         (ring-insert comint-input-ring "Draft text expanded")
         (cl-loop for key in keys
                  for origin in '(history current)
                  for expected in '("Draft text expanded" "Draft text")
                  for command = (key-binding (kbd key))
                  do
                  (pcase-let* ((`(,wire ,plans . ,_) (emacsvox-test--command-output command))
                               (facts (emacsvox-aural-concrete-plan-facts (car (last plans)))))
                    (should (string-suffix-p expected (buffer-string)))
                    (should (string-search expected wire))
                    (should (eq 'history-navigation (plist-get facts :command-operation)))
                    (should (eq origin (plist-get facts :command-input-origin))))
                  (setq last-command command)))))))

(ert-deftest emacsvox-comint-argument-cycling-follows-the-new-text ()
  "Exercise a longer, a shorter and a same-length replacement at point."
  (dolist (mode '(shell-mode comint-mode))
    (emacsvox-test--with-comint-output
     mode "Apples\nTest $ "
     (lambda ()
       (let ((command (key-binding (kbd "C-c .")))
             (last-command nil) (comint-insert-previous-argument-from-end nil)
             (comint-input-ring (make-ring 5)))
         (dolist (argument '("XXX" "ABC" "Oranges" "Lemons"))
           (ring-insert comint-input-ring (concat "echo " argument " tail")))
         (goto-char (- (point-max) 5))
         (dolist (argument '("Lemons" "Oranges" "ABC" "XXX" "Lemons"))
           (pcase-let ((`(,wire ,plans . ,_)
                        (emacsvox-test--command-output command (unless last-command 1))))
             (should (string-suffix-p (concat "Draft " argument " text") (buffer-string)))
             (should (< (string-search argument wire) (string-search "yank-object" wire)))
             (should-not (string-match-p "Draft\\|tail\\|text" wire))
             (should (= 1 (length plans)))
             (let ((facts (emacsvox-aural-concrete-plan-facts (car plans))))
               (should (eq 'command-input (plist-get facts :role)))
               (should (eq 'previous-argument (plist-get facts :command-input-origin)))
               (should (eq 'insert-argument (plist-get facts :command-operation)))
               (should (equal '(object-changed) (plist-get facts :events)))))
           (setq last-command command)))))))

(ert-deftest emacsvox-comint-argument-replace-pending-speech ()
  "Only the most recent argument and its cue should remain queued."
  (emacsvox-test--with-comint-output
   'shell-mode "Apples\nTest $ "
   (lambda ()
     (let ((command (key-binding (kbd "C-c .")))
           (last-command nil) (comint-input-ring (make-ring 5)))
       (dolist (argument '("Gold" "Blue" "Jade" "Teal"))
         (ring-insert comint-input-ring (concat "echo " argument)))
       (emacsvox-test--command-output command)
       (setq last-command command)
       (let ((wire (car (emacsvox-test--command-output command nil 3))))
         (should (string-suffix-p "Draft text Gold" (buffer-string)))
         (should (string-search "Gold" wire))
         (should-not (string-match-p "Blue\\|Jade\\|Teal" wire))
         (should (= 2 (length (split-string wire "yank-object")))))))))

(ert-deftest emacsvox-comint-argument-missing-when-cycling ()
  "A missing argument replaces pending success even with message speech off."
  (dolist (mode '(shell-mode comint-mode))
    (emacsvox-test--with-comint-output
     mode "Apples\nTest $ "
     (lambda ()
       (let ((command (key-binding (kbd "C-c .")))
             (last-command nil) (emacsvox-speak-messages nil)
             (comint-insert-previous-argument-from-end nil)
             (comint-input-ring (make-ring 4)))
         (dolist (entry '("echo Finished" "help" "echo First" "echo Ready"))
           (ring-insert comint-input-ring entry))
         (emacsvox-test--command-output command 1)
         (should (string-suffix-p "Draft text Ready" (buffer-string)))
         (setq last-command command)
         (pcase-let* ((`(,wire ,plans . ,_) (emacsvox-test--command-output command nil 2))
                      (plan (car (last plans)))
                      (facts (emacsvox-aural-concrete-plan-facts plan)))
           (should (string-suffix-p "Draft text " (buffer-string)))
           (should (string-search "No such argument" wire))
           (should-not (string-match-p "First\\|Ready\\|yank-object" wire))
           (should (eq 'insert-argument (plist-get facts :command-operation)))
           (should (memq 'operation-failed (plist-get facts :events))))
         (let ((wire (car (emacsvox-test--command-output command))))
           (should (string-search "Finished" wire))
           (should (string-search "yank-object" wire))))))))

(ert-deftest emacsvox-comint-argument-preserves-protection-and-skips-false-paste ()
  "Do not log protected arguments or play Paste for a missing argument."
  (dolist (index '(-1 5))
    (emacsvox-test--with-comint-output
     'shell-mode "Apples\nTest $ "
     (lambda ()
       (let ((last-command nil) (comint-insert-previous-argument-from-end nil)
             (comint-input-ring (make-ring 2)))
         (ring-insert comint-input-ring (concat "echo " (propertize "Private" 'secret ?*)))
         (pcase-let ((`(,wire ,_ ,history ,log)
                      (emacsvox-test--command-output (key-binding (kbd "C-c .")) index)))
           (dolist (record (list history log))
             (should-not (string-search "Private" record)))
           (if (< index 0)
               (progn
                 (should (string-suffix-p "Draft text Private" (buffer-string)))
                 (should (string-search "Private" wire))
                 (should (string-search "yank-object" wire)))
             (should-not (string-search "Private" wire))
             (should (string-search "No such argument" wire))
             (should-not (string-search "yank-object" wire)))))))))

(ert-deftest emacsvox-comint-kill-input-reports-only-what-was-killed ()
  "Confirm one actual kill from the process mark to point."
  (dolist (mode '(shell-mode comint-mode))
    (dolist (case '(start middle secret folded))
      (ert-info ((format "%s %s" mode case))
        (emacsvox-test--with-comint-output
         mode "Apples\nTest $ "
         (lambda ()
           (let* ((start (marker-position (process-mark (get-buffer-process (current-buffer)))))
                  (kill-ring (list "old")) (interprogram-cut-function nil))
             (pcase case
               ('start (goto-char start))
               ('middle (goto-char (+ start 5)))
               ('secret (overlay-put (make-overlay start (+ start 5)) 'secret ?*))
               ('folded (overlay-put (make-overlay start (+ start 5)) 'invisible t)))
             (pcase-let ((`(,wire ,plans ,history ,log)
                          (emacsvox-test--command-output (key-binding (kbd "C-c C-u")))))
               (if (eq case 'start)
                   (progn
                     (should-not plans)
                     (should-not (string-search "delete-object" wire))
                     (should (equal (car kill-ring) "old")))
                 (should (equal (car kill-ring) (if (eq case 'middle) "Draft" "Draft text")))
                 (should (string-search "delete-object" wire))
                 (should-not (string-match-p "^t \\|Apples\\|Test" wire))
                 (if (eq case 'middle)
                     (progn
                       (should (string-search "Draft" wire))
                       (should-not (string-search "text" wire)))
                   (should (string-search "text" wire))
                   (if (eq case 'secret)
                       (emacsvox-test--check-live-only (list wire plans history log) "Draft")
                     (should-not (string-search "Draft" wire))))
                 (should (= (length plans) 1))
                 (let ((facts (emacsvox-aural-concrete-plan-facts (car plans))))
                   (should (eq 'command-input (plist-get facts :role)))
                   (should (eq 'current (plist-get facts :command-input-origin)))
                   (should (eq 'kill-input (plist-get facts :command-operation)))
                   (should (equal '(object-changed) (plist-get facts :events)))))))))))))

(ert-deftest emacsvox-comint-kill-input-never-confirms-a-failed-kill ()
  "Leave failed input edits to Comint, including a disconnected session."
  (emacsvox-test--with-comint-output
   'shell-mode "Apples\nTest $ "
   (lambda ()
     (let ((command (key-binding (kbd "C-c C-u")))
           (interprogram-cut-function nil) (kill-ring nil)
           (buffer-read-only t) (kill-read-only-ok nil)
           presented)
       (let ((emacsvox-aural-plan-presented-hook
              (list (lambda (plan) (push plan presented)))))
         (should-error (call-interactively command) :type 'buffer-read-only)
         (should (string-suffix-p "Draft text" (buffer-string)))
         (delete-process (get-buffer-process (current-buffer)))
         (should-error (call-interactively command))
         (should-not presented))))))

(ert-deftest emacsvox-comint-output-policy-is-independent-of-voice-controls ()
  "Voice Lock and face policy do not suppress native Shell output events."
  (dolist
      (settings
       '((nil nil nil)
         (nil t t)
         (t nil t)
         (t t nil)))
    (pcase-let ((`(,voice-lock ,face-presentation ,icons) settings))
      (with-temp-buffer
        (let ((voice-lock-mode voice-lock)
              (emacsvox-aural-face-presentation-enabled face-presentation)
              (emacsvox-use-icons icons)
              (emacsvox-comint-output-monitor t)
              (emacsvox-comint-autospeak t)
              (comint-prompt-regexp "[$] ")
              output-events prompt-events)
          (cl-letf
              (((symbol-function 'emacsvox-comint--submit)
                (lambda (content &rest _)
                  (push content output-events)))
               ((symbol-function 'emacsvox-comint--present-feedback)
                (lambda (facts _occasion icon function &rest arguments)
                  (push (list facts icon) prompt-events)
                  (apply function arguments))))
            (emacsvox-comint--present-process-output
             "result\n$ " "result\n$ "))
          (should (equal output-events '("result\n")))
          (should (= (length prompt-events) 1)))))))

(ert-deftest emacsvox-toggle-comint-output-monitor-preserves-local-and-global-use ()
  "The semantic replacement for the generated switcher keeps its API."
  (let ((original-default
         (default-value 'emacsvox-comint-output-monitor)))
    (unwind-protect
        (with-temp-buffer
          (setq-local emacsvox-comint-output-monitor nil)
          (emacsvox-toggle-comint-output-monitor)
          (should emacsvox-comint-output-monitor)
          (emacsvox-toggle-comint-output-monitor)
          (should-not emacsvox-comint-output-monitor)
          (let ((expected (not original-default)))
            (emacsvox-toggle-comint-output-monitor t)
            (should
             (eq
              (default-value 'emacsvox-comint-output-monitor)
              expected))
            (should (eq emacsvox-comint-output-monitor expected))))
      (setq-default emacsvox-comint-output-monitor original-default))))

(ert-deftest emacsvox-comint-delete-actual-command-input ()
  "Check the real Control d binding in Shell and Comint, including delegation."
  (save-window-excursion
    (dolist (mode '(shell-mode comint-mode))
      (dolist (case '(("C-d" "abcXYZ" "abcYZ" "X")
                      ("M-- M-1 C-d" "abcXYZ" "abXYZ" "c")
                      ("M-2 C-d" "abcXYZ" "abcZ" "XY")
                      ("M-0 C-d" "abcXYZ" "abcXYZ" nil)
                      ("C-d" "abc?" "abc" "question mark")
                      ("C-d" "abcQ" "abc" "Q" secret)
                      ("C-d" "abcQ" "abc" "Deleted hidden text" fold)
                      ("C-d" "abcQ" "abc" muted mute)))
        (ert-info ((format "%s %S" mode case))
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (funcall mode)
            (setq-local voice-lock-mode t tts-punctuation-mode 'none)
            (insert (nth 1 case))
            (goto-char 4)
            (pcase (nth 4 case)
              ('secret (overlay-put (make-overlay 4 5) 'secret ?*))
              ('fold (overlay-put (make-overlay 4 5) 'invisible t))
              ('mute (put-text-property 4 5 'personality 'inaudible)))
            (let* ((shell (eq mode 'shell-mode))
                   (interprogram-cut-function nil) (kill-ring nil)
                   (facts (emacsvox-test--check-deletion
                           (if shell 'shell 'comint)
                           (lambda () (interactive) (execute-kbd-macro (kbd (car case))))
                           nil (nth 2 case) (nth 3 case))))
              (when facts
                (should (eq 'command-input (plist-get facts :role)))
                (should (equal '(object-changed) (plist-get facts :events)))
                (should (eq (if shell 'shell 'repl)
                            (plist-get facts :command-interaction-kind)))))))))))

(ert-deftest emacsvox-comint-delete-honors-remapping ()
  "Emacs 31 delegates to a remapped command while Emacs 30 deletes directly."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (comint-mode)
      (use-local-map (copy-keymap (current-local-map)))
      (keymap-local-set "<remap> <delete-char>" #'ignore)
      (insert "abc")
      (goto-char 2)
      (emacsvox-test--check-deletion
       'comint (lambda () (interactive) (execute-kbd-macro (kbd "C-d"))) nil
       (if (>= emacs-major-version 31) "abc" "ac")
       (when (< emacs-major-version 31) "b")))))

(ert-deftest emacsvox-comint-delete-no-cue-before-error ()
  "A failed deletion or EOF must leave the error as the only feedback."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (comint-mode)
      (insert "abc")
      (let (events)
        (cl-letf (((symbol-function 'emacsvox-speak-edit-operation)
                   (lambda (&rest _) (push 'edit events)))
                  ((symbol-function 'emacsvox-speak-char)
                   (lambda (&rest _) (push 'character events)))
                  ((symbol-function 'emacsvox-aural-submit)
                   (lambda (&rest _) (push 'speech events)))
                  ((symbol-function 'message)
                   (lambda (fmt &rest args)
                     (when (and fmt (string-match-p "EOF" (apply #'format fmt args)))
                       (push 'sent events)))))
          (should-error (execute-kbd-macro (kbd "C-d")) :type 'end-of-buffer)
          (should-error (call-interactively #'comint-send-eof))
          (should-not events))))))

(ert-deftest emacsvox-comint-delete-and-direct-eof-confirm-after-sending ()
  "Direct EOF and Control d confirm the same successful process signal."
  (save-window-excursion
    (dolist (command (list #'comint-send-eof
                           (lambda () (interactive) (execute-kbd-macro (kbd "C-d")))))
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (shell-mode)
        (let ((process (make-pipe-process :name "shell-test" :buffer (current-buffer)
                                          :noquery t))
              (emacsvox-speak-messages t) (inhibit-message nil) events)
          (unwind-protect
              (progn
                (set-marker (process-mark process) (point))
                (cl-letf (((symbol-function 'process-send-eof)
                           (lambda (&optional _process) (push 'sent events))))
                  (pcase-let* ((`(,wire ,plans . ,_) (emacsvox-test--command-output command))
                               (plan (car plans))
                               (facts (emacsvox-aural-concrete-plan-facts plan)))
                    (should (equal '(sent) events))
                    (should (string-search "Sent EOF" wire))
                    (should-not (string-match-p "^t " wire))
                    (should (= (length plans) 1))
                    (should (eq 'shell (plist-get (emacsvox-aural-concrete-plan-context plan)
                                                  :module)))
                    (should (eq 'send-eof (plist-get facts :command-operation)))
                    (should (equal '(command-process-signalled) (plist-get facts :events)))))
                (cl-letf (((symbol-function 'process-send-eof)
                           (lambda (&optional _process) (user-error "Signal failed")))
                          ((symbol-function 'emacsvox-aural-submit)
                           (lambda (&rest _) (push 'spoke events))))
                  (should-error (call-interactively command) :type 'user-error)
                  (should (equal '(sent) events))))
            (delete-process process)))))))

(ert-deftest emacsvox-comint-setup-leaves-undo-policy-to-comint ()
  "Speech setup does not override a derived mode's undo policy."
  (with-temp-buffer
    (comint-mode)
    (setq buffer-undo-list nil)
    (tts-set-punctuations 'some)
    (emacsvox-comint-speech-setup)
    (should-not buffer-undo-list)
    (should (eq tts-punctuation-mode 'some))
    (should (eq tts-punctuation-mode-override 'some))
    (should
     (eq
      (lookup-key comint-mode-map (kbd "C-o"))
      #'switch-to-completions))))

(ert-deftest emacsvox-comint-header-line-separates-spoken-fields ()
  "The Shell header does not concatenate time, buffer, directory, and state."
  (with-temp-buffer
    (comint-mode)
    (rename-buffer "shell-header-test" t)
    (let ((emacsvox-use-header-line t)
          (emacsvox-comint-autospeak t)
          (default-directory "/tmp/"))
      (cl-letf (((symbol-function 'format-time-string)
                 (lambda (&rest _) "12 34"))
                ((symbol-function 'window-list)
                 (lambda (&rest _) '(window-one))))
        (emacsvox-comint-speech-setup)
        (let ((rendered (eval (cadr (car header-line-format)))))
          (should
           (equal
            (substring-no-properties rendered)
            "12 34 shell-header-test /tmp/ Autospeak")))))))

(ert-deftest emacsvox-shell-windows-mounts-recognize-wsl-transports ()
  "Recognize drive mounts without assuming /mnt or filtering other 9p mounts."
  (cl-letf (((symbol-function 'insert-file-contents)
             (lambda (file &rest _)
               (should (equal file "/proc/mounts"))
               (insert
                "C: /mnt/c 9p rw,aname=drvfs;path=C: 0 0\n"
                "D: /windows\\040drives/d drvfs rw 0 0\n"
                "drivers /usr/lib/wsl/drivers 9p rw,aname=drivers 0 0\n"
                "/dev/sda /mnt/linux ext4 rw 0 0\n"))))
    (should (equal (emacsvox-shell--windows-mounts)
                   '("/mnt/c/" "/windows drives/d/"))))
  (cl-letf (((symbol-function 'insert-file-contents)
             (lambda (&rest _) (signal 'file-error '("Unavailable")))))
    (should-not (emacsvox-shell--windows-mounts))))

(defmacro emacsvox-test--with-shell-command-path (&rest body)
  "Run BODY with real temporary Linux and simulated Windows commands."
  (declare (indent 0) (debug t))
  `(let* ((root (make-temp-file "emacsvox-command-path-" t))
          (linux (expand-file-name "linux" root))
          (windows (expand-file-name "windows drive" root))
          ;; This sibling catches accidental prefix matches without a slash.
          (sibling (concat windows "-linux"))
          (exec-path (list linux windows sibling exec-directory))
          (original-path (copy-sequence exec-path))
          (process-environment (copy-sequence process-environment))
          (emacsvox-shell-complete-windows-commands nil)
          (system-type 'gnu/linux))
     (unwind-protect
         (progn
           (cl-loop for directory in (list linux windows sibling)
                    for command in '("evxlinux" "evxwindows" "evxsibling")
                    do (make-directory directory)
                    do (let ((file (expand-file-name command directory)))
                         (write-region "#!/bin/sh\nprintf 'command still runs'\n"
                                       nil file nil 'silent)
                         (set-file-modes file #o700)))
           (setenv "PATH" (mapconcat #'identity (butlast exec-path) ":"))
           (with-temp-buffer
             (setq default-directory (file-name-as-directory root))
             (shell-mode)
             (cl-letf (((symbol-function 'emacsvox-shell--windows-mounts)
                        (lambda () (list (file-name-as-directory windows)))))
               ,@body)))
       (delete-directory root t))))

(ert-deftest emacsvox-shell-command-completion-filters-only-lookup ()
  "Both Shell and Pcomplete omit Windows names; execution keeps the PATH."
  (emacsvox-test--with-shell-command-path
    (let ((environment (copy-sequence process-environment)))
      (dolist (providers '((shell-command-completion)
                           (pcomplete-completions-at-point)))
        (erase-buffer)
        (insert "evx")
        (let ((comint-dynamic-complete-functions providers)
              (completion-in-region-function
               (lambda (start end table predicate)
                 (should
                  (equal (sort (all-completions
                                (buffer-substring start end) table predicate)
                               #'string-lessp)
                         '("evxlinux" "evxsibling")))
                 t)))
          (should (completion-at-point))))
      (should (equal exec-path original-path))
      (should (equal process-environment environment))
      (erase-buffer)
      (should (zerop (call-process "/bin/sh" nil t nil "-c" "evxwindows")))
      (should (equal (buffer-string) "command still runs")))))

(ert-deftest emacsvox-shell-command-completion-option-round-trip ()
  "Changing the option immediately affects new lookups, without a stale cache."
  (emacsvox-test--with-shell-command-path
    (insert "evx")
    (dolist (enabled '(nil t nil))
      (let ((emacsvox-shell-complete-windows-commands enabled)
            (completion-in-region-function
             (lambda (start end table predicate)
               (should
                (eq (not (null (member "evxwindows"
                                       (all-completions
                                        (buffer-substring start end)
                                        table predicate))))
                    (not (null emacsvox-shell-complete-windows-commands))))
               t)))
        (should (completion-at-point))))))

(ert-deftest emacsvox-shell-windows-filename-completion-remains-available ()
  "An explicit Windows filename, including spaces, still completes publicly."
  (emacsvox-test--with-shell-command-path
    (insert "cat \"" windows "/evxw")
    (let (completed)
      (let ((completion-in-region-function
             (lambda (start end table predicate)
               (let ((candidates (all-completions
                                  (buffer-substring start end) table predicate)))
                 (should (= 1 (length candidates)))
                 (should (string-match-p "evxwindows" (car candidates))))
               (setq completed t))))
        (completion-at-point))
      (should completed))))

(ert-deftest emacsvox-shell-command-path-scope-and-unwind ()
  "Other modes, remote directories, platforms, and failed lookups keep PATH."
  (dolist (context '((shell-mode gnu/linux "/tmp/" nil)
                     (shell-mode gnu/linux "/ssh:example:/tmp/" t)
                     (shell-mode windows-nt "/tmp/" t)
                     (comint-mode gnu/linux "/tmp/" t)))
    (pcase-let ((`(,mode ,platform ,directory ,unchanged) context))
      (with-temp-buffer
        (funcall mode)
        (let* ((system-type platform)
               (default-directory directory)
               (exec-path '("/usr/bin" "/mnt/c/bin" "/mnt/c/emacs/libexec"))
               (before (copy-sequence exec-path))
               (emacsvox-shell-complete-windows-commands nil)
               observed)
          (cl-letf (((symbol-function 'emacsvox-shell--windows-mounts)
                     (lambda () '("/mnt/c/"))))
            (should-error
             (emacsvox--advice-shell-command-completion-data-around
              (lambda ()
                (setq observed (copy-sequence exec-path))
                (error "Lookup failed"))))
            (should (equal observed
                           (if unchanged before
                             '("/usr/bin" "/mnt/c/emacs/libexec"))))
            (should (equal exec-path before))))))))

(ert-deftest emacsvox-comint-output-leaves-the-prompt-voice-on-the-prompt ()
  "Speak split words and output joined to a prompt in their own voices."
  (dolist (mode '(shell-mode comint-mode))
    (emacsvox-test--with-comint-output
     mode nil
     (lambda ()
       (let ((proc (get-buffer-process (current-buffer)))
             (emacsvox-comint-autospeak t)
             (voice-lock-mode t))
         (delete-region (process-mark proc) (point-max))
         (cl-labels
             ((send (&rest chunks)
                (goto-char (point-max))
                (insert "printf")
                (emacsvox-test--command-output
                 (lambda ()
                   (interactive)
                   (call-interactively (key-binding (kbd "RET")))
                   (dolist (chunk chunks) (comint-output-filter proc chunk)))))
              (faces (result)
                (cl-loop for plan in (cadr result)
                         when (eq 'command-output
                                  (plist-get (emacsvox-aural-concrete-plan-facts plan) :role))
                         append (plist-get (emacsvox-aural-concrete-plan-context plan)
                                           :legacy-faces))))
           (let ((result (send "Pine" "apple\n" "Test $ ")))
             (should (string-search "Pineapple" (car result)))
             (should-not (memq 'comint-highlight-prompt (faces result))))
           (let* ((result (send "PearsTest $ "))
                  (review (emacsvox-test--command-output (key-binding (kbd "C-c C-r")))))
             (dolist (out (list result review))
               (should (string-search "Pears" (car out)))
               (should-not (memq 'comint-highlight-prompt (faces out))))
             (should (get-text-property comint-last-input-end 'font-lock-face)))
           (let* ((marked (concat (propertize "Muted" 'personality 'inaudible)
                                  " " (propertize "Pears" 'font-lock-face 'bold)
                                  "Test $ "))
                  (result (send marked))
                  (review (emacsvox-test--command-output (key-binding (kbd "C-c C-r")))))
             (dolist (out (list result review))
               (should (memq 'bold (faces out)))
               (should-not (memq 'comint-highlight-prompt (faces out)))
               (should (string-search "Pears" (car out)))
               (should-not (string-search "Muted" (car out)))))
           (when (eq mode 'shell-mode)
             (let* ((result (send "Test $ "))
                    (plan (car (last (cadr result)))))
               (should (string-search "Test" (car result)))
               (should (memq 'comint-highlight-prompt
                             (plist-get (emacsvox-aural-concrete-plan-context plan)
                                        :legacy-faces)))))))))))

(ert-deftest emacsvox-comint-output-respects-narrowing-during-a-line ()
  "Do not release a clipped fragment on exit or join it to later output."
  (dolist (limit '(3 8192))
    (dolist (case '(exit prefix gap visible))
      (ert-info ((format "%s, limit %s" case limit))
        (emacsvox-test--with-comint-output
         'shell-mode "Older\nTest $ "
         (lambda ()
           (let* ((proc (get-buffer-process (current-buffer)))
                  (start (marker-position (process-mark proc)))
                  (emacsvox-comint-autospeak t)
                  (emacsvox-comint--pending-string-limit limit)
                  (out
                   (emacsvox-test--command-output
                    (lambda ()
                      (interactive)
                      (comint-output-filter proc "Pears")
                      (overlay-put (make-overlay start (+ start 5)) 'secret t)
                      (pcase case
                        ('visible (narrow-to-region start (point-max)))
                        ('prefix (narrow-to-region (+ start 5) (point-max)))
                        (_ (narrow-to-region (point-min) comint-last-input-end)))
                      (if (eq case 'exit)
                          (progn
                            (delete-process proc)
                            (emacsvox-comint--handle-process-exit proc "closed"))
                        (comint-output-filter proc "Olive\nTest $ ")
                        (should (buffer-narrowed-p))
                        (widen)
                        (comint-output-filter proc "Fresh\nTest $ "))))))
             (if (eq case 'visible)
                 (emacsvox-test--check-live-only out "Pears")
               (should-not (string-search "Pears" (prin1-to-string out))))
             (if (eq case 'exit)
                 (progn (should (buffer-narrowed-p))
                        (should (string-search "close-object" (car out))))
               (should (string-search "Fresh" (car out)))
               (if (eq case 'gap)
                   (should-not (string-search "Olive" (car out)))
                 (should (string-search "Olive" (car out)))))
             (should-not emacsvox-comint--pending-buffer)
             (should-not emacsvox-comint--pending-start))))))))

(ert-deftest emacsvox-comint-disabling-speech-drops-unfinished-output ()
  "A silent interval must not join two commands or replay old output."
  (dolist (case '(autospeak monitor foreground))
    (ert-info ((symbol-name case))
      (emacsvox-test--with-comint-output
       'shell-mode nil
       (lambda ()
         (let* ((source (current-buffer))
                (proc (get-buffer-process source))
                (emacsvox-comint--pending-string-limit 3)
                (emacsvox-comint-autospeak t)
                (emacsvox-comint-output-monitor t)
                (command (if (eq case 'autospeak) 'emacsvox-toggle-comint-autospeak
                           'emacsvox-toggle-comint-output-monitor))
                (out (emacsvox-test--command-output
                      (lambda ()
                        (interactive)
                        (save-window-excursion
                          (with-temp-buffer
                            (when (eq case 'monitor)
                              (set-window-buffer (selected-window) (current-buffer)))
                            (with-current-buffer source
                              (comint-output-filter proc "Pears")
                              (funcall command)
                              (funcall command))))
                        (comint-output-filter proc "Fresh\nTest $ ")))))
           (should (string-search "Fresh" (car out)))
           (if (eq case 'foreground)
               (should (string-search "PearsFresh" (car out)))
             (should-not (string-search "Pears" (prin1-to-string out))))
           (should-not emacsvox-comint--pending-buffer)))))))

(ert-deftest emacsvox-comint-output-checks-folds-when-the-line-is-ready ()
  "A temporary fold can open or close while Comint waits for a newline."
  (dolist (case '(opened closed retained folded-mark secret marked replaced))
    (dolist (limit '(2 8192))
      (ert-info ((format "%s, accumulator limit %d" case limit))
        (emacsvox-test--with-comint-output
         'shell-mode nil
         (lambda ()
           (let* ((proc (get-buffer-process (current-buffer)))
                  (start (marker-position (process-mark proc)))
                  (emacsvox-comint-autospeak t)
                  (emacsvox-comint--pending-string-limit limit)
                  fold
                  (comint-output-filter-functions
                   (list (lambda (text)
                           (when (and (equal "Pine" text) (not (memq case '(closed marked folded-mark))))
                             (setq fold (make-overlay start (process-mark proc)))
                             (overlay-put fold (if (eq case 'secret) 'secret 'invisible) t))))))
             (pcase-let ((`(,wire ,_ ,history ,log)
                          (emacsvox-test--command-output
                           (lambda ()
                             (interactive)
                             (comint-output-filter proc "Pine")
                             (when (and fold (not (eq case 'retained))) (delete-overlay fold))
                             (pcase case
                               ((or 'closed 'folded-mark)
                                (overlay-put (make-overlay start (+ start 4)) 'invisible t)
                                (when (eq case 'folded-mark)
                                  (overlay-put (make-overlay start (+ start 4)) 'secret t)))
                               ;; Simulate a filter editing a protected fragment
                               ;; without relaxing the following output check.
                               ('marked
                                (let ((inhibit-read-only t))
                                  (put-text-property start (+ start 4)
                                                     'emacsvox-aural--password-source t)))
                               ('replaced
                                (let ((inhibit-read-only t))
                                  (subst-char-in-region start (+ start 4) ?P ?V))))
                             (comint-output-filter proc "apple\n")))))
               (dolist (trace (list wire history log))
                 (should (string-search "apple" trace))
                 (if (or (eq case 'opened)
                         (and (eq trace wire) (memq case '(secret marked))))
                     (should (string-search "Pineapple" trace))
                   (should-not (string-search "Pine" trace))))
               (when (memq case '(secret marked))
                 (should (string-search "hidden password" history)))))))))))

(ert-deftest emacsvox-comint-output-preserves-the-filters-mask ()
  "Read a filtered word across chunks without recording the marked text."
  (dolist (case '((8 "MangoSample" "") (8192 "MangoSample" "")
                  (8 "Man" "goSample") (8192 "Man" "goSample")
                  (8 "Man" "goSample" prompt) (8192 "Man" "goSample" exit)
                  (8 "Man" "goSample" shell) (8192 "Man" "goSample" shell)))
    (ert-info ((format "Output split %S" case))
      (with-temp-buffer
        (if (eq (nth 3 case) 'shell) (shell-mode) (comint-mode))
        (let* ((source (make-pipe-process :name "masked-output" :buffer (current-buffer)
                                          :noquery t))
               (tts-speaker-process (make-pipe-process :name "masked-speech" :noquery t))
               (tts-notify-process tts-speaker-process)
               (tts-program "log-null") (tts-quiet nil) (emacsvox-use-icons nil)
               (emacsvox-comint-autospeak t) (emacsvox-comint-output-monitor t)
               (emacsvox-comint--pending-string-limit (car case))
               (comint-prompt-regexp ".*[$] ")
               (emacsvox-aural-presentation-history nil)
               (emacsvox-aural-presentation-history-limit 10)
               (emacsvox-aural-diagnostic-log-file (make-temp-file "comint-log"))
               (comint-output-filter-functions
                (list (lambda (_chunk)
                        (save-excursion
                          (goto-char (point-min))
                          (when (search-forward "MangoSample" nil t)
                            (overlay-put (make-overlay (match-beginning 0) (point))
                                         'secret ?*))))))
               (shell (eq (nth 3 case) 'shell))
               (prompt (or shell (eq (nth 3 case) 'prompt)))
               (exit (eq (nth 3 case) 'exit))
               packets)
          (unwind-protect
              (cl-letf (((symbol-function 'tts-voice-reset-code) (lambda () ""))
                        ((symbol-function 'tts--protocol-queue-text)
                         (lambda (text) (push text packets))))
                (set-marker (process-mark source) (point-min))
                (when shell
                  (let ((comint-input-sender (lambda (_process _text)))
                        (comint-input-filter-functions nil)
                        (comint-process-echoes nil))
                    (call-interactively #'comint-send-input)))
                (comint-output-filter source (concat "Apricot " (nth 1 case)))
                (should-not
                 (string-search "MangoSample"
                                (emacsvox-aural--history-string
                                 (emacsvox-comint--pending-output-text))))
                (comint-output-filter source (concat (nth 2 case) " Peach"
                                                     (cond (prompt " $ ") (exit "") (t "\n$ "))))
                (when exit
                  (delete-process source)
                  (emacsvox-comint--handle-process-exit source "finished"))
                (emacsvox-aural-flush-pending-deliveries tts-speaker-process)
                (should (string-search "Apricot MangoSample Peach" (buffer-string)))
                (let ((diagnostics (with-temp-buffer
                                     (insert-file-contents emacsvox-aural-diagnostic-log-file)
                                     (buffer-string))))
                  (when prompt
                    (should (equal emacsvox-comint--last-prompt "Apricot *********** Peach $ ")))
                  (when (or shell (not prompt))
                    (let ((spoken (apply #'concat (reverse packets))))
                      (should (string-search "submission-start" diagnostics))
                      (should (string-search "MangoSample" spoken)))
                    (dolist (evidence (list emacsvox-aural-presentation-history diagnostics))
                      (let ((printed (format "%S" evidence)))
                        (should (string-search "Apricot" printed))
                        (should (string-search "Peach" printed))
                        (should-not (string-search "Man" printed)))))))
            (delete-file emacsvox-aural-diagnostic-log-file)
            (emacsvox-comint--clear-pending-output)
            (delete-process source)
            (delete-process tts-speaker-process)))))))

(ert-deftest emacsvox-comint-reads-the-displayed-completion-and-history-entry ()
  "A mask in the list protects speech without changing what Return selects."
  (dolist (history '(nil t))
    (ert-info ((if history "History" "Completions"))
      (save-window-excursion
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (shell-mode)
          (let* ((list-name (if history " *Input History*" "*Completions*"))
                 (choice "Apricot MangoSample Peach")
                 (comint-input-ring (make-ring 3))
                 (completion-setup-hook
                  (append completion-setup-hook
                          (list (lambda ()
                                  (with-current-buffer standard-output
                                    (save-excursion
                                      (goto-char (point-min))
                                      (search-forward "MangoSample")
                                      (overlay-put (make-overlay (match-beginning 0) (point))
                                                   'secret ?*)))))))
                 (emacsvox-aural-presentation-history nil)
                 (emacsvox-aural-presentation-history-limit 10)
                 (emacsvox-aural-diagnostic-log-file (make-temp-file "comint-candidates"))
                 (emacsvox-use-icons nil)
                 (tts-quiet nil) (tts-program "log-null")
                 (tts-speaker-process (make-pipe-process :name "audition" :noquery t))
                 (tts-notify-process tts-speaker-process)
                 packets)
            (unwind-protect
                (cl-letf (((symbol-function 'tts-voice-reset-code) (lambda () ""))
                          ((symbol-function 'tts--protocol-queue-text)
                           (lambda (text) (push text packets))))
                  (if history
                      (progn
                        (ring-insert comint-input-ring "Zebra")
                        (ring-insert comint-input-ring choice)
                        (call-interactively #'comint-dynamic-list-input-ring))
                    (comint-dynamic-list-completions (list "Zebra" choice)))
                  (emacsvox-aural-flush-pending-deliveries tts-speaker-process)
                  (with-current-buffer list-name
                    (should (equal choice (get-text-property (point) 'completion--string)))
                    (should (get-char-property (+ (point) 8) 'secret)))
                  (let ((spoken (apply #'concat (reverse packets))))
                    (should (string-search "Apricot" spoken))
                    (should (string-search "Peach" spoken))
                    (should (string-search "MangoSample" spoken)))
                  (should emacsvox-aural-presentation-history)
                  (should-not (string-search "MangoSample"
                                             (format "%S" emacsvox-aural-presentation-history)))
                  (with-temp-buffer
                    (insert-file-contents emacsvox-aural-diagnostic-log-file)
                    (should (string-search "submission-start" (buffer-string)))
                    (should-not (string-search "MangoSample" (buffer-string)))))
              (delete-file emacsvox-aural-diagnostic-log-file)
              (when-let* ((buffer (get-buffer list-name))) (kill-buffer buffer))
              (delete-process tts-speaker-process))))))))

(ert-deftest emacsvox-shell-autospeak-reads-the-prompt-after-a-silent-command ()
  "Read one Shell prompt after Return, keeping ordinary output cue-only."
  (save-window-excursion
    (with-temp-buffer
      (shell-mode)
      (switch-to-buffer (current-buffer))
      (let* ((source (make-pipe-process :name "prompt-source" :buffer (current-buffer)
                                        :noquery t))
             (speaker (make-pipe-process :name "prompt-speaker" :noquery t))
             (tts-speaker-process speaker) (tts-notify-process nil)
             (tts-program "log-null") (tts-quiet nil)
             (emacsvox-play-program nil) (emacsvox-use-icons t)
             (emacsvox-speak-messages nil)
             (emacsvox-comint-autospeak t) (emacsvox-comint-output-monitor nil)
             (comint-input-sender (lambda (_process _text)))
             (comint-input-filter-functions nil) (comint-output-filter-functions nil)
             (comint-process-echoes nil)
             (comint-prompt-regexp "^[^$\n]*[$] *")
             (emacsvox-aural--pending-deliveries (make-hash-table :test #'equal))
             (emacsvox-aural-presentation-history nil)
             packets plans
             (emacsvox-aural-plan-presented-hook (list (lambda (plan) (push plan plans)))))
        (unwind-protect
            (cl-letf (((symbol-function 'tts-voice-reset-code) (lambda () ""))
                      ((symbol-function 'process-send-string)
                       (lambda (process text)
                         (when (eq process speaker) (push text packets)))))
              (set-marker (process-mark source) (point-min))
              (cl-labels
                  ((run (input &rest chunks)
                     (setq packets nil plans nil)
                     (when input
                       (goto-char (point-max))
                       (insert input)
                       (call-interactively (key-binding (kbd "RET"))))
                     (dolist (chunk chunks) (comint-output-filter source chunk))
                     (emacsvox-aural-flush-pending-deliveries speaker)
                     (apply #'concat (nreverse packets))))
                (should-not (string-search "project" (run nil "project $ ")))
                (dolist (input '("" "" ":"))
                  (let* ((wire (run input "project $ "))
                         (plan (car plans))
                         (facts (emacsvox-aural-concrete-plan-facts plan))
                         (context (emacsvox-aural-concrete-plan-context plan)))
                    (should (string-match "project" wire))
                    (should-not (string-match-p "project" wire (match-end 0)))
                    (should (eq 'shell (plist-get context :module)))
                    (should (eq 'notification (plist-get context :occasion)))
                    (should (eq 'command-prompt (plist-get facts :role)))
                    (should (memq 'command-prompt-ready (plist-get facts :events)))))
                (dolist (chunks '(("hello\nproject $ ") ("hello\n" "project $ ")
                                  ("hello" "project $ ")))
                  (let ((wire (apply #'run "printf hello" chunks)))
                    (should (string-search "hello" wire))
                    (should (string-search "item.ogg" wire))
                    (should-not (string-search "project" wire))))
                (let ((emacsvox-use-icons nil))
                  (should (string-search "other" (run "cd other" "oth" "er $" " "))))
                (should-not (string-search "other" (run nil "other $ ")))
                (let ((emacsvox-comint-autospeak nil))
                  (should-not (string-search "other" (run "" "other $ "))))))
          (delete-process source)
          (delete-process speaker))))))

(provide 'emacsvox-comint-tests)
;;; emacsvox-comint-tests.el ends here

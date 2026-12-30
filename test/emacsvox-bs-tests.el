;;; emacsvox-bs-tests.el --- BS advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated BS advice.

;;; Code:

(require 'ert)
(require 'emacsvox-test-speech)
(require 'bs)

(let ((module
       (expand-file-name
        "../lisp/integrations/emacsvox-bs.el"
        (file-name-directory (or load-file-name buffer-file-name)))))
  ;; Exercise source even when a compiled integration module exists.
  (load module nil nil))

(defconst emacsvox-test--bs-after-targets
  '(bs-mode
    bs-kill
    bs-abort
    bs-set-configuration-and-refresh
    bs-refresh
    bs-view
    bs-select
    bs-select-other-window
    bs-select-other-frame
    bs-select-in-one-window
    bs-bury-buffer
    bs-toggle-current-to-show
    bs-set-current-buffer-to-show-never
    bs-delete
    bs-delete-backward
    bs-up
    bs-down)
  "Current Emacs 31 BS targets using direct after advice.")

(ert-deftest emacsvox-bs-advice-is-directly-registered ()
  "BS advice is attached directly to current Emacs 31 targets."
  (dolist (cmd '(bs-mark-current bs-unmark-current bs-unmark-previous bs-unmark-all))
    (should (advice-member-p #'emacsvox-bs--mark cmd)))
  (should (advice-member-p #'emacsvox--advice-bs-save-around 'bs-save))
  (dolist (cmd '(bs-cycle-next bs-cycle-previous))
    (should (advice-member-p #'emacsvox-bs--cycle cmd)))
  (should (advice-member-p #'emacsvox--advice-bs-tmp-select-other-window-filter-return
                           'bs-tmp-select-other-window))
  (dolist (target emacsvox-test--bs-after-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (should (fboundp target))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-bs-mode-always-enables-voice-lock ()
  "Entering BS mode retains legacy voices and records native context."
  (with-temp-buffer
    (let ((voice-lock-mode nil))
      (emacsvox--advice-bs-mode-after)
      (should voice-lock-mode)
      (should (eq emacsvox-aural-module 'bs))
      (should (local-variable-p 'emacsvox-aural-module)))))

(ert-deftest emacsvox-bs-buffer-facts-describe-persistent-state ()
  "BS facts distinguish modified and read-only buffer state."
  (should
   (equal
    (emacsvox-bs--buffer-facts t t)
    '(:role buffer-entry :states (modified read-only))))
  (should
   (equal
    (emacsvox-bs--buffer-facts nil nil)
    '(:role buffer-entry))))

(ert-deftest emacsvox-bs-state-policy-resolves-ordered-named-tones ()
  "BS state tones apply to navigation and state-change transactions."
  (let ((emacsvox-aural-active-scheme 'default)
        (emacsvox-aural-user-rules nil)
        (emacsvox-aural-session-rules nil)
        (emacsvox-aural-buffer-rules nil)
        (emacsvox-aural-enabled-feature-fragments nil)
        (emacsvox-aural--current-rules-cache
         (make-hash-table :test #'equal)))
    (dolist (occasion '(navigation state-change))
      (let* ((plan
              (emacsvox-aural-resolve-active
               '(:role buffer-entry :states (modified read-only))
               (list
                :module 'bs :mode 'bs-mode :occasion occasion)))
             (actions (emacsvox-aural-render-plan-before plan)))
        (should
         (equal
          (emacsvox-aural-render-plan-matched-rules plan)
          '(bs-buffer-modified-tone bs-buffer-read-only-tone)))
        (should
         (equal
          (mapcar #'emacsvox-aural-action-tone actions)
          '(buffer-modified buffer-read-only)))))))

(ert-deftest emacsvox-bs-buffer-line-submits-one-semantic-object ()
  "BS submits state tones and buffer speech through one aural transaction."
  (let ((target (generate-new-buffer " *emacsvox-bs-target*"))
        submitted)
    (unwind-protect
        (progn
          (with-current-buffer target
            (setq buffer-read-only t)
            (set-buffer-modified-p t))
          (with-temp-buffer
            (setq major-mode 'bs-mode)
            (insert "Heading\nSeparator\n")
            (let ((bs-current-list (list target)))
              (cl-letf
                  (((symbol-function 'emacsvox-aural-submit)
                    (lambda (content &rest arguments)
                      (setq submitted (cons content arguments)))))
                (emacsvox-bs-speak-buffer-line 'select-object))))
          (should
           (equal
            (plist-get (cdr submitted) :facts)
            '(:role buffer-entry :states (modified read-only))))
          (should (eq (plist-get (cdr submitted) :module) 'bs))
          (should
           (eq (plist-get (cdr submitted) :occasion) 'navigation))
          (should
           (equal
            (mapcar
             #'emacsvox-aural-compatibility-action-value
             (plist-get
              (cdr submitted) :compatibility-actions))
            '(select-object)))
          (should
           (string-match-p
            (regexp-quote (buffer-name target))
            (substring-no-properties (car submitted)))))
      (kill-buffer target))))

(ert-deftest emacsvox-bs-selected-buffer-is-one-native-submission ()
  "Leaving BS combines the transition cue and selected-buffer summary."
  (with-temp-buffer
    (rename-buffer " *emacsvox-bs-selected*" t)
    (setq buffer-read-only t mode-name "Fruit")
    (set-buffer-modified-p t)
    (let (submitted)
      (cl-letf
          (((symbol-function 'emacsvox-aural-submit)
            (lambda (content &rest arguments)
              (setq submitted (cons content arguments)))))
        (emacsvox-bs--submit-current-buffer 'open-object))
      (should
       (string-match-p
        (regexp-quote (buffer-name))
        (substring-no-properties (car submitted))))
      (should (eq 'voice-animate (get-text-property (1- (length (car submitted)))
                                                   'personality (car submitted))))
      (should
       (equal
        (plist-get (cdr submitted) :facts)
        '(:role buffer-entry :states (modified read-only))))
      (should (eq (plist-get (cdr submitted) :occasion) 'state-change))
      (should
       (equal
        (mapcar
         #'emacsvox-aural-compatibility-action-value
         (plist-get (cdr submitted) :compatibility-actions))
        '(open-object))))))

(ert-deftest emacsvox-bs-selection-feedback-is-target-aware ()
  "Only the matching BS selection command produces feedback."
  (let ((ems--interactive-fn-name 'bs-select-other-window)
        events)
    (cl-letf
        (((symbol-function 'emacsvox-bs--submit-current-buffer)
          (lambda (icon) (push icon events))))
      (emacsvox--advice-bs-select-after)
      (emacsvox--advice-bs-select-other-window-after))
    (should (equal events '(open-object)))))

(ert-deftest emacsvox-bs-row-feedback-is-target-aware ()
  "A programmatic mark keeps its return value and the active command."
  (let ((ems--interactive-fn-name 'other-command))
    (should (eq 'result (emacsvox-bs--mark #'identity 'result)))
    (should (eq ems--interactive-fn-name 'other-command))))

(ert-deftest emacsvox-bs-graphical-cycle-names-only-the-destination ()
  "BS still displays other names while speech reports just the chosen one."
  (skip-unless (display-graphic-p))
  (let* ((first (generate-new-buffer "Test Oranges.md"))
         (last (generate-new-buffer "Test Apples.el"))
         (bs--cycle-list (list first last))
         (last-command 'bs-cycle-next)
         (emacsvox-speak-messages t))
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer first)
          (setq-local header-line-format (list (propertize "Oranges" 'secret t)))
          (dolist (cmd '(bs-cycle-next bs-cycle-previous))
            (let* ((out (emacsvox-test--command-output cmd))
                   (forward (eq cmd 'bs-cycle-next)))
              (should (eq (current-buffer) (if forward last first)))
              (should (string-search (if forward "Oranges" "Apples") (current-message)))
              (should (string-search (if forward "Apples" "Oranges") (car out)))
              (should (= 1 (length (nth 1 out))))
              (when forward (should-not (string-search "Oranges" (car out))))
              (should-not (string-search "buffers:" (car out)))
              (dolist (s (cddr out))
                (should-not (string-search "Oranges" s))
                (should-not (string-search "buffers:" s))))))
      (kill-buffer first)
      (kill-buffer last))))

(ert-deftest emacsvox-bs-graphical-preview-reports-the-returned-window ()
  "A preview describes the other window or reports a suppressed display."
  (skip-unless (display-graphic-p))
  (let* ((target (generate-new-buffer "Test Apples.md"))
         (bs--buffer-coming-from target)
         (emacsvox-speak-messages t)
         bs-current-list menu)
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (with-current-buffer target (setq buffer-read-only t))
          (bs-show-in-buffer (list target))
          (setq menu (current-buffer))
          (dolist (blocked '(t nil))
            (let* ((display-buffer-overriding-action
                    (when blocked '(display-buffer-no-window (allow-no-window . t))))
                   (out (emacsvox-test--command-output 'bs-tmp-select-other-window))
                   (plans (nth 1 out))
                   (facts (emacsvox-aural-concrete-plan-facts (car plans))))
              (should (eq (current-buffer) menu))
              (should (eq blocked (null (get-buffer-window target))))
              (should-not (string-search "*buffer-selection*" (car out)))
              (should (= 1 (length plans)))
              (should (eq 'bs (plist-get (emacsvox-aural-concrete-plan-context (car plans))
                                        :module)))
              (if blocked
                  (progn
                    (should (string-search "No window opened" (car out)))
                    (should-not (string-search "/open-object." (car out)))
                    (should (equal '(operation-failed) (plist-get facts :events))))
                (should (string-search "Apples" (car out)))
                (should (string-search "/open-object." (car out)))
                (should (equal '(read-only) (plist-get facts :states)))))))
      (when (buffer-live-p menu) (kill-buffer menu))
      (kill-buffer target))))

(ert-deftest emacsvox-bs-graphical-target-name-and-mode ()
  "Row navigation, line review and selection describe the same buffer."
  (skip-unless (display-graphic-p))
  (let* ((target (generate-new-buffer "Test Oranges.md"))
         (bs--buffer-coming-from target)
         (bs--marked-buffers nil)
         bs-current-list menu)
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer target)
          (text-mode)
          (setq-local voice-lock-mode t
                      buffer-file-name (expand-file-name (buffer-name) temporary-file-directory)
                      mode-name (list "Fruit" " Salad" (propertize " Recipe" 'personality 'inaudible))
                      header-line-format (list (propertize "Oranges" 'secret t)))
          (bs-show-in-buffer (list target))
          (setq menu (current-buffer))
          (should (eq target (bs--current-buffer)))
          (should (search-forward "Test Oranges.md" (pos-eol) t))
          (should (search-forward "Test Oranges.md" (pos-eol) t))
          (dolist (cmd '(emacsvox-bs-speak-buffer-line emacsvox-speak-line bs-select))
            (let* ((out (emacsvox-test--command-output cmd))
                   (wire (car out)))
              (should (string-match-p "Test" wire))
              (should (string-match-p "Fruit Salad" wire))
              (should-not (string-match-p "Recipe" wire))
              (should-not (string-search "Buffer-Selection-Menu" wire))
              (emacsvox-test--check-live-only out "Oranges")
              (unless (eq cmd 'emacsvox-speak-line)
                (should (equal '(buffer-entry)
                               (mapcar (lambda (plan)
                                         (plist-get (emacsvox-aural-concrete-plan-facts plan)
                                                    :role))
                                       (nth 1 out)))))))
          (should (eq target (current-buffer))))
      (when (buffer-live-p menu) (kill-buffer menu))
      (kill-buffer target))))

(ert-deftest emacsvox-bs-graphical-save-cue-requires-a-write ()
  "An unchanged buffer and an actual write give different feedback."
  (skip-unless (display-graphic-p))
  (let* ((path (make-temp-file "Apples" nil ".txt"))
         (target (find-file-noselect path))
         (bs--buffer-coming-from target)
         (emacsvox-speak-messages nil)
         (make-backup-files nil)
         bs-current-list menu)
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer target)
          (insert "Apples\n")
          (bs-show-in-buffer (list target))
          (setq menu (current-buffer))
          (dolist (changed '(t nil))
            (let* ((out (emacsvox-test--command-output 'bs-save))
                   (plans (nth 1 out)))
              (should (equal "Apples\n" (with-temp-buffer
                                        (insert-file-contents path) (buffer-string))))
              (should-not (buffer-modified-p target))
              (if changed
                  (progn
                    (should (string-search "/save-object." (car out)))
                    (should (= (length plans) 1))
                    (should (equal '(operation-completed)
                                   (plist-get (emacsvox-aural-concrete-plan-facts
                                               (car plans)) :events))))
                (should-not (string-search "/save-object." (car out)))
                (should-not plans)))))
      (when (buffer-live-p menu) (kill-buffer menu))
      (when (buffer-live-p target)
        (with-current-buffer target (set-buffer-modified-p nil))
        (kill-buffer target))
      (delete-file path))))

(ert-deftest emacsvox-bs-graphical-marks-and-wrapping ()
  "Confirm changes once, including backward marks, wrapping and unmark all."
  (skip-unless (display-graphic-p))
  (let* ((first (generate-new-buffer "Test Oranges.md"))
         (second (generate-new-buffer "Test Pears"))
         (third (generate-new-buffer "Test Kiwi"))
         (bs--buffer-coming-from first)
         (bs--marked-buffers nil)
         (emacsvox-speak-messages nil)
         bs-current-list menu)
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer first)
          (setq-local header-line-format (list (propertize "Oranges" 'secret t)))
          (bs-show-in-buffer (list first second third))
          (setq menu (current-buffer))
          (let* ((out (emacsvox-test--command-output 'bs-mark-current))
                 (wire (car out)))
            (should (eq (bs--current-buffer) second))
            (should (string-search "/mark-object." wire))
            (should (< (string-search "Marked Test" wire) (string-search "Test Pears" wire)))
            (emacsvox-test--check-live-only out "Oranges"))
          (emacsvox-test--command-output 'bs-mark-current)
          (let ((wire (car (emacsvox-test--command-output 'bs-unmark-previous))))
            (should (eq (bs--current-buffer) second))
            (should (string-search "Unmarked" wire))
            (should (string-search "/deselect-object." wire))
            (should (= 2 (length (split-string wire "Test Pears")))))
          (bs-up 1)
          (let ((wire (car (emacsvox-test--command-output 'bs-mark-current))))
            (should (string-search "Test Pears" wire))
            (should-not (string-search "/mark-object." wire)))
          (emacsvox-test--command-output 'bs-unmark-all)
          (should-not (nth 1 (emacsvox-test--command-output 'bs-unmark-all)))
          (bs-up 1)
          (let ((wire (car (emacsvox-test--command-output 'bs-mark-current -2))))
            (should (string-search "Marked 2 buffers" wire))
            (should (= 2 (length (split-string wire "/mark-object\\."))))
            (should (string-search "Test Pears" wire)))
          (let ((wire (car (emacsvox-test--command-output 'bs-unmark-current 3))))
            (should (string-search "Unmarked 2 buffers" wire))
            (should (= 2 (length (split-string wire "/deselect-object\\.")))))
          (bs-up 1)
          (let ((wire (car (emacsvox-test--command-output 'bs-up))))
            (should (eq (bs--current-buffer) third))
            (should (string-search "Test Kiwi" wire))
            (should (string-search "/select-object." wire)))
          (let ((out (emacsvox-test--command-output 'bs-down)))
            (should (eq (bs--current-buffer) first))
            (emacsvox-test--check-live-only out "Oranges"))
          (bs-show-in-buffer (list first))
          (dolist (pair '((bs-up "First buffer") (bs-down "Last buffer")))
            (let ((wire (car (emacsvox-test--command-output (car pair)))))
              (should (string-search (cadr pair) wire))
              (should-not (string-search "/select-object." wire)))))
      (dolist (buffer (list menu first second third))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest emacsvox-bs-graphical-deleting-last-entry ()
  "Both delete commands can leave just the header in BS."
  (skip-unless (display-graphic-p))
  (dolist (cmd '(bs-delete bs-delete-backward))
    (let* ((target (generate-new-buffer "Test Apples.el"))
           (bs--buffer-coming-from target)
           bs-current-list menu)
      (unwind-protect
          (save-window-excursion
            (bs-show-in-buffer (list target))
            (setq menu (current-buffer))
            (let ((out (emacsvox-test--command-output cmd)))
              (should-not (buffer-live-p target))
              (should-not bs-current-list)
              (should (string-search "No buffers" (car out)))
              (should (string-search "/delete-object." (car out))))
            (dolist (move '(bs-up bs-down))
              (let ((out (emacsvox-test--command-output move)))
                (should (string-search "No buffers" (car out)))
                (should-not (string-search "/select-object." (car out))))))
        (when (buffer-live-p menu) (kill-buffer menu))
        (when (buffer-live-p target) (kill-buffer target))))))

(provide 'emacsvox-bs-tests)
;;; emacsvox-bs-tests.el ends here

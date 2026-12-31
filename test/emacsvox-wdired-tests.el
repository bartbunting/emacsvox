;;; emacsvox-wdired-tests.el --- Wdired advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated Wdired advice.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'ert-x)
(require 'emacsvox-test-speech)
(require 'dired-aux)
(require 'wdired)

(let ((module
       (expand-file-name
        "../lisp/integrations/emacsvox-wdired.el"
        (file-name-directory (or load-file-name buffer-file-name)))))
  ;; Exercise source even when a compiled integration module exists.
  (load module nil nil))

(defconst emacsvox-test--wdired-after-advice
  '((wdired-next-line emacsvox--advice-wdired-next-line-after)
    (wdired-previous-line emacsvox--advice-wdired-previous-line-after))
  "Native after-advice registrations in the Wdired integration.")

(defconst emacsvox-test--wdired-around-advice
  '((wdired-upcase-word emacsvox--advice-wdired-upcase-word-around)
    (wdired-capitalize-word emacsvox--advice-wdired-capitalize-word-around)
    (wdired-downcase-word emacsvox--advice-wdired-downcase-word-around)
    (wdired-set-bit emacsvox--advice-wdired-set-bit-around)
    (wdired-toggle-bit emacsvox--advice-wdired-toggle-bit-around)
    (wdired-mouse-toggle-bit
     emacsvox--advice-wdired-mouse-toggle-bit-around)
    (wdired-abort-changes
     emacsvox--advice-wdired-abort-changes-around)
    (wdired-finish-edit
     emacsvox--advice-wdired-finish-edit-around)
    (wdired-exit emacsvox--advice-wdired-exit-around)
    (wdired-change-to-wdired-mode
     emacsvox--advice-wdired-change-to-wdired-mode-around)
    (dired-toggle-read-only
     emacsvox--advice-dired-toggle-read-only-around))
  "Native around-advice registrations in the Wdired integration.")

(ert-deftest emacsvox-wdired-advice-is-directly-registered ()
  "Every migrated Wdired command has native advice."
  (dolist (entry
           (append
            emacsvox-test--wdired-after-advice
            emacsvox-test--wdired-around-advice))
    (pcase-let ((`(,target ,function) entry))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-wdired-navigation-feedback-is-target-aware ()
  "Only the matching interactive Wdired movement presents its entry."
  (let ((ems--interactive-fn-name 'wdired-previous-line)
        events)
    (cl-letf
        (((symbol-function 'emacsvox-dired-present-current)
          (lambda (&rest arguments)
            (push arguments events))))
      (emacsvox--advice-wdired-next-line-after)
      (emacsvox--advice-wdired-previous-line-after))
    (should
     (equal
      events
      '((select-object navigation focus-entered))))))

(ert-deftest emacsvox-wdired-edit-feedback-is-target-aware-and-semantic ()
  "Give one edit result only when a case command changes a filename."
  (let* ((directory (make-temp-file "emacsvox-wdired-" t))
         (file (expand-file-name "Apple" directory))
         buffer)
    (unwind-protect
        (save-window-excursion
          (write-region "fruit" nil file nil 'silent)
          (switch-to-buffer (setq buffer (dired-noselect directory)))
          (should (dired-goto-file file))
          (wdired-change-to-wdired-mode)
          (dolist (step '((wdired-upcase-word 0 "Apple")
                          (wdired-capitalize-word 1 "Apple")
                          (wdired-upcase-word 1 "APPLE" filename-upcase)
                          (wdired-upcase-word 1 "APPLE")
                          (wdired-downcase-word -1 "apple" filename-downcase)
                          (wdired-capitalize-word 1 "Apple" filename-capitalize)))
            (if (< (cadr step) 0) (end-of-line) (dired-move-to-filename))
            (pcase-let* ((`(,cmd ,arg ,expected . ,rest) step)
                         (kind (car rest))
                         (`(,wire ,plans . ,_)
                          (emacsvox-test--command-output cmd arg)))
              (should (equal expected (dired-get-filename 'no-dir)))
              (if kind
                  (let ((facts (emacsvox-aural-concrete-plan-facts (car plans))))
                    (should (= 1 (length plans)))
                    (should (equal (plist-get facts :events) '(object-changed)))
                    (should (eq (plist-get facts :filesystem-edit-kind) kind))
                    (should (string-search "file name" wire)))
                (should-not plans)
                (should-not (string-match-p "^[qalpt] " wire)))))
          (wdired-abort-changes))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer (set-buffer-modified-p nil))
        (kill-buffer buffer))
      (delete-directory directory t))))

(ert-deftest emacsvox-wdired-permission-feedback-requires-a-changed-bit ()
  "Advancing past an invalid or unchanged bit is not a permission edit."
  (let* ((directory (make-temp-file "emacsvox-wdired-" t))
         (file (expand-file-name "Apple" directory))
         (wdired-allow-to-change-permissions t)
         buffer)
    (unwind-protect
        (save-window-excursion
          (write-region "fruit" nil file nil 'silent)
          (set-file-modes file #o600)
          (switch-to-buffer (setq buffer (dired-noselect directory "-al")))
          (should (dired-goto-file file))
          (wdired-change-to-wdired-mode)
          (skip-unless wdired--perm-beg)
          (let ((bit (+ (line-beginning-position) wdired--perm-beg)))
            (dolist (event '(?r ?w ?- ?- ?\s))
              (goto-char bit)
              (let* ((old (char-after))
                     (last-command-event event)
                     (command (if (eq event ?\s) 'wdired-toggle-bit 'wdired-set-bit))
                     (out (emacsvox-test--command-output command))
                     (plans (cadr out)))
                (should (= (point) (1+ bit)))
                (should (eq (char-after bit) (if (eq event ?-) ?- ?r)))
                (if (eq old (char-after bit))
                    (progn
                      (should-not plans)
                      (should-not (string-search "/button." (car out))))
                  (should (= (length plans) 1))
                  (should (string-search "/button." (car out)))
                  (should (eq (plist-get (emacsvox-aural-concrete-plan-facts (car plans))
                                         :filesystem-edit-kind)
                              (if (eq event ?\s) 'permission-toggled 'permission-set)))))))
          (wdired-abort-changes))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer (set-buffer-modified-p nil))
        (kill-buffer buffer))
      (delete-directory directory t))))

(ert-deftest emacsvox-wdired-operation-result-runs-once-and-is-semantic ()
  "Committing Wdired changes submits one native operation result."
  (let ((ems--interactive-fn-name 'wdired-finish-edit)
        (visible-message "Earlier message")
        (calls 0)
        submission)
    (cl-letf
        (((symbol-function 'current-message)
          (lambda () visible-message))
         ((symbol-function 'emacsvox-dired--submit-message)
          (lambda (&rest arguments)
            (setq submission arguments))))
      (should
       (eq
        'committed
        (emacsvox--advice-wdired-finish-edit-around
         (lambda (&rest arguments)
           (should-not emacsvox-speak-messages)
           (should (equal arguments '(confirm)))
           (setq
            calls (1+ calls)
            visible-message "Changes committed")
           'committed)
         'confirm))))
    (should (= calls 1))
    (should
     (equal
      submission
      '("Changes committed"
        (:role filesystem-operation
         :filesystem-operation-kind wdired-commit
         :events (operation-completed))
        state-change save-object)))))

(ert-deftest emacsvox-wdired-enter-is-one-context-preserving-submission ()
  "Entering Wdired owns its message and preserves source context."
  (let ((ems--interactive-fn-name 'dired-toggle-read-only)
        (calls 0)
        submission)
    (cl-letf
        (((symbol-function 'emacsvox-aural-capture-context)
          (lambda (&rest arguments)
            (should (equal arguments '(dired state-change)))
            '(:module dired :occasion state-change :captured t)))
         ((symbol-function 'emacsvox-dired--submit-message)
          (lambda (&rest arguments)
            (setq
             submission
             (cons emacsvox-aural-submission-context arguments)))))
      (should
       (eq
        'entered
        (emacsvox--advice-dired-toggle-read-only-around
         (lambda ()
           (should-not emacsvox-speak-messages)
           (setq calls (1+ calls))
           'entered)))))
    (should (= calls 1))
    (should
     (equal
      submission
      '((:module dired :occasion state-change :captured t)
        "Entering writable Dired mode"
        (:role filesystem-operation
         :filesystem-operation-kind wdired-edit
         :events (operation-started))
        state-change open-object)))))

(ert-deftest emacsvox-wdired-nested-entry-does-not-duplicate-feedback ()
  "The public Dired toggle owns feedback when it calls the Wdired entry point."
  (let ((ems--interactive-fn-name 'dired-toggle-read-only)
        (calls 0)
        submissions)
    (cl-letf
        (((symbol-function 'emacsvox-dired--submit-message)
          (lambda (&rest arguments)
            (push arguments submissions))))
      (emacsvox--advice-dired-toggle-read-only-around
       (lambda ()
         (emacsvox--advice-wdired-change-to-wdired-mode-around
          (lambda ()
            (setq calls (1+ calls))
            'entered)))))
    (should (= calls 1))
    (should (= (length submissions) 1))
    (should
     (eq
      (plist-get (cadar submissions) :filesystem-operation-kind)
      'wdired-edit))))

(ert-deftest emacsvox-wdired-real-enter-and-abort-have-native-feedback ()
  "A real Wdired cycle enters and aborts with one native result per command."
  (let* ((directory (make-temp-file "emacsvox-wdired-" t))
         (file (expand-file-name "entry.txt" directory))
         buffer
         submissions)
    (unwind-protect
        (progn
          (write-region "entry" nil file nil 'silent)
          (setq buffer (dired-noselect directory))
          (with-current-buffer buffer
            (cl-letf
                (((symbol-function 'emacsvox-aural-submit)
                  (lambda (content &rest arguments)
                    (push (cons content arguments) submissions))))
              (funcall-interactively #'dired-toggle-read-only)
              (should (derived-mode-p 'wdired-mode))
              (funcall-interactively #'wdired-abort-changes)
              (should (derived-mode-p 'dired-mode)))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer))
      (delete-directory directory t))
    (should (= (length submissions) 2))
    (should
     (equal
      (mapcar
       (lambda (submission)
         (let ((facts (plist-get (cdr submission) :facts)))
           (list
            (plist-get facts :filesystem-operation-kind)
            (car (plist-get facts :events)))))
       (nreverse submissions))
      '((wdired-edit operation-started)
        (wdired-abort operation-completed))))))

(ert-deftest emacsvox-wdired-pending-name-still-describes-the-original-entry ()
  "Changing the spelling must not take the type of another existing entry."
  (let* ((directory (make-temp-file "emacsvox-wdired-" t))
         (file (expand-file-name "Blue" directory))
         (other (expand-file-name "Green" directory))
         buffer)
    (unwind-protect
        (save-window-excursion
          (write-region "fruit" nil file nil 'silent)
          (make-directory other)
          (switch-to-buffer (setq buffer (dired-noselect directory "-al")))
          (should (dired-goto-file file))
          (wdired-change-to-wdired-mode)
          (let* ((out (emacsvox-test--command-output #'wdired-upcase-word))
                 (plan (car (last (cadr out))))
                 (facts (emacsvox-aural-concrete-plan-facts plan)))
            (should (equal "BLUE" (dired-get-filename 'no-dir)))
            (should (eq (plist-get facts :filesystem-edit-kind) 'filename-upcase))
            (should (eq (plist-get facts :entry-kind) 'file)))
          (dired-move-to-filename)
          (delete-region (point) (line-end-position))
          (insert "Green")
          (forward-line 1)
          (let* ((out (emacsvox-test--command-output #'wdired-previous-line))
                 (plan (car (last (cadr out))))
                 (facts (emacsvox-aural-concrete-plan-facts plan)))
            (should (string-search "Green" (car out)))
            (should (equal (plist-get facts :events) '(focus-entered)))
            (should (eq (plist-get facts :entry-kind) 'file)))
          (wdired-abort-changes)
          (should (file-regular-p file))
          (should (file-directory-p other)))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer (set-buffer-modified-p nil))
        (kill-buffer buffer))
      (delete-directory directory t))))

(ert-deftest emacsvox-wdired-finish-reports-the-actual-result ()
  "Only a completed rename earns Save, including after identical messages."
  (let* ((directory (make-temp-file "emacsvox-wdired-" t))
         (file (expand-file-name "Apple" directory))
         (destination (expand-file-name "Pear" directory))
         (wdired-create-parent-directories nil)
         (dired-create-destination-dirs nil)
         (dired-vc-rename-file nil)
         (emacsvox-speak-messages t)
         buffer)
    (unwind-protect
        (save-window-excursion
          (write-region "Fruit" nil file nil 'silent)
          (switch-to-buffer (setq buffer (dired-noselect directory)))
          (dolist (step '(abort unchanged undone failed renamed))
            (should (dired-goto-file file))
            (wdired-change-to-wdired-mode)
            (unless (eq step 'unchanged)
              (dired-move-to-filename)
              (delete-region (point) (line-end-position))
              (insert (pcase step
                        ('failed "Missing/Pear")
                        ('undone "Apple")
                        (_ "Pear"))))
            (let* ((abort (eq step 'abort))
                   (unchanged (memq step '(unchanged undone)))
                   (failed (eq step 'failed))
                   (key (cond (abort "C-c C-k")
                              (unchanged "C-x C-s")
                              (t "C-c C-c"))))
              (when unchanged (message "(No changes to be performed)"))
              (when failed (message "1 actions failed--type ? for details"))
              (pcase-let* ((`(,wire ,plans ,history ,_diagnostics)
                            (emacsvox-test--command-output (key-binding (kbd key))))
                           (plan (car (last plans)))
                           (facts (emacsvox-aural-concrete-plan-facts plan)))
                (should (derived-mode-p 'dired-mode))
                (should (file-exists-p (if (eq step 'renamed) destination file)))
                (should-not (file-exists-p (if (eq step 'renamed) file destination)))
                (should (eq (plist-get facts :filesystem-operation-kind)
                            (if abort 'wdired-abort 'wdired-commit)))
                (should (equal (plist-get facts :events)
                               (cond (failed '(operation-failed))
                                     (unchanged nil)
                                     (t '(operation-completed)))))
                (should (string-search
                         (cond (abort "Changes aborted")
                               (failed "actions failed")
                               (unchanged "No changes")
                               (t "Renaming"))
                         wire))
                (should (string-search (if abort "wdired-abort" "wdired-commit") history))
                (if (eq step 'renamed)
                    (should (string-search "/save-object." wire))
                  (should-not (string-search "/save-object." wire)))
                (when abort (should (string-search "/close-object." wire)))
                (when failed (should (string-search "/warn-user." wire)))
                (when unchanged (should-not (string-search "/warn-user." wire)))))))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer (set-buffer-modified-p nil))
        (kill-buffer buffer))
      (delete-directory directory t))))

(ert-deftest emacsvox-wdired-finish-counts-new-flags-with-other-changes ()
  "An empty name flags the file.  Keep the result of any other edit."
  (dolist (step '(two already mixed failed))
    (let* ((directory (make-temp-file "emacsvox-wdired-" t))
           (apple (expand-file-name "Apple" directory))
           (pear (expand-file-name "Pear" directory))
           (wdired-create-parent-directories nil)
           (dired-create-destination-dirs nil)
           (dired-vc-rename-file nil)
           (emacsvox-speak-messages (memq step '(already mixed)))
           buffer)
      (unwind-protect
          (save-window-excursion
            (dolist (file (list apple pear)) (write-region "Fruit" nil file nil 'silent))
            (switch-to-buffer (setq buffer (dired-noselect directory)))
            (should (dired-goto-file apple))
            (when (eq step 'already) (dired-flag-file-deletion 1))
            (wdired-change-to-wdired-mode)
            (dolist (file (list apple pear))
              (should (dired-goto-file file))
              (dired-move-to-filename)
              (delete-region (point) (line-end-position))
              (when (equal file pear)
                (pcase step
                  ('mixed (insert "Plum"))
                  ('failed (insert "Missing/Plum")))))
            (pcase-let* ((`(,wire ,plans . ,_) (emacsvox-test--command-output
                                               #'wdired-finish-edit))
                         (facts (emacsvox-aural-concrete-plan-facts (car (last plans)))))
              (should (file-exists-p apple))
              (should (file-exists-p (if (eq step 'mixed)
                                         (expand-file-name "Plum" directory) pear)))
              (should (= (how-many "^D" (point-min) (point-max))
                         (if (memq step '(two already)) 2 1)))
              (should (string-search (if (eq step 'two) "2 files flagged for deletion"
                                       "1 file flagged for deletion") wire))
              (should (eq 'wdired-commit (plist-get facts :filesystem-operation-kind)))
              (should (equal (plist-get facts :events)
                             (if (eq step 'failed) '(operation-failed)
                               '(operation-completed))))
              (pcase step
                ('failed (should (string-search "actions failed" wire)))
                ('mixed (should (string-search "Renaming" wire)))
                (_ (should (string-search "/mark-object." wire))
                   (should-not (string-search "Committed" wire))
                   (should-not (string-search "/save-object." wire))))))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer (set-buffer-modified-p nil))
          (kill-buffer buffer))
        (delete-directory directory t)))))

(ert-deftest emacsvox-wdired-edit-kind-is-registered ()
  "The Wdired edit discriminator is part of the aural vocabulary."
  (should (emacsvox-aural-semantic 'filesystem-edit-kind))
  (should
   (memq
    'filename-capitalize
    (emacsvox-aural-semantic-allowed-values
     (emacsvox-aural-semantic 'filesystem-edit-kind)))))

(ert-deftest emacsvox-wdired-graphical-permission-in-another-window ()
  "A mouse edit should announce the clicked file once, before committing."
  (skip-unless (display-graphic-p))
  (ert-with-temp-directory directory
    (let* ((file (expand-file-name "Fruit" directory))
           (wdired-allow-to-change-permissions t)
           buffer)
      (with-temp-file file (insert "Fruit"))
      (set-file-modes file #o640)
      (skip-unless (eql #o640 (file-modes file)))
      (unwind-protect
          (save-window-excursion
            (delete-other-windows)
            (let ((from (selected-window))
                  (to (split-window-below)))
              (select-window to)
              (switch-to-buffer (setq buffer (dired-noselect directory "-al")))
              (should (dired-goto-file file))
              (wdired-change-to-wdired-mode)
              (skip-unless wdired--perm-beg)
              ;; The first edit installs Wdired's permission keymap.
              (goto-char (+ (pos-bol) wdired--perm-beg))
              (wdired-set-bit ?r)
              (redisplay t)
              (let* ((bit (+ (pos-bol) wdired--perm-beg 3))
                     (event (list 'mouse-1 (posn-at-point bit to)))
                     (command (lookup-key (get-text-property bit 'keymap) [mouse-1])))
                (should (eq command 'wdired-mouse-toggle-bit))
                (select-window from)
                (let* ((out (emacsvox-test--command-output
                             (lambda () (interactive)
                               (call-interactively command nil (vector event)))))
                       (plans (cadr out))
                       (facts (emacsvox-aural-concrete-plan-facts (car plans))))
                  (should (eq (selected-window) to))
                  (should (= (char-after bit) ?-))
                  (should (= 1 (length plans)))
                  (should (eq 'permission-toggled (plist-get facts :filesystem-edit-kind)))
                  (should (eq 'file (plist-get facts :entry-kind)))
                  (should (= #o640 (file-modes file))))
                (wdired-finish-edit)
                (should (= #o600 (file-modes file))))))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer (set-buffer-modified-p nil) (kill-buffer)))))))

(provide 'emacsvox-wdired-tests)
;;; emacsvox-wdired-tests.el ends here

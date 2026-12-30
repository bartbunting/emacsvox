;;; emacsvox-buff-menu-tests.el --- Buffer Menu advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated Buffer Menu advice.

;;; Code:

(require 'ert)
(require 'emacsvox-test-speech)

(let ((module
       (expand-file-name
        "../lisp/integrations/emacsvox-buff-menu.el"
        (file-name-directory (or load-file-name buffer-file-name)))))
  ;; Exercise source even when a compiled integration module exists.
  (load module nil nil))

(defconst emacsvox-test--buff-menu-after-targets
  '(Buffer-menu-bury
    Buffer-menu-select
    Buffer-menu-toggle-read-only
    Buffer-menu-not-modified
    Buffer-menu-1-window
    Buffer-menu-2-window
    Buffer-menu-this-window
    Buffer-menu-other-window)
  "Current Emacs 31 Buffer Menu targets using direct after advice.")

(ert-deftest emacsvox-buff-menu-advice-is-directly-registered ()
  "Buffer Menu advice is attached directly to current Emacs 31 targets."
  (dolist (target emacsvox-test--buff-menu-after-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (should (fboundp target))
      (should (fboundp function))
      (should (advice-member-p function target))))
  (dolist (command '(Buffer-menu-delete-backwards Buffer-menu-delete Buffer-menu-mark
                     Buffer-menu-save Buffer-menu-unmark Buffer-menu-backup-unmark
                     Buffer-menu-unmark-all Buffer-menu-unmark-all-buffers))
    (should (advice-member-p #'emacsvox-buff-menu--mark command)))
  (should (advice-member-p #'emacsvox-buff-menu--execute 'Buffer-menu-execute))
  (dolist (command '(buffer-menu buffer-menu-other-window))
    (should (advice-member-p #'emacsvox-buff-menu--display command)))
  (should
   (advice-member-p
    #'emacsvox--advice-list-buffers-filter-return
    'list-buffers))
  (should
   (advice-member-p
    #'emacsvox--advice-Buffer-menu-visit-tags-table-before
    'Buffer-menu-visit-tags-table))
  (should
   (advice-member-p
    #'emacsvox--advice-buffer-menu-quit-window-around
    'quit-window)))

(ert-deftest emacsvox-buff-menu-obsolete-quit-remains-absent ()
  "Buffer Menu support does not recreate its removed quit command."
  (should-not (fboundp 'Buffer-menu-quit))
  (should-not
   (fboundp 'emacsvox--advice-Buffer-menu-quit-after)))

(ert-deftest emacsvox-buff-menu-graphical-list-uses-returned-window ()
  "Read a real opened list and leave focus alone for a suppressed display."
  (skip-unless (display-graphic-p))
  (let ((target (generate-new-buffer "Test Apples.el"))
        (emacsvox-speak-messages t)
        menu)
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (switch-to-buffer target)
          (let* ((display-buffer-overriding-action
                  '(display-buffer-no-window (allow-no-window . t)))
                 (out (emacsvox-test--command-output 'list-buffers)))
            (should (eq target (current-buffer)))
            (should (string-search "No window opened" (car out)))
            (should-not (string-search "/open-object." (car out))))
          (let ((out (emacsvox-test--command-output 'list-buffers)))
            (setq menu (current-buffer))
            (should (eq major-mode 'Buffer-menu-mode))
            (should (eq menu (window-buffer)))
            (should (eq target (Buffer-menu-buffer)))
            (should (string-search "Test Apples.el" (car out)))
            (should (string-search "/open-object." (car out)))))
      (when (buffer-live-p menu) (kill-buffer menu))
      (kill-buffer target))))

(ert-deftest emacsvox-buff-menu-graphical-marks-at-end-of-list ()
  "Moving onto the blank last line must not turn a mark into an error."
  (skip-unless (display-graphic-p))
  (let ((target (generate-new-buffer "Test Apples.el")) menu)
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer (setq menu (list-buffers-noselect nil (list target))))
          (dolist (step '((Buffer-menu-delete 0 "D") (Buffer-menu-unmark 0 " ")
                          (Buffer-menu-save 2 "S")))
            (Buffer-menu-beginning)
            (emacsvox-test--command-output (car step))
            (should (eobp))
            (Buffer-menu-beginning)
            (should (equal (aref (tabulated-list-get-entry) (nth 1 step)) (nth 2 step))))
          (should (buffer-live-p target))
          (emacsvox-test--command-output 'emacsvox-list-buffers-next-line)
          (should (eobp)))
      (when (buffer-live-p menu) (kill-buffer menu))
      (kill-buffer target))))

(ert-deftest emacsvox-buff-menu-graphical-marked-buffer-and-destination ()
  "Distinguish changed marks from the new row and count each buffer once."
  (skip-unless (display-graphic-p))
  (let ((first (generate-new-buffer "Test Oranges.md"))
        (second (generate-new-buffer "Test Pears"))
        (emacsvox-speak-messages nil) menu)
    (unwind-protect
        (save-window-excursion
          (with-current-buffer first
            (setq-local header-line-format (list (propertize "Oranges" 'secret t))))
          (switch-to-buffer (setq menu (list-buffers-noselect nil (list first second))))
          (Buffer-menu-beginning)
          (let* ((out (emacsvox-test--command-output 'Buffer-menu-save))
                 (wire (car out)))
            (should (string-search "/mark-object." wire))
            (should-not (string-search "/save-object." wire))
            (should (< (string-search "Marked for saving Test" wire)
                       (string-search "Test Pears" wire)))
            (should (eq second (Buffer-menu-buffer)))
            (emacsvox-test--check-live-only out "Oranges"))
          (Buffer-menu-beginning)
          (let ((wire (car (emacsvox-test--command-output 'Buffer-menu-save))))
            (should (string-search "Test Pears" wire))
            (should-not (string-search "/mark-object." wire))
            (should-not (string-search "Marked" wire)))
          (Buffer-menu-beginning)
          (let ((wire (car (emacsvox-test--command-output 'Buffer-menu-delete 2))))
            (should (string-search "Marked for deletion 2 buffers" wire))
            (should (string-search "Last buffer" wire))
            (should-not (string-search "/delete-object." wire))
            (should (= 2 (length (split-string wire "/mark-object\\.")))))
          (let ((wire (car (emacsvox-test--command-output 'Buffer-menu-unmark-all))))
            (should (string-search "Unmarked 2 buffers" wire))
            (should (= 2 (length (split-string wire "/deselect-object\\.")))))
          (should-not (nth 1 (emacsvox-test--command-output 'Buffer-menu-unmark-all)))
          (Buffer-menu-beginning)
          (emacsvox-test--command-output 'Buffer-menu-mark)
          (let ((wire (car (emacsvox-test--command-output 'Buffer-menu-backup-unmark))))
            (should (eq first (Buffer-menu-buffer)))
            ;; On Emacs 30, backing up onto the first row leaves its mark.
            (if (equal ">" (aref (tabulated-list-get-entry) 0))
                (progn
                  (should-not (string-search "Unmarked" wire))
                  (should-not (string-search "/deselect-object." wire)))
              (should (string-search "Unmarked" wire)))
            (should (= 2 (length (split-string wire "Test ")))))
          (forward-line)
          (emacsvox-test--command-output 'Buffer-menu-mark)
          (let ((wire (car (emacsvox-test--command-output 'Buffer-menu-backup-unmark))))
            (should (eq second (Buffer-menu-buffer)))
            (should (equal " " (aref (tabulated-list-get-entry) 0)))
            (should (string-search "Unmarked" wire))
            (should (= 2 (length (split-string wire "Test Pears"))))))
      (dolist (buffer (list menu first second))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest emacsvox-buff-menu-graphical-execute-counts-outcomes ()
  "Only writes and actual closes count, even if a buffer refuses to close."
  (skip-unless (display-graphic-p))
  (let* ((path (make-temp-file "TestPine" nil ".txt"))
         (target (find-file-noselect path))
         (clean (generate-new-buffer "Test Lime"))
         (refusal (generate-new-buffer "Test Pear"))
         (closed (generate-new-buffer "Test Plum"))
         (make-backup-files nil) (emacsvox-speak-messages nil) menu)
    (unwind-protect
        (save-window-excursion
          (with-current-buffer target
            (insert "Apples\n")
            (add-hook 'after-save-hook (lambda () (insert "Unsaved\n")) nil t))
          (with-current-buffer refusal
            (add-hook 'kill-buffer-query-functions #'ignore nil t))
          (switch-to-buffer
           (setq menu (list-buffers-noselect nil (list clean target refusal closed))))
          (Buffer-menu-beginning)
          (Buffer-menu-save)
          (Buffer-menu-save)
          (Buffer-menu-delete 2)
          (let ((wire (car (emacsvox-test--command-output 'Buffer-menu-execute))))
            (should (string-search "1 saved" wire))
            (should (string-search "1 closed" wire))
            (should (string-search "1 still open" wire))
            (should (string-search "/task-done." wire)))
          (should (equal "Apples\n" (with-temp-buffer
                                    (insert-file-contents path) (buffer-string))))
          (should (buffer-modified-p target))
          (should (buffer-live-p refusal))
          (should-not (buffer-live-p closed))
          (let ((wire (car (emacsvox-test--command-output 'Buffer-menu-execute))))
            (should (string-search "0 saved" wire))
            (should (string-search "0 closed" wire))
            (should (string-search "1 still open" wire))
            (should-not (string-search "/task-done." wire))))
      (dolist (buffer (list menu clean refusal closed target))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer
            (remove-hook 'kill-buffer-query-functions #'ignore t)
            (set-buffer-modified-p nil))
          (kill-buffer buffer)))
      (delete-file path))))

(ert-deftest emacsvox-buff-menu-modified-feedback-uses-native-argument ()
  "Modified feedback reflects the native optional argument."
  (let ((ems--interactive-fn-name 'Buffer-menu-not-modified)
        events)
    (cl-letf (((symbol-function 'emacsvox-buff-menu--present-row)
               (lambda (&rest args) (push (cons 'line args) events))))
      (emacsvox--advice-Buffer-menu-not-modified-after t)
      (setq ems--interactive-fn-name 'Buffer-menu-not-modified)
      (emacsvox--advice-Buffer-menu-not-modified-after nil))
    (should
     (equal
      (nreverse events)
      '((line modified-object after)
        (line unmodified-object after))))))

(ert-deftest emacsvox-buff-menu-row-feedback-is-target-aware ()
  "A programmatic mark keeps its return value and the active command."
  (let ((ems--interactive-fn-name 'other-command))
    (should (eq 'result (emacsvox-buff-menu--mark #'identity 'result)))
    (should (eq ems--interactive-fn-name 'other-command))))

(ert-deftest emacsvox-buff-menu-quit-feedback-is-mode-scoped ()
  "Interactive quit feedback is limited to Buffer Menu origins."
  (let ((ems--interactive-fn-name 'quit-window)
        (calls 0)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'emacsvox-speak-mode-line)
               (lambda () (push 'mode-line events))))
      (with-temp-buffer
        (setq major-mode 'Buffer-menu-mode)
        (should
         (eq
          'quit
          (emacsvox--advice-buffer-menu-quit-window-around
           (lambda ()
             (setq calls (1+ calls))
             'quit)))))
      (setq ems--interactive-fn-name 'quit-window)
      (with-temp-buffer
        (should
         (eq
          'quit
          (emacsvox--advice-buffer-menu-quit-window-around
           (lambda ()
             (setq calls (1+ calls))
             'quit))))))
    (should (eq ems--interactive-fn-name 'quit-window))
    (should (= calls 2))
    (should
     (equal
      (nreverse events)
      '((icon close-object) mode-line)))))

(ert-deftest emacsvox-buff-menu-row-reports-independent-target-states ()
  "Read-only buffers can still have unsaved changes."
  (with-temp-buffer
    (let ((target (current-buffer)))
      (dolist (states '(nil (modified) (read-only) (modified read-only)))
        (set-buffer-modified-p (memq 'modified states))
        (setq buffer-read-only (memq 'read-only states))
        (with-temp-buffer
          (setq major-mode 'Buffer-menu-mode)
          (insert (propertize "row" 'tabulated-list-id target))
          (goto-char (point-min))
          (let (reports)
            (cl-letf (((symbol-function 'emacsvox-aural-submit)
                       (lambda (text &rest args) (push (cons text args) reports)))
                      ((symbol-function 'emacsvox-icon)
                       (lambda (&rest _) (ert-fail "Unexpected separate cue"))))
              (emacsvox-list-buffers-speak-buffer-line))
            (should (= (length reports) 1))
            (let* ((args (cdar reports)) (facts (plist-get args :facts)))
              (should (eq (plist-get args :module) 'buff-menu))
              (should (eq (plist-get facts :role) 'buffer-entry))
              (should (equal (plist-get facts :states) states))
              (should (eq (and (string-match-p "read-only" (caar reports)) t)
                          (and (memq 'read-only states) t)))
              (should (equal (mapcar #'emacsvox-aural-compatibility-action-value
                                     (plist-get args :compatibility-actions))
                             (when (memq 'modified states) '(modified-object)))))))))))

(defvar tts-default-voice)

(ert-deftest emacsvox-buff-menu-graphical-help-quit-announces-destination ()
  "With both buffer lists loaded, q closes one view and reads the destination."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-advice)
  (require 'emacsvox-ibuffer)
  (require 'emacsvox-dired)
  (let* ((directory (make-temp-file "HelpReturn" t))
         (file (expand-file-name "Example.txt" directory))
         (plain (generate-new-buffer "HelpDestination"))
         (tts-speaker-process (make-pipe-process :name "help-return" :noquery t))
         (tts-default-voice 'neutral)
         (tts-notify-process tts-speaker-process) (tts-program "log-null") (tts-quiet nil)
         (emacsvox-play-program nil) (emacsvox-speak-messages nil)
         (help-window-select t) (use-dialog-box nil)
         (emacsvox-aural-plan-presented-hook nil) dired)
    (unwind-protect
        (save-window-excursion
          (write-region "data" nil file nil 'silent)
          (setq dired (dired-noselect directory "-al"))
          (dolist (view '(help-dired help-plain dired ibuffer menu help-silent))
            (let ((origin (if (memq view '(help-dired help-silent)) dired plain))
                  (icons (not (eq view 'help-silent))))
              (delete-other-windows)
              (switch-to-buffer origin)
              (setq-local emacsvox-use-icons icons)
              (pcase view
                ('dired (pop-to-buffer dired))
                ('ibuffer (ibuffer-other-window))
                ('menu (pop-to-buffer (list-buffers-noselect)))
                (_ (execute-kbd-macro (kbd "C-h k C-n"))
                   (should (derived-mode-p 'help-mode))
                   (execute-kbd-macro (kbd "C-n"))))
              (should (eq (key-binding "q") 'quit-window))
              (emacsvox-aural-flush-pending-deliveries tts-speaker-process)
              (let ((send (symbol-function 'process-send-string)) events)
                (cl-letf (((symbol-function 'tts-voice-reset-code) (lambda () ""))
                          ((symbol-function 'process-send-string)
                           (lambda (process packet)
                             (when (eq process tts-speaker-process)
                               (cond
                                ((equal packet "s\n") (push 'stop events))
                                ((string-search "close-object" packet) (push 'close events))
                                ((string-search (buffer-name origin) packet)
                                 (push 'destination events))))
                             (funcall send process packet))))
                  (execute-kbd-macro "q")
                  (emacsvox-aural-flush-pending-deliveries tts-speaker-process))
                (ert-info ((format "Quitting %s" view))
                  (should (eq (current-buffer) origin))
                  (should (equal (nreverse events)
                                 (if icons '(stop close destination) '(stop destination)))))))))
      (delete-process tts-speaker-process)
      (when (buffer-live-p plain) (kill-buffer plain))
      (when (buffer-live-p dired) (kill-buffer dired))
      (delete-directory directory t))))

(ert-deftest emacsvox-buff-menu-graphical-target-name-and-mode ()
  "The menu renders names unchanged and reads the target's mode label."
  (skip-unless (display-graphic-p))
  (let ((target (generate-new-buffer "Test Oranges.md")) menu)
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer target)
          (text-mode)
          (setq-local mode-name '("Fruit" " Salad")
                      buffer-file-name (expand-file-name (buffer-name) temporary-file-directory)
                      header-line-format (list (propertize "Oranges" 'secret t)))
          (switch-to-buffer (setq menu (list-buffers-noselect nil (list target))))
          (goto-char (point-min))
          (should (search-forward "Test Oranges.md" nil t))
          (should (search-forward "Test Oranges.md" (pos-eol) t))
          (should (eq (Buffer-menu-buffer t) target))
          (dolist (cmd '(emacsvox-list-buffers-speak-buffer-line
                         emacsvox-list-buffers-speak-name emacsvox-speak-line))
            (let* ((out (emacsvox-test--command-output cmd))
                   (wire (car out)))
              (should (string-match-p "Test" wire))
              (unless (eq cmd 'emacsvox-list-buffers-speak-name)
                (should (string-search "Fruit Salad" wire)))
              (emacsvox-test--check-live-only out "Oranges"))))
      (when (buffer-live-p menu) (kill-buffer menu))
      (kill-buffer target))))

(ert-deftest emacsvox-buff-menu-graphical-entry-and-boundaries ()
  "Each opening command reads the row, with the same keys in either window."
  (skip-unless (display-graphic-p))
  (let ((target (generate-new-buffer "Test Kiwi.el"))
        (emacsvox-speak-messages t)
        menu)
    (unwind-protect
        (save-window-excursion
          (dolist (command '(buffer-menu buffer-menu-other-window list-buffers))
            (switch-to-buffer target)
            (delete-other-windows)
            (let* ((start (selected-window))
                   (wire (car (emacsvox-test--command-output command))))
              (setq menu (current-buffer))
              (should (eq target (Buffer-menu-buffer)))
              (should (eq (eq start (selected-window)) (eq command 'buffer-menu)))
              (should (string-search "Test Kiwi.el" wire))
              (should (string-search "/open-object." wire))
              (should-not (string-search "Commands" wire))
              (should-not (string-search "other window" wire))
              (should (equal (mapcar #'key-binding '("n" "p" "," "l"))
                             '(emacsvox-list-buffers-next-line
                               emacsvox-list-buffers-previous-line
                               emacsvox-list-buffers-speak-name
                               emacsvox-list-buffers-speak-buffer-line)))))
          (list-buffers-noselect nil (list target))
          (Buffer-menu-beginning)
          (let ((emacsvox-speak-messages nil))
            (dolist (pair '(("p" "First buffer") ("n" "Last buffer")
                            ("n" "Last buffer") ("p" "Test Kiwi.el")))
              (should (string-search
                       (cadr pair)
                       (car (emacsvox-test--command-output (key-binding (car pair)))))))))
      (when (buffer-live-p menu) (kill-buffer menu))
      (kill-buffer target))))

(ert-deftest emacsvox-buff-menu-graphical-empty-file-list ()
  "The files-only prefix can produce an empty menu without any buffer row."
  (skip-unless (display-graphic-p))
  (let ((target (generate-new-buffer "Test Apples"))
        (list-menu (symbol-function 'list-buffers-noselect))
        menu)
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer target)
          (cl-letf (((symbol-function 'list-buffers-noselect)
                     (lambda (only)
                       (funcall list-menu only nil (lambda (buf) (eq buf target))))))
            (dolist (command '(buffer-menu buffer-menu-other-window list-buffers))
              (switch-to-buffer target)
              (let ((wire (car (emacsvox-test--command-output command '(4)))))
                (setq menu (current-buffer))
                (should (eq major-mode 'Buffer-menu-mode))
                (should Buffer-menu-files-only)
                (should-not (Buffer-menu-buffer))
                (should (string-search "/open-object." wire))
                (should (string-search "No buffers" wire))
                (dolist (key '("n" "p" "," "l"))
                  (should (string-search
                           "No buffers"
                           (car (emacsvox-test--command-output (key-binding key))))))))))
      (when (buffer-live-p menu) (kill-buffer menu))
      (when (buffer-live-p target) (kill-buffer target)))))

(provide 'emacsvox-buff-menu-tests)
;;; emacsvox-buff-menu-tests.el ends here

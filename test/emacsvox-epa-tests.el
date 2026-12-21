;;; emacsvox-epa-tests.el --- EPA advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated EasyPG Assistant advice.

;;; Code:

(require 'ert)
(require 'epa)
(require 'epa-dired)
(require 'epa-file)
(require 'epa-mail)

(let ((module
       (expand-file-name
        "../lisp/integrations/emacsvox-epa.el"
        (file-name-directory (or load-file-name buffer-file-name)))))
  ;; Exercise source even when a compiled integration module exists.
  (load module nil nil))

(defconst emacsvox-test--epa-operation-targets
  '(epa-progress-callback-function
    epa-mail-verify
    epa-mail-import-keys
    epa-file-select-keys
    epa-insert-keys
    epa-verify-region
    epa-verify-file
    epa-verify-cleartext-in-region
    epa-sign-region
    epa-sign-file
    epa-mail-sign
    epa-mail-encrypt
    epa-mail-decrypt
    epa-import-keys-region
    epa-import-keys
    epa-import-armor-in-region
    epa-export-keys
    epa-decrypt-region
    epa-decrypt-file
    epa-decrypt-armor-in-region
    epa-encrypt-file
    epa-encrypt-region
    epa-dired-do-verify
    epa-dired-do-sign
    epa-dired-do-encrypt
    epa-dired-do-decrypt)
  "Current Emacs 31 EPA operations using direct around advice.")

(defconst emacsvox-test--epa-after-targets
  '(epa-delete-keys
    epa-list-keys
    epa-list-secret-keys)
  "Current Emacs 31 EPA commands using direct after advice.")

(ert-deftest emacsvox-epa-advice-is-directly-registered ()
  "EPA advice is attached directly to current Emacs 31 targets."
  (dolist (target emacsvox-test--epa-operation-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-around" target))))
      (should (fboundp target))
      (should (fboundp function))
      (should (advice-member-p function target))))
  (should (advice-member-p #'emacsvox--advice-epa-exit-buffer-around 'epa-exit-buffer))
  (dolist (target '(epa-mark-key epa-unmark-key))
    (should (advice-member-p (intern (format "emacsvox--advice-%s-around" target)) target)))
  (dolist (target '(epa-mail-mode epa-global-mail-mode epa-file-disable epa-file-enable))
    (should (advice-member-p #'emacsvox-epa--switch target)))
  (dolist (target emacsvox-test--epa-after-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (should (commandp target))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-epa-operation-calls-original-once ()
  "An interactive EPA operation runs quietly once before its cue."
  (let ((ems--interactive-fn-name 'epa-verify-region)
        (calls 0)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events))))
      (should
       (eq
        'result
        (emacsvox--advice-epa-verify-region-around
         (lambda (&rest arguments)
           (setq calls (1+ calls))
           (push
            (list 'original arguments
                  emacsvox-speak-messages inhibit-message)
            events)
           'result)
         4 9))))
    (should (= calls 1))
    (should
     (equal
      (nreverse events)
      '((original (4 9) nil t) (icon task-done))))))

(ert-deftest emacsvox-epa-progress-callback-runs-once-quietly ()
  "The noninteractive EPA progress callback remains message-silenced."
  (let ((calls 0)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (&rest arguments) (push arguments events))))
      (should
       (eq
        'result
        (emacsvox--advice-epa-progress-callback-function-around
         (lambda (&rest arguments)
           (setq calls (1+ calls))
           (should (equal arguments '(context what char 1 2 handback)))
           (should-not emacsvox-speak-messages)
           (should inhibit-message)
           'result)
         'context 'what 'char 1 2 'handback))))
    (should (= calls 1))
    (should-not events)))

(defvar mail-mode-hook)
(require 'emacsvox-test-speech)

(defun emacsvox-test--epa-entry (id name)
  "Make a display row for the synthetic ID and NAME."
  (let ((key (epg-make-key nil)))
    (setf (epg-key-sub-key-list key)
          (list (epg-make-sub-key 'full nil nil nil nil id nil nil))
          (epg-key-user-id-list key) (list (epg-make-user-id nil name)))
    key))

(defmacro emacsvox-test--with-epa-list (&rest body)
  "Run BODY with EasyPG's real list and chooser using local example names."
  (declare (indent 0))
  `(save-window-excursion
     (let ((epa-keys-buffer nil)
           ;; The chooser adds a binding to the shared map.
           (epa-key-list-mode-map (copy-keymap epa-key-list-mode-map)))
       (cl-letf (((symbol-function 'epg-make-context) (lambda (&rest _) 'sample))
                 ((symbol-function 'epg-list-keys)
                  (lambda (&rest _)
                    (list (emacsvox-test--epa-entry "AAA" "Apple Pear")
                          (emacsvox-test--epa-entry "BBB" "Blue Berry")))))
         (unwind-protect (progn ,@body)
           (when (buffer-live-p epa-keys-buffer) (kill-buffer epa-keys-buffer)))))))

(ert-deftest emacsvox-epa-list-opens-once-and-reports-a-real-exit ()
  "Do not announce a previous row, a second opening or a refused close."
  (skip-unless (display-graphic-p))
  (emacsvox-test--with-epa-list
    (with-temp-buffer
      (rename-buffer (generate-new-buffer-name "Fruit notes"))
      (switch-to-buffer (current-buffer))
      (delete-other-windows)
      (setq-local header-line-format "Current draft")
      (let ((draft (current-buffer)))
        (dolist (cmd '(epa-list-secret-keys epa-list-keys))
          (let ((out (emacsvox-test--command-output cmd)))
            (should (eq epa-keys-buffer (window-buffer)))
            (should (= 1 (cl-count-if (lambda (line) (string-search "/open-object." line))
                                      (split-string (car out) "\n"))))
            (should-not (string-search "Apple Pear" (car out)))
            (should (string-search (buffer-name) (car out)))))
        (let* ((command (key-binding "q"))
               (epa-exit-buffer-function #'ignore)
               (wire (car (emacsvox-test--command-output command))))
          (should (eq epa-keys-buffer (window-buffer)))
          (should-not (string-search "/close-object." wire)))
        (let ((wire (car (emacsvox-test--command-output (key-binding "q")))))
          (should (eq draft (window-buffer)))
          (should (string-search "/close-object." wire))
          (should (string-search "Fruit notes" wire))
          (should (string-search "Current draft" wire)))))))

(ert-deftest emacsvox-epa-explicit-list-replaces-marked-and-empty-results ()
  "Changing the search at a later row must replace all earlier results."
  (emacsvox-test--with-epa-list
    (epa-list-secret-keys)
    (goto-char (point-min))
    (epa-mark-key)
    (should (eq ?* (char-after (point-min))))
    (let ((results (list (emacsvox-test--epa-entry "DDD" "Dates Fig"))))
      (cl-letf (((symbol-function 'epg-list-keys) (lambda (&rest _) results)))
        (emacsvox-test--command-output 'epa-list-keys)
        (should (search-forward "Dates Fig" nil t))
        (should-not (string-match-p "Apple\\|Blue" (buffer-string)))
        (setq results nil)
        (dotimes (_ 2)
          (emacsvox-test--command-output 'epa-list-keys)
          (should-not (text-property-not-all (point-min) (point-max) 'epa-key nil))
          (should (= 1 (count-matches "The letters" (point-min) (point-max)))))))))

(defun emacsvox-test--epa-choose ()
  "Display the built-in chooser and accept immediately."
  (interactive)
  (let ((unread-command-events (append (kbd "C-c C-c") '(7 7))))
    (epa--select-keys "Choose another" (list (emacsvox-test--epa-entry "DDD" "Dates Fig")))))

(ert-deftest emacsvox-epa-chooser-reads-the-new-question ()
  "Reuse a populated list and answer before the old delay would have elapsed."
  (skip-unless (display-graphic-p))
  (emacsvox-test--with-epa-list
    (epa-list-secret-keys)
    (forward-line)
    (should (search-forward "Blue Berry" (pos-eol) t))
    (pcase-let ((`(,wire ,plans ,history ,log)
                 (emacsvox-test--command-output 'emacsvox-test--epa-choose)))
      (dolist (output (list wire history log))
        (should (string-search "Choose another" output))
        (should-not (string-search "Blue Berry" output)))
      (should (string-search "/open-object." wire))
      (should (eq 'epa (plist-get (emacsvox-aural-concrete-plan-context (car plans))
                                  :module))))))

(ert-deftest emacsvox-epa-mark-feedback-follows-the-change-and-prefix ()
  "Use one cue for a real change, including the reversed commands."
  (emacsvox-test--with-epa-list
    (epa-list-secret-keys)
    (pcase-dolist (`(,key ,prefix ,marked ,cue)
                   '(("m" nil t mark-object) ("m" nil t nil)
                     ("m" (4) nil unmark-object) ("u" nil nil nil)
                     ("u" (4) t mark-object) ("u" nil nil unmark-object)))
      (goto-char (point-min))
      (let* ((out (emacsvox-test--command-output (key-binding key) prefix))
             (wire (car out)))
        (should (eq marked (eq ?* (char-after (point-min)))))
        (should (= 2 (line-number-at-pos)))
        (should (string-search "Blue Berry" wire))
        (should-not (string-search "/button." wire))
        (if cue
            (progn
              (should (string-search (if marked "Marked" "Unmarked") wire))
              (should (< (string-search "Apple Pear" wire)
                         (string-search "Blue Berry" wire))))
          (should-not (string-search "Apple Pear" wire)))
        (should (eq 'epa (plist-get (emacsvox-aural-concrete-plan-context
                                     (car (last (cadr out)))) :module)))
        (dolist (icon '(mark-object unmark-object))
          (let ((file (if (eq icon 'mark-object) "/mark-object." "/deselect-object.")))
            (should (= (if (eq icon cue) 1 0)
                       (cl-count-if (lambda (line) (string-search file line))
                                    (split-string wire "\n"))))))))
    (let ((wire (car (emacsvox-test--command-output 'epa-mark-key))))
      (should (eobp))
      (should (string-search "/mark-object." wire))
      (should (string-search "Marked" wire))
      (should (string-search "Blue Berry" wire)))))

(ert-deftest emacsvox-epa-mark-masks-only-marked-words ()
  "The full entry object must stay out of review and diagnostics."
  (emacsvox-test--with-epa-list
    (epa-list-secret-keys)
    (let ((inhibit-read-only t))
      (search-forward "Apple")
      (put-text-property (- (point) 5) (point) 'secret t))
    (pcase-let ((`(,wire ,_ ,history ,log) (emacsvox-test--command-output 'epa-mark-key)))
      (dolist (result (list wire history log))
        (should (string-search "Pear" result))
        (should-not (string-search "Apple" result)))
      (should (string-search "hidden password" wire)))))

(ert-deftest emacsvox-epa-mode-feedback-keeps-the-command-result ()
  "File and mail settings must not read a line from the current draft."
  (with-temp-buffer
    (insert "Unrelated draft")
    (let ((file-name-handler-alist (copy-sequence file-name-handler-alist))
          (auto-mode-alist (copy-sequence auto-mode-alist))
          (find-file-hook (copy-sequence find-file-hook))
          (mail-mode-hook (copy-sequence (bound-and-true-p mail-mode-hook)))
          (epa-global-mail-mode nil))
      (dolist (messages '(t nil))
        (let ((emacsvox-speak-messages messages))
          (pcase-dolist (`(,command ,on)
                         '((epa-file-disable nil) (epa-file-enable t)
                           (epa-mail-mode t) (epa-mail-mode nil)
                           (epa-global-mail-mode t) (epa-global-mail-mode nil)))
            (pcase-let ((`(,wire ,_ ,history ,log) (emacsvox-test--command-output command)))
              (should (eq on (pcase command
                               ('epa-mail-mode epa-mail-mode)
                               ('epa-global-mail-mode epa-global-mail-mode)
                               (_ (and (memq epa-file-handler file-name-handler-alist) t)))))
              (dolist (output (list wire history log))
                (should-not (string-search "Unrelated draft" output)))
              (let* ((label (pcase command
                              ('epa-mail-mode "EasyPG mail")
                              ('epa-global-mail-mode "EasyPG global mail")
                              (_ "EasyPG file support")))
                     (state (if on "on" "off"))
                     (announcement (concat label " " state)))
                (should (string-search (concat "/" state ".") wire))
                (should (string-search announcement wire))
                (should (= 2 (length (split-string wire announcement))))
                (should-not (string-search "/button." wire))
                (should-not (string-match-p "enabled\\|disabled" wire))))))))))

(provide 'emacsvox-epa-tests)
;;; emacsvox-epa-tests.el ends here

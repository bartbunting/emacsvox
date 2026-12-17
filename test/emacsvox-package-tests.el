;;; emacsvox-package-tests.el --- Package advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated Package advice.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'package)

(let ((module
       (expand-file-name
        "../lisp/integrations/emacsvox-package.el"
        (file-name-directory (or load-file-name buffer-file-name)))))
  ;; Exercise source even when a compiled integration module exists.
  (load module nil nil))

(defconst emacsvox-test--package-after-targets
  '(package-menu-mark-delete package-menu-mark-install package-show-package-list
    package-menu-mark-unmark package-menu-backup-unmark)
  "Package commands using generated native after advice.")

(ert-deftest emacsvox-package-advice-is-directly-registered ()
  "Migrated Package advice uses native advice directly."
  (dolist (target emacsvox-test--package-after-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (should (fboundp function))
      (should (advice-member-p function target))))
  (dolist
      (entry
       '((package-menu-describe-package
          :after emacsvox--advice-package-menu-describe-package-after)
         (package-menu-execute
          :around emacsvox--advice-package-menu-execute-around)
         (package-menu-mark-upgrades
          :after emacsvox--advice-package-menu-mark-upgrades-after)))
    (pcase-let ((`(,target ,where ,function) entry))
      (should (commandp target))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-package-feedback-is-target-aware ()
  "Only the matching interactive Package command produces feedback."
  (let ((ems--interactive-fn-name 'package-menu-mark-install)
        events)
    (cl-letf (((symbol-function 'emacsvox-speak-line)
               (lambda () (push 'speak-line events)))
              ((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events))))
      (emacsvox--advice-package-menu-mark-delete-after)
      (emacsvox--advice-package-menu-mark-install-after))
    (should
     (equal
      (nreverse events)
      '(speak-line (icon mark-object))))))

(ert-deftest emacsvox-package-execute-reports-only-the-current-operation ()
  "Check declined, successful and failed actions independently of Messages."
  (require 'emacsvox-advice)
  (let* ((package--initialized t) (package-archives nil)
         (package-archive-contents nil) (package-menu-use-current-if-no-marks t)
         (package-load-list '(all)) (package-list-unsigned nil)
         (package-selected-packages '(examplelocal))
         (package-user-dir temporary-file-directory)
         (dir (make-temp-file "examplelocal-" t))
         (local (package-desc-create :name 'examplelocal :version '(1 0)
                                     :dir dir :kind 'single :summary "Local package"))
         (package-alist (list (list 'examplelocal local)))
         (debug-on-error nil) (emacsvox-use-icons nil)
         (emacsvox-speak-messages t) (tts-quiet nil)
         (current-prefix-arg nil) (inhibit-message nil)
         (emacsvox-last-message nil) choice deleted spoken)
    (unwind-protect
        (save-window-excursion
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (package-menu-mode)
            (setq tabulated-list-entries (list (package-menu--print-info-simple local)))
            (tabulated-list-print)
            (goto-char (point-min))
            (should (equal (package-menu-get-status) "installed"))
            (cl-letf (((symbol-function 'package-menu--prompt-transaction-p)
                       (lambda (delete _install _upgrade)
                         (should (equal delete (list local)))
                         (not (eq choice 'decline))))
                      ((symbol-function 'package--update-selected-packages) #'ignore)
                      ((symbol-function 'package--removable-packages) #'ignore)
                      ((symbol-function 'package-delete)
                       (lambda (pkg &rest _)
                         (push pkg deleted)
                         (should-not emacsvox-speak-messages)
                         (pcase choice
                           ('fail (error "Deletion refused"))
                           ('private (error "Refused %s" (propertize "PrivateSample" 'secret ?*)))
                           (_ (message "Progress")))))
                      ((symbol-function 'tts-speak)
                       (lambda (text)
                         (push (list text emacsvox-aural-submission-module
                                     emacsvox-aural-submission-occasion
                                     (plist-get emacsvox-aural-submission-facts :events))
                               spoken))))
              (dolist (message-log-max '(t nil))
                (dolist (action '(decline fail private delete))
                  (let ((emacsvox-speak-messages nil)) (message "Previous operation finished"))
                  (setq choice action deleted nil spoken nil
                        emacsvox-last-message "Earlier operation")
                  (let ((result (call-interactively (key-binding "x"))))
                    (if (eq action 'delete)
                        (should (string-match-p "Operation .*Delete 1 .*finished" result))
                      (should-not result)))
                  (if (eq action 'decline)
                      (progn (should-not deleted) (should-not spoken))
                    (should (equal deleted (list local)))
                    (should (length= spoken 1))
                    (let ((kill-ring nil) (kill-ring-yank-pointer nil)
                          (interprogram-cut-function nil) (interprogram-paste-function nil)
                          (report (caar spoken)))
                      (funcall-interactively #'emacsvox-speak-message-again '(4))
                      (should (length= spoken 2))
                      (should (equal report (car (pop spoken))))
                      (when (display-graphic-p) (should (equal report (car kill-ring)))))
                    (let ((failure (memq action '(fail private))))
                      (should-not (string-search "PrivateSample" (caar spoken)))
                      (should (string-match-p
                               (pcase action
                                 ('fail "Deletion refused")
                                 ('private "Error trying to delete .*examplelocal.*hidden")
                                 (_ "Operation .*Delete 1 .*finished"))
                               (caar spoken)))
                      (should (equal (cdar spoken)
                                     (list 'package 'state-change
                                           (if failure '(operation-failed)
                                             '(operation-completed))))))))))))
      (delete-directory dir))))

(ert-deftest emacsvox-package-upgrade-feedback-is-target-aware ()
  "Interactive upgrade marking reports the selected package names."
  (let ((ems--interactive-fn-name 'package-menu-mark-upgrades)
        notifications)
    (cl-letf (((symbol-function 'package-menu--find-upgrades)
               (lambda () '((alpha . old) (beta . old))))
              ((symbol-function 'tts-notify)
               (lambda (text) (push text notifications))))
      (emacsvox--advice-package-menu-mark-upgrades-after))
    (should (equal notifications '("(alpha beta)")))))

(defvar tts-default-voice)

(ert-deftest emacsvox-package-help-opens-once ()
  "Return and ? should each stop old speech and play one cue before the page."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-advice)
  (save-window-excursion
    (let* ((old-help (get-buffer "*Help*"))
           (package--initialized t) (package-archives nil)
           (package-alist nil) (package-archive-contents nil)
           (pkg (package-desc-create :name 'examplecore :version '(1 0)
                                     :kind 'single :dir 'builtin :summary "Example package"))
           (tts-speaker-process (make-pipe-process :name "package-help" :noquery t))
           (tts-notify-process nil) (tts-default-voice 'neutral)
           (tts-program "log-null") (tts-quiet nil)
           (emacsvox-play-program nil) (emacsvox-speak-messages nil)
           (help-mode-hook (list (lambda () (setq-local emacsvox-use-icons t))))
           (help-window-select nil) events)
      (when old-help (with-current-buffer old-help (rename-buffer " *old help*" t)))
      (unwind-protect
          (with-temp-buffer
            (let ((source (current-buffer)))
              (switch-to-buffer source)
              (package-menu-mode)
              (setq-local emacsvox-use-icons t)
              (setq tabulated-list-entries (list (package-menu--print-info-simple pkg)))
              (tabulated-list-print)
              (cl-letf (((symbol-function 'tts-voice-reset-code) (lambda () ""))
                        ((symbol-function 'process-send-string)
                         (lambda (p packet)
                           (when (eq p tts-speaker-process)
                             (dolist (line (split-string packet "\n"))
                               (cond
                                ((equal line "s") (push 'stop events))
                                ((string-search "/help." line) (push 'help events))
                                ((string-search "examplecore" line) (push 'page events))))))))
                (dolist (key '("?" "RET"))
                  (pop-to-buffer source)
                  (goto-char (point-min))
                  (setq events nil)
                  (call-interactively (key-binding (kbd key)))
                  (emacsvox-aural-flush-pending-deliveries tts-speaker-process)
                  (should (derived-mode-p 'help-mode))
                  (should (string-search "Example package" (buffer-string)))
                  (should (equal (nreverse events) '(stop help page)))))))
        (delete-process tts-speaker-process)
        (when-let* ((help (get-buffer "*Help*"))) (kill-buffer help))
        (when old-help (with-current-buffer old-help (rename-buffer "*Help*")))))))

(ert-deftest emacsvox-package-summary-follows-the-actual-entry ()
  "Repeat a requested summary with the row's voices, mark and literal description."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-advice)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (package-menu-mode)
      (let* ((package--initialized t) (package-archives nil)
             (package-alist nil) (package-archive-contents nil)
             (first (package-desc-create :name 'exampleone :version '(1)
                                         :kind 'single :dir 'builtin :summary "First package"))
             (second (package-desc-create :name 'exampletwo :version '(2)
                                          :kind 'single :summary "Use %s to save 50%"))
             (third (package-desc-create
                     :name 'examplethree :version '(1) :kind 'single
                     :summary (concat "Use " (propertize "PrivateSample" 'secret ?*)
                                      " carefully")))
             (tabulated-list-entries (mapcar #'package-menu--print-info-simple
                                             (list first second third)))
             (tabulated-list-sort-key nil)
             (tts-speaker-process (make-pipe-process :name "packages" :noquery t))
             (tts-notify-process tts-speaker-process) (tts-quiet nil)
             (emacsvox-speak-messages t) (emacsvox-use-icons t)
             (emacsvox-last-message nil) (ems--message-filter "Filtered")
             (inhibit-message nil) (current-prefix-arg nil) spoken)
        (unwind-protect
            (cl-letf (((symbol-function 'emacsvox-icon) #'ignore)
                      ((symbol-function 'tts-speak)
                       (lambda (text)
                         (push (list text emacsvox-aural-submission-module
                                     emacsvox-aural-submission-occasion
                                     emacsvox-aural-submission-facts)
                               spoken))))
              (tabulated-list-print)
              (goto-char (point-min))
              (forward-line)
              (package-menu-mark-install)
              (goto-char (point-min))
              (dolist (key '("n" "SPC" "SPC" "p"))
                (setq spoken nil)
                (call-interactively (key-binding (kbd key)))
                (should (length= spoken 1))
                (pcase-let* ((`(,text ,module ,occasion ,facts) (car spoken))
                             (second-p (eq second (tabulated-list-get-id)))
                             (review (equal key "SPC")))
                  (should (eq second-p (not (equal key "p"))))
                  (should (equal text (if second-p "exampletwo: Use %s to save 50%"
                                        "exampleone: First package")))
                  (should (eq (get-text-property 0 'personality text) 'voice-bolden-medium))
                  (should (eq (get-text-property (1- (length text)) 'font-lock-face text)
                              'package-description))
                  (should (equal (get-text-property 0 emacsvox-aural-object-property text)
                                 (list 'package (line-beginning-position))))
                  (should (eq module 'package))
                  (should (eq occasion (if review 'inspection 'navigation)))
                  (should (eq (plist-get facts :role) 'field))
                  (should (eq (plist-get facts :field-kind) 'summary))
                  (should (equal (plist-get facts :states) (and second-p '(marked))))
                  (should (equal (plist-get facts :events) (unless review '(focus-entered))))))
              (setq spoken nil)
              (let ((ems--message-filter "Use %s"))
                (call-interactively (key-binding "n")))
              (should-not spoken)
              (call-interactively (key-binding "n"))
              (should (length= spoken 1))
              (let* ((text (caar spoken))
                     (id (get-text-property 0 emacsvox-aural-object-property text)))
                (should (equal text "examplethree: Use hidden password carefully"))
                (should (equal id (list 'package (line-beginning-position))))
                (should-not (text-property-not-all
                             0 (length text) emacsvox-aural-object-property id text))))
          (delete-process tts-speaker-process))))))

(provide 'emacsvox-package-tests)
;;; emacsvox-package-tests.el ends here

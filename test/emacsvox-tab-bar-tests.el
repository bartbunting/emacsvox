;;; emacsvox-tab-bar-tests.el --- Tab Bar advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated Tab Bar advice.

;;; Code:

(require 'ert)
(require 'tab-bar)
(require 'emacsvox-test-speech)

(let ((module
       (expand-file-name
        "../lisp/integrations/emacsvox-tab-bar.el"
        (file-name-directory (or load-file-name buffer-file-name)))))
  ;; Exercise source even when a compiled integration module exists.
  (load module nil nil))

(defconst emacsvox-test--tab-bar-removed-list-targets
  '(tab-bar-list
    tab-bar-list-execute
    tab-bar-list-prev-line
    tab-bar-list-next-line
    tab-bar-list-unmark
    tab-bar-list-delete
    tab-bar-list-delete-backwards
    tab-bar-list-select)
  "Tab-list commands absent from Emacs 31.")

(ert-deftest emacsvox-tab-bar-obsolete-list-targets-remain-absent ()
  "The integration must not recreate commands removed before Emacs 31."
  (dolist (target emacsvox-test--tab-bar-removed-list-targets)
    (should-not (fboundp target))))

(ert-deftest emacsvox-tab-bar-emacs31-switcher-targets-exist ()
  "Current Tab Switcher commands and bindings are available."
  (dolist
      (target
       '(tab-list
         tab-switcher
         tab-switcher-execute
         tab-switcher-prev-line
         tab-switcher-next-line
         tab-switcher-unmark
         tab-switcher-delete
         tab-switcher-delete-backwards
         tab-switcher-select))
    (should (fboundp target)))
  (with-temp-buffer
    (tab-switcher-mode)
    (should (eq (key-binding (kbd "RET")) 'tab-switcher-select))
    (should (eq (key-binding (kbd "d")) 'tab-switcher-delete))
    (should (eq (key-binding (kbd "x")) 'tab-switcher-execute))
    (should (eq (key-binding (kbd "n")) 'tab-switcher-next-line))
    (should (eq (key-binding (kbd "p")) 'tab-switcher-prev-line))))

(defmacro emacsvox-test--with-tabs (&rest body)
  "Run BODY with one tab and a private tab history."
  (declare (indent 0))
  `(save-window-excursion
     (delete-other-windows)
     (let ((saved (frame-parameter nil 'tabs))
           (tab-bar-closed-tabs nil) (tab-bar-new-tab-to 'right)
           (tab-bar-new-tab-choice t) (tab-bar-close-tab-select 'left)
           (tab-bar-tab-prevent-close-functions nil)
           (tab-bar-mode t) (tab-bar-show nil) (tab-bar-history-mode nil)
           (emacsvox-speak-messages nil))
       (unwind-protect
           (progn
             (tab-bar-tabs-set nil)
             (tab-bar-rename-tab "Writer")
             ,@body)
         (tab-bar-tabs-set saved)))))

(ert-deftest emacsvox-tab-bar-alias-feedback-is-target-aware ()
  "Check real switches, a full cycle, duplicate names and Lisp calls."
  (emacsvox-test--with-tabs
    (let ((ems--interactive-fn-name 'tab-next))
      (tab-bar-switch-to-next-tab)
      (should (eq ems--interactive-fn-name 'tab-next)))
    (dolist (cmd '(tab-next tab-previous tab-close-other))
      (should-not (cadr (emacsvox-test--command-output cmd))))
    (let ((emacsvox-speak-messages t) (inhibit-message nil))
      (should-not (string-search "Writer" (car (emacsvox-test--command-output 'tab-recent)))))
    (let ((out (emacsvox-test--command-output 'tab-new)))
      (should (= 1 (length (cadr out))))
      (should (string-search "/open-object." (car out))))
    (tab-bar-rename-tab "Writer")
    (should-not (cadr (emacsvox-test--command-output 'tab-next 2)))
    (let ((tab-bar-mode nil) (emacsvox-speak-messages t) (inhibit-message nil))
      (dolist (cmd '(tab-previous tab-last tab-recent tab-bar-switch-to-next-tab))
        (let* ((out (emacsvox-test--command-output cmd)) (wire (car out)))
          (should (= 1 (length (cadr out))))
          (should (< (string-search "s\n" wire) (string-search "/select-object." wire)
                     (string-search "Writer" wire))))))))

(ert-deftest emacsvox-tab-bar-close-by-name-uses-stored-title ()
  "Respect a veto, then use the title's marks despite a plain completion."
  (emacsvox-test--with-tabs
    (tab-bar-new-tab)
    (tab-bar-rename-tab (concat "Fruit " (propertize "Pears" 'secret t) " red"))
    (let ((completing-read-function (lambda (&rest _) "Fruit Pears red"))
          (tab-bar-mode nil) (emacsvox-speak-messages t) (inhibit-message nil))
      (let ((tab-bar-tab-prevent-close-functions (list (lambda (&rest _) t))))
        (dolist (cmd '(tab-close tab-bar-close-tab-by-name tab-close-other))
          (should-not (cadr (emacsvox-test--command-output cmd))))
        (should (= 2 (length (tab-bar-tabs)))))
      (let* ((start (with-current-buffer (messages-buffer) (point-max)))
             (out (emacsvox-test--command-output 'tab-bar-close-tab-by-name))
             (wire (car out)))
        (should (= 1 (length (tab-bar-tabs))))
        (should (= 1 (length (cadr out))))
        (should (< (string-search "s\n" wire) (string-search "/close-object." wire)
                   (string-search "Closed tab Fruit" wire)))
        (emacsvox-test--check-live-only out "Pears")
        (with-current-buffer (messages-buffer)
          (should (string-search "Closed tab Fruit hidden password red"
                                 (emacsvox-aural--feedback-copy
                                  (buffer-substring start (point-max)))))))
      (let ((out (emacsvox-test--command-output 'tab-undo)))
        (should (string-search "/open-object." (car out)))
        (emacsvox-test--check-live-only out "Pears")))))

(ert-deftest emacsvox-tab-bar-switch-create-and-move ()
  "A new name creates a tab.  Only actual moves report a new position."
  (emacsvox-test--with-tabs
    (let ((completing-read-function (lambda (&rest _) "Notes")))
      (should (string-search "/open-object." (car (emacsvox-test--command-output 'tab-switch))))
      (should-not (cadr (emacsvox-test--command-output 'tab-switch)))
      (should (string-search "Tab 1 of 2" (car (emacsvox-test--command-output 'tab-move -1))))
      (should-not (cadr (emacsvox-test--command-output 'tab-move-to 1)))
      (tab-bar-switch-to-next-tab)
      (let ((wire (car (emacsvox-test--command-output 'tab-bar-select-tab-by-name))))
        (should (< (string-search "/select-object." wire) (string-search "Notes" wire)))))))

(ert-deftest emacsvox-tab-bar-automatic-title-keeps-its-own-marks ()
  "An automatic name can have marks absent from the matching buffer name."
  (emacsvox-test--with-tabs
    (with-temp-buffer
      (rename-buffer "Orchard" t)
      (let* ((name (buffer-name))
             (tab-bar-tab-name-function (lambda () (propertize name 'secret t)))
             (out (emacsvox-test--command-output 'tab-new)))
        (emacsvox-test--check-live-only out name)
        (should (equal emacsvox-last-message "hidden password"))))))

(ert-deftest emacsvox-tab-bar-history-restores-a-buffer ()
  "Check the restored view and the exhausted history in both directions."
  (emacsvox-test--with-tabs
    (let* ((tab-bar-history-back (make-hash-table))
           (tab-bar-history-forward (make-hash-table))
           (tab-bar-history-omit nil)
           (before (list (cons 'wc (current-window-configuration))))
           (buffer (window-buffer)))
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (let ((other (window-buffer))
              (tab-bar-history-old (list (cons 'wc (current-window-configuration)))))
          (puthash (selected-frame) (list before) tab-bar-history-back)
          (should (string-search "/select-object."
                                 (car (emacsvox-test--command-output 'tab-bar-history-back))))
          (should (eq (window-buffer) buffer))
          (should-not (cadr (emacsvox-test--command-output 'tab-bar-history-back)))
          (setq tab-bar-history-old before)
          (should (string-search "/select-object."
                                 (car (emacsvox-test--command-output 'tab-bar-history-forward))))
          (should (eq (window-buffer) other))
          (should-not (cadr (emacsvox-test--command-output 'tab-bar-history-forward))))))))

(ert-deftest emacsvox-tab-bar-graphical-detach ()
  "A detached tab is named once and keeps its own title marks."
  (skip-unless (display-graphic-p))
  (emacsvox-test--with-tabs
    (let ((home (selected-frame)) created)
      (tab-bar-new-tab)
      (tab-bar-rename-tab (concat "Fruit " (propertize "Pears" 'secret t)))
      (let ((after-make-frame-functions (list (lambda (frame) (setq created frame)))))
        (unwind-protect
            (progn
              (let ((out (emacsvox-test--command-output 'tab-detach)))
                (should (frame-live-p created))
                (should (= 1 (length (tab-bar-tabs home))))
                (should (= 1 (length (cadr out))))
                (should (string-search "/open-object." (car out)))
                (emacsvox-test--check-live-only out "Pears"))
              (select-frame home)
              (tab-bar-new-tab)
              (tab-bar-rename-tab "Review")
              (let* ((out (emacsvox-test--command-output 'tab-bar-move-tab-to-frame))
                     (wire (car out)))
                (should (= 1 (length (tab-bar-tabs home))))
                (should (< (string-search "/task-done." wire) (string-search "Review" wire)))))
          (when (frame-live-p home) (select-frame home))
          (when (frame-live-p created) (delete-frame created)))))))

(defconst emacsvox-test--tab-switcher-after-targets
  '(tab-list
    tab-switcher
    tab-switcher-execute
    tab-switcher-prev-line
    tab-switcher-next-line
    tab-switcher-unmark
    tab-switcher-backup-unmark
    tab-switcher-delete
    tab-switcher-delete-backwards
    tab-switcher-select)
  "Emacs 31 Tab Switcher commands with direct advice.")

(ert-deftest emacsvox-tab-switcher-advice-is-directly-registered ()
  "Current Tab Switcher advice uses native advice directly."
  (dolist (target emacsvox-test--tab-switcher-after-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (should (fboundp target))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-tab-switcher-movement-is-target-aware ()
  "Only matching interactive Tab Switcher movement speaks and cues."
  (let ((ems--interactive-fn-name 'tab-switcher-next-line)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'emacsvox-speak-line)
               (lambda (&rest _) (push 'line events))))
      (emacsvox--advice-tab-switcher-prev-line-after)
      (emacsvox--advice-tab-switcher-next-line-after))
    (should
     (equal
      (nreverse events)
      '((icon large-movement) line)))))

(ert-deftest emacsvox-tab-switcher-alias-feedback-is-not-duplicated ()
  "Opening the switcher through `tab-list' produces one cue."
  (let ((ems--interactive-fn-name 'tab-list)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push icon events))))
      (emacsvox--advice-tab-switcher-after)
      (emacsvox--advice-tab-list-after))
    (should (equal events '(open-object)))))

(provide 'emacsvox-tab-bar-tests)
;;; emacsvox-tab-bar-tests.el ends here

;;; emacsvox-custom-ui-tests.el --- Customize UI advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated Customize UI advice.

;;; Code:

(require 'ert)
(require 'cus-edit)

(let ((module
       (expand-file-name
        "../lisp/integrations/emacsvox-custom.el"
        (file-name-directory (or load-file-name buffer-file-name)))))
  ;; Exercise source even when a compiled integration module exists.
  (load module nil nil))

(defconst emacsvox-test--custom-ui-after-targets
  '(Custom-buffer-done
    custom-save-all
    customize-group
    customize-browse
    customize-option
    customize-variable
    customize-apropos
    Custom-goto-parent
    Custom-newline)
  "Current Emacs 31 Customize UI targets using direct after advice.")

(ert-deftest emacsvox-custom-ui-advice-is-directly-registered ()
  "Customize UI advice is attached directly to current Emacs 31 targets."
  (dolist (target emacsvox-test--custom-ui-after-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (should (fboundp target))
      (should (fboundp function))
      (should (advice-member-p function target))))
  (should
   (advice-member-p
    #'emacsvox-custom--advice-customize-after
    'customize))
  (should-not
   (advice-member-p
    #'emacsvox--advice-customize-after
    'customize))
  (dolist
      (entry
       '((Custom-save emacsvox--advice-Custom-save-around)
         (Custom-set emacsvox--advice-Custom-set-around)
         (Custom-reset-current emacsvox--advice-Custom-reset-current-around)
         (Custom-reset-saved emacsvox--advice-Custom-reset-saved-around)
         (Custom-reset-standard emacsvox--advice-Custom-reset-standard-around)
         (customize-save-customized
          emacsvox--advice-customize-save-customized-around)))
    (pcase-let ((`(,target ,function) entry))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-custom-ui-removed-custom-set-remains-absent ()
  "Customize support does not recreate the removed `custom-set' command."
  (should-not (fboundp 'custom-set))
  (should-not (fboundp 'emacsvox--advice-custom-set-after)))

(ert-deftest emacsvox-custom-ui-customize-replaces-generic-feedback ()
  "Open the top-level group once, without reading generic Help."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (let* ((custom-buffer-verbose-help t)
           (custom-buffer-style 'links)
           (emacsvox-speak-messages nil)
           (existing (buffer-list))
           (out (emacsvox-test--command-output 'customize))
           (wire (car out)))
      (unwind-protect
          (progn
            (should (derived-mode-p 'Custom-mode))
            (should (looking-at ".*Emacs group"))
            (should (string-search "Emacs group" wire))
            (should-not (string-search "Easy Customization" wire))
            (should (= 1 (cl-count-if
                          (lambda (plan)
                            (eq 'custom (plist-get
                                         (emacsvox-aural-concrete-plan-context plan)
                                         :module)))
                          (cadr out)))))
        (unless (memq (current-buffer) existing) (kill-buffer (current-buffer)))))))

(ert-deftest emacsvox-custom-ui-save-calls-original-once ()
  "A normal return without a write does not prove a successful save."
  (let ((ems--interactive-fn-name 'Custom-save)
        (custom-options nil)
        (calls 0))
    (cl-letf (((symbol-function 'emacsvox-aural-submit)
               (lambda (&rest _) (ert-fail "No settings were saved"))))
      (should
       (eq
        'done
        (emacsvox--advice-Custom-save-around
         (lambda (&rest arguments)
           (cl-incf calls)
           (should (equal arguments '(button)))
           'done)
         'button))))
    (should (= calls 1))))

(ert-deftest emacsvox-custom-ui-session-save-is-silenced-once ()
  "Saving session customizations runs once with speech silenced."
  (let ((tts-quiet nil)
        (calls 0)
        observed)
    (should
     (eq
      'saved
      (emacsvox--advice-customize-save-customized-around
       (lambda (&rest arguments)
         (setq calls (1+ calls)
               observed (list arguments tts-quiet))
         'saved)
       'argument)))
    (should (= calls 1))
    (should (equal observed '((argument) t)))
    (should-not tts-quiet)))

(ert-deftest emacsvox-custom-ui-option-reads-the-actual-widget ()
  "An option can have an alias and share its label with the introduction."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (let* ((option (intern (make-temp-name "test-colour-")))
           (alias (intern (make-temp-name "test-alias-")))
           (custom-buffer-verbose-help t)
           (custom-buffer-style 'links)
           (use-dialog-box nil)
           (emacsvox-speak-messages nil))
      (unwind-protect
          (progn
            (put option 'custom-type 'string)
            (put option 'custom-tag "Emacs")
            (put option 'standard-value '("Blue"))
            (set option "Blue")
            (defvaralias alias option)
            (dolist (pair (list (cons 'customize-variable option)
                                (cons 'customize-option alias)))
              (let* ((unread-command-events
                      (append (symbol-name (cdr pair)) '(13 7 7)))
                     (out (emacsvox-test--command-output (car pair)))
                     (wire (car out))
                     (context (emacsvox-aural-concrete-plan-context
                               (car (last (cadr out))))))
                (should (eq major-mode 'Custom-mode))
                (unwind-protect
                    (progn
                      (should (eq (widget-get (car custom-options) :value) option))
                      (should (looking-at ".*Emacs.*Blue"))
                      (should (string-search "Blue" wire))
                      (should-not (string-search "For help using" wire))
                      (should (eq 'custom (plist-get context :module)))
                      (should (eq 'navigation (plist-get context :occasion))))
                  (kill-buffer (current-buffer))))))
        (unintern alias obarray)
        (unintern option obarray)))))

(require 'emacsvox-test-speech)

(defun emacsvox-test--with-custom-options (multiple check)
  "Call CHECK with a temporary option in a real Customize buffer.
With MULTIPLE, display a second option so Customize asks before edits."
  (save-window-excursion
    (let* ((custom-file (make-temp-file "test-customize-" nil ".el"))
           (user-init-file custom-file)
           (custom-buffer-style 'links)
           (use-dialog-box nil)
           (use-short-answers nil)
           ;; Custom saves by visiting interned options.
           (option (intern (concat "test-colour-" (file-name-base custom-file))))
           (options (cons option (and multiple (list (make-symbol "test-fruit")))))
           (settings (get 'user 'theme-settings))
           buffer)
      (unwind-protect
          (progn
            (dolist (symbol options)
              (put symbol 'custom-type 'string)
              (put symbol 'standard-value (list (if (eq symbol option) "Blue" "Lime")))
              (set symbol (car (get symbol 'standard-value))))
            (custom-buffer-create
             (mapcar (lambda (sym) (list sym 'custom-variable)) options)
             (generate-new-buffer-name "*Test Customize*"))
            (setq buffer (current-buffer))
            (when multiple
              (goto-char (widget-get (car custom-options) :from))
              (while (and (not (widget-at)) (not (eolp))) (forward-char 1))
              (should (eq 'custom-toggle-hide-variable (widget-get (widget-at) :action)))
              (widget-button-press (point)))
            (funcall check option))
        (put 'user 'theme-settings settings)
        (unintern option obarray)
        (when (buffer-live-p buffer)
          (with-current-buffer buffer
            (set-buffer-modified-p nil)
            (let ((kill-buffer-query-functions nil)) (kill-buffer buffer))))
        (delete-file custom-file)))))

(defun emacsvox-test--custom-edit ()
  "Append Green in the test option, then return to the command map."
  (goto-char (point-min))
  (search-forward "Blue")
  (insert "Green")
  (goto-char (point-min))
  (should (eq 'modified (widget-get (car custom-options) :custom-state))))

(defun emacsvox-test--custom-press (key &optional answer)
  "Capture the real Customize KEY with the optional ANSWER."
  (let ((unread-command-events (append (kbd (or answer "")) '(7 7))))
    (emacsvox-test--command-output (key-binding (kbd key)))))

(ert-deftest emacsvox-custom-ui-declined-commands-leave-the-edit-alone ()
  "Answer no to each operation on a group and inspect the actual output."
  (skip-unless (display-graphic-p))
  (emacsvox-test--with-custom-options
   t
   (lambda (option)
     (emacsvox-test--custom-edit)
     (dolist (test '(("S" "n o RET" "Set and saved" "save-object")
                     ("s" "n" "Set for current session" "button")
                     ("r" "n" "Reset current" "item")
                     ("R" "n" "Reset to saved" "unmodified-object")
                     ("E" "n o RET" "Erase customization" "delete-object")))
       (pcase-let* ((`(,key ,answer ,words ,icon) test)
                    (`(,wire ,_ ,history . ,_)
                     (emacsvox-test--custom-press key answer)))
         (should (string-search "?" wire))
         (should-not (string-search (concat "/" icon ".") wire))
         (should-not (string-search words wire))
         (should-not (string-search words history))
         (should (equal "Blue" (symbol-value option)))
         (should (eq 'modified (widget-get (car custom-options) :custom-state)))
         (should (zerop (file-attribute-size (file-attributes custom-file))))))
     (let ((wire (car (emacsvox-test--custom-press "s" "y"))))
       (should (equal "BlueGreen" (symbol-value option)))
       (should (string-search "Set for current session" wire)))
     (let ((wire (car (emacsvox-test--custom-press "S" "y e s RET"))))
       (should (equal '("BlueGreen") (get option 'saved-value)))
       (should (string-search "/save-object." wire))
       (should (with-temp-buffer
                 (insert-file-contents custom-file)
                 (search-forward "BlueGreen" nil t)))))))

(ert-deftest emacsvox-custom-ui-single-option-checks-the-result ()
  "A single option needs no question.  Check writes and effective edits."
  (emacsvox-test--with-custom-options
   nil
   (lambda (option)
     (dolist (key '("s" "r" "R" "E"))
       (should-not (cadr (emacsvox-test--custom-press key))))
     (emacsvox-test--custom-edit)
     (should (string-search "Reset current" (car (emacsvox-test--custom-press "r"))))
     (should (equal "Blue" (symbol-value option)))
     (emacsvox-test--custom-edit)
     (should (string-search "Set for current session"
                            (car (emacsvox-test--custom-press "s"))))
     (should (equal "BlueGreen" (symbol-value option)))
     (should (string-search "Reset to saved" (car (emacsvox-test--custom-press "R"))))
     (should (equal "Blue" (symbol-value option)))
     (emacsvox-test--custom-edit)
     (pcase-let ((`(,wire ,plans . ,_) (emacsvox-test--custom-press "S")))
       (should (string-search "Set and saved" wire))
       (should (= 1 (length plans)))
       (should (equal '("BlueGreen") (get option 'saved-value)))
       (should (eq 'custom (plist-get (emacsvox-aural-concrete-plan-context
                                      (car plans)) :module))))
     (let ((wire (car (emacsvox-test--custom-press "S"))))
       (should (string-search "Saved customizations" wire))
       (should-not (string-search "Set and saved" wire)))
     (should (string-search "Erase customization"
                            (car (emacsvox-test--custom-press "E"))))
     (should-not (get option 'saved-value))
     (should (equal "Blue" (symbol-value option))))))

(ert-deftest emacsvox-custom-ui-session-save-announces-each-write ()
  "M-x customize-save-customized respects the message setting on each write."
  (skip-unless (display-graphic-p))
  (let* ((custom-file (make-temp-file "test-custom-session-" nil ".el"))
         (user-init-file custom-file)
         (settings (get 'user 'theme-settings))
         (option (intern (make-temp-name "test-session-colour-")))
         pending)
    (unwind-protect
        (progn
          ;; Leave other options awaiting a session save.
          (mapatoms
           (lambda (symbol)
             (dolist (property '(customized-value customized-face
                                 customized-variable-comment customized-face-comment))
               (when-let* ((value (get symbol property)))
                 (push (list symbol property value) pending)
                 (put symbol property nil)))))
          (put option 'customized-value '("GreenGrove"))
          (dolist (speak '(t t nil))
            (let* ((emacsvox-speak-messages speak)
                   (out (emacsvox-test--command-output 'customize-save-customized))
                   (wire (car out)))
              (should (= 1 (cl-count-if (lambda (line) (string-search "/save-object." line))
                                         (split-string wire "\n"))))
              (should (eq speak (and (string-search "Saved customizations." wire) t)))
              (should (equal "Saved customizations." (current-message)))
              (when speak
                (should (eq 'custom (plist-get (emacsvox-aural-concrete-plan-context
                                                (car (cadr out))) :module))))))
          (with-temp-buffer
            (insert-file-contents custom-file)
            (should (search-forward "GreenGrove" nil t))))
      (dolist (entry pending) (apply #'put entry))
      (put 'user 'theme-settings settings)
      (unintern option obarray)
      (delete-file custom-file))))

(ert-deftest emacsvox-custom-ui-parent-reads-the-group-in-the-window ()
  "Read the displayed parent once and avoid a false movement at the root."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (let* ((parent (intern (downcase (make-temp-name "testgarden"))))
           (child (intern (downcase (make-temp-name "testherbs"))))
           (custom-buffer-style 'links)
           origin destination)
      (unwind-protect
          (progn
            (put parent 'custom-group (list (list child 'custom-group)))
            (put parent 'group-documentation "Herbs and peppers.")
            (customize-group child)
            (setq origin (current-buffer))
            (let* ((out (emacsvox-test--command-output 'Custom-goto-parent))
                   (wire (car out)))
              (setq destination (window-buffer))
              (should-not (eq origin destination))
              (should (string-search "Herbs and peppers" wire))
              (should-not (string-search "Easy Customization" wire))
              (should (string-search "/large-movement." wire))
              ;; Building a group can issue progress cues before the heading.
              (let ((context (emacsvox-aural-concrete-plan-context
                              (car (last (cadr out))))))
                (should (eq 'custom (plist-get context :module)))
                (should (equal (buffer-name destination)
                               (plist-get context :source-buffer-name)))))
            (with-current-buffer destination
              (let ((wire (car (emacsvox-test--command-output 'Custom-goto-parent))))
                (should (eq (window-buffer) destination))
                (should-not (string-search "/large-movement." wire))
                (should-not (string-search "Easy Customization" wire)))))
        (dolist (buffer (list origin destination))
          (when (buffer-live-p buffer) (kill-buffer buffer)))
        (unintern parent obarray)
        (unintern child obarray)))))

(ert-deftest emacsvox-custom-ui-sensitive-values-stay-editable-and-out-of-records ()
  "Read visible option values live and redact them in records, even after edits."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-widget)
  (save-window-excursion
    (let ((option (intern (make-temp-name "test-harvest-")))
          (custom-buffer-style 'links)
          (use-dialog-box nil)
          buffer)
      (unwind-protect
          (progn
            (put option 'custom-tag "Harvest")
            (put option 'custom-type '(choice (const nil) (string :tag "Fruit")))
            (put option 'standard-value '(nil))
            (put option 'emacsvox-sensitive t)
            (set option "Oranges")
            (let* ((unread-command-events (append (symbol-name option) '(13 7 7)))
                   (out (emacsvox-test--command-output 'customize-option)))
              (should (eq major-mode 'Custom-mode))
              (setq buffer (current-buffer))
              (should (string-search "Harvest" (car out)))
              (emacsvox-test--check-live-only out "Oranges"))
            (goto-char (point-min))
            (search-forward "Oranges")
            (let ((field (widget-field-at (1- (point)))))
              (should (equal "Oranges" (widget-value field)))
              (insert "Pears")
              (should (equal "OrangesPears" (widget-value field)))
              (should (looking-back "OrangesPears" (pos-bol)))
              (backward-char)
              (dolist (command '(emacsvox-speak-line
                                 emacsvox-widget-summarize-widget-under-point
                                 emacsvox-widget-summarize-parent))
                (let ((out (emacsvox-test--command-output command)))
                  (if (eq command 'emacsvox-widget-summarize-parent)
                      (progn
                        (should (string-match-p "hidden" (car out)))
                        (should-not (string-match-p "Oranges\\|Pears" (prin1-to-string out))))
                    (emacsvox-test--check-live-only out "Oranges")
                    (emacsvox-test--check-live-only out "Pears")))))
            (should (equal "Oranges" (symbol-value option))))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer
            (set-buffer-modified-p nil)
            (let ((kill-buffer-query-functions nil)) (kill-buffer buffer))))
        (unintern option obarray)))))

(ert-deftest emacsvox-custom-ui-group-and-toolbar-find-the-displayed-widgets ()
  "Open the group and visit the first action row with either layout."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (let ((group (intern (make-temp-name "test-harvest-")))
          (use-dialog-box nil)
          (emacsvox-speak-messages nil)
          buffer)
      (unwind-protect
          (progn
            (put group 'custom-group '((fill-column custom-variable)))
            (put group 'custom-tag "Orchard")
            (put group 'group-documentation "Growing apples.")
            (dolist (custom-buffer-style '(links tree))
              (let* ((custom-buffer-verbose-help (eq custom-buffer-style 'links))
                     (custom-reset-button-menu custom-buffer-verbose-help)
                     (unread-command-events (append (symbol-name group) '(13 7 7)))
                     (out (emacsvox-test--command-output 'customize-group))
                     (wire (car out))
                     (last-plan (car (last (cadr out)))))
                (should (eq major-mode 'Custom-mode))
                (setq buffer (current-buffer))
                (should (looking-at ".*Orchard"))
                (should (string-search "Orchard" wire))
                (should-not (string-search "Easy Customization" wire))
                (should (eq 'custom (plist-get
                                     (emacsvox-aural-concrete-plan-context last-plan)
                                     :module)))
                (should (string-search "/open-object." wire
                                       (or (string-search "/close-object." wire) 0)))
                (let ((heading (point)))
                  (setq wire (car (emacsvox-test--custom-press "M-t")))
                  (should (looking-at ".*Apply"))
                  (should (string-search "/large-movement." wire))
                  (should (string-search "Apply" wire))
                  (setq wire (car (emacsvox-test--custom-press "M-g")))
                  (should (= (point) heading))
                  (should (string-search "Orchard" wire))
                  (should (string-search "/large-movement." wire)))
                (kill-buffer buffer))))
        (when (buffer-live-p buffer) (kill-buffer buffer))
        (unintern group obarray)))))

(ert-deftest emacsvox-custom-ui-single-option-has-a-group-jump ()
  "Go to the option when this page has no group heading."
  (emacsvox-test--with-custom-options
   nil
   (lambda (_option)
     (goto-char (point-min))
     (let ((wire (car (emacsvox-test--custom-press "M-g"))))
       (should (looking-at ".*Blue"))
       (should (string-search "Blue" wire))
       (should (string-search "/large-movement." wire))))))

(provide 'emacsvox-custom-ui-tests)
;;; emacsvox-custom-ui-tests.el ends here

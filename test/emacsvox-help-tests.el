;;; emacsvox-help-tests.el --- Help advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated Help advice.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'emacsvox-advice)

(defconst emacsvox-test--help-direct-advice
  '((describe-mode :after emacsvox--advice-describe-mode-after)
    (describe-repeat-maps :after
     emacsvox--advice-describe-repeat-maps-after)
    (describe-bindings :after
     emacsvox--advice-describe-bindings-after)
    (describe-prefix-bindings :after
     emacsvox--advice-describe-prefix-bindings-after)
    (isearch-describe-bindings :after
     emacsvox--advice-isearch-describe-bindings-after)
    (help-do-xref :around emacsvox--help-xref)
    (help-xref-go-back :after
     emacsvox--help-history-after)
    (help-xref-go-forward :after
     emacsvox--help-history-after)
    (help-customize :after
     emacsvox--advice-help-customize-after)
    (help-window-display-message :around
     emacsvox--advice-help-window-display-message-around)
    (describe-key :filter-return
     emacsvox--advice-describe-key-filter-return)
    (describe-keymap :filter-return
     emacsvox--advice-describe-keymap-filter-return)
    (describe-current-coding-system-briefly :around
     emacsvox--advice-describe-current-coding-system-briefly-around)
    (what-cursor-position :around emacsvox--advice-what-cursor-position-around)
    (describe-char :around emacsvox--advice-describe-char-around)
    (describe-text-properties :around emacsvox--advice-describe-text-properties-around)
    (help-with-tutorial :after
     emacsvox--advice-help-with-tutorial-after)
    (view-emacs-news :after
     emacsvox--advice-view-emacs-news-after)
    (view-echo-area-messages :filter-return emacsvox--view-messages)
    (help-form-show :around emacsvox--help-form))
  "Help commands using individually named native advice.")

(defconst emacsvox-test--help-description-targets
  '(help-view-source help-find-source describe-command
    describe-function describe-variable describe-symbol
    describe-face describe-font
    describe-syntax
    describe-package
    describe-char-after describe-character-set
    describe-chars-in-region
    describe-coding-system describe-current-coding-system
    describe-current-display-table describe-fontset
    describe-help-keys describe-input-method
    describe-language-environment
    describe-minor-mode describe-minor-mode-from-indicator
    describe-minor-mode-from-symbol
    describe-personal-keybindings describe-theme)
  "Description and source commands with target-specific advice.")

(defconst emacsvox-test--apropos-targets
  '(apropos apropos-char apropos-library
    apropos-unicode apropos-user-option apropos-value apropos-variable
    apropos-command apropos-documentation apropos-function
    apropos-local-variable apropos-local-value apropos-follow
    apropos-next-symbol apropos-previous-symbol)
  "Apropos commands with navigation or result feedback.")

(ert-deftest emacsvox-help-advice-is-directly-registered ()
  "Migrated Help advice uses native advice directly."
  (dolist (entry emacsvox-test--help-direct-advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp function))
      (should (advice-member-p function target))))
  (dolist (target emacsvox-test--help-description-targets)
    (should (advice-member-p 'emacsvox target)))
  (dolist (target emacsvox-test--apropos-targets)
    (should (advice-member-p 'emacsvox target))))

(ert-deftest emacsvox-describe-mode-feedback-preserves-order ()
  "Interactive mode help announces its message before the Help icon."
  (let ((ems--interactive-fn-name 'describe-mode)
        events)
    (cl-letf (((symbol-function 'message)
               (lambda (format-string &rest arguments)
                 (push
                  (list 'message
                        (apply #'format format-string arguments))
                  events)))
              ((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events))))
      (emacsvox--advice-describe-repeat-maps-after)
      (emacsvox--advice-describe-mode-after))
    (should
     (equal
      (nreverse events)
      '((message "Displayed mode help") (icon help))))))

(ert-deftest emacsvox-describe-bindings-feedback-is-target-aware ()
  "Only the matching binding-description command announces its Help window."
  (let ((ems--interactive-fn-name 'describe-prefix-bindings)
        events)
    (cl-letf (((symbol-function 'message)
               (lambda (format-string &rest arguments)
                 (push
                  (list 'message
                        (apply #'format format-string arguments))
                  events)))
              ((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events))))
      (emacsvox--advice-describe-bindings-after)
      (emacsvox--advice-describe-prefix-bindings-after))
    (should
     (equal
      (nreverse events)
      '((message "Displayed key bindings in help window")
        (icon help))))))

(defun emacsvox-test--help-topic ()
  "Sample Help page.
Follow the link to `forward-char' on this line."
  nil)

(ert-deftest emacsvox-help-links-read-the-right-window-once ()
  "Follow a link and restore each page by button or history callback."
  (emacsvox-test--help-pages
   (lambda ()
     (let ((source (current-buffer)))
       (insert "Unrelated")
       (let ((out (emacsvox-test--command-output
                   (lambda () (interactive)
                     (help-do-xref nil #'describe-function '(emacsvox-test--help-topic))))))
         (should (string-search "emacsvox-test--help-topic" (car out)))
         (should-not (string-search "Unrelated" (car out)))
         (should (eq (window-buffer) source)))
       (pop-to-buffer "*Help*")
       (goto-char (point-min))
       (search-forward "Follow the link to")
       (search-forward "forward-char")
       (backward-char)
       (let ((saved (point)))
         (dolist (page '("forward-char" "Follow the link"))
           (let* ((wire (car (emacsvox-test--command-output #'push-button)))
                  (stop (string-search "s\n" wire))
                  (cue (string-search "/item." wire)))
             (should (and stop cue (< stop cue)))
             (should-not (string-search "s\n" wire (1+ stop)))
             (should-not (string-search "/item." wire (1+ cue)))
             (should (string-search page wire)))
           (when (equal page "forward-char")
             (search-forward help-back-label)
             (backward-char)))
         (should (= saved (point)))
         (select-window (get-buffer-window source))
         ;; Following Back saved point on the button itself.
         (dolist (step '((help-xref-go-forward "back")
                         (help-xref-go-back "Follow the link")))
           (let ((wire (car (emacsvox-test--command-output
                             (lambda () (interactive) (funcall (car step) "*Help*"))))))
             (should (string-search (cadr step) wire))
             (should-not (string-search "Unrelated" wire))
             (should (eq (window-buffer) source))))
         (should (= saved (window-point (get-buffer-window "*Help*")))))
       (should-not
        (cadr (emacsvox-test--command-output
               (lambda () (interactive) (help-do-xref nil #'ignore nil)))))))))

(ert-deftest emacsvox-help-source-requires-the-definition ()
  "Read a definition reached from either buffer.  A file alone is insufficient."
  (require 'find-func)
  (require 'help-fns)
  (emacsvox-test--help-pages
   (lambda ()
     (let ((home (current-buffer)) (find-function-after-hook nil)
           (help-window-keep-selected t) position location)
       (insert "Unrelated")
       (with-temp-buffer
         (insert "Header only\n")
         (setq position (point))
         (insert "(defun sample-source () nil)\n")
         (goto-char (point-min))
         (let ((target (current-buffer)))
           (cl-letf (((symbol-function 'find-function-search-for-symbol)
                      (lambda (&rest _) (cons target location))))
             (dolist (command '(help-view-source help-find-source))
               (dolist (found '(t nil))
                 (switch-to-buffer home)
                 (describe-function 'help-goto-next-page)
                 (when (eq command 'help-view-source) (pop-to-buffer "*Help*"))
                 (with-current-buffer target (goto-char (point-min)))
                 (setq location (and found position))
                 (let ((wire (car (emacsvox-test--command-output command))))
                   (should (eq (window-buffer) target))
                   (should-not (string-search "Unrelated" wire))
                   (should-not (string-search "Header only" wire))
                   (if found
                       (progn
                         (should (string-search "sample-source" wire))
                         (should (string-search "/open-object." wire)))
                     (should-not (string-search "/open-object." wire)))))))))))))

(ert-deftest emacsvox-help-window-message-advice-calls-original-once ()
  "Help window messaging calls once, quietly, and preserves its result."
  (let ((emacsvox-speak-messages t)
        (inhibit-message nil)
        (calls 0)
        observed-state)
    (should
     (eq
      (emacsvox--advice-help-window-display-message-around
       (lambda (&rest arguments)
         (cl-incf calls)
         (setq observed-state
               (list arguments emacsvox-speak-messages inhibit-message))
         'help-message-result)
       'argument)
      'help-message-result))
    (should (= calls 1))
    (should (equal observed-state '((argument) nil t)))
    (should emacsvox-speak-messages)
    (should-not inhibit-message)))

(ert-deftest emacsvox-help-page-starts-with-a-single-cue-after-the-stop ()
  "Open an actual Help page, read it, then return to the source."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-keymap)
  (save-window-excursion
    (let ((old-help (get-buffer "*Help*")))
      (when old-help
        (with-current-buffer old-help (rename-buffer " *previous help*" t)))
      (unwind-protect
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (text-mode)
            (insert "Source line")
            (let ((source (current-buffer)) (help-window-select nil)
                  (emacsvox-speak-messages nil) (current-prefix-arg nil)
                  (prefix-arg nil) (tts-quiet nil) (tts-stop-immediately t)
                  (emacsvox-use-icons t) events)
              (cl-letf (((symbol-function 'tts-stop)
                         (lambda (&rest _) (push 'stop events)))
                        ((symbol-function 'emacsvox-icon)
                         (lambda (icon) (when (eq icon 'help) (push 'help events))))
                        ((symbol-function 'tts-speak)
                         (lambda (text)
                           (when (and (derived-mode-p 'help-mode)
                                      (string-search "next-line" text))
                             (let* ((plan (emacsvox-aural-concrete-plan-at 0 text))
                                    (before (emacsvox-aural-concrete-plan-before plan)))
                               (dolist (action before)
                                 (when (eq (emacsvox-aural-concrete-action-cue action) 'help)
                                   (push 'help events)))
                               (push 'page events))))))
                (dolist (keys '("C-h k C-n" "C-e h" "C-h f next-line RET"))
                  (setq events nil)
                  (execute-kbd-macro (kbd keys))
                  (should (derived-mode-p 'help-mode))
                  (should (= (point) (point-min)))
                  ;; Ignore any prompts before the page opens.
                  (should (= (cl-count 'help events) 1))
                  (should (= (cl-count 'page events) 1))
                  (should (equal (seq-take events 3) '(page help stop)))
                  (unless (equal keys "C-h k C-n")
                    (execute-kbd-macro (kbd "q"))
                    (should (eq (window-buffer) source)))))))
        (when-let* ((help (get-buffer "*Help*"))) (kill-buffer help))
        (when old-help (with-current-buffer old-help (rename-buffer "*Help*")))))))

(ert-deftest emacsvox-describe-key-speaks-help-for-nil-result ()
  "Interactive key description speaks Help when its original result is nil."
  (let ((ems--interactive-fn-name 'describe-key)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'emacsvox-speak-help)
               (lambda () (push 'speak-help events))))
      (should-not
       (emacsvox--advice-describe-key-filter-return nil)))
    (should
     (equal
      (nreverse events)
      '(speak-help)))))

(ert-deftest emacsvox-describe-keymap-preserves-non-nil-result ()
  "Interactive keymap description returns a non-nil result without speech."
  (let ((ems--interactive-fn-name 'describe-keymap)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'emacsvox-speak-help)
               (lambda () (push 'speak-help events))))
      (should
       (eq
        (emacsvox--advice-describe-key-filter-return 'wrong-result)
        'wrong-result))
      (should
       (eq
        (emacsvox--advice-describe-keymap-filter-return 'keymap-result)
        'keymap-result)))
    (should (equal events '((icon help))))))

(ert-deftest emacsvox-help-descriptions-use-only-a-new-page ()
  "Read Describe Command but leave a missing display table at its message."
  (require 'disp-table)
  (require 'help-fns)
  (emacsvox-test--help-pages
   (lambda ()
     (let ((source (current-buffer)))
       (cl-letf (((symbol-function 'help-fns--describe-function-or-command-prompt)
                  (lambda (&rest _) '(forward-char))))
         (let ((wire (car (emacsvox-test--command-output #'describe-command))))
           (should (string-search "forward-char" wire))
           (should (string-search "/help." wire))
           (should (derived-mode-p 'help-mode))))
       (switch-to-buffer source)
       (let ((standard-display-table nil) (buffer-display-table nil))
         (set-window-display-table (selected-window) nil)
         (let ((wire (car (emacsvox-test--command-output #'describe-current-display-table))))
           (should-not (string-search "forward-char" wire))
           (should-not (string-search "/help." wire))
           (should (eq (window-buffer) source))))))))

(defun emacsvox-test--help-pages (test)
  "Run TEST with fresh Apropos and Help buffers and a single window."
  (require 'apropos)
  (require 'emacsvox-test-speech)
  (let* ((names (list "*Apropos*" "*Help*" emacsvox--help-char-helpbuf))
         (old (mapcar #'get-buffer names))
         (apropos-do-all nil) (apropos-sort-by-scores nil)
         (help-window-select nil) (emacsvox-speak-messages nil))
    (save-window-excursion
      (delete-other-windows)
      (dolist (buffer old)
        (when buffer (with-current-buffer buffer (rename-buffer " *saved page*" t))))
      (unwind-protect
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (funcall test))
        (cl-mapc (lambda (name buffer)
                   (when (get-buffer name) (kill-buffer name))
                   (when buffer (with-current-buffer buffer (rename-buffer name))))
                 names old)))))

(ert-deftest emacsvox-apropos-announces-only-new-results ()
  "An unsuccessful search can leave a previous page on display."
  (emacsvox-test--help-pages
   (lambda ()
     (let ((source (current-buffer)))
       (dolist (match '(nil t nil t))
         (switch-to-buffer source)
         (cl-letf (((symbol-function 'apropos-read-pattern)
                    (lambda (_) (if match "^forward-char$" "^missing-command-7993$"))))
           (let* ((wire (car (emacsvox-test--command-output #'apropos-command)))
                  (cue (string-search "/help." wire)))
             (if match
                 (progn
                   (should cue)
                   (should-not (string-search "/help." wire (1+ cue)))
                   (should (get-buffer-window "*Apropos*")))
               (should-not cue))))))
     (pop-to-buffer "*Apropos*")
     (goto-char (point-min))
     (let ((wire (car (emacsvox-test--command-output #'apropos-next-symbol))))
       (should (string-search "/item." wire))
       (should (string-search "forward-char" wire)))
     (should (string-search "No next symbol"
                            (car (emacsvox-test--command-output #'apropos-next-symbol))))
     (should-not (cadr (emacsvox-test--command-output #'apropos-next-symbol)))
     (should (string-search "forward-char"
                            (car (emacsvox-test--command-output #'apropos-previous-symbol))))
     (should (string-search "No previous symbol"
                            (car (emacsvox-test--command-output #'apropos-previous-symbol))))
     (emacsvox-test--command-output #'apropos-next-symbol)
     (let* ((wire (car (emacsvox-test--command-output #'apropos-follow)))
            (stop (string-search "s\n" wire))
            (cue (string-search "/help." wire)))
       (should (eq (current-buffer) (get-buffer "*Help*")))
       (should (and stop cue (< stop cue)))
       (should-not (string-search "/select-object." wire))
       (should (string-search "forward-char" wire))))))

(defvar-local emacsvox-test--apropos-fruit nil
  "Sample fruit for a local value search.")

(ert-deftest emacsvox-apropos-keeps-local-marks-and-omits-concealed-fields ()
  "Check the actual search match separately from the global value preview."
  (emacsvox-test--help-pages
   (lambda ()
     (let ((source (current-buffer)))
       (dolist (concealed '(nil t))
         (switch-to-buffer source)
         (setq-local emacsvox-test--apropos-fruit
                     (concat "Orchard " (if concealed
                                            (propertize "Cider" 'emacsvox-aural--password-source
                                                        'concealed)
                                          (propertize "Pears" 'secret t))))
         (cl-letf (((symbol-function 'apropos-read-pattern) (lambda (_) "Orchard")))
           (should (string-search "/help."
                                  (car (emacsvox-test--command-output #'apropos-local-value)))))
         (pop-to-buffer "*Apropos*")
         (goto-char (point-min))
         (should (search-forward "emacsvox-test--apropos-fruit" nil t))
         (should (search-forward "Orchard " nil t))
         (beginning-of-line)
         (let ((out (emacsvox-test--command-output #'emacsvox-speak-line)))
           (should (string-search "Orchard" (car out)))
           (should-not (string-search "Cider" (buffer-string)))
           (should-not (string-search "Cider" (prin1-to-string out)))
           (unless concealed (emacsvox-test--check-live-only out "Pears"))))))))

(ert-deftest emacsvox-apropos-protects-property-lists ()
  "Separators inside a property and omitted matches leave later marks intact."
  (require 'apropos)
  (let ((symbol (make-symbol "orchard"))
        (apropos-regexp "Fruit"))
    (put symbol 'emacsvox-sensitive t)
    (put symbol 'first "Fruit | text")
    (put symbol 'ignored "Unrelated")
    (put symbol 'sample (propertize "FruitPears" 'secret t))
    (put symbol 'saved-value '("FruitBerry"))
    (put symbol 'masked (propertize "FruitCider" 'emacsvox-aural--password-source 'concealed))
    (put symbol 'last "FruitApple")
    (dolist (filter '(nil t))
      (let* ((text (apropos-format-plist symbol " | " filter))
             (record (emacsvox-aural--feedback-copy text)))
        (should (eq filter (not (string-search "Unrelated" text))))
        (should (string-search "Fruit | text" record))
        (should (string-search "FruitApple" record))
        (should-not (string-search "FruitCider" text))
        (dolist (word '("FruitPears" "FruitBerry"))
          (should (string-search word text))
          (should-not (string-search word record)))))))

(ert-deftest emacsvox-apropos-protects-variable-preview-and-expansion ()
  "A name search prints a separate preview with a button for long values."
  (emacsvox-test--help-pages
   (lambda ()
     (let ((source (current-buffer))
           (variable 'emacsvox-test--apropos-fruit)
           (suffix (make-string (+ (frame-width) 30) ?x)))
       (dolist (hidden '(nil t))
         (switch-to-buffer source)
         (cl-progv (list variable)
             (list (concat (if hidden
                               (propertize "Cider" 'emacsvox-aural--password-source 'concealed)
                             (propertize "Pears" 'secret t))
                           suffix))
           (cl-letf (((symbol-function 'apropos-read-pattern)
                      (lambda (_) "^emacsvox-test--apropos-fruit$")))
             (let ((help-window-select t))
               (emacsvox-test--command-output #'apropos-variable)))
           (should (eq (window-buffer) (get-buffer "*Apropos*")))
           (set-buffer (window-buffer))
           (goto-char (point-min))
           (should (search-forward "Value: " nil t))
           (let ((out (emacsvox-test--command-output #'emacsvox-speak-line)))
             (should-not (string-search "Cider" (buffer-string)))
             (should-not (string-search "Cider" (prin1-to-string out)))
             (unless hidden (emacsvox-test--check-live-only out "Pears")))
           (goto-char (1- (pos-eol)))
           (should (button-at (point)))
           (let ((inhibit-message nil) (emacsvox-speak-messages t) (emacsvox-last-message nil))
             (let ((out (emacsvox-test--command-output #'push-button)))
               (should-not (string-search "Cider" (prin1-to-string out)))
               (when (and (display-graphic-p) (not hidden))
                 (emacsvox-test--check-live-only out "Pears"))))))))))

(ert-deftest emacsvox-tutorial-feedback-is-target-aware ()
  "Interactive tutorial display configures and speaks its window in order."
  (let ((ems--interactive-fn-name 'help-with-tutorial)
        events)
    (cl-letf (((symbol-function 'tts-set-punctuations)
               (lambda (mode) (push (list 'punctuations mode) events)))
              ((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'emacsvox-speak-predefined-window)
               (lambda (window) (push (list 'speak-window window) events))))
      (emacsvox--advice-view-emacs-news-after)
      (emacsvox--advice-help-with-tutorial-after))
    (should
     (equal
      (nreverse events)
      '((punctuations all)
        (icon open-object)
        (speak-window 1))))))

(ert-deftest emacsvox-news-feedback-is-target-aware ()
  "Interactive News stops before its opening cue and mode line."
  (let ((ems--interactive-fn-name 'view-emacs-news)
        events)
    (cl-letf (((symbol-function 'tts-stop)
               (lambda (&rest _) (push 'stop events)))
              ((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'emacsvox-speak-mode-line)
               (lambda () (push (list 'mode-line tts-stop-immediately) events))))
      (emacsvox--advice-view-emacs-news-after))
    (should
     (equal
      (nreverse events)
      '(stop (icon open-object) (mode-line nil))))))

(ert-deftest emacsvox-echo-area-feedback-reports-the-displayed-window ()
  "Report Messages in the selected or other window without reading its log."
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (insert "Private log")
      (let ((log (current-buffer))
            (emacsvox-speak-messages t) (inhibit-message nil)
            (emacsvox-last-message nil))
        (cl-letf (((symbol-function 'messages-buffer) (lambda () log)))
          (dolist (same '(nil t))
            (delete-other-windows)
            (let* ((display-buffer-overriding-action
                    (if same '(display-buffer-same-window)
                      '(display-buffer-pop-up-window)))
                   (wire (car (emacsvox-test--command-output #'view-echo-area-messages)))
                   (cue (string-search "/open-object." wire)))
              (should (eq (eq (window-buffer) log) same))
              (should cue)
              (should-not (string-search "s\n" wire cue))
              (should-not (string-search "Private log" wire))
              ;; Batch Emacs writes messages to stderr without an echo area.
              (when (display-graphic-p)
                (should (string-search (if same "in this window" "in other window")
                                       wire)))))
          (should (eq (view-echo-area-messages) (selected-window))))))))

(ert-deftest emacsvox-help-form-speaks-only-the-new-page ()
  "A form with no display must leave an older character Help page alone."
  (emacsvox-test--help-pages
   (lambda ()
     (let ((help-form "Character help")
           (command (lambda () (interactive) (help-form-show))))
       (should (string-search "Character help" (car (emacsvox-test--command-output command))))
       (with-current-buffer emacsvox--help-char-helpbuf (goto-char (point-max)))
       (setq help-form nil)
       (should-not (cadr (emacsvox-test--command-output command)))
       (with-current-buffer emacsvox--help-char-helpbuf (should (eobp)))))))

(defun emacsvox-test--check-brief-help (command check)
  "Verify that COMMAND reports its own message satisfying CHECK."
  (save-window-excursion
    (let ((old-help (get-buffer "*Help*")))
      (when old-help
        (with-current-buffer old-help (rename-buffer " *previous help*" t)))
      (unwind-protect
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (insert "Public text")
            (goto-char 2)
            (with-current-buffer (get-buffer-create "*Help*")
              (insert "Unrelated page")
              (help-mode))
            (let ((source (current-buffer)) (this-command command)
                  (current-prefix-arg nil) (emacsvox-speak-messages t) (inhibit-message nil)
                  (emacsvox-last-message nil) (emacsvox-use-icons nil)
                  (tts-speaker-process nil) (tts-notify-process nil) spoken)
              (cl-letf (((symbol-function 'emacsvox-aural-submit)
                         (lambda (text &rest _) (push text spoken))))
                (dotimes (_ 2)
                  (setq spoken nil)
                  (let ((result (call-interactively this-command)))
                    (should (eq (window-buffer) source))
                    (should (eq (current-buffer) source))
                    (should (= (point) 2))
                    (should (funcall check result))
                    (should (equal spoken (list result)))))
                (let ((emacsvox-speak-messages nil))
                  (setq spoken nil)
                  (call-interactively this-command)
                  (should-not spoken)
                  (should (eq (window-buffer) source))))))
        (when-let* ((help (get-buffer "*Help*"))) (kill-buffer help))
        (when old-help (with-current-buffer old-help (rename-buffer "*Help*")))))))

(ert-deftest emacsvox-help-plain-properties-stay-in-the-source ()
  "Plain text produces an echo message even when an older Help page exists."
  (skip-unless (display-graphic-p))
  (require 'descr-text)
  (emacsvox-test--check-brief-help
   'describe-text-properties (lambda (text) (equal text "This is plain text."))))

(ert-deftest emacsvox-help-brief-coding-report-stays-in-the-source ()
  "Checking coding systems briefly should leave any old Help page alone."
  (skip-unless (display-graphic-p))
  (require 'mule-diag)
  (emacsvox-test--check-brief-help
   'describe-current-coding-system-briefly (lambda (text) (string-prefix-p "F[" text))))

(ert-deftest emacsvox-help-button-label-keeps-its-protection ()
  "Inspecting a public letter respects masks elsewhere on the button."
  (require 'descr-text)
  (dolist (make '(make-button make-text-button))
    (dolist (kind '(secret overlay fold inactive public))
      (ert-info ((format "%s %s" make kind))
        (with-temp-buffer
          (insert "Open draft now")
          (let ((source (current-buffer))
                (button (funcall make (point-min) (point-max) 'action #'identity)))
            (setq-local buffer-invisibility-spec '(detail))
            (pcase kind
              ('secret (put-text-property 6 11 'secret ?*))
              ('overlay (overlay-put (make-overlay 6 11) 'secret ?*))
              ('fold (overlay-put (make-overlay 6 11) 'invisible 'detail))
              ('inactive (put-text-property 6 11 'invisible 'other)))
            (with-temp-buffer
              (let ((output (current-buffer)))
                (save-current-buffer (describe-text-properties 1 output source))
                (let ((review (emacsvox-aural--feedback-copy
                               (emacsvox-aural-source-substring (point-min) (point-max)))))
                  (should (string-search "Open " review))
                  (should (string-search " now" review))
                  (should (string-search "Open draft now" (buffer-string)))
                  (if (memq kind '(public inactive fold))
                      (should (string-search "Open draft now" review))
                    (should-not (string-search "draft" review))))))
            (should (equal (button-label button) "Open draft now"))
            (should (eq (button-activate button) button))))))))

(ert-deftest emacsvox-help-printed-property-protection-follows-the-source ()
  "A public character can have a private tooltip or display property."
  (require 'descr-text)
  (dolist (kind '(public inactive secret hidden nested))
    (ert-info ((symbol-name kind))
      (with-temp-buffer
        (insert "Public")
        (setq-local buffer-invisibility-spec '(fold))
        (let* ((source (current-buffer))
               (text (pcase kind
                       ('public "draft")
                       ('inactive (propertize "draft" 'invisible 'other))
                       ('hidden (propertize "draft" 'invisible 'fold))
                       (_ (propertize "draft" 'secret ?*))))
               (value (if (eq kind 'nested) (vector text) text)))
          (overlay-put (make-overlay 1 2) 'help-echo value)
          (put-text-property 1 2 'display value)
          (put-text-property 1 2 'note "Keep this")
          (with-temp-buffer
            (let ((output (current-buffer)))
              (save-current-buffer (describe-text-properties 1 output source))
              (let ((review (emacsvox-aural--feedback-copy
                             (emacsvox-aural-source-substring (point-min) (point-max)))))
                (should (string-search "Keep this" review))
                (should (string-search "help-echo" review))
                (should (string-search "display" review))
                (should (string-search "draft" (buffer-string)))
                (if (memq kind '(public inactive hidden))
                    (should (string-search "draft" review))
                  (should-not (string-search "draft" review))))))
          (should (eq (get-char-property 1 'help-echo) value))
          (should (eq (get-text-property 1 'display) value)))))))

(ert-deftest emacsvox-help-show-protects-a-long-property-on-review ()
  "Show keeps the printed value visible and its marked words out of replay."
  (skip-unless (display-graphic-p))
  (require 'descr-text)
  (save-window-excursion
    (let* ((name "*Pp Eval Output*")
           (old (get-buffer name)))
      (when old (with-current-buffer old (rename-buffer " *old result*" t)))
      (unwind-protect
          (dolist (secret '(t nil))
            (with-temp-buffer
              (insert "Public")
              (let* ((source (current-buffer))
                     (words (if secret (propertize "draft" 'secret ?*) "draft"))
                     (value (concat words (make-string (+ 20 (frame-width)) ?x))))
                (put-text-property 1 2 'help-echo value)
                (with-temp-buffer
                  (let ((output (current-buffer)))
                    (save-current-buffer (describe-text-properties 1 output source))
                    (goto-char (point-min))
                    (search-forward "[Show]")
                    (backward-char 2)
                    (call-interactively #'push-button)))
                (with-current-buffer name
                  (should (get-buffer-window (current-buffer)))
                  (let ((review (emacsvox-aural--feedback-copy
                                 (emacsvox-aural-source-substring (point-min) (point-max)))))
                    (should (string-search "draft" (buffer-string)))
                    (if secret
                        (should-not (string-search "draft" review))
                      (should (string-search "draft" review))))))))
        (when-let* ((buffer (get-buffer name))) (kill-buffer buffer))
        (when old (with-current-buffer old (rename-buffer name)))))))

(ert-deftest emacsvox-help-password-properties-omit-the-original-value ()
  "Emacs keeps a password in EWW field data and each widget character."
  (require 'descr-text)
  (require 'eww)
  (require 'wid-edit)
  (dolist (kind '(eww widget))
    (with-temp-buffer
      (if (eq kind 'eww)
          (eww-form-text '(input ((type . "password") (value . "Kite4"))))
        (widget-create 'editable-field :secret ?* :value "Kite4")
        (widget-setup))
      (let ((source (current-buffer)))
        (with-temp-buffer
          (let ((output (current-buffer)))
            (save-current-buffer (describe-text-properties 1 output source)))
          (should (string-search "hidden password" (buffer-string)))
          (should-not (string-search "Kite4" (prin1-to-string (buffer-string))))
          (should-not (string-match-p "secret +75" (buffer-string))))
        (if (eq kind 'eww)
            (should (equal (plist-get (get-text-property 1 'eww-form) :value) "Kite4"))
          (should (= ?K (get-char-property 1 'secret)))
          (should (equal (widget-value (get-char-property 1 'field)) "Kite4")))))))

(ert-deftest emacsvox-help-password-character-omits-the-code-point ()
  "Character Help must not reconstruct the character behind a password mask."
  (require 'descr-text)
  (require 'eww)
  (save-window-excursion
    (dolist (command '(describe-char what-cursor-position))
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (eww-form-text '(input ((type . "password") (value . "Kite4"))))
        (put-text-property 1 6 'display "*****")
        (goto-char 1)
        (let ((source (current-buffer))
              (help-window-select t)
              (current-prefix-arg (and (eq command 'what-cursor-position) '(4)))
              (this-command command)
              (tts-quiet t) (emacsvox-use-icons nil))
          (call-interactively command)
          (when (and (display-graphic-p) (eq command 'what-cursor-position))
            (should (equal (current-message) "hidden password, point 1, column 0")))
          (with-current-buffer (help-buffer)
            (should (string-search "hidden password" (buffer-string)))
            (should (string-search "eww-form" (buffer-string)))
            (should-not (string-match-p "Kite4\\|LATIN CAPITAL LETTER K\\|codepoint 75"
                                        (buffer-string))))
          (with-current-buffer source
            (should (equal (buffer-substring-no-properties 1 6) "Kite4"))
            (should (equal (get-char-property 1 'display) "*****"))))))))

(defvar emacsvox-test--help-value nil
  "Public explanation of this option.")

(ert-deftest emacsvox-help-sensitive-option-keeps-the-edit-link ()
  "Read the displayed setting live and retain the link for deliberate editing."
  (require 'emacsvox-test-speech)
  (require 'help-fns)
  (require 'emacsvox-bookshare)
  (require 'gmaps)
  (save-window-excursion
    (let ((old (get-buffer (help-buffer)))
          (emacsvox-speak-messages nil) (help-window-select nil)
          (help-enable-variable-value-editing t))
      (when old (with-current-buffer old (rename-buffer " *old help*" t)))
      (unwind-protect
          (with-temp-buffer
            (cl-loop
             with source = (current-buffer)
             for variable in '(emacsvox-bookshare-api-key gmaps-api-key) do
              (dolist (value '(nil "" "SyntheticTestKey"))
                (cl-progv (list variable) (list value)
                  (describe-variable variable source)
                  (with-current-buffer (help-buffer)
                    (goto-char (point-min))
                    (should (search-forward (prin1-to-string value) nil t))
                    (backward-char)
                    (let* ((edit (get-text-property (point) 'help-fns--edit-variable))
                           (line (emacsvox-aural-source-substring
                                  (line-beginning-position) (line-end-position)))
                           (report (with-output-to-string
                                     (describe-text-properties (point) standard-output))))
                      (should (eq (car edit) variable))
                      (should (equal (cadr edit) value))
                      (should (eq (nth 2 edit) source))
                      (should (eq (key-binding "e") 'help-fns-edit-variable))
                      (when (equal value "SyntheticTestKey")
                        (emacsvox-test--check-live-only
                         (emacsvox-test--command-output #'emacsvox-speak-line) value))
                      (should (string-search "help-fns--edit-variable" report))
                      (should-not (string-search "SyntheticTestKey"
                                                 (emacsvox-aural--feedback-copy report)))
                      (should-not (string-search "SyntheticTestKey"
                                                 (prin1-to-string
                                                  (emacsvox-aural--replay-copy line))))))))))
        (when-let* ((help (get-buffer (help-buffer)))) (kill-buffer help))
        (when old (with-current-buffer old (rename-buffer "*Help*")))))))

(ert-deftest emacsvox-help-variable-value-retains-protection ()
  "Protect only the affected value when Help compares local and global settings."
  (require 'help-fns)
  (save-window-excursion
    (let* ((variable 'emacsvox-test--help-value)
           (original (default-value variable))
           (properties (copy-sequence (symbol-plist variable)))
           (old (get-buffer (help-buffer))))
      (when old (with-current-buffer old (rename-buffer " *old help*" t)))
      (unwind-protect
          (dolist (kind '(current local global standard inactive hidden title public))
            (ert-info ((symbol-name kind))
              (with-temp-buffer
                (let* ((source (current-buffer))
                       (private (propertize "draft" 'secret ?*))
                       (help-enable-variable-value-editing (memq kind '(local global)))
                       (help-window-select nil)
                       (emacsvox-speak-messages nil))
                  (setq-local buffer-invisibility-spec '(fold))
                  (when (eq kind 'title)
                    (rename-buffer "draft title" t)
                    (setq-local header-line-format (propertize "draft" 'secret t)))
                  (put variable 'standard-value
                       (when (eq kind 'standard) (list (list 'quote private))))
                  (set-default variable
                               (pcase kind
                                 ('current (list 'nested (vector private)))
                                 ('global private)
                                 ('inactive (propertize "draft" 'invisible 'other))
                                 ('hidden (propertize "draft" 'invisible 'fold))
                                 ('public "draft")
                                 (_ "GlobalSetting")))
                  (when (memq kind '(local global title))
                    (set (make-local-variable variable)
                         (if (eq kind 'local) private "LocalSetting")))
                  (let ((value (symbol-value variable)))
                    (describe-variable variable source)
                    (should (eq value (buffer-local-value variable source))))
                  (with-current-buffer (help-buffer)
                    (let ((review (emacsvox-aural--feedback-copy
                                   (emacsvox-aural-source-substring (point-min) (point-max)))))
                      (should (string-search "Public explanation" review))
                      (when help-enable-variable-value-editing
                        (goto-char (point-min))
                        (search-forward "draft")
                        (should (eq private (cadr (get-text-property
                                                   (1- (point)) 'help-fns--edit-variable)))))
                      (when (eq kind 'title) (should (string-search " title" review)))
                      (when (memq kind '(global title)) (should (string-search "LocalSetting" review)))
                      (when (memq kind '(local standard))
                        (should (string-search "GlobalSetting" review)))
                      (should (string-search "draft" (buffer-string)))
                      (if (memq kind '(inactive public hidden))
                          (should (string-search "draft" review))
                        (should-not (string-search "draft" review)))))))))
        (set-default variable original)
        (setplist variable properties)
        (when-let* ((help (get-buffer (help-buffer)))) (kill-buffer help))
        (when old (with-current-buffer old (rename-buffer "*Help*")))))))

(ert-deftest emacsvox-help-protects-character-details-in-masked-fields ()
  "Cursor reports and automatic Help reading can reveal a masked character."
  (require 'eww)
  (require 'wid-edit)
  (dolist (kind '(password widget plain))
    (dolist (cmd '(describe-char describe-text-properties what-cursor-position))
      (ert-info ((format "%s in %s" cmd kind))
        ;; Replacing an existing Help window can detach markers in the
        ;; saved layout.  Keep its original page out of the test.
        (emacsvox-test--help-pages
         (lambda ()
            (pcase kind
              ('password
               (eww-form-text '(input ((type . "password") (value . "Trial")))))
              ('widget
               (widget-create 'editable-field :secret ?* :value "Trial")
               (widget-setup))
              ('plain (insert "Trial")))
            (goto-char (point-min))
            (let ((emacsvox-speak-messages t) (emacsvox-last-message nil)
                  (help-window-select t)
                  notifications help)
              (cl-letf (((symbol-function 'tts-notify)
                         (lambda (text &rest _) (push text notifications)))
                        ((symbol-function 'emacsvox-speak-help)
                         (lambda () (setq help t)))
                        ((symbol-function 'emacsvox-icon) #'ignore))
                (call-interactively cmd))
              (cond
               ((eq kind 'plain)
                (should (eq help (eq cmd 'describe-char)))
                (should-not (member "hidden password" notifications)))
               (t
                (should-not help)
                (should (= 1 (length notifications)))
                (should (string-prefix-p "hidden password" (car notifications)))
                (should-not (string-search "Char:" (car notifications))))))))))))

(ert-deftest emacsvox-help-visible-character-retains-codes-only-live ()
  "A visible letter has the same character report with and without a mark."
  (require 'emacsvox-test-speech)
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (dolist (cmd '(what-cursor-position details describe-char))
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (insert "aZebraQ")
        (overlay-put (make-overlay 2 7) 'secret t)
        (goto-char 2)
        (let* ((emacsvox-speak-messages t) (emacsvox-last-message nil)
               (help-window-select t)
               (out (emacsvox-test--command-output
                     (if (eq cmd 'details) 'what-cursor-position cmd)
                     (when (eq cmd 'details) '(4)))))
          (if (eq cmd 'describe-char)
              (emacsvox-test--check-live-only out "LATIN CAPITAL LETTER Z")
            (should (string-search "90" (car out)))
            (should-not (string-search "#x5a" emacsvox-last-message)))
          (unless (eq cmd 'what-cursor-position)
            (with-current-buffer (help-buffer)
              (goto-char (point-min))
              (search-forward "LATIN CAPITAL LETTER Z")
              (emacsvox-test--check-live-only
               (emacsvox-test--command-output #'emacsvox-speak-line)
               "LATIN CAPITAL LETTER Z"))))))))

(ert-deftest emacsvox-help-does-not-announce-a-folded-character ()
  "Character reports follow the active fold and keep the real cursor position."
  (dolist (kind '(folded inactive secret))
    (dolist (command '(what-cursor-position details describe-char))
      (save-window-excursion
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (insert "aZebraQ")
          (let ((overlay (make-overlay 2 7))
                (buffer-invisibility-spec (unless (eq kind 'inactive) '((fold . t))))
                (current-prefix-arg (and (eq command 'details) '(4)))
                (emacsvox-speak-messages t)
                (help-window-select t)
                notices help)
            (if (eq kind 'secret)
                (overlay-put overlay 'secret ?*)
              (overlay-put overlay 'invisible 'fold))
            (goto-char 2)
            (cl-letf (((symbol-function 'emacsvox-icon) #'ignore)
                      ((symbol-function 'tts-notify)
                       (lambda (text &rest _) (push text notices)))
                      ((symbol-function 'emacsvox-speak-help)
                       (lambda () (setq help t))))
              (call-interactively (if (eq command 'details) 'what-cursor-position command)))
            (if (not (eq kind 'folded))
                (if (eq command 'describe-char) (should help)
                  (should-not (member "Hidden text, point 2, column 1" notices)))
              (let ((label "Hidden text"))
                (should-not help)
                (should (equal notices
                               (list (if (eq command 'describe-char) label
                                       (concat label ", point 2, column 1")))))))))))))

(provide 'emacsvox-help-tests)
;;; emacsvox-help-tests.el ends here

;;; emacsvox-completion-tests.el --- Completion advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and native-registration coverage for migrated completion advice.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'dabbrev)
(require 'hippie-exp)
(require 'pcomplete)
(require 'emacsvox-advice)
(require 'emacsvox-test-speech)

(defvar tts-default-voice)

(defconst emacsvox-test--completion-after-targets
  '(next-history-element previous-history-element
    next-line-or-history-element previous-line-or-history-element
    previous-matching-history-element next-matching-history-element
    minibuffer-next-completion minibuffer-previous-completion
    minibuffer-next-line-completion minibuffer-previous-line-completion
    next-line-completion previous-line-completion
    next-completion previous-completion)
  "Completion navigation commands using generated native after advice.")

(defconst emacsvox-test--completion-around-targets
  '(hippie-expand complete dabbrev-expand dabbrev-completion
    minibuffer-complete-word minibuffer-complete
    minibuffer-complete-history minibuffer-complete-defaults
    crm-complete-word crm-complete crm-complete-and-exit
    crm-minibuffer-complete crm-minibuffer-complete-and-exit
    lisp-complete-symbol complete-symbol widget-complete)
  "Completion commands using generated native around advice.")

(defconst emacsvox-test--completion-direct-advice
  '((pcomplete-show-completions :around
     emacsvox--advice-pcomplete-show-completions-around)
    (pcomplete :around emacsvox--advice-pcomplete-around)
    (completion-at-point :around
     emacsvox--advice-completion-at-point-around)
    (minibuffer-choose-completion :around
     emacsvox--advice-minibuffer-choose-completion-around)
    (minibuffer-choose-completion-or-exit :around
     emacsvox--advice-minibuffer-choose-completion-or-exit-around)
    (choose-completion-string :around emacsvox--advice-choose-completion-string-around)
    (switch-to-completions :after
     emacsvox--advice-switch-to-completions-after)
    (choose-completion :around emacsvox--advice-choose-completion-around)
    (tmm-goto-completions :after
     emacsvox--advice-tmm-goto-completions-after)
    (tmm-menubar :before emacsvox--advice-tmm-menubar-before)
    (tmm-shortcut :after emacsvox--advice-tmm-shortcut-after)
    (semantic-complete-symbol :around
     emacsvox--advice-semantic-complete-symbol-around))
  "Completion commands migrated to directly registered native advice.")

(defun emacsvox-completion-test--in-isolation (adapter check)
  "Run CHECK with ADAPTER before any other reader can load its helpers."
  (let* ((emacs (expand-file-name invocation-name invocation-directory))
         (lisp (file-name-directory (locate-library "emacsvox-preamble")))
         (form
          `(progn
             (setq load-prefer-newer ,load-prefer-newer)
             (require 'ert)
             (require 'emacsvox-preamble)
             (require ',adapter)
             ,check
             (dolist (feature '(emacsvox-advice emacsvox-advice-input
                                emacsvox-advice-editing emacsvox-advice-messages
                                emacsvox-advice-completion))
               (unless (eq feature ',adapter) (should-not (featurep feature)))))))
    (with-temp-buffer
      (unless (equal 0 (call-process emacs nil t nil "-Q" "--batch" "-L" lisp
                                     "--eval" (prin1-to-string form)))
        (ert-fail (format "%s in isolation: %s" adapter (buffer-string)))))))

(ert-deftest emacsvox-completion-protects-choices-before-input-advice ()
  "Keep an early choice out of records, even before the command hooks load."
  (pcase-dolist
      (`(,adapter ,read-choice)
       '((emacsvox-icomplete (emacsvox-icomplete--choice name nil))
         (emacsvox-vertico (emacsvox-vertico--protect-choice name))
         (emacsvox-ivy (progn (emacsvox-ivy--protect-input)
                              (emacsvox-ivy--protect-choice name)))
         (emacsvox-ido (progn
                         (setq-local ido-cur-item 'list)
                         (emacsvox-ido--protect-match (propertize name 'secret t) name)
                         name))))
    (emacsvox-completion-test--in-isolation
     adapter
     `(with-current-buffer (window-buffer (minibuffer-window))
        (insert (propertize "alpha" 'secret t))
        (let* ((name (copy-sequence "alpha"))
               (choice ,read-choice))
          (should (equal "alpha" choice))
          (should (equal "hidden password" (emacsvox-aural--feedback-copy choice))))))))

(ert-deftest emacsvox-completion-checks-insertions-before-editing-advice ()
  "Check Corfu results and retain marks on copied text without editing commands."
  (emacsvox-completion-test--in-isolation
   'emacsvox-corfu
   '(with-temp-buffer
      (insert "apple")
      (let ((bounds (list (point-min-marker) (point-max-marker))))
        (should (emacsvox-corfu--readable-result-p bounds))
        (put-text-property (point-min) (point-max) 'invisible t)
        (should-not (emacsvox-corfu--readable-result-p bounds)))))
  (pcase-dolist
      (`(,adapter ,copy-text)
       '((emacsvox-filtertext
          (cl-letf (((symbol-function 'emacsvox-speak-mode-line) #'ignore))
            (emacsvox-filtertext (point-min) (point-max))
            (buffer-string)))
         (emacsvox-advice-completion (emacsvox-advice-completion--abbreviation "apple"))))
    (emacsvox-completion-test--in-isolation
     adapter
     `(with-temp-buffer
        (insert (propertize "ap" 'personality 'voice-bolden) "ple")
        (overlay-put (make-overlay 3 6) 'secret t)
        (let ((text ,copy-text))
          (should (equal "apple" text))
          (should (eq 'voice-bolden (get-text-property 0 'personality text)))
          (should (equal "ap hidden password" (emacsvox-aural--describe-passwords text))))))))

(ert-deftest emacsvox-completion-advice-is-directly-registered ()
  "Migrated completion advice uses native advice directly."
  (dolist (target emacsvox-test--completion-after-targets)
    (let ((function (intern (format "emacsvox--advice-%s-after" target))))
      (should (fboundp function))
      (should (advice-member-p function target))))
  (dolist (target emacsvox-test--completion-around-targets)
    (let ((function (intern (format "emacsvox--advice-%s-around" target))))
      (should (fboundp function))
      (should (advice-member-p function target))))
  (dolist (entry emacsvox-test--completion-direct-advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-completion-at-point-calls-original-once ()
  "Interactive completion calls once, preserves its result, then speaks."
  (with-temp-buffer
    (insert "prefix foo")
    (let ((ems--interactive-fn-name 'completion-at-point)
          (calls 0)
          events)
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (lambda (text &rest options)
                   (push (list text
                               (mapcar #'emacsvox-aural-compatibility-action-value
                                       (plist-get options :compatibility-actions)))
                         events))))
        (should
         (eq
          (emacsvox--advice-completion-at-point-around
           (lambda (&rest arguments)
             (cl-incf calls)
             (push (list 'original arguments) events)
             (insert "bar")
             'completion-result)
           'argument)
          'completion-result)))
      (should (= calls 1))
      (should
       (equal
        (nreverse events)
        '((original (argument))
          ("foobar" (complete))))))))

(ert-deftest emacsvox-pcomplete-preserves-region-feedback ()
  "Interactive PComplete speaks the completed region after one call."
  (with-temp-buffer
    (insert "prefix foo")
    (let ((ems--interactive-fn-name 'pcomplete)
          (calls 0)
          events)
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (lambda (text &rest options)
                   (push (list text
                               (mapcar #'emacsvox-aural-compatibility-action-value
                                       (plist-get options :compatibility-actions)))
                         events))))
        (should
         (eq
          (emacsvox--advice-pcomplete-around
           (lambda (&rest _)
             (cl-incf calls)
             (push 'original events)
             (insert "bar")
             'pcomplete-result))
          'pcomplete-result)))
      (should (= calls 1))
      (should
       (equal
        (nreverse events)
        '(original ("foobar" (complete))))))))

(ert-deftest emacsvox-completion-advice-is-quiet-programmatically ()
  "Programmatic completion calls once without speech feedback."
  (let ((ems--interactive-fn-name nil)
        (calls 0)
        feedback)
    (cl-letf (((symbol-function 'tts-speak)
               (lambda (&rest _) (setq feedback t)))
              ((symbol-function 'emacsvox-aural-submit)
               (lambda (&rest _) (setq feedback t)))
              ((symbol-function 'emacsvox-aural-submit-actions)
               (lambda (&rest _) (setq feedback t)))
              ((symbol-function 'emacsvox-icon)
               (lambda (&rest _) (setq feedback t))))
      (should
       (eq
        (emacsvox--advice-minibuffer-choose-completion-around
         (lambda (&rest _)
           (cl-incf calls)
           'completion-result))
        'completion-result)))
    (should (= calls 1))
    (should-not feedback)))

(ert-deftest emacsvox-minibuffer-history-advice-preserves-feedback ()
  "History navigation emits its selection icon and inserted contents."
  (let ((ems--interactive-fn-name 'next-history-element)
        events)
    (with-temp-buffer
      (insert "history entry")
      (cl-letf (((symbol-function 'emacsvox-icon)
                 (lambda (icon) (push (list 'icon icon) events)))
                ((symbol-function 'tts-speak)
                 (lambda (text) (push (list 'speak text) events))))
        (emacsvox--advice-next-history-element-after)))
    (should
     (equal
      (nreverse events)
      '((icon select-object) (speak "history entry"))))))

(ert-deftest emacsvox-completion-navigation-speaks-selection ()
  "Each movement submits one replaceable selection with its own cue."
  (dolist (case '((next-completion emacsvox--advice-next-completion-after select-object)
                  (minibuffer-next-completion
                   emacsvox--advice-minibuffer-next-completion-after item)
                  (tmm-goto-completions emacsvox--advice-tmm-goto-completions-after help)))
    (let ((ems--interactive-fn-name (car case)) events)
      (cl-letf (((symbol-function 'emacsvox-get-current-completion)
                 (lambda () "selected item"))
                ((symbol-function 'emacsvox-aural--submit-content)
                 (lambda (text actions)
                   (push (list text emacsvox-aural-submission-module
                               emacsvox-aural-submission-occasion
                               emacsvox-aural-submission-delivery-policy
                               emacsvox-aural-submission-facts
                               (mapcar #'emacsvox-aural-compatibility-action-value actions))
                         events)
                   nil)))
        (funcall (cadr case)))
      (should (equal events
                     (list (list "selected item" 'completion 'navigation 'replaceable
                                 '(:role candidate :states (selected) :events (focus-entered))
                                 (list (nth 2 case)))))))))

(ert-deftest emacsvox-switch-to-completions-preserves-unconditional-feedback ()
  "Switching to completions announces the selection for every call."
  (let (events)
    (cl-letf (((symbol-function 'emacsvox-get-current-completion)
               (lambda () "first completion"))
              ((symbol-function 'emacsvox-aural-submit)
               (lambda (text &rest args)
                 (push (cons text (mapcar #'emacsvox-aural-compatibility-action-value
                                          (plist-get args :compatibility-actions)))
                       events))))
      (emacsvox--advice-switch-to-completions-after))
    (should (equal events '(("first completion" select-object))))))

(ert-deftest emacsvox-hippie-expand-advice-calls-original-once ()
  "Interactive expansion calls once, preserves its result, then speaks."
  (with-temp-buffer
    (insert "foo")
    (let ((ems--interactive-fn-name 'hippie-expand)
          (calls 0)
          events)
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (lambda (text &rest args)
                   (push (cons text (mapcar #'emacsvox-aural-compatibility-action-value
                                            (plist-get args :compatibility-actions)))
                         events))))
        (should
         (eq
          (emacsvox--advice-hippie-expand-around
           (lambda (&rest arguments)
             (cl-incf calls)
             (push (list 'original arguments) events)
             (insert "bar")
             'hippie-result)
           1)
          'hippie-result)))
      (should (= calls 1))
      (should
       (equal
        (nreverse events)
        '((original (1)) ("foobar" complete)))))))

(ert-deftest emacsvox-hippie-expand-advice-is-quiet-programmatically ()
  "Programmatic expansion calls once without completion feedback."
  (let ((ems--interactive-fn-name nil)
        (calls 0)
        feedback)
    (cl-letf (((symbol-function 'emacsvox-aural-submit)
               (lambda (&rest _) (setq feedback t)))
              ((symbol-function 'emacsvox-icon)
               (lambda (&rest _) (setq feedback t)))
              ((symbol-function 'tts-speak)
               (lambda (&rest _) (setq feedback t))))
      (should
       (eq
        (emacsvox--advice-hippie-expand-around
         (lambda (&rest _)
           (cl-incf calls)
           'hippie-result))
        'hippie-result)))
    (should (= calls 1))
    (should-not feedback)))

(ert-deftest emacsvox-minibuffer-completion-speaks-inserted-text ()
  "Interactive minibuffer completion speaks inserted text after one call."
  (with-temp-buffer
    (insert "foo")
    (let ((ems--interactive-fn-name 'minibuffer-complete)
          (tts-punctuation-mode 'all)
          (calls 0)
          events)
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (lambda (text &rest _) (push (list 'speak text) events))))
        (should
         (eq
          (emacsvox--advice-minibuffer-complete-around
           (lambda (&rest _)
             (cl-incf calls)
             (push 'original events)
             (insert "bar")
             'minibuffer-result))
          'minibuffer-result)))
      (should (= calls 1))
      (should
       (equal
        (nreverse events)
        '(original
          (speak "bar")))))))

(ert-deftest emacsvox-minibuffer-completion-preserves-fallback-feedback ()
  "Completion without inserted text speaks the available completions."
  (with-temp-buffer
    (insert "foo")
    (let ((ems--interactive-fn-name 'minibuffer-complete)
          events)
      (cl-letf (((symbol-function 'emacsvox-speak-completions-if-available)
                 (lambda () (push 'speak-completions events))))
        (emacsvox--advice-minibuffer-complete-around
         (lambda (&rest _) 'minibuffer-result)))
      (should (equal events '(speak-completions))))))

(ert-deftest emacsvox-symbol-completion-preserves-unconditional-feedback ()
  "Symbol completion speaks inserted text even when called programmatically."
  (with-temp-buffer
    (insert "foo")
    (let ((ems--interactive-fn-name nil)
          (tts-punctuation-mode 'all)
          (calls 0)
          events)
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (lambda (text &rest _) (push (list 'speak text) events))))
        (should
         (eq
          (emacsvox--advice-complete-symbol-around
           (lambda (&rest _)
             (cl-incf calls)
             (push 'original events)
             (insert "bar")
             'symbol-result))
          'symbol-result)))
      (should (= calls 1))
      (should
       (equal
        (nreverse events)
        '(original (speak "foobar")))))))

(ert-deftest emacsvox-semantic-completion-calls-original-once ()
  "Semantic completion clears stale results, calls once, and speaks new text."
  (with-temp-buffer
    (insert "foo")
    (let ((tts-stop-immediately nil)
          (calls 0)
          events)
      (cl-letf (((symbol-function 'emacsvox-kill-buffer-carefully)
                 (lambda (buffer)
                   (push (list 'kill-buffer buffer) events)))
                ((symbol-function 'tts--speak)
                 (lambda (text) (push (list 'speak text) events)))
                ((symbol-function 'emacsvox-speak-completions-if-available)
                 (lambda () (push 'speak-completions events))))
        (should
         (eq
          (emacsvox--advice-semantic-complete-symbol-around
           (lambda (&rest arguments)
             (cl-incf calls)
             (push
              (list 'original arguments tts-stop-immediately)
              events)
             (delete-region (point-min) (point))
             (insert "foobar")
             'semantic-result)
           'argument)
          'semantic-result)))
      (should (= calls 1))
      (should
       (equal
        (nreverse events)
        '((kill-buffer "*Completions*")
          (original (argument) t)
          (speak "foobar"))))
      (should-not tts-stop-immediately))))

(ert-deftest emacsvox-dabbrev-error-protects-middle-of-word ()
  "Read a visible abbreviation and keep its marked middle out of the repeat."
  (dolist (cmd '(dabbrev-expand dabbrev-completion))
    (dolist (kind '(plain secret overlay fold))
      (ert-info ((format "%s %s" cmd kind))
        (with-temp-buffer
          (let ((dabbrev-check-all-buffers nil) (dabbrev-check-other-buffers nil)
                (completion-in-region-function #'completion--in-region)
                (completion-auto-help nil) (completion-cycle-threshold nil)
                (minibuffer-message-timeout 0) (emacsvox-speak-messages nil)
                (emacsvox-last-message nil) (this-command cmd) last-command
                (word "xyMangoZed") failure spoken)
            (insert "Try " word)
            (save-excursion (insert ")"))
            (pcase kind
              ('secret (put-text-property 7 12 'secret t))
              ('overlay (overlay-put (make-overlay 7 12) 'secret t))
              ('fold (overlay-put (make-overlay 7 12) 'invisible t)))
            (should-not (emacsvox-aural--protected-input-p))
            (condition-case err
                (should-not (call-interactively cmd))
              (user-error (setq failure err)))
            (should (equal (buffer-string) "Try xyMangoZed)"))
            ;; Some providers display “No match” without quoting the word.
            (if (not failure)
                (should (eq cmd 'dabbrev-completion))
              (should (string-search word (error-message-string failure)))
              (cl-letf (((symbol-function 'emacsvox-aural-submit)
                         (lambda (text &rest args)
                           (setq spoken (list text (plist-get args :facts))))))
                (emacsvox-error-handler failure nil cmd))
              (should (equal (cadr spoken) '(:events (operation-failed))))
              (should (equal (emacsvox-aural--replay-copy (car spoken)) emacsvox-last-message))
              (should (string-search word (car spoken)))
              (dolist (part '("No dynamic expansion" "xy" "Zed"))
                (should (string-search part emacsvox-last-message)))
              (should (eq (and (string-search "Mango" emacsvox-last-message) t)
                          (not (memq kind '(secret overlay))))))))))))

(ert-deftest emacsvox-expansion-protects-typed-prefix-through-restoration ()
  "Cycling and restoring the word must preserve privacy and the actual edit."
  (dolist (cmd '(dabbrev-expand hippie-expand))
    (dolist (kind '(secret overlay password))
      (dolist (prefix '("xyMangoZed" "xymangozed" "XYMANGOZED"))
        (ert-info ((format "%s %s %s" cmd kind prefix))
          (with-temp-buffer
            (let* ((dabbrev-check-all-buffers nil) (dabbrev-check-other-buffers nil)
                   (dabbrev-case-replace t) (dabbrev-case-fold-search t)
                   (dabbrev-upcase-means-case-search nil)
                   (hippie-expand-try-functions-list '(try-expand-dabbrev))
                   (case-fold-search t) (case-replace t)
                   (emacsvox-speak-messages nil) (emacsvox-use-icons nil)
                   (this-command cmd) last-command output
                   (start (progn (insert "xyMangoZedOne xyMangoZedTwo (") (point)))
                   (beg (+ start 2)) (end (+ beg 5)))
              (insert prefix)
              (save-excursion (insert ")"))
              (pcase kind
                ('overlay (overlay-put (make-overlay beg end) 'secret t))
                ('secret (put-text-property beg end 'secret t))
                ('password (put-text-property beg end 'emacsvox-aural--password-source t)))
              (cl-letf (((symbol-function 'emacsvox-aural-submit)
                         (lambda (text &rest _) (push text output))))
                (dolist (suffix '("Two" "One" ""))
                  (setq output nil)
                  (if (and (eq cmd 'dabbrev-expand) (equal suffix ""))
                      (should-error (call-interactively cmd) :type 'user-error)
                    (call-interactively cmd))
                  (setq last-command cmd)
                  (should (looking-at-p ")"))
                  (should (equal (downcase (buffer-substring-no-properties start (point)))
                                 (concat "xymangozed" (downcase suffix))))
                  (let ((review (emacsvox-aural--feedback-copy
                                 (emacsvox-aural-source-substring start (point)))))
                    (should-not (string-match-p "Mango" review))
                    (should (string-prefix-p "xy" review t))
                    (should (string-suffix-p (concat "Zed" suffix) review t)))
                  (dolist (text output)
                    (should-not (string-match-p "Mango" (emacsvox-aural--feedback-copy text))))
                  (when (and (equal prefix "xyMangoZed") (not (equal suffix "")))
                    (should (string-match-p "Mango" (car output)))
                    (should (string-match-p suffix (format "%S" output)))))))))))))

(ert-deftest emacsvox-dabbrev-source-name-keeps-title-protection ()
  "The match can be public even if its source buffer has a private name."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-speak)
  (dolist (private '(nil t))
    (save-window-excursion
      (with-temp-buffer
        (rename-buffer "ExpansionSource notes" t)
        (insert "xyMangoExample")
        (when private
          (setq-local header-line-format (propertize "ExpansionSource" 'secret t)))
        (let ((name (buffer-name)))
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (insert "xyMango")
            (let* ((dabbrev-search-these-buffers-only (list name))
                   (emacsvox-speak-messages t) (emacsvox-last-message nil)
                   (this-command 'dabbrev-expand) last-command
                   (start (with-current-buffer (messages-buffer) (point-max)))
                   spoken)
              (cl-letf (((symbol-function 'emacsvox-aural-submit)
                         (lambda (text &rest _) (push text spoken))))
                (call-interactively this-command))
              (should (equal (buffer-string) "xyMangoExample"))
              (should (member "xyMangoExample" spoken))
              (should (string-search "ExpansionSource" (mapconcat #'identity spoken)))
              (dolist (report
                       (list emacsvox-last-message
                             (mapconcat #'emacsvox-aural--feedback-copy spoken)
                             (with-current-buffer (messages-buffer)
                               (emacsvox-aural--feedback-copy
                                (emacsvox-aural-source-substring start (point-max))))))
                (should (string-search "Expansion found" report))
                (should (string-search "notes" report))
                (should (eq (and (string-search "ExpansionSource" report) t)
                            (not private)))))))))))

(ert-deftest emacsvox-expansion-protects-the-source-word ()
  "An ordinary prefix can match a word with a protected middle elsewhere."
  (dolist (cmd '(dabbrev-expand hippie-expand dabbrev-completion))
    (dolist (kind '(backward forward other))
      (dolist (prefix '("xyMango" "xymango"))
        (ert-info ((format "%s %s %s" cmd kind prefix))
          (with-temp-buffer
            (rename-buffer "Expansion destination" t)
            (let* ((dest (current-buffer)) (this-command cmd) last-command
                   (dabbrev-check-other-buffers nil) (dabbrev-check-all-buffers nil)
                   (dabbrev-case-replace (equal prefix (downcase prefix)))
                   (dabbrev-case-fold-search t)
                   (dabbrev-upcase-means-case-search nil)
                   (case-fold-search t) (case-replace t)
                   (hippie-expand-try-functions-list
                    (if (eq kind 'other) '(try-expand-dabbrev-all-buffers) '(try-expand-dabbrev)))
                   (completion-in-region-function #'completion--in-region)
                   (completion-auto-help nil) (completion-cycle-threshold nil)
                   (completion-styles '(basic)) (completion-ignore-case nil)
                   (emacsvox-use-icons nil) (emacsvox-speak-messages nil)
                   (current-prefix-arg (and (eq cmd 'dabbrev-completion) (eq kind 'other) '(4)))
                   spoken)
              (with-temp-buffer
                (rename-buffer "Expansion example" t)
                (let* ((other (current-buffer))
                       (dabbrev-search-these-buffers-only (and (eq kind 'other) (list other)))
                       (hippie-expand-only-buffers (list (regexp-quote (buffer-name other)))))
                  (with-current-buffer dest
                    (when (eq kind 'forward) (insert prefix))
                    (with-current-buffer (if (eq kind 'other) other dest)
                      (let ((pos (point)))
                        (insert " xyMangoPrivateEnd ")
                        (overlay-put (make-overlay (+ pos 8) (+ pos 15)) 'secret t)))
                    (if (eq kind 'forward)
                        (goto-char (+ (point-min) (length prefix)))
                      (insert prefix))
                    (let ((start (- (point) (length prefix))))
                      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                                 (lambda (text &rest _) (push text spoken))))
                        (call-interactively cmd))
                      (should (equal (downcase (buffer-substring-no-properties start (point)))
                                     "xymangoprivateend"))
                      (should spoken)
                      (dolist (text (list (car spoken)
                                          (emacsvox-aural-source-substring start (point))))
                        (should (string-match-p "xyMango" text))
                        (should (string-match-p "End" text))
                        (should (string-match-p "Private" text))
                        (should-not (string-match-p "Private" (emacsvox-aural--feedback-copy text)))))))))))))))

(ert-deftest emacsvox-expansion-uses-the-visible-result ()
  "Automatic expansion and review follow folds that remain at the destination."
  (dolist (cmd '(dabbrev-expand dabbrev-completion hippie-expand))
    (dolist (where '(input match mixed))
      (ert-info ((format "%s %s" cmd where))
        (with-temp-buffer
          (let* ((dabbrev-check-all-buffers nil) (dabbrev-check-other-buffers nil)
                 (dabbrev-case-replace nil) (dabbrev-case-fold-search t)
                 (dabbrev-upcase-means-case-search nil) (case-fold-search t)
                 (hippie-expand-try-functions-list '(try-expand-dabbrev))
                 (completion-in-region-function #'completion--in-region)
                 (completion-styles '(basic)) (completion-ignore-case t)
                 (case-replace nil) (emacsvox-speak-messages nil) (emacsvox-use-icons nil)
                 (this-command cmd) last-command output
                 (start (progn (insert "xyMangoZedEnd (") (point)))
                 (beg (+ (if (eq where 'match) (point-min) start) 2)))
            (insert (pcase where ('input "xyMangoZed") ('mixed "XYMANGOZED") (_ "xy")))
            (overlay-put (make-overlay beg (+ beg 5)) 'invisible t)
            (cl-letf (((symbol-function 'emacsvox-aural-submit)
                       (lambda (text &rest _)
                         (push (emacsvox-aural--feedback-copy text) output))))
              (call-interactively cmd))
            (should (equal (downcase (buffer-substring-no-properties start (point)))
                           "xymangozedend"))
            (let ((expected (if (invisible-p (+ start 2))
                                "xyzedend" "xymangozedend")))
              (should (equal (mapcar #'downcase output) (list expected)))
              (should (equal (downcase (emacsvox-aural--feedback-copy
                                        (emacsvox-aural-source-substring start (point))))
                             expected)))))))))

(ert-deftest emacsvox-dabbrev-keeps-other-masking-checks-active ()
  "Read a visible expansion with a two-argument field check installed.
Let that check detect a concealed field even under a temporary prefix."
  (with-temp-buffer
    (let* ((dabbrev-check-all-buffers nil) (dabbrev-check-other-buffers nil)
           (emacsvox-speak-messages nil) last-command
           (concealed nil)
           (check (lambda (position &optional _end) (eq position concealed))))
      (insert "pineapple\npin")
      (overlay-put (make-overlay 1 10) 'invisible t)
      (unwind-protect
          (progn
            (advice-add 'emacsvox-aural--password-at-p :after-until check)
            (let ((wire (car (emacsvox-test--command-output 'dabbrev-expand))))
              (should (equal "pineapple" (buffer-substring-no-properties 11 (point))))
              (should (string-search "q {pineapple " wire)))
            (put-text-property 11 (point) 'emacsvox-aural--password-source
                               'completion-prefix)
            (should-not (emacsvox-aural--masked-completion-p 11 (point) t))
            (setq concealed 11)
            (should (emacsvox-aural--masked-completion-p 11 (point) t))
            (setq concealed (1- (point)))
            (should (emacsvox-aural--masked-input-p 'confirmed)))
        (advice-remove 'emacsvox-aural--password-at-p check)))))

(ert-deftest emacsvox-dabbrev-queues-the-visible-word-next-to-a-fold ()
  "A collapsed source or the next hidden newline cannot silence the new word."
  (dolist (where '(source neighbour private typed ending still-folded))
    (ert-info ((format "%s" where))
      (with-temp-buffer
        (let ((dabbrev-check-all-buffers nil) (dabbrev-check-other-buffers nil)
              (emacsvox-speak-messages nil) last-command)
          (insert "pineapple\npin")
          (save-excursion (insert "\nbody"))
          (when (memq where '(source private))
            (overlay-put (make-overlay 1 10) 'invisible t))
          (when (eq where 'private)
            (overlay-put (make-overlay 4 7) 'secret ?*))
          (when (eq where 'ending)
            (put-text-property 7 10 'secret t))
          (when (eq where 'typed)
            (put-text-property 11 14 'secret t))
          (unless (eq where 'source)
            (overlay-put (make-overlay (if (eq where 'still-folded) 11 (point))
                                       (point-max)) 'invisible t))
          (pcase-let ((`(,wire ,plans ,history ,diagnostics)
                       (emacsvox-test--command-output 'dabbrev-expand)))
            (should (equal (buffer-substring-no-properties 11 (point)) "pineapple"))
            (if (eq where 'still-folded)
                (should-not plans)
              (should (= (length plans) 1))
              (should (eq 'dabbrev (plist-get (emacsvox-aural-concrete-plan-context
                                               (car plans)) :module)))
              (should (memq 'completion-input-updated
                            (plist-get (emacsvox-aural-concrete-plan-facts
                                        (car plans)) :events)))
              (should (string-search "q {pineapple " wire))
              (should (string-search (pcase where
                                       ('private "pin hidden password ple")
                                       ('ending "pineap hidden password")
                                       ('typed "hidden password eapple")
                                       (_ "pineapple"))
                                     history)))
            (when (memq where '(still-folded private typed ending))
              (dolist (text (list history diagnostics))
                (should-not (string-search "pineapple" text))))))))))

(ert-deftest emacsvox-expansion-protection-follows-case-changes-in-length ()
  "A lengthening letter before a private suffix must not expose its end."
  (dolist (cmd '(dabbrev-expand dabbrev-completion))
    (with-temp-buffer
      (insert "xyß" (propertize "Mango" 'secret t) " ")
      (let ((start (point)) (this-command cmd) last-command
            (dabbrev-check-other-buffers nil) (dabbrev-check-all-buffers nil)
            (case-fold-search t) (case-replace t)
            (dabbrev-case-replace t) (dabbrev-case-fold-search t)
            (dabbrev-upcase-means-case-search nil)
            (completion-in-region-function #'completion--in-region)
            (completion-styles '(basic)) (completion-ignore-case t)
            (emacsvox-use-icons nil) (emacsvox-speak-messages nil))
        (insert "XY")
        (save-excursion (insert ") tail"))
        (cl-letf (((symbol-function 'emacsvox-aural-submit) #'ignore))
          (call-interactively cmd))
        (should (equal (buffer-substring-no-properties start (point-max)) "XYSSMANGO) tail"))
        (should (equal (emacsvox-aural--feedback-copy
                        (emacsvox-aural-source-substring start (point-max)))
                       "XYSS hidden password) tail"))))))

(ert-deftest emacsvox-dabbrev-protects-the-word-after-a-space ()
  "Expanding after Space copies the next word without running a new search."
  (pcase-dolist (`(,separator ,property ,other)
                 '((" " secret nil) (", " invisible t) (" \n\t " secret t)))
    (ert-info ((format "%S %s" separator property))
      (with-temp-buffer
        (rename-buffer "Following word" t)
        (let ((example (current-buffer)))
          (with-temp-buffer
            (let* ((source (if other example (current-buffer)))
                   (dabbrev-search-these-buffers-only (list source))
                   (dabbrev-check-other-buffers other) (dabbrev-check-all-buffers other)
                   (dabbrev-eliminate-newlines t) (dabbrev-case-replace nil)
                   (this-command 'dabbrev-expand) last-command
                   (emacsvox-speak-messages nil) (emacsvox-use-icons nil)
                   (last-command-event 32) spoken)
              (with-current-buffer source
                (insert "xyMango" separator "One")
                (let ((beg (point)))
                  (insert "Private")
                  (overlay-put (make-overlay beg (point)) property t))
                (insert "End\n"))
              (let ((start (point))
                    (prefix (if (equal separator ", ") "xyMango, " "xyMango ")))
                (insert "xy")
                (cl-letf (((symbol-function 'emacsvox-aural-submit)
                           (lambda (text &rest _)
                             (push (emacsvox-aural--feedback-copy text) spoken))))
                  (call-interactively this-command)
                  (setq last-command this-command this-command 'self-insert-command)
                  (call-interactively this-command)
                  (setq last-command this-command this-command 'dabbrev-expand spoken nil)
                  (call-interactively this-command))
                (should (equal (buffer-substring-no-properties start (point))
                               (concat prefix "OnePrivateEnd")))
                (should (= (length spoken) 1))
                (should (string-match-p "One.*End" (car spoken)))
                (should (eq (and (string-search "Private" (car spoken)) t)
                            (eq property 'invisible)))
                (should (equal (emacsvox-aural--feedback-copy
                                (emacsvox-aural-source-substring start (point)))
                               (concat prefix (if (eq property 'secret)
                                                  "One hidden password End"
                                                "OnePrivateEnd"))))))))))))

(ert-deftest emacsvox-dabbrev-reports-the-case-actually-inserted ()
  "Dabbrev can remember a lowercase match and put more letters in the buffer."
  (pcase-dolist (`(,prefix ,match ,expected)
                 '(("XY" "xyMango" "XYMANGO")
                   ("Xy" "xymango" "Xymango")
                   ("XY" "xyßend" "XYSSEND")))
    (with-temp-buffer
      (let* ((dabbrev-check-all-buffers nil) (dabbrev-check-other-buffers nil)
             (case-fold-search t) (case-replace t) (dabbrev-case-replace t)
             (dabbrev-case-fold-search t) (dabbrev-upcase-means-case-search nil)
             (emacsvox-speak-messages nil) (this-command 'dabbrev-expand)
             (last-command nil) spoken)
        (insert match " (" prefix)
        (save-excursion (insert ") tail"))
        (cl-letf (((symbol-function 'emacsvox-aural-submit)
                   (lambda (text &rest args)
                     (push (list text (plist-get args :module) (plist-get args :facts))
                           spoken))))
          (call-interactively this-command))
        (should (equal (buffer-string) (concat match " (" expected ") tail")))
        (should (equal spoken
                       (list (list expected 'dabbrev
                                   '(:role candidate :events (completion-input-updated))))))))))

(ert-deftest emacsvox-dabbrev-ignores-an-edit-superseded-before-return ()
  "An extension can change point or the result before Dabbrev returns."
  (dolist (kind '(movement edit newer))
    (with-temp-buffer
      (insert "xyMango (xyM")
      (let ((this-command 'dabbrev-expand) last-command
            (dabbrev-check-all-buffers nil) (dabbrev-check-other-buffers nil)
            (emacsvox-aural--submission-sequence 0) spoken
            (hook (lambda (&rest _)
                    (pcase kind
                      ('movement (goto-char (point-min)))
                      ('edit (delete-char -1) (insert "s"))
                      ('newer (cl-incf emacsvox-aural--submission-sequence))))))
        (unwind-protect
            (progn
              (advice-add 'dabbrev--substitute-expansion :after hook)
              (cl-letf (((symbol-function 'emacsvox-aural-submit)
                         (lambda (text &rest _) (push text spoken))))
                (call-interactively this-command)))
          (advice-remove 'dabbrev--substitute-expansion hook))
        (should (equal (buffer-string)
                       (if (eq kind 'edit) "xyMango (xyMangs" "xyMango (xyMango")))
        (should-not spoken)))))

(ert-deftest emacsvox-dabbrev-expansion-survives-other-buffer-output ()
  "Pending output can expand an unrelated value before the command speaks."
  (dolist (kind '(other-buffer edit moved hidden newer))
    (with-temp-buffer
      (insert "MangoSample Mango")
      (when (eq kind 'hidden)
        (overlay-put (make-overlay (point-min) (point-max) nil nil t) 'invisible t))
      (let ((dabbrev-check-all-buffers nil) (dabbrev-check-other-buffers nil)
            (dabbrev--last-expansion nil)
            (this-command 'dabbrev-expand) last-command
            (emacsvox-aural--submission-sequence 0)
            (emacsvox-speak-messages nil)
            (tts-punctuation-mode 'all)
            ran speech)
        (cl-letf (((symbol-function 'accept-process-output)
                   (lambda (&rest _)
                     (when (and (not ran) (equal dabbrev--last-expansion "MangoSample"))
                       (setq ran t)
                       (pcase kind
                         ('edit (save-excursion
                                  (delete-char -1) (insert "s")))
                         ('moved (goto-char (point-min)))
                         ('newer (cl-incf emacsvox-aural--submission-sequence))
                         ('other-buffer
                          (with-temp-buffer
                            (insert "OtherPrivate Other")
                            (overlay-put (make-overlay (point-min) (point-max) nil nil t)
                                         'invisible t)
                            (dabbrev-expand nil)))))))
                  ((symbol-function 'tts-speak)
                   (lambda (text) (push text speech)))
                  ((symbol-function 'emacsvox-aural-submit)
                   (lambda (text &rest options)
                     (push (list text ran (plist-get options :module)
                                 (plist-get options :facts))
                           speech))))
          (call-interactively #'dabbrev-expand))
        (unless (eq kind 'hidden) (should ran))
        (if (eq kind 'other-buffer)
            (progn
              (should (equal (buffer-string) "MangoSample MangoSample"))
              (should (equal dabbrev--last-expansion "OtherPrivate"))
              (should (equal speech '(("MangoSample" t dabbrev
                                       (:role candidate :events (completion-input-updated)))))))
          (should-not speech))))))

(ert-deftest emacsvox-semantic-completion-reads-the-replacement-only ()
  "A real Semantic completion never starts tracked reading after the edit."
  (require 'semantic)
  (require 'semantic/util)
  (dolist (tracking '(nil t))
    (dolist (tail '("" " unrelated text.\nAnother sentence."))
      (with-temp-buffer
        (emacs-lisp-mode)
        (insert "arg: Zeb" tail)
        (goto-char 9)
        (setq-local semantic-lex-syntax-table (syntax-table)
                    semantic--completion-cache
                    (list (current-buffer) 6 0 "Zeb" "Zebulon"))
        (let ((tts-quiet nil) (tts-punctuation-mode 'all)
              (emacsvox-speak-messages nil) events)
          (cl-letf (((symbol-function 'tts-tracked-playback-completion-p)
                     (lambda () tracking))
                    ((symbol-function 'tts-stop) #'ignore)
                    ((symbol-function 'tts--speak)
                     (lambda (text)
                       (push (list text emacsvox-aural-submission-module
                                   emacsvox-aural-submission-occasion)
                             events))))
            (call-interactively #'semantic-complete-symbol))
          (should (equal (buffer-string) (concat "arg: Zebulon" tail)))
          (should (= (point) 13))
          (should (equal events '(("Zebulon" semantic edit)))))))))

(ert-deftest emacsvox-hippie-expand-protects-lines-and-lists ()
  "Keep marks in an indented line or a complete expression in either direction."
  (dolist (method '(try-expand-line try-expand-list))
    (dolist (forward '(nil t))
      (dolist (kind '(secret invisible))
        (ert-info ((format "%s forward %s %s" method forward kind))
          (with-temp-buffer
            (let* ((this-command 'hippie-expand) last-command
                   (hippie-expand-try-functions-list (list method))
                   (case-replace nil) (emacsvox-speak-messages nil)
                   (listp (eq method 'try-expand-list))
                   (example (if listp "(xyMango (Private) End)" "xyMango Private End"))
                   start spoken)
              (when forward (insert "\n"))
              (insert "   " example "  \n")
              (save-excursion
                (let ((beg (search-backward "Private")))
                  (overlay-put (make-overlay beg (+ beg 7)) kind t)))
              (when forward (goto-char (point-min)))
              (setq start (point))
              (insert (if listp "(xy" "xy"))
              (cl-letf (((symbol-function 'emacsvox-aural-submit)
                         (lambda (text &rest _)
                           (push (emacsvox-aural--feedback-copy text) spoken))))
                (call-interactively this-command))
              (should (equal (buffer-substring-no-properties start (point)) example))
              (should (= 1 (length spoken)))
              (should (string-match-p "xyMango.*End" (car spoken)))
              (let ((review (emacsvox-aural--feedback-copy
                             (emacsvox-aural-source-substring start (point)))))
                (should (equal (car spoken) review))
                (if (eq kind 'invisible)
                    (should (equal review example))
                  (should (string-search "hidden password" review))
                  (should-not (string-search "Private" review)))))))))))

(ert-deftest emacsvox-hippie-expand-keeps-kill-ring-protection ()
  "Respect the matching kill without importing its display properties."
  (dolist (method '(try-expand-whole-kill try-expand-dabbrev-from-kill))
    (dolist (private '(nil t))
      (with-temp-buffer
        (let* ((word (eq method 'try-expand-dabbrev-from-kill))
               (example (if word "xyFirstMangoEnd" "xyFirst Mango End"))
               (prefix (if word "Example " ""))
               (copy (propertize (concat prefix example) 'face 'bold))
               (beg (string-search "Mango" copy))
               (kill-ring (list "No match" copy))
               (kill-ring-yank-pointer kill-ring)
               (this-command 'hippie-expand) last-command
               (hippie-expand-try-functions-list (list method))
               (case-replace nil) (emacsvox-speak-messages nil) spoken)
          (when private (put-text-property beg (+ beg 5) 'secret t copy))
          (insert "xy")
          (cl-letf (((symbol-function 'emacsvox-aural-submit)
                     (lambda (text &rest _)
                       (push (emacsvox-aural--feedback-copy text) spoken))))
            (call-interactively this-command))
          (should (equal (buffer-string) example))
          (should-not (text-property-not-all (point-min) (point-max) 'face nil))
          (should (eq (get-text-property beg 'face copy) 'bold))
          (should (= (length spoken) 1))
          (dolist (text (list (car spoken)
                              (emacsvox-aural--feedback-copy
                               (emacsvox-aural-source-substring (point-min) (point-max)))))
            (if private
                (progn
                  (should (string-match-p "xyFirst.*hidden password.*End" text))
                  (should-not (string-search "Mango" text)))
              (should (equal text example)))))))))

(ert-deftest emacsvox-completion-keeps-muting-from-either-source ()
  "A different explicit voice must not override a mute on reused letters."
  (dolist (muted '(prefix choice))
    (with-temp-buffer
      (setq-local voice-lock-mode t)
      (insert (propertize "tea" 'personality 'voice-lighten))
      (let* ((word (propertize "teapot" 'personality 'voice-animate))
             (completion-at-point-functions
              (list (lambda () (list 1 (point) (list word))))))
        (if (eq muted 'prefix)
            (put-text-property 2 3 'personality 'inaudible)
          (put-text-property 1 2 'personality '(voice-animate inaudible) word))
        (let ((out (emacsvox-test--command-output #'completion-at-point))
              (review (emacsvox-test--command-output #'emacsvox-speak-line)))
          (should (equal (buffer-string) "teapot"))
          (should (eq (get-text-property 1 'personality) 'voice-lighten))
          (should (emacsvox-aural-voice-inaudible-p (get-text-property 2 'personality)))
          (should (eq (get-text-property 3 'personality) 'voice-lighten))
          (should (eq (get-text-property 4 'personality) 'voice-animate))
          (dolist (wire (list (car out) (car review)))
            (should (string-search "pot" wire))
            (should-not (string-search "tea" wire))
            (should-not (string-search "q {e " wire))))))))

(ert-deftest emacsvox-completion-restores-the-completed-words-voice ()
  "Check insertion and review after completion strips text properties."
  (dolist (voice '(inaudible voice-animate))
    (with-temp-buffer
      (setq-local voice-lock-mode t)
      (insert (propertize "ap" 'personality 'voice-lighten))
      (let* ((word (concat "ap" (propertize "ricot" 'personality voice)))
             (completion-at-point-functions
              (list (lambda () (list 1 (point) (list word)))))
             (out (emacsvox-test--command-output #'completion-at-point))
             (review (emacsvox-test--command-output #'emacsvox-speak-line)))
        (should (equal (buffer-string) word))
        (should (eq (get-text-property 1 'personality) 'voice-lighten))
        (should (eq (get-text-property 5 'personality) voice))
        (dolist (wire (list (car out) (car review)))
          (should (string-search "ap" wire))
          (if (eq voice 'inaudible)
              (should-not (string-search "ricot" wire))
            (should (string-search "ricot" wire))))))))

(ert-deftest emacsvox-expansion-keeps-the-typed-voice-on-reused-letters ()
  "Retain deliberate voices and muting through replacement, cycling and undo."
  (require 'dabbrev)
  (require 'hippie-exp)
  (dolist (command '(dabbrev-expand hippie-expand completion-at-point complete-symbol))
    (dolist (voice '(inaudible voice-animate))
      (ert-info ((format "%s %s" command voice))
        (with-temp-buffer
          (setq-local voice-lock-mode t)
          (insert "pinwheel pineapple\npin")
          (let* ((start (line-beginning-position))
                 (dabbrev-check-other-buffers nil) (dabbrev-check-all-buffers nil)
                 (hippie-expand-try-functions-list '(try-expand-dabbrev))
                 (he-num -1) he-tried-table
                 (he-string-beg (make-marker)) (he-string-end (make-marker))
                 (completion-styles '(basic)) (completion-ignore-case t)
                 (completion-at-point-functions (list (lambda () (list start (point) '("PINEAPPLE")))))
                 (emacsvox-speak-messages nil) last-command)
            (put-text-property start (+ start 2) 'personality voice)
            (dolist (expected (pcase command
                                ('dabbrev-expand '("pineapple" "pinwheel"))
                                ('hippie-expand '("pineapple" "pinwheel" "pin"))
                                (_ '("PINEAPPLE"))))
              (let* ((undo (equal expected "pin"))
                     (out (emacsvox-test--command-output command (when undo '(4))))
                     (review (emacsvox-test--command-output #'emacsvox-speak-line)))
                (should (equal expected (buffer-substring-no-properties start (point))))
                (should (eq voice (get-text-property start 'personality)))
                (should-not (get-text-property (+ start 2) 'personality))
                (dolist (wire (list (car out) (car review)))
                  (if (eq voice 'inaudible)
                      (progn
                        (should-not (string-search expected wire))
                        (should (string-search (substring expected 2) wire)))
                    (should (string-search (substring expected 0 2) wire))))
                (setq last-command command)))))))))

(ert-deftest emacsvox-hippie-expand-refusal-beside-folds-and-marks ()
  "A failed search names no private text and is audible beside a fold."
  (dolist (kind '(fold mark password))
    (with-temp-buffer
      (insert "BluePear")
      (save-excursion (insert "\nBody"))
      (pcase kind
        ('fold (overlay-put (make-overlay (point) (point-max)) 'invisible t))
        ('mark (put-text-property (point-min) (point) 'secret t))
        ('password (put-text-property (point-min) (point) 'eww-form '(:type "password"))))
      (let ((hippie-expand-try-functions-list nil)
            (this-command 'hippie-expand) last-command
            (emacsvox-speak-messages nil) output)
        (cl-letf (((symbol-function 'ding) #'ignore)
                  ((symbol-function 'emacsvox-aural-submit)
                   (lambda (text &rest _) (push text output))))
          (call-interactively #'hippie-expand))
        (should (equal output (unless (eq kind 'password) '("No expansion found"))))
        (should (equal (buffer-string) "BluePear\nBody"))))))

(ert-deftest emacsvox-hippie-expand-reports-matches-restoration-and-undo ()
  "Use Hippie Expand's actual bounds and keep its failure and undo distinct."
  (require 'hippie-exp)
  (dolist (kind '(cycle undo missing hidden))
    (with-temp-buffer
      (let ((he-num -1) he-tried-table
            (he-string-beg (make-marker)) (he-string-end (make-marker))
            (hippie-expand-try-functions-list '(try-expand-dabbrev))
            (hippie-expand-verbose nil)
            (this-command 'hippie-expand) last-command events)
        (unless (eq kind 'missing) (insert "MangoSample MangoSimple\n"))
        (insert "Value (Mango")
        (save-excursion (insert ") tail"))
        (when (eq kind 'hidden)
          (overlay-put (make-overlay (line-beginning-position) (point-max)) 'invisible t))
        (cl-letf (((symbol-function 'ding) #'ignore)
                  ((symbol-function 'emacsvox-icon)
                   (lambda (icon) (push icon events)))
                  ((symbol-function 'tts-speak)
                   (lambda (text) (push text events)))
                  ((symbol-function 'emacsvox-aural-submit)
                   (lambda (text &rest options)
                     (push (list text (plist-get options :module)
                                 (plist-get (plist-get options :facts) :events)
                                 (mapcar #'emacsvox-aural-compatibility-action-value
                                         (plist-get options :compatibility-actions)))
                           events))))
          (dotimes (n (pcase kind ('cycle 3) ('undo 2) ('hidden 3) (_ 1)))
            (let ((current-prefix-arg (and (eq kind 'undo) (> n 0) '(4))))
              (call-interactively #'hippie-expand)
              (setq last-command this-command))))
        (should (equal (buffer-substring-no-properties (line-beginning-position) (point))
                       "Value (Mango"))
        (should
         (equal
          (nreverse events)
          (pcase kind
            ('cycle '(("MangoSimple" hippie-expand (completion-input-updated) (complete))
                      ("MangoSample" hippie-expand (completion-input-updated) (complete))
                      ("No further expansions, restored Mango" hippie-expand
                       (operation-failed) nil)))
            ('undo '(("MangoSimple" hippie-expand (completion-input-updated) (complete))
                     ("Expansion undone, Mango" hippie-expand (operation-completed) nil)))
            ('missing '(("No expansion found" hippie-expand (operation-failed) nil)))
            ('hidden nil))))))))

(defun emacsvox-completion-test--expand (cmd input choices)
  "Complete INPUT using CMD and CHOICES, then review the resulting line.
Return the inserted text and both queued utterances."
  (with-temp-buffer
    (let* ((tts-speaker-process (make-pipe-process :name "completion" :noquery t))
           (tts-notify-process nil) (tts-program "log-null") (tts-quiet nil)
           (emacsvox-speak-messages nil) (emacsvox-use-icons nil)
           (emacsvox-aural-presentation-history nil)
           (completion-in-region-function #'completion--in-region)
           (completion-auto-help nil) (completion-cycle-threshold nil)
           (completion-styles '(basic)) (completion-ignore-case t)
           (minibuffer-message-timeout 0) (minibuffer-allow-text-properties nil)
           (this-command cmd) last-command (calls 0)
           (queue (symbol-function 'tts--protocol-queue-text)) packets
           (start (progn (insert "Try (") (point))))
      (unwind-protect
          (cl-letf (((symbol-function 'tts-voice-reset-code) (lambda () ""))
                    ((symbol-function 'process-send-string) #'ignore)
                    ((symbol-function 'tts--protocol-queue-text)
                     (lambda (text) (push text packets) (funcall queue text))))
            (insert input)
            (save-excursion (insert ")"))
            (setq-local completion-at-point-functions
                        (list (lambda () (cl-incf calls) (list start (point) choices))))
            (call-interactively cmd)
            (emacsvox-aural-flush-pending-deliveries tts-speaker-process)
            (should (= calls 1))
            (should (looking-at-p ")"))
            (let ((actual (buffer-substring-no-properties start (point)))
                  (spoken (apply #'concat (nreverse packets))))
              (setq packets nil)
              (call-interactively #'emacsvox-speak-line)
              (emacsvox-aural-flush-pending-deliveries tts-speaker-process)
              (list actual spoken (apply #'concat (nreverse packets)))))
        (when completion-in-region-mode (completion-in-region-mode -1))
        (delete-process tts-speaker-process)))))

(ert-deftest emacsvox-completion-in-region-reads-up-to-a-masked-ending ()
  "Read a marked ending live while keeping it out of records."
  (dolist (command '(completion-at-point complete-symbol))
    (let* ((word (concat "red" (propertize "Pear" 'secret t)))
           (result (emacsvox-completion-test--expand command "re" (list word))))
      (should (equal (car result) word))
      (dolist (spoken (cdr result))
        (should (string-search "redPear" spoken))
        (let ((copy (emacsvox-aural--history-string spoken)))
          (should (string-search "red hidden password" copy))
          (should-not (string-search "Pear" copy)))))))

(ert-deftest emacsvox-completion-in-region-keeps-private-input-across-case-changes ()
  "Rewriting the middle of the input must preserve its private letters."
  (dolist (cmd '(completion-at-point complete-symbol))
    (dolist (kind '(secret masked hidden provisional))
      (ert-info ((format "%s %s" cmd kind))
        (let* ((part (pcase kind
                       ('secret (propertize "red" 'secret t))
                       ('masked (propertize "red" 'emacsvox-aural--password-source t))
                       ('hidden (propertize "red" 'emacsvox-aural--password-source 'hidden))
                       ('provisional
                        (propertize "red" 'emacsvox-aural--password-source 'completion-prefix))))
               (record (pcase kind
                         ('provisional "xyREDcatZed")
                         ('hidden "xy hidden text catZed")
                         (_ "xy hidden password catZed")))
               (results (emacsvox-completion-test--expand
                         cmd (concat "xy" part "cat") '("xyREDcatZed"))))
          (should (equal results '("xyREDcatZed" "xyREDcatZed" "Try (xyREDcatZed)")))
          (should (equal (mapcar #'emacsvox-aural--history-string (cdr results))
                         (list record (concat "Try (" record ")")))))))))

(ert-deftest emacsvox-completion-in-region-rechecks-the-protected-prefix ()
  "Case matching can move a protected letter outside its overlay."
  (dolist (result '("MangoZone" "MANGOZone"))
    (with-temp-buffer
      (insert "Mango")
      (let* ((overlay (make-overlay 1 3))
             (completion-styles '(basic)) (completion-ignore-case t)
             (completion-cycle-threshold nil) (completion-auto-help nil)
             (completion-at-point-functions (list (lambda () (list 1 (point) (list result)))))
             (emacsvox-speak-messages nil))
        (overlay-put overlay 'secret t)
        (let ((completion (emacsvox-test--command-output #'completion-at-point))
              (review (emacsvox-test--command-output #'emacsvox-speak-line)))
          (should (equal (buffer-string) result))
          (dolist (out (list completion review))
            (should (string-search result (car out)))
            (should (string-search "hidden password" (nth 2 out)))
            (should-not (string-search (substring result 1) (format "%S" (cdr out))))
            (when (= 2 (overlay-end overlay))
              (should (string-search "NGOZone" (nth 2 out))))))
        (delete-overlay overlay)
        (when (equal result "MangoZone")
          (should (string-search result (car (emacsvox-test--command-output
                                              #'emacsvox-speak-line)))))))))

(ert-deftest emacsvox-completion-in-region-reviews-visible-letters-after-a-fold ()
  "Read the visible insertion even when a folded choice supplied the letters."
  (let* ((folded (concat "xy" (propertize "RED" 'invisible t) "catZed"))
         (copied (with-temp-buffer
                   (insert "xyREDcatZed")
                   (overlay-put (make-overlay 3 6) 'invisible t)
                   (let ((kill-ring nil) (kill-ring-yank-pointer nil)
                         (interprogram-cut-function nil)
                         (select-enable-clipboard nil) (select-enable-primary nil))
                     (copy-region-as-kill (point-min) (point-max))
                     (car kill-ring)))))
    (dolist (cmd '(completion-at-point complete-symbol))
      (dolist (case '(typed marked copy first last dynamic))
        (ert-info ((format "%s %s" cmd case))
          (let ((input (if (eq case 'typed)
                           (concat "xy" (propertize "red" 'invisible t) "cat") "xy"))
                (one (concat copied "One")) (two "xyREDcatZedTwo"))
            (pcase-let ((`(,result ,spoken ,review)
                         (emacsvox-completion-test--expand
                          cmd input
                          (pcase case
                            ('typed '("xyREDcatZed"))
                            ('marked (list folded))
                            ('copy (list copied))
                            ('first (list one two))
                            ('last (list two one))
                            ('dynamic
                             (lambda (s p a) (complete-with-action a (list two one) s p)))))))
              (should (equal "xyREDcatZed" result))
              (should (equal result spoken))
              (should (equal "Try (xyREDcatZed)" review)))))))))

(ert-deftest emacsvox-completion-in-region-distinguishes-folds-and-private-letters ()
  "Read the inserted letters and keep adjacent secrets private."
  (let ((folded (propertize "RED" 'invisible t))
        (private (propertize "cat" 'secret t)))
    (let ((results (emacsvox-completion-test--expand
                    'completion-at-point "xy" (list (concat "xy" folded private "Zed")))))
      (should (equal results '("xyREDcatZed" "xyREDcatZed" "Try (xyREDcatZed)")))
      (should (equal (mapcar #'emacsvox-aural--history-string (cdr results))
                     '("xyRED hidden password Zed" "Try (xyRED hidden password Zed)"))))
    (let ((visible (with-temp-buffer
                     (setq-local buffer-invisibility-spec nil)
                     (insert "xy" folded "catZed")
                     (emacsvox-aural-source-substring (point-min) (point-max)))))
      (should (equal (emacsvox-completion-test--expand
                      'completion-at-point "xy" (list visible))
                     '("xyREDcatZed" "xyREDcatZed" "Try (xyREDcatZed)"))))))

(ert-deftest emacsvox-completion-in-region-keeps-masks-on-suggestions ()
  "A shared prefix can get its text properties from either suggestion."
  (dolist (cmd '(complete-symbol completion-at-point))
    (dolist (kind '(single provider copied first last dynamic-last marked-result
                    private-exact public-exact))
      (ert-info ((format "%s %s" cmd kind))
        (with-temp-buffer
          (let* ((completion-in-region-function #'completion--in-region)
                 (completion-auto-help nil) (completion-cycle-threshold nil)
                 (completion-styles '(basic)) (completion-ignore-case nil)
                 (minibuffer-message-timeout 0) (emacsvox-speak-messages nil)
                 (this-command cmd) last-command (calls 0) spoken
                 (plain "xyMangoZed")
                 (marked (if (eq kind 'copied)
                             (with-temp-buffer
                               (insert plain)
                               (overlay-put (make-overlay 3 8) 'secret ?*)
                               (buffer-substring (point-min) (point-max)))
                           (concat "xy" (propertize "Mango" 'secret t) "Zed")))
                 (one (concat marked "One")) (two (concat plain "Two"))
                 (choices (pcase kind
                            ('first (list one two))
                            ('last (list two one))
                            ('dynamic-last
                             (lambda (s p a) (complete-with-action a (list two one) s p)))
                            ('marked-result
                             (lambda (s p a)
                               (let ((value (complete-with-action
                                             a (list (copy-sequence plain)) s p)))
                                 (when (stringp value)
                                   (put-text-property 2 7 'secret t value))
                                 value)))
                            ('private-exact (list two marked))
                            ('public-exact (list one plain))
                            ('provider (lambda (s p a) (complete-with-action a (list one) s p)))
                            (_ (list one))))
                 (start (progn (insert "Try (") (point))))
            (insert "xy")
            (save-excursion (insert ")"))
            (setq-local completion-at-point-functions
                        (list (lambda () (cl-incf calls) (list start (point) choices))))
            (cl-letf (((symbol-function 'emacsvox-aural-submit)
                       (lambda (text &rest args)
                         (when (eq (plist-get args :module) 'completion)
                           (push text spoken)))))
              (call-interactively cmd))
            (should (= 1 calls))
            (should (looking-at-p ")"))
            (should (equal (buffer-substring-no-properties start (point))
                           (if (memq kind '(single provider copied)) one plain)))
            (should (equal (length spoken) 1))
            (dolist (text (list (car spoken) (emacsvox-aural-source-substring start (point))))
              (should (string-prefix-p "xy" text))
              (should (string-search "Zed" text))
              (should (string-search "Mango" text))
              (should (eq (and (string-search "Mango" (emacsvox-aural--feedback-copy text)) t)
                          (eq kind 'public-exact))))))))))

(ert-deftest emacsvox-completion-in-region-reports-only-the-real-replacement ()
  "Complete the actual field once, preserving failed and private edits."
  (dolist (cmd '(completion-at-point complete-symbol dabbrev-completion))
    (dolist (kind '(normal hidden protected missing exact))
      (ert-info ((format "%s %s" cmd kind))
        (with-temp-buffer
          (let* ((dabbrev-check-all-buffers nil)
                 (dabbrev-check-other-buffers nil)
                 (emacsvox-speak-messages nil)
                 (completion-in-region-function #'completion--in-region)
                 (completion-cycle-threshold nil)
                 (completion-auto-help nil)
                 (completion-fail-discreetly nil)
                 (completion-show-inline-help t)
                 (minibuffer-message-timeout 0)
                 (completion-styles '(basic))
                 (completion-ignore-case nil)
                 (last-command nil) (this-command cmd)
                 (input (if (eq kind 'exact) "Mango" "Man"))
                 (calls 0) events)
            (insert "Value (" input)
            (save-excursion
              (insert ") tail")
              (unless (eq kind 'missing) (insert " Mango")))
            (setq-local completion-at-point-functions
                        (list (lambda ()
                                (cl-incf calls)
                                (list 8 (point)
                                      (unless (eq kind 'missing) '("Mango"))))))
            (pcase kind
              ('hidden (overlay-put (make-overlay 8 (point-max)) 'invisible t))
              ('protected (put-text-property 8 (point) 'emacsvox-aural--password-source t)))
            (cl-letf (((symbol-function 'emacsvox-icon)
                       (lambda (icon) (when (eq icon 'complete) (push icon events))))
                      ((symbol-function 'tts-speak) (lambda (text) (push text events)))
                      ((symbol-function 'emacsvox-aural-submit)
                       (lambda (text &rest args)
                         (push (list text (plist-get args :module)
                                     (plist-get args :occasion)
                                     (plist-get args :facts))
                               events))))
              (if (and (eq cmd 'dabbrev-completion) (memq kind '(missing exact)))
                  ;; Magit backports the Dabbrev provider fix on Emacs 30.
                  ;; That version can report a failed match without signalling.
                  (let ((report (symbol-function 'minibuffer-message)) notices)
                    (cl-letf (((symbol-function 'minibuffer-message)
                               (lambda (text &rest args)
                                 (push (apply #'format-message text args) notices)
                                 (apply report text args))))
                      (condition-case err
                          (progn
                            (should-not (call-interactively cmd))
                            (should (equal notices '("No match"))))
                        (user-error
                         (should (string-prefix-p "No dynamic expansion" (cadr err)))))))
                (call-interactively cmd)))
            (unless (eq cmd 'dabbrev-completion) (should (= calls 1)))
            (should (equal (buffer-substring-no-properties 1 (point))
                           (if (eq kind 'missing) "Value (Man" "Value (Mango")))
            (cond
             ((memq kind '(normal protected))
              (when (eq kind 'protected)
                (should-not (string-search "Man" (emacsvox-aural--feedback-copy (caar events)))))
              (let ((module (if (eq cmd 'dabbrev-completion) 'dabbrev 'completion)))
                (should (equal events
                               `(("Mango" ,module state-change
                                  (:role candidate :events (completion-input-updated))))))))
             (t (should-not events)))))))))

(ert-deftest emacsvox-completion-graphical-tab-preserves-the-list-and-focus ()
  "Repeated Tab scrolls or selects the list.  Only speak its actual candidate."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (let ((minibuffer-local-completion-map (copy-keymap minibuffer-local-completion-map))
          (completion-auto-help t) (completion-cycle-threshold nil)
          (completions-format 'one-column) (completions-max-height 9)
          (completion-styles '(basic)) (emacsvox-use-icons nil)
          (emacsvox-speak-messages nil) (completions-sort 'alphabetical)
          (items (cl-loop for i below 55 collect (format "%c-%02d" (+ ?A (% i 3)) i)))
          (selects 0) output starts selected)
      (define-key minibuffer-local-completion-map [f5] #'minibuffer-complete)
      (define-key minibuffer-local-completion-map [f6] #'exit-minibuffer)
      (cl-letf (((symbol-function 'tts-stop) #'ignore)
                ((symbol-function 'tts--speak)
                 (lambda (text)
                   (when (eq emacsvox-aural-submission-module 'completion)
                     (when (memq 'selected (plist-get emacsvox-aural-submission-facts :states))
                       (cl-incf selects)))
                   (push (substring-no-properties text) output))))
        (dolist (completion-auto-select '(t second-tab nil))
          (ert-info ((format "%s" completion-auto-select))
            (setq output nil starts nil selects 0 selected nil)
            (let* ((unread-command-events nil)
                   (post-command-hook
                    (cons (lambda ()
                            (when-let* ((w (get-buffer-window "*Completions*")))
                              (when (eq this-command 'completion-at-point)
                                (redisplay t)
                                (push (window-start w) starts)
                                (when (eq w (selected-window))
                                  (setq selected (get-text-property (point) 'completion--string))))))
                          post-command-hook))
                   (keys (pcase completion-auto-select
                           ('t [f5 return])
                           ('second-tab [f5 f5 return])
                           (_ [f5 f5 f5 f6])))
                   (value (minibuffer-with-setup-hook
                              (lambda () (setq unread-command-events (append keys nil)))
                            (completing-read "Pick: " items))))
              (if completion-auto-select
                  (progn
                    (should (equal value "A-00"))
                    (should (equal selected value))
                    (should (= selects 1))
                    (should (equal (car output) value)))
                (should (equal value ""))
                (should (= (length starts) 3))
                (should (apply #'> starts))
                (should-not selected)))))))))

(defvar emacsvox-test--private-prompt-history)

(ert-deftest emacsvox-completion-graphical-masked-prompt-guards-setup-history-and-tab ()
  "Read the separate default and keep marked or hidden input out of records."
  (skip-unless (display-graphic-p))
  (let* ((tts-speaker-process (make-pipe-process :name "test-prompt" :noquery t))
         (tts-notify-process nil) (tts-program "log-null") (tts-quiet nil))
    (unwind-protect
        (dolist (style '(plain secret hidden protected folded))
          (dolist (action (if (memq style '(protected folded)) '(expand) '(history expand)))
            (ert-info ((format "%s %s" style action))
              (let* ((unread-command-events nil)
                     (emacsvox-test--private-prompt-history '("RecallSample"))
                     (minibuffer-local-completion-map (copy-keymap minibuffer-local-completion-map))
                     (completion-auto-help t) (completion-styles '(basic))
                     (completion-auto-select nil) (emacsvox-speak-messages t)
                     (emacsvox-use-icons nil) (emacsvox-aural-presentation-history nil)
                     (emacsvox-aural-presentation-history-limit 20)
                     (initial "StartSample") output result)
                (define-key minibuffer-local-completion-map [f5] #'minibuffer-complete)
                (define-key minibuffer-local-completion-map [f6] #'previous-history-element)
                (cl-letf (((symbol-function 'tts-voice-reset-code) (lambda () ""))
                          ((symbol-function 'process-send-string)
                           (lambda (_process packet) (push packet output))))
                  (setq result
                        (minibuffer-with-setup-hook
                            (lambda ()
                              (let ((start (minibuffer-prompt-end)))
                                (pcase style
                                  ('secret (overlay-put (make-overlay start (point-max) nil nil t)
                                                        'secret ?*))
                                  ('hidden (overlay-put (make-overlay start (point-max) nil nil t)
                                                        'invisible t))
                                  ('folded (overlay-put (make-overlay start (point-max))
                                                        'invisible t))
                                  ('protected (put-text-property start (point-max)
                                                                 'emacsvox-aural--password-source t)))
                                (setq unread-command-events
                                      (if (eq action 'history) '(f6 13) '(f5 13)))))
                          (completing-read "Value: " '("StartSampleField") nil nil initial
                                           'emacsvox-test--private-prompt-history "DefaultFruit"))))
                (should (equal result (if (eq action 'history) "RecallSample" "StartSampleField")))
                (let ((text (apply #'concat (nreverse output)))
                      (saved (prin1-to-string emacsvox-aural-presentation-history)))
                  (should (string-search "Value" text))
                  ;; The default is independent of the initial value and history.
                  (should (string-search "DefaultFruit" text))
                  (should (string-search "DefaultFruit" saved))
                  (unless (eq style 'plain)
                    (should-not (string-search "Sample" saved)))
                  (pcase style
                    ('hidden
                     (should-not (string-match-p "Sample\\|Field" text)))
                    ('folded
                     (should (string-search "Field" text))
                     (should-not (string-search "Sample" text))
                     (should-not (string-search "hidden" text)))
                    (_
                     (should (string-search initial text))
                     (should (string-search
                              (if (eq action 'history) "RecallSample" "Field") text)))))))))
      (delete-process tts-speaker-process))))

(ert-deftest emacsvox-completion-graphical-minibuffer-list-has-its-own-visibility ()
  "Read a separate list even when a fold still covers the entire input."
  (skip-unless (display-graphic-p))
  (let* ((minibuffer-local-completion-map (copy-keymap minibuffer-local-completion-map))
         (completion-styles '(basic)) (completion-auto-select nil)
         (completing-read-function #'completing-read-default))
    (define-key minibuffer-local-completion-map [f7] #'emacsvox-speak-completions-if-available)
    (dolist (property '(invisible secret))
      (let* ((unread-command-events nil)
             (output
              (emacsvox-test--command-output
               (lambda ()
                 (interactive)
                 (minibuffer-with-setup-hook
                     (lambda ()
                       (overlay-put (make-overlay (minibuffer-prompt-end) (point-max) nil nil t)
                                    property t)
                       (setq unread-command-events '(?? f7 13 7)))
                   (completing-read "Fruit: " '("MangoApple" "MangoBerry") nil nil "Mango"))))))
        (should (string-search "match" (car output)))
        (should (string-search "Mango" (car output)))
        (when (eq property 'secret)
          (should-not (string-search "Mango" (format "%S" (cdr output)))))))))

(ert-deftest emacsvox-completion-graphical-tab-reports-the-outcome-once ()
  "Preserve inline status, exact matches and the part that changed."
  (skip-unless (display-graphic-p))
  (let* ((map (copy-keymap minibuffer-local-completion-map))
         (minibuffer-local-completion-map map)
         (completion-auto-help nil) (completion-show-inline-help t)
         (completion-auto-select nil) (completion-styles '(basic))
         (completion-ignore-case t) (completion-cycle-threshold nil)
         (minibuffer-message-timeout 0.01) (emacsvox-use-icons nil)
         (emacsvox-speak-messages t))
    (define-key map [f5] #'minibuffer-complete)
    (define-key map [f6] #'minibuffer-complete-word)
    (define-key map [f7] #'minibuffer-complete-history)
    (define-key map [f8] #'minibuffer-complete-defaults)
    (pcase-dolist
        (`(,key ,input ,expected ,outcome ,events)
         '((f5 "zz" "zz" "No match" (operation-failed))
           (f6 "zz" "zz" "No match" (operation-failed))
           (f7 "zz" "zz" "No match" (operation-failed))
           (f8 "zz" "zz" "No match" (operation-failed))
           (f7 "ca" "canary" "nary" (completion-input-updated))
           (f8 "ca" "camel" "mel" (completion-input-updated))
           (f5 "blue" "blue" "Sole completion" nil)
           (f5 "a" "a" "Next char not unique" nil)
           (f5 "b" "blue" "lue" (completion-input-updated))
           (f5 "BLUE" "blue" "blue" (completion-input-updated))
           (f5 ("amb" . 2) "amber" "amber" (completion-input-updated))))
      (ert-info ((format "%s %s" key input))
        (let ((unread-command-events nil)
              (emacsvox-test--private-prompt-history '("canary" "pin" "run")) reports)
          (cl-letf (((symbol-function 'tts-stop) #'ignore)
                    ((symbol-function 'tts--speak)
                     (lambda (text)
                       (push (list (substring-no-properties text)
                                   emacsvox-aural-submission-module
                                   (plist-get emacsvox-aural-submission-facts :events))
                             reports))))
            (should
             (equal (minibuffer-with-setup-hook
                        (lambda () (setq unread-command-events (list key 13)))
                      (completing-read "Pick: " '("amber" "able" "blue") nil nil input
                                       'emacsvox-test--private-prompt-history '("camel" "run")))
                    expected)))
          (should (equal (car reports) (list outcome 'completion events)))
          (should (= 1 (cl-count "Pick: " reports :key #'car :test #'string-prefix-p)))
          (should (= 1 (cl-count 'completion reports :key #'cadr))))))))

(ert-deftest emacsvox-completion-graphical-minibuffer-marked-ending ()
  "Read the whole visible insertion and redact its marked ending in records."
  (skip-unless (display-graphic-p))
  (dolist (provider '(nil t))
    (let* ((items (list (concat "Blue " (propertize "Oranges" 'secret t)) "Apple"))
           (table (if provider
                      (lambda (input pred action) (complete-with-action action items input pred))
                    items))
           (completion-styles '(basic)) (completion-cycle-threshold nil)
           (unread-command-events '(9 13 7 7))
           answer
           (out (emacsvox-test--command-output
                 (lambda ()
                   (interactive)
                   (setq answer (completing-read "Pick: " table nil t "B"))))))
      (should (equal answer "Blue Oranges"))
      (should (string-search "lue Oranges" (car out)))
      (dolist (item (cdr out))
        (should-not (string-search "Oranges" (format "%S" item)))))))

(ert-deftest emacsvox-completion-graphical-minibuffer-choice-voices ()
  "Tab keeps deliberate speech on the completed part of a prompt."
  (skip-unless (display-graphic-p))
  (dolist (kind '(single shared shared-reversed))
    (dolist (voice '(inaudible voice-animate))
      (ert-info ((format "%s %s" kind voice))
        (let* ((completion-styles '(basic)) (completion-cycle-threshold nil)
               (minibuffer-allow-text-properties nil) (unread-command-events nil)
               (word (concat "red" (propertize "Pear" 'personality voice) "Jam"))
               (other (concat "red" (if (eq voice 'inaudible) "Pear"
                                      (propertize "Pear" 'personality voice)) "Pie"))
               (items (pcase kind
                        ('single (list word "Blue"))
                        ('shared (list word other))
                        (_ (list other word))))
               answer
               (out (emacsvox-test--command-output
                     (lambda ()
                       (interactive)
                       (minibuffer-with-setup-hook
                           (lambda ()
                             (setq-local voice-lock-mode t)
                             (setq unread-command-events '(9 13 7 7)))
                         (setq answer (completing-read "Pick: " items nil nil "red"))))))
               (run (cl-loop for record in (read (nth 2 out))
                             thereis (cl-find "Pear" (emacsvox-aural-presentation-record-runs record)
                                              :key #'cadr :test #'equal))))
          (should (equal-including-properties
                   answer (if (eq kind 'single) "redPearJam" "redPear")))
          (should run)
          (should (eq (emacsvox-aural-concrete-content-voice-request
                       (emacsvox-aural-concrete-plan-content (car run)))
                      (if (eq voice 'inaudible) 'inaudible 'animate)))
          (if (eq voice 'inaudible)
              (should-not (string-search "Pear" (car out)))
            (should (string-search "Pear" (car out)))))))))

(ert-deftest emacsvox-completion-graphical-single-space ()
  "Name a space inserted by completion only when it is readable."
  (skip-unless (display-graphic-p))
  (pcase-dolist (`(,property ,value ,audible)
                 '((invisible nil t) (invisible inactive t) (invisible fold nil)
                   (secret t t) (personality inaudible nil)))
    (ert-info ((format "%s %s" property value))
      (let* ((completion-styles '(basic)) (unread-command-events nil)
             answer applied
             (output
              (emacsvox-test--command-output
               (lambda ()
                 (interactive)
                 (minibuffer-with-setup-hook
                     (lambda ()
                       (setq-local buffer-invisibility-spec '(fold) voice-lock-mode t)
                       ;; Cover only the new character, leaving the prefix alone.
                       (add-hook 'after-change-functions
                                 (lambda (_beg end _old)
                                   (when (equal (minibuffer-contents-no-properties) "red ")
                                     (with-silent-modifications
                                       (put-text-property (1- end) end property value))
                                     (setq applied t)))
                                 nil t)
                       (setq unread-command-events '(32 13)))
                   (setq answer (completing-read "Pick: " '("red apple") nil nil "red"))))))
             (packets (split-string (car output) "\n")))
        (should (equal answer "red "))
        (should applied)
        (should (= (if audible 1 0) (cl-count "q {space }" packets :test #'equal)))
        (when audible
          (let* ((plan (seq-find
                        (lambda (p)
                          (eq 'completion
                              (plist-get (emacsvox-aural-concrete-plan-context p) :module)))
                        (cadr output)))
                 (facts (emacsvox-aural-concrete-plan-facts plan)))
            (should (eq 'candidate (plist-get facts :role)))
            (should (equal '(completion-input-updated) (plist-get facts :events)))))))))

(ert-deftest emacsvox-completion-graphical-column-motion-speaks-the-selected-match ()
  "Read column changes from the minibuffer and from the completion window."
  (skip-unless (and (display-graphic-p) (fboundp 'minibuffer-next-column-completion)))
  (save-window-excursion
    (let ((minibuffer-local-completion-map (copy-keymap minibuffer-local-completion-map))
          (completion-list-mode-map (copy-keymap completion-list-mode-map))
          (completions-format 'horizontal) (completion-styles '(basic))
          (completion-auto-help t) (completion-cycle-threshold nil)
          (minibuffer-completion-auto-choose nil) (emacsvox-use-icons nil)
          (emacsvox-speak-messages nil))
      (define-key minibuffer-local-completion-map [f5] #'minibuffer-complete)
      (define-key minibuffer-local-completion-map [f6] #'minibuffer-next-column-completion)
      (define-key minibuffer-local-completion-map [f7] #'minibuffer-previous-column-completion)
      (define-key minibuffer-local-completion-map [f8] #'minibuffer-choose-completion)
      (define-key completion-list-mode-map [f6] #'next-column-completion)
      (define-key completion-list-mode-map [f7] #'previous-column-completion)
      (define-key completion-list-mode-map [f8] #'choose-completion)
      (dolist (completion-auto-select '(nil t))
        (let ((unread-command-events nil) spoken)
          (cl-letf (((symbol-function 'tts-stop) #'ignore)
                    ((symbol-function 'tts--speak)
                     (lambda (text)
                       (when (and (eq emacsvox-aural-submission-module 'completion)
                                  (memq 'selected (plist-get emacsvox-aural-submission-facts :states)))
                         (push (substring-no-properties text) spoken)))))
            (should (equal
                     (minibuffer-with-setup-hook
                         (lambda () (setq unread-command-events
                                         (if completion-auto-select
                                             '(f5 f6 f7 f8) '(f5 f6 f6 f7 f8))))
                       (completing-read "Pick: " '("amber" "blue" "coral")))
                     "amber")))
          (should (equal (nreverse spoken) '("amber" "blue" "amber"))))))))

(ert-deftest emacsvox-completion-graphical-choice-distinguishes-insertion-and-exit ()
  "Report the chosen item once, with the close cue only on actual exit."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (let ((minibuffer-local-completion-map (copy-keymap minibuffer-local-completion-map))
          (completion-list-mode-map (copy-keymap completion-list-mode-map))
          (completion-auto-help t) (minibuffer-completion-auto-choose nil)
          (completion-styles '(basic)) (completions-format 'one-column)
          (completion-cycle-threshold nil) (completion-no-auto-exit nil)
          (emacsvox-speak-messages nil) (emacsvox-use-icons nil))
      (define-key minibuffer-local-completion-map [f5] #'minibuffer-complete)
      (define-key minibuffer-local-completion-map [f6] #'minibuffer-next-completion)
      (define-key minibuffer-local-completion-map [f7] #'minibuffer-choose-completion)
      (define-key minibuffer-local-completion-map [f8] #'minibuffer-choose-completion-or-exit)
      (define-key completion-list-mode-map [f6] #'next-completion)
      (define-key completion-list-mode-map [f7] #'choose-completion)
      (dolist (map (list completion-list-mode-map minibuffer-local-completion-map))
        (define-key map [f9] (lambda () (interactive)
                               (select-window (active-minibuffer-window))
                               (exit-minibuffer))))
      (dolist (command '(choose-completion minibuffer-choose-completion
                         minibuffer-choose-completion-or-exit))
        (dolist (stay '(nil t))
          (ert-info ((format "%s stay=%s" command stay))
            (let* ((direct (eq command 'choose-completion))
                   (completion-auto-select direct)
                   (key (if (eq command 'minibuffer-choose-completion-or-exit) 'f8 'f7))
                   (keys (append (if direct '(f5 f6) '(f5 f6 f6))
                                 (if stay (list 21 key 'f9) (list key))))
                   (unread-command-events nil) accepted cues result
                   (submit (symbol-function 'emacsvox-aural-submit))
                   (actions (symbol-function 'emacsvox-aural-submit-actions))
                   (observe
                    (lambda (submission)
                      (dolist (cue (emacsvox-aural-submission-compatibility-actions submission))
                        (push (emacsvox-aural-compatibility-action-value cue) cues))
                      (let ((facts (emacsvox-aural-submission-facts submission))
                            (context (emacsvox-aural-submission-context submission)))
                        (when (memq 'accepted (plist-get facts :events))
                          (push (list (emacsvox-aural-submission-content submission)
                                      (plist-get context :module) (plist-get context :occasion)
                                      (plist-get facts :role) (plist-get facts :states)
                                      (plist-get facts :completion-index))
                                accepted)))
                      submission)))
              (cl-letf (((symbol-function 'tts-stop) #'ignore)
                        ((symbol-function 'tts-speak) #'ignore)
                        ((symbol-function 'tts--speak) #'ignore)
                        ((symbol-function 'emacsvox-icon) (lambda (icon) (push icon cues)))
                        ((symbol-function 'emacsvox-aural-submit)
                         (lambda (&rest args) (funcall observe (apply submit args))))
                        ((symbol-function 'emacsvox-aural-submit-actions)
                         (lambda (&rest args) (funcall observe (apply actions args)))))
                (setq result (minibuffer-with-setup-hook
                                 (lambda () (setq unread-command-events keys))
                               (completing-read "Pick: " '("amber" "blue" "coral")))))
              (should (equal result "blue"))
              (should (= 1 (cl-count 'close-object cues)))
              (should (equal accepted
                             (list (list (and stay "blue") 'completion 'state-change
                                         'candidate '(selected) 1)))))))))))

(ert-deftest emacsvox-completion-failed-choice-does-not-confirm-a-button ()
  "Choosing outside a candidate must not give a success cue."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (completion-list-mode)
      (let ((last-nonmenu-event nil) events)
        (cl-letf (((symbol-function 'emacsvox-icon) (lambda (icon) (push icon events)))
                  ((symbol-function 'emacsvox-aural-submit)
                   (lambda (_text &rest args) (push (plist-get args :facts) events)))
                  ((symbol-function 'emacsvox-aural-submit-actions)
                   (lambda (&rest args) (push (plist-get args :facts) events))))
          (should-error (call-interactively #'choose-completion))
          (should-not events))))))

(ert-deftest emacsvox-completion-graphical-choice-respects-the-field-after-a-callback ()
  "A callback moving point must not extend speech beyond the selected match."
  (skip-unless (display-graphic-p))
  (dolist (private '(nil hidden stale-fold stale-secret))
    (save-window-excursion
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (insert "Test Man")
        (save-excursion (insert " unrelated tail"))
        (when private
          (overlay-put (make-overlay 6 (point-max))
                       (if (eq private 'stale-secret) 'secret 'invisible) t))
        (let ((source (current-buffer)) (completion-auto-select t)
              (completion-auto-help t) (completion-cycle-threshold nil)
              (completion-styles '(basic)) (completions-sort 'alphabetical)
              (last-command nil) (minibuffer-scroll-window nil)
              (emacsvox-speak-messages nil) (emacsvox-use-icons nil)
              (last-nonmenu-event nil) (calls 0) output)
          (setq-local completion-at-point-functions
                      (list (lambda ()
                              (list 6 (point) '("Mango" "Manila")
                                    :exit-function (lambda (_value _status)
                                                     (cl-incf calls)
                                                     (goto-char (point-max)))))))
          (cl-letf (((symbol-function 'tts--speak)
                     (lambda (text) (push text output))))
            (let ((this-command 'completion-at-point)) (call-interactively this-command))
            (should (derived-mode-p 'completion-list-mode))
            (when (memq private '(stale-fold stale-secret))
              ;; A temporary fold can go away while the list remains open.
              (with-current-buffer source
                (goto-char (point-max))
                (remove-overlays)))
            (setq output nil)
            (let ((this-command 'choose-completion)) (call-interactively this-command)))
          (should (= calls 1))
          (with-current-buffer source
            (should (eobp))
            (should (equal (buffer-substring-no-properties (point-min) (point-max))
                           "Test Mango unrelated tail")))
          (should (equal output (unless (eq private 'hidden) '("Mango"))))
          (when (eq private 'stale-secret)
            (should (equal "hidden password go" (emacsvox-aural--feedback-copy (car output))))))))))

(ert-deftest emacsvox-completion-graphical-history-enters-the-list-once ()
  "Selecting history must not read the instructions and remaining rows."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (let ((emacsvox-test--private-prompt-history '("canary" "pin" "run"))
          (completion-auto-help t) (completion-auto-select t)
          (completion-styles '(basic)) (completion-cycle-threshold nil)
          (emacsvox-use-icons nil) (emacsvox-speak-messages t)
          (unread-command-events nil) output)
      (cl-letf (((symbol-function 'tts-stop) #'ignore)
                ((symbol-function 'tts--speak)
                 (lambda (text) (push (substring-no-properties text) output))))
        (should
         (equal (minibuffer-with-setup-hook
                    (lambda () (setq unread-command-events '(24 up return)))
                  (completing-read "Pick: " '("other") nil nil nil
                                   'emacsvox-test--private-prompt-history))
                "canary")))
      (should (equal (nreverse output) '("Pick: " "canary"))))))

(ert-deftest emacsvox-completion-graphical-providers-keep-masked-arguments-private ()
  "Check the actual expansion, failure, queue, history and message replay."
  (skip-unless (display-graphic-p))
  (let* ((tts-speaker-process (make-pipe-process :name "test-provider" :noquery t))
         (tts-notify-process nil) (tts-program "log-null") (tts-quiet nil)
         (emacsvox-use-icons nil) (emacsvox-speak-messages t)
         (message-log-max 300) (inhibit-message nil)
         (pcomplete-command-completion-function
          (lambda () (pcomplete-here '("MangoSample")))))
    (unwind-protect
        (dolist (command '(pcomplete completion-at-point))
          (dolist (private '(nil secret invisible partial))
            (dolist (input (if (eq private 'partial)
                               '("OtherSample")
                             '("OtherSample" "Mango")))
              (ert-info ((format "%s %s %s" command private input))
                (with-temp-buffer
                  (insert input)
                  (if (eq private 'partial)
                      (overlay-put (make-overlay 1 4) 'secret t)
                    (when private (overlay-put (make-overlay 1 (point)) private t)))
                  (let* ((this-command command) (last-command nil)
                         (emacsvox-last-message nil)
                         (emacsvox-aural-presentation-history nil)
                         (emacsvox-aural-presentation-history-limit 20)
                         (completion-at-point-functions
                          (list (lambda ()
                                  (if (equal input "Mango")
                                      (list 1 (point) '("MangoSample"))
                                    (message "Missing %s" (buffer-substring-no-properties 1 (point)))
                                    nil))))
                         packets replay)
                    (cl-letf (((symbol-function 'tts-voice-reset-code) (lambda () ""))
                              ((symbol-function 'process-send-string)
                               (lambda (_process packet) (push packet packets))))
                      ;; Batch invocation skips the command loop's cleanup.
                      (unwind-protect (call-interactively command)
                        (when completion-in-region-mode (completion-in-region-mode -1))))
                    (if (equal input "Mango")
                        (should (equal (string-trim (buffer-string)) "MangoSample"))
                      (should (equal (buffer-string) input))
                      (with-current-buffer (messages-buffer)
                        (save-excursion
                          (goto-char (point-max))
                          (search-backward "OtherSample")
                          (setq replay (emacsvox-aural--feedback-copy (ems--this-line)))))
                      (should (eq (not (string-search input replay)) (and private t))))
                    (let ((wire (apply #'concat (reverse packets)))
                          (record (prin1-to-string
                                   (list emacsvox-last-message
                                         emacsvox-aural-presentation-history))))
                      (cond
                       ((and (eq private 'invisible) (equal input "Mango"))
                        ;; The overlay stops at the end of the original prefix.
                        (should (invisible-p 1))
                        (should-not (invisible-p 6))
                        (should (string-search "Sample" wire))
                        (should-not (string-search "Mango" record)))
                       (private
                        (should (string-search "Sample" wire))
                        (should-not (string-search input record)))
                       (t (should (string-search "Sample" wire)))))))))))
      (delete-process tts-speaker-process))))

(ert-deftest emacsvox-pcomplete-reports-only-an-actual-insertion ()
  "Nil from PComplete can mean either failure or a successful expansion."
  (dolist (case '(("x" "x" nil) ("a" "amb" nil) ("a" "amber" t)
                  ("o" "other/" nil) ("da" "daffodil " nil)))
    (pcase-let ((`(,input ,expected ,cycle) case))
      (ert-info (expected)
        (with-temp-buffer
          (let* ((this-command 'pcomplete) (last-command nil)
                 (pcomplete-command-completion-function
                  (lambda () (pcomplete-here '("amber" "amble" "other/" "daffodil"))))
                 (pcomplete-autolist nil) (pcomplete-cycle-completions cycle)
                 (emacsvox-speak-messages nil) (emacsvox-use-icons nil)
                 reports icons)
            (insert input)
            (cl-letf (((symbol-function 'emacsvox-icon)
                       (lambda (icon) (push icon icons)))
                      ((symbol-function 'tts--speak)
                       (lambda (text)
                         (push (list text emacsvox-aural-submission-module
                                     emacsvox-aural-submission-occasion
                                     (plist-get emacsvox-aural-submission-facts :events))
                               reports))))
              (should (eq (call-interactively this-command)
                          (and (eq (aref expected (1- (length expected))) ?\s) t))))
            (should (equal (buffer-string) expected))
            (if (equal input expected)
                (progn (should-not reports) (should-not (memq 'complete icons)))
              (should (equal reports (list (list expected 'completion 'state-change
                                                 '(completion-input-updated))))))))))))

(ert-deftest emacsvox-pcomplete-graphical-list-checks-the-whole-argument ()
  "Keep the typed secret out of records while reading the visible list."
  (skip-unless (display-graphic-p))
  (dolist (command '(pcomplete pcomplete-list))
    (dolist (kind '(secret overlay folded))
      (ert-info ((format "%s %s" command kind))
        (save-window-excursion
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (insert "Mango")
            (pcase kind
              ('secret (put-text-property 1 4 'secret t))
              ('overlay (overlay-put (make-overlay 1 4) 'secret t))
              ('folded (overlay-put (make-overlay 1 6) 'invisible t)))
            (let* ((this-command command) (last-command nil)
                   (pcomplete-command-completion-function
                    (lambda () (pcomplete-here '("MangoPear" "MangoBerry"))))
                   (pcomplete-autolist nil) (pcomplete-cycle-completions nil)
                   (pcomplete-last-window-config nil) (pcomplete-restore-window-delay nil)
                   (unread-command-events '(32))
                   (out (emacsvox-test--command-output command)))
              (should-not unread-command-events)
              (should (equal (buffer-string) "Mango"))
              (should (string-search "MangoPear" (car out)))
              (unless (eq kind 'folded)
                (should-not (string-search "Mango" (prin1-to-string (cdr out))))))))))))

(ert-deftest emacsvox-pcomplete-graphical-list-reports-before-dismissal ()
  "Present the visible result while PComplete waits for Space."
  (skip-unless (display-graphic-p))
  (dolist (case '((pcomplete-list "amb" "First match, amber")
                  (pcomplete-list "z" "No matches")
                  (pcomplete "amb" "First match, amber")))
    (pcase-let ((`(,command ,input ,expected) case))
      (ert-info ((symbol-name command))
        (save-window-excursion
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (insert input)
            (let ((this-command command) (last-command nil)
                  (pcomplete-command-completion-function
                   (lambda () (pcomplete-here '("amber" "amble"))))
                  (pcomplete-autolist nil) (pcomplete-cycle-completions nil)
                  (pcomplete-last-window-config nil) (pcomplete-restore-window-delay nil)
                  (unread-command-events '(32)) (emacsvox-speak-messages t)
                  (emacsvox-use-icons nil) reports icons)
              (cl-letf (((symbol-function 'emacsvox-icon)
                         (lambda (icon) (push icon icons)))
                        ((symbol-function 'tts--speak)
                         (lambda (text)
                           (push (list text emacsvox-aural-submission-module
                                       (and (get-buffer-window "*Completions*") t))
                                 reports))))
                (call-interactively command))
              (should-not unread-command-events)
              (should (equal (buffer-string) input))
              (should (equal reports (list (list expected 'completion t))))
              (should (equal icons '(help))))))))))

(ert-deftest emacsvox-completion-graphical-buffer-input-keeps-title-masks ()
  "Check completion, a common prefix, history, and manual review after each."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-keymap)
  (let* ((home (generate-new-buffer "Test input origin"))
         (book (generate-new-buffer "ZebraPrivate: Writer"))
         (minibuffer-local-completion-map (copy-keymap minibuffer-local-completion-map))
         (left (generate-new-buffer "YarrowSecret: Reader"))
         (right (generate-new-buffer "YarrowSecret: Worker"))
         (tts-speaker-process (make-pipe-process :name "read-buffer" :noquery t))
         (tts-default-voice 'neutral)
         (tts-notify-process nil) (tts-program "log-null")
         (queue (symbol-function 'tts--protocol-queue-text))
         (tts-quiet nil) (emacsvox-speak-messages nil) (emacsvox-use-icons nil)
         (emacsvox-aural-presentation-history-limit 50)
         (read-buffer-function nil) (completion-auto-select nil)
         (completion-styles '(basic)))
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer home)
          (dolist (buffer (list book left right))
            (with-current-buffer buffer
              (setq-local header-line-format
                          (list (list :propertize (car (split-string (buffer-name) ":"))
                                      'secret t)))))
          (define-key minibuffer-local-completion-map [f7] #'minibuffer-force-complete)
          (dolist (case '(tab force history partial))
            (ert-info ((symbol-name case))
              (let* ((buffer-name-history (list (buffer-name book)))
                     (emacsvox-aural-presentation-history nil)
                     (command-history nil)
                     (unread-command-events
                      (append (kbd (pcase case
                                     ('tab "Z e b TAB C-e l RET")
                                     ('force "Z e b <f7> C-e l RET")
                                     ('partial "Y a r TAB C-e l RET")
                                     (_ "M-p C-e l RET"))) '(7)))
                     packets result)
                (cl-letf (((symbol-function 'process-send-string) #'ignore)
                          ((symbol-function 'tts--protocol-queue-text)
                           (lambda (text) (push text packets) (funcall queue text))))
                  (setq result (read-buffer "Review: " nil nil))
                  (emacsvox-aural-flush-pending-deliveries tts-speaker-process))
                (should (equal result (if (eq case 'partial) "YarrowSecret: "
                                        "ZebraPrivate: Writer")))
                (let ((wire (apply #'concat (nreverse packets))))
                  (should (string-search result wire))
                  (should (= (if (eq case 'force) 2 3)
                             (length (split-string wire "raPrivate\\|rowSecret"))))
                  (unless (eq case 'partial) (should (string-search "Writer" wire))))
                (should emacsvox-aural-presentation-history)
                (should-not (string-match-p "raPrivate\\|rowSecret"
                                            (format "%S" emacsvox-aural-presentation-history)))))))
      (delete-process tts-speaker-process)
      (mapc #'kill-buffer (list home book left right)))))

(ert-deftest emacsvox-completion-graphical-buffer-prefix-then-public-choice ()
  "Protect a shared prefix until completion identifies a public buffer."
  (skip-unless (display-graphic-p))
  (let ((private (generate-new-buffer "Dovecote journal"))
        (public (generate-new-buffer "Dovecote public"))
        (minibuffer-local-completion-map (copy-keymap minibuffer-local-completion-map))
        (read-buffer-function nil) (completion-auto-select nil)
        (completion-styles '(basic))
        (unread-command-events (append (kbd "D o v TAB <f7> p TAB <f7> RET") '(7)))
        copies)
    (unwind-protect
        (save-window-excursion
          (with-current-buffer private
            (setq-local header-line-format '((:propertize "Dovecote" secret t))))
          (define-key minibuffer-local-completion-map [f7]
                      (lambda ()
                        (interactive)
                        (push (emacsvox-aural--feedback-copy (minibuffer-contents)) copies)))
          (should (equal "Dovecote public" (read-buffer "Review: ")))
          (should (equal '("hidden password " "Dovecote public") (nreverse copies))))
      (kill-buffer private)
      (kill-buffer public))))

(ert-deftest emacsvox-completion-graphical-buffer-list-title-masks ()
  "Keep the selected name and its position while protecting the list and speech."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-keymap)
  (let* ((left (generate-new-buffer "YarrowSecret: Reader"))
         (right (generate-new-buffer "YarrowSecret: Worker"))
         (tts-speaker-process (make-pipe-process :name "buffer-list" :noquery t))
         (tts-default-voice 'neutral)
         (tts-notify-process nil) (tts-program "log-null")
         (queue (symbol-function 'tts--protocol-queue-text))
         (tts-quiet nil) (emacsvox-speak-messages nil) (emacsvox-use-icons nil)
         (emacsvox-aural-presentation-history-limit 50)
         (emacsvox-aural-presentation-history nil)
         (read-buffer-function nil) (buffer-name-history nil)
         (minibuffer-local-completion-map (copy-keymap minibuffer-local-completion-map))
         (completion-auto-select nil) (completion-auto-help t)
         (completion-cycle-threshold nil) (completion-styles '(basic))
         (completions-format 'one-column) (completion-show-help nil)
         (minibuffer-completion-auto-choose nil)
         (unread-command-events (list ?Y ?a ?r 'f5 'f5 'f6 'f8 'f6 'f8 'f7 13 7))
         packets focus result)
    (unwind-protect
        (save-window-excursion
          (define-key minibuffer-local-completion-map [f5] #'minibuffer-complete)
          (define-key minibuffer-local-completion-map [f6] #'minibuffer-next-completion)
          (define-key minibuffer-local-completion-map [f7] #'minibuffer-choose-completion)
          ;; Let each navigation announcement reach history before the next key.
          (define-key minibuffer-local-completion-map [f8]
                      (lambda () (interactive)
                        (emacsvox-aural-flush-pending-deliveries tts-speaker-process)))
          (dolist (buffer (list left right))
            (with-current-buffer buffer
              (setq-local header-line-format '((:propertize "YarrowSecret" secret t)))))
          (cl-letf (((symbol-function 'process-send-string) #'ignore)
                    ((symbol-function 'tts--protocol-queue-text)
                     (lambda (text) (push text packets) (funcall queue text))))
            (setq result (read-buffer "Review: " nil nil))
            (emacsvox-aural-flush-pending-deliveries tts-speaker-process))
          (should (equal result (buffer-name right)))
          (let ((wire (apply #'concat (nreverse packets))))
            (should (string-search "arrowSecret" wire))
            (should (string-search "Reader" wire))
            (should (string-search "Worker" wire)))
          (should emacsvox-aural-presentation-history)
          (dolist (record emacsvox-aural-presentation-history)
            (let* ((plan (emacsvox-aural-presentation-record-plan record))
                   (facts (emacsvox-aural-concrete-plan-facts plan)))
              (when (memq 'focus-entered (plist-get facts :events))
                (push (list (plist-get facts :role) (plist-get facts :states)
                            (plist-get facts :completion-index)) focus))))
          (should (equal (delete-dups focus)
                         '((candidate (selected) 0) (candidate (selected) 1))))
          (should-not (string-search "arrowSecret"
                                     (format "%S" emacsvox-aural-presentation-history))))
      (delete-process tts-speaker-process)
      (mapc #'kill-buffer (list left right)))))

(ert-deftest emacsvox-completion-graphical-chosen-title-stays-private ()
  "Review a buffer name inserted with a prefix argument before accepting it."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-keymap)
  (let* ((private (generate-new-buffer "YarrowSecret: Reader"))
         (public (generate-new-buffer "YarrowSummary: Worker"))
         (tts-speaker-process (make-pipe-process :name "choice" :noquery t))
         (tts-notify-process nil) (tts-program "log-null") (tts-quiet nil)
         (queue (symbol-function 'tts--protocol-queue-text))
         (emacsvox-speak-messages nil) (emacsvox-use-icons nil)
         (read-buffer-function nil) (buffer-name-history nil)
         (completion-auto-select nil) (completion-auto-help t)
         (completion-cycle-threshold nil) (completion-styles '(basic))
         (completions-format 'one-column) (minibuffer-completion-auto-choose nil))
    (unwind-protect
        (save-window-excursion
          (with-current-buffer private
            (setq-local header-line-format '((:propertize "YarrowSecret" secret t))))
          (pcase-dolist
              (`(,keys ,chosen)
               (list (list "Y a r ? M-<down> C-u M-RET C-e l RET" private)
                     (list "Y a r TAB TAB M-<down> C-u M-RET C-e l RET" private)
                     (list "Y a r TAB TAB M-<down> M-<down> C-u M-RET C-e l RET" public)))
            (ert-info (keys)
              (let ((unread-command-events (append (kbd keys) '(7)))
                    (emacsvox-aural-presentation-history nil)
                    (emacsvox-aural-presentation-history-limit 50)
                    packets)
                (cl-letf (((symbol-function 'process-send-string) #'ignore)
                          ((symbol-function 'tts--protocol-queue-text)
                           (lambda (text) (push text packets) (funcall queue text))))
                  (should (equal (buffer-name chosen) (read-buffer "Review: " nil nil)))
                  (emacsvox-aural-flush-pending-deliveries tts-speaker-process))
                (let ((wire (apply #'concat (nreverse packets))))
                  (should (string-search "YarrowSecret" wire))
                  (should-not (string-search "hidden completion" wire))
                  (should (string-search "YarrowSecret: Reader" wire))
                  (should (string-search (if (eq chosen public)
                                             "Review: YarrowSummary: Worker"
                                           "Review: YarrowSecret: Reader")
                                         wire)))
                (should emacsvox-aural-presentation-history)
                (should-not (string-search "ecret" ; codespell:ignore ecret
                                           (format "%S" emacsvox-aural-presentation-history)))))))
      (delete-process tts-speaker-process)
      (mapc #'kill-buffer (list private public)))))

(ert-deftest emacsvox-completion-graphical-choices-have-their-own-visibility ()
  "Compare automatic preview, explicit review, insertion and line review."
  (skip-unless (display-graphic-p))
  (require 'org)
  (let* ((old (get-buffer "*Completions*"))
         (completion-auto-select nil) (completion-auto-help 'always)
         (completions-format 'one-column) (completion-cycle-threshold nil)
         (completion-styles '(basic)) (emacsvox-speak-messages nil))
    (when old (with-current-buffer old (rename-buffer " *prior completions*" t)))
    (unwind-protect
        (dolist (kind '(heading prefix field secret))
          (ert-info ((symbol-name kind))
            (save-window-excursion
              (with-temp-buffer
                (switch-to-buffer (current-buffer))
                (org-mode)
                (insert "* Fruit Mango\nBody prose\n* Next\n")
                (goto-char 1)
                (when (eq kind 'heading) (org-fold-hide-subtree))
                (end-of-line)
                (let* ((start (- (point) 5))
                       (minibuffer-scroll-window nil)
                       (completion-at-point-functions
                        (list (lambda () (list start (point) '("MangoApple" "MangoBerry"))))))
                  (pcase kind
                    ('prefix (overlay-put (make-overlay start (point)) 'invisible t))
                    ('field (overlay-put (make-overlay 1 (point-max)) 'invisible t))
                    ('secret (overlay-put (make-overlay start (+ 3 start)) 'secret t)))
                  (let* ((open (emacsvox-test--command-output #'completion-at-point))
                         (review (emacsvox-test--command-output
                                  #'emacsvox-speak-completions-if-available))
                         (accepted
                          (with-selected-window (get-buffer-window "*Completions*")
                            (goto-char (text-property-not-all
                                        (point-min) (point-max) 'completion--string nil))
                            (should-not (invisible-p (point)))
                            (emacsvox-test--command-output #'choose-completion)))
                         (line (emacsvox-test--command-output #'emacsvox-speak-line)))
                    (should (equal (buffer-substring-no-properties start (point)) "MangoApple"))
                    (if (eq kind 'secret)
                        (progn
                          (dolist (out (list open review accepted line))
                            (should (string-search "Mango" (car out)))
                            (should-not (string-search "Mango" (format "%S" (cdr out)))))
                          (should (string-search "MangoApple" (car line))))
                      (dolist (out (list open review))
                        (should (string-search "Mango" (car out))))
                      (dolist (out (list accepted line))
                        (pcase kind
                          ('heading (should (string-search "MangoApple" (car out))))
                          ('prefix (should (string-search "Apple" (car out)))
                                   (should-not (string-search "Mango" (car out))))
                          ('field (should-not (string-search "Apple" (car out))))))))
                  (when completion-in-region-mode (completion-in-region-mode -1)))))))
      (when (get-buffer "*Completions*") (kill-buffer "*Completions*"))
      (when old (with-current-buffer old (rename-buffer "*Completions*"))))))

(ert-deftest emacsvox-completion-graphical-private-list-away-from-point ()
  "Keep the list private even with point at the public end of a field."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-keymap)
  (let ((tts-speaker-process (make-pipe-process :name "list-protection" :noquery t))
        (tts-notify-process nil) (tts-program "log-null") (tts-quiet nil)
        (minibuffer-local-completion-map (copy-keymap minibuffer-local-completion-map))
        (completion-auto-select nil) (completion-styles '(basic))
        (minibuffer-completion-auto-choose nil) (completion-cycle-threshold nil)
        (emacsvox-speak-messages t) (emacsvox-use-icons nil)
        (queue (symbol-function 'tts--protocol-queue-text)))
    (unwind-protect
        (save-window-excursion
          (define-key minibuffer-local-completion-map [f5] #'minibuffer-completion-help)
          (define-key minibuffer-local-completion-map [f6] #'minibuffer-next-completion)
          (define-key minibuffer-local-completion-map [f7] #'minibuffer-choose-completion)
          (dolist (kind '(suffix prefix plain))
            (ert-info ((symbol-name kind))
              (let ((emacsvox-aural-presentation-history nil)
                    (minibuffer-history nil)
                    (unread-command-events '(f5 f6 f7 7 7))
                    result reviewed packets)
                (cl-letf (((symbol-function 'process-send-string) #'ignore)
                          ((symbol-function 'tts--protocol-queue-text)
                           (lambda (text) (push text packets) (funcall queue text))))
                  (setq result
                        (minibuffer-with-setup-hook
                            (lambda ()
                              (let ((start (minibuffer-prompt-end)))
                                (pcase kind
                                  ('prefix
                                   (put-text-property start (+ start 5) 'secret t))
                                  ('suffix
                                   (overlay-put (make-overlay (+ start 5) (point-max)) 'secret t)
                                   (goto-char start))))
                              (add-hook 'post-command-hook
                                        (lambda ()
                                          (when (eq this-command 'minibuffer-completion-help)
                                            (with-current-buffer "*Completions*"
                                              (setq reviewed (emacsvox-aural--replay-copy
                                                              (emacsvox-aural-source-substring
                                                               (point-min) (point-max)))))))
                                        99 t))
                          (completing-read "Pick: " '("StartSampleField" "StartSampleFrost")
                                           nil nil "StartSample")))
                  (emacsvox-aural-flush-pending-deliveries tts-speaker-process))
                (should (equal result "StartSampleField"))
                (should reviewed)
                (let ((trace (format "%S" (list reviewed emacsvox-aural-presentation-history)))
                      (case-fold-search nil))
                  (should (string-search "StartSample" (mapconcat #'identity packets)))
                  (if (eq kind 'plain)
                      (should (string-search "StartSampleFrost" reviewed))
                    (should (string-search (if (eq kind 'prefix)
                                               "hidden password SampleFrost"
                                             "Start hidden password Frost")
                                           reviewed))
                    (should-not (string-search (if (eq kind 'prefix) "Start" "Sample") trace))))))))
      (delete-process tts-speaker-process))))

(ert-deftest emacsvox-completion-graphical-private-replacement ()
  "Keep the inserted part private when the prompt stays open for review."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-keymap)
  (let ((tts-speaker-process (make-pipe-process :name "private-edit" :noquery t))
        (tts-notify-process nil) (tts-program "log-null") (tts-quiet nil)
        (minibuffer-local-completion-map (copy-keymap minibuffer-local-completion-map))
        (completion-auto-select nil) (completion-styles '(basic))
        (minibuffer-completion-auto-choose nil) (completion-cycle-threshold nil)
        (emacsvox-speak-messages t) (emacsvox-use-icons nil)
        (queue (symbol-function 'tts--protocol-queue-text)))
    (unwind-protect
        (save-window-excursion
          (define-key minibuffer-local-completion-map [f5] #'minibuffer-completion-help)
          (define-key minibuffer-local-completion-map [f6] #'minibuffer-next-completion)
          (define-key minibuffer-local-completion-map [f7] #'minibuffer-choose-completion)
          (define-key minibuffer-local-completion-map [f9] #'exit-minibuffer)
          (dolist (keys '("TAB C-e l <f9>" "<f5> <f6> C-u <f7> C-e l <f9>"))
            (dolist (kind '(private partial plain))
              (ert-info ((format "%s %s" keys kind))
                (let ((emacsvox-aural-presentation-history nil)
                      (minibuffer-history nil)
                      (unread-command-events (append (kbd keys) '(7 7)))
                      (choices (if (string-prefix-p "TAB" keys)
                                   '("StartSampleField") '("StartSampleField" "StartSampleFrost")))
                      result reviewed packets)
                  (cl-letf (((symbol-function 'process-send-string) #'ignore)
                            ((symbol-function 'tts--protocol-queue-text)
                             (lambda (text) (push text packets) (funcall queue text))))
                    (setq result
                          (minibuffer-with-setup-hook
                              (lambda ()
                                (let ((start (minibuffer-prompt-end)))
                                  (pcase kind
                                    ('private (emacsvox--protect-yanked-range start (point-max) t))
                                    ('partial (overlay-put (make-overlay (+ start 5) (point-max))
                                                           'secret t))))
                                (add-hook 'minibuffer-exit-hook
                                          (lambda ()
                                            (setq reviewed (emacsvox-aural--feedback-copy
                                                            (emacsvox-aural-source-substring
                                                             (minibuffer-prompt-end) (point-max)))))
                                          nil t))
                            (completing-read "Pick: " choices nil nil "StartSample")))
                    (emacsvox-aural-flush-pending-deliveries tts-speaker-process))
                  (should (equal result "StartSampleField"))
                  (should reviewed)
                  (should (string-search "Field" (mapconcat #'identity packets)))
                  (if (eq kind 'plain)
                      (should (equal reviewed result))
                    (should (equal reviewed (if (eq kind 'partial)
                                                "Start hidden password Field"
                                              "hidden password Field")))
                    (let ((case-fold-search nil))
                      (should-not (string-search
                                   "Sample"
                                   (format "%S" (list reviewed
                                                      emacsvox-aural-presentation-history)))))))))))
      (delete-process tts-speaker-process))))

(defun emacsvox-completion-test--default (reader kind keys &optional initial)
  "Run READER with a default protected by KIND and press KEYS.
INITIAL inserts the default as editable input."
  (unless (display-graphic-p) (ert-skip "This test needs a real minibuffer"))
  (require 'emacsvox-keymap)
  (let* ((tts-speaker-process (make-pipe-process :name "default-test" :noquery t))
         (tts-notify-process nil) (tts-program "log-null") (tts-quiet nil)
         (completion-auto-select nil) (completion-styles '(basic))
         (minibuffer-completion-auto-choose nil) (completion-cycle-threshold nil)
         (emacsvox-speak-messages t) (emacsvox-use-icons nil)
         (emacsvox-aural-presentation-history nil)
         (emacsvox-notifications-buffer (generate-new-buffer " *Test notifications*"))
         (queue (symbol-function 'tts--protocol-queue-text))
         (name "PrivateText")
         (marked (concat (propertize "Private" 'secret t) "Text"))
         (value (pcase kind ('value marked) ((or 'item 'hidden-item) nil) (_ name)))
         (choice (pcase kind
                   ((or 'item 'item-default) marked)
                   ((or 'hidden-item 'hidden-default)
                    (concat (propertize "Private" 'invisible t) "Text"))
                   (_ name)))
         (prompt (format-prompt "Pick" (and value (if (eq kind 'prompt) marked name))))
         (minibuffer-history (list name))
         (unread-command-events (append (kbd keys) '(7 7)))
         result reviewed packets input-visible)
    (unwind-protect
        (save-window-excursion
          (cl-letf (((symbol-function 'process-send-string) #'ignore)
                    ((symbol-function 'tts--protocol-queue-text)
                     (lambda (text) (push text packets) (funcall queue text))))
            (setq result
                  (minibuffer-with-setup-hook
                      (lambda ()
                        (add-hook 'minibuffer-exit-hook
                                  (lambda ()
                                    (setq input-visible
                                          (and (< (minibuffer-prompt-end) (point-max))
                                               (not (invisible-p (minibuffer-prompt-end))))
                                          reviewed (emacsvox-aural--feedback-copy
                                                    (emacsvox-aural-source-substring
                                                     (point-min) (point-max)))))
                                  nil t))
                    (funcall reader prompt (list "Another" choice) nil nil
                             (and initial name) 'minibuffer-history value)))
            (emacsvox-aural-flush-pending-deliveries tts-speaker-process))
          (should reviewed)
          (let* ((spoken (apply #'concat (nreverse packets)))
                 (trace (format "%S" (list reviewed emacsvox-aural-presentation-history
                                           (with-current-buffer emacsvox-notifications-buffer
                                             (buffer-string))))))
            (should (string-search "Text" spoken))
            (pcase kind
              ('plain (should (string-search name spoken)))
              ((or 'hidden-item 'hidden-default)
               ;; Emacs inserted a plain copy in the editable field.
               (should input-visible)
               (should (string-search name reviewed))
               (should (string-search name spoken)))
              (_ (should (string-search "rivate" spoken))
                 (should-not (string-search "rivate" trace))))
            (list result spoken)))
      (delete-process tts-speaker-process)
      (kill-buffer emacsvox-notifications-buffer))))

(ert-deftest emacsvox-completion-graphical-protected-default ()
  "Keep masks from the prompt or default on Tab, history and review."
  (pcase-dolist (`(,kind ,keys ,answer)
                 '((value "P TAB C-e l RET" "PrivateText")
                   (prompt "P TAB C-e l RET" "PrivateText")
                   (prompt "M-p C-e b RET" "PrivateText")
                   (prompt "? M-<down> M-<down> M-RET" "PrivateText")
                   (value "? M-<down> M-<down> M-RET" "PrivateText")
                   (value "? M-<down> M-RET" "Another")
                   (value "A TAB C-e l RET" "Another")
                   (plain "P TAB C-e l RET" "PrivateText")))
    (ert-info ((format "%s %s" kind keys))
      (pcase-let ((`(,actual ,spoken)
                   (emacsvox-completion-test--default #'completing-read kind keys)))
        (should (equal actual answer))
        (when (equal answer "Another") (should (string-search answer spoken)))))))

(ert-deftest emacsvox-completion-graphical-private-candidate ()
  "Keep masks on a static choice even when its prompt and default are plain."
  (pcase-dolist
      (`(,kind ,keys)
       '((item "P TAB C-e l RET")
         (item "M-p C-e l RET")
         (item "? M-<down> M-<down> C-u M-RET C-e l RET")
         (hidden-item "P TAB C-e l RET")
         (hidden-default "P TAB C-e l RET")
         (hidden-default "M-p C-e l RET")
         (item-default "P TAB C-e l RET")))
    (ert-info ((format "%s %s" kind keys))
      (should (equal (car (emacsvox-completion-test--default #'completing-read kind keys))
                     "PrivateText")))))

(defun emacsvox-completion-test--popup (keys input choices)
  "Complete INPUT from CHOICES and follow KEYS in the ordinary completion list."
  (unless (display-graphic-p) (ert-skip "Needs a graphical completion list"))
  (let ((completion-in-region-function #'completion--in-region)
        (completion-auto-help 'always) (completion-auto-select nil)
        (completion-cycle-threshold nil) (completions-sort 'alphabetical)
        (completion-styles '(basic)) (completion-ignore-case nil)
        (minibuffer-message-timeout 0) (emacsvox-speak-messages nil)
        (completion-at-point-functions (list (lambda () (list (point-min) (point) choices)))))
    (use-local-map (make-sparse-keymap))
    (local-set-key [f9] #'completion-at-point)
    (local-set-key [f6] #'emacsvox-speak-line)
    (insert input)
    (unwind-protect
        (mapcar (lambda (key)
                  (emacsvox-test--command-output
                   (lambda () (interactive) (execute-kbd-macro (kbd key)))))
                (append '("<f9>" "<f6>" "<f9>") keys '("M-RET" "<f6>")))
      (when completion-in-region-mode (completion-in-region-mode -1)))))

(ert-deftest emacsvox-completion-graphical-shared-prefix-is-not-a-password-field ()
  "Read public choices even when another choice supplied a temporary mask."
  (save-window-excursion
    (dolist (marked '(0 1))
      (dolist (pick '(0 1))
        (ert-info ((format "Mark %d, pick %d" marked pick))
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (let* ((words (list (copy-sequence "redPearJam") (copy-sequence "redPearPie")))
                   (keys (make-list (1+ pick) "M-<down>")))
              (put-text-property 3 7 'secret t (nth marked words))
              (let* ((steps (emacsvox-completion-test--popup keys "red" words))
                     (selected (nth (+ 3 pick) steps))
                     (accepted (car (last steps 2))))
                (should (equal (buffer-string) (nth pick words)))
                (dolist (step (seq-take steps 2))
                  (should (string-search "redPear" (car step)))
                  (should (string-search "hidden password" (nth 2 step)))
                  (should-not (string-search "Pear" (prin1-to-string (cdr step)))))
                (dolist (step (list selected accepted (car (last steps))))
                  (should (string-search (nth pick words) (car step)))
                  (if (= pick marked)
                      (should-not (string-search "Pear" (prin1-to-string (cdr step))))
                    (should (string-search "Pear" (nth 2 step)))))
                (should (string-search "/complete." (car accepted)))
                (should (eq pick (plist-get (emacsvox-aural-concrete-plan-facts
                                             (car (nth 1 accepted))) :completion-index)))))))))))

(ert-deftest emacsvox-completion-graphical-shared-prefix-protected-input ()
  "A mask on the input still protects the choices and provider messages."
  (save-window-excursion
    (dolist (input (list (propertize "red" 'secret t)
                         (propertize "red" 'eww-form '(:type "password"))))
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (let* ((steps (emacsvox-completion-test--popup
                       '("M-<down>") input '("redPearJam" "redPearPie")))
               (selection (nth 3 steps))
               (accepted (nth 4 steps)))
          (should (equal (buffer-string) "redPearJam"))
          (if (get-text-property 0 'secret input)
              (dolist (step (list selection accepted))
                (should (string-search "redPearJam" (car step)))
                (should-not (string-search "redPear" (prin1-to-string (cdr step)))))
            (should (string-search "hidden completion" (car selection)))
            (dolist (step (list selection accepted))
              (should-not (string-search "Pear" (prin1-to-string step)))
              (should-not (string-search "red" (car step))))))))))

(ert-deftest emacsvox-completion-graphical-shared-prefix-marked-ending ()
  "A marked ending keeps the public beginning audible even at the end of input."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let* ((word (concat "red" (propertize "PearJam" 'secret t)))
             (steps (emacsvox-completion-test--popup '("M-<down>") "red" (list word "redPearPie"))))
        (should (equal (buffer-string) word))
        (dolist (step (last steps 3))
          (should (string-search "redPearJam" (car step)))
          (should (string-search "hidden password" (nth 2 step)))
          (should-not (string-search "Pear" (prin1-to-string (cdr step)))))))))

(ert-deftest emacsvox-completion-graphical-shared-prefix-voices ()
  "Confirm the selected word’s own voice after a temporary shared mute."
  (save-window-excursion
    (dolist (muted '(0 1))
      (dolist (pick '(0 1))
        (ert-info ((format "Mute %d, pick %d" muted pick))
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (setq-local voice-lock-mode t)
            (let* ((words (list (copy-sequence "redPearJam") (copy-sequence "redPearPie")))
                   (table (if (zerop muted) words
                            (lambda (s p a) (complete-with-action a words s p))))
                   (input (propertize "red" 'personality 'voice-lighten)))
              (put-text-property 3 7 'personality 'inaudible (nth muted words))
              (put-text-property 3 7 'personality 'voice-animate (nth (- 1 muted) words))
              (let* ((steps (emacsvox-completion-test--popup
                             (make-list (1+ pick) "M-<down>") input table)))
                (should (equal (buffer-string) (nth pick words)))
                (should (eq (get-text-property 1 'personality) 'voice-lighten))
                (dolist (step (seq-take steps 2))
                  (should (string-search "red" (car step)))
                  (should-not (string-search "Pear" (car step))))
                (should (eq (get-text-property 4 'personality)
                            (if (= pick muted) 'inaudible 'voice-animate)))
                (dolist (step (last steps 3))
                  (if (= pick muted) (should-not (string-search "Pear" (car step)))
                    (should (string-search "Pear" (car step)))))))))))))

(ert-deftest emacsvox-completion-graphical-shared-choice-privacy ()
  "Mask a shared insertion in either order and restore public choices."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-keymap)
  (let ((tts-speaker-process (make-pipe-process :name "mixed-choices" :noquery t))
        (tts-notify-process nil) (tts-program "log-null") (tts-quiet nil)
        (completion-styles '(basic)) (completion-cycle-threshold nil)
        (completions-sort 'alphabetical)
        (completion-auto-select nil) (minibuffer-completion-auto-choose nil)
        (emacsvox-speak-messages t) (emacsvox-use-icons nil)
        (queue (symbol-function 'tts--protocol-queue-text)))
    (unwind-protect
        (save-window-excursion
          (dolist (order '(public-first private-first public-table private-table))
            (pcase-dolist
                (`(,keys ,expected ,public ,short)
                 '(("P TAB C-e l RET" "Private" nil)
                   ("P TAB T TAB C-e l RET" "PrivateText" nil)
                   ("P TAB L TAB C-e l RET" "PrivateLink" t)
                   ("P TAB ? M-<down> M-RET" "PrivateLink" t)
                   ("P TAB ? M-<down> C-u M-RET C-e l RET" "PrivateLink" t)
                   ("P TAB ? M-<down> M-<down> C-u M-RET C-e l RET" "PrivateText" nil)
                   ("P TAB C-e l RET" "Private" nil private)
                   ("P TAB C-e l RET" "Private" t public)))
              (ert-info ((format "%s %s %s" order keys short))
                (let* ((private (propertize (if (eq short 'private) "Private" "PrivateText")
                                            'secret t))
                       (other (if (eq short 'public) "Private" "PrivateLink"))
                       (values (if (memq order '(private-first private-table))
                                   (list private other) (list other private)))
                       (table (if (memq order '(private-table public-table))
                                  (lambda (s p a) (complete-with-action a values s p))
                                values))
                       (unread-command-events (append (kbd keys) '(7 7)))
                       (minibuffer-history nil)
                       (emacsvox-aural-presentation-history nil)
                       result packets)
                  (cl-letf (((symbol-function 'process-send-string) #'ignore)
                            ((symbol-function 'tts--protocol-queue-text)
                             (lambda (text) (push (cons this-command text) packets)
                               (funcall queue text))))
                    (setq result (completing-read "Pick: " table))
                    (emacsvox-aural-flush-pending-deliveries tts-speaker-process))
                  (should (equal result expected))
                  (let* ((ordered (nreverse packets))
                         (spoken (mapconcat #'cdr ordered))
                         (readback (mapconcat
                                    #'cdr (cl-remove-if-not
                                           (lambda (e) (eq (car e) 'emacsvox-speak-line))
                                           ordered))))
                    (should (string-search expected (if (string-search "C-e l" keys)
                                                        readback spoken)))
                    (let ((trace (concat (emacsvox-aural--history-string spoken)
                                         (prin1-to-string emacsvox-aural-presentation-history))))
                      (if public
                          (should (string-search expected trace))
                        (should-not (string-search "rivate"
                                                   (string-replace "PrivateLink" "" trace))))
                      (should-not (string-search "PrivateText" trace)))))))))
      (delete-process tts-speaker-process))))

(ert-deftest emacsvox-completion-graphical-protected-ido-default ()
  "Read Ido defaults, history, shared displays and ordinary choices safely."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-ido)
  (let ((ido-confirm-unique-completion t)
        (ido-enable-flex-matching nil)
        (minibuffer-setup-hook minibuffer-setup-hook))
    (pcase-dolist
        (`(,kind ,keys ,expected ,initial)
         '((value "RET" "PrivateText")
           (prompt "P TAB C-e l RET" "PrivateText")
           (prompt "M-p C-e b RET" "PrivateText")
           (value "C-s C-e l RET" "Another")
           (prompt "? C-s RET" "Another")
           (prompt "C-e b RET" "PrivateText" t)
           (item-default "P TAB C-e l RET" "PrivateText")
           (item "M-p C-e l RET" "PrivateText")
           (hidden-item "M-p C-e l RET" "PrivateText")
           (plain "P TAB C-e l RET" "PrivateText")))
      (ert-info ((format "%s %s" kind keys))
        (pcase-let ((`(,result ,spoken)
                     (emacsvox-completion-test--default #'ido-completing-read kind keys initial)))
          (should (equal result expected))
          (when (equal expected "Another") (should (string-search expected spoken))))))))

(provide 'emacsvox-completion-tests)
;;; emacsvox-completion-tests.el ends here

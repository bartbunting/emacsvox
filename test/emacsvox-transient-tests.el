;;; emacsvox-transient-tests.el --- Transient advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated Transient advice.

;;; Code:

(require 'ert)
(require 'transient)

(let ((module
       (expand-file-name
        "../lisp/integrations/emacsvox-transient.el"
        (file-name-directory (or load-file-name buffer-file-name)))))
  ;; Exercise source even when a compiled integration module exists.
  (load module nil nil))

(defconst emacsvox-test--transient-advice
  '((transient-toggle-common :after
                             emacsvox--advice-transient-toggle-common-after)
    (transient-format-description :around
                                  emacsvox--advice-transient-format-description-around)
    (transient-resume :around
                      emacsvox--advice-transient-resume-around)
    (transient-quit-all :after
                        emacsvox--advice-transient-quit-all-after)
    (transient-quit-one :after
                        emacsvox--advice-transient-quit-one-after)
    (transient-quit-seq :after
                        emacsvox--advice-transient-quit-seq-after)
    (transient-save :after emacsvox--advice-transient-save-after)
    (transient-save-and-exit :after
                             emacsvox--advice-transient-save-and-exit-after)
    (transient-set :after emacsvox--advice-transient-set-after)
    (transient-set-and-exit :after
                            emacsvox--advice-transient-set-and-exit-after)
    (transient-reset :after emacsvox--advice-transient-reset-after)
    (transient-history-next :after
                            emacsvox--advice-transient-history-next-after)
    (transient-history-prev :after
                            emacsvox--advice-transient-history-prev-after)
    (transient-toggle-docstrings :after
                                 emacsvox--advice-transient-toggle-docstrings-after)
    (transient-toggle-level-limit :after
                                  emacsvox--advice-transient-toggle-level-limit-after)
    (transient-toggle-debug :after
                            emacsvox--advice-transient-toggle-debug-after)
    (transient-set-level :after
                         emacsvox--advice-transient-set-level-after)
    (transient-copy-menu-text :around
                              emacsvox--advice-transient-copy-menu-text-around)
    (transient-scroll-up :after
                         emacsvox--advice-transient-scroll-up-after)
    (transient-scroll-down :after
                           emacsvox--advice-transient-scroll-down-after)
    (transient-infix-set :after
                         emacsvox--advice-transient-infix-set-after)
    (transient-prefix-set :after
                          emacsvox--advice-transient-prefix-set-after)
    (transient--show :after emacsvox--advice-transient--show-after)
    (transient--do-stack :around emacsvox--advice-transient--do-stack-around)
    (transient--stack-pop :around emacsvox--advice-transient--stack-pop-around)
    (transient--show-hint :around emacsvox--advice-transient--show-hint-around)
    (transient--invalid :around emacsvox--advice-transient--invalid-around)
    (transient--do-suspend :around emacsvox--advice-transient--do-suspend-around)
    (transient-suspend :around
                       emacsvox--advice-transient-suspend-around)
    (transient-backward-button
     :around emacsvox--advice-transient-backward-button-around)
    (transient-forward-button
     :around emacsvox--advice-transient-forward-button-around))
  "Current Emacs 31 Transient targets and their direct native advice.")

(ert-deftest emacsvox-transient-requires-supported-loaded-version ()
  "Reject old or unknown loaded code with an actionable recovery message."
  (dolist (version '("0.7.2.2" "0.13.2" "unknown" nil))
    (let* ((transient-version version)
           (failure (should-error (emacsvox-transient--require-supported))))
      (should (string-match-p "requires Transient 0.13.3 or newer"
                              (error-message-string failure)))
      (should (string-match-p "package-upgrade.*restart Emacs"
                              (error-message-string failure)))))
  (dolist (version '("0.13.3" "v0.13.3-10-g87d0ca08-builtin" "0.13.8"))
    (let ((transient-version version))
      (emacsvox-transient--require-supported))))

(ert-deftest emacsvox-transient-exit-help-keeps-third-party-documentation ()
  "Exit summaries describe settings without replacing third-party Help."
  (let* ((suffix (transient-suffix :key "q" :command 'transient-quit-one))
         (original (documentation 'transient-quit-one t))
         (reader (lambda (_object) (documentation 'transient-quit-one t))))
    (let ((transient--prefix (transient-prefix :command 'emacsvox-aural-menu)))
      (should (string-search "applied and saved changes remain"
                             (emacsvox-transient--with-exit-help reader suffix))))
    (let ((transient--prefix (transient-prefix :command 'magit-dispatch)))
      (should (equal original (emacsvox-transient--with-exit-help reader suffix))))
    (should (equal original (documentation 'transient-quit-one t)))))

(ert-deftest emacsvox-transient-isolated-session-activates-only-dependencies ()
  "A session without package initialization can use an installed Transient."
  (let* ((directory (make-temp-file "emacsvox-transient-packages-" t))
         (package-user-dir directory)
         (package-directory-list nil)
         (package-alist nil)
         (package-activated-list nil)
         (package-load-list '(all))
         (load-path (copy-sequence load-path))
         ;; Package activation checks load history as well as features.
         (load-history (cl-remove-if
                        (lambda (entry) (member '(provide . transient) (cdr entry)))
                        load-history))
         (transient-version nil)
         (builtin (symbol-function 'package-built-in-p))
         (featurep (symbol-function 'featurep))
         (require (symbol-function 'require)))
    (unwind-protect
        (progn
          (dolist (name '(transient ev-test-dependency ev-test-unrelated))
            (let ((path (expand-file-name (format "%s-99.0" name) directory)))
              (make-directory path)
              (with-temp-file (expand-file-name (format "%s-pkg.el" name) path)
                (insert ";;; -*- lexical-binding: t; -*-\n")
                (prin1 `(define-package ,(symbol-name name) "99.0" "Fixture"
                          ',(when (eq name 'transient) '((ev-test-dependency "1.0"))))
                       (current-buffer)))
              (with-temp-file (expand-file-name (format "%s-autoloads.el" name) path)
                (insert ";;; -*- lexical-binding: t; -*-\n")
                (prin1 `(add-to-list 'load-path ,path) (current-buffer))
                (when (eq name 'ev-test-unrelated)
                  (insert "\n(error \"Unrelated package activated\")")))
              (when (eq name 'transient)
                (with-temp-file (expand-file-name "transient.el" path)
                  (insert ";;; -*- lexical-binding: t; -*-\n"
                          "(setq transient-version \"0.13.3\")\n(provide 'transient)\n")))))
          ;; Emulate an unloaded Transient without unloading the test runner's
          ;; live package.  Package discovery and dependency activation are real.
          (cl-letf (((symbol-function 'featurep)
                     (lambda (feature &optional subfeature)
                       (unless (eq feature 'transient)
                         (funcall featurep feature subfeature))))
                    ((symbol-function 'require)
                     (lambda (feature &optional file noerror)
                       (if (eq feature 'transient)
                           (load "transient" noerror t)
                         (funcall require feature file noerror))))
                    ((symbol-function 'package-built-in-p)
                     (lambda (name &optional version)
                       (unless (eq name 'transient) (funcall builtin name version)))))
            (emacsvox-transient--require-supported))
          (should (equal transient-version "0.13.3"))
          (should (memq 'transient package-activated-list))
          (should (memq 'ev-test-dependency package-activated-list))
          (should-not (memq 'ev-test-unrelated package-activated-list)))
      (delete-directory directory t))))

(ert-deftest emacsvox-transient-advice-is-directly-registered ()
  "Transient advice is attached directly to current Emacs 31 targets."
  (dolist (entry emacsvox-test--transient-advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp target))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-transient-feedback-is-target-aware ()
  "Only feedback for the matching Transient command is emitted."
  (let ((ems--interactive-fn-name 'transient-set)
        submissions
        stops)
    (cl-letf (((symbol-function 'emacsvox-aural-submit-actions)
               (lambda (&rest arguments)
                 (push arguments submissions)))
              ((symbol-function 'tts-stop)
               (lambda (scope) (push scope stops))))
      (emacsvox--advice-transient-save-after)
      (emacsvox--advice-transient-set-after))
    (should-not stops)
    (should (= (length submissions) 1))
    (should
     (equal
      (plist-get (car submissions) :facts)
      '(:role command-menu :command-menu-action transient-set
        :events (command-menu-value-changed))))))

(ert-deftest emacsvox-transient-value-commands-have-distinct-semantics ()
  "Set, save, and reset values expose their exact operation and cue."
  (dolist
      (entry
       '((transient-set
          emacsvox--advice-transient-set-after save-object)
         (transient-set-and-exit
          emacsvox--advice-transient-set-and-exit-after save-object)
         (transient-save
          emacsvox--advice-transient-save-after save-object)
         (transient-save-and-exit
          emacsvox--advice-transient-save-and-exit-after save-object)
         (transient-reset
          emacsvox--advice-transient-reset-after delete-object)))
    (pcase-let ((`(,target ,function ,icon) entry))
      (let ((ems--interactive-fn-name target)
            submissions)
        (cl-letf (((symbol-function 'emacsvox-aural-submit-actions)
                   (lambda (&rest arguments)
                     (push arguments submissions)))
                  ((symbol-function 'tts-stop) #'ignore))
          (funcall function))
        (should (= (length submissions) 1))
        (should
         (eq
          (emacsvox-aural-compatibility-action-value
           (car
            (plist-get
             (car submissions) :compatibility-actions)))
          icon))))))

(ert-deftest emacsvox-transient-history-uses-prefix-value-not-minibuffer ()
  "History movement presents the active prefix value outside a minibuffer."
  (let ((ems--interactive-fn-name 'transient-history-next)
        submissions)
    (cl-letf (((symbol-function 'emacsvox-transient--value-text)
               (lambda () "--verbose, main"))
              ((symbol-function 'emacsvox-aural-submit)
               (lambda (content &rest arguments)
                 (push (cons content arguments) submissions)))
              ((symbol-function 'minibuffer-contents)
               (lambda () (ert-fail "History consulted the minibuffer"))))
      (emacsvox--advice-transient-history-next-after))
    (should (= (length submissions) 1))
    (should (equal (caar submissions) "--verbose, main"))
    (should
     (equal
      (plist-get (cdar submissions) :facts)
      '(:role command-menu-item
        :command-menu-item-kind history
        :command-menu-action transient-history-next
        :events (command-menu-value-changed)
        :states (selected))))))

(ert-deftest emacsvox-transient-package-infix-change-is-presented ()
  "The shared infix adapter presents a matching package-defined infix once."
  (let ((object
         (make-instance
          'transient-switch
          :command 'sample-toggle
          :description "Verbose"
          :argument "--verbose"))
        (ems--interactive-fn-name 'sample-toggle)
        submissions)
    (oset object value "--verbose")
    (cl-letf (((symbol-function 'transient-get-summary)
               (lambda (_) "Verbose"))
              ((symbol-function 'emacsvox-aural-submit)
               (lambda (content &rest arguments)
                 (push (cons content arguments) submissions))))
      (emacsvox--advice-transient-infix-set-after
       object "--verbose"))
    (should (= (length submissions) 1))
    (should (equal (caar submissions) "Verbose, on"))
    (should
     (equal
      (plist-get (cdar submissions) :facts)
      '(:role command-menu-item
        :command-menu-item-kind value
        :command-menu-action sample-toggle
        :events (command-menu-value-changed)
        :states (selected))))))

(ert-deftest emacsvox-transient-infix-adapter-ignores-setup-and-cleanup ()
  "Infix initialization and incompatible-option cleanup remain silent."
  (let ((object
         (make-instance
          'transient-switch
          :command 'other-toggle
          :description "Other"
          :argument "--other"))
        (ems--interactive-fn-name 'sample-toggle)
        submissions)
    (cl-letf (((symbol-function 'emacsvox-aural-submit)
               (lambda (&rest arguments)
                 (push arguments submissions))))
      (emacsvox--advice-transient-infix-set-after object nil))
    (should-not submissions)
    (should (eq ems--interactive-fn-name 'sample-toggle))))

(ert-deftest emacsvox-transient-prefix-preset-is-presented ()
  "Package-defined prefix presets expose their resulting value."
  (let ((ems--interactive-fn-name 'sample-preset)
        submissions)
    (cl-letf (((symbol-function 'emacsvox-aural-submit)
               (lambda (content &rest arguments)
                 (push (cons content arguments) submissions))))
      (emacsvox--advice-transient-prefix-set-after
       '("--verbose" "main")))
    (should (equal (caar submissions) "--verbose, main"))
    (should
     (equal
      (plist-get (cdar submissions) :facts)
      '(:role command-menu-item
        :command-menu-item-kind value
        :command-menu-action sample-preset
        :events (command-menu-value-changed)
        :states (selected))))))

(ert-deftest emacsvox-transient-toggle-feedback-reports-resulting-state ()
  "Transient presentation toggles expose their resulting on/off state."
  (dolist
      (entry
       '((transient-toggle-common
          emacsvox--advice-transient-toggle-common-after
          transient-show-common-commands)
         (transient-toggle-docstrings
          emacsvox--advice-transient-toggle-docstrings-after
          transient--docsp)
         (transient-toggle-level-limit
          emacsvox--advice-transient-toggle-level-limit-after
          transient--all-levels-p)
         (transient-toggle-debug
          emacsvox--advice-transient-toggle-debug-after
          transient--debug)))
    (pcase-let ((`(,target ,function ,variable) entry))
      (dolist (enabled '(nil t))
        (let ((ems--interactive-fn-name target)
              submissions)
          (cl-progv (list variable) (list enabled)
            (cl-letf (((symbol-function 'emacsvox-aural-submit-actions)
                       (lambda (&rest arguments)
                         (push arguments submissions)))
                      ((symbol-function 'tts-stop) #'ignore))
              (funcall function)))
          (should (= (length submissions) 1))
          (should
           (eq
            (emacsvox-aural-compatibility-action-value
             (car
              (plist-get
               (car submissions) :compatibility-actions)))
            (if enabled 'on 'off))))))))

(ert-deftest emacsvox-transient-level-editing-distinguishes-entry-and-save ()
  "Level editing reports entering the editor separately from saving a level."
  (let ((ems--interactive-fn-name 'transient-set-level)
        submissions)
    (cl-letf (((symbol-function 'emacsvox-aural-submit-actions)
               (lambda (&rest arguments)
                 (push arguments submissions))))
      (emacsvox--advice-transient-set-level-after nil nil))
    (should
     (equal
      (plist-get (car submissions) :facts)
      '(:role command-menu :command-menu-action edit-levels))))
  (let ((ems--interactive-fn-name 'transient-set-level)
        submissions)
    (cl-letf (((symbol-function 'emacsvox-aural-submit-actions)
               (lambda (&rest arguments)
                 (push arguments submissions))))
      (emacsvox--advice-transient-set-level-after 'sample-command 5))
    (should
     (equal
      (plist-get (car submissions) :facts)
      '(:role command-menu :command-menu-action set-level
        :events (command-menu-value-changed))))))

(ert-deftest emacsvox-transient-copy-menu-text-is-presented ()
  "Copying menu text reports completion through one native transaction."
  (let ((ems--interactive-fn-name 'transient-copy-menu-text)
        (kill-ring nil) (kill-ring-yank-pointer nil)
        (interprogram-cut-function nil) (interprogram-paste-function nil)
        (kill-transform-function nil) submissions)
    (cl-letf (((symbol-function 'emacsvox-aural-submit)
               (lambda (content &rest arguments)
                 (push (cons content arguments) submissions))))
      (emacsvox--advice-transient-copy-menu-text-around
       (lambda () (kill-new "Options"))))
    (should (equal (caar submissions) "Transient menu copied"))
    (should
     (equal
      (plist-get (cdar submissions) :facts)
      '(:role command-menu :command-menu-action copy-menu-text
        :events (operation-completed))))))

(ert-deftest emacsvox-transient-scroll-presents-visible-line ()
  "Menu scrolling presents its destination through the shared menu helper."
  (let ((ems--interactive-fn-name 'transient-scroll-up)
        calls)
    (cl-letf (((symbol-function 'emacsvox-transient--present-visible-menu)
               (lambda (&rest arguments)
                 (push arguments calls))))
      (emacsvox--advice-transient-scroll-down-after)
      (emacsvox--advice-transient-scroll-up-after))
    (should
     (equal
      calls
      '((transient-scroll-up nil navigation scroll))))))

(ert-deftest emacsvox-transient-show-caches-and-speaks-menu ()
  "Showing a new Transient menu caches and semantically presents its line."
  (save-window-excursion
    (with-temp-buffer
      (insert "Transient choices")
      (set-window-buffer (selected-window) (current-buffer))
      (let ((transient--window (selected-window))
            (emacsvox-transient--announced-prefix 'stale)
            (emacsvox-transient--announced-stack nil)
            submissions)
        (cl-letf (((symbol-function 'emacsvox-aural-submit)
                   (lambda (content &rest arguments)
                     (push (cons content arguments) submissions))))
          (emacsvox--advice-transient--show-after))
        (should (equal emacsvox-transient-cache "Transient choices"))
        (should (eq emacsvox-aural-module 'transient))
        (should (= (length submissions) 1))
        (should
         (equal
          (plist-get (cdar submissions) :facts)
          '(:role command-menu :command-menu-action show
            :events (command-menu-opened))))
        (should (eq (plist-get (cdar submissions) :module) 'transient))
        (should (eq (plist-get (cdar submissions) :occasion) 'navigation))
        (let ((action
               (car
                (plist-get
                 (cdar submissions) :compatibility-actions))))
          (should
           (eq
            (emacsvox-aural-compatibility-action-value action)
            'open-object)))))))

(ert-deftest emacsvox-transient-hint-keeps-visual-text-without-message-speech ()
  "Only the automatic shortcut hint suppresses notification speech."
  (let ((emacsvox-speak-messages t)
        (transient-show-menu 1)
        (transient--prefix (transient-prefix :command 'ignore))
        (transient--suffixes nil)
        messages)
    (cl-letf (((symbol-function 'message)
               (lambda (format-string &rest arguments)
                 (let ((text (apply #'format format-string arguments)))
                   (push (cons text emacsvox-speak-messages) messages)
                   text))))
      (should (string-match-p "ignore" (transient--show-hint)))
      (message "Push failed: remote unavailable"))
    (should (equal (car messages) '("Push failed: remote unavailable" . t)))
    (should-not (cdr (cadr messages)))
    (should emacsvox-speak-messages)))

(ert-deftest emacsvox-transient-opening-explains-menu-navigation-once ()
  "Opening a menu gives its purpose and navigation, without reading all options."
  (save-window-excursion
    (with-temp-buffer
      (insert "Arguments\n-f Force with lease\np Push branch\n")
      (goto-char (point-min))
      (set-window-buffer (selected-window) (current-buffer))
      (let ((transient--window (selected-window))
            (transient--prefix (transient-prefix :command 'ignore))
            (emacsvox-transient--announced-prefix nil)
            (emacsvox-transient--announced-stack nil)
            submissions)
        (cl-letf (((symbol-function 'documentation)
                   (lambda (&rest _) "Push to another repository.\nMore detail."))
                  ((symbol-function 'emacsvox-aural-submit)
                   (lambda (content &rest _)
                     (push content submissions))))
          (emacsvox--advice-transient--show-after)
          (emacsvox--advice-transient--show-after))
        (should (= (length submissions) 1))
        (let ((spoken (car submissions)))
          (should (string-match-p "Push to another repository" spoken))
          (should (string-match-p "Up and down" spoken))
          (should (string-match-p "Control J" spoken))
          (should (string-match-p "Control G" spoken))
          (should (string-match-p "Arguments" spoken))
          (should-not (string-match-p "Force with lease\\|More detail" spoken)))
        (should (string-match-p "Force with lease" emacsvox-transient-cache))))))

(ert-deftest emacsvox-transient-home-hint-is-entry-only ()
  "Home explains help and settings once, without adding hints to other menus."
  (save-window-excursion
    (with-temp-buffer
      (insert "Everyday settings\n")
      (set-window-buffer (selected-window) (current-buffer))
      (let ((transient--window (selected-window))
            (transient--prefix (transient-prefix :command 'emacsvox-aural-menu))
            (emacsvox-transient--announced-prefix nil)
            (emacsvox-transient--announced-stack nil)
            submissions)
        (cl-letf (((symbol-function 'documentation) (lambda (&rest _) "Home."))
                  ((symbol-function 'emacsvox-aural-submit)
                   (lambda (text &rest _) (push text submissions))))
          (emacsvox--advice-transient--show-after)
          (emacsvox--advice-transient--show-after)
          (should (= (length submissions) 1))
          (should (string-match-p
                   "Question mark for help; n for navigation and speech options"
                   (car submissions)))
          (setq transient--prefix (transient-prefix :command 'ignore))
          (emacsvox--advice-transient--show-after)
          (should (= (length submissions) 2))
          (should-not (string-match-p "navigation and speech options"
                                      (car submissions))))))))

(ert-deftest emacsvox-transient-show-deduplicates-menu-redisplay ()
  "Redrawing one live menu refreshes the cache without repeating feedback."
  (save-window-excursion
    (with-temp-buffer
      (insert "First menu")
      (set-window-buffer (selected-window) (current-buffer))
      (let ((transient--window (selected-window))
            (emacsvox-transient--announced-prefix 'stale)
            (emacsvox-transient--announced-stack nil)
            submissions)
        (cl-letf (((symbol-function 'emacsvox-aural-submit)
                   (lambda (&rest arguments)
                     (push arguments submissions))))
          (emacsvox--advice-transient--show-after)
          (erase-buffer)
          (insert "Updated menu")
          (emacsvox--advice-transient--show-after))
        (should (equal emacsvox-transient-cache "Updated menu"))
        (should (= (length submissions) 1))))))

(ert-deftest emacsvox-transient-explicit-show-repeats-menu-presentation ()
  "An explicit request to show the menu speaks even when already announced."
  (save-window-excursion
    (with-temp-buffer
      (insert "Transient choices")
      (set-window-buffer (selected-window) (current-buffer))
      (let ((transient--window (selected-window))
            (emacsvox-transient--announced-prefix transient--prefix)
            (emacsvox-transient--announced-stack
             (emacsvox-transient--stack-commands))
            (ems--interactive-fn-name 'transient-show)
            submissions)
        (cl-letf (((symbol-function 'emacsvox-aural-submit)
                   (lambda (&rest arguments)
                     (push arguments submissions))))
          (emacsvox--advice-transient--show-after))
        (should (= (length submissions) 1))))))

(ert-deftest emacsvox-transient-suspend-calls-original-once ()
  "Interactive suspension builds the browse buffer after one original call."
  (let ((buffer-name "*Transient-Emacsvox*")
        (emacsvox-transient-cache "Transient choices")
        (transient--exitp 'suspend)
        (transient--stack '((ignore)))
        (ems--interactive-fn-name 'transient-suspend)
        (calls 0)
        submissions)
    (when (get-buffer buffer-name)
      (kill-buffer buffer-name))
    (unwind-protect
        (save-window-excursion
          (cl-letf (((symbol-function 'emacsvox-aural-submit)
                     (lambda (content &rest arguments)
                       (push (cons content arguments) submissions))))
            (should
             (eq
              'result
              (emacsvox--advice-transient-suspend-around
               (lambda ()
                 (setq calls (1+ calls))
                 'result)))))
          (should (= calls 1))
          (with-current-buffer buffer-name
            (should (eq major-mode 'emacsvox-transient-mode))
            (should
             (equal
              (buffer-string)
              "r to resume, q to close this browser.\n\nTransient choices")))
          (should (= (length submissions) 1))
          (should
           (equal
            (plist-get (cdar submissions) :facts)
            '(:role command-menu :command-menu-action suspend
              :events (command-menu-suspended)))))
      (when (get-buffer buffer-name)
        (kill-buffer buffer-name)))))

(ert-deftest emacsvox-transient-programmatic-suspend-runs-once ()
  "Programmatic suspension is quiet and invokes the original once."
  (let ((calls 0)
        submissions)
    (cl-letf (((symbol-function 'emacsvox-aural-submit)
               (lambda (&rest arguments)
                 (push arguments submissions))))
      (should
       (eq
        'result
        (emacsvox--advice-transient-suspend-around
         (lambda ()
           (setq calls (1+ calls))
           'result)))))
    (should (= calls 1))
    (should-not submissions)))

(ert-deftest emacsvox-transient-resume-reports-only-a-real-resumption ()
  "Resume feedback distinguishes a suspended menu from the no-stack case."
  (let ((ems--interactive-fn-name 'transient-resume)
        (transient--stack '((sample-prefix nil nil)))
        submissions)
    (cl-letf (((symbol-function 'emacsvox-aural-submit-actions)
               (lambda (&rest arguments)
                 (push arguments submissions)))
              ((symbol-function 'tts-stop) #'ignore))
      (should
       (eq
        'result
        (emacsvox--advice-transient-resume-around
         (lambda () 'result)))))
    (should (= (length submissions) 1))
    (should
     (equal
      (plist-get (car submissions) :facts)
      '(:role command-menu :command-menu-action resume
        :events (command-menu-resumed)))))
  (let ((ems--interactive-fn-name 'transient-resume)
        (transient--stack nil)
        (transient-resume-mode nil)
        submissions)
    (cl-letf (((symbol-function 'emacsvox-aural-submit-actions)
               (lambda (&rest arguments)
                 (push arguments submissions))))
      (emacsvox--advice-transient-resume-around
       (lambda () 'result)))
    (should-not submissions)))

(ert-deftest emacsvox-transient-quit-all-presents-menu-closure ()
  "Quitting the active menu presents closure without claiming task success."
  (with-temp-buffer
    (let ((ems--interactive-fn-name 'transient-quit-all)
          (transient--prefix nil)
          submissions
          stops)
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (lambda (content &rest arguments)
                   (push (cons content arguments) submissions)))
                ((symbol-function 'tts-stop)
                 (lambda (scope) (push scope stops))))
        (emacsvox--advice-transient-quit-all-after))
      (should-not stops)
      (should (= (length submissions) 1))
      (should
       (equal
        (plist-get (cdar submissions) :facts)
        '(:role command-menu :command-menu-action transient-quit-all
          :events (command-menu-closed)))))))

(ert-deftest emacsvox-transient-quit-sequence-does-not-close-menu ()
  "Aborting an incomplete key sequence must not report the menu as closed."
  (let ((ems--interactive-fn-name 'transient-quit-seq)
        submissions)
    (cl-letf (((symbol-function 'emacsvox-aural-submit-actions)
               (lambda (&rest arguments)
                 (push arguments submissions))))
      (emacsvox--advice-transient-quit-seq-after))
    (should (= (length submissions) 1))
    (should
     (equal
      (plist-get (car submissions) :facts)
      '(:role command-menu
        :command-menu-action abort-key-sequence)))))

(ert-deftest emacsvox-transient-exit-hook-only-resets-display-state ()
  "Generic suffix exit must not claim success or duplicate package feedback."
  (let ((emacsvox-transient--announced-prefix 'prefix)
        (emacsvox-transient--announced-stack '(parent))
        submissions)
    (cl-letf (((symbol-function 'emacsvox-aural-submit)
               (lambda (&rest arguments)
                 (push arguments submissions)))
              ((symbol-function 'emacsvox-aural-submit-actions)
               (lambda (&rest arguments)
                 (push arguments submissions))))
      (emacsvox-transient-post-hook))
    (should-not emacsvox-transient--announced-prefix)
    (should-not emacsvox-transient--announced-stack)
    (should-not submissions)))

(ert-deftest emacsvox-transient-button-navigation-runs-once ()
  "Transient button movement presents one item after one original call."
  (save-window-excursion
    (with-temp-buffer
      (insert-text-button "Choice" 'action #'ignore)
      (goto-char (point-min))
      (set-window-buffer (selected-window) (current-buffer))
      (set-window-point (selected-window) (point))
      (let ((emacsvox-transient-navigation-style 'continuous)
            (transient--window (selected-window))
            (ems--interactive-fn-name 'transient-forward-button)
            (calls 0)
            submissions)
        (cl-letf (((symbol-function 'emacsvox-aural-submit)
                   (lambda (content &rest arguments)
                     (push (cons content arguments) submissions))))
          (should
           (eq
            'result
            (emacsvox--advice-transient-forward-button-around
             (lambda (n)
               (setq calls (1+ calls))
               'result)
             2))))
        (should (= calls 1))
        (should (= (length submissions) 1))
        (should
         (equal
          (caar submissions)
          "Choice"))
        (should
         (equal
          (plist-get (cdar submissions) :facts)
          '(:role command-menu-item
            :command-menu-item-kind command
            :command-menu-action focus-button
            :events (focus-entered))))
        (should
         (equal
          (mapcar #'emacsvox-aural-compatibility-action-value
                  (plist-get (cdar submissions) :compatibility-actions))
          '(repeat-start)))))))

(transient-define-prefix emacsvox-test--navigation-menu ()
  "Choose a test action."
  ["Actions"
   ("a" "First action" ignore)
   ("b" "Second action" ignore)]
  ["Other actions"
   ("c" "Third action" ignore)])

(ert-deftest emacsvox-transient-arrow-keys-speak-through-command-wrappers ()
  "Real arrow events speak each choice through Transient's command wrapper."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (use-local-map (make-sparse-keymap))
      (local-set-key (kbd "<f8>") #'emacsvox-test--navigation-menu)
      (let ((emacsvox-transient-verbose-descriptions nil)
            (emacsvox-transient-navigation-style 'continuous)
            (transient-show-menu 0)
            (emacsvox-transient--announced-prefix nil)
            (emacsvox-transient--announced-stack nil)
            selections cues)
        (cl-letf (((symbol-function 'emacsvox-aural-submit)
                   (lambda (content &rest arguments)
                     (when (eq (plist-get (plist-get arguments :facts)
                                         :command-menu-action)
                               'focus-button)
                       (push content selections)
                       (push (mapcar #'emacsvox-aural-compatibility-action-value
                                     (plist-get arguments :compatibility-actions))
                             cues))))
                  ((symbol-function 'emacsvox-aural-submit-actions) #'ignore)
                  ((symbol-function 'tts-stop) #'ignore))
          (unwind-protect
              (progn
                (execute-kbd-macro (kbd "<f8>"))
                (transient--show)
                (should-not (lookup-key transient--transient-map (kbd "RET")))
                (should-not (lookup-key transient--transient-map (kbd "<return>")))
                (execute-kbd-macro (kbd "<down> <down> <up>"))
                (should (= (length selections) 3))
                (should (string-match-p "First action" (nth 0 selections)))
                (should (string-suffix-p ". a." (nth 0 selections)))
                (should (string-match-p "Second action" (nth 1 selections)))
                (should (string-suffix-p ". b." (nth 1 selections)))
                (should (string-match-p "First action" (nth 2 selections)))
                (execute-kbd-macro (kbd "<down> <down>"))
                (should (equal (car selections)
                               "Other actions. 2 of 2 sections. Third action. c."))
                (let* ((text (car selections))
                       (count-start (string-match "2 of 2 sections" text)))
                  (should (eq (get-text-property count-start 'personality text)
                              'voice-annotate))
                  (should-not (get-text-property 0 'personality text))
                  (should-not (get-text-property
                               (string-match "Other actions" text) 'personality text)))
                (should (equal (car cues) '(section)))
                (should-not (cadr cues))
                (execute-kbd-macro (kbd "<down>"))
                (should (equal (car selections)
                               "Actions. 1 of 2 sections. First action. a."))
                (should (equal (car cues) '(repeat-start)))
                (execute-kbd-macro (kbd "<up>"))
                (should (equal (car selections)
                               "Other actions. 2 of 2 sections. Third action. c."))
                (should (equal (car cues) '(repeat-start))))
            (when transient--prefix
              (execute-kbd-macro (kbd "C-g")))))))))

(ert-deftest emacsvox-transient-section-styles-constrain-real-arrow-navigation ()
  "Section styles wrap or stop locally; section arrows remain available."
  (skip-unless (display-graphic-p))
  (dolist (style '(section-wrap section-stop))
    (save-window-excursion
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (use-local-map (make-sparse-keymap))
        (local-set-key (kbd "<f8>") #'emacsvox-test--navigation-menu)
        (let ((emacsvox-transient-verbose-descriptions nil)
              (emacsvox-transient-navigation-style style)
              (transient-show-menu 0)
              speech cues boundaries)
          (cl-letf (((symbol-function 'emacsvox-aural-submit)
                     (lambda (text &rest args)
                       (push text speech)
                       (push (mapcar #'emacsvox-aural-compatibility-action-value
                                     (plist-get args :compatibility-actions))
                             cues)))
                    ((symbol-function 'emacsvox-aural-submit-actions)
                     (lambda (&rest args)
                       (push (mapcar #'emacsvox-aural-compatibility-action-value
                                     (plist-get args :compatibility-actions))
                             boundaries)))
                    ((symbol-function 'tts-stop) #'ignore))
            (unwind-protect
                (progn
                  (execute-kbd-macro (kbd "<f8>"))
                  (transient--show)
                  (execute-kbd-macro (kbd "<down> <down>"))
                  (should (equal (car speech) "Second action. b."))
                  (should-not (car cues))
                  (setq speech nil boundaries nil)
                  (execute-kbd-macro (kbd "<down>"))
                  (if (eq style 'section-stop)
                      (progn (should-not speech)
                             (should (equal boundaries '((warn-user)))))
                    (should (equal speech '("First action. a.")))
                    (should (equal (car cues) '(repeat-start)))
                    (should-not boundaries))
                  (execute-kbd-macro (kbd "<up> <up>"))
                  (should (string-prefix-p "First action" (car speech)))
                  (setq speech nil boundaries nil)
                  (execute-kbd-macro (kbd "<up>"))
                  (if (eq style 'section-stop)
                      (progn (should-not speech)
                             (should (equal boundaries '((warn-user)))))
                    (should (equal speech '("Second action. b.")))
                    (should (equal (car cues) '(repeat-start))))
                  (execute-kbd-macro (kbd "<right>"))
                  (should (equal (car speech)
                                 "Other actions. 2 of 2 sections. Third action. c."))
                  (setq speech nil boundaries nil)
                  (execute-kbd-macro (kbd "<down>"))
                  (if (eq style 'section-stop)
                      (progn (should-not speech)
                             (should (equal boundaries '((warn-user)))))
                    (should (equal speech '("Third action. c.")))
                    (should (equal (car cues) '(repeat-start)))
                    (should-not boundaries))
                  (execute-kbd-macro (kbd "<left> C-u 9 <down>"))
                  (should (string-prefix-p "Second action" (car speech)))
                  (execute-kbd-macro (kbd "C-u 9 <up>"))
                  (should (string-prefix-p "First action" (car speech))))
              (when transient--prefix (execute-kbd-macro (kbd "C-g"))))))))))

(ert-deftest emacsvox-transient-section-arrows-land-on-and-speak-item ()
  "Section arrows focus a button and announce it with its section once."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (use-local-map (make-sparse-keymap))
      (local-set-key (kbd "<f8>") #'emacsvox-test--navigation-menu)
      (let ((emacsvox-transient-verbose-descriptions nil)
            (transient-show-menu 0)
            (emacsvox-transient-section-announcement-order 'item-first)
            speech cues)
        (cl-letf (((symbol-function 'emacsvox-aural-submit)
                   (lambda (text &rest args)
                     (push text speech)
                     (push (mapcar #'emacsvox-aural-compatibility-action-value
                                   (plist-get args :compatibility-actions))
                           cues)))
                  ((symbol-function 'emacsvox-aural-submit-actions) #'ignore))
          (unwind-protect
              (progn
                (execute-kbd-macro (kbd "<f8>"))
                (transient--show)
                (execute-kbd-macro (kbd "<down>"))
                (setq speech nil cues nil)
                (execute-kbd-macro (kbd "<right>"))
                (should (equal speech '("Third action. c. Other actions. 2 of 2 sections.")))
                (should (equal cues '((section))))
                (with-selected-window transient--window
                  (should (button-at (point))))
                (setq speech nil cues nil)
                (execute-kbd-macro (kbd "<left>"))
                (should (equal speech '("First action. a. Actions. 1 of 2 sections.")))
                (should (equal cues '((section))))
                (with-selected-window transient--window
                  (should (button-at (point))))
                (setq emacsvox-transient-section-announcement-order 'section-first
                      speech nil cues nil)
                (execute-kbd-macro (kbd "<right>"))
                (should (equal speech '("Other actions. 2 of 2 sections. Third action. c.")))
                (should (equal cues '((section))))
                (should (eq (get-text-property
                             (string-match "2 of 2 sections" (car speech))
                             'personality (car speech))
                            'voice-annotate))
                (setq speech nil cues nil)
                (execute-kbd-macro (kbd "<left>"))
                (should (equal speech '("Actions. 1 of 2 sections. First action. a.")))
                (should (equal cues '((section))))
                (execute-kbd-macro (kbd "<down>"))
                (should (equal (car speech) "Second action. b."))
                (should-not (car cues))
                (let ((emacsvox-transient-navigation-style 'continuous))
                  (execute-kbd-macro (kbd "<down>"))
                  (should (equal (car speech)
                                 "Other actions. 2 of 2 sections. Third action. c."))
                  (should (equal (car cues) '(section))))
                (execute-kbd-macro (kbd "C-j"))
                (should-not transient--prefix))
            (when transient--prefix (execute-kbd-macro (kbd "C-g")))))))))

(ert-deftest emacsvox-transient-button-lisp-calls-remain-silent ()
  "A matching command name alone does not turn a Lisp call into navigation."
  (dolist (command '(transient-forward-button transient-backward-button))
    (let ((this-command command)
          (ems--interactive-fn-name nil)
          (wrapper (if (eq command 'transient-forward-button)
                       #'emacsvox--advice-transient-forward-button-around
                     #'emacsvox--advice-transient-backward-button-around))
          spoken)
      (cl-letf (((symbol-function 'emacsvox-transient--speak-button)
                 (lambda () (setq spoken t))))
        (should (eq (funcall wrapper (lambda (_) 'moved) 1) 'moved)))
      (should-not spoken))))

(ert-deftest emacsvox-transient-choice-text-distinguishes-state-and-shortcut ()
  "Switches, entered values, and destinations have self-contained spoken labels."
  (let ((emacsvox-transient-verbose-descriptions nil)
        (switch (transient-switch :command 'ignore :key "-n"
                                  :description "Dry run" :argument "--dry-run"))
        (option (transient-option :command 'ignore :key "-L"
                                  :description "Limit" :argument "--limit="))
        (destination (transient-suffix :command 'ignore :key "u"
                                       :description "origin/master")))
    (should (equal (emacsvox-transient--choice-text switch)
                   "Dry run, off. minus n."))
    (let ((rendered (concat " -n " (propertize "Dry" 'secret t) " run (--dry-run)")))
      (dolist (value '(nil "--dry-run"))
        (oset switch value value)
        (let ((spoken (emacsvox-transient--choice-text switch nil rendered)))
          (should (equal spoken (if value "Dry run, on. minus n." "Dry run, off. minus n.")))
          (should-not (string-search "Dry" (emacsvox-aural--feedback-copy spoken))))))
    (oset switch value "--dry-run")
    (should (equal (emacsvox-transient--choice-text switch)
                   "Dry run, on. minus n."))
    (should (equal (emacsvox-transient--choice-text option)
                   "Limit, not set. minus capital L."))
    (oset option value "5")
    (should (equal (emacsvox-transient--choice-text option)
                   "Limit, 5. minus capital L."))
    (should (equal (emacsvox-transient--choice-text destination "Push master to")
                   "origin/master. u."))
    (oset destination inapt t)
    (should (string-match-p "Unavailable" (emacsvox-transient--choice-text destination)))))

(ert-deftest emacsvox-transient-detailed-descriptions-preserve-label-and-state ()
  "Global detail adds native documentation without losing labels or choice facts."
  (let* ((emacsvox-transient-verbose-descriptions t)
         (transient--docsp nil)
         (transient-show-docstring-format "%s")
         (object (transient-suffix
                  :command 'ignore :key "x"
                  :description (propertize "Choice (selected)"
                                          emacsvox-aural-facts-property
                                          '(:states (selected)))))
         (text (emacsvox-transient--choice-text object)))
    (should (string-prefix-p "Choice (selected). Ignore ARGUMENTS" text))
    (should (string-suffix-p ". x." text))
    (should (emacsvox-transient--choice-selected-p object text))
    (should-not transient--docsp)
    (should (equal transient-show-docstring-format "%s"))
    (let ((emacsvox-transient-verbose-descriptions nil))
      (should (equal (emacsvox-transient--choice-text object)
                     "Choice (selected). x.")))
    (oset object command 'emacsvox-test--undocumented-action)
    (cl-letf (((symbol-function 'emacsvox-test--undocumented-action)
               (lambda () (interactive))))
      (should (equal (emacsvox-transient--choice-text object)
                     "Choice (selected). x.")))))

(ert-deftest emacsvox-transient-key-text-preserves-case-and-prefixes ()
  "Speech differentiates uppercase shortcuts and modifier sequences."
  (should (equal (emacsvox-transient--key-text "-F") "minus capital F"))
  (should (equal (emacsvox-transient--key-text "C-x C-s") "Control x Control s"))
  (should (equal (emacsvox-transient--key-text "M-RET") "Alt Enter")))

(ert-deftest emacsvox-transient-custom-rendered-values-remain-navigable ()
  "A custom suffix with no description method retains its rendered values."
  (let ((object (transient-option :command 'ignore :key "u")))
    (cl-letf (((symbol-function 'transient-format-description)
               (lambda (_) (error "This suffix implements only transient-format"))))
      (should
       (equal (emacsvox-transient--choice-text
               object "Configure master" " u branch.master.merge refs/heads/master\n   branch.master.remote origin")
              "branch.master.merge refs/heads/master\n   branch.master.remote origin. u.")))))

(transient-define-prefix emacsvox-test--feedback-menu ()
  "Choose a test option."
  ["Options" ("-n" "Dry run" "--dry-run")]
  ["Actions" ("a" "Test action" ignore)])

(ert-deftest emacsvox-transient-quit-keeps-marked-name-live-only ()
  "Read the visible name on return without retaining a marked word."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (rename-buffer "Audit Indigo.md" t)
      (text-mode)
      (setq-local header-line-format
                  (concat "Audit " (propertize "Indigo" 'secret t)))
      (local-set-key (kbd "<f8>") #'emacsvox-test--feedback-menu)
      (let* ((transient-show-menu 0)
             (out (emacsvox-test--command-output
                   (lambda () (interactive) (execute-kbd-macro (kbd "<f8> C-q")))))
             (wire (car out)))
        (should-not transient--prefix)
        (should (string-search "Audit Indigo.md" wire))
        (should (string-search "text" wire))
        (should (string-search "/close-object." wire))
        (should (string-search "Audit " (nth 2 out)))
        (dolist (record (cddr out))
          (should-not (string-search "Indigo" record)))))))

(ert-deftest emacsvox-transient-by-movement-keeps-navigation-and-cues ()
  "Section speech omits items; item speech omits sections in every style."
  (skip-unless (display-graphic-p))
  (dolist (style '(continuous section-wrap section-stop))
    (save-window-excursion
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (local-set-key (kbd "<f8>") #'emacsvox-test--navigation-menu)
        (let ((emacsvox-transient-navigation-style style)
              (emacsvox-transient-section-announcement-order 'by-movement)
              (emacsvox-transient-verbose-descriptions nil)
              (transient-show-menu 0) speech cues boundary)
          (cl-letf (((symbol-function 'emacsvox-aural-submit)
                     (lambda (text &rest args)
                       (push text speech)
                       (push (mapcar #'emacsvox-aural-compatibility-action-value
                                     (plist-get args :compatibility-actions)) cues)
                       (should (eq (plist-get args :lane) 'main))
                       (should (eq (plist-get args :delivery-policy) 'replaceable))
                       (should (eq (plist-get args :interruption-policy) 'lane))))
                    ((symbol-function 'emacsvox-aural-submit-actions)
                     (lambda (&rest _) (setq boundary t))))
            (unwind-protect
                (progn
                  (execute-kbd-macro (kbd "<f8>"))
                  (transient--show)
                  (execute-kbd-macro (kbd "<down>"))
                  (should (equal (car speech) "First action. a."))
                  (setq speech nil cues nil)
                  (execute-kbd-macro (kbd "<right>"))
                  (should (equal speech '("Other actions. 2 of 2 sections.")))
                  (should (equal cues '((section))))
                  (let ((position (window-point transient--window)))
                    (execute-kbd-macro (kbd "C-u 0 <down>"))
                    (should (= position (window-point transient--window)))
                    (should (equal (car speech) "Third action. c.")))
                  (execute-kbd-macro (kbd "<left>"))
                  (should (equal (car speech) "Actions. 1 of 2 sections."))
                  (execute-kbd-macro (kbd "<down>"))
                  (should (equal (car speech) "Second action. b."))
                  (setq speech nil boundary nil)
                  (execute-kbd-macro (kbd "<down>"))
                  (pcase style
                    ('continuous
                     (should (equal speech '("Third action. c.")))
                     (should (equal (car cues) '(section)))
                     (execute-kbd-macro (kbd "<down>"))
                     (should (equal (car speech) "First action. a."))
                     (should (equal (car cues) '(repeat-start)))
                     (execute-kbd-macro (kbd "<up>"))
                     (should (equal (car speech) "Third action. c."))
                     (should (equal (car cues) '(repeat-start)))
                     (execute-kbd-macro (kbd "<up>"))
                     (should (equal (car speech) "Second action. b."))
                     (should (equal (car cues) '(section))))
                    ('section-wrap
                     (should (equal speech '("First action. a.")))
                     (should (equal (car cues) '(repeat-start))))
                    ('section-stop (should-not speech) (should boundary)))
                  (execute-kbd-macro (kbd "<right>"))
                  (with-selected-window transient--window
                    (should (equal (oref (button-get (button-at (point)) 'button-data) key) "c")))
                  ;; Activation still targets the selected first item.
                  (execute-kbd-macro (kbd "C-j"))
                  (should-not transient--prefix)
                  (should (equal (buffer-string) "")))
              (when transient--prefix (execute-kbd-macro (kbd "C-g"))))))))))

(ert-deftest emacsvox-transient-by-movement-retains-infix-values ()
  "Item-only speech retains the actual switch value, key, and selection cue."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (local-set-key (kbd "<f8>") #'emacsvox-test--feedback-menu)
      (let ((emacsvox-transient-section-announcement-order 'by-movement)
            (emacsvox-transient-verbose-descriptions nil)
            (transient-show-menu 0) speech cues)
        (cl-letf (((symbol-function 'emacsvox-aural-submit)
                   (lambda (text &rest args)
                     (push text speech)
                     (push (mapcar #'emacsvox-aural-compatibility-action-value
                                   (plist-get args :compatibility-actions)) cues))))
          (unwind-protect
              (progn
                (execute-kbd-macro (kbd "<f8>"))
                (transient--show)
                (execute-kbd-macro (kbd "<down>"))
                (should (equal (car speech) "Dry run, off. minus n."))
                (execute-kbd-macro (kbd "- n C-u 0 <down>"))
                (should (equal (car speech) "Dry run, on. minus n."))
                (should (equal (car cues) '(select-object))))
            (when transient--prefix (execute-kbd-macro (kbd "C-g")))))))))

(ert-deftest emacsvox-transient-invalid-map-preserves-emergency-feedback ()
  "An inconsistent menu keeps upstream diagnostics and return behavior."
  (let ((transient--transient-map nil)
        (emacsvox-speak-messages t)
        speech-enabled)
    (should (eq (emacsvox--advice-transient--invalid-around
                 (lambda (_)
                   (setq speech-enabled emacsvox-speak-messages)
                   'emergency-result)
                 "Unbound suffix")
                'emergency-result))
    (should speech-enabled)))

(ert-deftest emacsvox-transient-key-feedback-is-single-and-local ()
  "Real shortcuts and button activation speak values; invalid keys stay local."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (use-local-map (make-sparse-keymap))
      (local-set-key (kbd "<f8>") #'emacsvox-test--feedback-menu)
      (let ((transient-show-menu 0)
            (transient-values nil)
            (transient-history nil)
            (emacsvox-speak-messages t)
            (emacsvox-transient--announced-prefix nil)
            (emacsvox-transient--announced-stack nil)
            spoken messages)
        (cl-letf (((symbol-function 'emacsvox-aural-submit)
                   (lambda (content &rest _)
                     (push (substring-no-properties content) spoken)))
                  ((symbol-function 'emacsvox-aural-submit-actions) #'ignore)
                  ((symbol-function 'tts-stop) #'ignore)
                  ;; `ding' aborts keyboard macros before recovery can speak.
                  ((symbol-function 'ding) #'ignore)
                  ((symbol-function 'message)
                   (lambda (format-string &rest arguments)
                     (when (and emacsvox-speak-messages format-string)
                       (push (apply #'format format-string arguments) messages)))))
          (unwind-protect
              (progn
                (execute-kbd-macro (kbd "<f8>"))
                (transient--show)
                (setq spoken nil messages nil)
                (execute-kbd-macro (kbd "- n"))
                (should (equal spoken '("Dry run, on")))
                (should-not messages)
                ;; Navigate to the switch before activating its button.
                (execute-kbd-macro (kbd "<down>"))
                (should (string-match-p "Dry run, on" (car spoken)))
                (setq spoken nil)
                (execute-kbd-macro (kbd "C-j"))
                (should (equal spoken '("Dry run, off")))
                (setq spoken nil messages nil)
                (execute-kbd-macro (kbd "q"))
                (should (equal spoken '("q is not available here. Control G closes this menu.")))
                (should-not messages)
                (should transient--prefix)
                (message "An unrelated error")
                (should (equal messages '("An unrelated error"))))
            (when transient--prefix
              (execute-kbd-macro (kbd "C-g")))))))))

(ert-deftest emacsvox-transient-section-navigation-is-native ()
  "Section navigation presents the reached heading and its semantic identity."
  (save-window-excursion
    (with-temp-buffer
      (insert
       "Menu\n"
       (propertize "Options" 'face 'transient-heading)
       "\nChoice")
      (goto-char (point-min))
      (set-window-buffer (selected-window) (current-buffer))
      (let ((transient--window (selected-window))
            submissions)
        (cl-letf (((symbol-function 'emacsvox-aural-submit)
                   (lambda (content &rest arguments)
                     (push (cons content arguments) submissions))))
          (emacsvox-transient-next-section))
        (should (= (length submissions) 1))
        (should (equal (caar submissions) "Options. 1 of 1 section."))
        (should
         (equal
          (plist-get (cdar submissions) :facts)
          '(:role command-menu-item
            :command-menu-item-kind section
            :command-menu-action next-section
            :events (focus-entered))))
        (should (eq (emacsvox-aural-compatibility-action-value
                     (car (plist-get (cdar submissions) :compatibility-actions)))
                    'section))))))

(ert-deftest emacsvox-transient-section-navigation-skips-buttons-within-bounds ()
  "Skip excluded buttons without crossing an empty section into the next one."
  (save-window-excursion
    (with-temp-buffer
      (insert "Menu\n" (propertize "Options" 'face 'transient-heading) "\n")
      (insert-text-button "Unavailable" 'skip t)
      (insert "\n")
      (let ((destination (point)))
        (insert-text-button "Choice" 'action #'ignore)
        (insert "\n" (propertize "Empty" 'face 'transient-heading) "\n")
        (insert-text-button "Skipped" 'skip t)
        (insert "\n" (propertize "Later" 'face 'transient-heading) "\n")
        (insert-text-button "Later choice" 'action #'ignore)
        (goto-char (point-min))
        (set-window-buffer (selected-window) (current-buffer))
        (let ((transient--window (selected-window))
              (emacsvox-transient-section-announcement-order 'item-first)
              speech)
          (cl-letf (((symbol-function 'emacsvox-aural-submit)
                     (lambda (text &rest _) (push text speech))))
            (emacsvox-transient-next-section)
            (should (= (window-point transient--window) destination))
            (should (equal speech '("Choice Options. 1 of 3 sections.")))
            (emacsvox-transient-next-section)
            (should (equal (car speech) "Empty. 2 of 3 sections."))
            (with-selected-window transient--window
              (should-not (button-at (point))))))))))

(ert-deftest emacsvox-transient-section-navigation-keeps-mixed-face-heading-whole ()
  "Different formatting within a heading does not create extra section stops."
  (save-window-excursion
    (with-temp-buffer
      (insert (propertize "Arguments" 'face 'transient-heading) "\nOption\n"
              (propertize "Push " 'face 'transient-heading)
              (propertize "master" 'face 'font-lock-variable-name-face)
              (propertize " to" 'face '(transient-heading bold)) "\nDestination\n"
              (propertize "Configure" 'face 'transient-heading) "\nSettings")
      (goto-char (point-min))
      (set-window-buffer (selected-window) (current-buffer))
      (let ((transient--window (selected-window))
            spoken)
        (cl-letf (((symbol-function 'emacsvox-aural-submit)
                   (lambda (text &rest _) (push (substring-no-properties text) spoken))))
          (emacsvox-transient-next-section)
          (emacsvox-transient-next-section)
          (emacsvox-transient-previous-section)
          (emacsvox-transient-previous-section))
        (should (equal (nreverse spoken)
                       '("Push master to. 2 of 3 sections."
                         "Configure. 3 of 3 sections."
                         "Push master to. 2 of 3 sections."
                         "Arguments. 1 of 3 sections.")))))))

(ert-deftest emacsvox-transient-section-boundary-is-presented ()
  "Section navigation provides semantic failure feedback at a boundary."
  (save-window-excursion
    (with-temp-buffer
      (insert "No headings")
      (goto-char (point-max))
      (set-window-buffer (selected-window) (current-buffer))
      (let ((transient--window (selected-window))
            submissions)
        (cl-letf (((symbol-function 'emacsvox-aural-submit)
                   (lambda (text &rest arguments)
                     (push (cons text arguments) submissions))))
          (emacsvox-transient-next-section))
        (should (= (length submissions) 1))
        (should
         (equal
          (plist-get (cdar submissions) :facts)
          '(:role command-menu-item
            :command-menu-item-kind section
            :command-menu-action next-section
            :events (operation-failed))))))))

(ert-deftest emacsvox-transient-browse-mode-has-an-isolated-keymap ()
  "The browse mode must not mutate Transient's shared sticky keymap."
  (let ((sticky-next
         (lookup-key transient-sticky-map (kbd "M-n"))))
    (with-temp-buffer
      (emacsvox-transient-mode)
      (should (eq emacsvox-aural-module 'transient))
      (should-not (eq (current-local-map) transient-sticky-map))
      (should
       (eq
        (lookup-key (current-local-map) (kbd "M-n"))
        'emacsvox-transient-next-section)))
    (should
     (equal
      (lookup-key transient-sticky-map (kbd "M-n"))
      sticky-next))))

(ert-deftest emacsvox-transient-quiet-keeps-explicit-menu-feedback-audible ()
  "Quiet source speech must not hide the controls needed to restore it."
  (with-temp-buffer
    (setq-local tts-quiet t)
    (let ((emacsvox-use-icons nil) observed)
      (cl-letf (((symbol-function 'tts-speak)
                 (lambda (_text) (push tts-quiet observed))))
        (emacsvox-transient--submit-text
         "Restore speech" (emacsvox-transient--menu-facts 'restore) 'navigation)
        (should (equal observed '(nil)))
        (should tts-quiet)
        (tts-speak "Ordinary source speech")
        (should (equal observed '(t nil)))))))

(ert-deftest emacsvox-transient-quiet-menu-reader-restores-state-on-error ()
  "Explicit menu input is audible; errors and ordinary reads retain quiet state."
  (with-temp-buffer
    (setq-local tts-quiet t)
    (let ((transient--prefix nil))
      (should (emacsvox-transient--read (lambda () tts-quiet))))
    (let ((transient--prefix (transient-prefix :command #'ignore))
          (transient--window nil))
      (should-not (emacsvox-transient--read (lambda () tts-quiet)))
      (should-error (emacsvox-transient--read
                     (lambda () (should-not tts-quiet) (error "Cancelled input")))))
    (should tts-quiet)))

(ert-deftest emacsvox-transient-feedback-interrupts-main-speech ()
  "Navigation and state changes replace old feedback on the main lane."
  (with-temp-buffer
    (let ((emacsvox-use-icons nil))
      (cl-letf (((symbol-function 'tts-speak) #'ignore))
        (dolist (occasion '(navigation state-change))
          (let ((submission
                 (emacsvox-transient--submit-text
                  "Editing global defaults"
                  (emacsvox-transient--item-facts
                   'value 'settings-scope
                   (if (eq occasion 'navigation) 'focus-entered
                     'command-menu-value-changed))
                  occasion)))
            (should (eq (emacsvox-aural-submission-lane submission) 'main))
            (should (eq (emacsvox-aural-submission-delivery-policy submission)
                        'replaceable))
            (should (eq (emacsvox-aural-submission-replacement-key submission)
                        'speaker))
            (should (eq (emacsvox-aural-submission-interruption-policy submission)
                        'lane))))))))

(ert-deftest emacsvox-transient-action-feedback-interrupts-main-speech ()
  "Cue-only menu feedback has the same delivery policy as spoken feedback."
  (let (delivery)
    (cl-letf (((symbol-function 'emacsvox-aural--submit-actions)
               (lambda (&rest _)
                 (setq delivery
                       (list emacsvox-aural-submission-lane
                             emacsvox-aural-submission-delivery-policy
                             emacsvox-aural-submission-replacement-key
                             emacsvox-aural-submission-interruption-policy)))))
      (emacsvox-transient--submit-actions
       (emacsvox-transient--menu-facts 'toggle-common 'command-menu-value-changed)
       'state-change 'on))
    (should (equal delivery '(main replaceable speaker lane)))))

(ert-deftest emacsvox-transient-native-submission-honors-presentation-controls ()
  "Menu content independently honors cue, face-policy, and Voice Lock controls."
  (dolist (icons-enabled '(t nil))
    (dolist (face-presentation '(t nil))
      (dolist (voice-lock-enabled '(t nil))
        (with-temp-buffer
          (let ((emacsvox-aural-active-scheme 'default)
                (emacsvox-aural-enabled-feature-fragments nil)
                (emacsvox-aural-user-rules nil)
                (emacsvox-aural-session-rules nil)
                (emacsvox-aural-buffer-rules nil)
                (emacsvox-aural-presentation-history nil)
                (emacsvox-aural-presentation-history-limit 20)
                (emacsvox-aural--presentation-sequence 0)
                (emacsvox-aural--submission-sequence 0)
                (emacsvox-aural-plan-presented-hook nil)
                (emacsvox-use-icons icons-enabled)
                (emacsvox-aural-face-presentation-enabled
                 face-presentation)
                (voice-lock-mode voice-lock-enabled)
                events
                submission)
            (cl-letf
                (((symbol-function 'tts-speak)
                  (lambda (prepared)
                    (with-temp-buffer
                      (insert prepared)
                      (tts-audio-format (point-min) (point-max)))))
                 ((symbol-function 'emacsvox-queue-resource)
                  (lambda (_resource) (push 'cue events)))
                 ((symbol-function 'tts-voice-reset-code)
                  (lambda () "RESET"))
                 ((symbol-function 'tts--protocol-queue-code) #'ignore)
                 ((symbol-function 'tts--protocol-queue-text)
                  (lambda (text) (push (list 'text text) events)))
                 ((symbol-function 'tts--protocol-silence) #'ignore))
              (setq
               submission
               (emacsvox-transient--submit-text
                (propertize "Options" 'face 'transient-heading)
                (emacsvox-transient--menu-facts
                 'show 'command-menu-opened)
                'navigation
                'open-object)))
            (should (emacsvox-aural-submission-p submission))
            (should
             (equal
              (nreverse events)
              (if icons-enabled
                  '(cue (text "Options"))
                '((text "Options")))))
            (should (= (length emacsvox-aural-presentation-history) 1))
            (let* ((plan
                    (car
                     (emacsvox-aural-submission-plans submission)))
                   (context
                    (emacsvox-aural-concrete-plan-context plan))
                   (content
                    (emacsvox-aural-concrete-plan-content plan)))
              (should (eq (plist-get context :module) 'transient))
              (should
               (eq
                (plist-get context :icons-enabled)
                icons-enabled))
              (should
               (eq
                (plist-get context :face-presentation-enabled)
                face-presentation))
              (should
               (eq
                (plist-get context :voice-lock-enabled)
                voice-lock-enabled))
              (should
               (equal
                (mapcar
                 #'emacsvox-aural-concrete-action-cue
                 (emacsvox-aural-concrete-plan-before plan))
                (and icons-enabled '(open-object))))
              (should
               (eq
                (emacsvox-aural-concrete-content-voice-request content)
                (if voice-lock-enabled 'lighten 'default))))))))))

(ert-deftest emacsvox-transient-browse-section-navigation-stays-in-browser ()
  "Browse-buffer section movement must not jump into a live menu window."
  (save-window-excursion
    (let ((menu-buffer (generate-new-buffer " *Transient menu test*")))
      (unwind-protect
          (with-temp-buffer
            (insert
             "Menu\n"
             (propertize "Browse section" 'face 'transient-heading))
            (goto-char (point-min))
            (emacsvox-transient-mode)
            (set-window-buffer (selected-window) (current-buffer))
            (let ((transient--window
                   (display-buffer
                    menu-buffer
                    '((display-buffer-pop-up-window))))
                  submissions)
              (cl-letf (((symbol-function 'emacsvox-aural-submit)
                         (lambda (content &rest _)
                           (push content submissions))))
                (emacsvox-transient-next-section))
              (should (equal submissions '("Browse section. 1 of 1 section.")))
              (should (eq (window-buffer (selected-window))
                          (current-buffer)))))
        (kill-buffer menu-buffer)))))

(ert-deftest emacsvox-transient-review-preserves-focus-and-refreshes-values ()
  "Review words and boundaries without moving focus or retaining stale values."
  (save-window-excursion
    (with-temp-buffer
      (let* ((object (transient-suffix :key "w" :description "Pulse width: 50 percent"
                                      :command #'ignore))
             (transient--prefix (transient-prefix :command #'ignore))
             (emacsvox-transient-verbose-descriptions nil)
             (transient--window (selected-window))
             spoken)
        (insert-text-button "w Pulse width: 50 percent" 'button-data object)
        (goto-char (point-min))
        (set-window-buffer transient--window (current-buffer))
        (cl-letf (((symbol-function 'emacsvox-aural-submit)
                   (lambda (text &rest arguments)
                     (should (eq (plist-get arguments :lane) 'main))
                     (should (eq (plist-get arguments :delivery-policy) 'replaceable))
                     (should (eq (plist-get arguments :interruption-policy) 'lane))
                     (push text spoken))))
          (emacsvox-transient--review-next-word 1)
          (emacsvox-transient--review-next-word 1)
          (emacsvox-transient--review-word)
          (emacsvox-transient--review-previous-word 1)
          (emacsvox-transient--review-previous-word 1)
          (should (equal (reverse spoken) '("Pulse" "width:" "width:" "Pulse" "Start of item.")))
          (emacsvox-transient--review-previous-word 1)
          (should (equal (car spoken) "Start of item."))
          (emacsvox-transient--review-next-word 1)
          (should (equal (car spoken) "Pulse"))
          (emacsvox-transient--repeat-item)
          (should (equal (car spoken) "Pulse width: 50 percent. w."))
          (emacsvox-transient--review-next-word 1)
          (should (equal (car spoken) "Pulse"))
          (emacsvox-transient--review-next-word 4)
          (should (equal (car spoken) "w."))
          (emacsvox-transient--review-next-word 1)
          (should (equal (car spoken) "End of item."))
          (emacsvox-transient--review-word)
          (should (equal (car spoken) "End of item."))
          (emacsvox-transient--review-next-word 1)
          (should (equal (car spoken) "End of item."))
          (emacsvox-transient--review-previous-word 1)
          (should (equal (car spoken) "w."))
          (emacsvox-transient--review-beginning)
          (should (equal (car spoken) "Start of item."))
          (emacsvox-transient--review-next-word 1)
          (should (equal (car spoken) "Pulse"))
          (emacsvox-transient--review-end)
          (should (equal (car spoken) "End of item."))
          (emacsvox-transient--review-previous-word 1)
          (should (equal (car spoken) "w."))
          (oset object description "Pulse width: 55 percent")
          (emacsvox-transient--review-next-word 1)
          (should (equal (car spoken) "Pulse"))
          (emacsvox-transient--review-next-word 2)
          (should (equal (car spoken) "55"))
          (setq transient--prefix (transient-prefix :command #'ignore))
          (emacsvox-transient--review-next-word 1)
          (should (equal (car spoken) "Pulse"))
          (emacsvox-transient--review-next-word 2)
          (emacsvox-transient--speak-button)
          (emacsvox-transient--review-next-word 1)
          (should (equal (car spoken) "Pulse"))
          (should (= (point) (point-min)))
          (should (eq (button-get (button-at (point)) 'button-data) object)))))))

(ert-deftest emacsvox-transient-review-preserves-menu-shortcuts ()
  "A menu's own review-key suffix keeps precedence over review bindings."
  (let* ((object (transient-suffix :key "M-f" :command #'ignore))
         (transient--prefix (transient-prefix :command #'ignore))
         (transient--suffixes
          (cons object (mapcar (lambda (key) (transient-suffix :key key :command #'ignore))
                               '("C-f" "C-a" "C-e" "C-c w" "RET"))))
         (transient--editp nil)
         (map (transient--make-transient-map)))
    (should (eq (lookup-key map (kbd "M-f")) #'ignore))
    (should (eq (lookup-key map (kbd "C-f")) #'ignore))
    (dolist (key '("C-a" "C-e" "C-c w"))
      (should (eq (lookup-key map (kbd key)) #'ignore)))
    (should (eq (lookup-key transient-popup-navigation-map (kbd "C-a"))
                #'emacsvox-transient--review-beginning))
    (should (eq (lookup-key transient-popup-navigation-map (kbd "C-e"))
                #'emacsvox-transient--review-end))
    (should (eq (lookup-key map (kbd "C-b")) #'emacsvox-transient--review-previous-character))
    (should (eq (lookup-key map (kbd "M-b")) #'emacsvox-transient--review-previous-word))
    (should (eq (lookup-key map (kbd "C-c l")) #'emacsvox-transient--repeat-item))
    (let* ((transient--transient-map map)
           (help (emacsvox-transient--review-help)))
      (dolist (key '("M-f" "C-f" "C-a" "C-e" "C-c w"))
        (should-not (string-match-p (concat "^" (regexp-quote key) ":") help)))
      (dolist (key '("M-b" "C-b" "C-c l" "C-c c"))
        (should (string-match-p (concat "^" (regexp-quote key) ":") help)))
      (let ((navigation (emacsvox-transient--navigation-help)))
        (should-not (string-match-p "^RET:" navigation))
        (should (string-match-p "^C-j: Activate" navigation))))))

(ert-deftest emacsvox-transient-review-characters-share-word-position ()
  "Character review names punctuation and shares position with word review."
  (save-window-excursion
    (with-temp-buffer
      (let* ((object (transient-suffix :key "x" :description "N 5% é" :command #'ignore))
             (transient--prefix (transient-prefix :command #'ignore))
             (emacsvox-transient-verbose-descriptions nil)
             (emacsvox-delayed-phonetic-mode nil)
             (tts-unicode-untouched-charsets '(ascii))
             (transient--window (selected-window))
             spoken)
        (insert-text-button "x N 5% é" 'button-data object)
        (goto-char (point-min))
        (set-window-buffer transient--window (current-buffer))
        (cl-letf (((symbol-function 'tts-stop) #'ignore)
                  ((symbol-function 'tts-letter) (lambda (text) (push text spoken)))
                  ((symbol-function 'tts-speak) (lambda (text) (push (string-trim text) spoken)))
                  ((symbol-function 'emacsvox-aural-submit)
                   (lambda (text &rest args)
                     (should (eq (plist-get args :delivery-policy) 'replaceable))
                     (should (eq (plist-get args :interruption-policy) 'lane))
                     (push text spoken))))
          (emacsvox-transient--review-next-character 1)
          (emacsvox-transient--review-next-character 1)
          (emacsvox-transient--review-next-character 1)
          (emacsvox-transient--review-word)
          (emacsvox-transient--review-next-character 1)
          (emacsvox-transient--review-character)
          (should (equal (reverse spoken) '("N" "space" "5" "5%" "percent" "percent")))
          (emacsvox-transient--review-next-word 1)
          (should (equal (car spoken) "é."))
          (emacsvox-transient--review-character)
          (should (string-match-p "e.*acute" (car spoken)))
          (emacsvox-transient--review-next-character 1)
          (should (equal (car spoken) "dot"))
          (emacsvox-transient--review-previous-character 1)
          (should (string-match-p "e.*acute" (car spoken)))
          (emacsvox-transient--review-previous-word 1)
          (emacsvox-transient--review-character)
          (should (equal (car spoken) "5"))
          (emacsvox-transient--repeat-item)
          (emacsvox-transient--review-previous-character 1)
          (should (equal (car spoken) "N"))
          (emacsvox-transient--review-previous-character 1)
          (should (equal (car spoken) "Start of item."))
          (emacsvox-transient--review-previous-character 1)
          (should (equal (car spoken) "Start of item."))
          (emacsvox-transient--review-next-character 1)
          (should (equal (car spoken) "N"))
          (emacsvox-transient--review-next-character 9)
          (should (equal (car spoken) "dot"))
          (emacsvox-transient--review-next-character 1)
          (should (equal (car spoken) "End of item."))
          (emacsvox-transient--review-character)
          (should (equal (car spoken) "End of item."))
          (emacsvox-transient--review-next-character 1)
          (should (equal (car spoken) "End of item."))
          (emacsvox-transient--review-previous-character 1)
          (should (equal (car spoken) "dot"))
          (emacsvox-transient--review-beginning)
          (should (equal (car spoken) "Start of item."))
          (emacsvox-transient--review-next-character 1)
          (should (equal (car spoken) "N"))
          (emacsvox-transient--review-end)
          (should (equal (car spoken) "End of item."))
          (emacsvox-transient--review-previous-character 1)
          (should (equal (car spoken) "dot"))
          (oset object description "New value")
          (emacsvox-transient--review-next-character 1)
          (should (equal (car spoken) "N"))
          (should (= (point) (point-min)))
          (should (eq (button-get (button-at (point)) 'button-data) object)))))))

(ert-deftest emacsvox-transient-setup-uses-emacs-31-settings ()
  "Transient setup uses the current Emacs 31 menu setting names."
  (should transient-enable-menu-navigation)
  (should (eq transient-show-menu t)))

(ert-deftest emacsvox-transient-face-inventory-is-current ()
  "Every current Transient face should have an explicit voice."
  (let ((configured
         (sort
          (mapcar #'car emacsvox-transient--face-voice-map)
          (lambda (a b) (string< (symbol-name a) (symbol-name b)))))
        (current
         (sort
          (seq-filter
           (lambda (face)
             (string-prefix-p "transient-" (symbol-name face)))
           (face-list))
          (lambda (a b) (string< (symbol-name a) (symbol-name b))))))
    (should (equal configured current))
    (should (= (length configured) 23))
    (should
     (= (length configured)
        (length (delete-dups (copy-sequence configured)))))))

(ert-deftest emacsvox-transient-face-voices-are-explicit ()
  "Current Transient faces should resolve to their declared personalities."
  (dolist (entry emacsvox-transient--face-voice-map)
    (should
     (eq
      (voice-setup-get-voice-for-face (car entry))
      (cadr entry)))))

(ert-deftest emacsvox-transient-common-commands-report-once-from-menu ()
  "Use each active command's cue, including when Transient wraps it."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (use-local-map (make-sparse-keymap))
      (local-set-key (kbd "<f8>") #'emacsvox-test--feedback-menu)
      (let ((transient-show-menu t)
            (transient-show-common-commands nil)
            (transient-history nil) (transient-values nil)
            (transient-save-history nil)
            (emacsvox-transient-verbose-descriptions nil)
            cues spoken)
        (cl-letf (((symbol-function 'emacsvox-aural-submit-actions)
                   (lambda (&rest args)
                     (dolist (action (plist-get args :compatibility-actions))
                       (push (emacsvox-aural-compatibility-action-value action) cues))))
                  ((symbol-function 'emacsvox-aural-submit)
                   (lambda (text &rest _) (push text spoken))))
          (unwind-protect
              (progn
                (execute-kbd-macro (kbd "<f8>"))
                (dolist (entry '(("C-x t" on) ("C-x t" off) ("C-x a" on) ("C-x a" off)))
                  (setq cues nil)
                  (execute-kbd-macro (kbd (car entry)))
                  (should (equal cues (cdr entry))))
                (oset transient--prefix history '(nil ("--dry-run")))
                (oset transient--prefix history-pos 0)
                (setq spoken nil)
                (execute-kbd-macro (kbd "C-M-p"))
                (should (equal (oref transient--prefix value) '("--dry-run")))
                (should (equal spoken '("--dry-run")))
                (execute-kbd-macro (kbd "C-M-n"))
                (should (equal spoken '("No arguments" "--dry-run")))
                (setq spoken nil cues nil)
                (transient-toggle-common)
                (should-not cues)
                (should-not spoken))
            (when transient--prefix (execute-kbd-macro (kbd "C-q")))))))))

(defun emacsvox-test--transient-apply-preset ()
  "Set the menu to a dry run."
  (interactive)
  (transient-prefix-set '("--dry-run")))

(transient-define-prefix emacsvox-test--preset-menu ()
  "Choose a preset."
  ["Options" ("-n" "Dry run" "--dry-run")]
  ["Presets" ("p" "Preview" emacsvox-test--transient-apply-preset :transient t)])

(ert-deftest emacsvox-transient-show-and-preset-use-real-commands ()
  "Show repeats the menu and a preset reports its value under its own name."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (use-local-map (make-sparse-keymap))
      (local-set-key (kbd "<f8>") #'emacsvox-test--preset-menu)
      (let ((transient-show-menu t)
            (transient-history nil) (transient-values nil) (transient-save-history nil))
        (unwind-protect
            (progn
              (execute-kbd-macro (kbd "<f8>"))
              (let ((show (emacsvox-test--command-output
                           (lambda () (interactive) (execute-kbd-macro (kbd "C-t")))))
                    (preset (emacsvox-test--command-output
                             (lambda () (interactive) (execute-kbd-macro (kbd "p"))))))
                (should (string-search "Choose a preset" (car show)))
                (should (equal (transient-get-value) '("--dry-run")))
                (should (string-search "dry-run" (car preset)))
                (should (string-search "emacsvox-test--transient-apply-preset"
                                       (prin1-to-string (cadr preset))))))
          (when transient--prefix (execute-kbd-macro (kbd "C-q"))))))))

(ert-deftest emacsvox-transient-menu-copy-checks-filter-result ()
  "Report a real copy or a refusal without importing a clipboard entry."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (use-local-map (make-sparse-keymap))
      (local-set-key (kbd "<f8>") #'emacsvox-test--feedback-menu)
      (let* ((transient-show-menu t)
             (transient-history nil) (transient-values nil) (transient-save-history nil)
             (transient-map (copy-keymap transient-map))
             (kill-ring '("Existing")) (kill-ring-yank-pointer kill-ring)
             (kill-transform-function (lambda (_) nil))
             (interprogram-cut-function nil) (interprogram-paste-function nil)
             (copy (lambda () (interactive) (execute-kbd-macro (kbd "<f11>")))))
        (keymap-set transient-map "<f11>" #'transient-copy-menu-text)
        (unwind-protect
            (progn
              (execute-kbd-macro (kbd "<f8>"))
              (let ((wire (car (emacsvox-test--isolated-copy-output copy))))
                (should (equal kill-ring '("Existing")))
                (should (string-search "Nothing copied" wire))
                (should-not (string-search "/yank-object." wire)))
              (setq kill-transform-function nil)
              (let ((wire (car (emacsvox-test--isolated-copy-output copy))))
                (should (string-search "Dry run" (car kill-ring)))
                (should (string-search "Transient menu copied" wire))
                (should (string-search "/yank-object." wire))))
          (when transient--prefix (execute-kbd-macro (kbd "C-q"))))))))

(ert-deftest emacsvox-transient-suspend-browses-current-menu-and-returns ()
  "Control Z snapshots this menu even before the display delay expires."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (use-local-map (make-sparse-keymap))
      (local-set-key (kbd "<f8>") #'emacsvox-test--feedback-menu)
      (insert "Draft")
      (let ((origin (current-buffer)) (window (selected-window))
            (transient-history nil) (transient-values nil) (transient-save-history nil)
            (transient--stack nil) (transient-show-menu t)
            (emacsvox-transient--announced-prefix nil)
            (emacsvox-transient-cache "Earlier menu"))
        (unwind-protect
            (dolist (delay '(t 120))
              (setq transient-show-menu delay emacsvox-transient-cache "Earlier menu")
              (execute-kbd-macro (kbd "<f8>"))
              (should (eq (window-live-p transient--window) (eq delay t)))
              (should (eq (key-binding (kbd "C-z")) 'transient-suspend))
              (let ((wire (car (emacsvox-test--command-output
                                (lambda () (interactive) (execute-kbd-macro (kbd "C-z")))))))
                (should (eq major-mode 'emacsvox-transient-mode))
                (should (string-search "/close-object." wire))
                (should-not (string-search "/open-object." wire)))
              (should-not transient--prefix)
              (should transient--stack)
              (should (string-search "Dry run" (buffer-string)))
              (should-not (string-search "Earlier menu" (buffer-string)))
              (should-not (text-property-not-all (point-min) (point-max) 'button-data nil))
              (should-not (next-button (point-min) t))
              (should (eq (key-binding "r") 'transient-resume))
              (execute-kbd-macro "r")
              (should (eq (current-buffer) origin))
              (should (eq (selected-window) window))
              (should (eq (oref transient--prefix command) 'emacsvox-test--feedback-menu))
              (execute-kbd-macro (kbd "C-q"))
              (should (equal (buffer-string) "Draft"))
              (should (= (point) (point-max))))
          (when transient--prefix (execute-kbd-macro (kbd "C-q"))))))))

(ert-deftest emacsvox-transient-resume-keeps-selected-command ()
  "Return to the same command from suspension and the Help overview."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (use-local-map (make-sparse-keymap))
      (local-set-key (kbd "<f8>") #'emacsvox-test--navigation-menu)
      (let ((origin (current-buffer)) (transient-show-menu t)
            (transient-history nil) (transient-values nil) (transient-save-history nil)
            (emacsvox-transient-verbose-descriptions nil)
            (emacsvox-transient-navigation-style 'section-wrap))
        (unwind-protect
            (dolist (keys '(("C-z" "r") ("? ?" "q")))
              (execute-kbd-macro (kbd "<f8> <down> <down>"))
              (should (eq (key-binding (kbd "C-z")) 'transient-suspend))
              (execute-kbd-macro (kbd (car keys)))
              (should (eq major-mode 'emacsvox-transient-mode))
              (let ((wire (car (emacsvox-test--command-output
                                (lambda () (interactive) (execute-kbd-macro (cadr keys)))))))
                (should (eq (current-buffer) origin))
                (should (window-live-p transient--window))
                (with-selected-window transient--window
                  (should (button-at (point)))
                  (should (string-search "Second action" (button-label (button-at (point))))))
                (should (string-search "Second action" wire)))
              (execute-kbd-macro (kbd "C-q")))
          (when transient--prefix (execute-kbd-macro (kbd "C-q"))))))))

(ert-deftest emacsvox-transient-preset-protects-compound-values ()
  "Read visible arguments live, withhold masked fields and retain public neighbours."
  (require 'emacsvox-test-speech)
  (let ((marked (propertize "Peach" 'secret t))
        (masked (propertize "Quince" 'emacsvox-aural--password-source 'concealed-text))
        (muted (propertize "Mango" 'personality 'inaudible))
        (voice-lock-mode t))
    (dolist (value (list (list "Pears" (cons "spice" marked) (vector masked) (list muted))
                         (list "Pears" (vector marked) (cons "fruit" masked))
                         (cons "Pears" marked)))
      (let ((out (emacsvox-test--command-output
                  (lambda () (interactive)
                    (let ((ems--interactive-fn-name 'sample-preset))
                      (emacsvox--advice-transient-prefix-set-after value))))))
        (emacsvox-test--check-live-only out "Peach")
        (should (string-search "Pears" (car out)))
        (should (string-search "Pears" (nth 2 out)))
        (should-not (string-search "Quince" (prin1-to-string out)))
        (should-not (string-search "Mango" (car out)))))))

(ert-deftest emacsvox-transient-review-tracks-marks-on-unchanged-words ()
  "Apply current marks, masks and mutes when reviewing the same item."
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let* ((description (copy-sequence "Yacht Pears"))
             (item (transient-suffix :key "x" :description description :command #'ignore))
             (transient--window (selected-window))
             (transient--prefix (transient-prefix :command #'ignore))
             (emacsvox-transient-verbose-descriptions nil)
             (voice-lock-mode t)
             (review (lambda () (emacsvox-test--command-output
                                 #'emacsvox-transient--review-word))))
        (insert-text-button "x Yacht Pears" 'button-data item)
        (goto-char (point-min))
        (should (string-search "Yacht" (nth 2 (funcall review))))
        (put-text-property 0 5 'secret t description)
        (emacsvox-test--check-live-only (funcall review) "Yacht")
        (put-text-property 0 5 'emacsvox-aural--password-source 'concealed-text description)
        (should-not (string-search "Yacht" (prin1-to-string (funcall review))))
        (set-text-properties 0 5 '(personality inaudible) description)
        (should-not (string-search "Yacht" (car (funcall review))))
        (let ((voice-lock-mode nil))
          (should (string-search "Yacht" (car (funcall review)))))
        (set-text-properties 0 5 '(invisible t) description)
        (should (string-search "Pears" (car (funcall review))))))))

(ert-deftest emacsvox-transient-review-protects-rendered-menu-words ()
  "Read the displayed label with its own marks during navigation and review."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let* ((item (transient-suffix :key "x" :description "Yacht Pears" :command #'ignore))
             (transient--window (selected-window))
             (transient--prefix (transient-prefix :command #'ignore))
             (emacsvox-transient-verbose-descriptions nil)
             (voice-lock-mode t))
        (insert-text-button "x Yacht Pears" 'button-data item)
        (goto-char (point-min))
        (let ((mark (make-overlay 3 8)))
          (overlay-put mark 'secret t)
          (dolist (command (list (lambda () (interactive) (emacsvox-transient--speak-button))
                                 #'emacsvox-transient--repeat-item
                                 #'emacsvox-transient--review-word))
            (emacsvox-test--check-live-only (emacsvox-test--command-output command) "Yacht"))
          (overlay-put mark 'personality 'inaudible)
          (let ((wire (car (emacsvox-test--command-output #'emacsvox-transient--repeat-item))))
            (should (string-search "Pears" wire))
            (should-not (string-search "Yacht" wire)))
          (delete-overlay mark))
        (put-text-property 3 8 'emacsvox-aural--password-source 'concealed-text)
        (let ((out (emacsvox-test--command-output #'emacsvox-transient--repeat-item)))
          (should (string-search "Pears" (car out)))
          (should-not (string-search "Yacht" (prin1-to-string out))))))))

(ert-deftest emacsvox-transient-review-letters-protect-delayed-phonetics ()
  "Carry a reviewed letter's recording policy into its phonetic name."
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let* ((description (propertize "Y%" 'secret t))
             (item (transient-suffix :key "x" :description description :command #'ignore))
             (transient--window (selected-window))
             (transient--prefix (transient-prefix :command #'ignore))
             (emacsvox-transient-verbose-descriptions nil)
             (emacsvox-delayed-phonetic-mode t)
             (emacsvox--delayed-phonetic-request nil)
             (emacsvox--delayed-phonetic-timer nil)
             (voice-lock-mode t)
             (read-letter
              (lambda () (interactive)
                (emacsvox-transient--review-character)
                (when emacsvox--delayed-phonetic-request
                  (cl-letf (((symbol-function 'input-pending-p) #'ignore))
                    (emacsvox--delayed-phonetic-announce emacsvox--delayed-phonetic-request))))))
        (insert-text-button "x Y%" 'button-data item)
        (goto-char (point-min))
        (unwind-protect
            (progn
              (emacsvox-test--check-live-only
               (emacsvox-test--command-output read-letter) "Yankee")
              (emacsvox-test--check-live-only
               (emacsvox-test--command-output #'emacsvox-transient--review-next-character)
               "percent")
              (put-text-property 0 2 'personality 'inaudible description)
              (emacsvox-transient--repeat-item)
              (should-not (string-search "Yankee" (car (emacsvox-test--command-output read-letter))))
              (should-not
               (string-search "percent"
                              (car (emacsvox-test--command-output
                                    #'emacsvox-transient--review-next-character)))))
          (emacsvox--delayed-phonetic-cancel))))))

(provide 'emacsvox-transient-tests)
;;; emacsvox-transient-tests.el ends here

;;; emacsvox-core-migration-tests.el --- Core advice migration tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Native-registration coverage for migrated core movement and editing advice.
;; `emacsvox-mail-tests' loads the core advice source before this file.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'button)
(require 'emacsvox-advice)
(require 'emacsvox-speak)
(require 'emacsvox-aural-provider-workflows)

(ert-deftest emacsvox-core-kill-buffer-announces-destination-after-cleanup ()
  "Nested cleanup kills must not announce the buffer still being closed."
  (dolist (command '(kill-buffer kill-current-buffer))
    (save-window-excursion
      (let ((source (generate-new-buffer "*kill-source*"))
            (helper (generate-new-buffer " *kill-helper*"))
            (destination (generate-new-buffer "*kill-destination*"))
            events)
        (unwind-protect
            (progn
              (switch-to-buffer destination)
              (switch-to-buffer source)
              (add-hook 'kill-buffer-hook (lambda () (kill-buffer helper)) nil t)
              (cl-letf (((symbol-function 'emacsvox-icon)
                         (lambda (icon) (push icon events)))
                        ((symbol-function 'tts-stop) #'ignore)
                        ((symbol-function 'emacsvox-speak-mode-line)
                         (lambda (&rest _)
                           (push (window-buffer (selected-window)) events))))
                (if (eq command 'kill-buffer)
                    (should (funcall-interactively command source))
                  (funcall-interactively command)))
              (should-not (buffer-live-p source))
              (should-not (buffer-live-p helper))
              (should (eq (window-buffer (selected-window)) destination))
              (should (equal (nreverse events) (list 'close-object destination))))
          (dolist (buffer (list source helper destination))
            (when (buffer-live-p buffer) (kill-buffer buffer))))))))

(ert-deftest emacsvox-core-kill-buffer-cancellation-and-internal-kills-are-silent ()
  "Cancelled and programmatic kills must not announce a buffer close."
  (dolist (command '(kill-buffer kill-current-buffer))
    (save-window-excursion
      (let ((source (generate-new-buffer "*kill-cancelled*"))
            (helper (generate-new-buffer " *kill-query-helper*"))
            events)
        (unwind-protect
            (progn
              (switch-to-buffer source)
              (add-hook 'kill-buffer-query-functions
                        (lambda () (kill-buffer helper) nil) nil t)
              (cl-letf (((symbol-function 'emacsvox-icon)
                         (lambda (icon) (push icon events)))
                        ((symbol-function 'tts-stop)
                         (lambda (&rest _) (push 'stop events)))
                        ((symbol-function 'emacsvox-speak-mode-line)
                         (lambda (&rest _) (push 'speech events))))
                (should-not (if (eq command 'kill-buffer)
                                (funcall-interactively command source)
                              (call-interactively command)))
                (should (eq source (window-buffer)))
                (should-not (buffer-live-p helper))
                (should-not events)
                (setq-local kill-buffer-query-functions nil)
                (should (funcall command))
                (should-not (buffer-live-p source))
                (should-not events)))
          (dolist (buffer (list source helper))
            (when (buffer-live-p buffer)
              (with-current-buffer buffer (setq kill-buffer-query-functions nil))
              (kill-buffer buffer))))))))

(ert-deftest emacsvox-core-word-and-character-movement-use-navigation ()
  "Real movement commands label their output without changing direct reading."
  (with-temp-buffer
    (insert (propertize "Voice mapping" 'emacsvox-aural-facts
                        '(:role aural-interface :visibility folded)
                        'emacsvox-aural-module 'aural-tools))
    (let ((emacsvox-aural-submission-occasion nil)
          (emacsvox-aural-submission-context nil)
          (tts-stop-immediately nil)
          events)
      (cl-labels ((capture (text)
                   (let ((context (emacsvox-aural-capture-context)))
                     (emacsvox-aural-prepare-text text nil context)
                     (push (list (substring-no-properties text)
                                 (plist-get context :occasion)) events))))
        (cl-letf (((symbol-function 'tts-speak) #'capture)
                  ((symbol-function 'tts-letter) #'capture)
                  ((symbol-function 'emacsvox-icon) #'ignore))
          (dolist (case '((backward-word 6 "Voice") (left-word 6 "Voice")
                          (forward-word 1 "mapping") (right-word 1 "mapping")
                          (forward-char 1 "o") (right-char 1 "o")
                          (backward-char 2 "V") (left-char 2 "V")))
            (ert-info ((format "%s" (car case)))
              (goto-char (cadr case))
              (setq events nil)
              (funcall-interactively (car case) 1)
              (should (equal events (list (list (caddr case) 'navigation))))
              (should-not emacsvox-aural-submission-occasion)))
          ;; Helpers still support ordinary reading and explicit caller intent.
          (goto-char 1)
          (setq events nil)
          (emacsvox-speak-word)
          (should (equal events '(("Voice" continuous))))
          (let ((emacsvox-aural-submission-occasion 'inspection))
            (emacsvox-speak-word)
            (should (equal (car events) '("Voice" inspection))))
          ;; Internal movement used by reading must remain silent.
          (setq events nil)
          (forward-word 1)
          (backward-word 1)
          (should-not events))))))

(ert-deftest emacsvox-core-structural-movement-and-scrolling-use-navigation ()
  "Movement feedback is navigation; separate progress notices keep their lane."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert "One sentence.  Another sentence.\n\nSecond paragraph.\n\f\nLast page.\n")
      (dotimes (_ 80) (insert "More text for scrolling.\n"))
      (let ((emacsvox-aural-submission-occasion nil)
            (emacsvox-aural-submission-context nil)
            (emacsvox-speak-voice-annotated-paragraphs t)
            events notices)
        (cl-letf (((symbol-function 'tts-speak)
                   (lambda (text)
                     (push (list text (plist-get (emacsvox-aural-capture-context) :occasion)) events)))
                  ((symbol-function 'emacsvox-icon) #'ignore)
                  ((symbol-function 'tts-notify)
                   (lambda (&rest _) (push emacsvox-aural-submission-occasion notices))))
          (dolist (case '((forward-sentence 1) (backward-sentence 30)
                          (forward-paragraph 1) (backward-paragraph 50)
                          (forward-page 1) (backward-page 65)
                          (forward-sexp 1) (backward-sexp 4)
                          (scroll-up 1) (scroll-up-command 1)
                          (scroll-down 1000) (scroll-down-command 1000)))
            (ert-info ((format "%s" (car case)))
              (goto-char (cadr case))
              (set-window-start (selected-window) (if (> (point) 900) 700 1))
              (setq events nil notices nil)
              (funcall-interactively (car case) 1)
              (should events)
              (should (cl-every (lambda (event) (eq (cadr event) 'navigation)) events))
              (should (cl-every #'null notices))
              (should-not emacsvox-aural-submission-occasion)))
          (erase-buffer)
          (insert "Before ")
          (insert-text-button "Button" 'action #'ignore)
          (insert " After")
          (dolist (case '((forward-button 1) (backward-button 20)))
            (goto-char (min (cadr case) (point-max)))
            (setq events nil)
            (funcall-interactively (car case) 1)
            (should (equal events '(("Button" navigation)))))
          (goto-char 1)
          (setq events nil)
          (emacsvox-speak-region (point-min) (point-max))
          (should (eq (cadar events) 'continuous)))))))

(defconst emacsvox-test--core-after-targets
  '(next-line previous-line
    beginning-of-visual-line end-of-visual-line
    next-logical-line previous-logical-line
    delete-indentation back-to-indentation
    lisp-indent-line goto-line goto-line-relative
    left-char right-char backward-char forward-char
    forward-word right-word backward-word left-word
    beginning-of-buffer end-of-buffer
    tab-to-tab-stop reindent-then-newline-and-indent
    indent-sexp indent-pp-sexp indent-relative
    backward-sentence forward-sentence
    forward-paragraph backward-paragraph
    forward-list backward-list up-list backward-up-list down-list
    scroll-up scroll-down scroll-up-command scroll-down-command
    scroll-up-line scroll-down-line
    find-file-other-window
    shrink-window shrink-window-if-larger-than-buffer balance-windows)
  "Core commands migrated with generated native after advice.")

(defconst emacsvox-test--core-before-targets
  '(start-kbd-macro recenter-top-bottom recenter)
  "Core commands migrated with generated native before advice.")

(defconst emacsvox-test--core-direct-advice
  '((kill-buffer :around emacsvox--advice-kill-buffer-around)
    (kill-current-buffer :around emacsvox--advice-kill-buffer-around)
    (quit-window :around emacsvox--advice-quit-window-around)
    (switch-to-prev-buffer :around emacsvox--advice-select-buffer-around)
    (switch-to-next-buffer :around emacsvox--advice-select-buffer-around)
    (switch-to-buffer :around emacsvox--advice-select-buffer-around)
    (switch-to-buffer-other-window :around emacsvox--advice-select-buffer-around)
    (switch-to-buffer-other-frame :around emacsvox--advice-select-buffer-around)
    (bury-buffer :around emacsvox--advice-select-buffer-around)
    (next-buffer :around emacsvox--advice-select-buffer-around)
    (previous-buffer :around emacsvox--advice-select-buffer-around)
    (delete-forward-char :around emacsvox--advice-delete-forward-char-around)
    (delete-char :around emacsvox--advice-delete-char-around)
    (backward-delete-char :around emacsvox--advice-backward-delete-char-around)
    (backward-delete-char-untabify :around
     emacsvox--advice-backward-delete-char-untabify-around)
    (delete-backward-char :around emacsvox--advice-delete-backward-char-around)
    (upcase-word :around emacsvox--advice-upcase-word-around)
    (downcase-word :around emacsvox--advice-downcase-word-around)
    (capitalize-word :around emacsvox--advice-capitalize-word-around)
    (forward-button :around emacsvox--advice-forward-button-around)
    (forward-page :around emacsvox--advice-page-around)
    (backward-page :around emacsvox--advice-page-around)
    (backward-button :around emacsvox--advice-backward-button-around)
    (forward-sexp :around emacsvox--advice-forward-sexp-around)
    (backward-sexp :around emacsvox--advice-backward-sexp-around)
    (beginning-of-defun :around emacsvox--advice-beginning-of-defun-around)
    (end-of-defun :around emacsvox--advice-end-of-defun-around)
    (insert-char :after emacsvox--advice-insert-char-after)
    (indent-for-tab-command :around emacsvox--advice-indent-for-tab-command-around)
    (indent-region :around emacsvox--advice-indent-region-around)
    (kill-word :around emacsvox--advice-kill-word-around)
    (backward-kill-word :around emacsvox--advice-backward-kill-word-around)
    (kill-sexp :around emacsvox--advice-kill-sexp-around)
    (kill-sentence :around emacsvox--advice-kill-sentence-around)
    (kill-line :around emacsvox--advice-kill-line-around)
    (kill-visual-line :around emacsvox--advice-kill-visual-line-around)
    (kill-whole-line :around emacsvox--advice-kill-whole-line-around)
    (delete-blank-lines :around emacsvox--advice-delete-blank-lines-around)
    (delete-horizontal-space :around emacsvox--advice-delete-space-around)
    (delete-all-space :around emacsvox--advice-delete-space-around)
    (kill-ring-save :after emacsvox--advice-kill-ring-save-after)
    (untabify :after emacsvox--advice-untabify-after)
    (other-window :around emacsvox--advice-other-window-around)
    (other-window-backward :around emacsvox--advice-other-window-around)
    (next-window-any-frame :around emacsvox--advice-other-window-around)
    (previous-window-any-frame :around emacsvox--advice-other-window-around)
    (next-multiframe-window :around emacsvox--advice-other-window-around)
    (previous-multiframe-window :around emacsvox--advice-other-window-around)
    (other-frame :around emacsvox--advice-other-window-around)
    (scroll-left :around emacsvox--advice-scroll-horizontal-around)
    (scroll-right :around emacsvox--advice-scroll-horizontal-around)
    (scroll-other-window :around emacsvox--advice-scroll-other-window-around)
    (scroll-other-window-up :around emacsvox--advice-scroll-other-window-around)
    (scroll-other-window-down :around emacsvox--advice-scroll-other-window-around)
    (pop-to-buffer :after emacsvox--advice-pop-to-buffer-after)
    (scratch-buffer :after emacsvox--advice-scratch-buffer-after)
    (display-buffer :around emacsvox--advice-display-buffer-around)
    (rename-buffer :after emacsvox--advice-rename-buffer-after)
    (rename-uniquely :after emacsvox--advice-rename-uniquely-after)
    (make-frame-command :around emacsvox--advice-make-frame-command-around)
    (move-to-window-line :around emacsvox--advice-move-to-window-line-around)
    (move-to-window-line-top-bottom :around emacsvox--advice-move-to-window-line-around)
    (delete-other-windows :around
     emacsvox--advice-delete-other-windows-around)
    (delete-frame :around emacsvox--advice-delete-frame-around)
    (delete-other-frames :around emacsvox--advice-delete-frame-around)
    (delete-windows-on :around emacsvox--advice-delete-windows-on-around)
    (quit-windows-on :around emacsvox--advice-delete-windows-on-around)
    (delete-completion-window :around emacsvox--advice-delete-windows-on-around)
    (window-swap-states :around emacsvox--advice-swap-windows-around)
    (split-window-below :around emacsvox--advice-split-window-around)
    (split-window-right :around emacsvox--advice-split-window-around)
    (split-window-vertically :around emacsvox--advice-split-window-around)
    (split-window-horizontally :around emacsvox--advice-split-window-around)
    (split-root-window-right :around emacsvox--advice-split-window-around)
    (split-root-window-below :around emacsvox--advice-split-window-around)
    (delete-window :around emacsvox--advice-delete-window-around)
    (call-last-kbd-macro :around
     emacsvox--advice-call-last-kbd-macro-around)
    (progress-reporter-do-update :around
     emacsvox--advice-progress-reporter-do-update-around)
    (progress-reporter-done :after
     emacsvox--advice-progress-reporter-done-after)
    (expand-abbrev :around emacsvox--advice-expand-abbrev-around)
    (describe-key-briefly :around
     emacsvox--advice-describe-key-briefly-around)
    (battery :around emacsvox--advice-battery-around)
    (comment-dwim :after emacsvox--advice-comment-dwim-after)
    (comment-region :around emacsvox--advice-comment-region-around)
    (uncomment-region :around emacsvox--advice-uncomment-region-around)
    (newline :around emacsvox--advice-newline-around)
    (newline-and-indent :around emacsvox--advice-newline-around)
    (electric-newline-and-maybe-indent :around emacsvox--advice-newline-around)
    (open-line :after emacsvox--advice-open-line-after)
    (set-selective-display :after
     emacsvox--advice-set-selective-display-after))
  "Core commands migrated with individually defined native advice.")

(ert-deftest emacsvox-core-migrated-after-advice-is-directly-registered ()
  "Generated movement and newline advice uses native advice directly."
  (dolist (target emacsvox-test--core-after-targets)
    (let ((function (intern (format "emacsvox--advice-%s-after" target))))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-core-line-movement-submits-navigation-semantics ()
  "Physical and visual Up/Down speech reports focus-entry navigation."
  (dolist
      (case
       '((next-line nil emacsvox--advice-next-line-after)
         (previous-line t emacsvox--advice-previous-line-after)))
    (let ((ems--interactive-fn-name (nth 0 case))
          (line-move-visual (nth 1 case))
          (visual-line-mode nil)
          (emacsvox-aural-submission-facts
           '(:events (object-changed)))
          captured)
      (cl-letf
          (((symbol-function 'emacsvox-speak-line)
            (lambda ()
              (setq
               captured
               (list
                'physical
                emacsvox-aural-submission-occasion
                (copy-tree emacsvox-aural-submission-facts)))))
           ((symbol-function 'emacsvox-speak-visual-line)
            (lambda ()
              (setq
               captured
               (list
                'visual
                emacsvox-aural-submission-occasion
                (copy-tree emacsvox-aural-submission-facts))))))
        (funcall (nth 2 case)))
      (should
       (equal
        captured
        (list
         (if (nth 1 case) 'visual 'physical)
         'navigation
         '(:events (object-changed focus-entered))))))))

(ert-deftest emacsvox-core-newline-advice-preserves-line-echo-policy ()
  "Newline speech wins over the semantic line-created cue."
  (dolist (line-echo '(nil t))
    (let ((ems--interactive-fn-name 'newline)
          (emacsvox-line-echo line-echo)
          events)
      (cl-letf
          (((symbol-function 'emacsvox-read-previous-line)
            (lambda (count) (push (list 'previous-line count) events)))
           ((symbol-function 'emacsvox-speak-edit-operation)
            (lambda (operation)
              (push (list 'edit-operation operation) events))))
        (should (equal (emacsvox--advice-newline-around #'list 3 t) '(3 t))))
      (should
       (equal
        (nreverse events)
        (if line-echo
            '((previous-line 3))
          '((edit-operation line-created))))))))

(ert-deftest emacsvox-core-migrated-advice-is-native ()
  "Individually migrated editing advice is native and inspectable."
  (dolist (entry emacsvox-test--core-direct-advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-psession-advice-registers-after-package-load ()
  "The delayed psession installer registers inspectable native advice."
  (let* ((target 'psession--dump-object-to-file-save-alist)
         (function
          'emacsvox--advice-psession--dump-object-to-file-save-alist-around)
         (had-definition (fboundp target))
         (old-definition
          (and had-definition (symbol-function target))))
    (unwind-protect
        (progn
          (fset target (lambda (&rest _) 'psession-result))
          (emacsvox--enable-psession-advice)
          (should (advice-member-p function target)))
      (advice-remove target function)
      (if had-definition
          (fset target old-definition)
        (fmakunbound target)))))

(ert-deftest emacsvox-psession-advice-preserves-one-silenced-call ()
  "The psession wrapper calls once, quietly, and preserves its result."
  (let ((emacsvox-speak-messages t)
        (inhibit-message nil)
        (calls 0)
        observed)
    (should
     (eq
      (emacsvox--advice-psession--dump-object-to-file-save-alist-around
       (lambda (&rest arguments)
         (cl-incf calls)
         (setq observed
               (list arguments emacsvox-speak-messages inhibit-message))
         'psession-result)
       'object "session-file")
      'psession-result))
    (should (= calls 1))
    (should
     (equal observed '((object "session-file") nil t)))
    (should emacsvox-speak-messages)
    (should-not inhibit-message)))

(ert-deftest emacsvox-core-migrated-before-advice-is-directly-registered ()
  "Generated deletion feedback is native and inspectable."
  (dolist (target emacsvox-test--core-before-targets)
    (let ((function (intern (format "emacsvox--advice-%s-before" target))))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-core-delete-advice-calls-original-exactly-once ()
  "Preserve the original call and report only the successful edit."
  (with-temp-buffer
    (insert "abc")
    (goto-char (point-min))
    (let ((ems--interactive-fn-name 'delete-forward-char) events)
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (lambda (text &rest _) (push (list 'speech text) events))))
        (should
         (eq (emacsvox--advice-delete-forward-char-around
              (lambda (count flag)
                (push (list 'original count flag) events)
                (delete-region (point) (+ (point) count))
                'deleted)
              2 'killflag)
             'deleted)))
      (should (equal (nreverse events) '((original 2 killflag) (speech "ab")))))))

(ert-deftest emacsvox-core-delete-advice-is-quiet-programmatically ()
  "Programmatic deletion calls the original without speech feedback."
  (let ((ems--interactive-fn-name nil)
        events)
    (cl-letf (((symbol-function 'emacsvox-speak-edit-operation)
               (lambda (operation)
                 (push (list 'edit-operation operation) events)))
              ((symbol-function 'emacsvox-speak-char)
               (lambda (&rest _) (push 'speech events))))
      (should
       (eq
        (emacsvox--advice-delete-forward-char-around
         (lambda (&rest _) 'deleted) 1)
        'deleted)))
    (should-not events)))

(ert-deftest emacsvox-core-tab-reports-the-resulting-column-once ()
  "Tab can indent, insert whitespace or move point past the indentation."
  (require 'emacsvox-test-speech)
  (with-temp-buffer
    (insert "abc")
    (let ((tab-always-indent t) (tab-width 4) (indent-tabs-mode nil)
          (emacsvox-speak-messages t) (inhibit-message nil) (emacsvox-last-message nil)
          (indent-line-function (lambda () (indent-line-to 2))))
      (let* ((out (emacsvox-test--command-output 'indent-for-tab-command))
             (wire (car out)) (cue (string-search "/fill-object." wire)))
        (should (equal "  abc" (buffer-string)))
        (should (= 1 (length (cadr out))))
        (should cue)
        (when (display-graphic-p)
          (should (string-search "Column 2" wire cue))
          (should-not (string-match "^s$" wire cue))))
      (should-not (cadr (emacsvox-test--command-output 'indent-for-tab-command)))
      (goto-char (point-max))
      (let* ((tab-always-indent nil)
             (out (emacsvox-test--command-output 'indent-for-tab-command)))
        (should (equal "  abc   " (buffer-string)))
        (should (= 1 (length (cadr out))))
        (when (display-graphic-p) (should (string-search "Column 8" (car out)))))
      (goto-char 1)
      (let* ((out (emacsvox-test--command-output 'indent-for-tab-command))
             (plan (car (cadr out))))
        (should (= 2 (current-column)))
        (should (eq 'navigation (plist-get (emacsvox-aural-concrete-plan-context plan)
                                          :occasion)))))))

(ert-deftest emacsvox-core-tab-leaves-completion-in-charge ()
  "Report the completed field or the native failure without a column echo."
  (require 'emacsvox-test-speech)
  (dolist (input '("Pea" "Apple"))
    (with-temp-buffer
      (insert input)
      (overlay-put (make-overlay (point-min) (point)) 'secret t)
      (let* ((emacsvox-speak-messages t) (inhibit-message nil) (emacsvox-last-message nil)
             (tab-always-indent 'complete) (tab-first-completion 'eol)
             (completion-styles '(basic)) (indent-line-function #'ignore) (calls 0)
             (completion-at-point-functions
              (list (lambda () (cl-incf calls) (list (pos-bol) (point) '("Pears")))))
             (out (emacsvox-test--command-output 'indent-for-tab-command))
             (wire (car out)))
        (should (= 1 calls))
        (should-not (string-search "/fill-object." wire))
        (should-not (string-search "Column" wire))
        (if (equal input "Pea")
            (progn
              (should (equal "Pears" (buffer-string)))
              (should (= 1 (length (cadr out))))
              (should (string-search "/complete." wire))
              (emacsvox-test--check-live-only out "Pears"))
          (should (equal input (buffer-string)))
          (when (display-graphic-p) (should (string-search "No match" wire))))))))

(ert-deftest emacsvox-core-tab-and-region-indent-share-feedback ()
  "Confirm a changed selection once and leave unchanged selections quiet."
  (require 'emacsvox-test-speech)
  (dolist (command '(indent-region indent-for-tab-command))
    (with-temp-buffer
      (insert "Apple\nPears\n")
      (let ((emacsvox-speak-messages t) (inhibit-message nil) (emacsvox-last-message nil)
            (transient-mark-mode t) (indent-region-function nil)
            (indent-line-function (lambda () (indent-line-to 2))))
        (goto-char 1) (set-mark (point-max))
        (let* ((out (emacsvox-test--command-output command))
               (wire (car out)))
          (should (equal (buffer-string) "  Apple\n  Pears\n"))
          (should (= 1 (length (cadr out))))
          (should (string-search "/fill-object." wire))
          (should-not (string-match-p "/time\\.\\|Indenting region\\|Column" wire))
          (when (display-graphic-p) (should (string-search "Indented region" wire))))
        (goto-char 1) (set-mark (point-max))
        (should-not (cadr (emacsvox-test--command-output command)))))))


(ert-deftest emacsvox-comment-dwim-speaks-active-region ()
  "Interactive comment DWIM speaks the affected region before its icon."
  (let ((ems--interactive-fn-name 'comment-dwim)
        events)
    (cl-letf (((symbol-function 'use-region-p) (lambda () t))
              ((symbol-function 'region-beginning) (lambda () 2))
              ((symbol-function 'region-end) (lambda () 8))
              ((symbol-function 'emacsvox-speak-region)
               (lambda (beginning end)
                 (push (list 'speak-region beginning end) events)))
              ((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events))))
      (emacsvox--advice-comment-dwim-after))
    (should
     (equal
      (nreverse events)
      '((speak-region 2 8) (icon task-done))))))

(ert-deftest emacsvox-comment-region-reports-the-edit-once ()
  "Report what was changed, including prefixes and delegated commands."
  (let ((plain "abc\nde\nf\n") (commented ";; abc\n;; de\n;; f\n"))
    (dolist (test `((comment-region nil ,plain ,commented "Commented 3 selected lines")
                    (comment-region (4) ,commented ,plain "Uncommented 3 selected lines")
                    (comment-region - ,commented "; abc\n; de\n; f\n"
                                    "Uncommented 3 selected lines")
                    (comment-region (4) ,plain ,plain "No change")
                    (uncomment-region nil ,plain ,plain "No change")
                    (uncomment-region nil ,commented ,plain "Uncommented 3 selected lines")
                    (comment-or-uncomment-region nil ,commented ,plain
                                                 "Uncommented 3 selected lines")
                    (comment-line -1 ,plain "abc\n;; de\nf\n" "Commented 1 line")
                    (comment-line 2 ,plain ";; abc\n;; de\nf\n" "Commented 2 lines")))
      (pcase-let ((`(,command ,prefix ,input ,output ,expected) test))
        (with-temp-buffer
          (emacs-lisp-mode)
          (insert input)
          (goto-char (point-min))
          (let ((transient-mark-mode t) (current-prefix-arg prefix) events)
            (if (eq command 'comment-line)
                (when (< prefix 0) (forward-line 2))
              (set-mark (point-max))
              (activate-mark))
            (cl-letf (((symbol-function 'tts--speak)
                       (lambda (text)
                         (push (list text emacsvox-aural-submission-occasion)
                               events))))
              (call-interactively command)
              (should (equal (buffer-string) output))
              (should (equal events
                             (list (list expected (if (equal input output)
                                                       'state-change 'edit)))))
              (setq events nil)
              (comment-region 1 (point-max))
              (should-not events))))))))

(ert-deftest emacsvox-line-break-feedback-follows-the-completed-edit ()
  "Test actual splits and blank lines, including an empty buffer and tabs."
  (dolist (case '((open-line 1 "ab" 2 "a\nb" "Inserted a line break" line-created)
                  (open-line 3 "ab" 2 "a\n\n\nb" "Inserted 3 line breaks" line-created)
                  (open-line 0 "ab" 2 "ab" nil nil)
                  (delete-blank-lines nil "a\n\t\nb" 3 "a\nb" "Deleted 1 blank line" deletion)
                  (delete-blank-lines nil "a\n\n\n \nb" 4 "a\n\nb" "Deleted 2 blank lines" deletion)
                  (delete-blank-lines nil "a\n \n  " 1 "a\n" "Deleted 2 blank lines" deletion)
                  (delete-blank-lines nil "ab" 1 "ab" "No blank lines deleted" nil)
                  (delete-blank-lines nil "" 1 "" "No blank lines deleted" nil)))
    (pcase-let ((`(,command ,prefix ,input ,pos ,output ,text ,operation) case))
      (ert-info ((format "%S" case))
        (with-temp-buffer
          (insert input)
          (goto-char pos)
          (let ((current-prefix-arg prefix) (emacsvox-use-icons nil) events)
            (cl-letf (((symbol-function 'tts--speak)
                       (lambda (spoken)
                         (push (list spoken emacsvox-aural-submission-occasion
                                     (plist-get emacsvox-aural-submission-facts :edit-operation))
                               events))))
              (call-interactively command)
              (should (equal (buffer-string) output))
              (should (equal events
                             (and text (list (list text (if operation 'edit 'state-change)
                                                   operation)))))
              (setq events nil)
              (when (eq command 'delete-blank-lines) (delete-blank-lines))
              (let ((buffer-read-only t))
                (should-error (call-interactively command) :type 'buffer-read-only))
              (should-not events))))))))

(ert-deftest emacsvox-selective-display-preserves-marked-lines-on-save ()
  "An indentation command must leave carriage-return folding intact."
  (let ((file (make-temp-file "folded-lines"))
        (coding-system-for-write 'utf-8-unix)
        (last-command-event ?\C-c)
        (current-prefix-arg 2)
        cue)
    (unwind-protect
        (with-temp-buffer
          (insert "Garden\rPears\rEnd\nVines\n")
          (setq selective-display t)
          (cl-letf (((symbol-function 'emacsvox-icon)
                     (lambda (icon) (setq cue icon))))
            (should-error (call-interactively #'emacsvox-selective-display)
                          :type 'user-error))
          (should (eq selective-display t))
          (should-not cue)
          (write-region (point-min) (point-max) file nil 'silent)
          (with-temp-buffer
            (insert-file-contents-literally file)
            (should (equal (buffer-string) "Garden\nPears\nEnd\nVines\n"))))
      (delete-file file))))

(ert-deftest emacsvox-selective-display-uses-explicit-argument ()
  "Interactive selective-display feedback reports its native argument."
  (let ((ems--interactive-fn-name 'set-selective-display)
        events)
    (cl-letf (((symbol-function 'message)
               (lambda (format-string &rest arguments)
                 (push
                  (apply #'format format-string arguments)
                  events)))
              ((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events))))
      (emacsvox--advice-set-selective-display-after 6))
    (should
     (equal
      (nreverse events)
      '("Set selective display to 6" (icon button))))))

(ert-deftest emacsvox-core-button-advice-preserves-context-and-result ()
  "Button movement is silenced, spoken after moving, and returns its result."
  (with-temp-buffer
    (insert "start target")
    (make-text-button 7 13)
    (goto-char 1)
    (let ((ems--interactive-fn-name 'forward-button)
          (emacsvox-speak-messages t)
          (calls 0)
          events)
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (lambda (text &rest options)
                   (push (list 'speak text (plist-get options :occasion)) events))))
        (should
         (eq
          (emacsvox--advice-forward-button-around
           (lambda (&rest arguments)
             (cl-incf calls)
             (push
              (list 'original arguments inhibit-message
                    emacsvox-speak-messages)
              events)
             (goto-char 7)
             'button-result)
           1 nil t)
          'button-result)))
      (should (= calls 1))
      (should
       (equal
        (nreverse events)
        '((original (1 nil t) t nil)
          (speak "target" navigation)))))))

(ert-deftest emacsvox-core-sexp-advice-calls-original-once-before-feedback ()
  "Pass the cue with the traversed region and preserve the command result."
  (with-temp-buffer
    (insert "(one) (two)")
    (goto-char 1)
    (let ((ems--interactive-fn-name 'forward-sexp)
          (calls 0)
          events)
      (cl-letf (((symbol-function 'emacsvox-icon)
                 (lambda (icon) (push (list 'icon icon) events)))
                ((symbol-function 'emacsvox-speak-region)
                 (lambda (start end)
                   (push
                    (list 'speak-region start end emacsvox-show-point
                          emacsvox-speak--passage-icon)
                    events))))
        (should
         (eq
          (emacsvox--advice-forward-sexp-around
           (lambda (&rest arguments)
             (cl-incf calls)
             (push (list 'original arguments) events)
             (goto-char 6)
             'sexp-result)
           1)
          'sexp-result)))
      (should (= calls 1))
      (should
       (equal
        (nreverse events)
        '((original (1))
          (speak-region 1 6 t large-movement)))))))

(ert-deftest emacsvox-speak-windows-scroll-other-window-uses-visible-range ()
  "Read the scrolled window without resizing it or asking for another target."
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (dotimes (row 200) (insert (format "row%03d\n" row)))
      (goto-char 3)
      (let ((origin (selected-window)) (target (split-window-below))
            (current-prefix-arg 2) (emacsvox-use-icons nil)
            (other-window-scroll-buffer nil) events)
        (dolist (step '((scroll-other-window 295) (scroll-other-window-down 267)))
          (set-window-start target 281)
          (set-window-point target 316)
          (redisplay t)
          (let* ((calls 0)
                 (other-window-scroll-default
                  (lambda () (if (= (cl-incf calls) 1) target origin))))
            (setq events nil)
            (should-not (cadr (emacsvox-test--command-output (car step) 0)))
            (should (= 1 calls))
            (setq calls 0)
            (cl-letf (((symbol-function 'tts--speak)
                       (lambda (text)
                         (push (list text (selected-window) emacsvox-aural-submission-occasion)
                               events))))
              (call-interactively (car step)))
            (redisplay t)
            (should (= calls 1))
            (should (eq (selected-window) origin))
            (should (= (point) 3))
            (should (= (window-start target) (cadr step)))
            (should (equal events
                           (list (list (buffer-substring-no-properties
                                        (window-start target) (window-end target t))
                                       target 'navigation))))))))))

(ert-deftest emacsvox-speak-windows-scroll-horizontal-reports-the-view ()
  "Check direction, a reversed prefix, the left edge and programmatic calls."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let ((auto-hscroll-mode nil) (truncate-lines t))
        (insert (make-string (* 3 (window-width)) ?x))
        (goto-char 1)
        (redisplay t)
        (pcase-dolist (`(,cmd ,count ,left ,message)
                       '((scroll-right 3 0 nil)
                         (scroll-left 3 3 "View moved right")
                         (scroll-left -1 2 "View moved left")
                         (scroll-right 3 0 "View moved left")))
          (let* ((out (emacsvox-test--command-output cmd count)) (wire (car out)))
            (should (= (window-hscroll) left))
            (should (= (point) 1))
            (if message
                (progn
                  (should (= 1 (length (cadr out))))
                  (should (string-search "/scroll." wire))
                  (should (string-search message wire)))
              (should (string-empty-p wire)))))
        (should-not (cadr (emacsvox-test--command-output
                           (lambda () (interactive) (scroll-left 4)))))
        (should (= (window-hscroll) 4))))))

(ert-deftest emacsvox-speak-windows-scroll-reports-visible-text-and-percentage ()
  "Test real bounds and integer percentages in source and compiled callers."
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (dotimes (row 200) (insert (format "row%03d\n" row)))
      (dolist (command '(scroll-up-command scroll-up scroll-up-line
                         scroll-down-command scroll-down scroll-down-line))
        (ert-info ((symbol-name command))
          (goto-char 491)
          (set-window-start (selected-window) 421)
          (redisplay t)
          (let ((current-prefix-arg 1) (emacsvox-use-icons nil)
                (emacsvox-last-message nil) events)
            (cl-letf (((symbol-function 'tts-notify-process) (lambda () 'notification))
                      ((symbol-function 'tts--speak)
                       (lambda (text)
                         (push (list text emacsvox-aural-submission-occasion
                                     emacsvox-aural-submission-lane)
                               events))))
              (call-interactively command))
            (redisplay t)
            (when (display-graphic-p) (should (/= (window-start) 421)))
            (should (= (point) 491))
            (should (equal (reverse events)
                           (list (list (buffer-substring-no-properties
                                        (window-start) (window-end nil t))
                                       'navigation 'main)
                                 '("35% " notification notification))))
            (should (eq (get-text-property 0 'personality (caar events))
                        'voice-smoothen))))))))

(ert-deftest emacsvox-speak-windows-scroll-keeps-the-page-on-a-shared-speaker ()
  "The percentage must not cancel the cue and visible text it follows."
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (dotimes (row 200) (insert (format "row%03d\n" row)))
      (cl-letf (((symbol-function 'tts-notify-process) (lambda () tts-speaker-process)))
        (dolist (command '(scroll-up-command scroll-up scroll-up-line
                           scroll-down-command scroll-down scroll-down-line))
          (ert-info ((symbol-name command))
            (goto-char 491)
            (set-window-start (selected-window) 421)
            (redisplay t)
            (let* ((wire (car (emacsvox-test--command-output command 1)))
                   (cue (string-search "/scroll." wire))
                   (row (string-search "row070" wire))
                   (percent (string-search "35%" wire)))
              (should (and cue row percent (< cue row percent)))
              (should-not (string-search "s\n" wire cue)))))))))

(ert-deftest emacsvox-core-untabify-advice-uses-explicit-region-arguments ()
  "Untabify cleanup replaces nonbreaking spaces inside its advised region."
  (with-temp-buffer
    (insert "a" (string 160) "b" (string 160) "c")
    (emacsvox--advice-untabify-after 1 4)
    (should (equal (buffer-string) (concat "a b" (string 160) "c")))))

(ert-deftest emacsvox-core-case-word-advice-calls-original-once-interactively ()
  "An interactive case change runs once before the cue and forward review."
  (with-temp-buffer
    (insert "alpha beta gamma")
    (goto-char 1)
    (let ((ems--interactive-fn-name 'upcase-word)
          (current-prefix-arg nil)
          (calls 0)
          events)
      (cl-letf (((symbol-function 'emacsvox-speak-edit-operation)
                 (lambda (operation)
                   (push (list 'edit operation) events)))
                ((symbol-function 'emacsvox-speak-word)
                 (lambda (&rest _)
                   (push (list 'speak-word (point)) events))))
        (should
         (eq
          (emacsvox--advice-upcase-word-around
           (lambda (&rest arguments)
             (cl-incf calls)
             (push (list 'original arguments) events)
             (upcase-region 1 6)
             (goto-char 6)
             'case-result)
           1)
          'case-result)))
      (should (= calls 1))
      (should
       (equal
        (nreverse events)
        '((original (1)) (edit uppercase) (speak-word 7)))))))

(ert-deftest emacsvox-core-case-word-advice-calls-original-once-programmatically ()
  "Programmatic case changes call once without speech feedback."
  (let ((ems--interactive-fn-name nil)
        (calls 0)
        feedback)
    (cl-letf (((symbol-function 'emacsvox-speak-edit-operation)
               (lambda (&rest _) (setq feedback t)))
              ((symbol-function 'emacsvox-speak-word)
               (lambda (&rest _) (setq feedback t))))
      (should
       (eq
        (emacsvox--advice-downcase-word-around
         (lambda (&rest _)
           (cl-incf calls)
           'case-result)
         1)
        'case-result)))
    (should (= calls 1))
    (should-not feedback)))

(ert-deftest emacsvox-core-case-word-advices-use-distinct-edit-operations ()
  "Each case command identifies its operation to presentation policy."
  (let (calls)
    (cl-letf
        (((symbol-function 'emacsvox--case-word-around)
          (lambda (target operation final-message original arguments)
            (push
             (list target operation final-message original arguments)
             calls))))
      (emacsvox--advice-upcase-word-around #'ignore 1)
      (emacsvox--advice-downcase-word-around #'ignore 2)
      (emacsvox--advice-capitalize-word-around #'ignore 3))
    (should
     (equal
      (mapcar
       (lambda (call) (list (nth 0 call) (nth 1 call) (nth 4 call)))
       (nreverse calls))
      '((upcase-word uppercase (1))
        (downcase-word lowercase (2))
        (capitalize-word capitalize (3)))))))

(ert-deftest emacsvox-keyboard-macro-advice-calls-original-once ()
  "An interactive keyboard macro runs once, quietly, before its completion cue."
  (let ((ems--interactive-fn-name 'call-last-kbd-macro)
        (emacsvox-speak-messages t)
        (emacsvox-use-icons t)
        (tts-quiet nil)
        (calls 0)
        events)
    (cl-letf (((symbol-function 'message)
               (lambda (format-string &rest arguments)
                 (push
                  (list 'message
                        (apply #'format format-string arguments))
                  events)))
              ((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events))))
      (should
       (eq
        (emacsvox--advice-call-last-kbd-macro-around
         (lambda (&rest arguments)
           (cl-incf calls)
           (push
            (list 'original arguments tts-quiet
                  emacsvox-use-icons emacsvox-speak-messages
                  inhibit-message)
            events)
           'macro-result)
         3)
        'macro-result)))
    (should (= calls 1))
    (should
     (equal
      (nreverse events)
      '((original (3) t nil nil t)
        (message "Executed macro. ")
        (icon task-done))))
    (should emacsvox-speak-messages)
    (should emacsvox-use-icons)
    (should-not tts-quiet)))

(ert-deftest emacsvox-keyboard-macro-advice-is-quiet-programmatically ()
  "A programmatic keyboard macro runs once without completion feedback."
  (let ((ems--interactive-fn-name nil)
        (calls 0)
        feedback)
    (cl-letf (((symbol-function 'message)
               (lambda (&rest _) (setq feedback t)))
              ((symbol-function 'emacsvox-icon)
               (lambda (&rest _) (setq feedback t))))
      (should
       (eq
        (emacsvox--advice-call-last-kbd-macro-around
         (lambda (&rest _)
           (cl-incf calls)
           'macro-result))
        'macro-result)))
    (should (= calls 1))
    (should-not feedback)))

(ert-deftest emacsvox-progress-update-advice-calls-original-once ()
  "A successful progress update runs once while messages are silenced."
  (let ((emacsvox-speak-messages t)
        (inhibit-message nil)
        (calls 0)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events))))
      (should
       (eq
        (emacsvox--advice-progress-reporter-do-update-around
         (lambda (&rest arguments)
           (cl-incf calls)
           (push
            (list 'original arguments
                  emacsvox-speak-messages inhibit-message)
            events)
           'updated)
         'reporter 50)
        'updated)))
    (should (= calls 1))
    (should
     (equal
      (nreverse events)
      '((original (reporter 50) nil t)
        (icon progress))))
    (should emacsvox-speak-messages)
    (should-not inhibit-message)))

(ert-deftest emacsvox-progress-update-cues-only-a-real-update ()
  "A false update result is preserved without a progress icon."
  (let ((calls 0)
        feedback)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (&rest _) (setq feedback t))))
      (should-not
       (emacsvox--advice-progress-reporter-do-update-around
        (lambda (&rest _)
          (cl-incf calls)
          nil))))
    (should (= calls 1))
    (should-not feedback)))

(ert-deftest emacsvox-progress-done-advice-always-cues-completion ()
  "Completing a progress reporter always emits its time icon."
  (let (events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push icon events))))
      (emacsvox--advice-progress-reporter-done-after))
    (should (equal events '(time)))))

(ert-deftest emacsvox-expand-abbrev-advice-calls-original-once ()
  "Interactive abbrev expansion runs once before speaking the replacement."
  (with-temp-buffer
    (insert "abbr")
    (let ((ems--interactive-fn-name 'expand-abbrev)
          (calls 0)
          events)
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (lambda (text &rest _) (push (list 'speak text) events))))
        (should
         (eq
          (emacsvox--advice-expand-abbrev-around
           (lambda (&rest arguments)
             (cl-incf calls)
             (push (list 'original arguments) events)
             (delete-region (point-min) (point-max))
             (insert "expanded")
             'expansion-result)
           'noerror)
          'expansion-result)))
      (should (= calls 1))
      (should
       (equal
        (nreverse events)
        '((original (noerror))
          (speak "expanded")))))))

(ert-deftest emacsvox-expand-abbrev-advice-is-quiet-programmatically ()
  "Programmatic abbrev expansion runs once without speech in a writable buffer."
  (with-temp-buffer
    (let ((ems--interactive-fn-name nil)
          (calls 0)
          feedback)
      (cl-letf (((symbol-function 'tts-speak)
                 (lambda (&rest _) (setq feedback t))))
        (should
         (eq
          (emacsvox--advice-expand-abbrev-around
           (lambda (&rest _)
             (cl-incf calls)
             'expansion-result))
          'expansion-result)))
      (should (= calls 1))
      (should-not feedback))))

(ert-deftest emacsvox-describe-key-advice-calls-original-once ()
  "An interactive key description is generated once and spoken canonically."
  (let ((ems--interactive-fn-name 'describe-key-briefly)
        (emacsvox-speak-messages t)
        (calls 0)
        events)
    (cl-letf (((symbol-function 'ems-canonicalize-key-description)
               (lambda (description)
                 (push (list 'canonicalize description) events)
                 "canonical key"))
              ((symbol-function 'emacsvox-aural-submit)
               (lambda (text &rest _) (push (list 'speak text) events))))
      (should
       (equal
        (emacsvox--advice-describe-key-briefly-around
         (lambda (&rest arguments)
           (cl-incf calls)
           (push
            (list 'original arguments emacsvox-speak-messages)
            events)
           (propertize "raw key" 'face 'help-key-binding))
         'key)
        "raw key")))
    (should (= calls 1))
    (should
     (equal
      (nreverse events)
      '((original (key) nil)
        (canonicalize "raw key")
        (speak "canonical key"))))
    (should emacsvox-speak-messages)))

(ert-deftest emacsvox-describe-key-preserves-command-names ()
  "Expand only keys, including translated keys, even with messages off."
  (with-temp-buffer
    (use-local-map (make-sparse-keymap))
    (local-set-key (kbd "C-c t") '2C-two-columns)
    (let ((emacsvox-speak-messages nil)
          (this-command 'describe-key-briefly)
          (keys (list (cons (kbd "C-c t") (kbd "C-c u"))))
          spoken)
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (lambda (text &rest args) (push (cons text args) spoken))))
        (dotimes (_ 2)
          (let ((result (funcall-interactively
                         'describe-key-briefly keys nil (current-buffer))))
            (should (equal result
                           "C-c t (translated from C-c u) runs the command 2C-two-columns"))
            (should (eq 'help-key-binding (get-text-property 0 'face result)))))
        (should (= 2 (length spoken)))
        (dolist (entry spoken)
          (should (equal (car entry)
                         "control c t (translated from control c u) runs the command 2C-two-columns"))
          (should (eq (plist-get (cdr entry) :module) 'core))
          (should (eq (plist-get (cdr entry) :occasion) 'inspection))
          (should (equal (plist-get (cdr entry) :facts)
                         '(:role field :field-kind key-binding))))))))

(ert-deftest emacsvox-describe-key-names-events-and-modifiers ()
  "Speak the effective and original keys without changing the command."
  (with-temp-buffer
    (use-local-map (make-sparse-keymap))
    (let ((this-command 'describe-key-briefly) spoken)
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (lambda (text &rest _) (push text spoken))))
        (dolist (sample '(("H-s" "hyper s") ("s-x" "super x") ("A-g" "alt g")
                          ("C-S-<left>" "control shift left")
                          ("C-M-S-<end>" "control meta shift end")
                          ("C-SPC" "control space") ("TAB" "tab")
                          ("DEL" "delete") ("<deletechar>" "delete char")
                          ("<backtab>" "back tab") ("<return>" "return")
                          ("C-c ?" "control c question mark") ("M-;" "meta semicolon")
                          ("C--" "control dash") ("C-<" "control less than")
                          ("M-," "meta comma")
                          ("M-Z" "meta cap z") ("<f9>" "f9")
                          ("C-x @ h s" "hyper s")))
          (pcase-let ((`(,key ,name) sample))
            (local-set-key (kbd key) 'test-M-RET)
            (setq spoken nil)
            (let* ((keys (list (cons (kbd key) (kbd "<f7>"))))
                   (answer (funcall-interactively
                            'describe-key-briefly keys nil (current-buffer))))
              (should (equal answer (concat key " (translated from <f7>)"
                                            " runs the command test-M-RET")))
              (should-not (text-property-not-all
                           0 (length name) 'face 'help-key-binding (car spoken)))
              (should-not (get-text-property (length name) 'face (car spoken)))
              (should (equal spoken
                             (list (concat name " (translated from f7)"
                                           " runs the command test-M-RET")))))))))))

(ert-deftest emacsvox-describe-key-inserts-with-prefix ()
  "Keep the native insertion and read just the new words once."
  (with-temp-buffer
    (use-local-map (make-sparse-keymap))
    (local-set-key (kbd "C-c t") '2C-two-columns)
    (let ((this-command 'describe-key-briefly) (emacsvox-speak-messages nil) spoken)
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (lambda (text &rest _) (push text spoken))))
        (insert "Before. After.")
        (goto-char 9)
        (should-not (funcall-interactively 'describe-key-briefly
                                           (kbd "C-c t") '(4) (current-buffer)))
        (should (equal (buffer-string)
                       "Before. C-c t runs the command 2C-two-columnsAfter."))
        (should (looking-at "After\\."))
        (should (equal spoken '("control c t runs the command 2C-two-columns")))))))

(ert-deftest emacsvox-describe-key-advice-is-quiet-programmatically ()
  "A programmatic key description calls once without speech."
  (let ((ems--interactive-fn-name nil)
        (calls 0)
        feedback)
    (cl-letf (((symbol-function 'emacsvox-aural-submit)
               (lambda (&rest _) (setq feedback t))))
      (should
       (equal
        (emacsvox--advice-describe-key-briefly-around
         (lambda (&rest _)
           (cl-incf calls)
           "raw key"))
        "raw key")))
    (should (= calls 1))
    (should-not feedback)))

(ert-deftest emacsvox-battery-advice-calls-original-once ()
  "An interactive battery report is generated once and spoken quietly."
  (let ((ems--interactive-fn-name 'battery)
        (emacsvox-speak-messages t)
        (inhibit-message nil)
        (tts-punctuation-mode 'some)
        (calls 0)
        events)
    (cl-letf (((symbol-function 'tts-speak)
               (lambda (text)
                 (push
                  (list 'speak text emacsvox-speak-messages
                        inhibit-message)
                  events))))
      (should
       (equal
        (emacsvox--advice-battery-around
         (lambda (&rest arguments)
           (cl-incf calls)
           (push
            (list 'original arguments
                  emacsvox-speak-messages inhibit-message)
            events)
           "Battery 80%")
         'argument)
        "Battery 80%")))
    (should (= calls 1))
    (should
     (equal
      (nreverse events)
      '((original (argument) nil t)
        (speak "Battery 80%" nil t))))
    (should emacsvox-speak-messages)
    (should-not inhibit-message)))

(ert-deftest emacsvox-battery-advice-is-quiet-programmatically ()
  "A programmatic battery report calls once without speech."
  (let ((ems--interactive-fn-name nil)
        (calls 0)
        feedback)
    (cl-letf (((symbol-function 'tts-speak)
               (lambda (&rest _) (setq feedback t))))
      (should
       (equal
        (emacsvox--advice-battery-around
         (lambda (&rest _)
           (cl-incf calls)
           "Battery 80%"))
        "Battery 80%")))
    (should (= calls 1))
    (should-not feedback)))

(ert-deftest emacsvox-core-buffer-close-advice-preserves-feedback-order ()
  "Stop both streams before the close sound and destination status."
  (let ((ems--interactive-fn-name 'kill-buffer)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'tts-stop)
               (lambda (stream) (push (list 'stop stream) events)))
              ((symbol-function 'emacsvox-speak-mode-line)
               (lambda () (push 'speak-mode-line events))))
      (emacsvox--advice-kill-buffer-around (lambda () t))
      ;; The explicit interactive marker is consumed after one response.
      (emacsvox--advice-kill-buffer-around (lambda () t)))
    (should
     (equal
      (nreverse events)
      '((stop all) (icon close-object) speak-mode-line)))))

(ert-deftest emacsvox-core-buffer-selection-advice-is-interactive-only ()
  "Review an unchanged view without a cue and cue an actual switch once."
  (save-window-excursion
    (delete-other-windows)
    (let ((switch-to-prev-buffer-skip (lambda (&rest _) t))
          (source (window-buffer)) events)
      (with-temp-buffer
        (let ((target (current-buffer)))
          (cl-letf (((symbol-function 'emacsvox-icon)
                     (lambda (icon) (push icon events)))
                    ((symbol-function 'emacsvox-speak-mode-line)
                     (lambda () (push emacsvox-aural-submission-occasion events))))
            (let ((ems--interactive-fn-name 'switch-to-buffer))
              (emacsvox--advice-other-window-around #'ignore)
              (should (eq ems--interactive-fn-name 'switch-to-buffer)))
            (switch-to-buffer target)
            (should-not events)
            (should (eq (funcall-interactively #'switch-to-buffer target) target))
            (should (equal events '(inspection)))
            (dolist (command '(next-buffer previous-buffer switch-to-prev-buffer
                               switch-to-next-buffer bury-buffer))
              (setq events nil)
              (call-interactively command)
              (should (eq target (window-buffer)))
              (should (equal events '(inspection))))
            (setq events nil)
            (should (eq source (funcall-interactively #'switch-to-buffer source)))
            (should (equal events '(navigation select-object)))))))))

(ert-deftest emacsvox-core-window-quit-requires-a-dismissal ()
  "Keep a protected dedicated window quiet and report a successful quit."
  (require 'emacsvox-test-speech)
  (emacsvox-test--check-window-quit 'fundamental-mode))

(ert-deftest emacsvox-core-display-buffer-advice-uses-explicit-argument ()
  "Identify the displayed buffer even when the original window keeps focus."
  (save-window-excursion
    (with-temp-buffer
      (rename-buffer "Display notes")
      (let ((target (current-buffer)) result events)
        (cl-letf (((symbol-function 'emacsvox-speak--echo-result)
                   (lambda (_module text _facts _occasion icon)
                     (push (list text icon) events))))
          (setq result (funcall-interactively #'display-buffer target)))
        (should (eq (window-buffer result) target))
        (should (equal events '(("Displayed Display notes" open-object))))))))

(ert-deftest emacsvox-core-display-buffer-advice-is-quiet-programmatically ()
  "Displaying a buffer from Lisp leaves the announcement to its caller."
  (save-window-excursion
    (with-temp-buffer
      (let (feedback)
        (cl-letf (((symbol-function 'emacsvox-speak--echo-result)
                   (lambda (&rest _) (setq feedback t))))
          (should (eq (window-buffer (display-buffer (current-buffer))) (current-buffer))))
        (should-not feedback)))))

(ert-deftest emacsvox-core-window-configuration-advice-preserves-feedback ()
  "Report the real split or swap once, including a veto and a direct call."
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (delete-other-windows)
    (let ((window (selected-window)))
      (should-not (cadr (emacsvox-test--command-output 'window-swap-states)))
      (dolist (cmd '(split-window-below split-window-vertically split-root-window-below
                     split-window-right split-window-horizontally split-root-window-right))
        (let ((previous (window-parameter window 'split-window)))
          (unwind-protect
              (progn
                (set-window-parameter window 'split-window (lambda (w &rest _) w))
                (should-not (cadr (emacsvox-test--command-output cmd)))
                (should (one-window-p 'nomini)))
            (set-window-parameter window 'split-window previous)))
        (let* ((wire (car (emacsvox-test--command-output cmd)))
               (cue (string-search "/window-resize." wire)))
          (should (< cue (string-search "Split" wire)))
          (should-not (string-search "/window-resize." wire (1+ cue))))
        (delete-other-windows))
      (let ((right (split-window-right)))
        (with-temp-buffer
          (set-window-buffer right (current-buffer))
          (let ((wire (car (emacsvox-test--command-output 'window-swap-states))))
            (should (eq right (selected-window)))
            (should (< (string-search "/task-done." wire)
                       (string-search "Swapped windows" wire) (string-search "right window" wire))))
          (let ((ems--interactive-fn-name 'other-command))
            (window-swap-states)
            (should (eq window (selected-window)))
            (should (eq ems--interactive-fn-name 'other-command))))))))

(ert-deftest emacsvox-core-window-dismissal-checks-the-target ()
  "No change cue for a missing view, an ignored deletion or a lone completion."
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (delete-other-windows)
    (let ((completion-reference-buffer (current-buffer)))
      (should-not (cadr (emacsvox-test--command-output 'delete-completion-window)))
      (with-temp-buffer
        (let ((buffer (current-buffer)) (home (selected-window)) icons)
          (cl-letf (((symbol-function 'emacsvox-icon) (lambda (name) (push name icons)))
                    ((symbol-function 'emacsvox-speak-mode-line) #'ignore))
            (dolist (cmd '(delete-windows-on quit-windows-on))
              (funcall-interactively cmd buffer)
              (should-not icons)
              (let ((target (split-window-right)))
                (set-window-buffer target buffer)
                (set-window-dedicated-p target t)
                (set-window-parameter target 'delete-window 'ignore)
                (funcall-interactively cmd (buffer-name buffer))
                (should (eq buffer (window-buffer target)))
                (should-not icons)
                (set-window-parameter target 'delete-window nil)
                (funcall-interactively cmd buffer)
                (should-not (window-live-p target))
                (should (equal icons (list (if (eq cmd 'quit-windows-on)
                                               'close-object 'window-resize))))
                (setq icons nil)))
            (select-window (split-window-right))
            (call-interactively #'delete-completion-window)
            (should (eq home (selected-window)))
            (should (equal icons '(window-resize)))))))))

(ert-deftest emacsvox-core-window-line-speaks-each-real-step-once ()
  "Check the direct command, the M-r cycle, prefixes and unchanged point."
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (dotimes (i 150) (insert (format "Row%03d\n" i)))
      (goto-char 1)
      (set-window-start nil 1)
      (redisplay t)
      (let ((recenter-positions '(middle top bottom)) (recenter-last-op nil)
            (last-command 'move-to-window-line-top-bottom) (scroll-margin 0))
        (should-not (cadr (emacsvox-test--command-output 'move-to-window-line 0)))
        (dolist (step '((move-to-window-line 3) (move-to-window-line-top-bottom 5)
                        (move-to-window-line-top-bottom) (move-to-window-line-top-bottom)
                        (move-to-window-line-top-bottom)))
          (let* ((start (point)) (out (apply #'emacsvox-test--command-output step))
                 (wire (car out)) (row (buffer-substring (line-beginning-position)
                                                         (line-end-position))))
            (should-not (= start (point)))
            (should (= 1 (length (cadr out))))
            (should (< (string-search "s\n" wire) (string-search "/large-movement." wire)
                       (string-search row wire)))))))))

(ert-deftest emacsvox-core-graphical-frame-destination-and-selection ()
  "Read the new frame, keep focus and cue actual cross-frame moves once."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (let* ((destination (current-buffer)) (home (selected-frame)) created
             (after-make-frame-functions
              (list (lambda (frame)
                      (setq created frame)
                      (set-window-buffer (frame-selected-window frame) destination)))))
        (setq-local mode-line-format "Orchard" header-line-format nil)
        (switch-to-buffer (other-buffer))
        (unwind-protect
            (progn
              (let ((wire (car (emacsvox-test--command-output 'make-frame-command))))
                (should (frame-live-p created))
                (should (eq home (selected-frame)))
                (should (< (string-search "s\n" wire) (string-search "/open-object." wire)
                           (string-search "orchard" wire))))
              (should-not (string-search "/select-object."
                                         (car (emacsvox-test--command-output 'other-frame 0))))
              (dolist (cmd '(other-frame next-window-any-frame previous-window-any-frame
                             next-multiframe-window previous-multiframe-window))
                (select-frame home)
                (let* ((wire (car (emacsvox-test--command-output cmd)))
                       (cue (string-search "/select-object." wire)))
                  (should (eq created (selected-frame)))
                  (should (< cue (string-search "orchard" wire)))
                  (should-not (string-search "/select-object." wire (1+ cue)))))
              (should (string-search "/close-object."
                                     (car (emacsvox-test--command-output 'delete-frame))))
              (should-not (frame-live-p created))
              (should (eq home (selected-frame))))
          (select-frame home)
          (when (frame-live-p created) (delete-frame created)))))))

(ert-deftest emacsvox-core-graphical-window-boundary-keeps-the-message ()
  "Give the native boundary message once per request, including a full cycle."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (setq-local mode-line-format "Draft" header-line-format nil)
      (let ((emacsvox-speak-messages t) (inhibit-message nil)
            (emacsvox-last-message nil) (start (selected-window)))
        (dolist (count '(1 1 -1 0 2))
          (when (= count 2) (split-window-right))
          (let* ((cmd (if (and (< count 0) (fboundp 'other-window-backward))
                          'other-window-backward 'other-window))
                 (out (emacsvox-test--command-output cmd count)))
            (should (eq start (selected-window)))
            (should (= 1 (length (cadr out))))
            (should (string-search "No other window to select" (car out)))
            (should-not (string-search "draft" (car out)))
            (should-not (string-search "/select-object." (car out)))))
        (let ((wire (car (emacsvox-test--command-output 'other-window))))
          (should-not (eq start (selected-window)))
          (should (string-search "Right window draft" wire))
          (should (string-search "/select-object." wire)))))))

(ert-deftest emacsvox-speak-windows-position-follows-the-selected-view ()
  "Identify each view of the same buffer in one destination announcement."
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (setq-local mode-line-format "Draft" header-line-format nil)
      (let ((split-window-keep-point t) (emacsvox-speak-messages nil) speech)
        (cl-letf (((symbol-function 'tts-stop) #'ignore)
                  ((symbol-function 'emacsvox-icon) #'ignore)
                  ((symbol-function 'tts-speak)
                   (lambda (text &rest _)
                     (push (list text emacsvox-aural-submission-occasion) speech))))
          (cl-labels ((check (command expected occasion &optional prefix)
                        (setq speech nil)
                        (let ((current-prefix-arg prefix))
                          (call-interactively command))
                        (should (equal (list (list expected occasion)) speech))))
            (check 'other-window "draft" 'inspection)
            (check 'split-window-below "Split, top window draft" 'state-change)
            (check 'other-window "Bottom window draft" 'navigation)
            (check 'split-window-right "Split, bottom left window draft" 'state-change 25)
            (check 'other-window "Bottom right window draft" 'navigation)
            (check 'other-window "Top window draft" 'navigation)
            (check 'other-window "Bottom right window draft" 'navigation -1)
            (check 'delete-window "Top window draft" 'state-change)
            (check 'delete-other-windows "draft" 'state-change)
            (check 'split-window-horizontally "Split, left window draft" 'state-change)
            (check 'other-window "Right window draft" 'navigation)
            (check 'split-window-vertically "Split, top right window draft" 'state-change)
            (setq speech nil)
            (other-window 1)
            (split-window-below)
            (should-not speech)))))))

(ert-deftest emacsvox-speak-windows-position-distinguishes-inner-views ()
  "Number equally placed views in a stable order, even when going back."
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (setq-local mode-line-format "Draft" header-line-format nil)
      (let ((split-window-keep-point t) speech)
        (let ((right (split-window-right)))
          (split-window-right)
          (with-selected-window right (split-window-right)))
        (cl-letf (((symbol-function 'tts-stop) #'ignore)
                  ((symbol-function 'emacsvox-icon) #'ignore)
                  ((symbol-function 'tts-speak) (lambda (text &rest _) (push text speech))))
          (call-interactively #'other-window)
          (call-interactively #'other-window)
          (if (fboundp 'other-window-backward)
              (call-interactively #'other-window-backward)
            (let ((current-prefix-arg -1)) (call-interactively #'other-window)))
          (should (equal (nreverse speech) '("Centre window 2 of 4 draft"
                                             "Centre window 3 of 4 draft"
                                             "Centre window 2 of 4 draft"))))))))

(ert-deftest emacsvox-speak-windows-position-precedes-protected-destination ()
  "Keep the buffer identity, header protection and normal mode-line status."
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (rename-buffer "Window draft" t)
      (switch-to-buffer (current-buffer))
      (setq-local header-line-format nil)
      (let ((name (buffer-name)) speech)
        (split-window-right)
        (cl-letf (((symbol-function 'tts-stop) #'ignore)
                  ((symbol-function 'emacsvox-icon) #'ignore)
                  ((symbol-function 'tts-speak) (lambda (text &rest _) (push text speech))))
          (call-interactively #'other-window)
          (should (= 1 (length speech)))
          (should (string-prefix-p (concat "Right window " name) (pop speech)))
          (setq-local header-line-format (concat "Review " (propertize "Private" 'secret t)))
          (call-interactively #'other-window)
          (should (equal speech (list (concat "Left window " name " Review Private"))))
          (should (equal (emacsvox-aural--replay-copy (car speech))
                         (concat "Left window " name " Review hidden password")))
          (setq speech nil)
          (funcall-interactively #'switch-to-buffer (current-buffer))
          (should (equal speech (list (concat name " Review Private"))))
          (should (equal (emacsvox-aural--replay-copy (car speech))
                         (concat name " Review hidden password"))))))))

(ert-deftest emacsvox-core-window-deletion-follows-the-actual-layout ()
  "Keep protected windows and announce only the windows actually deleted."
  (save-window-excursion
    (delete-other-windows)
    (let ((home (selected-window)) kept events)
      (unwind-protect
          (cl-labels
              ((check (this-command expected)
                 (setq events nil)
                 (cl-letf (((symbol-function 'emacsvox-icon)
                            (lambda (icon) (push icon events)))
                           ((symbol-function 'emacsvox-speak-mode-line)
                            (lambda () (push emacsvox-aural-submission-occasion events)))
                           ((symbol-function 'message)
                            (lambda (fmt &rest args)
                              (when fmt (push (apply #'format-message fmt args) events)))))
                   (prog1 (call-interactively this-command)
                     (should (equal (reverse events) expected))))))
            (check 'delete-other-windows
                   (if (or noninteractive executing-kbd-macro)
                       '(inspection)
                     '("No other windows to delete" inspection)))
            (setq kept (split-window-right))
            (set-window-parameter kept 'no-delete-other-windows t)
            (check 'delete-other-windows '(inspection))
            (should (window-live-p kept))
            (let ((removed (split-window-below)))
              (check 'delete-other-windows '("Deleted 1 window" window-resize state-change))
              (should (window-live-p kept))
              (should-not (window-live-p removed)))
            (set-window-parameter home 'delete-window (lambda (_) 'kept))
            (should (eq (check 'delete-window '(inspection)) 'kept))
            (should (eq home (selected-window)))
            (set-window-parameter home 'delete-window nil)
            (check 'delete-window '(close-object state-change))
            (should-not (window-live-p home))
            (should (eq kept (selected-window)))
            (should-error (check 'delete-window nil))
            (should-not events))
        (when (window-live-p home) (set-window-parameter home 'delete-window nil))
        (when (window-live-p kept) (set-window-parameter kept 'no-delete-other-windows nil))))))

(ert-deftest emacsvox-core-window-size-advice-reports-dimensions ()
  "Interactive window resizing reports the current dimensions."
  (let ((ems--interactive-fn-name 'shrink-window)
        events)
    (cl-letf (((symbol-function 'window-height) (lambda (&rest _) 18))
              ((symbol-function 'window-width) (lambda (&rest _) 72))
              ((symbol-function 'message)
               (lambda (format-string &rest arguments)
                 (push
                  (apply #'format format-string arguments)
                  events))))
      (emacsvox--advice-shrink-window-after)
      (emacsvox--advice-balance-windows-after))
    (should
     (equal
      (nreverse events)
      '("Current window has 18 lines and 72 columns")))))

(ert-deftest emacsvox-expand-abbrev-reports-the-actual-replacement ()
  "Read the whole expansion and keep hidden text out of speech."
  (require 'abbrev)
  (dolist (kind '(plain hidden none readonly programmatic))
    (with-temp-buffer
      (let ((local-abbrev-table (make-abbrev-table))
            (global-abbrev-table (make-abbrev-table))
            (abbrev-suggest nil)
            last-abbrev last-abbrev-text last-abbrev-location speech)
        (insert "Place new york")
        (save-excursion (insert " tomorrow"))
        (abbrev-table-put local-abbrev-table :regexp "\\(new york\\)")
        (unless (memq kind '(none programmatic))
          (define-abbrev local-abbrev-table "new york" "Manhattan"))
        (when (eq kind 'hidden)
          (overlay-put (make-overlay 5 (point-max)) 'invisible t))
        (let ((buffer-read-only (memq kind '(readonly programmatic))))
          (cl-letf (((symbol-function 'tts-speak)
                     (lambda (text) (push text speech)))
                    ((symbol-function 'emacsvox-aural-submit)
                     (lambda (text &rest options)
                       (push (list text (plist-get options :module)
                                   (plist-get options :occasion)
                                   (plist-get options :facts))
                             speech))))
            (pcase kind
              ('readonly (should-error (call-interactively #'expand-abbrev)
                                       :type 'buffer-read-only))
              ('programmatic (should-not (expand-abbrev)))
              ('none (should-not (call-interactively #'expand-abbrev)))
              (_ (should (call-interactively #'expand-abbrev))
                 (should (equal (buffer-string) "Place Manhattan tomorrow"))))))
        (pcase kind
          ('plain (should (equal speech '(("Manhattan" abbrev edit nil)))))
          ('none (should (equal speech '(("No abbreviation to expand" abbrev state-change
                                          (:events (operation-failed)))))))
          (_ (should-not speech)))))))

(ert-deftest emacsvox-expand-abbrev-reads-visible-results-and-redacts-records ()
  "Use the visible replacement even beside a mark or on a marked shortcut."
  (require 'abbrev)
  (require 'emacsvox-test-speech)
  (dolist (kind '(shortcut adjacent marked muted missed))
    (ert-info ((symbol-name kind))
      (with-temp-buffer
        (setq-local voice-lock-mode t)
        (let ((local-abbrev-table (make-abbrev-table))
              (global-abbrev-table (make-abbrev-table))
              (abbrev-suggest nil)
              last-abbrev last-abbrev-text last-abbrev-location)
          (unless (eq kind 'missed)
            (define-abbrev local-abbrev-table "fr"
              (concat "Red Pear "
                      (pcase kind
                        ('marked (propertize "Oranges" 'secret t))
                        ('muted (propertize "Oranges" 'personality 'inaudible))
                        (_ "Oranges")))))
          (insert "Home " (if (eq kind 'shortcut) (propertize "fr" 'secret t) "fr"))
          (save-excursion (insert " Fresh"))
          (when (memq kind '(adjacent missed))
            (overlay-put (make-overlay (point) (1+ (point)) nil t nil) 'secret t))
          (let* ((out (emacsvox-test--command-output 'expand-abbrev))
                 (wire (car out)))
            (should-not (string-match-p "Home\\|Fresh" wire))
            (if (eq kind 'missed)
                (should (string-search "No abbreviation to expand" wire))
              (should (equal "Home Red Pear Oranges Fresh" (buffer-string)))
              (should (string-search "Red Pear" wire))
              (pcase kind
                ('marked
                 (emacsvox-test--check-live-only out "Oranges")
                 (should (string-search "Red Pear" (nth 2 out))))
                ('muted (should-not (string-search "Oranges" wire)))
                (_ (should (string-search "Oranges" wire)))))))))))

(ert-deftest emacsvox-expand-abbrev-at-a-folded-heading ()
  "Read an expanded heading up to the start of its collapsed body."
  (require 'abbrev)
  (require 'org)
  (require 'emacsvox-test-speech)
  (with-temp-buffer
    (let ((org-mode-hook nil)) (org-mode))
    (let ((local-abbrev-table (make-abbrev-table))
          (global-abbrev-table (make-abbrev-table))
          (abbrev-suggest nil)
          last-abbrev last-abbrev-text last-abbrev-location)
      (define-abbrev local-abbrev-table "ny" "New York")
      (insert "* City ny\nBodyWords\n* Next\n")
      (goto-char 1)
      (org-fold-hide-subtree)
      (end-of-line)
      (should (invisible-p (point)))
      (pcase-let ((`(,wire ,plans ,history ,log)
                   (emacsvox-test--command-output 'expand-abbrev)))
        (should (equal (buffer-substring-no-properties 1 (point)) "* City New York"))
        (should-not (invisible-p (1- (point))))
        (should (invisible-p (point)))
        (should (length= plans 1))
        (should (eq 'abbrev (plist-get (emacsvox-aural-concrete-plan-context
                                        (car plans)) :module)))
        (dolist (text (list wire history log))
          (should (string-search "New York" text))
          (should-not (string-search "BodyWords" text)))))))

(ert-deftest emacsvox-core-space-deletion-only-cues-an-actual-edit ()
  "A prefix can restrict deletion to the empty space before point."
  (dolist (case '((delete-horizontal-space "a   b" 2 (4) "a   b")
                  (delete-horizontal-space "a   b" 3 (4) "a  b")
                  (delete-horizontal-space "a\t b" 2 nil "ab")
                  (delete-horizontal-space "a\nb" 2 nil "a\nb")
                  (delete-all-space "a \n b" 3 nil "ab")
                  (delete-all-space "a \n b" 3 (4) "a\n b")))
    (pcase-let ((`(,command ,input ,pos ,prefix ,output) case))
      (with-temp-buffer
        (insert input)
        (goto-char pos)
        (let ((current-prefix-arg prefix) events)
          (cl-letf (((symbol-function 'emacsvox-icon)
                     (lambda (icon) (push icon events)))
                    ((symbol-function 'emacsvox-aural-submit-actions)
                     (lambda (&rest args)
                       (push (list (plist-get args :occasion) (plist-get args :facts)
                                   (plist-get args :compatibility-actions))
                             events))))
            (call-interactively command)
            (should (equal (buffer-string) output))
            (should (equal events
                           (unless (equal input output)
                             (list (list 'edit '(:edit-operation deletion)
                                         (list (emacsvox-aural-compatibility-icon
                                                'delete-object)))))))
            (setq events nil)
            (funcall command)
            (let ((buffer-read-only t))
              (should-error (call-interactively command) :type 'buffer-read-only))
            (should-not events)))))))

(ert-deftest emacsvox-core-graphical-window-feedback-survives-interruption ()
  "Finish interrupting old speech before the window cue and destination."
  (skip-unless (display-graphic-p))
  (let* ((target (generate-new-buffer "WindowTarget"))
         (other (generate-new-buffer "OtherTarget"))
         (tts-speaker-process (make-pipe-process :name "window-return" :noquery t))
         (tts-notify-process tts-speaker-process) (tts-program "log-null") (tts-quiet nil)
         (emacsvox-speak-messages nil) (emacsvox-play-program nil)
         (emacsvox-aural-plan-presented-hook nil))
    (unwind-protect
        (save-window-excursion
          (dolist (buffer (list target other))
            (with-current-buffer buffer
              (setq-local emacsvox-use-icons t)
              (setq-local header-line-format nil)))
          (delete-other-windows)
          (switch-to-buffer target)
          (cl-labels
              ((check (command cue destination &rest arguments)
                 (ert-info ((format "Feedback for %s" command))
                   (let ((send (symbol-function 'process-send-string)) events)
                     (cl-letf (((symbol-function 'tts-voice-reset-code) (lambda () ""))
                               ((symbol-function 'process-send-string)
                                (lambda (process packet)
                                  (when (eq process tts-speaker-process)
                                    (cond
                                     ((equal packet "s\n") (push 'stop events))
                                     ((string-search cue packet) (push 'cue events))
                                     ((string-search (buffer-name destination) packet)
                                      (push 'destination events))))
                                  (funcall send process packet))))
                       (let ((this-command command) (current-prefix-arg nil))
                         (if arguments
                             (apply #'funcall-interactively command arguments)
                           (call-interactively command)))
                       (emacsvox-aural-flush-pending-deliveries tts-speaker-process))
                     (should (eq (window-buffer) destination))
                     (should (equal (nreverse events) '(stop cue destination)))))))
            (check 'split-window-right "window-resize" target)
            (set-window-buffer (next-window) other)
            (check 'other-window "select-object" other)
            (check 'delete-window "close-object" target)
            (check 'split-window-below "window-resize" target)
            (check 'delete-other-windows "window-resize" target)
            (check 'switch-to-buffer "select-object" other other)
            (check 'switch-to-buffer "select-object" target target)
            (let ((buffer-read-only t))
              (check 'emacsvox-speak-mode-line "unmodified-object" target))
            (let* ((file (make-temp-file "WindowFile"))
                   (visited (find-file-noselect file)))
              (unwind-protect
                  (progn
                    (with-current-buffer visited (setq-local emacsvox-use-icons t))
                    (check 'find-file "open-object" visited file)
                    (set-buffer-modified-p t)
                    (check 'emacsvox-speak-mode-line "modified-object" visited))
                (with-current-buffer visited (set-buffer-modified-p nil))
                (kill-buffer visited)
                (delete-file file)))
            (switch-to-buffer target)
            (dolist (command '(kill-buffer kill-current-buffer))
              (let ((source (generate-new-buffer "ClosingBuffer")))
                (unwind-protect
                    (progn
                      (switch-to-buffer source)
                      (if (eq command 'kill-buffer)
                          (check command "close-object" target source)
                        (check command "close-object" target))
                      (should-not (buffer-live-p source)))
                  (when (buffer-live-p source) (kill-buffer source)))))))
      (delete-process tts-speaker-process)
      (when (buffer-live-p target) (kill-buffer target))
      (when (buffer-live-p other) (kill-buffer other)))))

(ert-deftest emacsvox-core-graphical-display-buffer-verifies-window ()
  "Report a displayed buffer once, with its visible label and a surviving cue."
  (skip-unless (display-graphic-p))
  (let* ((origin (generate-new-buffer "Window origin"))
         (target (generate-new-buffer "PrivateWindow: Reader"))
         (tts-speaker-process (make-pipe-process :name "display" :noquery t))
         (emacsvox-last-message nil)
         (tts-notify-process tts-speaker-process)
         (tts-quiet nil) (tts-program "log-null") (emacsvox-play-program nil)
         (emacsvox-speak-messages t) (inhibit-message nil)
         (emacsvox-aural--pending-deliveries (make-hash-table :test #'equal))
         (emacsvox-aural-presentation-history-limit 20))
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer origin)
          (with-current-buffer target
            (setq-local header-line-format (propertize "PrivateWindow" 'secret t)
                        buffer-read-only t))
          (dolist (form '(automatic suppressed suppressed buffer name))
            (delete-other-windows)
            (setq-local emacsvox-use-icons t)
            (let* ((emacsvox-aural-presentation-history nil)
                   result writes plans
                   (emacsvox-aural-plan-presented-hook
                    (list (lambda (plan) (push plan plans)))))
              (cl-letf (((symbol-function 'process-send-string)
                         (lambda (process command)
                           (when (eq process tts-speaker-process) (push command writes))))
                        ((symbol-function 'tts-voice-reset-code) (lambda () "")))
                (setq result
                      (funcall (if (eq form 'automatic) #'funcall #'funcall-interactively)
                               #'display-buffer
                               (if (eq form 'name) (buffer-name target) target)
                               (if (memq form '(automatic suppressed))
                                   '((display-buffer-no-window) (allow-no-window . t))
                                 '(display-buffer-pop-up-window))))
                (emacsvox-aural-flush-pending-deliveries tts-speaker-process))
              (let ((wire (apply #'concat (nreverse writes))))
                (if (memq form '(automatic suppressed))
                    (progn
                      (should-not result)
                      (should-not (get-buffer-window target))
                      (should-not (string-match-p "open-object\\|Displayed" wire))
                      (if (eq form 'automatic)
                          (should-not (string-search "No window opened" wire))
                        (should (string-match "No window opened" wire))
                        (should-not (string-search "No window opened" wire (match-end 0)))
                        (should (equal (plist-get
                                        (emacsvox-aural-concrete-plan-facts (car plans)) :events)
                                       '(operation-failed)))))
                  (should (eq (window-buffer result) target))
                  (should-not (eq result (selected-window)))
                  (should (string-match "open-object" wire))
                  (should-not (string-match-p "open-object\\|^s$" wire (match-end 0)))
                  (should (string-match "Displayed PrivateWindow" wire (match-end 0)))
                  (should-not (string-search "Displayed" wire (match-end 0)))
                  (should (string-match "Reader" wire (match-end 0)))
                  (let* ((entry (car plans))
                         (facts (emacsvox-aural-concrete-plan-facts entry))
                         (context (emacsvox-aural-concrete-plan-context entry)))
                    (should (eq (plist-get context :module) 'core))
                    (should (eq (plist-get context :occasion) 'state-change))
                    (should (eq (plist-get facts :role) 'buffer-entry))
                    (should (memq 'read-only (plist-get facts :states)))))
                (should-not
                 (string-search "PrivateWindow"
                                (prin1-to-string
                                 (list plans emacsvox-aural-presentation-history))))))))
      (delete-process tts-speaker-process)
      (kill-buffer origin)
      (kill-buffer target))))

(ert-deftest emacsvox-core-page-speech-preserves-the-selection-and-mark-rings ()
  (require 'emacsvox-test-speech)
  (dolist (active '(nil t))
    (with-temp-buffer
      (insert "First page\n\fSecond page\n\fLast page\n")
      (goto-char (point-min))
      (set-marker (mark-marker) 4)
      (let ((transient-mark-mode t) (mark-active active)
            (mark-ring nil) (global-mark-ring nil))
        (dolist (command '(emacsvox-speak-page backward-page forward-page forward-page
                           forward-page forward-page backward-page))
          (let ((out (emacsvox-test--command-output command)))
            (should (= 4 (mark t)))
            (should (eq mark-active active))
            (should-not mark-ring)
            (should-not global-mark-ring)
            (when (eq command 'emacsvox-speak-page)
              (should (bobp))
              (should (string-search "First page" (car out))))))))))

(ert-deftest emacsvox-core-page-speech-follows-motion-once ()
  (require 'emacsvox-test-speech)
  (with-temp-buffer
    (insert "First page\n\fLast page\n\f")
    (goto-char (point-min))
    (should-not (cadr (emacsvox-test--command-output #'backward-page)))
    (let ((out (emacsvox-test--command-output #'forward-page)))
      (should (looking-at-p "Last page"))
      (should (= 1 (length (cadr out))))
      (should (string-search "Last page" (car out))))
    (let ((out (emacsvox-test--command-output #'forward-page)))
      (should (eobp))
      (should (= 1 (length (cadr out))))
      (should (string-search "bottom" (car out)))
      (should-not (string-search "Last page" (car out))))
    (should-not (cadr (emacsvox-test--command-output #'forward-page)))
    (let ((out (emacsvox-test--command-output #'backward-page)))
      (should (= 1 (length (cadr out))))
      (should (string-search "Last page" (car out))))
    (should-not (cadr (emacsvox-test--command-output #'backward-page 0)))))

(provide 'emacsvox-core-migration-tests)
;;; emacsvox-core-migration-tests.el ends here

;;; emacsvox-terminal-boundary-tests.el --- Check terminal module boundaries -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Commentary:

;; Inspect maintained source even when EAT is absent.  Check assignments
;; and call sites as well as library declarations.  Replay tests cover
;; the actual lifetime of callbacks and indirect changes to shared data.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'subr-x)

(require 'emacsvox-terminal-test-paths)

(defun emacsvox-terminal-boundary--adapters ()
  "Pair each adapter library with the entry point for that emulator."
  (let ((base (expand-file-name "terminal/adapters/" emacsvox-terminal-test--lisp)))
    (cl-loop for file in (emacsvox-terminal-test--sources)
             when (string-prefix-p base file)
             collect (let ((package (car (split-string (file-relative-name file base) "/"))))
                       (cons (intern (file-name-base file))
                             (intern (concat "emacsvox-" package)))))))

(defun emacsvox-terminal-boundary--reader-libraries ()
  "Include reader helpers and editor detectors as well as registered entries."
  (let ((base (expand-file-name "terminal/readers/" emacsvox-terminal-test--lisp)))
    (cl-loop for file in (emacsvox-terminal-test--sources)
             when (string-prefix-p base file) collect (intern (file-name-base file)))))

(defun emacsvox-terminal-boundary--forms ()
  "Read terminal reader and adapter forms paired with their library."
  (let (forms)
    (dolist (file (emacsvox-terminal-test--sources))
      (let ((library (intern (file-name-base file))))
        (with-temp-buffer
          (insert-file-contents file)
          (goto-char (point-min))
          (condition-case nil
              (while t (push (cons library (read (current-buffer))) forms))
            (end-of-file nil)))))
    forms))

(defun emacsvox-terminal-boundary--walk (form visit &optional literal)
  "Visit each non-quoted list in FORM and pass quoted data to LITERAL."
  (when (consp form)
    (if (eq (car form) 'quote)
        (when literal (funcall literal (cadr form)))
      (funcall visit form)
      (while (consp form)
        (emacsvox-terminal-boundary--walk (car form) visit literal)
        (setq form (cdr form))))))

(defun emacsvox-terminal-boundary--writes (form)
  "Return places directly assigned by FORM."
  (pcase (car form)
    ((or 'setq 'setq-local 'setf 'cl-psetf)
     (cl-loop for (place _) on (cdr form) by #'cddr collect place))
    ((or 'push 'cl-pushnew) (list (nth 2 form)))
    ((or 'pop 'cl-incf 'cl-decf 'set-marker) (list (cadr form)))))

(ert-deftest emacsvox-eat-state-has-one-writer ()
  "Report buffer state assigned by functions in multiple terminal libraries."
  (let ((forms (emacsvox-terminal-boundary--forms))
        (variables (make-hash-table :test #'eq))
        (writes (make-hash-table :test #'eq)))
    (dolist (item forms)
      (when (memq (cadr item) '(defvar-local defcustom))
        (puthash (caddr item) t variables)))
    (should (gethash 'emacsvox-terminal--generation variables))
    (dolist (item forms)
      (when (memq (cadr item) '(defun defmacro cl-defun defsubst))
        (emacsvox-terminal-boundary--walk
         (cdddr item)
         (lambda (form)
           (dolist (place (emacsvox-terminal-boundary--writes form))
             (let ((name (if (eq (car-safe place) 'plist-get) (cadr place) place)))
               (when (gethash name variables)
                 (cl-pushnew (car item) (gethash name writes)))))))))
    (should (gethash 'emacsvox-terminal--screen-snapshot writes))
    (maphash (lambda (name libraries)
               (when (cdr libraries) (ert-fail (list name 'written-in libraries))))
             writes)))

(defun emacsvox-terminal-boundary--session-table (forms name)
  "Read the literal table NAME from FORMS without loading a session."
  (or (cl-loop for (library kind symbol value) in forms
               when (and (eq library 'emacsvox-terminal-session)
                         (eq kind 'defconst) (eq symbol name) (eq (car-safe value) 'quote))
               return (cadr value))
      (ert-fail (list 'missing-session-table name))))

(ert-deftest emacsvox-terminal-adapter-call-sites ()
  "Check operation names and argument counts even for absent optional hooks."
  (let* ((forms (emacsvox-terminal-boundary--forms))
         (operations (emacsvox-terminal-boundary--session-table forms 'emacsvox-terminal--adapter-operations))
         (properties (emacsvox-terminal-boundary--session-table forms 'emacsvox-terminal--adapter-properties))
         (evidence (emacsvox-terminal-boundary--session-table forms 'emacsvox-terminal--capability-values)))
    (dolist (item forms)
      (emacsvox-terminal-boundary--walk
       (cdr item)
       (lambda (form)
         (let ((key (car-safe (cdr form))))
           (pcase (car form)
             ('emacsvox-terminal--call
              (unless (equal (length (cddr form)) (cadr (assq key operations)))
                (ert-fail (list (car item) 'invalid-operation form))))
             ('emacsvox-terminal--property
              (unless (or (eq (caddr item) 'emacsvox-terminal--call) (memq key properties))
                (ert-fail (list (car item) 'invalid-property key))))
             ('emacsvox-terminal--capability
              (unless (assq key evidence)
                (ert-fail (list (car item) 'invalid-capability key)))))))))))

(ert-deftest emacsvox-terminal-shared-code-uses-the-adapter ()
  "Keep emulator access and pending command state behind their owners."
  (let ((adapters (emacsvox-terminal-boundary--adapters)))
    (dolist (item (emacsvox-terminal-boundary--forms))
      (let* ((library (car item))
             (name (nth 2 item))
             (symbols (flatten-tree (cdr item)))
             (adapter (alist-get library adapters)))
        (unless (or adapter (eq library 'emacsvox-terminal)
                    (string-prefix-p "emacsvox-terminal-" (symbol-name library)))
          (ert-fail (list library 'shared-library-name)))
        (when (and (not (eq library 'emacsvox-terminal-session))
                   (memq 'emacsvox-terminal--adapter symbols))
          (ert-fail (list library name 'reads-adapter-directly)))
        (dolist (owner '((emacsvox-terminal-mux-input
                          emacsvox-terminal--mux-prefix emacsvox-terminal--mux-request)
                         (emacsvox-terminal-feedback
                          emacsvox-terminal--last-likely-focus emacsvox-terminal--last-focus-presentation-identity)
                         (emacsvox-terminal-completion
                          emacsvox-terminal--completion-snapshot emacsvox-terminal--last-completion-output)
                         (emacsvox-terminal-background
                          emacsvox-terminal--unread-output-count emacsvox-terminal--last-background-cue-at
                          emacsvox-terminal--background-output-started-at
                          emacsvox-terminal--background-output-pending-p)))
          (unless (eq library (car owner))
            (dolist (slot (cdr owner))
              (when (memq slot symbols)
                (ert-fail (list library name 'bypasses (car owner) slot))))))
        (when (or (not adapter)
                  (and (symbolp name)
                       (string-prefix-p "emacsvox-terminal--" (symbol-name name))))
          (dolist (symbol symbols)
            (when (and (symbolp symbol)
                       (string-match-p
                        (rx bos (or (seq (or "eat" "term" "ghostel" "vterm") "-")
                                    (seq "emacsvox-" (or "eat" "eterm" "ghostel" "vterm")
                                         (or "--" "-review--"))))
                        (symbol-name symbol))
                       ;; Keep the published fragment and rule identifiers.
                       (not (memq symbol '(eat-separator-content
                                           eat-separator-silent-content))))
              (ert-fail (list library name 'uses-renderer symbol)))))))))

(defun emacsvox-terminal-boundary--check-entry (form)
  "Evaluate FORM in a clean Emacs, preferring newer sources from startup."
  (let ((process-environment (copy-sequence process-environment)))
    (setenv "EMACSLOADPATH" nil)
    (setenv "TTS_PROGRAM" (expand-file-name "servers/log-null" emacsvox-terminal-test--root))
    (with-temp-buffer
      (unless (zerop (call-process
                      (expand-file-name invocation-name invocation-directory) nil t nil
                      "-Q" "--batch" "-L" emacsvox-terminal-test--lisp
                      "--eval" "(setq load-prefer-newer t)"
                      "-l" "emacsvox-preamble" "--eval" (prin1-to-string form)))
        (ert-fail (buffer-string))))))

(defun emacsvox-terminal-boundary--check-standalone (library form)
  "Exercise LIBRARY with FORM when only terminal code is available."
  (with-temp-buffer
    (unless (zerop (emacsvox-terminal-test--isolated
                    library "--eval" (prin1-to-string form)))
      (ert-fail (buffer-string)))))

(ert-deftest emacsvox-terminal-completion-from-saved-screens ()
  "Distinguish expansions, lists and unrelated output using only saved rows."
  (emacsvox-terminal-boundary--check-entry
   '(let ((load-prefer-newer t))
      (require 'emacsvox-terminal-completion-change)
      (cl-labels ((screen (text &optional alternate)
                    (let ((rows (split-string text "\n")))
                      (list :generation 1 :size '(40 . 6) :rows rows :text text
                            :alternate-screen alternate :cursor-type :block
                            :cursor-row (1- (length rows))
                            :cursor-offset (length text) :cursor-column (length (car (last rows)))))))
        (let* ((before (screen "$ git pu"))
               (after (screen "$ git pu\npull    push\n$ git pu"))
               (change (emacsvox-terminal--completion-change before after)))
          (unless (and (equal (plist-get (plist-get change :candidates) :items) '("pull" "push"))
                       (not (plist-get change :text))
                       (not (emacsvox-terminal--completion-change before (screen "unrelated")))
                       (equal "pull" (plist-get (emacsvox-terminal--completion-change
                                                 before (screen "$ git pull ")) :text)))
            (error "Expected one result at the original prompt")))
        (let ((old (screen "host$ cd ~/sr" t)))
          (unless (and (equal "src/" (plist-get (emacsvox-terminal--completion-change
                                                 old (screen "host$ cd ~/src/" t)) :text))
                       (not (emacsvox-terminal--completion-change
                             old (screen "host$ cd ~/sr\nother row" t)))
                       (not (emacsvox-terminal--completion-change
                             old (plist-put (screen "host$ cd ~/src/" t) :cursor-type :unknown)))
                       (not (emacsvox-terminal--completion-change
                             old (plist-put (screen "host$ cd ~/src/" t) :generation 2))))
            (error "An alternate screen completion must extend the same row"))))
      (dolist (library '(emacsvox-terminal-session emacsvox-terminal-clock
                         emacsvox-terminal-completion emacsvox-terminal-completion-feedback
                         emacsvox-terminal-presentation emacsvox-terminal-submission))
        (when (featurep library) (error "Completion recognition loaded %s" library))))))

(ert-deftest emacsvox-terminal-completion-tracker-without-screen-or-speech ()
  "Keep confirmed rows through timeout and cancellation until a reset."
  (emacsvox-terminal-boundary--check-standalone
   "emacsvox-terminal-completion"
   '(progn
      (with-temp-buffer
        (let ((before '(:rows ("router# sh")))
              (help '(:layout rows :rows ("show  Show status") :row-count 1 :confidence anchored)))
          (emacsvox-terminal--begin-completion before)
          (unless (eq before (emacsvox-terminal--current-completion-screen))
            (error "Lost the screen before Tab"))
          (emacsvox-terminal--accept-completion-output help)
          (unless (plist-get (emacsvox-terminal--accept-completion-output (copy-tree help)) :repeated)
            (error "A second copy of the same help rows should be silent"))
          (emacsvox-terminal--begin-completion before)
          (emacsvox-terminal--completion-deadline)
          (unless (and (eq 'completion-unconfirmed (emacsvox-terminal--decision-reason))
                       (not (emacsvox-terminal--completion-pending-p))
                       (equal help (emacsvox-terminal--retained-completion)))
            (error "An unanswered Tab must preserve confirmed help rows"))
          (emacsvox-terminal--begin-completion before)
          (emacsvox-terminal--cancel-completion)
          (unless (and (equal help (emacsvox-terminal--retained-completion))
                       (not (emacsvox-terminal--completion-pending-p)))
            (error "Cancelling a second Tab lost the confirmed help rows"))
          (emacsvox-terminal--cancel-completion 'reset)
          (when (emacsvox-terminal--retained-completion)
            (error "A reset kept earlier help rows"))))
      (dolist (library '(emacsvox-terminal-completion-change emacsvox-terminal-completion-feedback
                         emacsvox-terminal-capture emacsvox-terminal-focus emacsvox-terminal-output
                         emacsvox-terminal-feedback emacsvox-preamble emacsvox-aural-submission
                         emacsvox-terminal-editing emacsvox-terminal-motion emacsvox-terminal-input
                         emacsvox-terminal-presentation emacsvox-terminal-submission
                         emacsvox-terminal-decision emacsvox-terminal-delivery))
        (when (featurep library) (error "Tracking Tab loaded %s" library))))))

(ert-deftest emacsvox-terminal-completion-feedback-without-tracker ()
  "Use one count for automatic speech, live review and a frozen list."
  (emacsvox-terminal-boundary--check-entry
   '(let ((load-prefer-newer t)
          (result '(:layout items :rows ("pull    push") :items ("pull" "push")
                    :item-count 2 :row-count 1 :confidence unanchored :repeated t))
          heard)
      (require 'emacsvox-terminal-completion-feedback)
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (lambda (text &rest options)
                   (push (list text (plist-get options :facts)) heard))))
        (emacsvox-terminal--present-inline-completion "src/")
        (emacsvox-terminal--present-completion-output result))
      (unless (equal (nreverse heard)
                     '(("src/" (:role candidate :events (completion-input-updated)))
                       ("Same 2 visible candidates" (:role candidate :events (operation-completed)))))
        (error "A repeated Tab should report just the candidate count"))
      (unless (and (equal (emacsvox-terminal--completion-count-text result 'review)
                          "At least 2 visible candidates retained")
                   (equal (emacsvox-terminal--completion-count-text result 'frozen)
                          "At least 2 visible retained candidates. "))
        (error "Review must describe the visible list even after a repeat"))
      (dolist (library '(emacsvox-terminal-completion emacsvox-terminal-input
                         emacsvox-terminal-presentation emacsvox-terminal-review))
        (when (featurep library) (error "Completion feedback loaded %s" library))))))

(ert-deftest emacsvox-terminal-focus-without-presentation ()
  "Keep review and repeat suppression in step without any speech presenter."
  (emacsvox-terminal-boundary--check-standalone
   "emacsvox-terminal-feedback"
   '(progn
      (with-temp-buffer
        (let ((row '(:kind cursor-row :identity (row 1) :text "First"))
              (uncertain '(:kind highlight :identity (item 2) :confidence medium :text "Second"))
              (screen '(:text "First" :cursor-offset 0)))
          (emacsvox-terminal--remember-screen-change (list :likely-focus row) screen)
          (unless (and (equal row (emacsvox-terminal--claim-focus))
                       (not (emacsvox-terminal--claim-focus))
                       (equal row (emacsvox-terminal--claim-focus t)))
            (error "A repeat needs an explicit request"))
          (emacsvox-terminal--remember-screen-change '(:title-changed t) screen)
          (unless (and (equal row (emacsvox-terminal--retained-focus))
                       (not (emacsvox-terminal--claim-focus)))
            (error "A title change must preserve focus"))
          (emacsvox-terminal--remember-screen-change (list :likely-focus uncertain) screen)
          (unless (and (equal uncertain (emacsvox-terminal--retained-focus))
                       (not (emacsvox-terminal--claim-focus)))
            (error "An uncertain highlight should stay available for review"))
          (emacsvox-terminal--retain-focus row)
          (unless (equal row (emacsvox-terminal--claim-focus))
            (error "Returning to the first row must allow speech"))
          (setq-local emacsvox-terminal--screen-snapshot '(:text "First" :cursor-offset 1))
          (emacsvox-terminal--discard-stale-focus)
          (when (or (emacsvox-terminal--retained-focus) (emacsvox-terminal--claim-focus t))
            (error "A cursor move in the background must retire the row"))
          (dotimes (_ 2)
            (emacsvox-terminal--retain-focus row)
            (unless (emacsvox-terminal--claim-focus) (error "Old focus blocked the new row"))
            (emacsvox-terminal--forget-feedback '(focus))
            (when (emacsvox-terminal--retained-focus) (error "Focus survived expiry")))))
      (dolist (library '(emacsvox-terminal-submission emacsvox-terminal-presentation
                         emacsvox-terminal-delivery emacsvox-terminal-decision
                         emacsvox-terminal-recording emacsvox-preamble))
        (when (featurep library) (error "Focus tracking loaded %s" library))))))

(ert-deftest emacsvox-terminal-deletion-without-presentation ()
  "Confirm a forward deletion without sending adjacent cells to delivery."
  (emacsvox-terminal-boundary--check-entry
   '(let ((load-prefer-newer t))
      (require 'emacsvox-terminal-deletion)
      (with-temp-buffer
        (let ((before '(:rows ("$ abc") :text "$ abc" :cursor-row 0 :cursor-offset 3))
              (after '(:rows ("$ ac") :text "$ ac" :cursor-row 0 :cursor-offset 3)))
          (setq-local emacsvox-terminal--deletion-intent
                      (list :generation 0 :serial 1 :action 'delete-or-eof :count 1
                            :deadline (+ (float-time) 10) :screen before))
          (emacsvox-terminal--commit-deletion 1 (lambda () (error "Unexpected cue")))
          (unless (and (equal (emacsvox-terminal--deletion-response emacsvox-terminal--deletion-intent after)
                              '(removed deletion ("b" delete-or-eof 1)))
                       (null emacsvox-terminal--deletion-intent)
                       (null emacsvox-terminal--deletion-timer))
            (error "Expected just the verified deletion and its key"))))
      (dolist (library '(emacsvox-terminal-deletion-feedback emacsvox-terminal-submission
                         emacsvox-terminal-presentation emacsvox-terminal-delivery))
        (when (featurep library) (error "Deletion detection loaded %s" library))))))

(ert-deftest emacsvox-terminal-deletion-feedback-without-detection ()
  "Present verified input and editor deletions without loading their readers."
  (emacsvox-terminal-boundary--check-entry
   '(let ((load-prefer-newer t) heard)
      (require 'emacsvox-terminal-deletion-feedback)
      (cl-letf (((symbol-function 'emacsvox-speak-edit-operation)
                 (lambda (kind) (push kind heard)))
                ((symbol-function 'emacsvox-speak-this-char)
                 (lambda (char) (push char heard)))
                ((symbol-function 'emacsvox-aural-submit)
                 (lambda (text &rest options)
                   (push (list text (plist-get options :delivery-policy)
                               (plist-get (plist-get options :facts) :edit-operation))
                         heard))))
        (emacsvox-terminal--present-removed-text "a" 'delete-or-eof 1)
        (emacsvox-terminal--present-deletion ?a)
        (emacsvox-terminal--present-removed-text "ab" 'backspace 2)
        (emacsvox-terminal--present-removed-text "ab ")
        (emacsvox-terminal--present-deletion "Selection deleted. Remaining text on the line.")
        (unless (equal (nreverse heard)
                       '(deletion ?a deletion ?a ("b a" replaceable deletion)
                         ("ab" nil deletion)
                         ("Selection deleted. Remaining text on the line." nil deletion)))
          (error "Unexpected deletion feedback")))
      (dolist (library '(emacsvox-terminal-deletion emacsvox-terminal-activity
                         emacsvox-terminal-editor emacsvox-terminal-presentation))
        (when (featurep library) (error "Deletion feedback loaded %s" library))))))

(ert-deftest emacsvox-terminal-activity-without-presentation ()
  "Release a deferred entry once at the original deadline, without speech."
  (emacsvox-terminal-boundary--check-entry
   '(let ((load-prefer-newer t) (expired 0))
      (require 'emacsvox-terminal-activity)
      (with-temp-buffer
        (emacsvox-terminal--start-reader-plan '(:operation launch :timeout completion))
        (let ((timer emacsvox-terminal--activity-timer))
          (emacsvox-terminal--defer-activity-entry
           emacsvox-terminal--activity-action (lambda () (setq expired (1+ expired))))
          (dotimes (_ 2) (apply (timer--function timer) (timer--args timer)))
          (unless (and (= expired 1) (null emacsvox-terminal--activity-action))
            (error "A deferred entry must end with its action"))))
      (dolist (library '(emacsvox-terminal-presentation emacsvox-terminal-delivery
                         emacsvox-terminal-decision))
        (when (featurep library) (error "Activity tracking loaded %s" library))))))

(ert-deftest emacsvox-terminal-background-without-presentation ()
  "Count bursts and acknowledge a return without a renderer or speech server."
  (emacsvox-terminal-boundary--check-entry
   '(let ((load-prefer-newer t) notices)
      (require 'emacsvox-terminal-background)
      (when (featurep 'emacsvox-terminal-presentation)
        (error "Monitoring loaded terminal speech"))
      (with-temp-buffer
        (setq-local emacsvox-terminal-monitor-background-output t)
        (let ((notify (lambda (notice) (push notice notices))))
          (emacsvox-terminal--monitor-background-output 'attention notify)
          (let ((timer emacsvox-terminal--background-output-timer))
            (apply (timer--function timer) (timer--args timer)))
          ;; An expired speech destination still counts its burst silently.
          (emacsvox-terminal--monitor-background-output 'attention notify)
          (let ((timer emacsvox-terminal--background-output-timer))
            (cl-letf (((symbol-function 'emacsvox-terminal--origin-current-p) #'ignore))
              (apply (timer--function timer) (timer--args timer))))
          (emacsvox-terminal--monitor-background-output 'attention notify)
          (switch-to-buffer (current-buffer))
          (setq-local emacsvox-terminal--secure-input-active-p t)
          (emacsvox-terminal--report-background-output notify)
          (unless (equal notices '(cue)) (error "Reported during protected input"))
          (setq emacsvox-terminal--secure-input-active-p nil)
          (emacsvox-terminal--report-background-output notify)
          (emacsvox-terminal--report-background-output notify)
          (unless (equal notices '(3 cue)) (error "Expected one cue and one count")))))))

(ert-deftest emacsvox-terminal-capture-before-layout ()
  "Capture all rows before input selects a pane, preserving the retained grid."
  (emacsvox-terminal-boundary--check-entry
   '(let ((load-prefer-newer t))
      (require 'emacsvox-terminal-capture)
      (with-temp-buffer
        (insert "upper\n" (make-string 16 ?─) "\nlower\n[lab] 0:work*")
        (goto-char (point-min))
        (forward-line 2)
        (emacsvox-terminal--attach
         '(:name "Test" :owns-buffer always :live always :cursor point :cursor-end identity
           :following always :alternate always :wrap ignore
           :capabilities (:cursor-visibility reported :alternate-screen reported
                          :redraw completed :protected-input explicit)
           :capture (lambda () (emacsvox-terminal--snapshot
                                (point-min) (point-max) (point) '(2 . 0) '(16 . 4) 'box t nil nil))))
        (let ((grid (emacsvox-terminal--capture-screen)))
          (unless (equal (plist-get grid :rows) (split-string (buffer-string) "\n"))
            (error "Capture lost rows outside the focused pane"))
          (when (featurep 'emacsvox-terminal-layout)
            (error "Grid capture loaded pane detection"))
          (emacsvox-terminal--publish-views grid nil)
          (require 'emacsvox-terminal-editing)
          (unless (equal (plist-get (emacsvox-terminal--capture-view) :rows) '("lower"))
            (error "Editing lost the focused pane"))
          (unless (eq grid (emacsvox-terminal--retained-display))
            (error "Checking input replaced the retained display")))))))

(ert-deftest emacsvox-terminal-layout-from-saved-rows ()
  "Find the active pane, trace its window and review it without a live session."
  (emacsvox-terminal-boundary--check-entry
   '(let* ((load-prefer-newer t)
           (rows (list "upper" (make-string 16 ?─) "lower" "[lab] 0:work*"))
           (text (string-join rows "\n"))
           (raw (list :rows rows :text text :size '(16 . 4) :alternate-screen t
                      :cursor-row 2 :cursor-column 0 :cursor-offset (string-search "lower" text))))
      (require 'emacsvox-terminal-layout)
      (let ((active (plist-get (emacsvox-terminal--layout-views raw) :active)))
        (unless (equal (plist-get active :rows) '("lower"))
          (error "Expected only the focused pane"))
        (when (featurep 'emacsvox-terminal-windows)
          (error "Pane selection loaded window enumeration"))
        (require 'emacsvox-terminal-windows)
        (unless (equal (caar (emacsvox-terminal--window-locations active raw)) '(tmux "lab" "0"))
          (error "Lost the enclosing tmux window"))
        (require 'emacsvox-terminal-navigation)
        (when (featurep 'emacsvox-terminal-layout-review)
          (error "Navigation loaded layout review"))
        (require 'emacsvox-terminal-layout-review)
        (unless (equal (emacsvox-terminal--layout-description raw nil)
                       "tmux window 0, work. 2 panes. Top pane. Bottom pane, selected.")
          (error "Review lost the original two-pane layout"))
        (when (or (featurep 'emacsvox-terminal-session) (featurep 'emacsvox-terminal-mux))
          (error "Saved rows required a session or a command dispatcher"))))))

(ert-deftest emacsvox-terminal-mux-input-before-interaction ()
  "Route a delivered prefix and command independently of general feedback."
  (emacsvox-terminal-boundary--check-entry
   '(let ((load-prefer-newer t))
      (require 'emacsvox-terminal-mux-input)
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (emacsvox-terminal--attach
         '(:name "Test" :owns-buffer always :live always :cursor point :cursor-end identity
           :following always :alternate always :capture ignore :wrap ignore))
        (setq-local emacsvox-terminal--screen-snapshot
                    '(:rows ("one" "" "[lab] 0:work*") :text "one\n\n[lab] 0:work*"
                      :size (16 . 3) :cursor-row 0 :cursor-column 0 :cursor-offset 0
                      :alternate-screen t))
        (emacsvox-terminal--delivered-control-key ?\C-b nil 1)
        (unless (emacsvox-terminal--mux-prefix-pending-p) (error "Missing tmux prefix"))
        (let ((path (emacsvox-terminal--delivered-control-key ?n nil 1))
              (request (emacsvox-terminal--take-mux-request)))
          (unless (and (equal (caar path) '(tmux "lab" "0"))
                       (equal path (plist-get request :origin))
                       (eq (plist-get request :command) 'window))
            (error "Window command lost its destination")))
        (when (or (emacsvox-terminal--mux-prefix-pending-p) (emacsvox-terminal--take-mux-request))
          (error "A second reply could claim the same key")))
      (require 'emacsvox-terminal-echo)
      (dolist (library '(emacsvox-terminal-interaction emacsvox-terminal-scheduler
                         emacsvox-terminal-layout-review emacsvox-terminal-input))
        (when (featurep library) (error "Command tracking or echo loaded %s" library))))))

(ert-deftest emacsvox-terminal-settings-before-attachment ()
  "Load saved defaults in either order and share each terminal's local overrides."
  (emacsvox-terminal-boundary--check-entry
   '(let ((load-prefer-newer t))
      ;; The init file can load Custom before it loads any terminal.
      (custom-set-variables '(emacsvox-eat-autospeak nil)
                            '(emacsvox-eat-verbosity 'verbose nil nil "Keep detail")
                            '(emacsvox-terminal-progress-interval 30))
      (setq emacsvox-eat-prompt-feedback 'silent)
      (require 'emacsvox-terminal-settings)
      (let ((groups (get 'emacsvox 'custom-group)))
        (unless (and (assq 'emacsvox-terminal groups)
                     (not (assq 'emacsvox-eat groups))
                     (equal (get 'emacsvox-eat 'custom-group)
                            (get 'emacsvox-terminal 'custom-group)))
          (error "Both names should open one set of terminal options")))
      (unless (and (not emacsvox-terminal-autospeak)
                   (eq emacsvox-terminal-verbosity 'verbose)
                   (eq emacsvox-terminal-prompt-feedback 'silent)
                   (= emacsvox-eat-progress-interval 30)
                   (equal (get 'emacsvox-terminal-verbosity 'saved-variable-comment) "Keep detail")
                   (not (get 'emacsvox-eat-verbosity 'saved-value)))
        (error "Lost or duplicated a saved terminal setting"))
      (custom-set-variables '(emacsvox-eat-running-output 'latest))
      (with-temp-buffer
        (setq emacsvox-eat-autospeak t emacsvox-terminal-running-output 'all)
        (unless (and emacsvox-terminal-autospeak (eq emacsvox-eat-running-output 'all)
                     (let ((emacsvox-eat-verbosity 'terse)) (eq emacsvox-terminal-verbosity 'terse)))
          (error "Terminal preferences do not share a local binding")))
      (unless (and (not emacsvox-eat-autospeak) (eq emacsvox-terminal-running-output 'latest)
                   (eq emacsvox-eat-verbosity 'verbose) (not (featurep 'emacsvox-eat)))
        (error "Local changes leaked to other terminals"))
      (let* ((custom-file (make-temp-file "terminal-settings-" nil ".el"))
             (user-init-file custom-file))
        (unwind-protect
            (progn
              (customize-set-variable 'emacsvox-eat-verbosity 'normal)
              (unless (get 'emacsvox-terminal-verbosity 'customized-value)
                (error "Custom did not record the new detail level"))
              (customize-save-variable 'emacsvox-eat-verbosity 'terse)
              (set-default 'emacsvox-terminal-verbosity 'normal)
              (load custom-file nil t)
              (unless (eq emacsvox-terminal-verbosity 'terse)
                (error "A stale setting overrode the last save"))
              (with-temp-buffer
                (insert-file-contents custom-file)
                (when (search-forward "emacsvox-eat-verbosity" nil t)
                  (error "Custom saved a second terminal preference"))))
          (delete-file custom-file))))))

(ert-deftest emacsvox-terminal-explanation-before-attachment ()
  "Explain policy and saved decisions without scheduling or delivering output."
  (emacsvox-terminal-boundary--check-entry
   '(progn
      (require 'emacsvox-terminal-explanation)
      (with-temp-buffer
        (unless (stringp (emacsvox-terminal--explain-view))
          (error "Missing initial explanation"))
        (setq-local emacsvox-eat-autospeak nil)
        (unless (string-match-p "Foreground output is off" (emacsvox-terminal--explain-view))
          (error "Explanation missed the local output policy"))
        (emacsvox-terminal--remember-line-result 'deleted-character)
        (unless (string-suffix-p "Control-D deleted a character" (emacsvox-terminal--explain-view))
          (error "Explanation missed the local edit"))
        (unless (string-match-p "Speech requested at 4 milliseconds"
                                (emacsvox-terminal--explain-recording
                                 '(:events ((0 input) (1 sent) (4 submission)))))
          (error "Explanation missed the recorded speech request")))
      (dolist (library '(emacsvox-terminal-scheduler emacsvox-terminal-delivery
                         emacsvox-terminal-review-mode emacsvox-eat emacsvox-ghostel emacsvox-eterm))
        (when (featurep library)
          (error "Explanation loaded %s" library))))))

(defun emacsvox-terminal-boundary--isolated-suite (suite excluded)
  "Run SUITE with the terminal libraries alone and check for EXCLUDED features."
  (with-temp-buffer
    (unless (zerop
             (emacsvox-terminal-test--isolated
              suite "--eval"
              (prin1-to-string
               `(dolist (library ',excluded)
                  (when (featurep library)
                    (error "%s loaded %s" ,suite library))))
              "-f" "ert-run-tests-batch-and-exit"))
      (ert-fail (buffer-string)))))

(ert-deftest emacsvox-terminal-reply-from-saved-screens ()
  "Recognise prompts without a collector, command history or live session."
  (emacsvox-terminal-boundary--isolated-suite
   "emacsvox-terminal-reply-tests"
   '(emacsvox-terminal-results emacsvox-terminal-result-history
     emacsvox-terminal-session emacsvox-preamble)))

(ert-deftest emacsvox-terminal-history-without-collection ()
  "Retain and browse replies without a renderer, live collection or feedback."
  (emacsvox-terminal-boundary--isolated-suite
   "emacsvox-terminal-result-history-tests"
   '(emacsvox-terminal-results emacsvox-terminal-shell-identity
     emacsvox-terminal-output emacsvox-preamble)))

(ert-deftest emacsvox-terminal-review-display-without-speech ()
  "Render and navigate a frozen screen independently of live interaction."
  (emacsvox-terminal-boundary--isolated-suite
   "emacsvox-terminal-review-display-tests"
   '(emacsvox-terminal-review-mode emacsvox-terminal-capture
     emacsvox-terminal-submission emacsvox-preamble)))

(ert-deftest emacsvox-terminal-review-feedback-from-supplied-rows ()
  "Describe rows without a terminal, a review buffer or a speech engine."
  (with-temp-buffer
    (unless (zerop
             (emacsvox-terminal-test--isolated
              "emacsvox-terminal-review-feedback" "--eval"
              (prin1-to-string
               '(let ((row '(:index 1 :count 3 :text "  " :view live)))
                  (unless (equal "Current terminal row 2 of 3 is blank"
                                 (emacsvox-terminal-review--row-description row))
                    (error "Missing live position"))
                  (unless (eq 'whitespace-only
                              (plist-get (get-text-property
                                          0 'emacsvox-aural-facts
                                          (emacsvox-terminal-review--row-description row t))
                                         :line-condition))
                    (error "Lost the cue for landing on a row of spaces"))
                  (when (or (featurep 'emacsvox-terminal-review-display)
                            (featurep 'emacsvox-terminal-submission)
                            (featurep 'emacsvox-preamble))
                    (error "Reading a saved row loaded the display or speech engine"))))))
      (ert-fail (buffer-string)))))

(ert-deftest emacsvox-terminal-review-commands-without-frozen-mode ()
  "Review regions or command output without opening a frozen screen."
  (emacsvox-terminal-boundary--check-entry
   '(let ((load-prefer-newer t))
      (require 'emacsvox-terminal-region-commands)
      (require 'emacsvox-terminal-result-review)
      (when (featurep 'emacsvox-terminal-review-mode)
        (error "Independent review commands loaded the frozen screen mode")))))

(ert-deftest emacsvox-terminal-eterm-display-without-speech ()
  "Exercise Term's renderer and display adapter without loading speech."
  (emacsvox-terminal-boundary--isolated-suite
   "emacsvox-eterm-display-tests"
   '(emacsvox-eterm-review emacsvox-eterm emacsvox-terminal)))

(ert-deftest emacsvox-terminal-review-compatibility ()
  "Keep earlier hooks, key remappings and mode checks in the shared review."
  (emacsvox-terminal-boundary--check-entry
   '(let ((load-prefer-newer t) (visits 0))
      (add-hook 'emacsvox-eat-review-mode-hook (lambda () (setq visits (1+ visits))))
      (require 'emacsvox-terminal)
      (unless (and (eq emacsvox-eat-review-map emacsvox-terminal-review-map)
                   (eq (indirect-function 'emacsvox-eat-review-map)
                       (indirect-function 'emacsvox-terminal-review-map))
                   (eq emacsvox-eat-review-mode-map emacsvox-terminal-review-mode-map)
                   (eq (indirect-function (lookup-key emacsvox-terminal-review-map (kbd "r")))
                       (indirect-function 'emacsvox-terminal-review-screen)))
        (error "The two command names lead to different reviews"))
      (dolist (command '(emacsvox-eat-review-mode emacsvox-terminal-review-mode))
        (with-temp-buffer
          (funcall command)
          (unless (and (derived-mode-p 'emacsvox-terminal-review-mode)
                       (derived-mode-p 'emacsvox-eat-review-mode)
                       (derived-mode-p 'special-mode))
            (error "Missing review mode identity"))
          (local-set-key [remap emacsvox-eat-review-next-line] #'ignore)
          (unless (eq (key-binding (kbd "n")) 'ignore)
            (error "Lost a review key remapping"))))
      (unless (= visits 2) (error "The review hook ran %s times" visits)))))

(ert-deftest emacsvox-terminal-draft-protection-without-output ()
  "Check both a protected prompt and delayed echo without loading output."
  (emacsvox-terminal-boundary--check-entry
   '(progn
      (require 'emacsvox-terminal-session)
      (with-temp-buffer
        (let* ((prompt t)
               (emacsvox-terminal--adapter
                (list :protected-p (lambda () prompt) :redraw-pending (lambda () t))))
          (unless (emacsvox-terminal--input-protected-p)
            (error "A pending redraw hid a protected prompt"))
          (setq prompt nil)
          (let ((emacsvox-terminal--secure-input-active-p t))
            (unless (emacsvox-terminal--input-protected-p)
              (error "Ignored a protected send")))
          (let ((emacsvox-terminal--output-skip-row-p 'protected))
            (unless (emacsvox-terminal--input-protected-p)
              (error "Ignored a delayed protected echo")))
          (let ((emacsvox-terminal--output-skip-row-p t))
            (when (emacsvox-terminal--input-protected-p)
              (error "Ordinary input echo blocked local edits")))))
      (when (featurep 'emacsvox-terminal-frontier)
        (error "Checking protection loaded the output reader")))))

(ert-deftest emacsvox-terminal-draft-completion-without-speech ()
  "Complete and release a draft in a fresh Emacs with only the input library."
  (emacsvox-terminal-boundary--check-entry
   '(progn
      (require 'emacsvox-terminal-draft-completion)
      (save-window-excursion
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (insert "host$ texin")
          (let ((emacsvox-terminal--adapter (list :draft-start (lambda () 7) :following (lambda () t)))
                (completion-at-point-functions
                 (list (lambda () (list (point-min) (point) '("texindex"))))))
            (emacsvox-terminal--complete-input)
            (unless (and (equal (buffer-string) "host$ texindex")
                         (eq (emacsvox-terminal--line-result) 'completed))
              (error "Lost the completion or its result"))
            (emacsvox-terminal--finish-draft)
            (when (emacsvox-terminal--line-result) (error "Kept a stale Tab result")))))
      (dolist (feature '(emacsvox-terminal-feedback emacsvox-terminal-line-feedback
                         emacsvox-terminal-submission emacsvox-terminal-input emacsvox-terminal))
        (when (featurep feature) (error "Completion loaded %s" feature))))))

(ert-deftest emacsvox-terminal-line-editing-without-speech ()
  "Report only confirmed local edits, independently of the speech system."
  (emacsvox-terminal-boundary--check-entry
   '(progn
      (require 'emacsvox-terminal-line-editing)
      (save-window-excursion
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (insert "host$ echo here\nstatus")
          (let* ((end 16)
                 (emacsvox-terminal--adapter
                  (list :draft-start (lambda () 7) :draft-end (lambda () end)
                        :following (lambda () t)))
                 edits
                 (report (lambda (kind text)
                           (unless (eq (emacsvox-terminal--line-result) kind)
                             (error "Review and speech disagree about the edit"))
                           (push (list kind text) edits))))
            (emacsvox-terminal--recall-draft report)
            (setq end 7)
            (emacsvox-terminal--recall-draft report)
            (setq end 16)
            (goto-char 7)
            (when (or (emacsvox-terminal--draft-deletion-observer -1 report)
                      (emacsvox-terminal--draft-deletion-observer 10 report))
              (error "Observed a deletion outside the draft"))
            (funcall (emacsvox-terminal--draft-deletion-observer 1 report) "e")
            (let ((observe (emacsvox-terminal--draft-deletion-observer 1 report)))
              (let ((emacsvox-terminal--secure-input-active-p t))
                (emacsvox-terminal--recall-draft report)
                (when (emacsvox-terminal--draft-deletion-observer 1 report)
                  (error "Observed protected input"))
                (funcall observe "private"))
              (cl-incf emacsvox-terminal--generation)
              (funcall observe "stale"))
            (when (emacsvox-terminal--line-result)
              (error "Protected or stale input replaced the prior decision"))
            (unless (equal (nreverse edits)
                           '((history "echo here") (empty-history "") (deleted-character "e")))
              (error "Unexpected local edits")))))
      (dolist (feature '(emacsvox-advice-editing emacsvox-terminal-feedback
                         emacsvox-terminal-line-feedback emacsvox-terminal-submission
                         emacsvox-terminal-input emacsvox-terminal-frontier emacsvox-terminal))
        (when (featurep feature) (error "Editing loaded %s" feature))))))

(ert-deftest emacsvox-terminal-line-feedback-without-a-program ()
  "Speak a local edit without running an emulator or loading the dispatcher."
  (emacsvox-terminal-boundary--check-entry
   '(let (spoken)
      (require 'emacsvox-terminal-line-feedback)
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (lambda (text &rest options)
                   (push (list text (plist-get options :occasion)
                               (plist-get options :delivery-policy)
                               (plist-get (plist-get options :facts) :command-input-origin))
                         spoken)))
                ((symbol-function 'emacsvox-speak-edit-operation)
                 (lambda (cue) (push cue spoken)))
                ((symbol-function 'emacsvox-speak-this-char)
                 (lambda (char) (push char spoken))))
        (emacsvox-terminal--present-line-edit 'history "echo here")
        (emacsvox-terminal--present-line-edit 'empty-history "")
        (emacsvox-terminal--present-line-edit 'deleted-character "λ")
        (unless (equal (nreverse spoken)
                       '(("echo here" navigation replaceable history)
                         ("Empty terminal history input" navigation replaceable history)
                         deletion ?λ))
          (error "Unexpected line feedback")))
      (dolist (feature '(emacsvox-terminal-input emacsvox-terminal-delivery
                         emacsvox-terminal emacsvox-eterm emacsvox-eat emacsvox-ghostel))
        (when (featurep feature) (error "Line feedback loaded %s" feature))))))

(ert-deftest emacsvox-terminal-restart-without-commands ()
  "A process change restores automatic policies.  A private send keeps them."
  (emacsvox-terminal-boundary--check-entry
   '(progn
      (require 'emacsvox-terminal-process)
      (when (featurep 'emacsvox-terminal-commands)
        (error "Process startup loaded interactive commands"))
      (with-temp-buffer
        (let ((start emacsvox-terminal--generation))
          (emacsvox-terminal--toggle-pause)
          (emacsvox-terminal--set-alternate-policy 'editing nil)
          (emacsvox-terminal--set-alternate-policy 'output t)
          (emacsvox-terminal--clear-sensitive-screen-state t)
          (unless (and emacsvox-terminal--interpretation-paused
                       (null emacsvox-terminal--alternate-screen-editing)
                       (eq t emacsvox-terminal--alternate-screen-output))
            (error "Protected input lost the current process settings"))
          (emacsvox-terminal--advance-generation)
          (unless (and (= (1+ start) emacsvox-terminal--generation)
                       (not emacsvox-terminal--interpretation-paused)
                       (eq 'automatic emacsvox-terminal--alternate-screen-editing)
                       (eq 'automatic emacsvox-terminal--alternate-screen-output))
            (error "A new process inherited overrides")))))))

(ert-deftest emacsvox-terminal-protected-input-without-presentation ()
  "Report only the send outcome and preserve the sender's result and errors."
  (emacsvox-terminal-boundary--check-entry
   '(let (events)
      (require 'emacsvox-terminal-input)
      (save-window-excursion
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (let ((report (lambda (status)
                          (push status events)
                          (error "Feedback failed"))))
            (when (emacsvox-terminal--protect-input #'ignore report)
              (error "Lost a nil return value"))
            (unless (emacsvox-terminal--protected-row-p)
              (error "Lost the protected echo"))
            (condition-case err
                (emacsvox-terminal--protect-input (lambda () (user-error "Send failed")) report)
              (user-error (push (error-message-string err) events)))
            (unless (equal events '("Send failed" cancelled sent))
              (error "Unexpected send results %S" events)))))
      (dolist (library '(emacsvox-terminal-line-feedback emacsvox-terminal-commands))
        (when (featurep library) (error "Protected input loaded %s" library))))))

(ert-deftest emacsvox-terminal-input-feedback-without-a-program ()
  "Announce an input command from its result without consulting a terminal."
  (emacsvox-terminal-boundary--check-entry
   '(let (spoken)
      (require 'emacsvox-terminal-line-feedback)
      (cl-letf (((symbol-function 'emacsvox-terminal--submit)
                 (lambda (text facts occasion icon &optional policy _key)
                   (push (list text (plist-get facts :role) occasion icon policy) spoken))))
        (with-temp-buffer
          (insert "unrelated buffer")
          (emacsvox-terminal--present-mode 'semi-char)
          (emacsvox-terminal--present-prompt-navigation "host> command")
          (emacsvox-terminal--present-prompt-navigation "   ")
          (emacsvox-terminal--present-paste)
          (emacsvox-terminal--present-paste "Clipboard" "   ")
          (emacsvox-terminal--present-paste nil "one\ntwo")
          (emacsvox-terminal--present-protected-input 'requested)
          (emacsvox-terminal--present-protected-input 'sent)
          (emacsvox-terminal--present-protected-input 'cancelled))
        (unless (equal (nreverse spoken)
                       '(("Semi-character input mode" command-interaction state-change button nil)
                         ("host> command" command-prompt navigation item replaceable)
                         ("Blank terminal prompt line" command-prompt navigation item replaceable)
                         ("Pasted terminal input" command-input edit yank-object nil)
                         ("Clipboard" command-input edit yank-object nil)
                         ("one\ntwo" command-input edit yank-object nil)
                         ("Protected input requested" command-interaction state-change ask-short-question nil)
                         ("Secure terminal input sent" command-interaction state-change task-done nil)
                         ("Secure terminal input cancelled" command-interaction state-change close-object nil)))
          (error "Unexpected terminal input feedback")))
      (dolist (feature '(emacsvox-terminal-input emacsvox-terminal-scheduler
                         emacsvox-terminal emacsvox-eterm emacsvox-eat emacsvox-ghostel))
        (when (featurep feature) (error "Input feedback loaded %s" feature))))))

(ert-deftest emacsvox-terminal-eat-input-before-startup ()
  "Forward a repeated key without loading EAT, its renderer or review."
  (emacsvox-terminal-boundary--check-entry
   '(progn
      (require 'emacsvox-eat-input)
      (with-temp-buffer
        (unless (equal '(3 ?x) (emacsvox--advice-eat-self-input-around #'list 3 ?x))
          (error "EAT input changed the event or repeat count")))
      (dolist (library '(eat emacsvox-eat emacsvox-eat-hooks emacsvox-eat-render
                         emacsvox-terminal emacsvox-terminal-review-mode emacsvox-terminal-echo))
        (when (featurep library) (error "EAT input loaded %s" library)))
      (require 'emacsvox-eat)
      (unless (memq #'emacsvox-eat-update-hook eat-update-hook)
        (error "Missing EAT update hook")))))

(ert-deftest emacsvox-terminal-ghostel-input-before-startup ()
  "Submit a draft without loading Ghostel, output hooks or review."
  (emacsvox-terminal-boundary--check-entry
   '(progn
      (require 'emacsvox-ghostel-input)
      (with-temp-buffer
        (setq-local emacsvox-ghostel--active t)
        (let ((send (lambda (line) (list line emacsvox-terminal--submitted-draft))))
          (unless (equal '("date" command) (emacsvox-ghostel--line-send send "date"))
            (error "Ghostel lost the submitted command"))))
      (dolist (library '(ghostel emacsvox-ghostel emacsvox-terminal
                         emacsvox-terminal-review-mode emacsvox-terminal-echo))
        (when (featurep library) (error "Ghostel input loaded %s" library)))
      (require 'emacsvox-ghostel)
      (unless (featurep 'emacsvox-terminal) (error "Missing Ghostel output handling")))))

(ert-deftest emacsvox-terminal-eterm-activates-at-entry-point ()
  "Inspect Term input and review code without changing a running terminal."
  (emacsvox-terminal-boundary--check-entry
   '(let ((targets '((term--handle-colors-list emacsvox-eterm--mark-concealment)
                     (term-move-to-column emacsvox-eterm--mark-wrap)
                     (term-line-mode emacsvox-eterm--enter-line)
                     (term-char-mode emacsvox-eterm--forget-lower-grid)
                     (term-emulate-terminal emacsvox--advice-term-emulate-terminal-around)
                     (term-sentinel emacsvox-eterm--exiting)
                     (term-send-raw-string emacsvox-eterm--send-raw)
                     (term-delchar-or-maybe-eof emacsvox-eterm--line-delete)
                     (term-previous-matching-input emacsvox-eterm--history-messages)
                     (term-send-input emacsvox-eterm--send-input)
                     (term-send-invisible emacsvox-eterm--invisible)
                     (term-previous-input emacsvox--advice-term-previous-input-after))))
      (require 'emacsvox-eterm-input)
      (with-temp-buffer
        (unless (equal "key" (emacsvox-eterm--send-raw #'identity "key"))
          (error "Term input changed an unattached send")))
      (dolist (library '(emacsvox-eterm-hooks emacsvox-eterm-pointer emacsvox-terminal
                         emacsvox-terminal-review-mode emacsvox-terminal-echo))
        (when (featurep library) (error "Term input loaded %s" library)))
      (require 'emacsvox-eterm-keys)
      (require 'emacsvox-eterm-review)
      (require 'emacsvox-eterm-feedback)
      (dolist (entry targets)
        (when (advice-member-p (cadr entry) (car entry))
          (error "Term advice active before loading the entry point %s" (car entry))))
      (require 'emacsvox-eterm)
      (dolist (entry targets)
        (unless (advice-member-p (cadr entry) (car entry))
          (error "Missing Term advice %s" (car entry)))))))

(ert-deftest emacsvox-terminal-eterm-window-settings-before-startup ()
  "A saved table size and Term coordinates survive loading the region commands."
  (emacsvox-terminal-boundary--check-entry
   '(progn
      (setq emacsvox-eterm-maximum-windows 7)
      (require 'emacsvox-eterm-regions)
      (when (or (featurep 'emacsvox-eterm) (featurep 'emacsvox-eterm-hooks))
        (error "Loading region commands activated the Term adapter"))
      (unless (= 7 (length emacsvox-eterm-window-table))
        (error "Lost the saved Term window count"))
      (with-temp-buffer
        (emacsvox-eterm-record-window 6 '(4 . 2) '(1 . 1) nil t)
        (unless (and (eq (emacsvox-terminal--region 6) (emacsvox-eterm-get-window 6))
                     (emacsvox-eterm-coordinate-within-window-p '(0 . 1) 6)
                     (not (emacsvox-eterm-coordinate-within-window-p '(5 . 1) 6)))
          (error "Term and the shared reader disagree about a stretched region")))
      (require 'emacsvox-eterm)
      (when (aref emacsvox-eterm-window-table 6)
        (error "A Term region leaked to another buffer")))))

(ert-deftest emacsvox-terminal-adapters-load-independently ()
  "Load the engine and each adapter without the other adapters or packages."
  (let* ((adapters (emacsvox-terminal-boundary--adapters))
         (entries (delete-dups (mapcar #'cdr adapters))))
    (should (memq 'emacsvox-eat entries))
    (should (memq 'emacsvox-ghostel entries))
    (should (memq 'emacsvox-eterm entries))
    (dolist (entry (cons 'emacsvox-terminal entries))
      (ert-info ((symbol-name entry))
        (emacsvox-terminal-boundary--check-entry
         `(let ((load-prefer-newer t))
            (require ',entry)
            (unless (and (featurep 'emacsvox-terminal)
                         (commandp 'emacsvox-terminal-review-screen)
                         (commandp 'emacsvox-terminal-toggle-autospeak)
                         (commandp 'emacsvox-eat-review-screen)
                         (commandp 'emacsvox-eat-toggle-autospeak))
              (error "Shared terminal commands missing"))
            (unless (eq (featurep 'term) (eq ',entry 'emacsvox-eterm))
              (error "Only the Term adapter should load built-in Term"))
            (dolist (lib '(eat ghostel vterm))
              (when (featurep lib) (error "Loaded emulator %s" lib)))
            (dolist (pair ',adapters)
              (when (and (featurep (car pair)) (not (eq ',entry (cdr pair))))
                (error "Unexpected terminal dependency %s" (car pair))))))))))

(defconst emacsvox-terminal-boundary--contracts
  '((control
     (:label :reason :observe :key :result :describe)
     (:observe screen area evidence) (:key activity event action direction)
     (:result before after operation) (:resume-offset activity old row line)
     (:accepted-rows activity line) (:prompt-position activity row end)
     (:covered-rows old new activity operation)
     :reason :view-operations :field-feedback :prompt-only)
    (selective
     (:launch :resolve)
     (:launch screen input) (:after-echo origin screen)
     (:track old new action now timeout)
     (:receive action origin screen now)
     (:interpret screen event action direction count) (:resolve action screen now)
     (:recover screen) (:recover-field screen) :selective :expiry-reasons :reply-keys)
    (multiplexer
     (:name :prefix :binding :view :feedback :reasons)
     (:binding event) (:prepare request screen outer now) (:action control event)
     (:opening request) (:view old before views request now)
     (:feedback origin view outer unchanged request serial)
     (:exit screen request transitions) (:resume prior before new outer)
     (:closing prior) (:closed prior origin location)
     (:inner-notice before current request prior)
     (:describe control) (:placement control)
     :name :short :prefix :passive :timed-keys :pane-title :reasons
     :status-notice :motion-notice)
    (profile
     (:name :menu-key :menu-help :detect :evidence :interpret :resolve :present :cancel :reset)
     (:detect screen) (:visible screen) (:entry screen) (:opening screen)
     (:return screen prompt now caller override) (:evidence now)
     (:interpret event count screen now) (:resolve before after diff automatic now bell)
     (:quiet-plan) (:quiet-result keys result screen now)
     (:present result screen diff) (:cancel) (:reset)
     (:cursor screen) (:blank location inspection)
     (:selection screen) (:selection-row line) :profile :name :motions :input-keys
     :display-library :menu-key :menu-help))
  "Each family lists required properties followed by its allowed operations.
Lists give the arguments at the call site.  Keywords alone denote data.")

(defun emacsvox-terminal-boundary--callbacks (readers definitions &optional multiplexers)
  "Check READERS against source DEFINITIONS and return the referenced functions.
MULTIPLEXERS maps window callbacks to their owners. Use source argument
lists so this also covers unloaded profiles."
  (let ((profile-keys '("1" "3" "q")) seen callbacks reasons prefixes)
    (pcase-dolist (`(,kind . ,options) readers)
      (when (or (not (symbolp kind)) (memq kind '(nil t automatic terminal)) (memq kind seen)
                (not (plistp options)))
        (error "Invalid or duplicate reader %S" kind))
      (push kind seen)
      (let* ((family (cond (multiplexers 'multiplexer)
                           ((plist-get options :profile) 'profile)
                           ((plist-get options :selective) 'selective)
                           (t 'control)))
             (contract (assq family emacsvox-terminal-boundary--contracts))
             (allowed (append (cddr contract) '(:library)
                              (unless multiplexers '((:describe activity screen) :label :explanations))))
             keys)
        (dolist (key (cons :library (cadr contract)))
          (unless (plist-get options key) (error "Reader %s needs %s" kind key)))
        (dolist (key '(:library :display-library))
          (when (and (plist-member options key)
                     (not (and (symbolp (plist-get options key)) (plist-get options key))))
            (error "Invalid %s for %s" key kind)))
        (when multiplexers
          (let ((prefix (plist-get options :prefix)) roles)
            (unless (and (characterp prefix) (not (memq prefix prefixes)))
              (error "Invalid or duplicate prefix for %s" kind))
            (push prefix prefixes)
            (pcase-dolist (`(,role . ,reason) (plist-get options :reasons))
              (unless (and (memq role '(position question cancelled control request notice))
                           (not (memq role roles)) reason (symbolp reason) (not (memq reason reasons)))
                (error "Invalid or duplicate %s reason %s for %s" role reason kind))
              (push role roles)
              (push reason reasons))
            (unless (memq 'position roles) (error "Missing position reason for %s" kind))))
        (when (eq family 'profile)
          (let ((key (plist-get options :menu-key)))
            (unless (and (stringp key) (string-match-p "\\`[a-zA-Z0-9]\\'" key)
                         (not (member key profile-keys)))
              (error "Invalid or reserved profile shortcut for %s" kind))
            (push key profile-keys)))
        (dolist (key '(:label :name :short :menu-help))
          (when (and (plist-member options key)
                     (not (and (stringp (plist-get options key))
                               (not (string-blank-p (plist-get options key))))))
            (error "Invalid %s for %s" key kind)))
        (when (xor (plist-get options :quiet-plan) (plist-get options :quiet-result))
          (error "Reader %s needs both quiet callbacks" kind))
        (cl-loop for (key value) on options by #'cddr
                 for signature = (assq key allowed)
                 do
                 (when (or (memq key keys) (not (or signature (memq key allowed))))
                   (error "Duplicate or unknown %s property %s for %s" family key kind))
                 (push key keys)
                 (when signature
                   (unless (gethash value definitions)
                     (error "Unknown callback %s for %s %s" value kind key))
                   (when (and multiplexers
                              (not (eq (gethash value multiplexers) (plist-get options :library))))
                     (error "Wrong library for %s callback %s" kind value))
                   (let ((n (length (cdr signature))))
                     (pcase-let ((`(,minimum . ,maximum)
                                  (func-arity (gethash value definitions))))
                       (unless (and (<= minimum n) (or (eq maximum 'many) (<= n maximum)))
                         (error "Reader %s calls %s with %d arguments for %s" kind value n key))))
                   (push value callbacks)))
        (dolist (entry (plist-get options :explanations))
          (unless (and (car entry) (symbolp (car entry)) (stringp (cdr entry))
                       (not (string-blank-p (cdr entry)))
                       (not (memq (car entry) reasons)))
            (error "Invalid or duplicate explanation in %s for %S" kind entry))
          (push (car entry) reasons))
        (dolist (reason (append (when-let* ((r (plist-get options :reason))) (list r))
                                (plist-get options :expiry-reasons)))
          (unless (assq reason (plist-get options :explanations))
            (error "Missing explanation in %s for %s" kind reason)))))
    callbacks))

(defun emacsvox-terminal-boundary--reader-access (forms libraries readers)
  "Keep reader names and private definitions out of general terminal code.
Use READERS for literal names and LIBRARIES for ownership in FORMS.
A local variable named top is unrelated to the process reader `top'."
  (let ((private (make-hash-table :test #'eq))
        (kinds (mapcar #'car readers)))
    (pcase-dolist (`(,kind . ,options) readers)
      (dolist (key '(:library :display-library))
        (when-let* ((file (plist-get options key)))
          (unless (memq file libraries) (ert-fail (list kind 'outside-readers file))))))
    (dolist (library libraries) (puthash library library private))
    (dolist (item forms)
      (when (and (memq (car item) libraries)
                 (memq (cadr item) '(defun defsubst defmacro cl-defun defvar-local defconst)))
        (puthash (caddr item) (car item) private)))
    (dolist (item forms)
      (unless (or (memq (car item) libraries)
                  (and (eq (cadr item) 'defconst) (eq (caddr item) 'emacsvox-terminal--readers)))
        (dolist (symbol (flatten-tree (cdr item)))
          (when-let* ((owner (gethash symbol private)))
            ;; Only the generic editor presenter is called directly by the registry.
            (unless (and (eq (car item) 'emacsvox-terminal-registry)
                         (eq owner 'emacsvox-terminal-editor))
              (ert-fail (list (car item) (caddr item) 'bypasses-registry symbol 'from owner)))))
        (emacsvox-terminal-boundary--walk
         (cdr item) #'ignore
         (lambda (value)
           (dolist (symbol (flatten-tree (list value)))
             (when (memq symbol kinds)
               (ert-fail (list (car item) (caddr item) 'names-reader symbol))))))))))

(ert-deftest emacsvox-terminal-reader-access-examples ()
  "Detect a new reader in branches, dispatch tables and indirect calls."
  (let* ((readers '((sample :library example) (top :library example)))
         (forms '((example defun observe (screen) (list :kind 'sample))
                  (example defvar-local last-selection nil)
                  (layout defun row (area) (let ((top (plist-get area :top))) top)))))
    (emacsvox-terminal-boundary--reader-access forms '(example) readers)
    (dolist (body '((eq kind 'sample) (memq kind '(top other))
                    (pcase kind ('sample t)) (funcall #'observe screen)
                    (apply 'observe args) last-selection (require 'example)))
      (ert-info ((prin1-to-string body))
        (should-error
         (emacsvox-terminal-boundary--reader-access
          (cons (list 'layout 'defun 'bad nil body) forms) '(example) readers)
         :type 'ert-test-failed)))))

(defun emacsvox-terminal-boundary--reader-references (forms owners routes &optional libraries)
  "Expose the quoted dispatch table in FORMS to the dependency check.
Use definition OWNERS to record which library coordinates each reader
in ROUTES.  When given reader LIBRARIES, also check access to them."
  (let ((definitions (make-hash-table :test #'eq)) table mux)
    (dolist (item forms)
      (pcase (cadr item)
        ('defun (puthash (caddr item) (list 'lambda (cadddr item) nil) definitions))
        ('defconst
         (pcase (caddr item)
           ('emacsvox-terminal--readers (setq table item))
           ('emacsvox-terminal--multiplexers (setq mux (cadr (cadddr item))))))))
    (should (consp mux))
    (should (eq (car table) 'emacsvox-terminal-catalogue))
    (let ((readers (cadr (cadddr table))))
      (should (consp readers))
      (when libraries (emacsvox-terminal-boundary--reader-access forms libraries readers))
      (pcase-dolist (`(,kind . ,options) readers)
        (let* ((library (plist-get options :library))
               (entry (or (plist-get options :observe) (plist-get options :launch)
                          (plist-get options :interpret))))
          (unless (eq (gethash entry owners) library)
            (ert-fail (list kind entry 'not-defined-by library)))
          (if (plist-get options :profile)
              (unless (eq (gethash (plist-get options :detect) owners)
                          (or (plist-get options :display-library) library))
                (ert-fail (list kind 'wrong-display-library)))
            (puthash library 'emacsvox-terminal-registry routes))))
      (dolist (reader mux)
        (puthash (plist-get (cdr reader) :library) 'emacsvox-terminal-mux routes))
      (append (mapcar (lambda (name) (list 'emacsvox-terminal-registry 'function name))
                      (emacsvox-terminal-boundary--callbacks readers definitions))
              (mapcar (lambda (name) (list 'emacsvox-terminal-mux 'function name))
                      (emacsvox-terminal-boundary--callbacks mux definitions owners))))))

(ert-deftest emacsvox-eat-invalid-reader-contracts ()
  "Catch misspellings, missing callbacks and the wrong reader convention."
  (let ((functions (make-hash-table :test #'eq))
        (reader '(sample :selective t :library sample-reader
                         :launch launch :interpret key :resolve resolve)))
    (puthash 'launch (lambda (_screen _input)) functions)
    (puthash 'key (lambda (_screen _key _action _direction _count)) functions)
    (puthash 'resolve (lambda (_action _screen _now)) functions)
    (should (emacsvox-terminal-boundary--callbacks (list reader) functions))
    (dolist (bad (list (list reader reader) (list (butlast reader 2))
                       (list (cons 'terminal (cdr reader)))
                       (list (cons 'sample (plist-put (copy-sequence (cdr reader)) :library nil)))
                       (list (append reader '(:label "")))
                       (list (append reader '(:unknown t))) (list (append reader '(:track missing)))
                       (list (append reader '(:launch launch))) (list (append reader '(:key key)))))
      (should-error (emacsvox-terminal-boundary--callbacks bad functions)))
    (puthash 'key (lambda (_event _count _screen)) functions)
    (should-error (emacsvox-terminal-boundary--callbacks (list reader) functions))))

(ert-deftest emacsvox-eat-mux-contract-rejects-ambiguous-routing ()
  "Reject conflicting prefixes, duplicate reasons and callbacks in another reader."
  (let ((definitions (make-hash-table :test #'eq))
        (owners (make-hash-table :test #'eq))
        (reader '(first :library local :name "First" :prefix ?a
                        :binding bind :view view :feedback feedback :reasons ((position . first-move))))
        (other '(second :library local :name "Second" :prefix ?b
                        :binding bind :view view :feedback feedback :reasons ((position . second-move)))))
    (dolist (name '(bind view feedback))
      (puthash name #'ignore definitions)
      (puthash name 'local owners))
    (should (emacsvox-terminal-boundary--callbacks (list reader other) definitions owners))
    (dolist (pair '((:prefix ?a) (:reasons ((position . first-move))) (:library foreign)))
      (let ((bad (copy-tree other)))
        (setcdr bad (plist-put (cdr bad) (car pair) (cadr pair)))
        (should-error (emacsvox-terminal-boundary--callbacks (list reader bad) definitions owners))))))

(defun emacsvox-terminal-boundary--control-owner (library)
  "Return the multiplexer reader responsible for a control LIBRARY."
  (seq-find (lambda (reader)
              (string-prefix-p (concat (symbol-name reader) "-") (symbol-name library)))
            '(emacsvox-terminal-tmux emacsvox-terminal-gnu-screen)))

(ert-deftest emacsvox-eat-dependencies-are-acyclic ()
  "Reject cycles and direct calls that bypass reader coordination."
  (let* ((forms (emacsvox-terminal-boundary--forms))
         (libraries (emacsvox-terminal-boundary--reader-libraries))
         ;; Only the shared editor presenter schedules follow-up checks.
         (readers (remq 'emacsvox-terminal-editor libraries))
         (observers '(emacsvox-terminal-marked-prompt emacsvox-terminal-paste emacsvox-terminal-progress))
         (classifiers '(emacsvox-terminal-focus emacsvox-terminal-menu
                        emacsvox-terminal-movement emacsvox-terminal-mux-copy
                        emacsvox-terminal-completion-change))
         (geometry '(emacsvox-terminal-area emacsvox-terminal-layout emacsvox-terminal-windows))
         (owners (make-hash-table :test #'eq))
         (routes (make-hash-table :test #'eq))
         (edges (make-hash-table :test #'eq))
         (done (make-hash-table :test #'eq)))
    (should readers)
    (dolist (item forms)
      (puthash (car item) nil edges)
      (when (memq (cadr item) '(defun defmacro defsubst cl-defun))
        (puthash (caddr item) (car item) owners)))
    (dolist (item (append (emacsvox-terminal-boundary--reader-references forms owners routes libraries)
                          forms))
      (let* ((library (car item))
             (control (emacsvox-terminal-boundary--control-owner library)))
        (emacsvox-terminal-boundary--walk
         (cdr item)
         (lambda (form)
           (when (and (memq library geometry)
                      (memq (car form) '(defvar-local tts-char-to-speech ems-canonicalize-key-description)))
             (ert-fail (list library 'uses-session-or-speech (car form))))
           (when (and (or control (memq library observers) (memq library readers) (memq library classifiers)
                          (memq library geometry) (eq library 'emacsvox-terminal-layout-review)
                          (eq (gethash library routes) 'emacsvox-terminal-mux)
                          (memq library '(emacsvox-terminal-priority emacsvox-terminal-replay
                                          emacsvox-terminal-reasons
                                          emacsvox-terminal-lifecycle emacsvox-terminal-reply
                                          emacsvox-terminal-mux
                                          emacsvox-terminal-multiplexers)))
                      (or (memq (car form) '(run-at-time run-with-timer run-with-idle-timer))
                          (and (memq (car form) '(current-time float-time)) (null (cdr form)))))
             (ert-fail (list library 'uses-live-clock (car form))))
           (when (and (memq library '(emacsvox-terminal-decision emacsvox-terminal-editing
                                      emacsvox-terminal-input emacsvox-terminal-transition
                                      emacsvox-terminal-background emacsvox-terminal-activity
                                      emacsvox-terminal-completion emacsvox-terminal-deletion
                                      emacsvox-terminal-line-editing emacsvox-terminal-draft-completion
                                      emacsvox-terminal-feedback emacsvox-terminal-recording
                                      emacsvox-terminal-motion emacsvox-terminal-mux-input
                                      emacsvox-terminal-interaction))
                      (symbolp (car form))
                      (or (and (eq library 'emacsvox-terminal-decision)
                               (eq (car form) 'emacsvox-terminal--diagnose-output))
                          (memq (car form) '(emacsvox-terminal--submit emacsvox-icon tts-stop
                                             emacsvox-speak-this-char emacsvox-speak-edit-operation))
                          (string-prefix-p "emacsvox-terminal--present-" (symbol-name (car form)))
                          (and (string-prefix-p "emacsvox-aural-" (symbol-name (car form)))
                               (not (and (eq library 'emacsvox-terminal-recording)
                                         (eq (car form) 'emacsvox-aural-diagnostic-log-event))))))
             (ert-fail (list library 'bypasses-delivery (car form))))
           (when (and (memq library observers) (symbolp (car form))
                      (string-prefix-p "eat-term-" (symbol-name (car form))))
             (ert-fail (list library 'calls-live-terminal (car form))))
           (let ((target
                  (pcase (car form)
                    ('require (and (eq (car-safe (cadr form)) 'quote) (cadr (cadr form))))
                    ('autoload (and (stringp (nth 2 form)) (intern-soft (nth 2 form))))
                    ('function (gethash (cadr form) owners))
                    (_ (gethash (car form) owners)))))
             (when (and target (not (eq target library)) (not (eq (gethash target edges 'absent) 'absent)))
               (let ((owner (emacsvox-terminal-boundary--control-owner target)))
                 (when (and owner (not (memq owner (list control library))))
                   (ert-fail (list library 'bypasses owner 'to-call target)))
                 (when (and control (not (eq control owner))
                            (not (and (eq target 'emacsvox-terminal-mux-copy)
                                      (memq library '(emacsvox-terminal-tmux-copy
                                                      emacsvox-terminal-gnu-screen-copy))))
                            (not (memq target '(emacsvox-terminal-navigation emacsvox-terminal-windows
                                                emacsvox-terminal-layout
                                                emacsvox-terminal-area emacsvox-terminal-snapshot
                                                emacsvox-terminal-focus emacsvox-terminal-output
                                                emacsvox-terminal-comparison))))
                   (ert-fail (list library 'depends-on target))))
               (when-let* ((coordinator (gethash target routes))
                           ((not (eq library coordinator))))
                 (ert-fail (list library 'bypasses coordinator 'to-call target)))
               (cl-pushnew target (gethash library edges))))))))
    (should (memq 'emacsvox-eat-hooks (gethash 'emacsvox-eat edges)))
    ;; A reader can interpret supplied rows, layout and shell evidence.
    ;; The coordinator owns live capture, scheduling and speech.
    (dolist (reader readers)
      (dolist (target (gethash reader edges))
        (unless (or (memq target readers)
                    (memq target '(emacsvox-terminal-snapshot emacsvox-terminal-comparison
                                   emacsvox-terminal-coverage emacsvox-terminal-focus
                                   emacsvox-terminal-area emacsvox-terminal-layout
                                   emacsvox-terminal-output emacsvox-terminal-prompt
                                   emacsvox-terminal-question emacsvox-terminal-reply)))
          (ert-fail (list reader 'depends-on target)))))
    ;; The precedence rules must also work on a saved sequence of facts.
    (should (memq 'emacsvox-terminal-priority (gethash 'emacsvox-terminal-decision edges)))
    (should-not (gethash 'emacsvox-terminal-priority edges))
    (should-not (gethash 'emacsvox-terminal-keys edges))
    ;; Only a completed redraw can confirm typing.  Neither the key
    ;; trackers nor the decision about a settled burst should load echo.
    (maphash (lambda (library targets)
               (when (and (memq 'emacsvox-terminal-echo targets)
                          (not (eq library 'emacsvox-terminal)))
                 (ert-fail (list library 'bypasses-redraw))))
             edges)
    ;; Screen evidence is sufficient to interpret these changes.  Shared
    ;; focus detection must also work without the specialised readers.
    (dolist (library classifiers)
      (dolist (target (gethash library edges))
        (unless (or (memq target '(emacsvox-terminal-snapshot emacsvox-terminal-output
                                   emacsvox-terminal-comparison
                                   emacsvox-terminal-prompt emacsvox-terminal-area))
                    (and (eq target 'emacsvox-terminal-focus)
                         (memq library '(emacsvox-terminal-menu emacsvox-terminal-movement
                                         emacsvox-terminal-completion-change))))
          (ert-fail (list library 'depends-on target)))))
    ;; Unread output and program reports can arrive without a redraw.
    ;; Neither may settle a display or select the foreground response.
    (dolist (library '(emacsvox-terminal-background emacsvox-terminal-program-timing))
      (let ((targets (gethash library edges)))
        (should (memq 'emacsvox-terminal-clock targets))
        (should-not (memq 'emacsvox-terminal-scheduler targets))
        (should-not (memq 'emacsvox-terminal-decision targets))))
    (should (memq 'emacsvox-terminal-background (gethash 'emacsvox-terminal-program-timing edges)))
    (dolist (target (gethash 'emacsvox-terminal-background edges))
      (unless (memq target '(emacsvox-terminal-clock emacsvox-terminal-comparison
                             emacsvox-terminal-session))
        (ert-fail (list 'emacsvox-terminal-background 'depends-on target))))
    (should-not (memq 'emacsvox-terminal-background (gethash 'emacsvox-terminal-scheduler edges)))
    ;; Only explicit review should need the layout descriptions.  Each
    ;; geometry library can use the screen and the preceding layers.
    (let ((available '(emacsvox-terminal-snapshot)))
      (dolist (library geometry)
        (dolist (target (gethash library edges))
          (unless (memq target available)
            (ert-fail (list library 'depends-on target))))
        (push library available)))
    (maphash (lambda (library targets)
               (when (and (memq 'emacsvox-terminal-layout-review targets)
                          (not (memq library '(emacsvox-terminal-explanation emacsvox-terminal-review
                                               emacsvox-terminal-review-mode))))
                 (ert-fail (list library 'loads-layout-review))))
             edges)
    (dolist (target (gethash 'emacsvox-terminal-replay edges))
      (unless (memq target '(emacsvox-terminal-priority emacsvox-terminal-reasons))
        (ert-fail (list 'emacsvox-terminal-replay 'depends-on target))))
    ;; Speech and review compare the same shell evidence.  The comparison
    ;; cannot call either consumer or start another observation.
    (dolist (consumer '(emacsvox-terminal-shell emacsvox-terminal-results))
      (should (memq 'emacsvox-terminal-reply (gethash consumer edges))))
    (dolist (target (gethash 'emacsvox-terminal-reply edges))
      (unless (memq target '(emacsvox-terminal-snapshot emacsvox-terminal-comparison
                             emacsvox-terminal-coverage emacsvox-terminal-area
                             emacsvox-terminal-output
                             emacsvox-terminal-prompt))
        (ert-fail (list 'emacsvox-terminal-reply 'depends-on target))))
    ;; Each observer accepts buffer positions and returns evidence.
    ;; Keep the line budget independent of terminal markers and adapters.
    (should (memq 'emacsvox-terminal-lines (gethash 'emacsvox-terminal-partial edges)))
    (should (memq 'emacsvox-terminal-partial (gethash 'emacsvox-terminal-frontier edges)))
    (should (memq 'emacsvox-terminal-frontier (gethash 'emacsvox-terminal-redraw edges)))
    (dolist (target (gethash 'emacsvox-terminal-lines edges))
      (unless (memq target '(emacsvox-terminal-output emacsvox-terminal-progress emacsvox-terminal-comparison
                             emacsvox-terminal-snapshot))
        (ert-fail (list 'emacsvox-terminal-lines 'depends-on target))))
    ;; Both display strategies pass through the shared output boundary.
    (dolist (observer observers)
      (should (memq observer (gethash 'emacsvox-terminal-frontier edges)))
      (dolist (target (gethash observer edges))
        (unless (memq target '(emacsvox-terminal-capture emacsvox-terminal-output emacsvox-terminal-snapshot))
          (ert-fail (list observer 'depends-on target)))))
    ;; Lifecycle may interpret the view but cannot use the adapter, start
    ;; a timer or consult the coordinator, even through a declared function.
    (dolist (target (gethash 'emacsvox-terminal-lifecycle edges))
      (unless (memq target '(emacsvox-terminal-snapshot emacsvox-terminal-area
                             emacsvox-terminal-coverage emacsvox-terminal-prompt))
        (ert-fail (list 'emacsvox-terminal-lifecycle 'depends-on target))))
    (cl-labels ((visit (library path)
                  (when (memq library path)
                    (ert-fail (cons 'dependency-cycle (reverse (cons library path)))))
                  (unless (gethash library done)
                    (dolist (target (gethash library edges))
                      (visit target (cons library path)))
                    (puthash library t done))))
      (maphash (lambda (library _) (visit library nil)) edges))))

(defun emacsvox-terminal-boundary--standalone (name)
  "Run the NAME suite in a fresh Emacs without a terminal or speech."
  (with-temp-buffer
    (let ((status
           (emacsvox-terminal-test--isolated
            (format "emacsvox-terminal-%s-tests" name) "--eval"
            (prin1-to-string
             `(let ((stats (ert-run-tests-batch ,(format "^emacsvox-eat-%s-" name))))
                (dolist (feature '(eat emacsvox emacsvox-terminal-activity emacsvox-terminal-clock
                                       emacsvox-terminal-render emacsvox-aural tts-speak
                                       emacsvox-terminal-mux emacsvox-terminal-tmux
                                       emacsvox-terminal-gnu-screen))
                  (when (featurep feature) (error "Unexpected dependency %s" feature)))
                (unless (and (> (ert-stats-total stats) 0)
                             (= (ert-stats-total stats) (ert-stats-completed-expected stats))
                             (zerop (ert-stats-skipped stats)))
                  (error "Standalone terminal tests failed")))))))
      (unless (eq status 0) (ert-fail (buffer-string))))))

(ert-deftest emacsvox-eat-standalone-controls ()
  "Read multiplexer controls without the dispatcher or the terminal."
  (emacsvox-terminal-boundary--standalone "controls"))

(ert-deftest emacsvox-eat-standalone-movement ()
  "Interpret menu and cursor changes without a session or a speech server."
  (emacsvox-terminal-boundary--standalone "movement"))

(ert-deftest emacsvox-eat-standalone-lifecycle ()
  "Exercise transitions with no terminal, speech server or live clock."
  (emacsvox-terminal-boundary--standalone "lifecycle"))

(ert-deftest emacsvox-eat-standalone-replay ()
  "Replay decisions without the application readers, clock or speech."
  (emacsvox-terminal-boundary--standalone "replay"))

(ert-deftest emacsvox-eat-standalone-keys ()
  "Interpret terminal events without an editor, adapter or speech."
  (emacsvox-terminal-boundary--standalone "keys"))

(ert-deftest emacsvox-eat-standalone-priority ()
  "Resolve competing results with no terminal or speech server."
  (emacsvox-terminal-boundary--standalone "priority"))

(ert-deftest emacsvox-eat-standalone-observers ()
  "Track rendered cells without the collector or a running terminal."
  (emacsvox-terminal-boundary--standalone "observer"))

(defun emacsvox-terminal-boundary--reader-files ()
  "Pair each registered callback with the library that defines it."
  (let ((forms (emacsvox-terminal-boundary--forms))
        (owners (make-hash-table :test #'eq)))
    (dolist (item forms)
      (when (eq (cadr item) 'defun) (puthash (caddr item) (car item) owners)))
    (mapcar (lambda (ref)
              (let ((name (caddr ref))) (cons name (symbol-name (gethash name owners)))))
            (emacsvox-terminal-boundary--reader-references forms owners (make-hash-table :test #'eq)))))

(ert-deftest emacsvox-eat-profile-catalogue-is-independent ()
  "Find profile names and keys without loading a terminal or any of its readers."
  (with-temp-buffer
    (let ((status
           (emacsvox-terminal-test--isolated
            "emacsvox-terminal-catalogue" "--eval"
            (prin1-to-string
             '(progn
                (let ((choices (emacsvox-terminal--profile-choices)))
                  (dolist (pair '((terminal "1") (vim "2") (automatic "3") (nano "4")))
                    (unless (equal (cadr pair) (cadr (assq (car pair) choices)))
                      (error "Missing profile key for %s" (car pair)))))
                (dolist (feature (append '(eat ghostel emacsvox-terminal-registry emacsvox-terminal-session)
                                         (mapcar (lambda (reader)
                                                   (plist-get (cdr reader) :library))
                                                 emacsvox-terminal--readers)))
                  (when (featurep feature) (error "Loaded %s while listing profiles" feature))))))))
      (unless (eq status 0) (ert-fail (buffer-string))))))

(ert-deftest emacsvox-eat-profile-loading-is-deferred ()
  "Recognition alone can leave the command interpreter and presentation unloaded."
  (let ((lisp emacsvox-terminal-test--lisp)
        (process-environment (copy-sequence process-environment)))
    (setenv "EMACSLOADPATH" nil)
    (setenv "TTS_PROGRAM" (expand-file-name "../servers/log-null" lisp))
    (with-temp-buffer
      (let ((status
             (call-process
              (expand-file-name invocation-name invocation-directory) nil t nil
              "-Q" "--batch" "-L" lisp "--eval" "(setq load-prefer-newer t)"
              "-l" "emacsvox-preamble" "-l" "emacsvox-eat" "--eval"
              (prin1-to-string
               `(with-temp-buffer
                  (dolist (entry ',(emacsvox-terminal-boundary--reader-files))
                    (let* ((name (car entry))
                           (fn (symbol-function name))
                           (file (if (autoloadp fn) (cadr fn)
                                   (when-let* ((path (symbol-file name 'defun)))
                                     (file-name-base path)))))
                      (unless (equal file (cdr entry))
                        (error "Expected %s in %s, found %s" name (cdr entry) file))))
                  (when (or (featurep 'emacsvox-terminal-vim-display) (featurep 'emacsvox-terminal-nano-display))
                    (error "Eager editor detection"))
                  (unless (eq (emacsvox-terminal--automatic-profile
                               '(:alternate-screen t :size (40 . 5) :cursor-type :block
                                 :cursor-row 1 :cursor-column 0
                                 :rows (" GNU nano 8.7   demo" "word" "" "^G Help" "^X Exit")))
                              'nano)
                    (error "Nano display not recognised"))
                  (when (or (featurep 'emacsvox-terminal-editor) (featurep 'emacsvox-terminal-nano)
                            (featurep 'emacsvox-terminal-vim-display))
                    (error "Nano detection started an editor or another detector"))
                  (unless (eq (emacsvox-terminal--automatic-profile
                               '(:alternate-screen t :size (40 . 3) :cursor-type :block
                                 :cursor-row 0 :cursor-column 0
                                 :rows ("word" "" "                      1,1           All")
                                 :text "word\n\n                      1,1           All"))
                              'vim)
                    (error "Editor display not recognised"))
                  (dolist (feature '(emacsvox-terminal-editor emacsvox-terminal-vim emacsvox-terminal-vim-command
                                     emacsvox-terminal-vim-motion emacsvox-terminal-vim-edit
                                     emacsvox-terminal-vim-window))
                    (when (featurep feature) (error "Detection loaded %s" feature)))
                  (emacsvox-terminal--set-application-profile 'nano)
                  (emacsvox-terminal--profile-call :reset)
                  (unless (and (featurep 'emacsvox-terminal-editor) (featurep 'emacsvox-terminal-nano))
                    (error "Nano failed to load"))
                  (dolist (feature '(emacsvox-terminal-vim emacsvox-terminal-vim-command emacsvox-terminal-vim-motion
                                     emacsvox-terminal-vim-edit emacsvox-terminal-vim-window))
                    (when (featurep feature) (error "Nano loaded %s" feature)))
                  (emacsvox-terminal--set-application-profile 'vim)
                  (emacsvox-terminal--profile-call :reset)
                  (unless (and (featurep 'emacsvox-terminal-editor) (featurep 'emacsvox-terminal-vim)
                               (not (featurep 'eat)))
                    (error "Could not use the editor independently")))))))
        (unless (eq status 0) (ert-fail (buffer-string)))))))

(provide 'emacsvox-terminal-boundary-tests)
;;; emacsvox-terminal-boundary-tests.el ends here

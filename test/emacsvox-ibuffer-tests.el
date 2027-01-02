;;; emacsvox-ibuffer-tests.el --- Ibuffer advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated Ibuffer advice.

;;; Code:

(require 'ert)
(require 'ibuffer)
(require 'ibuf-ext)
(require 'emacsvox-test-speech)
(require 'replace)

(let ((module
       (expand-file-name
        "../lisp/integrations/emacsvox-ibuffer.el"
        (file-name-directory (or load-file-name buffer-file-name)))))
  ;; Exercise source even when a compiled integration module exists.
  (load module nil nil))

(defconst emacsvox-test--ibuffer-removed-targets
  '(ibuffer-limit-disable
    ibuffer-occur-display-occurence
    ibuffer-occur-goto-occurence
    ibuffer-quit)
  "Ibuffer commands absent from Emacs 31.")

(ert-deftest emacsvox-ibuffer-obsolete-targets-remain-absent ()
  "The integration must not recreate commands removed before Emacs 31."
  (dolist (target emacsvox-test--ibuffer-removed-targets)
    (should-not (fboundp target))))

(ert-deftest emacsvox-ibuffer-emacs31-replacement-targets-exist ()
  "Current filtering, Occur, and quit commands are available."
  (dolist (target
           '(ibuffer-filter-disable
             occur-mode-display-occurrence
             occur-mode-goto-occurrence
             quit-window))
    (should (fboundp target)))
  (with-temp-buffer
    (ibuffer-mode)
    (should (eq (key-binding (kbd "q")) 'quit-window))))

(defconst emacsvox-test--ibuffer-entry-navigation-after-targets
  '(ibuffer ibuffer-other-window ibuffer-list-buffers ibuffer-customize
    ibuffer-update
    ibuffer-backward-line ibuffer-forward-line
    ibuffer-backward-filter-group ibuffer-forward-filter-group
    ibuffer-backwards-next-marked ibuffer-forward-next-marked
    ibuffer-visit-buffer ibuffer-visit-buffer-1-window
    ibuffer-visit-buffer-other-window
    ibuffer-visit-buffer-other-window-noselect
    ibuffer-visit-buffer-other-frame
    ibuffer-diff-with-file
    ibuffer-do-view ibuffer-do-view-horizontally
    ibuffer-do-view-other-frame)
  "Ibuffer entry and navigation commands with direct after advice.")

(ert-deftest emacsvox-ibuffer-entry-navigation-advice-is-directly-registered ()
  "Ibuffer entry and navigation advice uses native advice directly."
  (should (advice-member-p #'emacsvox--advice-ibuffer-do-save-around 'ibuffer-do-save))
  (dolist (target emacsvox-test--ibuffer-entry-navigation-after-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (should (fboundp target))
      (should (fboundp function))
      (should (advice-member-p function target))))
  (dolist
      (entry
       '((ibuffer-bury-buffer
          emacsvox--advice-ibuffer-bury-buffer-around)
         (quit-window
          emacsvox--advice-ibuffer-quit-window-around)))
    (pcase-let ((`(,target ,function) entry))
      (should (advice-member-p function target))))
  (should (advice-member-p #'emacsvox--advice-quit-window-around 'quit-window)))

(ert-deftest emacsvox-ibuffer-entry-reads-the-list-window ()
  "Leave caller focus alone and avoid interrupting a list with setup messages."
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (rename-buffer (generate-new-buffer-name "FruitNotes"))
      (setq-local header-line-format "Earlier heading")
      (let ((source (current-buffer)) (previous (get-buffer "*Ibuffer*"))
            (ibuffer-expert nil)
            (ibuffer-use-other-window nil)
            (ibuffer-hook (list (lambda () (message "List hook ran"))))
            (emacsvox-speak-messages t) (emacsvox-last-message nil)
            (inhibit-message nil))
        (when previous
          (with-current-buffer previous (rename-buffer " *saved Ibuffer*" t)))
        (unwind-protect
            (dolist (cmd '(ibuffer ibuffer-other-window ibuffer-list-buffers ibuffer-jump))
              (switch-to-buffer source)
              (delete-other-windows)
              (setq emacsvox-last-message nil)
              (let* ((out (emacsvox-test--command-output cmd))
                     (wire (car out)))
                (should (get-buffer-window "*Ibuffer*"))
                (when (display-graphic-p) (should (string-search "List hook ran" wire)))
                (should (eq (eq (window-buffer) source) (eq cmd 'ibuffer-list-buffers)))
                (should-not (string-match-p "Commands:\\|Updating buffer\\|Formats have\\|Earlier heading" wire))
                (if (eq cmd 'ibuffer-jump)
                    (progn
                      (should (eq (ibuffer-current-buffer) source))
                      (should (string-search "FruitNotes" wire)))
                  (should (string-search "*Ibuffer*" wire)))
                (should (string-search "/open-object." wire))
                (should-not (string-match "^s$" wire (string-search "/open-object." wire)))))
          (when-let* ((buffer (get-buffer "*Ibuffer*"))) (kill-buffer buffer))
          (when (buffer-live-p previous)
            (with-current-buffer previous (rename-buffer "*Ibuffer*"))))))))

(ert-deftest emacsvox-ibuffer-navigation-feedback-is-target-aware ()
  "Only matching interactive Ibuffer navigation speaks and cues."
  (let ((ems--interactive-fn-name 'ibuffer-forward-line)
        events)
    (cl-letf (((symbol-function 'emacsvox-ibuffer--present-row)
               (lambda (&rest args) (push args events))))
      (emacsvox--advice-ibuffer-backward-line-after)
      (emacsvox--advice-ibuffer-forward-line-after))
    (should
     (equal
      (nreverse events)
      '((select-object after))))))

(ert-deftest emacsvox-ibuffer-bury-calls-original-once ()
  "Burying an Ibuffer entry preserves one original call and its result."
  (let ((ems--interactive-fn-name 'ibuffer-bury-buffer)
        (calls 0)
        events)
    (cl-letf (((symbol-function 'ibuffer-current-buffer)
               (lambda (&rest _) 'target-buffer))
              ((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'message)
               (lambda (format-string &rest arguments)
                 (push
                  (list 'message
                        (apply #'format format-string arguments))
                  events))))
      (should
       (eq
        (emacsvox--advice-ibuffer-bury-buffer-around
         (lambda (&rest arguments)
           (cl-incf calls)
           (push (list 'original arguments) events)
           'buried)
         2)
        'buried)))
    (should (= calls 1))
    (should
     (equal
      (nreverse events)
      '((original (2))
        (icon select-object)
        (message "Buried buffer target-buffer"))))))

(ert-deftest emacsvox-ibuffer-bury-programmatic-call-still-runs ()
  "Programmatic Ibuffer burying runs once without spoken feedback."
  (let ((ems--interactive-fn-name nil)
        (calls 0)
        events)
    (cl-letf (((symbol-function 'ibuffer-current-buffer)
               (lambda (&rest _) 'target-buffer))
              ((symbol-function 'emacsvox-icon)
               (lambda (&rest arguments) (push arguments events)))
              ((symbol-function 'message)
               (lambda (&rest arguments) (push arguments events))))
      (should
       (eq
        (emacsvox--advice-ibuffer-bury-buffer-around
         (lambda (&rest _)
           (cl-incf calls)
           'buried))
        'buried)))
    (should (= calls 1))
    (should-not events)))

(ert-deftest emacsvox-ibuffer-quit-feedback-is-mode-scoped ()
  "Check a real dismissal and leave other modes' quit feedback intact."
  (emacsvox-test--check-window-quit 'ibuffer-mode)
  (with-temp-buffer
    (let ((ems--interactive-fn-name 'quit-window))
      (should (eq 'result (emacsvox--advice-ibuffer-quit-window-around
                           #'identity 'result)))
      (should (eq ems--interactive-fn-name 'quit-window)))))

(defconst emacsvox-test--ibuffer-mark-operation-after-targets
  '(ibuffer-do-shell-command-pipe-replace
    ibuffer-do-shell-command-pipe ibuffer-do-shell-command-file
    ibuffer-do-rename-uniquely ibuffer-do-replace-regexp
    ibuffer-do-kill-lines)
  "Ibuffer operations with direct after advice.")

(ert-deftest emacsvox-ibuffer-mark-operation-advice-is-directly-registered ()
  "Ibuffer marking and operation advice uses native advice directly."
  (dolist (target emacsvox-test--ibuffer-mark-operation-after-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (should (fboundp target))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-ibuffer-mark-feedback-is-target-aware ()
  "A programmatic mark still runs without speech."
  (dolist (target '(ibuffer-mark-forward ibuffer-mark-for-delete ibuffer-unmark-all-marks
                    ibuffer-toggle-marks ibuffer-mark-modified-buffers))
    (should (advice-member-p #'emacsvox-ibuffer--mark target)))
  (let ((ems--interactive-fn-name 'ibuffer-update))
    (cl-letf (((symbol-function 'emacsvox-ibuffer--report-marks)
               (lambda (&rest _) (ert-fail "Unexpected mark feedback"))))
      (should (eq 'done (emacsvox-ibuffer--mark #'identity 'done))))))

(ert-deftest emacsvox-ibuffer-operation-feedback-is-target-aware ()
  "Only the matching interactive buffer operation emits its cue."
  (let ((ems--interactive-fn-name 'ibuffer-do-rename-uniquely)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push icon events))))
      (emacsvox--advice-ibuffer-do-replace-regexp-after)
      (emacsvox--advice-ibuffer-do-rename-uniquely-after))
    (should (equal events '(task-done)))))

(ert-deftest emacsvox-ibuffer-copy-commands-are-registered-once ()
  "Each copy command has one result observer."
  (dolist (target '(ibuffer-copy-buffername-as-kill ibuffer-copy-filename-as-kill))
    (let ((expected (intern (format "emacsvox--advice-%s-around" target)))
          (count 0))
      (advice-mapc (lambda (function _)
                     (when (eq function expected) (cl-incf count))) target)
      (should (= count 1)))))

(defconst emacsvox-test--ibuffer-filter-sort-after-targets
  '(ibuffer-interactive-filter-by-mode
    ibuffer-recompile-formats ibuffer-switch-format
    ibuffer-toggle-filter-group
    ibuffer-filters-to-filter-group ibuffer-set-filter-groups-by-mode
    ibuffer-clear-filter-groups ibuffer-jump-to-filter-group
    ibuffer-kill-filter-group ibuffer-filter-disable
    ibuffer-filter-by-mode ibuffer-filter-by-used-mode
    ibuffer-filter-by-name ibuffer-filter-by-filename
    ibuffer-filter-by-size-gt ibuffer-filter-by-size-lt
    ibuffer-filter-by-content ibuffer-filter-by-predicate
    ibuffer-toggle-sorting-mode ibuffer-invert-sorting
    ibuffer-do-sort-by-major-mode ibuffer-do-sort-by-alphabetic
    ibuffer-do-sort-by-size ibuffer-pop-filter)
  "Ibuffer filtering and sorting commands with direct after advice.")

(ert-deftest emacsvox-ibuffer-filter-sort-advice-is-directly-registered ()
  "Ibuffer filter and sorting advice uses native advice directly."
  (dolist (target emacsvox-test--ibuffer-filter-sort-after-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (should (fboundp target))
      (should (fboundp function))
      (should (advice-member-p function target))))
  (dolist
      (entry
       '((ibuffer-pop-filter-group
          emacsvox--advice-ibuffer-pop-filter-group-around)
         (ibuffer-yank-filter-group
          emacsvox--advice-ibuffer-yank-filter-group-around)))
    (pcase-let ((`(,target ,function) entry))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-ibuffer-filter-feedback-is-target-aware ()
  "Only the matching interactive filter command emits its cue."
  (let ((ems--interactive-fn-name 'ibuffer-filter-by-name)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push icon events))))
      (emacsvox--advice-ibuffer-filter-by-mode-after)
      (emacsvox--advice-ibuffer-filter-by-name-after))
    (should (equal events '(task-done)))))

(ert-deftest emacsvox-ibuffer-duplicate-filter-sort-advice-is-collapsed ()
  "Duplicate legacy filter and sort definitions register only once."
  (dolist
      (entry
       '((ibuffer-filter-by-predicate
          emacsvox--advice-ibuffer-filter-by-predicate-after)
         (ibuffer-toggle-sorting-mode
          emacsvox--advice-ibuffer-toggle-sorting-mode-after)))
    (pcase-let ((`(,target ,expected) entry)
                (registrations 0))
      (advice-mapc
       (lambda (function _properties)
         (when (eq function expected)
           (cl-incf registrations)))
       target)
      (should (= registrations 1)))))

(ert-deftest emacsvox-ibuffer-pop-filter-group-calls-original-once ()
  "Interactive filter-group popping preserves one call and its result."
  (let ((ems--interactive-fn-name 'ibuffer-pop-filter-group)
        (ibuffer-filter-groups '(("Work" . ((mode . text-mode)))))
        (calls 0)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'tts-speak)
               (lambda (text) (push (list 'speak text) events))))
      (should
       (eq
        (emacsvox--advice-ibuffer-pop-filter-group-around
         (lambda (&rest arguments)
           (cl-incf calls)
           (push (list 'original arguments) events)
           'popped))
        'popped)))
    (should (= calls 1))
    (should
     (equal
      (nreverse events)
      '((original nil)
        (icon task-done)
        (speak "Popped group Work"))))))

(ert-deftest emacsvox-ibuffer-yank-filter-group-preserves-order ()
  "Confirm the inserted group after one successful call."
  (let ((ems--interactive-fn-name 'ibuffer-yank-filter-group)
        (ibuffer-filter-group-kill-ring
         '(("Archived" . ((name . "old")))))
        (calls 0)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'tts-speak)
               (lambda (text) (push (list 'speak text) events))))
      (should
       (eq
        (emacsvox--advice-ibuffer-yank-filter-group-around
         (lambda (&rest arguments)
           (cl-incf calls)
           (push (list 'original arguments) events)
           'yanked)
         "Before")
        'yanked)))
    (should (= calls 1))
    (should
     (equal
      (nreverse events)
      '((original ("Before"))
        (icon yank-object)
        (speak "Yanked Archived group."))))))

(ert-deftest emacsvox-ibuffer-cut-and-paste-group-at-point ()
  "Announce the actual group once after each shortcut succeeds."
  (save-window-excursion
    (let ((menu (generate-new-buffer-name "*Group Cut Test*"))
          (group (propertize "Oranges" 'secret t))
          (ibuffer-filter-group-kill-ring nil)
          (kill-ring (list "Apples")))
      (unwind-protect
          (progn
            (ibuffer nil menu '((name . "^Group Cut Test ")))
            (setq-local ibuffer-show-empty-filter-groups t
                        ibuffer-filter-groups
                        (list (list group '(name . "^Fruit"))
                              '("Reports" (name . "^Report"))))
            (ibuffer-update t t)
            (cl-labels
                ((run (at key icon words)
                   (goto-char (point-min))
                   (search-forward at)
                   (beginning-of-line)
                   (let* ((out (emacsvox-test--command-output (key-binding (kbd key))))
                          (wire (car out)))
                     (should (= 2 (length (split-string wire (concat "/" icon "\\.")))))
                     (should (string-search words wire))
                     (emacsvox-test--check-live-only out "Oranges"))))
              (run group "C-k" "delete-object" "Killed Oranges group.")
              (should (equal '("Reports") (mapcar #'car ibuffer-filter-groups)))
              (should (equal group (caar ibuffer-filter-group-kill-ring)))
              (run "Reports" "C-y" "yank-object" "Yanked Oranges group.")
              (should (equal '("Oranges" "Reports") (mapcar #'car ibuffer-filter-groups)))
              (should-not ibuffer-filter-group-kill-ring)
              (should (equal '("Apples") kill-ring))))
        (when (get-buffer menu) (kill-buffer menu))))))

(ert-deftest emacsvox-ibuffer-empty-filter-group-ring-has-no-yank-cue ()
  "An empty filter group ring cannot supply a group to paste."
  (with-temp-buffer
    (ibuffer-mode)
    (let ((ibuffer-filter-group-kill-ring nil)
          (ibuffer-filter-groups '(("Reports" (name . "Report"))))
          icons)
      (cl-letf (((symbol-function 'ibuffer-read-filter-group-name)
                 (lambda (&rest _) "Reports"))
                ((symbol-function 'emacsvox-icon)
                 (lambda (icon &rest _) (push icon icons))))
        (let ((err (should-error (emacsvox-test--command-output
                                  #'ibuffer-yank-filter-group))))
          (should (string-match-p "kill-ring is empty" (error-message-string err))))
        (should-not (memq 'yank-object icons))))))

(ert-deftest emacsvox-ibuffer-filter-group-programmatic-calls-still-run ()
  "Programmatic pop and yank operations run once without feedback."
  (let ((ems--interactive-fn-name nil)
        (ibuffer-filter-groups '(("Work" . nil)))
        (ibuffer-filter-group-kill-ring '(("Archived" . nil)))
        (pop-calls 0)
        (yank-calls 0)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (&rest arguments) (push arguments events)))
              ((symbol-function 'tts-speak)
               (lambda (&rest arguments) (push arguments events))))
      (should
       (eq
        (emacsvox--advice-ibuffer-pop-filter-group-around
         (lambda (&rest _)
           (cl-incf pop-calls)
           'popped))
        'popped))
      (should
       (eq
        (emacsvox--advice-ibuffer-yank-filter-group-around
         (lambda (&rest _)
           (cl-incf yank-calls)
           'yanked)
         "Before")
        'yanked)))
    (should (= pop-calls 1))
    (should (= yank-calls 1))
    (should-not events)))

(ert-deftest emacsvox-ibuffer-kill-filter-group-uses-native-name ()
  "Filter-group kill feedback uses the explicit native NAME argument."
  (let ((ems--interactive-fn-name 'ibuffer-kill-filter-group)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'tts-speak)
               (lambda (text) (push (list 'speak text) events))))
      (emacsvox--advice-ibuffer-kill-filter-group-after "Work"))
    (should
     (equal
      (nreverse events)
      '((icon delete-object)
        (speak "Killed Work group."))))))

(defconst emacsvox-test--ibuffer-bs-utility-after-targets
  '(ibuffer-bs-show ibuffer-bs-toggle-all
    ibuffer-add-to-tmp-hide ibuffer-add-to-tmp-show
    ibuffer-jump-to-buffer)
  "Ibuffer BS and utility commands with direct after advice.")

(ert-deftest emacsvox-ibuffer-bs-utility-advice-is-directly-registered ()
  "Ibuffer BS and utility advice uses native advice directly."
  (dolist (target emacsvox-test--ibuffer-bs-utility-after-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (should (fboundp target))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-ibuffer-bs-visibility-feedback-is-target-aware ()
  "Only the matching interactive BS visibility command emits feedback."
  (let ((ems--interactive-fn-name 'ibuffer-add-to-tmp-hide)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'tts-speak)
               (lambda (text) (push (list 'speak text) events))))
      (emacsvox--advice-ibuffer-add-to-tmp-show-after)
      (emacsvox--advice-ibuffer-add-to-tmp-hide-after))
    (should
     (equal
      (nreverse events)
      '((icon task-done)
        (speak "Buffer hidden."))))))

(ert-deftest emacsvox-ibuffer-navigation-keeps-target-states-and-cue-with-row ()
  "Use the live target flags even if the printed row has stale markers."
  (with-temp-buffer
    (let ((target (current-buffer)))
      (dolist (states '(nil (modified) (read-only) (modified read-only)))
        (set-buffer-modified-p (memq 'modified states))
        (setq buffer-read-only (memq 'read-only states))
        (with-temp-buffer
          (insert (propertize "Sample row" 'ibuffer-properties (list target)))
          (goto-char (point-min))
          (let ((ems--interactive-fn-name 'ibuffer-forward-line) reports)
            (cl-letf (((symbol-function 'emacsvox-aural-submit)
                       (lambda (text &rest args) (push (cons text args) reports))))
              (emacsvox--advice-ibuffer-forward-line-after))
            (should (equal (mapcar #'car reports) '("Sample row")))
            (let* ((args (cdar reports)) (facts (plist-get args :facts))
                   (actions (plist-get args :compatibility-actions)))
              (should (eq (plist-get args :module) 'ibuffer))
              (should (eq (plist-get args :occasion) 'navigation))
              (should (eq (plist-get facts :role) 'buffer-entry))
              (should (equal (plist-get facts :states) states))
              (should (equal (mapcar #'emacsvox-aural-compatibility-action-value actions)
                             '(select-object)))
              (should (eq (emacsvox-aural-compatibility-action-phase (car actions))
                          'after)))))))))

(defun emacsvox-test--ibuffer-row (buffer)
  "Go to the actual row for BUFFER."
  (goto-char (point-min))
  (while (and (not (eobp)) (not (eq buffer (ibuffer-current-buffer))))
    (forward-line 1))
  (should (eq buffer (ibuffer-current-buffer))))

(ert-deftest emacsvox-ibuffer-graphical-protect-the-visible-name-before-clipping ()
  "Follow the real title through full, left and right clipped names."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (with-temp-buffer
      (rename-buffer "Report Oranges.md" t)
      (setq-local header-line-format (list (propertize "Oranges" 'secret t)))
      (let ((target (current-buffer)))
        (pcase-dolist
            (`(,column ,visible ,public ,private)
             '((name "Report Oranges.md" "Report" "Oranges")
               ((name 13 13 :left :elide) "Report Ora..." "Report" "Ora")
               ((name -10 10 :left :elide) "...nges.md" "md" "nges")))
          (let ((list-name (generate-new-buffer-name "*Test Ibuffer*")))
            (unwind-protect
                (progn
                  (ibuffer nil list-name '((name . "^Report ")) nil nil nil
                           (list (list 'mark " " column)))
                  (emacsvox-test--ibuffer-row target)
                  (should (string-search visible (buffer-substring-no-properties
                                                 (pos-bol) (pos-eol))))
                  (forward-line -1)
                  (dolist (cmd '(ibuffer-forward-line emacsvox-speak-line))
                    (let* ((out (emacsvox-test--command-output cmd))
                           (wire (car out)))
                      (should (eq target (ibuffer-current-buffer)))
                      (should (string-search public wire))
                      (emacsvox-test--check-live-only out private)))
                  (with-current-buffer target
                    (setq-local header-line-format (list (buffer-name))))
                  (ibuffer-update nil t)
                  (emacsvox-test--ibuffer-row target)
                  (should (string-search
                           private (car (emacsvox-test--command-output 'emacsvox-speak-line)))))
              (with-current-buffer target
                (setq-local header-line-format (list (propertize "Oranges" 'secret t))))
              (when (get-buffer list-name) (kill-buffer list-name)))))))))

(ert-deftest emacsvox-ibuffer-graphical-mark-results-and-destinations ()
  "Read actual mark changes once, including a wrap, a mixed toggle and U."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (let* ((names '("Mark Test Apples" "Mark Test Blue" "Mark Test Gold" "Mark Test Red"))
           (buffers (mapcar #'generate-new-buffer names))
           (menu (generate-new-buffer-name "*Test Ibuffer*"))
           (ibuffer-default-sorting-mode 'alphabetic)
           (case-fold-search t))
      (unwind-protect
          (progn
            (with-current-buffer (car buffers)
              (setq-local header-line-format (list (propertize "Apples" 'secret t))))
            (ibuffer nil menu '((name . "^Mark Test ")) nil nil nil '((mark " " name)))
            (setq-local emacsvox-speak-messages t)
            (emacsvox-test--ibuffer-row (car buffers))
            (cl-labels
                ((run (key icon &optional count)
                   (let* ((out (emacsvox-test--command-output (key-binding (kbd key)) count))
                          (wire (car out)))
                     (when icon
                       (should (= 1 (1- (length (split-string wire (concat "/" icon "\\.")))))))
                     (should (= (if icon 1 0)
                                (1- (length (split-string
                                             wire "/\\(mark\\|deselect\\|modified\\)-object\\.")))))
                     (dolist (text (cddr out))
                       (should-not (string-search "Apples" text)))
                     wire)))
              (should (string-empty-p (run "m" nil 0)))
              (let ((wire (run "m" "mark-object")))
                (should (< (string-match "Marked Mark Test Apples" wire)
                           (string-match "Mark Test Blue" wire))))
              (let ((wire (run "d" "mark-object")))
                (should (< (string-match "Marked for deletion Mark Test Blue" wire)
                           (string-match "Mark Test Gold" wire))))
              (should (string-search "Mark Test Red" (run "u" nil)))
              (let ((wire (run "t" "modified-object")))
                (should (string-search "2 marked" wire))
                (should (string-search "1 unmarked" wire))
                (should-not (string-match-p "buffers marked" wire)))
              (should (string-match-p "Unmarked 3 buffers" (run "U" "deselect-object")))
              (should (zerop (ibuffer-count-marked-lines t)))
              (run "U" nil)
              (setq-local emacsvox-speak-messages nil)
              (emacsvox-test--ibuffer-row (car buffers))
              (should (string-match-p "Marked 4 buffers" (run "m" "mark-object" 5)))
              (should (eq (ibuffer-current-buffer) (nth 1 buffers)))
              (should (string-search "Mark Test Gold" (run "m" nil)))
              (let ((wire (run "DEL" "deselect-object")))
                (should (string-match-p "Unmarked" wire))
                (should (= 1 (1- (length (split-string wire "Mark Test Blue"))))))
              (should (string-match-p "Unmarked 3 buffers" (run "U" "deselect-object")))))
        (when (get-buffer menu) (kill-buffer menu))
        (mapc #'kill-buffer buffers)))))

(ert-deftest emacsvox-ibuffer-graphical-save-counts-only-completed-saves ()
  "Save a mixed selection twice and check the file as well as the result."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (let ((path (make-temp-file "ibuffer-save-"))
          (list-name (generate-new-buffer-name "*Test Ibuffer*"))
          (make-backup-files nil))
      (unwind-protect
          (with-temp-buffer
            (rename-buffer "Save Sample First" t)
            (let ((first (current-buffer)))
              (with-temp-buffer
                (rename-buffer "Save Sample Second" t)
                (setq-local buffer-file-name path)
                (set-visited-file-modtime)
                (insert "Pears")
                (let ((second (current-buffer)))
                  (ibuffer nil list-name '((name . "^Save Sample ")))
                  (setq-local emacsvox-speak-messages t)
                  (emacsvox-test--ibuffer-row first)
                  (ibuffer-set-mark ibuffer-marked-char)
                  (emacsvox-test--ibuffer-row second)
                  (ibuffer-set-mark ibuffer-marked-char)
                  (should (= (ibuffer-count-marked-lines) 2))
                  (dolist (changed '(t nil))
                    (let* ((out (emacsvox-test--command-output (key-binding "S")))
                           (wire (car out))
                           (plans (cl-remove-if-not
                                   (lambda (p)
                                     (eq (plist-get (emacsvox-aural-concrete-plan-context p)
                                                    :module) 'ibuffer))
                                   (nth 1 out))))
                      (should (equal (with-temp-buffer (insert-file-contents path)
                                                       (buffer-string))
                                     "Pears"))
                      (should-not (string-search "saved 2" wire))
                      (should-not (string-search "Saving marked buffers" wire))
                      (should (string-match-p
                               (if changed "saved 1 buffer" "no buffers saved") wire))
                      (should (= (length plans) 1))
                      (should (equal (and changed '(operation-completed))
                                     (plist-get (emacsvox-aural-concrete-plan-facts (car plans))
                                                :events)))
                      (should (= (if changed 1 0)
                                 (1- (length (split-string wire "/save-object\\.")))))))))))
        (when (get-buffer list-name) (kill-buffer list-name))
        (delete-file path)))))

(ert-deftest emacsvox-ibuffer-graphical-save-current-file-with-messages-off ()
  "Save at point without marks.  Ignore a later edit by a save hook."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (let ((path (make-temp-file "ibuffer-save-current-"))
          (list-name (generate-new-buffer-name "*Test Ibuffer*"))
          (make-backup-files nil))
      (unwind-protect
          (with-temp-buffer
            (rename-buffer "Save Current Oranges" t)
            (setq-local buffer-file-name path emacsvox-speak-messages nil)
            (set-visited-file-modtime)
            (insert "Fruit")
            (add-hook 'after-save-hook (lambda () (insert " again")) nil t)
            (let ((target (current-buffer)))
              (ibuffer nil list-name '((name . "^Save Current ")))
              (setq-local emacsvox-speak-messages nil)
              (emacsvox-test--ibuffer-row target)
              (should (zerop (ibuffer-count-marked-lines)))
              (let ((wire (car (emacsvox-test--command-output 'ibuffer-do-save))))
                (should (string-match-p "saved 1 buffer" wire))
                (should (= 1 (1- (length (split-string wire "/save-object\\.")))))
                (should-not (string-search "Saving marked buffers" wire))
                (should (equal "Fruit" (with-temp-buffer (insert-file-contents path)
                                                         (buffer-string))))
                (with-current-buffer target
                  (should (buffer-modified-p))
                  (should (equal (buffer-string) "Fruit again"))
                  (set-buffer-modified-p nil)))
              (let ((wire (car (emacsvox-test--command-output 'ibuffer-do-save))))
                (should (string-match-p "No buffers saved" wire))
                (should-not (string-search "/save-object." wire)))))
        (when (get-buffer list-name) (kill-buffer list-name))
        (delete-file path)))))

(ert-deftest emacsvox-ibuffer-graphical-copy-protects-marked-buffer-names ()
  "Review the announcement, message, kill entry and paste of an Ibuffer name."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (with-temp-buffer
      (rename-buffer "Sample Oranges.md" t)
      (setq-local header-line-format (list (propertize "Oranges" 'secret t)))
      (let ((target (current-buffer))
            (list-name (generate-new-buffer-name "*Test Ibuffer*"))
            (kill-ring nil) (kill-ring-yank-pointer nil)
            (interprogram-cut-function nil) (interprogram-paste-function nil)
            (select-active-regions nil)
            (save-interprogram-paste-before-kill nil))
        (unwind-protect
            (progn
              (ibuffer nil list-name '((name . "^Sample ")) nil nil nil '((mark " " name)))
              (emacsvox-test--ibuffer-row target)
              (setq-local emacsvox-speak-messages t)
              (dolist (mode '(first append upcase refuse))
                (let* ((last-command (when (eq mode 'append) 'kill-region))
                       (kill-transform-function
                        (pcase mode ('upcase #'upcase) ('refuse #'ignore)))
                       (emacsvox-last-message nil)
                       (clipboard nil)
                       (interprogram-cut-function (lambda (s) (push s clipboard)))
                       (case-fold-search t)
                       (expected (pcase mode
                                   ('append (concat "Old " (buffer-name target)))
                                   ('upcase (upcase (buffer-name target)))
                                   ('refuse "Old ")
                                   (_ (buffer-name target))))
                       (out
                        (progn
                          (setq kill-ring (list "Old ") kill-ring-yank-pointer kill-ring)
                          (emacsvox-test--command-output 'ibuffer-copy-buffername-as-kill))))
                  (should (equal (car kill-ring) expected))
                  (should (equal clipboard (unless (eq mode 'refuse) (list expected))))
                  (dolist (part (if (eq mode 'refuse) (cons (car out) (cddr out)) (cddr out)))
                    (should-not (string-match-p "Oranges" part)))
                  (unless (eq mode 'refuse)
                    (with-current-buffer (messages-buffer)
                      (save-excursion
                        (goto-char (point-max))
                        (let ((case-fold-search nil)) (search-backward (buffer-name target)))
                        (should (string-search
                                 "hidden password"
                                 (emacsvox-aural--feedback-copy
                                  (buffer-substring (pos-bol) (pos-eol)))))))
                    (with-temp-buffer
                      (let ((paste (emacsvox-test--command-output 'yank)))
                        (should (equal (buffer-string) expected))
                        (should (string-search (if (eq mode 'upcase) "ORANGES" "Oranges") (car paste)))
                        (unless (eq mode 'upcase) (should (string-search "Sample" (car paste))))
                        (dolist (part (cddr paste))
                          (should-not (string-match-p "Oranges" part)))))))))
          (when (get-buffer list-name) (kill-buffer list-name)))))))

(ert-deftest emacsvox-ibuffer-graphical-copy-count-and-marks-retain-public-names ()
  "Keep a neighbouring public name readable with a prefix or a mark."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (let ((list-name (generate-new-buffer-name "*Test Ibuffer*"))
          (private (generate-new-buffer "Copy Test Oranges.md"))
          (public (generate-new-buffer "Copy Test Pears.md"))
          (kill-ring nil) (kill-ring-yank-pointer nil)
          (interprogram-cut-function nil) (interprogram-paste-function nil)
          (last-command nil) (select-active-regions nil))
      (unwind-protect
          (progn
            (with-current-buffer private
              (setq-local header-line-format (list (propertize "Oranges" 'secret t))))
            (let ((ibuffer-default-sorting-mode 'alphabetic))
              (ibuffer nil list-name '((name . "^Copy Test ")) nil nil nil '((mark " " name))))
            (emacsvox-test--ibuffer-row private)
            (ibuffer-set-mark ibuffer-marked-char)
            (emacsvox-test--ibuffer-row public)
            (ibuffer-set-mark ibuffer-marked-char)
            (dolist (arg '(nil -1 2))
              (emacsvox-test--ibuffer-row (if (equal arg 2) private public))
              (emacsvox-test--command-output 'ibuffer-copy-buffername-as-kill arg)
              (let ((copy (emacsvox-aural--feedback-copy (car kill-ring))))
                (should (equal (car kill-ring)
                               (if (equal arg -1) (buffer-name private)
                                 (concat (buffer-name private) " " (buffer-name public)))))
                (should (string-search "hidden password.md" copy))
                (should-not (string-search "Oranges" copy))
                (unless (equal arg -1)
                  (should (string-search (buffer-name public) copy))))))
        (when (get-buffer list-name) (kill-buffer list-name))
        (kill-buffer private)
        (kill-buffer public)))))

(ert-deftest emacsvox-ibuffer-graphical-copy-uses-the-actual-selection ()
  "One selected file gives one copy.  Headings need a mark or a numeric target."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (let* ((list-name (generate-new-buffer-name "*Test Ibuffer*"))
           (file (generate-new-buffer "Sample File.md"))
           (plain (generate-new-buffer "Sample Draft"))
           (name (buffer-name file))
           (path (expand-file-name (concat "example/" name) temporary-file-directory))
           (select-active-regions nil)
           (kill-ring (list "Unchanged")) (kill-ring-yank-pointer kill-ring)
           (interprogram-cut-function nil) (interprogram-paste-function nil)
           (last-command 'ignore))
      (unwind-protect
          (progn
            (with-current-buffer file (setq-local buffer-file-name path))
            (let ((ibuffer-default-sorting-mode 'alphabetic))
              (ibuffer nil list-name '((name . "^Sample ")) nil nil nil '((mark " " name))))
            (setq-local ibuffer-default-directory temporary-file-directory)
            (goto-char (point-min))
            (should-not (ibuffer-current-buffer))
            (dolist (cmd '(ibuffer-copy-filename-as-kill ibuffer-copy-buffername-as-kill))
              (let* ((kill-transform-function (lambda (_) (ert-fail "Unexpected copy")))
                     (wire (car (emacsvox-test--command-output cmd))))
                (should (string-search "Nothing copied" wire))
                (should-not (string-match-p "^[apt] " wire))
                (should (equal kill-ring '("Unchanged")))))
            (let ((count (save-excursion
                           (emacsvox-test--ibuffer-row file)
                           (line-number-at-pos))))
              (emacsvox-test--check-copy 'ibuffer 'ibuffer-copy-filename-as-kill name count))
            (emacsvox-test--ibuffer-row plain)
            (should (string-search "Nothing copied"
                                   (car (emacsvox-test--command-output
                                         'ibuffer-copy-filename-as-kill))))
            (should (equal kill-ring '("Unchanged")))
            (emacsvox-test--ibuffer-row file)
            (dolist (messages '(t nil))
              (let ((emacsvox-speak-messages messages))
                (dolist (cmd '(ibuffer-copy-filename-as-kill ibuffer-copy-buffername-as-kill))
                  (let ((wire (car (emacsvox-test--check-copy 'ibuffer cmd name))))
                    (should (= 2 (length (split-string wire "Sample File")))))
                  (emacsvox-test--check-copy 'ibuffer cmd nil))))
            (ibuffer-set-mark ibuffer-marked-char)
            (emacsvox-test--ibuffer-row plain)
            (ibuffer-set-mark ibuffer-marked-char)
            (goto-char (point-min))
            (dolist (arg '(nil 0 (4)))
              (emacsvox-test--check-copy
               'ibuffer 'ibuffer-copy-filename-as-kill
               (pcase arg (0 path) ('(4) (concat "example/" name)) (_ name)) arg))
            (let ((kill-transform-function #'upcase))
              (should (string-search
                       "SAMPLE FILE"
                       (car (emacsvox-test--check-copy
                             'ibuffer 'ibuffer-copy-filename-as-kill (upcase name)))))))
        (when (get-buffer list-name) (kill-buffer list-name))
        (kill-buffer file)
        (kill-buffer plain)))))

(ert-deftest emacsvox-ibuffer-graphical-file-column-and-copy-keep-title-marks ()
  "Mark only the matching basename, including when Ibuffer copies the path."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (with-temp-buffer
      (rename-buffer "Sample Oranges.md" t)
      (setq-local header-line-format (list (propertize "Oranges" 'secret t))
                  buffer-file-name (expand-file-name (buffer-name) temporary-file-directory))
      (let ((file (current-buffer)) (path buffer-file-name)
            (list-name (generate-new-buffer-name "*Test Ibuffer*"))
            (kill-ring nil) (kill-ring-yank-pointer nil)
            (interprogram-cut-function nil) (interprogram-paste-function nil)
            (select-active-regions nil) (last-command 'ignore))
        (unwind-protect
            (progn
              (ibuffer nil list-name '((name . "^Sample ")) nil nil nil
                       '((mark " " name " " filename " " filename-and-process)))
              (emacsvox-test--ibuffer-row file)
              (let ((row (buffer-substring (pos-bol) (pos-eol))))
                (should (= 4 (length (split-string row "Oranges"))))
                (should-not (string-search "Oranges" (emacsvox-aural--feedback-copy row))))
              (dolist (arg '(nil 0))
                (let ((out (emacsvox-test--command-output 'ibuffer-copy-filename-as-kill arg)))
                  (should (equal (car kill-ring) (if arg path (buffer-name file))))
                  (should (string-search "Sample" (car out)))
                  (should (string-search "mark-object" (car out)))
                  (should-not (string-search "Oranges"
                                             (emacsvox-aural--feedback-copy (car kill-ring))))
                  (dolist (part (cddr out))
                    (should-not (string-search "Oranges" part)))))
              (let ((other "Oranges/Another Oranges.md"))
                (should (eq other (emacsvox-ibuffer--name file other t)))))
          (when (get-buffer list-name) (kill-buffer list-name)))))))

(provide 'emacsvox-ibuffer-tests)
;;; emacsvox-ibuffer-tests.el ends here

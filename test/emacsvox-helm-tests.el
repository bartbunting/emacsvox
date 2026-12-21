;;; emacsvox-helm-tests.el --- Helm advice tests -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'package)
(package-initialize)
(require 'helm-core)
(require 'helm-mode)
(require 'helm-command)
(require 'helm-net)
(require 'helm-buffers)
(require 'emacsvox-test-speech)

(load
 (expand-file-name
  "../lisp/integrations/emacsvox-helm.el"
  (file-name-directory (or load-file-name buffer-file-name)))
 nil nil)

(ert-deftest emacsvox-helm-current-target-contracts ()
  "Every advised target exists with its current arguments."
  (dolist
      (entry
       '((helm-mode (&optional arg))
         (helm-update (&optional preselect source candidates))
         (helm-next-line (&optional arg))
         (helm-previous-line (&optional arg))
         (helm-toggle-visible-mark (arg))
         (helm-mark-all (&optional all))
         (helm-toggle-all-marks (&optional all))
         (helm-unmark-all nil)
         (helm-google-suggest nil)
         (helm-recenter-top-bottom-other-window (&optional arg))
         (helm-yank-selection (arg))
         (helm-insert-or-copy (&optional arg))
         (helm-run-after-exit (function &rest args))
         (helm-kill-selection-and-quit (arg))))
    (pcase-let ((`(,target ,arguments) entry))
      (should (equal (help-function-arglist target t) arguments)))))

(ert-deftest emacsvox-helm-advice-is-directly-registered ()
  "Helm advice uses native advice directly."
  (dolist (entry emacsvox-helm--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (advice-member-p function target)))))

(defvar emacsvox-test--helm-sources nil)
(defvar emacsvox-test--helm-accepted nil)
(defvar emacsvox-test--helm-preselect nil)

(defun emacsvox-test--helm ()
  "Use a normal Helm prompt and return the chosen value."
  (interactive)
  (setq emacsvox-test--helm-accepted
        (helm :sources emacsvox-test--helm-sources
              :preselect emacsvox-test--helm-preselect
              :buffer "*Helm test shelf*" :prompt "Choose fruit: ")))

(defun emacsvox-test--helm-source (name choices &optional multiline)
  "Return a test source NAME offering CHOICES, optionally MULTILINE."
  `((name . ,name) (candidates . ,choices) (action . (("Take" . identity)))
    ,@(when multiline '((multiline . t)))))

(defun emacsvox-test--helm-run (sources keys)
  "Run Helm on SOURCES with KEYS and capture the actual command output."
  (let* ((emacsvox-test--helm-sources sources)
         (unread-command-events (append (kbd keys) '(7 7)))
         (helm-display-header-line t)
         (helm-echo-input-in-header-line nil)
         (helm-use-undecorated-frame-option nil)
         (emacsvox-speak-messages nil)
         (minibuffer-message-timeout 0)
         (select-enable-clipboard nil) (select-enable-primary nil)
         (interprogram-paste-function nil) (interprogram-cut-function nil))
    (emacsvox-test--command-output 'emacsvox-test--helm)))

(ert-deftest emacsvox-helm-graphical-copy-keeps-the-selected-words ()
  "Keep a partial mask and explicit voices on the text that Helm actually copies."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (setq-local voice-lock-mode t)
      (let* ((label (concat "Blue " (propertize "Oranges" 'secret t)
                            " " (propertize "plum" 'personality 'inaudible)
                            " " (propertize "pear" 'personality 'voice-animate)))
             (item (cons label "Strawberry"))
             (interprogram-paste-function nil) (interprogram-cut-function nil)
             (helm-kill-real-or-display-selection 'display)
             (kill-ring (list "Old item")) (kill-ring-yank-pointer kill-ring))
        (pcase-dolist (`(,choice ,keys ,expected)
                       `((,item "C-c C-y C-g" ,label)
                         (,item "C-u C-c C-y C-g" "Strawberry")
                         (,label "C-u C-c C-y C-g" ,label)
                         (,label "C-u C-c C-k" ,label)
                         (("Berry" . ,label) "C-u C-c C-y C-g" ,label)))
          (ert-info ((format "Copy %s with %s" choice keys))
            (erase-buffer)
            (setq kill-ring (list "Old item") kill-ring-yank-pointer kill-ring)
            (let* ((source (emacsvox-test--helm-source "Garden" (list choice)))
                   (out (emacsvox-test--helm-run (list source) keys)))
              (should (equal expected (car kill-ring)))
              (when (string-search "C-y" keys)
                (should (string-search "/yank-object." (car out))))
              (dolist (part (cdr out))
                (should-not (string-search "Oranges" (format "%S" part)))))
            (let ((out (emacsvox-test--command-output 'yank)))
              (should (equal expected (buffer-string)))
              (dolist (review (list out (emacsvox-test--command-output 'emacsvox-speak-line)))
                (should (string-search (if (eq expected label) "Oranges" expected)
                                       (car review)))
                (should-not (string-search "plum" (car review)))
                (dolist (part (cdr review))
                  (should-not (string-search "Oranges" (format "%S" part)))))
              (when (eq expected label)
                (should (eq (get-text-property (1- (point-max)) 'personality)
                            'voice-animate))))))))))

(ert-deftest emacsvox-helm-graphical-buffer-choices-keep-name-and-protection ()
  "Browse, copy and visit a buffer with a partially protected title."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (let ((source (current-buffer)))
      (with-temp-buffer
        (rename-buffer "Report Oranges.md")
        (let* ((target (current-buffer))
               (helm-source-buffers-list
                (helm-make-source "Buffers" 'helm-source-buffers
                  :buffer-list (lambda () (list (buffer-name target)))))
               (helm-kill-real-or-display-selection 'display)
               (interprogram-paste-function nil) (interprogram-cut-function nil)
               (select-enable-primary nil) (select-enable-clipboard nil)
               (kill-ring nil) (kill-ring-yank-pointer nil))
          (dolist (private '(nil t))
            (with-current-buffer target
              (setq-local header-line-format
                          (concat (propertize "Oranges" 'secret private) " Notes")))
            (dolist (helm-buffer-details-flag '(nil t))
              (dolist (keys (if private '("C-c C-y C-g" "C-u C-c C-y C-g" "C-u C-c C-k"
                                          "C-u C-c C-i" "RET")
                              '("RET")))
                (ert-info ((format "Details %s, private %s, keys %s"
                                   helm-buffer-details-flag private keys))
                  (switch-to-buffer source)
                  (let* ((unread-command-events (append (kbd keys) '(7 7)))
                         (out (emacsvox-test--command-output 'helm-buffers-list)))
                    (if (equal keys "RET")
                        (let* ((wire (car out))
                               (exit (string-search "/close-object." wire)))
                          (should (eq target (window-buffer)))
                          (should exit)
                          (let ((open (string-search "/open-object." wire exit)))
                            (should open)
                            (let ((name (string-search "Report Oranges.md" wire open)))
                              (should name)
                              (should (string-search "Notes" wire name)))))
                      (should (string-prefix-p "Report Oranges.md" (car kill-ring)))
                      (with-temp-buffer
                        (switch-to-buffer (current-buffer))
                        (let ((paste (emacsvox-test--command-output 'yank)))
                          (should (string-search "Report Oranges.md" (car paste)))
                          (emacsvox-test--check-live-only paste "Oranges"))))
                    (should (string-search "Report Oranges.md" (car out)))
                    (when private
                      (dolist (text (cddr out))
                        (should-not (string-search "Oranges" text))))))))))))))

(ert-deftest emacsvox-helm-graphical-command-keeps-its-own-result ()
  "A command run by Helm can report a result or deliberately stay silent."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (setq-local header-line-format "Unrelated header")
      (dolist (say '(nil t))
        (let* ((helm-M-x-map (copy-keymap helm-M-x-map))
               (extended-command-history '("emacsvox-test--helm-river"))
               (emacsvox-speak-messages t)
               (unread-command-events (append (kbd "<f9>") '(7 7)))
               ran)
          (define-key helm-M-x-map (kbd "<f9>")
                      (lambda ()
                        (interactive)
                        (helm-check-minibuffer-input)
                        (when (equal "emacsvox-test--helm-river" (helm-get-selection))
                          (push ?\r unread-command-events))))
          (cl-letf (((symbol-function 'emacsvox-test--helm-river)
                     (lambda ()
                       (interactive)
                       (setq ran t)
                       (when say (message "Rivers flowing")))))
            (let ((wire (car (emacsvox-test--command-output 'helm-M-x))))
              (should ran)
              (should-not (string-search "Unrelated header" wire))
              (should (eq say (and (string-search "Rivers flowing" wire) t))))))))))

(ert-deftest emacsvox-helm-graphical-help-leaves-the-prompt-and-lines-readable ()
  "A repeated Help hint must not replace the line or disable the next message."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (dolist (enabled '(t nil))
      (let* ((helm-help-default-prompt "Garden keys")
             (reader (symbol-function 'read-key))
             (source (cons '(help-message . "* Fruit notes\nBlue plum\nRed apple")
                           (emacsvox-test--helm-source "Fruit" '("Pear" "Apple"))))
             (emacsvox-test--helm-accepted nil)
             (helm-minibuffer-set-up-hook
              (cons (lambda () (setq-local emacsvox-speak-messages enabled))
                    helm-minibuffer-set-up-hook))
             (helm-exit-minibuffer-hook
              (cons (lambda () (message "Leaving the garden")) helm-exit-minibuffer-hook)))
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (setq-local emacsvox-speak-messages enabled)
          (cl-letf (((default-value 'emacsvox-speak-messages) enabled)
                    ((symbol-function 'read-key)
                     (lambda (&rest args)
                       (prog1 (apply reader args)
                         ;; The next arrow arrives after the prompt and idle delivery.
                         (when (equal (car args) helm-help-default-prompt)
                           (emacsvox-aural-flush-pending-deliveries tts-speaker-process))))))
            (let* ((out (emacsvox-test--helm-run (list source) "C-h m C-n C-n q C-n RET"))
                   (wire (car out)))
              (should (equal emacsvox-test--helm-accepted "Apple"))
              (should (string-search "Blue plum" wire))
              (should (= 2 (length (split-string wire "Fruit notes"))))
              (should (< (string-search "Fruit notes" wire) (string-search "Blue plum" wire)))
              (when enabled
                (should (< (string-search "Fruit notes" wire)
                           (string-search "Garden keys" wire)
                           (string-search "Blue plum" wire))))
              (should (= 1 (cl-count-if
                            (lambda (plan)
                              (let ((context (emacsvox-aural-concrete-plan-context plan)))
                                (and (eq (plist-get context :module) 'helm)
                                     (eq (plist-get context :occasion) 'inspection)
                                     (cl-find 'open-object
                                              (emacsvox-aural-concrete-plan-before plan)
                                              :key #'emacsvox-aural-concrete-action-cue))))
                            (cadr out))))
              (should (string-search "Red apple" wire))
              (should (= (length (split-string wire "Garden keys")) (if enabled 2 1)))
              (should (eq enabled (and (string-search "Leaving the garden" (nth 3 out)) t))))))))))

(defun emacsvox-test--helm-candidates (output)
  "Get delivered candidate plans from command OUTPUT."
  (seq-filter
   (lambda (plan)
     (eq (plist-get (emacsvox-aural-concrete-plan-facts plan) :role) 'candidate))
   (nth 1 output)))

(defun emacsvox-test--helm-flush ()
  "Wait for the speech you would hear before pressing another key."
  (interactive)
  (emacsvox-aural-flush-pending-deliveries tts-speaker-process))

(defun emacsvox-test--helm-filter ()
  "Run the same update as an idle pause after editing the Helm pattern."
  (interactive)
  (helm-check-minibuffer-input)
  (emacsvox-test--helm-flush))

(ert-deftest emacsvox-helm-graphical-empty-results-and-refused-actions ()
  "Read an empty result once and repeat it for each deliberate inspection."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (let* ((helm-map (copy-keymap helm-map))
           (source (emacsvox-test--helm-source "Fruit" '("Pear" "Apple")))
           (short (cons '(requires-pattern . 2) source))
           (empty (emacsvox-test--helm-source "None" nil))
           (kill-ring (list "Previous")) (kill-ring-yank-pointer kill-ring) pattern)
      (define-key helm-map (kbd "<f7>")
                  (lambda () (interactive) (setq pattern (minibuffer-contents-no-properties))))
      (define-key helm-map (kbd "<f8>") #'emacsvox-test--helm-flush)
      (define-key helm-map (kbd "<f9>") #'emacsvox-test--helm-filter)
      (pcase-dolist
          (`(,src ,keys ,count)
           `((,short "C-n <f8> z <f9> <up> <f8> z <f9> C-g" 1)
             (,empty "<down> <f8> <prior> <f8> M-> <f8> C-o <f8> C-g" 5)
             (,source "z <f9> M-a <f8> C-SPC <f8> M-m <f8> <f7> DEL <f9> C-n <f8> C-g" 4)
             (,source "z <f9> z <f9> C-n <f8> C-p <f8> C-g" 3)
             (,source "z <f9> C-c C-i <f8> C-u C-c C-i <f8> <f7> DEL <f9> C-n <f8> C-g" 3)
             (,source "z <f9> C-c C-k <f8> C-c C-y <f8> <f7> DEL <f9> C-n <f8> C-g" 3)))
        (ert-info (keys)
          (setq pattern nil)
          (let* ((helm--in-update nil)
                 (emacsvox-test--helm-accepted nil)
                 (out (emacsvox-test--helm-run (list src) keys))
                 (misses (seq-filter
                          (lambda (plan)
                            (memq 'operation-failed
                                  (plist-get (emacsvox-aural-concrete-plan-facts plan)
                                             :events)))
                          (emacsvox-test--helm-candidates out))))
            (should (= (1+ count) (length (split-string (car out) "No match"))))
            (should (= count (length misses)))
            (should (equal '("Previous") kill-ring))
            (when (string-search "<f7>" keys)
              (should (equal "z" pattern))
              (should (string-search "Apple" (car out))))))))))

(ert-deftest emacsvox-helm-graphical-mark-names-the-choice-before-the-destination ()
  "Tell the marked display label apart from the selection and the action value."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (let* ((helm-map (copy-keymap helm-map))
           (pear (concat "Pear " (propertize "Oranges" 'secret t)
                         " " (propertize "plum" 'personality 'inaudible)))
           (source (emacsvox-test--helm-source
                    "Fruit" (list (cons pear "Green") "Apple" "Lemon")))
           (emacsvox-test--helm-accepted nil))
      (define-key helm-map (kbd "<f8>") #'emacsvox-test--helm-flush)
      (let* ((out (emacsvox-test--helm-run
                   (list source) "C-SPC C-p <f8> C-SPC RET"))
             (wire (car out))
             (marked (string-search "Marked Pear" wire))
             (next (string-search "Apple" wire marked))
             (return (string-search "Marked Pear" wire next))
             (clear (string-search "Unmarked Pear" wire return))
             (plans (emacsvox-test--helm-candidates out)))
        (should (equal "Apple" emacsvox-test--helm-accepted))
        (should (and marked next return clear (string-search "Apple" wire clear)))
        (should (= 2 (length (split-string wire "/mark-object\\."))))
        (should (= 2 (length (split-string wire "/deselect-object\\."))))
        (should (string-search "1 marked" wire next))
        (should-not (string-match-p "Green\\|plum" wire))
        (emacsvox-test--check-live-only out "Oranges")
        (should (equal (mapcar
                        (lambda (plan)
                          (let ((facts (emacsvox-aural-concrete-plan-facts plan)))
                            (list (plist-get facts :completion-index) (plist-get facts :states))))
                        plans)
                       '((0 (selected)) (0 (marked)) (1 (selected))
                         (0 (selected marked)) (0 nil) (1 (selected)))))))))

(ert-deftest emacsvox-helm-graphical-mark-counts-follow-actual-changes ()
  "Handle counted toggles, a repeated mark, a final row and filtered marks."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (let* ((helm-map (copy-keymap helm-map))
           (source (emacsvox-test--helm-source "Fruit" '("Pear" "Apple" "Lemon"))))
      (define-key helm-map (kbd "<f8>") #'emacsvox-test--helm-flush)
      (define-key helm-map (kbd "<f9>") #'emacsvox-test--helm-filter)
      (pcase-dolist
          (`(,keys ,expected ,cues)
           '(("M-a M-a M-m C-g" ("3 marked" "3 marked" "0 marked")
              ("mark-object" "deselect-object"))
             ("C-n C-n C-SPC <f8> C-g" ("Marked Lemon" "3 of 3" "1 marked") ("mark-object"))
             ("C-n M-SPC <f8> C-g" ("Marked Apple" "Pear" "1 of 3") ("mark-object"))
             ("C-SPC C-p C-2 C-SPC <f8> C-g" ("1 marked" "1 unmarked" "Lemon" "1 marked")
              ("mark-object" "modified-object"))
             ("C-SPC z <f9> M-m <f8> C-g" ("Marked Pear" "No match" "0 marked")
              ("mark-object" "deselect-object"))))
        (ert-info (keys)
          (let* ((helm--in-update nil)
                 (wire (car (emacsvox-test--helm-run (list source) keys)))
                 (start 0) played)
            (dolist (item expected)
              (setq start (string-search item wire start))
              (should start)
              (cl-incf start (length item)))
            (setq start 0)
            (while (string-match "/\\(mark-object\\|deselect-object\\|modified-object\\)\\." wire start)
              (push (match-string 1 wire) played)
              (setq start (match-end 0)))
            (should (equal (nreverse played) cues))))))))

(ert-deftest emacsvox-helm-graphical-waits-for-first-result-or-completion ()
  "Follow real process output without repeating a row as the list grows."
  (skip-unless (and (display-graphic-p) (executable-find "cat")))
  (save-window-excursion
    (dolist (rows '(("Apples" "Pear") nil))
      (let* ((helm-map (copy-keymap helm-map)) (helm--in-update nil)
             (emacsvox-test--helm-accepted nil)
             ;; The speech capture intercepts writes to the speaker.
             (send (symbol-function 'process-send-string))
             worker finished
             (source
              `((name . ,(propertize "Harvest" 'secret t))
                (header-name . ,(lambda (name)
                                 (concat (substring-no-properties name) " list")))
                (candidates-process .
                 ,(lambda (&rest _)
                    (setq worker
                          (make-process :name "Helm fruit" :command '("cat")
                                        :connection-type 'pipe :noquery t
                                        :sentinel (lambda (p _)
                                                    (when (eq (process-status p) 'exit)
                                                      (setq finished t)))))))
                (action . (("Take" . identity))))))
        (define-key helm-map (kbd "<f8>")
                    (lambda ()
                      (interactive)
                      (dolist (word rows)
                        (funcall send worker (concat word "\n"))
                        (accept-process-output worker 1)
                        (emacsvox-test--helm-flush))
                      (process-send-eof worker)
                      (with-timeout (3 (error "Helm search did not finish"))
                        (while (not finished) (accept-process-output nil 0.05)))
                      (emacsvox-test--helm-flush)))
        (unwind-protect
            (let* ((sources (list source (emacsvox-test--helm-source "Other" nil)))
                   (out (emacsvox-test--helm-run sources (if rows "<f8> RET" "<f8> C-g")))
                   (wire (car out)))
              (should finished)
              (if rows
                  (progn
                    (emacsvox-test--check-live-only out "Harvest")
                    (should (= 2 (length (split-string wire "Harvest"))))
                    (should (equal "Apples" emacsvox-test--helm-accepted))
                    (should (= 2 (length (split-string wire "Apples"))))
                    (should-not (string-match-p "No match\\|Pear" wire)))
                (should (= 2 (length (split-string wire "No match"))))))
          (when (and worker (process-live-p worker)) (delete-process worker)))))))

(ert-deftest emacsvox-helm-graphical-source-follows-the-selection ()
  "Use the visible heading once per source and count across the list."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (let* ((helm-map (copy-keymap helm-map))
           (first (emacsvox-test--helm-source "Orchard" '("Apple" "Pear")))
           (second (cons '(header-name . emacsvox-test--helm-recipe-title)
                         (emacsvox-test--helm-source "Cookbook" '("Pear" "Plum"))))
           (emacsvox-test--helm-accepted nil) calls)
      (define-key helm-map (kbd "<f8>") #'emacsvox-test--helm-flush)
      (cl-letf (((symbol-function 'emacsvox-test--helm-recipe-title)
                 (lambda (_name)
                   (push 'header calls)
                   (propertize "Recipes" 'secret t))))
        (let* ((out (emacsvox-test--helm-run
                     (list first second)
                     "<f8> C-n <f8> C-o <f8> C-n <f8> C-o <f8> RET"))
               (wire (car out)) (start 0))
          (should (= 1 (length calls)))
          (should (equal "Apple" emacsvox-test--helm-accepted))
          (emacsvox-test--check-live-only out "Recipes")
          (should-not (string-search "Cookbook" wire))
          (should (= 3 (length (split-string wire "Orchard"))))
          (should (= 2 (length (split-string wire "Recipes"))))
          (dolist (word '("Orchard" "Apple" "1 of 4" "Pear" "2 of 4"
                          "Recipes" "Pear" "3 of 4" "Plum" "4 of 4"
                          "Orchard" "Apple" "1 of 4"))
            (setq start (string-search word wire start))
            (should start)
            (cl-incf start (length word)))))
      (let ((wire (car (emacsvox-test--helm-run (list first) "<f8> RET"))))
        (should (string-search "Apple" wire))
        (should-not (string-search "Orchard" wire))))))

(ert-deftest emacsvox-helm-graphical-position-follows-the-selected-label ()
  "Check the actual action, queued words and identity across sources."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (let* ((fruit (emacsvox-test--helm-source "Fruit" '("Pear" "Apple" "Plum")))
           (recipes (emacsvox-test--helm-source "Recipes" '(("Blue\nPie" . "Oranges")
                                                           "Petite\nTart") t))
           (one (emacsvox-test--helm-source "Garden" '("Lemon")))
           (emacsvox-test--helm-accepted nil))
      (pcase-dolist
          (`(,sources ,keys ,label ,action ,position ,index)
           `(((,one) "RET" "Lemon" "Lemon" "1 of 1" 0)
             ((,fruit) "C-n RET" "Apple" "Apple" "2 of 3" 1)
             ((,recipes) "C-n RET" "Tart" "Petite\nTart" "2 of 2" 1)
             ((,fruit ,recipes) "C-o RET" "Pie" "Oranges" "4 of 5" 3)))
        (ert-info ((format "Find %s with %s" label keys))
          (let* (;; Wait for the last preview as you would when inspecting
                 ;; a choice before pressing Return.
                 (helm-move-selection-after-hook
                  (append helm-move-selection-after-hook
                          (list (lambda ()
                                  (emacsvox-aural-flush-pending-deliveries
                                   tts-speaker-process)))))
                 (out (emacsvox-test--helm-run sources keys))
                 (wire (car out))
                 (plan (car (last (emacsvox-test--helm-candidates out)))))
            (should (equal action emacsvox-test--helm-accepted))
            (should (string-search label wire))
            (should (string-search position wire (string-search label wire)))
            (dolist (part out)
              (should-not (string-search "Oranges" (format "%S" part))))
            (should plan)
            (let ((facts (emacsvox-aural-concrete-plan-facts plan))
                  (context (emacsvox-aural-concrete-plan-context plan)))
              (should (eq (plist-get context :module) 'helm))
              (should (eq (plist-get context :occasion) 'navigation))
              (should (memq 'focus-entered (plist-get facts :events)))
              (should (memq 'selected (plist-get facts :states)))
              (should (equal (plist-get facts :completion-index) index))
              (should (equal (emacsvox-aural-concrete-plan-object-id plan)
                             (list 'helm-candidate index))))))))))

(ert-deftest emacsvox-helm-graphical-preselection-is-the-opening-choice ()
  "Return accepts Plum directly.  The first unselected row should stay quiet."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (let* ((emacsvox-test--helm-accepted nil)
           (emacsvox-test--helm-preselect "Plum")
           (source (emacsvox-test--helm-source "Fruit" '("Pear" "Apple" "Plum")))
           (out (emacsvox-test--helm-run (list source) "RET"))
           (wire (car out)))
      (should (equal emacsvox-test--helm-accepted "Plum"))
      (should-not (string-search "Pear" wire))
      (should (string-search "Choose fruit" wire))
      (should (string-search "Plum" wire (string-search "Choose fruit" wire)))
      (should (string-search "3 of 3" wire))
      (should (length= (emacsvox-test--helm-candidates out) 1)))))

(ert-deftest emacsvox-helm-graphical-refresh-keeps-the-choice ()
  "Do not read a temporary heading or the first result while refreshing."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (let* ((emacsvox-test--helm-accepted nil)
           (emacsvox-test--helm-preselect "Plum")
           (source (emacsvox-test--helm-source "Orchard" '("Pear" "Apple" "Plum")))
           (helm-minibuffer-set-up-hook
            (cons (lambda ()
                    (add-hook 'post-command-hook
                              (lambda ()
                                (emacsvox-aural-flush-pending-deliveries tts-speaker-process))
                              99 t))
                  helm-minibuffer-set-up-hook))
           (out (emacsvox-test--helm-run (list source) "C-c C-u RET"))
           (wire (car out)))
      (should (equal emacsvox-test--helm-accepted "Plum"))
      (should-not (string-search "Pear" wire))
      (should-not (string-search "Orchard" wire))
      (should (= 3 (length (split-string wire "Plum"))))
      (should (equal (mapcar #'emacsvox-aural-concrete-plan-object-id
                             (emacsvox-test--helm-candidates out))
                     '((helm-candidate 2) (helm-candidate 2)))))))

(ert-deftest emacsvox-helm-graphical-counted-step-reads-the-result ()
  "A backend sending movement immediately should receive one destination."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (let* ((emacsvox-test--helm-accepted nil)
           (source (emacsvox-test--helm-source "Orchard" '("Pear" "Apple" "Plum")))
           (helm-minibuffer-set-up-hook
            (cons (lambda ()
                    (with-current-buffer helm-buffer (setq-local tts-stop-immediately nil)))
                  helm-minibuffer-set-up-hook))
           (out (emacsvox-test--helm-run (list source) "C-u 2 C-n RET"))
           (wire (car out)))
      (should (equal emacsvox-test--helm-accepted "Plum"))
      (should-not (string-search "Apple" wire))
      (should (string-search "Plum" wire))
      (should (equal (mapcar #'emacsvox-aural-concrete-plan-object-id
                             (emacsvox-test--helm-candidates out))
                     '((helm-candidate 0) (helm-candidate 2)))))))

(ert-deftest emacsvox-helm-graphical-edit-uses-the-actual-range ()
  "Read inserted values once, preserve the mark and apply the paste limit."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (rename-buffer "Orchard draft" t)
      (let ((src (emacsvox-test--helm-source
                  "Fruit" '(("Pear" . "Green") ("Kiwi" . "Brown")))))
        (pcase-dolist
            (`(,keys ,size ,text ,answer)
             '(("C-SPC C-c C-i" 6 "Green" "Green")
               ("M-a C-c C-i" 11 "Green\nBrown" "Pasted 11 characters")
               ("M-a C-c C-i" 12 "Green\nBrown" "Green Brown")))
          (erase-buffer)
          (insert "Before. After.")
          (goto-char 9)
          (set-marker (mark-marker) 3)
          (let* ((ems--large-text-size size)
                 (wire (car (emacsvox-test--helm-run (list src) keys))))
            (should (= (point) (+ 9 (length text))))
            (should (= (mark t) 3))
            (should (equal (buffer-string) (concat "Before. " text "After.")))
            (should (= 2 (length (split-string wire "/yank-object\\."))))
            (should (= 2 (length (split-string wire answer))))
            (when (= size 11) (should-not (string-search "Green" wire)))
            (should-not (string-match-p "Before\\|After\\|Orchard draft" wire))))))))

(ert-deftest emacsvox-helm-graphical-edit-distinguishes-input-and-copy ()
  "Read a filtered copy or its refusal.  The input can still change."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (rename-buffer "Orchard draft" t)
      (let* ((helm-map (copy-keymap helm-map))
             (src (emacsvox-test--helm-source "Fruit" '(("Pear" . "Green"))))
             (helm-kill-real-or-display-selection 'real)
             pattern)
        (define-key helm-map (kbd "<f8>")
                    (lambda ()
                      (interactive)
                      (setq pattern (minibuffer-contents-no-properties))
                      (emacsvox-test--helm-flush)))
        (dolist (keys '("C-c C-k" "C-u C-c C-i" "C-u C-c C-y <f8> C-g"))
          (dolist (decline '(nil t))
            (ert-info ((list keys decline))
              (let* ((kill-ring (list "Previous")) (kill-ring-yank-pointer kill-ring)
                     (kill-transform-function (if decline #'ignore (lambda (_) "Saved")))
                     (input (string-search "C-y" keys))
                     (out (emacsvox-test--helm-run (list src) keys))
                     (wire (car out)))
                (should (equal (car kill-ring) (if decline "Previous" "Saved")))
                (should (= (length (split-string wire "Choose fruit")) 2))
                (should-not (string-match-p "Orchard draft\\|Previous" wire))
                (should (eq decline (and (string-search "Nothing copied" wire) t)))
                (should (eq (and input t) (and (string-search "/yank-object." wire) t)))
                (should (eq (not (or input decline))
                            (and (string-search "/mark-object." wire) t)))
                (should (eq (not (or input decline)) (and (string-search "Saved" wire) t)))
                (when input
                  (should (equal pattern "Green"))
                  (should (string-search "Green" wire))
                  (when decline (should (< (string-search "Green" wire)
                                           (string-search "Nothing copied" wire)))))
                (should (cl-some
                         (lambda (p)
                           (eq (if decline 'copy-declined 'copy)
                               (plist-get (emacsvox-aural-concrete-plan-facts p)
                                          :kill-ring-result)))
                         (cadr out)))))))))))

(ert-deftest emacsvox-helm-graphical-insert-and-copy-preserve-each-choice ()
  "Keep marks on the choices Helm inserts, including a filtered-out one."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (setq-local voice-lock-mode t)
      (let* ((label (concat "Blue " (propertize "Oranges" 'secret t)
                            " " (propertize "plum" 'personality 'inaudible)
                            " " (propertize "pear" 'personality 'voice-animate)))
             (source (emacsvox-test--helm-source "Fruit" (list label '("Kiwi" . "Lemon"))))
             (emacsvox-test--helm-accepted nil)
             ;; Keep the idle update triggered below within this prompt.
             ;; The next test starts before Helm's normal idle reset.
             (helm--in-update nil)
             (helm-map (copy-keymap helm-map))
             (kill-ring nil) (kill-ring-yank-pointer nil)
             (interprogram-cut-function nil) (interprogram-paste-function nil))
        ;; Run Helm's normal idle update between the filter key and the action.
        (define-key helm-map (kbd "<f9>")
                    (lambda () (interactive) (helm-check-minibuffer-input)))
        (pcase-dolist
            (`(,keys ,expected ,copy)
             `(("C-c C-i" ,label nil)
               ("C-u C-c C-i" ,label t)
               ("M-a C-c C-i" ,(concat label "\nLemon") nil)
               ("C-SPC C-SPC C-u C-c C-i" ,(concat label "\nLemon") t)
               ("C-SPC K <f9> C-c C-i" ,label nil)))
          (ert-info (keys)
            (erase-buffer)
            (setq kill-ring (list "Previous") kill-ring-yank-pointer kill-ring)
            (let ((out (emacsvox-test--helm-run (list source) keys)))
              (when copy
                (should (zerop (buffer-size)))
                (should (equal expected (car kill-ring)))
                (let ((paste (emacsvox-test--command-output 'yank)))
                  (emacsvox-test--check-live-only paste "Oranges")))
              (should (equal expected (buffer-string)))
              (should (eq (get-text-property (length label) 'personality) 'voice-animate))
              (goto-char (point-min))
              (let ((review (emacsvox-test--command-output 'emacsvox-speak-line)))
                (should (string-search "Blue" (car review)))
                (should (string-search "Oranges" (car review)))
                (should-not (string-search "plum" (car review)))
                (dolist (part (append (cdr out) (cdr review)))
                  (should-not (string-search "Oranges" (format "%S" part))))))))))))

(provide 'emacsvox-helm-tests)
;;; emacsvox-helm-tests.el ends here

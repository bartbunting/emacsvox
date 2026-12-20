;;; emacsvox-helm-tests.el --- Helm advice tests -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'package)
(package-initialize)
(require 'helm-core)
(require 'helm-mode)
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
         (helm-google-suggest nil)
         (helm-recenter-top-bottom-other-window (&optional arg))
         (helm-yank-selection (arg))
         (helm-insert-or-copy (&optional arg))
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
              (dolist (part out)
                (should-not (string-search "Oranges" (format "%S" part)))))
            (let ((out (emacsvox-test--command-output 'yank)))
              (should (equal expected (buffer-string)))
              (dolist (review (list out (emacsvox-test--command-output 'emacsvox-speak-line)))
                (should (string-search (if (eq expected label) "hidden password" expected)
                                       (car review)))
                (should-not (string-search "plum" (car review)))
                (dolist (part review)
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
                        (should (eq target (window-buffer)))
                      (should (string-prefix-p "Report Oranges.md" (car kill-ring)))
                      (with-temp-buffer
                        (switch-to-buffer (current-buffer))
                        (let ((paste (emacsvox-test--command-output 'yank)))
                          (should (string-search "Report hidden password.md" (car paste)))
                          (should-not (string-search "Oranges" (car paste))))))
                    (if private
                        (progn
                          (should (string-search "Report hidden password.md" (car out)))
                          (dolist (text (cons (car out) (cddr out)))
                            (should-not (string-search "Oranges" text))))
                      (should (string-search "Report Oranges.md" (car out))))))))))))))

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
              (should (string-search "Red apple" wire))
              (should (= (length (split-string wire "Garden keys")) (if enabled 2 1)))
              (should (eq enabled (and (string-search "Leaving the garden" (nth 3 out)) t))))))))))

(defun emacsvox-test--helm-candidates (output)
  "Get delivered candidate plans from command OUTPUT."
  (seq-filter
   (lambda (plan)
     (eq (plist-get (emacsvox-aural-concrete-plan-facts plan) :role) 'candidate))
   (nth 1 output)))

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
                  (should-not (string-search "Oranges" (car paste)))))
              (should (equal expected (buffer-string)))
              (should (eq (get-text-property (length label) 'personality) 'voice-animate))
              (goto-char (point-min))
              (let ((review (emacsvox-test--command-output 'emacsvox-speak-line)))
                (should (string-search "Blue" (car review)))
                (should (string-search "hidden password" (car review)))
                (should-not (string-search "plum" (car review)))
                (dolist (part (append out review))
                  (should-not (string-search "Oranges" (format "%S" part))))))))))))

(provide 'emacsvox-helm-tests)
;;; emacsvox-helm-tests.el ends here

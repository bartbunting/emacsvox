;;; emacsvox-helm-tests.el --- Helm advice tests -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'package)
(package-initialize)
(require 'helm-core)
(require 'helm-mode)
(require 'helm-net)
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
         (helm-google-suggest nil)
         (helm-recenter-top-bottom-other-window (&optional arg))
         (helm-yank-selection (arg))))
    (pcase-let ((`(,target ,arguments) entry))
      (should (equal (help-function-arglist target t) arguments)))))

(ert-deftest emacsvox-helm-advice-is-directly-registered ()
  "Helm advice uses native advice directly."
  (dolist (entry emacsvox-helm--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-helm-yank-feedback-is-target-aware ()
  "Only interactive Helm yanking announces the result."
  (let ((ems--interactive-fn-name 'helm-yank-selection)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push icon events)))
              ((symbol-function 'emacsvox-speak-line)
               (lambda () (push 'line events))))
      (emacsvox--advice-helm-mode-after)
      (emacsvox--advice-helm-yank-selection-after))
    (should (equal (nreverse events) '(yank-object line)))))

(defvar emacsvox-test--helm-sources nil)
(defvar emacsvox-test--helm-accepted nil)

(defun emacsvox-test--helm ()
  "Use a normal Helm prompt and return the chosen value."
  (interactive)
  (setq emacsvox-test--helm-accepted
        (helm :sources emacsvox-test--helm-sources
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

(provide 'emacsvox-helm-tests)
;;; emacsvox-helm-tests.el ends here

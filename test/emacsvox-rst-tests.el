;;; emacsvox-rst-tests.el --- RST advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated RST advice.

;;; Code:

(require 'ert)
(require 'rst)

(let ((module
       (expand-file-name
        "../lisp/integrations/emacsvox-rst.el"
        (file-name-directory (or load-file-name buffer-file-name)))))
  ;; Exercise source even when a compiled integration module exists.
  (load module nil nil))

(defconst emacsvox-test--rst-after-targets
  '(rst-shift-region
    rst-goto-section
    rst-toc-follow-link
    rst-toc-mode-follow-link-kill
    rst-toc-mode-return
    rst-toc-mode-return-kill
    rst-forward-indented-block
    rst-adjust
    rst-adjust-section-title
    rst-display-adornments-hierarchy
    rst-toc
    rst-toc-mode-goto-section
    rst-toc-quit-window
    rst-force-fill-paragraph
    rst-mark-section
    rst-insert-list
    rst-insert-list-new-item
    rst-toc-insert
    rst-join-paragraph
    rst-line-block-region
    rst-straighten-adornments
    rst-straighten-bullets-region)
  "Current Emacs 31 RST targets using direct after advice.")

(ert-deftest emacsvox-rst-advice-is-directly-registered ()
  "RST advice is attached directly to current Emacs 31 targets."
  (dolist (target emacsvox-test--rst-after-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (should (fboundp target))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-rst-obsolete-target-remains-absent ()
  "Loading RST support does not recreate removed commands."
  (should-not (fboundp 'rst-promote-region))
  (should-not (fboundp 'emacsvox--advice-rst-promote-region-after)))

(ert-deftest emacsvox-rst-movement-feedback-is-target-aware ()
  "Only the matching RST movement target produces feedback."
  (let ((ems--interactive-fn-name 'rst-shift-region)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'emacsvox-speak-line)
               (lambda (&rest _) (push 'line events))))
      (should (= 2 (emacsvox-rst--section #'identity 2)))
      (emacsvox--advice-rst-shift-region-after))
    (should
     (equal
      (nreverse events)
      '((icon large-movement) line)))))

(ert-deftest emacsvox-rst-task-and-list-feedback-is-target-aware ()
  "A programmatic list operation leaves the interactive task in charge."
  (let ((ems--interactive-fn-name 'rst-adjust) events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push icon events)))
              ((symbol-function 'emacsvox-speak-line)
               (lambda (&rest _) (push 'line events))))
      (should (equal '(2 4 t) (emacsvox-rst--list #'list 2 4 t)))
      (emacsvox--advice-rst-adjust-after))
    (should (equal (nreverse events) '(task-done line)))))

(ert-deftest emacsvox-rst-toc-and-mark-feedback-is-target-aware ()
  "RST TOC and mark commands retain their distinct spoken context."
  (let ((ems--interactive-fn-name 'rst-toc)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'emacsvox-speak-mode-line)
               (lambda () (push 'mode-line events)))
              ((symbol-function 'emacsvox-speak-line)
               (lambda (&rest _) (push 'line events))))
      (emacsvox--advice-rst-mark-section-after)
      (emacsvox--advice-rst-toc-after))
    (should
     (equal
      (nreverse events)
      '((icon open-object) mode-line)))))

(ert-deftest emacsvox-rst-section-reports-the-heading-or-the-edge ()
  "Observe RST's point even at the first title or after the last title."
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (rst-mode)
      (setq-local voice-lock-mode t emacsvox-speak-messages nil)
      (insert "Orchard\n=======\n\nPick apples\n\nMarket " (propertize "Pearl" 'secret t)
              " and " (propertize "Mango" 'personality 'inaudible)
              "\n----------------------\n\nPick pears.\n")
      (goto-char (point-min))
      (forward-line 1)
      (pcase-dolist
          (`(,cmd ,arg ,line ,words ,success)
           '((rst-backward-section nil 1 "No previous heading" nil)
             (rst-forward-section -1 1 "No previous heading" nil)
             (rst-forward-section 0 1 "Orchard" nil)
             (rst-backward-section -1 6 "Market" t)
             (rst-forward-section nil 10 "No next heading" nil)
             (rst-forward-section nil 10 "No next heading" nil)
             (rst-backward-section nil 6 "Market" t)
             (rst-backward-section nil 1 "Orchard" t)))
        (let* ((out (emacsvox-test--command-output cmd arg))
               (wire (car out)))
          (should (= line (line-number-at-pos)))
          (should (string-match-p words wire))
          (should (= (if success 1 0) (1- (length (split-string wire "/section\\.")))))
          (when (= line 6)
            (should (string-search "hidden password" wire))
            (should-not (string-search "Mango" wire))
            (dolist (part (list wire (nth 2 out) (nth 3 out)))
              (should-not (string-search "Pearl" part)))))))))

(ert-deftest emacsvox-rst-list-conversion-reports-edits-only ()
  "Count a changed list once, even when RST rewrites several items."
  (require 'emacsvox-test-speech)
  (pcase-dolist
      (`(,key ,input ,expected ,response)
       '(("C-b" "A\n\nB" "* A\n\n* B" "Bulleted list")
         ("C-e" "A\n\nB" "1. A\n\n2. B" "Numbered list")
         ("C-c" "- A\n\n- B" "1. A\n\n2. B" "Numbered list")
         ("C-c" "1. A\n\n2. B" "1. A\n\n2. B" "List unchanged")
         ("C-c" "A\n\nB" "A\n\nB" "List unchanged")))
    (with-temp-buffer
      (rst-mode)
      (setq-local emacsvox-speak-messages nil)
      (let ((rst-preferred-bullets '(?*)))
        (insert input)
        (goto-char 1)
        (push-mark (point-max) t t)
        (let* ((cmd (key-binding (kbd (concat "C-c C-l " key))))
               (wire (car (emacsvox-test--command-output cmd))))
          (should (equal expected (buffer-string)))
          (should (string-match-p response wire))
          (should (= (if (equal input expected) 0 1)
                     (1- (length (split-string wire "/item\\."))))))))))

(ert-deftest emacsvox-rst-graphical-contents-jump-and-return ()
  "Read the link destination or the buffer restored by the two quit keys."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (rename-buffer "Orchard Guide" t)
      (rst-mode)
      (setq-local voice-lock-mode t emacsvox-speak-messages nil)
      (let ((source (current-buffer))
            (rst-toc-buffer-name (generate-new-buffer-name "*Test Contents*")))
        (insert "Orchard\n=======\n\nPick apples\n\nMarket "
                (propertize "Pearl" 'secret t) "\n------------\n\nPick pears.\n")
        (unwind-protect
            (dolist (key '("RET" "f" rst-toc-follow-link "q" "z"))
              (goto-char (point-min))
              (forward-line 3)
              (setq-local header-line-format (and (equal key "q") "Fruit Notes"))
              (let ((origin (point))
                    (quit (member key '("q" "z"))))
                (emacsvox-test--command-output 'rst-toc)
                (should (derived-mode-p 'rst-toc-mode))
                (goto-char (point-min))
                (search-forward "Market")
                (let* ((command (if (symbolp key) key (key-binding (kbd key))))
                       (out (emacsvox-test--command-output command))
                       (wire (car out))
                       (cue (if quit "/close-object\\." "/large-movement\\.")))
                  (should (eq source (current-buffer)))
                  (should (eq source (window-buffer)))
                  (should (= 1 (1- (length (split-string wire cue)))))
                  (if quit
                      (progn
                        (should (= origin (point)))
                        (should (= 1 (1- (length (split-string wire "Orchard Guide")))))
                        (should-not (string-match-p "line [0-9]" wire))
                        (when header-line-format (should (string-search "Fruit Notes" wire))))
                    (should (looking-at "Market"))
                    (should (= 1 (1- (length (split-string wire "Market")))))
                    (should (string-search "hidden password" wire))
                    (dolist (part (list wire (nth 2 out) (nth 3 out)))
                      (should-not (string-search "Pearl" part)))))))
          (when (get-buffer rst-toc-buffer-name)
            (kill-buffer rst-toc-buffer-name)))))))

(ert-deftest emacsvox-rst-contents-follow-their-own-headings ()
  "Keep each title readable with its own masks, voices and working link."
  (require 'emacsvox-test-speech)
  (dolist (command '(rst-toc rst-toc-insert))
    (dolist (overlay '(nil t))
      (save-window-excursion
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (rst-mode)
          (setq-local voice-lock-mode t)
          (let ((source (current-buffer))
                (title "Market Pearl and Mango\n----------------------\n")
                (rst-toc-buffer-name (generate-new-buffer-name "*Test Contents*")))
            (unwind-protect
                (progn
                  (insert "Orchard\n=======\n\n\n\n" title "\nApples\n\n" title)
                  (goto-char (point-min))
                  (search-forward "Pearl")
                  (overlay-put (make-overlay (- (point) 5) (point)) 'invisible t)
                  (search-forward "Market")
                  (put-text-property (- (point) 6) (point) 'personality 'voice-animate)
                  (search-forward "Pearl")
                  (if overlay
                      (overlay-put (make-overlay (- (point) 5) (point)) 'secret t)
                    (put-text-property (- (point) 5) (point) 'secret t))
                  (search-forward "Mango")
                  (put-text-property (- (point) 5) (point) 'personality 'inaudible)
                  (goto-char (point-min))
                  (forward-line 3)
                  (let ((entry (emacsvox-test--command-output command)))
                    (setq-local voice-lock-mode t)
                    (goto-char (point-min))
                    (search-forward "Market Pearl and Mango")
                    (let ((out (emacsvox-test--command-output #'emacsvox-speak-line)))
                      (should (string-search "Pearl" (car out))))
                    (search-forward "Market Pearl and Mango")
                    (let* ((target (rst-toc-get-link (current-buffer) (1- (point))))
                           (review (emacsvox-test--command-output #'emacsvox-speak-line))
                           (record (car (read (nth 2 review))))
                           (runs (emacsvox-aural-presentation-record-runs record))
                           (plan (car (should (cl-find "Market" runs :key #'cadr :test #'equal)))))
                      (should (eq source (marker-buffer target)))
                      (should (= (marker-position target)
                                 (with-current-buffer source (- (point-max) (length title)))))
                      (should (eq 'animate (emacsvox-aural-concrete-content-voice-request
                                            (emacsvox-aural-concrete-plan-content plan))))
                      (dolist (out (if (eq command 'rst-toc) (list review) (list entry review)))
                        (should (string-search "Market" (car out)))
                        (should (string-search "hidden password" (car out)))
                        (should-not (string-search "Mango" (car out)))
                        (dolist (part (list (car out) (nth 2 out) (nth 3 out)))
                          (should-not (string-search "Pearl" part)))))))
              (when (get-buffer rst-toc-buffer-name)
                (kill-buffer rst-toc-buffer-name)))))))))

(ert-deftest emacsvox-rst-compile-reports-the-converter-outcome ()
  "Neither a direct launch nor reading a command line means success."
  (skip-unless (and (display-graphic-p) (executable-find "sh")))
  (require 'emacsvox-test-speech)
  (require 'emacsvox-compile)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (rst-mode)
      (let* ((default-directory temporary-file-directory)
             (buffer-file-name (expand-file-name "test.rst"))
             (shell-file-name (executable-find "sh"))
             (compilation-buffer-name-function
              (lambda (_) (generate-new-buffer-name "*Test reST*")))
             (compilation-read-command nil)
             (compilation-save-buffers-predicate #'ignore)
             (compilation-last-buffer nil)
             (next-error-last-buffer nil)
             (old-directory (default-value 'compilation-directory))
             (rst-compile-primary-toolset 'html)
             (rst-compile-secondary-toolset 'xml)
             (rst-compile-toolsets '((html "sh -c 'exit 3'" ".html" nil)
                                     (xml "sh -c 'exit 0'" ".xml" nil))))
        (insert "Original line")
        (set-buffer-modified-p nil)
        (unwind-protect
            (dolist (command '(rst-compile rst-compile-alt-toolset))
              (let* ((unread-command-events (and (eq command 'rst-compile-alt-toolset) '(13)))
                     (out (emacsvox-test--command-output
                           (lambda ()
                             (interactive)
                             (let* ((buffer (call-interactively command))
                                    (proc (get-buffer-process buffer)))
                               (unwind-protect
                                   (with-timeout (5 (ert-fail "Conversion timed out"))
                                     (while (and proc (memq proc compilation-in-progress))
                                       (accept-process-output nil 0.05)))
                                 (kill-buffer buffer))))))
                     (success (eq command 'rst-compile-alt-toolset))
                     (wire (car out)))
                (should-not (string-search "Original line" wire))
                (should (eq success (and (string-search "/task-done." wire) t)))
                (should
                 (equal (cl-loop for plan in (cadr out)
                                 when (eq 'compile (plist-get
                                                   (emacsvox-aural-concrete-plan-context plan)
                                                   :module))
                                 append (plist-get (emacsvox-aural-concrete-plan-facts plan)
                                                   :events))
                        (list 'operation-started (if success 'operation-completed
                                                    'operation-failed))))))
          (setq-default compilation-directory old-directory))))))

(ert-deftest emacsvox-rst-preview-checks-conversion-status ()
  "Keep the converter's error and reserve Done for a confirmed result."
  (skip-unless (and (executable-find "sh") (not (get-buffer "*pseudoxml*"))))
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (rst-mode)
      (insert "Original line")
      (let ((shell-file-name (executable-find "sh"))
            (emacsvox-speak-messages t) (inhibit-message nil))
        (unwind-protect
            (dolist (status '(1 0))
              (let* ((rst-compile-toolsets
                      (list (list 'pseudoxml (format "exit %d" status) ".xml" nil)))
                     (out (emacsvox-test--command-output #'rst-compile-pseudo-region)))
                (should-not (string-search "Original line" (car out)))
                (when (and (display-graphic-p) (= status 1))
                  (should (string-search "failed" (car out))))
                (should (eq (zerop status) (and (string-search "/task-done." (car out)) t)))))
          (when (get-buffer "*pseudoxml*")
            (kill-buffer "*pseudoxml*")))))))

(ert-deftest emacsvox-rst-confirm-only-a-found-configuration ()
  "Keep the original path or nil, without speaking the unrelated source line."
  (require 'emacsvox-test-speech)
  (with-temp-buffer
    (rst-mode)
    (insert "Original line")
    (let* ((buffer-file-name (expand-file-name "test.rst" temporary-file-directory))
           (config (expand-file-name "docutils.conf" temporary-file-directory))
           (exists (symbol-function 'file-exists-p)))
      (setq-local emacsvox-speak-messages nil)
      (dolist (file (list nil nil config config))
        (cl-letf (((symbol-function 'file-exists-p)
                   (lambda (name)
                     (if (equal (file-name-nondirectory name) "docutils.conf")
                         (equal file name)
                       (funcall exists name)))))
          (let ((out (emacsvox-test--command-output
                      (lambda ()
                        (interactive)
                        (should (equal file (call-interactively #'rst-compile-find-conf)))))))
            (should-not (string-search "Original line" (car out)))
            (should (string-match-p (if file "docutils" "No configuration file") (car out)))
            (should (eq (and file t) (and (string-search "/task-done." (car out)) t)))))))))

(ert-deftest emacsvox-rst-viewer-launch-is-not-a-successful-conversion ()
  "A PDF or slide process has no reliable information about the viewer."
  (require 'emacsvox-test-speech)
  (skip-unless (executable-find "sh"))
  (with-temp-buffer
    (rst-mode)
    (insert "Original line")
    (let ((rst-pdf-program "sh")
          (rst-compile-toolsets '((pdf "sh" ".pdf" nil) (s5 "sh" ".html" nil)))
          (buffer-file-name (expand-file-name "test.rst" temporary-file-directory))
          (process (make-pipe-process :name "test-rst-preview" :noquery t))
          (launches 0) created)
      (unwind-protect
          (cl-letf (((symbol-function 'start-process-shell-command)
                     (lambda (_name _buffer _command) (cl-incf launches) process))
                    ((symbol-function 'make-temp-file)
                     (let ((make (symbol-function 'make-temp-file)))
                       (lambda (&rest args)
                         (let ((file (apply make args)))
                           (when (equal "rst_el" (car args)) (push file created))
                           file)))))
            (dolist (command '(rst-compile-pdf-preview rst-compile-slides-preview))
              (dolist (messages '(t nil))
                (let* ((emacsvox-speak-messages messages)
                       (out (emacsvox-test--command-output
                             (lambda ()
                               (interactive)
                               (should (eq process (call-interactively command))))))
                       (wire (car out)))
                  (should-not (string-search "Original line" wire))
                  (should-not (string-search "/task-done." wire))
                  (should (= 1 (1- (length (split-string wire "/progress\\.")))))
                  (should (eq messages (and (string-match-p "Preview requested" wire) t))))))
            (should (= 4 launches)))
        (delete-process process)
        (mapc #'delete-file created)))))

(provide 'emacsvox-rst-tests)
;;; emacsvox-rst-tests.el ends here

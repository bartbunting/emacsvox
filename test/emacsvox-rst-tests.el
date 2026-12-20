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
    rst-forward-section
    rst-backward-section
    rst-forward-indented-block
    rst-adjust
    rst-adjust-section-title
    rst-compile-find-conf
    rst-compile-pdf-preview
    rst-compile-pseudo-region
    rst-compile-slides-preview
    rst-display-adornments-hierarchy
    rst-toc
    rst-toc-mode-goto-section
    rst-toc-quit-window
    rst-force-fill-paragraph
    rst-mark-section
    rst-bullet-list-region
    rst-convert-bullets-to-enumeration
    rst-enumerate-region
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
      (emacsvox--advice-rst-forward-section-after)
      (emacsvox--advice-rst-shift-region-after))
    (should
     (equal
      (nreverse events)
      '((icon large-movement) line)))))

(ert-deftest emacsvox-rst-task-and-list-feedback-is-target-aware ()
  "RST task and list operations retain distinct feedback."
  (let ((ems--interactive-fn-name 'rst-adjust)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'emacsvox-speak-line)
               (lambda (&rest _) (push 'line events)))
              ((symbol-function 'message)
               (lambda (format-string &rest arguments)
                 (push
                  (list 'message (apply #'format format-string arguments))
                  events))))
      (emacsvox--advice-rst-bullet-list-region-after)
      (emacsvox--advice-rst-adjust-after))
    (should
     (equal
      (nreverse events)
      '((icon task-done) line)))
    (setq ems--interactive-fn-name 'rst-bullet-list-region
          events nil)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'message)
               (lambda (format-string &rest arguments)
                 (push
                  (list 'message (apply #'format format-string arguments))
                  events))))
      (emacsvox--advice-rst-bullet-list-region-after))
    (should
     (equal
      (nreverse events)
      '((icon item) (message "Bulletized. "))))))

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

(provide 'emacsvox-rst-tests)
;;; emacsvox-rst-tests.el ends here

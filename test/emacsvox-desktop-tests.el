;;; emacsvox-desktop-tests.el --- Desktop advice tests -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'desktop)
(require 'ert)
(require 'emacsvox-test-speech)
(load
 (expand-file-name "../lisp/integrations/emacsvox-desktop.el"
                   (file-name-directory (or load-file-name buffer-file-name)))
 nil nil)

(ert-deftest emacsvox-desktop-advice-is-directly-registered ()
  (dolist
      (entry
       '((desktop-clear :after emacsvox--advice-desktop-clear-after)
         (desktop-save :after emacsvox--advice-desktop-save-after)
         (desktop-lazy-create-buffer
          :around emacsvox--advice-desktop-lazy-create-buffer-around)))
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp target))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-desktop-feedback-is-target-aware ()
  (let ((ems--interactive-fn-name 'desktop-save) events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push icon events)))
              ((symbol-function 'emacsvox-speak-mode-line)
               (lambda () (push 'mode-line events)))
              ((symbol-function 'tts-notify)
               (lambda (text) (push text events))))
      (emacsvox--advice-desktop-clear-after)
      (emacsvox--advice-desktop-save-after))
    (should (equal events '(save-object)))))

(ert-deftest emacsvox-desktop-lazy-buffer-runs-once ()
  (let ((calls 0))
    (should
     (eq 'result
         (emacsvox--advice-desktop-lazy-create-buffer-around
          (lambda (&rest args)
            (setq calls (1+ calls))
            (should (equal args '(one two)))
            'result)
          'one 'two)))
    (should (= calls 1))))

(ert-deftest emacsvox-desktop-preserve-keeps-the-chosen-buffer ()
  "The selected name can contain regular expression syntax."
  (let* ((chosen (generate-new-buffer "Orchard[1]"))
         (other (generate-new-buffer "Orchard1"))
         (desktop-clear-preserve-buffers '("Keep.*"))
         (desktop-restore-frames nil)
         (desktop-globals-to-clear nil)
         (desktop-io-file-version nil)
         (desktop-lazy-timer nil)
         (desktop-buffer-args-list nil)
         (emacsvox-speak-messages nil))
    (unwind-protect
        (save-window-excursion
          (dotimes (_ 2)
            (emacsvox-desktop-preserve (copy-sequence (buffer-name chosen))))
          ;; Limit the real clear to the two disposable buffers.
          (cl-letf (((symbol-function 'buffer-list)
                     (lambda (&optional _frame) (list chosen other))))
            (desktop-clear))
          (should (buffer-live-p chosen))
          (should-not (buffer-live-p other))
          (should (member "Keep.*" desktop-clear-preserve-buffers))
          (should (= 2 (length desktop-clear-preserve-buffers))))
      (dolist (buffer (list chosen other))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest emacsvox-desktop-graphical-preserve-respects-the-buffer-label ()
  "Accept the current buffer and check the read-back and session setting."
  (skip-unless (display-graphic-p))
  (let ((buffer (generate-new-buffer "Red Citrus Pie"))
        (desktop-clear-preserve-buffers nil)
        (emacsvox-speak-messages t)
        (unread-command-events '(13 7 7)))
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer buffer)
          (setq-local header-line-format
                      (concat "Red " (propertize "Citrus" 'secret t) " Pie"))
          (pcase-let ((`(,wire ,plans ,history ,diagnostics)
                       (emacsvox-test--command-output #'emacsvox-desktop-preserve)))
            (should (member (buffer-name) desktop-clear-preserve-buffers))
            (should (string-search "Preserving" wire))
            (should (string-search "Citrus" wire))
            (should (string-search "Pie" wire))
            (dolist (text (list history diagnostics))
              (should-not (string-search "Citrus" text)))
            (let* ((plan (car (last plans)))
                   (facts (emacsvox-aural-concrete-plan-facts plan)))
              (should (eq 'desktop (plist-get (emacsvox-aural-concrete-plan-context plan)
                                             :module)))
              (should (eq 'buffer-entry (plist-get facts :role)))
              (should (memq 'operation-completed (plist-get facts :events))))))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(provide 'emacsvox-desktop-tests)

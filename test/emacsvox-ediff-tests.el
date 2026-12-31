;;; emacsvox-ediff-tests.el --- Ediff advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated Ediff advice.

;;; Code:

(require 'ert)
(require 'emacsvox-test-speech)
(require 'ediff)

(let ((module
       (expand-file-name
        "../lisp/integrations/emacsvox-ediff.el"
        (file-name-directory (or load-file-name buffer-file-name)))))
  ;; Exercise source even when a compiled integration module exists.
  (load module nil nil))

(defconst emacsvox-test--ediff-after-targets
  '(ediff-setup-control-buffer
    ediff-toggle-help
    ediff-status-info
    ediff-scroll-vertically
    ediff-toggle-split
    ediff-recenter
    ediff-previous-meta-item
    ediff-next-meta-item
    ediff-registry-action
    ediff-show-registry
    ediff-toggle-filename-truncation)
  "Current Emacs 31 Ediff targets using direct after advice.")

(ert-deftest emacsvox-ediff-advice-is-directly-registered ()
  "Ediff advice is attached directly to current Emacs 31 targets."
  (dolist (target '(ediff-next-difference ediff-previous-difference
                    ediff-jump-to-difference ediff-jump-to-difference-at-point))
    (should (advice-member-p 'emacsvox target)))
  (dolist (target emacsvox-test--ediff-after-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (should (fboundp target))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-ediff-obsolete-scroll-targets-remain-absent ()
  "Ediff support uses the combined Emacs 31 vertical scroll command."
  (should-not (fboundp 'ediff-scroll-up))
  (should-not (fboundp 'ediff-scroll-down))
  (should-not (fboundp 'emacsvox--advice-ediff-scroll-up-after))
  (should-not (fboundp 'emacsvox--advice-ediff-scroll-down-after)))

(ert-deftest emacsvox-ediff-control-buffer-uses-native-argument ()
  "Control-panel tracking records the argument passed by Emacs."
  (let ((emacsvox-ediff-control-buffer 'old))
    (emacsvox--advice-ediff-setup-control-buffer-after 'new)
    (should (eq emacsvox-ediff-control-buffer 'new))))

(defun emacsvox-test--ediff-session (check)
  "Run CHECK in a graphical Ediff control panel with two differences."
  (unless (and (display-graphic-p) (executable-find ediff-diff-program))
    (ert-skip "Requires graphical Emacs and the configured diff program"))
  (save-window-excursion
    (delete-other-windows)
    (let* ((a (generate-new-buffer "Citrus"))
           (b (generate-new-buffer "Orchard"))
           (tail (mapconcat (lambda (i) (format "Line %d\n" i)) (number-sequence 1 100) ""))
           (ediff-window-setup-function #'ediff-setup-windows-plain)
           (ediff-split-window-function #'split-window-vertically)
           (ediff-auto-refine 'off) (ediff-grab-mouse nil)
           (ediff-session-registry nil) (ediff-registry-buffer nil)
           (ediff-keep-variants t) (emacsvox-ediff-control-buffer nil)
           (ediff-ignore-similar-regions nil)
           (emacsvox-speak-messages t) (inhibit-message nil)
           control)
      (unwind-protect
          (progn
            (dolist (buffer (list a b))
              (with-current-buffer buffer
                (insert "First\n" (if (eq a buffer) "Old Pears" "New Peach")
                        " Fold\nSecond\n" (if (eq a buffer) "Yellow" "Green") "\nLast\n" tail)
                (goto-char 1)
                (re-search-forward "Pears\\|Peach")
                (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)
                (search-forward "Fold")
                (overlay-put (make-overlay (match-beginning 0) (point)) 'invisible t)
                (goto-char 1)
                (emacsvox-speak--remember-name (propertize (buffer-name) 'secret t))
                (set-buffer-modified-p nil)))
            (switch-to-buffer a)
            (let ((tts-quiet t)) (setq control (ediff-buffers a b)))
            (select-window (get-buffer-window control t))
            (should (= 2 ediff-number-of-differences))
            (funcall check))
        (let ((tts-quiet t))
          (when (buffer-live-p control)
            (with-current-buffer control (ediff-really-quit nil)))
          (dolist (buffer (list a b))
            (when (buffer-live-p buffer) (kill-buffer buffer))))))))

(ert-deftest emacsvox-ediff-graphical-navigation ()
  "Finish the first submission before an arrow or function key requests B."
  (emacsvox-test--ediff-session
   (lambda ()
     (let* ((unread-command-events '(down 7))
            (out (emacsvox-test--command-output 'ediff-next-difference))
            (wire (car out)))
       (should (= ediff-current-difference 0))
       (should (equal unread-command-events '(7)))
       (should (< (string-search "/large-movement." wire) (string-search "Pears" wire)
                  (string-search "Press any key" wire) (string-search "Peach" wire)))
       (should-not (string-search "Fold" wire))
       (emacsvox-test--check-live-only out "Pears")
       (emacsvox-test--check-live-only out "Peach"))
     (let* ((unread-command-events '(f6 7))
            (wire (car (emacsvox-test--command-output 'ediff-next-difference))))
       (should (string-search "Yellow" wire))
       (should (string-search "Green" wire))
       (should (= ediff-current-difference 1)))
     (let ((unread-command-events '(7)))
       (should-not (cadr (emacsvox-test--command-output 'ediff-jump-to-difference 2)))
       (should-not (cadr (emacsvox-test--command-output 'ediff-next-difference)))
       (should (= ediff-current-difference ediff-number-of-differences))
       (should (equal unread-command-events '(7)))
       (let ((wire (car (emacsvox-test--command-output 'ediff-previous-difference))))
         (should (string-search "Yellow" wire))
         (should-not (string-search "Green" wire))))
     (let ((unread-command-events '(7)))
       (should-not (cadr (emacsvox-test--command-output 'ediff-jump-to-difference 0)))
       (should (= ediff-current-difference -1))
       (should (equal unread-command-events '(7))))
     (let ((out (emacsvox-test--command-output 'ediff-status-info)))
       (should (string-search "difference number = start" (car out)))
       (emacsvox-test--check-live-only out "Citrus")
       (emacsvox-test--check-live-only out "Orchard")))))

(ert-deftest emacsvox-ediff-scroll-feedback-uses-current-command-event ()
  "Combined vertical scrolling reports the direction selected by Ediff."
  (let ((ems--interactive-fn-name 'ediff-scroll-vertically)
        (last-command-event ?v)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'message)
               (lambda (format-string &rest arguments)
                 (push (apply #'format format-string arguments) events))))
      (emacsvox--advice-ediff-scroll-vertically-after)
      (setq ems--interactive-fn-name 'ediff-scroll-vertically
            last-command-event ?V)
      (emacsvox--advice-ediff-scroll-vertically-after))
    (should
     (equal
      (nreverse events)
      '((icon scroll)
        "Scrolled up buffers A and B"
        (icon scroll)
        "Scrolled down buffers A and B")))))

(provide 'emacsvox-ediff-tests)
;;; emacsvox-ediff-tests.el ends here

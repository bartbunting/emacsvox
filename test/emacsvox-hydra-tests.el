;;; emacsvox-hydra-tests.el --- Hydra advice tests -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'package)
(package-initialize)
(require 'lv)

(load
 (expand-file-name
  "../lisp/integrations/emacsvox-hydra.el"
  (file-name-directory (or load-file-name buffer-file-name)))
 nil nil)

(ert-deftest emacsvox-hydra-current-lv-target-contracts ()
  "LV advice targets have their current package arguments."
  (should
   (equal
    (help-function-arglist 'lv-message t)
    '(format-string &rest args)))
  (should (equal (help-function-arglist 'lv-delete-window t) nil)))

(ert-deftest emacsvox-hydra-advice-is-directly-registered ()
  "Hydra's LV advice uses native advice directly."
  (dolist (entry emacsvox-hydra--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-hydra-hint-protects-repeated-text-and-closes-once ()
  "Read the hint after its cue and keep marks added to unchanged text."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (let ((saved (get-buffer " *LV*")) (source (selected-window))
          (lv-wnd nil) (lv-force-update nil) (lv-use-separator nil)
          (close (lambda () (interactive) (lv-delete-window))))
      (when saved (with-current-buffer saved (rename-buffer " *saved LV*" t)))
      (unwind-protect
          (dolist (lv-use-padding '(nil t))
            (let* ((fruit "Peach")
                   (show (lambda () (interactive) (lv-message "Pears and %s" fruit)))
                   (wire (car (emacsvox-test--command-output show)))
                   (stop (string-search "s\n" wire))
                   (cue (string-search "/help." wire)))
              (should (and stop cue (< stop cue)))
              (should (string-search "Pears and Peach" wire cue))
              (should-not (string-search "s\n" wire cue))
              (should (eq (selected-window) source))
              (with-current-buffer (window-buffer lv-wnd)
                (save-excursion
                  (goto-char (point-min))
                  (search-forward "Pears")
                  (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)))
              (setq fruit (propertize fruit 'secret t))
              (let ((out (emacsvox-test--command-output show)))
                (emacsvox-test--check-live-only out "Peach")
                (emacsvox-test--check-live-only out "Pears"))
              (let ((end (car (emacsvox-test--command-output close))))
                (should (string-search "s\n" end))
                (should (string-search "/delete-object." end))
                (should-not (window-live-p lv-wnd)))
              (should (string-empty-p (car (emacsvox-test--command-output close))))))
        (when (window-live-p lv-wnd) (emacsvox-test--command-output close))
        (when saved (with-current-buffer saved (rename-buffer " *LV*")))))))

(provide 'emacsvox-hydra-tests)
;;; emacsvox-hydra-tests.el ends here

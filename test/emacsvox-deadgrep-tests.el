;;; emacsvox-deadgrep-tests.el --- Deadgrep advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'package)
(package-initialize)
(require 'deadgrep)
(load (expand-file-name "../lisp/integrations/emacsvox-deadgrep.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-deadgrep-advice-is-current-and-direct ()
  "Current Deadgrep targets use native advice directly."
  (should (advice-member-p #'emacsvox--advice-deadgrep-toggle-file-results-around
                           'deadgrep-toggle-file-results))
  (dolist (target emacsvox-deadgrep--advice-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (should (fboundp target))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-deadgrep-movement-is-target-aware ()
  "Only the matching interactive Deadgrep movement command speaks."
  (let ((ems--interactive-fn-name 'deadgrep-forward-match)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push icon events)))
              ((symbol-function 'emacsvox-speak-line)
               (lambda () (push 'line events))))
      (emacsvox--advice-deadgrep-backward-match-after)
      (emacsvox--advice-deadgrep-forward-match-after))
    (should (equal (nreverse events) '(large-movement line)))))

(defun emacsvox-deadgrep-test--heading (output folded)
  "Check the single heading in OUTPUT against FOLDED and return its identity."
  (should (= 1 (length (cadr output))))
  (should (string-search (if folded "/off." "/on.") (car output)))
  (let* ((plan (caadr output))
         (context (emacsvox-aural-concrete-plan-context plan))
         (facts (emacsvox-aural-concrete-plan-facts plan)))
    (should (eq 'deadgrep (plist-get context :module)))
    (should (eq 'state-change (plist-get context :occasion)))
    (should (eq 'heading (plist-get facts :role)))
    (should (memq 'visibility-changed (plist-get facts :events)))
    (should (eq (if folded 'folded 'expanded) (plist-get facts :visibility)))
    (should (eq folded (and (memq 'folded (plist-get facts :states)) t)))
    (should (emacsvox-aural-concrete-plan-object-id plan))))

(ert-deftest emacsvox-deadgrep-tab-follows-the-visible-results ()
  "Exercise Tab with real Deadgrep rows, including a fold with no text property."
  (require 'emacsvox-test-speech)
  (require 'emacsvox-speak)
  (dolist (mode '(normal overlay-only disabled))
    (ert-info ((symbol-name mode))
      (with-temp-buffer
        (deadgrep-mode)
        (when (eq mode 'disabled) (setq-local buffer-invisibility-spec nil))
        (let ((ems--voiceify-overlays (not (eq mode 'overlay-only)))
              (emacsvox-speak-messages nil)
              (command (key-binding (kbd "TAB"))) heading)
          (should (eq command 'deadgrep-toggle-file-results))
          (deadgrep--insert-output
           "\e[0m\e[35mFruit.txt\e[0m:\e[0m\e[32m1\e[0m:\e[0m\e[1m\e[31mLemon\e[0m tart\n" t)
          (goto-char (point-min))
          (dolist (step '(hide show result end))
            (ert-info ((symbol-name step))
              (pcase step ('result (forward-line)) ('end (goto-char (point-max))))
              (let* ((out (emacsvox-test--command-output command))
                     (wire (car out))
                     (changed (and (memq step '(hide show)) (not (eq mode 'disabled)))))
                (when (memq step '(hide show))
                  (should (string-search "Fruit.txt" wire))
                  (should (eq (and (invisible-p (pos-bol 2)) t)
                              (and changed (eq step 'hide)))))
                (when (eq step 'result) (should (string-search "Lemon" wire)))
                (if (not changed)
                    (should-not (string-match-p (rx "/" (or "on" "off") ".") wire))
                  (let ((object (emacsvox-deadgrep-test--heading out (eq step 'hide))))
                    (if heading (should (equal heading object))
                      (setq heading object))))))))))))

(provide 'emacsvox-deadgrep-tests)
;;; emacsvox-deadgrep-tests.el ends here

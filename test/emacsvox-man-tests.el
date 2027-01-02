;;; emacsvox-man-tests.el --- Man advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated Man advice.

;;; Code:

(require 'ert)
(require 'man)

(let ((module
       (expand-file-name
        "../lisp/integrations/emacsvox-man.el"
        (file-name-directory (or load-file-name buffer-file-name)))))
  ;; Exercise source even when a compiled integration module exists.
  (load module nil nil))

(ert-deftest emacsvox-man-advice-is-directly-registered ()
  "Both synchronous and asynchronous Man lookups have feedback."
  (dolist (target '(Man-goto-section Man-goto-page Man-next-manpage Man-previous-manpage
                    Man-next-section Man-previous-section Man-goto-see-also-section
                    Man-kill Man-getpage-in-background Man-bgproc-sentinel))
    (should (fboundp target))
    (should (advice-member-p 'emacsvox target)))
  (should (advice-member-p #'emacsvox--advice-Man-mode-after 'Man-mode))
  (should-not (fboundp 'Man-quit)))

(ert-deftest emacsvox-man-line-to-top-key-targets-restored-command ()
  "The Man `t' binding names the restored spoken recenter command."
  (should (eq (lookup-key Man-mode-map (kbd "t"))
              'emacsvox-view-line-to-top)))

(ert-deftest emacsvox-man-mode-setup-remains-unconditional ()
  "Man mode setup runs for normal internal mode initialization."
  (with-temp-buffer
    (let (events)
      (cl-letf (((symbol-function 'tts-apply-punctuation-mode-policy)
                 (lambda () (push 'punctuation-policy events)))
                ((symbol-function
                  'emacsvox-pronounce-refresh-pronunciations)
                 (lambda () (push 'pronunciations events)))
                ((symbol-function 'emacsvox-icon)
                 (lambda (icon) (push (list 'icon icon) events))))
        (emacsvox--advice-Man-mode-after))
      (should (equal paragraph-start "^[     \n\f]*$"))
      (should (equal paragraph-separate "^[     \n\f]*$"))
      (should
       (equal
        (nreverse events)
        '(punctuation-policy pronunciations (icon help)))))))

(ert-deftest emacsvox-man-sections-and-pages-speak-real-destinations ()
  "Read the right section or page once and preserve the final boundary."
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (dolist (name '("APPLE" "PEAR"))
        (insert name "(1)           Orchard           " name "(1)\n\n"
                "NAME\n    Harvest\n\nDESCRIPTION\n    Collect fruit.\n\n"
                "SEE ALSO\n    barrow(1)\n\nGarden guide\n"))
      (Man-mode)
      (Man-build-page-list)
      (Man-goto-page 1)
      (let ((Man-circular-pages-flag nil) (emacsvox-speak-messages nil))
        (dolist (step '((Man-next-section "section" "NAME")
                        (Man-next-section "section" "DESCRIPTION")
                        (emacsvox-man-speak-this-section "section" "Collect")
                        (Man-previous-section "section" "NAME")
                        (Man-goto-see-also-section "large-movement" "SEE ALSO")
                        (Man-next-manpage "large-movement" "PEAR")
                        (Man-previous-manpage "large-movement" "APPLE")))
          (ert-info ((symbol-name (car step)))
            (let* ((wire (car (emacsvox-test--command-output (car step))))
                   (icon (concat "/" (cadr step) "."))
                   (stop (string-search "s\n" wire))
                   (cue (string-search icon wire)))
              (should (and stop cue (< stop cue)))
              (should-not (string-search icon wire (1+ cue)))
              (should (string-search (nth 2 step) wire cue)))))
        (should-error (emacsvox-test--command-output #'Man-previous-manpage))
        (Man-goto-see-also-section)
        (should-not (cadr (emacsvox-test--command-output #'Man-goto-see-also-section)))
        (goto-char (point-max))
        (should-not (cadr (emacsvox-test--command-output #'Man-next-section)))))))

(ert-deftest emacsvox-man-quit-checks-whether-the-page-went-away ()
  "A dedicated window can refuse to close even when Man requests a kill."
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (delete-other-windows)
    (let* ((home (selected-window)) (window (split-window-below))
           (manual (generate-new-buffer " *manual*")))
      (unwind-protect
          (progn
            (set-window-buffer window manual)
            (select-window window)
            (Man-mode)
            (set-window-dedicated-p window t)
            (set-window-parameter window 'delete-window 'ignore)
            (let ((kill-buffer-query-functions (list (lambda () nil))))
              (should-not (string-search "/close-object."
                                         (car (emacsvox-test--command-output #'Man-kill)))))
            (should (eq manual (window-buffer window)))
            (set-window-parameter window 'delete-window nil)
            (let* ((wire (car (emacsvox-test--command-output #'Man-kill)))
                   (stop (string-search "s\n" wire))
                   (cue (string-search "/close-object." wire)))
              (should (and stop cue (< stop cue)))
              (should (eq home (selected-window)))))
        (when (buffer-live-p manual) (kill-buffer manual))))))

(ert-deftest emacsvox-man-reports-only-displayed-successful-pages ()
  "Exercise Man's real process and sentinel with a local stand-in formatter."
  (require 'emacsvox-test-speech)
  (skip-unless (executable-find "cat"))
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let* ((source (current-buffer))
             (directory (make-temp-file "orchard" t))
             (default-directory (file-name-as-directory directory))
             (manual-program "cat") (Man-switches "") (Man-filter-list nil)
             (Man-notify-method 'friendly) (emacsvox-speak-messages nil))
        (unwind-protect
            (dolist (kind '(fresh missing failed async async-failed hidden repeated))
              (ert-info ((symbol-name kind))
                (let* ((topic (concat (file-name-nondirectory directory) (symbol-name kind)))
                       (file (expand-file-name topic directory))
                       (Man-prefer-synchronous-call (memq kind '(fresh missing failed)))
                       (failure (memq kind '(failed async-failed)))
                       (emacsvox-speak-messages (and failure t))
                       (inhibit-message nil)
                       page)
                  (unwind-protect
                      (progn
                        (unless failure
                          (with-temp-file file
                            (insert (if (eq kind 'missing) "No manual entry for fruit\n"
                                      "FRUIT(1)      Guide      FRUIT(1)\n\nNAME\n    Harvest\n"))))
                        (let* ((wire
                                (car (emacsvox-test--command-output
                                      (lambda ()
                                        (interactive)
                                        (setq page (funcall-interactively #'man topic))
                                        (when (eq kind 'repeated)
                                          (funcall-interactively #'man topic))
                                        (when (eq kind 'hidden) (delete-other-windows))
                                        (when-let* (((buffer-live-p page))
                                                    (process (get-buffer-process page)))
                                          (with-timeout (5 (ert-fail "Man did not finish"))
                                            (while (get-buffer-process page)
                                              (accept-process-output process 0.1))))))))
                               (cue (string-search "/help." wire)))
                          (should (eq (window-buffer) source))
                          (should-not (string-search (buffer-name source) wire))
                          (when (and failure (display-graphic-p))
                            (should (string-search "abnormally" wire))
                            (should-not (string-search "formatted" wire)))
                          (if (memq kind '(fresh async repeated))
                              (progn
                                (should (get-buffer-window page))
                                (should cue)
                                (should (string-search topic wire cue))
                                (should-not (string-search "/help." wire (1+ cue))))
                            (should-not cue))))
                    (delete-other-windows)
                    (when (buffer-live-p page) (kill-buffer page))
                    (when (file-exists-p file) (delete-file file))))))
          (delete-directory directory))))))

(provide 'emacsvox-man-tests)
;;; emacsvox-man-tests.el ends here

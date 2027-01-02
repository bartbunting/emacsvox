;;; emacsvox-woman-tests.el --- WoMan advice tests -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'ert)
(require 'woman)
(require 'emacsvox-man)
(load
 (expand-file-name "../lisp/integrations/emacsvox-woman.el"
                   (file-name-directory (or load-file-name buffer-file-name)))
 nil nil)

(ert-deftest emacsvox-woman-keeps-man-overstrike-voice ()
  "Opening WoMan leaves the voice on a Man page unchanged."
  (let* ((diagnostic (voice-setup-face-mapping-diagnostic 'Man-overstrike))
         (voice-lock-mode t) (emacsvox-use-icons nil))
    (with-temp-buffer
      (insert "    Compare S\bSt\btr\bro\bon\bng\bg with plain\n")
      (Man-fontify-manpage)
      (Man-mode)
      (let* ((prepared (emacsvox-aural-prepare-text
                        (emacsvox-aural-source-substring (point-min) (point-max))))
             (start (string-search "Strong" prepared))
             (plan (get-text-property start emacsvox-aural-concrete-plan-property prepared)))
        (should (eq (emacsvox-aural-concrete-content-voice-request
                     (emacsvox-aural-concrete-plan-content plan))
                    'bolden-medium))))
    (should-not (plist-get diagnostic :conflict))
    (should (eq (plist-get (car (plist-get diagnostic :declarations)) :origin)
                'emacsvox-man))))

(ert-deftest emacsvox-woman-voices-vertical-motion-markers ()
  "Hear the caret and underscore inserted by the WoMan formatter."
  (with-temp-buffer
    (let ((voice-lock-mode t) (emacsvox-use-icons nil)
          (emacsvox-speak-messages nil) (woman-show-log nil))
      (insert ".TH DEMO 1\n.SH NAME\nArea x\\u2\\d and subscript x\\d2\\u.\n")
      (woman-decode-buffer)
      (woman-mode)
      (let ((prepared (emacsvox-aural-prepare-text
                       (emacsvox-aural-source-substring (point-min) (point-max)))))
        (dolist (marker '("^2" "_2"))
          (let* ((start (string-search marker prepared))
                 (plan (get-text-property start emacsvox-aural-concrete-plan-property prepared)))
            (should (eq (emacsvox-aural-concrete-content-voice-request
                         (emacsvox-aural-concrete-plan-content plan))
                        'bolden-medium))))))))

(ert-deftest emacsvox-woman-advice-is-directly-registered ()
  (dolist (target '(WoMan-next-manpage WoMan-previous-manpage woman-find-file))
    (should (commandp target))
    (should (advice-member-p 'emacsvox target))))

(ert-deftest emacsvox-woman-reads-opened-and-revisited-pages ()
  "Check decoded manuals, a cached file and previous and next buffers."
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (delete-other-windows)
    (let ((directory (make-temp-file "orchard" t))
          (woman-show-log nil) (woman-use-own-frame nil)
          (woman-buffer-alist nil) (woman-buffer-number 0)
          (woman-last-file-name nil) (emacsvox-speak-messages nil)
          files pages)
      (unwind-protect
          (progn
            (dolist (topic '("orchard" "barrow"))
              (let ((file (expand-file-name (concat topic ".1") directory)))
                (push file files)
                (with-temp-file file
                  (insert ".TH " (upcase topic) " 1\n.SH NAME\n" topic " guide\n"))
                (let* ((wire (car (emacsvox-test--command-output
                                   (lambda () (interactive)
                                     (funcall-interactively #'woman-find-file file)))))
                       (cue (string-search "/help." wire)))
                  (push (current-buffer) pages)
                  (should (derived-mode-p 'woman-mode))
                  (should cue)
                  (should (string-search topic wire cue))
                  (should-not (string-search "/help." wire (1+ cue))))))
            (dolist (step '((WoMan-next-manpage "orchard") (WoMan-previous-manpage "barrow")))
              (let* ((wire (car (emacsvox-test--command-output (car step))))
                     (stop (string-search "s\n" wire))
                     (cue (string-search "/select-object." wire)))
                (should (and stop cue (< stop cue)))
                (should (string-search (cadr step) wire cue))
                (should-not (string-search "/select-object." wire (1+ cue)))))
            (cl-letf (((symbol-function 'woman-file-name) (lambda (&rest _) (cadr files))))
              (let ((wire (car (emacsvox-test--command-output #'woman))))
                (should (string-search "/help." wire))
                (should (string-search "orchard" wire)))
              (should-not (cadr (emacsvox-test--command-output #'woman)))))
        (dolist (buffer pages) (when (buffer-live-p buffer) (kill-buffer buffer)))
        (dolist (file files) (when (file-exists-p file) (delete-file file)))
        (delete-directory directory)))))

(provide 'emacsvox-woman-tests)

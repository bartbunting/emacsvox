;;; emacsvox-display-tests.el --- Display command advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated display command advice.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'emacsvox-advice)

(defconst emacsvox-test--display-after-targets
  '(shell world-clock)
  "Display commands using native after advice.")

(ert-deftest emacsvox-display-advice-is-directly-registered ()
  "Migrated display advice uses native advice directly."
  (dolist (target emacsvox-test--display-after-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-shell-feedback-is-target-aware ()
  "Interactive shell startup cues before speaking its mode line."
  (let ((ems--interactive-fn-name 'shell)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'emacsvox-speak-mode-line)
               (lambda () (push 'speak-mode-line events))))
      (emacsvox--advice-world-clock-after)
      (emacsvox--advice-shell-after))
    (should
     (equal
      (nreverse events)
      '((icon open-object) speak-mode-line)))))

(ert-deftest emacsvox-world-clock-speaks-clock-buffer ()
  "Interactive world-clock display speaks in its buffer and restores context."
  (let ((clock-buffer (get-buffer-create "*wclock*"))
        (caller-buffer (current-buffer))
        (ems--interactive-fn-name 'world-clock)
        events)
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'emacsvox-icon)
                     (lambda (icon) (push (list 'icon icon) events)))
                    ((symbol-function 'emacsvox-speak-buffer)
                     (lambda ()
                       (push (list 'speak-buffer (current-buffer)) events))))
            (emacsvox--advice-world-clock-after))
          (should (eq (current-buffer) caller-buffer))
          (should
           (equal
            (nreverse events)
            (list
             '(icon open-object)
             (list 'speak-buffer clock-buffer)))))
      (kill-buffer clock-buffer))))

(ert-deftest emacsvox-world-clock-completion-is-case-insensitive ()
  "Read a relative name from the zone directory with case folding."
  (let ((emacsvox-speak-time-format "%H:%M 100%%")
        observed spoken)
    (skip-unless (file-readable-p (expand-file-name "UTC" emacsvox-speak-zoneinfo-directory)))
    (cl-progv '(ido-case-fold) '(outer)
      (cl-letf (((symbol-function 'read-file-name)
                 (lambda (&rest _)
                   (setq observed
                         (list
                          completion-ignore-case
                          (symbol-value 'ido-case-fold)
                          read-file-name-completion-ignore-case))
                   "UTC"))
                ((symbol-function 'current-time) (lambda () 1704067200))
                ((symbol-function 'tts-speak) (lambda (text) (push text spoken)))
                ((symbol-function 'emacsvox-icon) #'ignore))
        (call-interactively #'emacsvox-speak-world-clock)))
    (should (equal observed '(t t t)))
    (should (equal spoken '("00:00 100% in UTC, UTC, +0000")))))

(ert-deftest emacsvox-world-clock-accepts-a-zone-rule ()
  "A Lisp caller can supply a time zone rule without a file prompt."
  (let ((emacsvox-speak-time-format "%H:%M") spoken)
    (cl-letf (((symbol-function 'current-time) (lambda () 1704067200))
              ((symbol-function 'tts-speak) (lambda (text) (push text spoken)))
              ((symbol-function 'emacsvox-icon) #'ignore))
      (emacsvox-speak-world-clock "UTC0"))
    (should (equal spoken '("00:00 in UTC0, UTC, +0000")))))

(ert-deftest emacsvox-world-clock-filenames-and-prefixes ()
  "Read names containing spaces literally and set TZ only for two universal prefixes."
  (let* ((data (expand-file-name "Australia/Sydney" emacsvox-speak-zoneinfo-directory)))
    (skip-unless (file-readable-p data))
    (let* ((original-zone (getenv "TZ"))
           (dir (make-temp-file "World clock " t))
           (emacsvox-speak-zoneinfo-directory dir)
           (zone (expand-file-name "Harbour 100%" dir))
           (emacsvox-speak-time-format "%H:%M")
           (process-environment (copy-sequence process-environment)))
      (unwind-protect
          (progn
            (copy-file data zone)
            (dolist (prefix '(nil (4) 3 - (16)))
              (let (spoken)
                (setenv "TZ" "UTC0")
                (cl-letf (((symbol-function 'current-time) (lambda () 1704067200))
                          ((symbol-function 'tts-speak) (lambda (text) (push text spoken)))
                          ((symbol-function 'emacsvox-icon) #'ignore))
                  (emacsvox-speak-world-clock zone prefix))
                (should (equal spoken '("11:00 in Harbour 100%, AEDT, +1100")))
                (should (equal (getenv "TZ") (if (equal prefix '(16)) zone "UTC0"))))))
        (setenv "TZ" original-zone)
        (delete-directory dir t)))))

(ert-deftest emacsvox-world-clock-rejects-invalid-files-before-changing-zone ()
  "Directories, metadata and truncated files must not set TZ or read a fallback time."
  (let* ((original-zone (getenv "TZ"))
         (process-environment (copy-sequence process-environment))
         (dir (make-temp-file "world-clock-" t))
         (meta (expand-file-name "zone.tab" dir))
         (short (expand-file-name "Incomplete" dir))
         spoken)
    (unwind-protect
        (progn
          (with-temp-file meta (insert "AU Australia/Sydney\n"))
          (with-temp-file short (insert "TZif"))
          (dolist (zone (list (file-name-as-directory dir) meta short "zone.tab"
                              (expand-file-name "Missing" dir)))
            (cl-letf (((symbol-function 'read-file-name) (lambda (&rest _) zone))
                      ((symbol-function 'emacsvox-icon) (lambda (cue) (push cue spoken)))
                      ((symbol-function 'tts-speak) (lambda (text) (push text spoken))))
              (let ((current-prefix-arg '(16)))
                (should-error (call-interactively #'emacsvox-speak-world-clock)
                              :type 'user-error)))
            (should (equal (getenv "TZ") original-zone))
            (should-not spoken)))
      (setenv "TZ" original-zone)
      (delete-directory dir t))))

(provide 'emacsvox-display-tests)
;;; emacsvox-display-tests.el ends here

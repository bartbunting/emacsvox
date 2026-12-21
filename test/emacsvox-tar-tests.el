;;; emacsvox-tar-tests.el --- Tar mode advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated Tar mode advice.

;;; Code:

(require 'ert)
(require 'emacsvox-test-speech)
(require 'tar-mode)

(let ((module
       (expand-file-name
        "../lisp/integrations/emacsvox-tar.el"
        (file-name-directory (or load-file-name buffer-file-name)))))
  ;; Exercise source even when a compiled integration module exists.
  (load module nil nil))

(ert-deftest emacsvox-tar-inspection-keys-work-on-load ()
  "Check the inspection keys in a listing when the integration loads."
  (let ((tar-mode-map (copy-keymap tar-mode-map))
        (module (symbol-file 'emacsvox-tar-speak-file-size)))
    (with-temp-buffer
      (use-local-map tar-mode-map)
      (dolist (key '("z" "/" "c"))
        (define-key tar-mode-map key nil))
      (load module nil t t)
      (should (eq (key-binding "z") #'emacsvox-tar-speak-file-size))
      (should (eq (key-binding "/") #'emacsvox-tar-speak-file-permissions))
      (should (eq (key-binding "c") #'emacsvox-tar-speak-file-date)))))

(defconst emacsvox-test--tar-after-targets
  '(tar-next-line
    tar-previous-line
    tar-extract)
  "Current Emacs 31 Tar mode targets using direct after advice.")

(ert-deftest emacsvox-tar-advice-is-directly-registered ()
  "Tar mode advice is attached directly to current Emacs 31 targets."
  (should (advice-member-p #'emacsvox-tar--mark-around 'tar-flag-deleted))
  (dolist (target emacsvox-test--tar-after-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (should (fboundp target))
      (should (fboundp function))
      (should (advice-member-p function target))))
  (should-not (fboundp 'tar-quit)))

(ert-deftest emacsvox-tar-navigation-feedback-is-target-aware ()
  "Only the matching Tar navigation command speaks."
  (let ((ems--interactive-fn-name 'tar-previous-line)
        events)
    (cl-letf (((symbol-function 'emacsvox-tar-speak-line)
               (lambda () (push 'line events))))
      (emacsvox--advice-tar-next-line-after)
      (emacsvox--advice-tar-previous-line-after))
    (should (equal events '(line)))))

(ert-deftest emacsvox-tar-marking-feedback-is-target-aware ()
  "Report the changed entry before the destination, respecting its masks."
  (with-temp-buffer
    (emacsvox-test--tar-listing "Red Citrus Pie" "Apples" "Green")
    (let ((emacsvox-speak-messages nil))
      (save-excursion
        (let ((end (search-forward "Citrus")))
          (put-text-property (- end 6) end 'secret t)))
      (should-not (cadr (emacsvox-test--command-output (key-binding "u") 0)))
      (let* ((out (emacsvox-test--command-output (key-binding "d")))
             (wire (car out)))
        (should (string-search "/mark-object." wire))
        (should (string-search "Flagged for deletion Red" wire))
        (should (< (string-search "Pie" wire) (string-search "Apples" wire)))
        (should-not (string-search "Citrus" (prin1-to-string out))))
      (goto-char (point-min))
      (let ((wire (car (emacsvox-test--command-output (key-binding "d")))))
        (should (string-search "Apples" wire))
        (should-not (string-search "/mark-object." wire)))
      (let ((wire (car (emacsvox-test--command-output (key-binding "d") 2))))
        (should (string-search "Flagged for deletion 2 files" wire))
        (should-not (string-search "/mark-object." wire (1+ (string-search "/mark-object." wire)))))
      (forward-line -1)
      (let ((wire (car (emacsvox-test--command-output #'tar-unflag-backwards))))
        (should (string-search "/deselect-object." wire))
        (should (string-search "Unmarked Green" wire))
        (should (string-search "Apples" wire))))))

(ert-deftest emacsvox-tar-permissions-keep-special-bits-in-their-slots ()
  "Announce setuid, setgid and sticky bits with and without execute bits."
  (let ((major-mode 'tar-mode))
    (dolist (case '((#o755 "rwxr-xr-x") (#o4755 "rwsr-xr-x")
                    (#o2755 "rwxr-sr-x") (#o1755 "rwxr-xr-t")
                    (#o7644 "rwSr-Sr-T")))
      (cl-letf (((symbol-function 'tar-current-descriptor)
                 (lambda ()
                   (make-tar-header 0 "sample" (car case) 0 0 0 0 0 nil nil
                                    nil nil nil 0 0))))
        (should (equal (emacsvox-tar-speak-file-permissions)
                       (concat "Permissions " (cadr case))))))))

(defun emacsvox-test--tar-listing (&rest names)
  "Populate the current buffer with a Tar listing for NAMES."
  (set-buffer-multibyte nil)
  (dolist (name names)
    (let ((header (tar-new-regular-file-header name 0 0)))
      (when (directory-name-p name) (setf (tar-header-link-type header) ?5))
      (insert (tar-header-serialize header t))))
  (insert (make-string 1024 0))
  (goto-char (point-min))
  ;; Parse the fixture without sending progress sounds to a local player.
  (let ((emacsvox-use-icons nil) (emacsvox-speak-messages nil))
    (tar-mode))
  (setq buffer-read-only nil))

(ert-deftest emacsvox-tar-inspection-always-reports-the-field ()
  "A repeat or a quiet message setting must not silence field review."
  (with-temp-buffer
    (emacsvox-test--tar-listing "Apple")
    (dolist (emacsvox-speak-messages '(nil t))
      (pcase-dolist (`(,key ,field ,phrase)
                     '(("z" size "File size") ("/" permissions "Permissions")
                       ("c" modification-time "Modified on")))
        (dotimes (_ 2)
          (pcase-let* ((`(,wire ,plans . ,_) (emacsvox-test--command-output (key-binding key)))
                       (facts (emacsvox-aural-concrete-plan-facts (car plans))))
            (should (string-search phrase wire))
            (should-not (string-search phrase wire (1+ (string-search phrase wire))))
            (should (equal '(entry-inspected) (plist-get facts :events)))
            (should (eq field (plist-get facts :entry-inspection-kind)))
            (should (eq 'file (plist-get facts :entry-kind)))))))))

(ert-deftest emacsvox-tar-member-facts-follow-navigation ()
  "Read the row as usual and identify each member and its flags."
  (with-temp-buffer
    (emacsvox-test--tar-listing "Apple" "Red Citrus Pie" "Green/")
    (let ((emacsvox-speak-messages nil))
      (save-excursion
        (let ((end (search-forward "Citrus")))
          (put-text-property (- end 6) end 'secret t)))
      (dolist (step '(("n" "Pie" file nil) ("d" "Green" directory nil)
                      ("p" "Pie" file (deletion-flagged))))
        (pcase-let* ((`(,wire ,plans ,history ,diagnostics)
                      (emacsvox-test--command-output (key-binding (car step))))
                     (plan (car (last plans)))
                     (facts (emacsvox-aural-concrete-plan-facts plan)))
          (should (string-search (cadr step) wire))
          (should (string-search "rw-" wire))
          (dolist (text (list wire history diagnostics))
            (should-not (string-search "Citrus" text)))
          (should (eq 'tar (plist-get (emacsvox-aural-concrete-plan-context plan) :module)))
          (should (equal (emacsvox-aural-concrete-plan-object-id plan)
                         (list 'tar 'position (line-beginning-position))))
          (should (eq 'filesystem-entry (plist-get facts :role)))
          (should (memq 'focus-entered (plist-get facts :events)))
          (should (eq (nth 2 step) (plist-get facts :entry-kind)))
          (should (equal (nth 3 step) (plist-get facts :states))))))))

(ert-deftest emacsvox-tar-open-cue-precedes-the-destination-without-a-stop ()
  "Switch to a member in each supported way and inspect the actual queue."
  (skip-unless (display-graphic-p))
  (let ((emacsvox-speak-messages nil)
        (name "Orchard.txt")
        (file (make-temp-file "emacsvox-tar-" nil ".tar"))
        (archive (generate-new-buffer " *emacsvox-tar-test*"))
        opened)
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer archive)
          (emacsvox-test--tar-listing name)
          (setq buffer-file-name file)
          (set-buffer-modified-p nil)
          (dolist (key '("RET" "o" "v"))
            (switch-to-buffer archive)
            (delete-other-windows)
            (let* ((wire (car (emacsvox-test--command-output (key-binding (kbd key)))))
                   (open (string-search "/open-object." wire)))
              (setq opened (window-buffer))
              (should-not (eq opened archive))
              (should (eq archive tar-superior-buffer))
              (should open)
              (should (string-search name wire open))
              (should-not (string-search "/open-object." wire (1+ open)))
              (should-not (string-search "\ns\n" wire open)))))
      (dolist (buffer (list opened archive))
        (when (buffer-live-p buffer) (kill-buffer buffer)))
      (delete-file file))))

(provide 'emacsvox-tar-tests)
;;; emacsvox-tar-tests.el ends here

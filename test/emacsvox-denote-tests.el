;;; emacsvox-denote-tests.el --- Denote advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'cl-lib)
(require 'ert)
(require 'ert-x)
(require 'package)
(package-initialize)
(require 'denote)
(require 'emacsvox-test-speech)
(load (expand-file-name "../lisp/integrations/emacsvox-denote.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-denote-advice-is-current-and-direct ()
  "Current Denote targets use native advice directly."
  (dolist (entry emacsvox-denote--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp target))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-denote-open-and-link ()
  "A marked title is heard live and a link has one completion cue."
  (ert-with-temp-directory directory
    (save-window-excursion
      (let* ((denote-directory directory)
             (emacsvox-speak-messages nil)
             (origin (expand-file-name "20260102T030405--garden.org" directory))
             (file (expand-file-name "20260102T030406--berries.org" directory)))
        (write-region "Garden\n" nil origin nil 'silent)
        (write-region "#+title: berries\n" nil file nil 'silent)
        (let ((here (find-file-noselect origin))
              (there (find-file-noselect file)))
          (unwind-protect
              (cl-letf (((symbol-function 'denote-file-prompt)
                         (lambda (&rest _) file)))
                (with-current-buffer there
                  (setq-local header-line-format
                              (concat "Fresh " (propertize "berries" 'secret t))))
                (dolist (command '(denote-link denote-link-or-create))
                  (switch-to-buffer here)
                  (let* ((out (emacsvox-test--command-output command))
                         (wire (car out)))
                    (should (< (string-search "/complete." wire)
                               (string-search "Linked" wire)))
                    (should (= 1 (length (cadr out))))))
                (let* ((out (emacsvox-test--command-output 'denote-open-or-create))
                       (wire (car out)))
                  (should (eq (current-buffer) there))
                  (should (< (string-search "/open-object." wire)
                             (string-search "berries" wire)
                             (string-search "Fresh" wire)))
                  (emacsvox-test--check-live-only out "berries")))
            (with-current-buffer here (set-buffer-modified-p nil))
            (kill-buffer here)
            (kill-buffer there)))))))

(ert-deftest emacsvox-denote-empty-search-keeps-its-message ()
  "A miss must leave the original buffer and its sound alone."
  (ert-with-temp-directory directory
    (let ((denote-directory directory)
          (emacsvox-speak-messages nil)
          (denote-sort-dired-extra-prompts nil))
      (with-temp-buffer
        (setq-local buffer-file-name
                    (expand-file-name "20260102T030405--note.org" directory))
        (cl-letf (((symbol-function 'denote-files-matching-regexp-prompt)
                   (lambda (&rest _) "apricot"))
                  ((symbol-function 'denote-make-backlinks-buffer)
                   (lambda (&rest _) nil)))
          (dolist (command '(denote-backlinks denote-dired))
            (let ((start (current-buffer)))
              (should (equal "" (car (emacsvox-test--command-output command))))
              (should (eq start (current-buffer))))))))))

(ert-deftest emacsvox-denote-interactive-rename-feedback ()
  "Speak once for an applied keyword edit or rename and stay quiet on cancel."
  (ert-with-temp-directory directory
    (let* ((denote-directory directory)
           (denote-rename-confirmations '(modify-file-name))
           (denote-rename-rewrite-front-matter nil)
           (denote-current-data nil)
           (denote-used-identifiers nil)
           (denote-prompts '(title))
           (original (expand-file-name "20260102T030405--note__old.org" directory))
           (updated (expand-file-name "20260102T030405--note__new.org" directory))
           (renamed (expand-file-name "20260102T030405--renamed__new.org" directory))
           (confirm t)
           (keywords '("new"))
           events)
      (write-region "* Note\n" nil original nil 'silent)
      (with-current-buffer (find-file-noselect original)
        (unwind-protect
            (cl-letf (((symbol-function 'denote-keywords-prompt)
                       (lambda (&rest _) (if (eq keywords 'quit) (signal 'quit nil) keywords)))
                      ((symbol-function 'denote-title-prompt) (lambda (&rest _) "Renamed"))
                      ((symbol-function 'y-or-n-p) (lambda (&rest _) confirm))
                    ((symbol-function 'emacsvox-denote--present)
                     (lambda (cue text) (push cue events) (push text events))))
              (call-interactively #'denote-rename-file-keywords)
              (should (equal buffer-file-name updated))
              (should (file-exists-p updated))
              (should-not (file-exists-p original))
              (should (equal (nreverse events) '(task-done "Keywords updated")))

              (setq events nil)
              (call-interactively #'denote-rename-file-keywords)
              (should-not events)

              (setq confirm nil keywords '("old"))
              (call-interactively #'denote-rename-file-keywords)
              (should (equal buffer-file-name updated))
              (should-not (file-exists-p original))
              (should-not events)

              (setq keywords 'quit)
              (should (eq (condition-case nil (call-interactively #'denote-rename-file-keywords)
                            (quit 'cancelled))
                          'cancelled))
              (should-not events)

              (setq confirm t)
              (call-interactively #'denote-rename-file)
              (should (file-exists-p renamed))
              (should (equal (nreverse events) '(task-done "Renamed")))

              (setq events nil)
              (denote-rename-file renamed 'keep-current '("scripted")
                                  'keep-current 'keep-current 'keep-current)
              (should (equal (denote-extract-keywords-from-path buffer-file-name) '("scripted")))
              (should-not events))
          (kill-buffer (current-buffer)))))))

(ert-deftest emacsvox-denote-rename-from-front-matter ()
  "A declined or redundant rename leaves the success cue silent."
  (ert-with-temp-directory directory
    (let* ((denote-directory directory)
           (denote-rename-confirmations '(modify-file-name))
           (denote-rename-rewrite-front-matter nil)
           (denote-current-data nil)
           (denote-used-identifiers nil)
           (emacsvox-speak-messages nil)
           (id "20260102T030405")
           (file (expand-file-name (concat id "--old.org") directory))
           (renamed (expand-file-name (concat id "--orchard.org") directory)))
      (write-region (format denote-org-front-matter
                            "Orchard" "[2026-01-02 Fri 03:04]" "" id "")
                    nil file nil 'silent)
      (with-current-buffer (find-file-noselect file)
        (unwind-protect
            (cl-labels
                ((run (yes)
                   (cl-letf (((symbol-function 'y-or-n-p)
                              (lambda (&rest _) yes)))
                     (car (emacsvox-test--command-output
                           'denote-rename-file-using-front-matter)))))
              (should (equal "" (run nil)))
              (should (equal buffer-file-name file))
              (let ((wire (run t)))
                (should (file-exists-p renamed))
                (should (equal buffer-file-name renamed))
                (should (< (string-search "/task-done." wire)
                           (string-search "Renamed from front matter" wire)))
                (should (= 1 (cl-count "s" (split-string wire "\n")
                                       :test #'equal))))
              (should (equal "" (run t))))
          (kill-buffer (current-buffer)))))))

(provide 'emacsvox-denote-tests)
;;; emacsvox-denote-tests.el ends here

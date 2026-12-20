;;; emacsvox-icomplete-tests.el --- Icomplete and Fido speech  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Code:

(require 'ert)
(require 'emacsvox-test-speech)
(require 'emacsvox-icomplete)

(defvar emacsvox-test--icomplete-history nil)

(defun emacsvox-test--icomplete (keys reader &optional mode setup)
  "Run READER with KEYS in Fido or MODE and optional SETUP.
Return the answer followed by the speech capture.  Feed one command
at a time after redisplay.  Icomplete skips setup in keyboard macros
and abandons pending display work when another key is waiting."
  (unless (display-graphic-p) (ert-skip "Needs an interactive minibuffer"))
  (require 'emacsvox-keymap)
  (let* ((minibuffer-setup-hook (copy-sequence minibuffer-setup-hook))
         (icomplete-minibuffer-setup-hook nil)
         (completion-in-region-mode-hook nil)
         (icomplete-mode nil) (fido-mode nil) (icomplete-vertical-mode nil)
         (fido-vertical-mode nil) (icomplete-compute-delay 0)
         (completion-auto-help nil) (completion-cycle-threshold nil)
         (completion-styles '(basic)) (completion-category-overrides nil)
         (read-buffer-function nil) (buffer-name-history nil) (file-name-history nil)
         (emacsvox-test--icomplete-history nil) (emacsvox-speak-messages nil)
         (use-dialog-box nil) (use-file-dialog nil) (last-nonmenu-event 11)
         (unread-command-events nil) (minibuffer-message-timeout 0.01)
         (events (if (stringp keys) (append (kbd keys) nil) (copy-sequence keys)))
         value out)
    (funcall (or mode #'fido-vertical-mode) 1)
    (setq out
          (emacsvox-test--command-output
           (lambda ()
             (interactive)
             (minibuffer-with-setup-hook
                 (lambda ()
                   (when setup (funcall setup))
                   (add-hook
                    'post-command-hook
                    (lambda ()
                      (let ((key (if events (pop events) ?\C-g)))
                        (setq unread-command-events
                              (if (stringp key) (append (kbd key) nil) (list key)))))
                    95 t))
               (setq value (funcall reader))))))
    (should-not events)
    (cons value out)))

(defun emacsvox-test--icomplete-words (result)
  "Join queued speech in RESULT across voices, ignoring whitespace."
  (replace-regexp-in-string
   "[[:space:]]+" ""
   (mapconcat (lambda (line)
                (when (string-match "^q {\\(.*\\)}$" line) (match-string 1 line)))
              (split-string (cadr result) "\n") "")))

(defun emacsvox-test--icomplete-plans (result)
  "Return the candidate plans delivered in RESULT."
  (cl-remove-if-not
   (lambda (plan)
     (eq (plist-get (emacsvox-aural-concrete-plan-facts plan) :role) 'candidate))
   (nth 2 result)))

(ert-deftest emacsvox-icomplete-graphical-buffer-question ()
  "Keep the real name selectable and the title mask on all three questions."
  (let ((book (generate-new-buffer "Caramel Draft")))
    (unwind-protect
        (progn
          (with-current-buffer book
            (setq-local header-line-format '((:propertize "Caramel" secret t))))
          (dolist (kind '(long short key))
            (let* ((use-short-answers (not (eq kind 'long)))
                   (y-or-n-p-use-read-key (eq kind 'key))
                   (result (emacsvox-test--icomplete
                            (list ?C ?a ?r (if use-short-answers "C-k n" "C-k n o RET") ?\r)
                            (lambda () (read-buffer "Buffer: " nil t)))))
              (should (equal (car result) (buffer-name book)))
              (should (string-search "Kill buffer" (cadr result)))
              (should (string-search "Draft?" (cadr result)))
              (should-not (string-search "Buffer still open" (cadr result)))
              (should-not (string-search "Caramel" (prin1-to-string (cdr result)))))))
      (kill-buffer book))))

(ert-deftest emacsvox-icomplete-graphical-buffer-removal ()
  "Distinguish a refused kill from a successful close of the same buffer."
  (let ((book (generate-new-buffer "Caramel Draft"))
        (reader (lambda () (read-buffer "Buffer: " nil nil)))
        (use-short-answers nil))
    (unwind-protect
        (progn
          (with-current-buffer book
            (setq-local header-line-format '((:propertize "Caramel" secret t)))
            (setq-local kill-buffer-query-functions (list #'ignore)))
          (dolist (refuse '(t nil))
            (unless refuse (with-current-buffer book (setq kill-buffer-query-functions nil)))
            (let* ((result (emacsvox-test--icomplete '(?C ?a ?r "C-k y e s RET" "M-j") reader))
                   (plan (cl-find-if
                          (lambda (item)
                            (memq (if refuse 'operation-failed 'operation-completed)
                                  (plist-get (emacsvox-aural-concrete-plan-facts item) :events)))
                          (emacsvox-test--icomplete-plans result))))
              (should (eq (buffer-live-p book) refuse))
              (should (string-search (if refuse "Buffer still open" "Closed hidden password Draft")
                                     (cadr result)))
              (should-not (string-search "Caramel" (prin1-to-string (cdr result))))
              (should (eq (plist-get (emacsvox-aural-concrete-plan-context plan) :module)
                          'fido))
              (should (equal (mapcar #'emacsvox-aural-concrete-action-cue
                                     (emacsvox-aural-concrete-plan-before plan))
                             (unless refuse '(close-object)))))))
      (when (buffer-live-p book)
        (with-current-buffer book (setq kill-buffer-query-functions nil))
        (kill-buffer book)))))

(ert-deftest emacsvox-icomplete-graphical-file-removal ()
  "Remove only the chosen temporary file and identify it in speech."
  (let* ((dir (file-name-as-directory (make-temp-file "fido" t)))
         (file (expand-file-name "Limeleaf.txt" dir))
         (use-short-answers nil))
    (unwind-protect
        (progn
          (write-region "Test" nil file nil 'quiet)
          (let* ((result (emacsvox-test--icomplete
                          '(?L ?i ?m ?e "C-k y e s RET" "M-j")
                          (lambda () (read-file-name "File: " dir))))
                 (wire (cadr result)))
            (should-not (file-exists-p file))
            (should (string-search "Delete file" wire))
            (should (string-search "delete-object" wire))
            ;; The match and suffix can be separate voice runs.
            (should (string-search "DeletedLimeleaf.txt"
                                   (emacsvox-test--icomplete-words result)))))
      (when (file-exists-p file) (delete-file file))
      (delete-directory dir))))

(ert-deftest emacsvox-icomplete-graphical-empty-action ()
  "Control k with no choice leaves the editable input in both readers."
  (let ((dir (file-name-as-directory (make-temp-file "fido" t))))
    (unwind-protect
        (dolist (reader (list (lambda () (read-buffer "Buffer: "))
                              (lambda () (read-file-name "File: " dir))))
          (cl-letf (((symbol-function 'yes-or-no-p)
                     (lambda (prompt) (ert-fail prompt))))
            (let* ((result (emacsvox-test--icomplete "J j j z z C-k M-j" reader))
                   (wire (cadr result)))
              (should (equal (file-name-nondirectory (car result)) "Jjjzz"))
              (should (string-search "No match" wire))
              (should-not (string-search "Wrong type" wire)))))
      (delete-directory dir))))

(ert-deftest emacsvox-icomplete-graphical-edit-input ()
  "Control k inside the input still runs kill-line."
  (let* ((kill-ring nil) (kill-ring-yank-pointer nil)
         (interprogram-cut-function nil) (interprogram-paste-function nil)
         (result (emacsvox-test--icomplete
                  "a p p C-b C-k M-j"
                  (lambda () (completing-read "Choose: " '("apple"))))))
    (should (equal (car result) "ap"))
    (should (equal (car kill-ring) "p"))
    (should-not (string-match-p "Closed\\|Deleted apple\\|No match" (cadr result)))))

(provide 'emacsvox-icomplete-tests)
;;; emacsvox-icomplete-tests.el ends here

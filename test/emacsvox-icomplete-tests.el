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
                      ;; Model a pause between commands, leaving rapid
                      ;; sequences and replies to questions together.
                      (unless unread-command-events
                        (emacsvox-aural-flush-pending-deliveries tts-speaker-process)
                        (let ((key (if events (pop events) ?\C-g)))
                          (setq unread-command-events
                                (if (stringp key) (append (kbd key) nil) (list key))))))
                    95 t))
               (condition-case nil
                   (setq value (funcall reader))
                 (quit (setq value 'cancelled)))))))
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
  "Read the displayed name and redact it on all three question paths."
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
              (should (string-search "Caramel" (emacsvox-test--icomplete-words result)))
              (should-not (string-search "Caramel" (prin1-to-string (cddr result)))))))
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
              (should (string-search (if refuse "Buffer still open" "Closed Caramel Draft")
                                     (cadr result)))
              (should-not (string-search "Caramel" (prin1-to-string (cddr result))))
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
              (should (string-suffix-p "NomatchNomatch" (emacsvox-test--icomplete-words result)))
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

(defun emacsvox-test--icomplete-reader (&optional default initial require-match)
  "Return a simple fruit reader with DEFAULT, INITIAL input and REQUIRE-MATCH."
  (lambda ()
    (completing-read "Choose: " '("apple" "apricot" "peach" "plum")
                     nil require-match initial 'emacsvox-test--icomplete-history default)))

(ert-deftest emacsvox-icomplete-graphical-prompt ()
  "Read the choice that immediate Return takes, including a default only once."
  (dolist (default '(nil "peach"))
    (let ((result (emacsvox-test--icomplete
                   "RET" (emacsvox-test--icomplete-reader default))))
      (should (member (car result) '("apple" "apricot" "peach" "plum")))
      (when default (should (equal (car result) default)))
      (should (equal (emacsvox-test--icomplete-words result)
                     (concat "Choose:" (car result))))))
  (let ((result (emacsvox-test--icomplete
                 "RET" (emacsvox-test--icomplete-reader "pear" "app"))))
    (should (equal (car result) "apple"))
    (should (equal (emacsvox-test--icomplete-words result)
                   "Choose:app,defaultpearapple"))))

(ert-deftest emacsvox-icomplete-graphical-choice ()
  "Check voice output, selected position and navigation cues against Fido."
  (let* ((result (emacsvox-test--icomplete
                  "C-n C-n C-p RET" (emacsvox-test--icomplete-reader)))
         (focus (cl-remove-if-not
                 (lambda (plan)
                   (memq 'focus-entered
                         (plist-get (emacsvox-aural-concrete-plan-facts plan) :events)))
                 (emacsvox-test--icomplete-plans result)))
         (items (cl-remove-if-not #'emacsvox-aural-concrete-plan-before focus)))
    (should (string-suffix-p (car result) (emacsvox-test--icomplete-words result)))
    (should (equal (mapcar (lambda (plan)
                             (let ((facts (emacsvox-aural-concrete-plan-facts plan)))
                               (should (memq 'selected (plist-get facts :states)))
                               (should (eq (plist-get (emacsvox-aural-concrete-plan-context plan)
                                                      :module) 'fido))
                               (plist-get facts :completion-index)))
                           items)
                   '(1 2 1)))
    (dolist (item items)
      (should (equal (mapcar #'emacsvox-aural-concrete-action-cue
                             (emacsvox-aural-concrete-plan-before item))
                     '(item))))))

(ert-deftest emacsvox-icomplete-graphical-typing ()
  "Repeat a single choice for edits and movement, leaving cursor motion alone."
  (dolist (mode '(fido-mode fido-vertical-mode))
    (let* ((reader (emacsvox-test--icomplete-reader "plum"))
           (result (emacsvox-test--icomplete "a p p l C-b C-. C-, RET" reader mode)))
      (should (equal (car result) "apple"))
      ;; The first a changes the choice.  The second p narrows the
      ;; list to one.  The l and both navigation keys repeat it.
      (should (equal (emacsvox-test--icomplete-words result)
                     "Choose:plumappleappleappleappleapple")))
    (let ((result (emacsvox-test--icomplete
                   "x x C-. C-, M-j" (emacsvox-test--icomplete-reader "plum") mode)))
      (should (equal (car result) "xx"))
      (should (equal (emacsvox-test--icomplete-words result)
                     "Choose:plumNomatchNomatchNomatch")))))

(ert-deftest emacsvox-icomplete-graphical-plain ()
  "Read the highlighted name while preserving Icomplete's raw Return."
  (dolist (mode '(icomplete-mode icomplete-vertical-mode))
    (let ((result (emacsvox-test--icomplete
                   "a C-. RET" (emacsvox-test--icomplete-reader) mode)))
      (should (equal (car result) "a"))
      (should (equal (emacsvox-test--icomplete-words result) "Choose:appleapricot"))
      (should (cl-every
               (lambda (plan)
                 (eq (plist-get (emacsvox-aural-concrete-plan-context plan) :module)
                     'icomplete))
               (emacsvox-test--icomplete-plans result))))))

(ert-deftest emacsvox-icomplete-graphical-visibility ()
  "Read the visible list, respect muting and redact marked words from records."
  (dolist (kind '(fold secret mute))
    (let* ((name (pcase kind
                   ('secret (propertize "Caramel" 'secret t))
                   ('mute (propertize "Caramel" 'personality 'inaudible))
                   (_ "Caramel")))
           (result (emacsvox-test--icomplete
                    "C-n RET"
                    (lambda ()
                      (completing-read "Choose: " (list name) nil nil "Car"
                                       'emacsvox-test--icomplete-history))
                    nil
                    (lambda ()
                      (when (eq kind 'fold)
                        (overlay-put (make-overlay (minibuffer-prompt-end) (point-max))
                                     'invisible t))))))
      (should (equal (car result) "Caramel"))
      (if (eq kind 'mute)
          (should-not (string-search "Caramel" (emacsvox-test--icomplete-words result)))
        (should (string-search "Caramel" (emacsvox-test--icomplete-words result))))
      (when (eq kind 'secret)
        (should-not (string-search "Caramel" (prin1-to-string (cddr result))))))))

(defun emacsvox-test--icomplete-exit (result &optional index)
  "Verify a single completion cue at INDEX or an ordinary close in RESULT."
  (let* ((plan (car (last (nth 2 result))))
         (facts (emacsvox-aural-concrete-plan-facts plan)))
    (should (equal (mapcar #'emacsvox-aural-concrete-action-cue
                           (emacsvox-aural-concrete-plan-before plan))
                   (list (if index 'complete 'close-object))))
    (should (string-search (if index "/complete." "/close-object.") (cadr result)))
    (if index
        (progn
          (should (equal (plist-get facts :events) '(accepted)))
          (should (eq (plist-get facts :role) 'candidate))
          (should (= (plist-get facts :completion-index) index))
          (when-let* ((content (emacsvox-aural-concrete-plan-content plan)))
            (should-not (emacsvox-aural-concrete-content-text content))))
      (should-not (memq 'accepted (plist-get facts :events))))))

(ert-deftest emacsvox-icomplete-graphical-exit ()
  "Fido Return and Icomplete C-j choose.  Raw text and quit just close."
  (let ((reader (emacsvox-test--icomplete-reader)))
    (pcase-dolist (`(,mode ,keys ,answer ,index)
                   '((fido-vertical-mode "a p p RET" "apple" 0)
                     (fido-vertical-mode "a p p M-j" "app" nil)
                     (fido-vertical-mode "C-n RET" "apple" 1)
                     (fido-mode "x RET" "x" nil)
                     (icomplete-mode "a C-. C-j" "apricot" 0)
                     (icomplete-mode "a C-. RET" "a" nil)
                     (fido-mode "a p p C-g" cancelled nil)))
      (let ((result (emacsvox-test--icomplete keys reader mode)))
        (should (equal (car result) answer))
        (emacsvox-test--icomplete-exit result index)))))

(ert-deftest emacsvox-icomplete-graphical-quick-exit ()
  "Check a real choice when input arrives too quickly to display suggestions."
  (let* (exits
         (result (emacsvox-test--icomplete
                  '("a p p RET") (emacsvox-test--icomplete-reader) nil
                  (lambda ()
                    (setq-local completion-extra-properties
                                (list :exit-function
                                      (lambda (text _status) (push text exits))))))))
    (should (equal (car result) "apple"))
    (should (equal exits '("apple")))
    (emacsvox-test--icomplete-exit result 0)
    (should-not (string-search "apple" (emacsvox-test--icomplete-words result)))))

(ert-deftest emacsvox-icomplete-graphical-refused-exit ()
  "Repeat a required match failure without confusing it with confirmation."
  (let* ((reader (emacsvox-test--icomplete-reader nil nil t))
         (result (emacsvox-test--icomplete "x RET RET DEL a RET" reader)))
    (should (equal (car result) "apple"))
    (should (string-search "NomatchNomatchNomatch" (emacsvox-test--icomplete-words result)))
    (emacsvox-test--icomplete-exit result 0))
  (let* ((reader (emacsvox-test--icomplete-reader nil nil 'confirm))
         (result (emacsvox-test--icomplete "x RET RET" reader)))
    (should (equal (car result) "x"))
    (should-not (string-search "NomatchNomatch" (emacsvox-test--icomplete-words result)))
    (emacsvox-test--icomplete-exit result)))

(defun emacsvox-test--icomplete-edits (result)
  "Find completed input changes in RESULT."
  (cl-remove-if-not
   (lambda (plan)
     (memq 'completion-input-updated
           (plist-get (emacsvox-aural-concrete-plan-facts plan) :events)))
   (emacsvox-test--icomplete-plans result)))

(ert-deftest emacsvox-icomplete-graphical-insertion ()
  "Read a shared prefix or the chosen name.  Cue only an actual edit."
  (pcase-dolist
      (`(,mode ,keys ,answer ,words ,index)
       '((icomplete-mode "a TAB TAB RET" "ap" "Choose:appleapapple" -1)
         (icomplete-mode "a C-. C-M-i RET" "apricot" "Choose:appleapricotapricot" 0)
         (fido-vertical-mode "a p p TAB TAB M-j" "apple" "Choose:plumappleappleappleapple" -1)
         (fido-vertical-mode "a p p C-M-i C-M-i M-j" "apple" "Choose:plumappleappleappleapple" 0)))
    (let* ((result (emacsvox-test--icomplete keys (emacsvox-test--icomplete-reader) mode))
           (edits (emacsvox-test--icomplete-edits result)))
      (should (equal (car result) answer))
      (should (equal (emacsvox-test--icomplete-words result) words))
      (should (= (length edits) 1))
      (should (= index (plist-get (emacsvox-aural-concrete-plan-facts (car edits))
                                  :completion-index)))
      (should (equal (mapcar #'emacsvox-aural-concrete-action-cue
                             (emacsvox-aural-concrete-plan-before (car edits)))
                     '(complete))))))

(ert-deftest emacsvox-icomplete-graphical-empty-completion ()
  "Tab and force completion each report failure without echoing the rejected input."
  (dolist (mode '(icomplete-mode fido-vertical-mode))
    (let* ((keys (if (eq mode 'icomplete-mode) "x TAB C-M-i RET" "x TAB C-M-i M-j"))
           (result (emacsvox-test--icomplete keys (emacsvox-test--icomplete-reader) mode)))
      (should (equal (car result) "x"))
      (should (string-suffix-p "NomatchNomatchNomatch" (emacsvox-test--icomplete-words result)))
      (should-not (emacsvox-test--icomplete-edits result))
      (should-not (string-search "/complete." (cadr result))))))

(ert-deftest emacsvox-icomplete-graphical-inserted-visibility ()
  "Read the inserted text and keep a marked span out of retained feedback."
  (dolist (keys '("TAB M-j" "C-M-i M-j"))
    (let* ((name (concat "Pale" (propertize "Caramel" 'secret t)))
           (result (emacsvox-test--icomplete
                    keys (lambda ()
                           (completing-read "Choose: " (list name) nil nil "Pal"
                                            'emacsvox-test--icomplete-history)))))
      (should (equal (car result) name))
      (should (string-suffix-p "PaleCaramel" (emacsvox-test--icomplete-words result)))
      (should-not (string-search "Caramel" (prin1-to-string (cddr result)))))
    (dolist (kind '(text overlay advancing))
      (let* (folded
             (result
              (emacsvox-test--icomplete
               keys (emacsvox-test--icomplete-reader nil "app") nil
               (lambda ()
                 (let ((start (minibuffer-prompt-end)))
                   (if (eq kind 'text)
                       (put-text-property start (point-max) 'invisible t)
                     (overlay-put (make-overlay start (point-max) nil nil (eq kind 'advancing))
                                  'invisible t)))
                 (add-hook
                  'post-command-hook
                  (lambda ()
                    (setq folded
                          (cl-loop for pos from (minibuffer-prompt-end) below (point-max)
                                   collect (invisible-p pos))))
                  80 t)))))
        (should (equal (car result) "apple"))
        ;; Emacs 30 can extend a text property over the new suffix.
        ;; The two overlays exercise both outcomes on either version.
        (pcase kind
          ('overlay (should (equal folded '(t t t nil nil))))
          ('advancing (should (equal folded '(t t t t t))))
          ('text (should (member folded '((t t t nil nil) (t t t t t))))))
        (should (equal (emacsvox-test--icomplete-words result)
                       (if (car (last folded)) "Choose:apple" "Choose:applele")))))))

(ert-deftest emacsvox-icomplete-graphical-file-prompt ()
  "Read the directory on entry and on a change even if dot stays selected."
  (let* ((root (make-temp-file "fido" t))
         (dir (file-name-as-directory (expand-file-name "ApricotGarden" root)))
         (sub (expand-file-name "Kiwi" dir))
         (file (expand-file-name "Plum.txt" dir))
         (reader (lambda () (read-file-name "File: " dir))))
    (unwind-protect
        (progn
          (make-directory sub t)
          (write-region "Plum" nil file nil 'quiet)
          (dolist (insert-default-directory '(t nil))
            (let* ((result (emacsvox-test--icomplete "P C-M-i RET" reader))
                   (words (emacsvox-test--icomplete-words result)))
              (should (equal (expand-file-name (car result) dir) file))
              (should (= 2 (length (split-string words "ApricotGarden"))))
              (should (string-suffix-p "ApricotGarden/Plum.txtPlum.txt" words))))
          (let* ((insert-default-directory t)
                 (result (emacsvox-test--icomplete "K RET DEL M-j" reader))
                 (words (emacsvox-test--icomplete-words result)))
            (should (equal (car result) dir))
            (should (string-match-p
                     "ApricotGarden/Kiwi/.*ApricotGarden/Kiwi/.*ApricotGarden/\\'"
                     words))
            (should-not (string-search "./" words))
            (should (= 3 (cl-count-if
                          (lambda (plan)
                            (eq 'directory (plist-get (emacsvox-aural-concrete-plan-facts plan)
                                                      :field-kind)))
                          (nth 2 result)))))
          (let* ((insert-default-directory t)
                 (result (emacsvox-test--icomplete
                          "RET" (lambda () (read-file-name "File: " dir file nil "Plu")))))
            (should (equal (car result) file))
            (should (string-suffix-p "ApricotGarden/Plu,defaultPlum.txt"
                                     (emacsvox-test--icomplete-words result)))))
      (when (file-exists-p file) (delete-file file))
      (dolist (path (list sub dir root))
        (when (file-directory-p path) (delete-directory path))))))

(ert-deftest emacsvox-icomplete-graphical-file-default ()
  "Protect a Save default in choices, inserted input and later review."
  (let* ((dir (file-name-as-directory (make-temp-file "fido" t)))
         (sub (expand-file-name "Kiwi" dir))
         (name (concat (propertize "Caramel" 'secret t) ".txt"))
         (file (expand-file-name "Caramel.txt" dir))
         (other (expand-file-name "Caramel.txt" sub)))
    (unwind-protect
        (progn
          (make-directory sub)
          (dolist (path (list file other))
            (write-region "Test" nil path nil 'quiet))
          (let* ((insert-default-directory t)
                 (result (emacsvox-test--icomplete
                          "RET" (lambda () (read-file-name (format-prompt "Save" name) dir file)))))
            (should (equal file (car result)))
            (should (= 2 (length (split-string (emacsvox-test--icomplete-words result)
                                               "Caramel"))))
            (should-not (string-search "Caramel" (prin1-to-string (cddr result)))))
          (dolist (insert-default-directory '(t nil))
            (dolist (marked-prompt '(t nil))
              (let* ((prompt (if marked-prompt (format-prompt "Save" name) "Save: "))
                     (path (if marked-prompt file (concat dir name)))
                     (result (emacsvox-test--icomplete
                              '(?C ?a "C-M-i" "C-e l" "RET")
                              (lambda () (read-file-name prompt dir path))))
                     (words (emacsvox-test--icomplete-words result)))
                (should (equal (expand-file-name (car result) dir) file))
                (should (string-search "Caramel.txt" words))
                (should-not (string-search "Caramel" (prin1-to-string (cddr result)))))))
          (let* ((insert-default-directory t)
                 (result (emacsvox-test--icomplete
                          "K RET C a C-M-i RET"
                          (lambda () (read-file-name "Save: " dir (concat dir name))))))
            (should (equal (car result) other))
            (should (string-suffix-p "Caramel.txtCaramel.txt"
                                     (emacsvox-test--icomplete-words result)))))
      (dolist (file (list file other)) (when (file-exists-p file) (delete-file file)))
      (when (file-directory-p sub) (delete-directory sub))
      (delete-directory dir))))

(ert-deftest emacsvox-icomplete-graphical-directory-question ()
  "Speak the full file in Fido's question and redact the marked directory in records."
  (let* ((root (make-temp-file "fido" t))
         (dir (file-name-as-directory (expand-file-name "ApricotGarden" root)))
         (file (expand-file-name "Plum.txt" dir))
         (use-short-answers nil) (insert-default-directory t))
    (unwind-protect
        (progn
          (make-directory dir)
          (write-region "Plum" nil file nil 'quiet)
          (dolist (kind '(long short key))
            (dolist (style '(property overlay))
              (let* ((use-short-answers (not (eq kind 'long)))
                     (y-or-n-p-use-read-key (eq kind 'key))
                     (result
                      (emacsvox-test--icomplete
                       (list ?P (if use-short-answers "C-k n" "C-k n o RET") "M-j")
                       (lambda () (read-file-name "File: " dir)) nil
                       (lambda ()
                         (save-excursion
                           (goto-char (minibuffer-prompt-end))
                           (search-forward "ApricotGarden")
                           (if (eq style 'property)
                               (put-text-property (match-beginning 0) (point) 'secret t)
                             (overlay-put (make-overlay (match-beginning 0) (point))
                                          'secret t))))))
                     (words (emacsvox-test--icomplete-words result)))
                (should (equal (car result) (concat dir "P")))
                (should (file-exists-p file))
                (should (string-match-p "Deletefile.*ApricotGarden/Plum.txt" words))
                (should-not (string-search "ApricotGarden" (prin1-to-string (cddr result))))))))
      (when (file-exists-p file) (delete-file file))
      (when (file-directory-p dir) (delete-directory dir))
      (delete-directory root))))

(provide 'emacsvox-icomplete-tests)
;;; emacsvox-icomplete-tests.el ends here

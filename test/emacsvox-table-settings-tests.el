;;; emacsvox-table-settings-tests.el --- Scoped table settings tests -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later
;;; Code:
(require 'emacsvox-settings-tests)
(require 'emacsvox-table-reader-tests)
(require 'emacsvox-table-settings)

(defmacro emacsvox-table-settings-test--isolated (&rest body)
  "Run BODY with restorable table defaults and Customize properties."
  (declare (indent 0))
  `(let* ((symbols (cons 'emacsvox-table-reader-mode-preferences
                        (mapcar #'cdr emacsvox-table-reader--options)))
          (defaults (mapcar (lambda (s) (cons s (default-value s))) symbols))
          (properties (mapcar (lambda (s) (cons s (copy-tree (symbol-plist s)))) symbols)))
     (unwind-protect (progn ,@body)
       (dolist (entry defaults) (set-default (car entry) (cdr entry)))
       (dolist (entry properties) (setplist (car entry) (cdr entry))))))

(ert-deftest emacsvox-table-settings-graphical-marked-source-titles ()
  "Read both settings titles live and redact only the marked part in records."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-test-speech)
  (require 'emacsvox-transient)
  (let ((submit (symbol-function 'emacsvox-aural-submit))
        (actions (symbol-function 'emacsvox-aural-submit-actions))
        (speak (symbol-function 'tts-speak)))
    (emacsvox-table-settings-test--isolated
      (emacsvox-test--with-settings
        (with-current-buffer source
          (rename-buffer "Red Pears.md" t)
          (setq-local header-line-format (propertize "Pears" 'secret t)))
        (cl-letf (((symbol-function 'emacsvox-aural-submit) submit)
                  ((symbol-function 'emacsvox-aural-submit-actions) actions)
                  ((symbol-function 'tts-speak) speak))
          (dolist (keys '("." "s T"))
            (let ((out (emacsvox-test--command-output
                        (lambda () (interactive) (execute-kbd-macro (kbd keys))))))
              (ert-info ((format "Opening settings with %s" keys))
                (emacsvox-test--check-live-only out "Pears"))
              (should (string-search "Red" (nth 2 out))))
            (with-selected-window transient--window
              (save-excursion
                (goto-char (point-min))
                (should (string-search "Red Pears.md"
                                       (buffer-substring-no-properties (point) (pos-eol))))
                (emacsvox-test--check-live-only
                 (emacsvox-test--command-output #'emacsvox-speak-line) "Pears")))
            (emacsvox-test--command-output
             (lambda () (interactive) (execute-kbd-macro (kbd "q"))))))))))

(ert-deftest emacsvox-table-settings-graphical-choices-preview-and-scope ()
  "Real menu navigation stages choices, retains focus, and writes only on Save."
  (emacsvox-table-settings-test--isolated
    (emacsvox-test--with-settings
      (execute-kbd-macro (kbd "s T"))
      (should (eq (oref transient--prefix command) 'emacsvox-table-settings))
      (execute-kbd-macro (kbd "t <down>"))
      (should-not (plist-get (emacsvox-table-settings--draft) :changed))
      (execute-kbd-macro (kbd "q"))
      (should-not (plist-get (emacsvox-table-settings--draft) :changed))
      (execute-kbd-macro (kbd "t 4"))
      (should (eq (oref transient--prefix command) 'emacsvox-table-settings))
      (with-selected-window transient--window
        (should (equal (oref (button-get (button-at (point)) 'button-data) key) "t")))
      (should (equal (buffer-local-value 'emacsvox-table-reader-titles source) '(column)))
      (should (string-match-p "pending" (emacsvox-table-settings--label 'titles)))
      (let ((before (with-current-buffer source (list (point) (buffer-string)))) spoken stopped)
        (cl-letf (((symbol-function 'emacsvox-table-settings--say)
                   (lambda (text &rest _) (push text spoken)))
                  ((symbol-function 'emacsvox-aural-preview-stop) (lambda () (setq stopped t))))
          (let ((focus (with-selected-window transient--window
                         (oref (button-get (button-at (point)) 'button-data) command))))
            (execute-kbd-macro (kbd "SPC s"))
            (with-selected-window transient--window
              (should (eq focus (oref (button-get (button-at (point)) 'button-data) command))))))
        (should stopped)
        (should (string-match-p "Engineer\\." (car spoken)))
        (should-not (string-match-p "Role" (car spoken)))
        (should (equal before (with-current-buffer source (list (point) (buffer-string))))))
      (should-not (file-exists-p custom-file))
      (execute-kbd-macro (kbd "A"))
      (should-not (with-current-buffer source (emacsvox-table-reader--preference 'titles)))
      (should-not (file-exists-p custom-file))
      (should (memq 'titles (plist-get (emacsvox-table-settings--draft) :applied)))
      (should (string-match-p "applied here, not saved" (emacsvox-table-settings--label 'titles)))
      ;; Saving after a local trial needs no second selection.
      (execute-kbd-macro (kbd "M"))
      (should (assq 'titles (alist-get 'text-mode emacsvox-table-reader-mode-preferences)))
      (should-not (alist-get 'titles (alist-get 'text-mode emacsvox-table-reader-mode-preferences)))
      ;; Nil is distinct from inheritance; only the explicit mode Save persists.
      (execute-kbd-macro (kbd "t 2 M"))
      (should (equal (alist-get 'titles (alist-get 'text-mode emacsvox-table-reader-mode-preferences)) '(row)))
      (should-not (with-current-buffer source (emacsvox-table-reader--preference 'titles)))
      (execute-kbd-macro (kbd "t 5 A"))
      (should (equal (with-current-buffer source (emacsvox-table-reader--preference 'titles)) '(row)))
      ;; The buffer inheritance choice cannot be a common default.  Finish
      ;; that local trial before staging a different common preference.
      (execute-kbd-macro (kbd "D o 2 W"))
      (with-temp-buffer
        (should (zerop (call-process (expand-file-name invocation-name invocation-directory) nil t nil
                                    "-Q" "--batch" "--eval" "(setq load-prefer-newer t)" "-L" emacsvox-lisp-directory
                                    "-l" "emacsvox-preamble"
                                    "-l" "core/tables/emacsvox-table-reader.el" "-l" custom-file
                                    "--eval" "(prin1 (list emacsvox-table-reader-data-position emacsvox-table-reader-mode-preferences))")))
        (should (string-match-p "(last ((text-mode (titles row))))" (buffer-string))))
      ;; Reset this mode to common inheritance and persist that decision.
      (execute-kbd-macro (kbd "t 5 M"))
      (should (eq (alist-get 'titles (alist-get 'text-mode emacsvox-table-reader-mode-preferences)) 'inherit))
      (should (equal (with-current-buffer source (emacsvox-table-reader--preference 'titles)) '(column)))
      (execute-kbd-macro (kbd "q q q"))
      (should (eq (current-buffer) source)))))

(ert-deftest emacsvox-table-settings-graphical-help-and-reset ()
  "Choice Help preserves the browsed row; reset and cancellation have no writes."
  (emacsvox-table-settings-test--isolated
    (emacsvox-test--with-settings
      (execute-kbd-macro (kbd "s T t <down>"))
      (execute-kbd-macro (kbd "? 2"))
      (should (derived-mode-p 'help-mode))
      (execute-kbd-macro (kbd "q"))
      (should (eq (oref transient--prefix command) 'emacsvox-table-settings--choices))
      (with-selected-window transient--window
        (should (equal (oref (button-get (button-at (point)) 'button-data) key) "2")))
      (execute-kbd-macro (kbd "q I"))
      (should (= (length (plist-get (emacsvox-table-settings--draft) :changed)) 8))
      (should-error (emacsvox-table-settings--save-common) :type 'user-error)
      (execute-kbd-macro (kbd "D"))
      (should-not (plist-get (emacsvox-table-settings--draft) :changed))
      (should-not (file-exists-p custom-file))
      ;; A stale source must never direct changes to the menu or another buffer.
      (let ((context (emacsvox-table-settings--context)))
        (execute-kbd-macro (kbd "C-q"))
        (kill-buffer source)
        (let ((transient--prefix (transient-prefix :command 'emacsvox-table-settings :scope context)))
          (should-error (emacsvox-table-settings--apply) :type 'user-error))))))

(ert-deftest emacsvox-table-settings-graphical-search-specific-controls ()
  "Searching a table preference focuses and opens that preference without edits."
  (emacsvox-table-settings-test--isolated
    (emacsvox-test--with-settings
      (dolist (case '(("repeated headings" repeat-titles emacsvox-table-settings--repeat-titles)
                      ("coordinates" coordinates emacsvox-table-settings--coordinates)
                      ("entry detail" entry-detail emacsvox-table-settings--entry-detail)
                      ("vertical edges" edge-action emacsvox-table-settings--edge-action)))
        (execute-kbd-macro (vconcat (kbd "/") (car case) (kbd "RET")))
        (should (eq (emacsvox-test--menu-focused-command) (nth 2 case)))
        (should-not (plist-get (emacsvox-table-settings--draft) :changed))
        (execute-kbd-macro (kbd "RET"))
        (should (eq (plist-get (emacsvox-aural-menu--context) :table-choice) (nth 1 case)))
        (execute-kbd-macro (kbd "q q")))
      (should-not (file-exists-p custom-file)))))

(ert-deftest emacsvox-table-settings-graphical-search-discards-closed-choices ()
  "Reopening through search must not revive unapplied choices from a closed page."
  (emacsvox-table-settings-test--isolated
    (emacsvox-test--with-settings
      (dotimes (visit 2)
        (execute-kbd-macro
         (vconcat (kbd "/") "Table titles and data order" (kbd "RET")))
        (should-not (plist-get (emacsvox-table-settings--draft) :changed))
        (should (equal (alist-get 'titles (plist-get (emacsvox-table-settings--draft) :values))
                       '(column)))
        (when (zerop visit) (execute-kbd-macro (kbd "t 4")))
        (execute-kbd-macro (kbd "q")))
      (should-not (file-exists-p custom-file)))))

(ert-deftest emacsvox-table-settings-graphical-enter-selects-and-restores-focus ()
  "Enter opens a choice list and stages its selected row, retaining focus."
  (emacsvox-table-settings-test--isolated
    (emacsvox-test--with-settings
      (execute-kbd-macro (kbd "s T"))
      (dolist (key '("RET" "<return>"))
        (should (eq (key-binding (kbd key)) #'transient-push-button)))
      (execute-kbd-macro (kbd "<down> RET"))
      (should (eq (oref transient--prefix command) 'emacsvox-table-settings--choices))
      (dolist (key '("RET" "<return>"))
        (should (eq (key-binding (kbd key)) #'transient-push-button)))
      (execute-kbd-macro (kbd "<down> <return>"))
      (should (eq (oref transient--prefix command) 'emacsvox-table-settings))
      (should (equal (alist-get 'titles (plist-get (emacsvox-table-settings--draft) :values)) '(row)))
      (should (memq 'titles (plist-get (emacsvox-table-settings--draft) :changed)))
      (with-selected-window transient--window
        (should (equal (oref (button-get (button-at (point)) 'button-data) key) "t")))
      (should (equal (buffer-local-value 'emacsvox-table-reader-titles source) '(column)))
      (should-not (file-exists-p custom-file)))))

(ert-deftest emacsvox-table-settings-preview-names-the-table-once ()
  "Preview the staged entry detail without repeating the table announcement."
  (emacsvox-test--with-aural-menu
    (let (spoken)
      (cl-letf (((symbol-function 'emacsvox-table-settings--say)
                 (lambda (text &rest _) (setq spoken text))))
        (emacsvox-table-settings--stage 'entry-detail 'full)
        (emacsvox-table-settings--preview)
        (should (string-prefix-p "Table, 2 data rows, 2 columns. " spoken))
        (should (string-search "Engineer" spoken))
        (emacsvox-table-settings--stage 'entry-detail 'brief)
        (emacsvox-table-settings--preview)
        (should (string-prefix-p "Table. " spoken))
        (should-not (string-search "data rows" spoken))
        (should (string-search "Engineer" spoken))))))

(ert-deftest emacsvox-table-settings-preview-and-help-pass-aural-validation ()
  "Preview and Help submit valid inspection speech through the real pipeline."
  (let ((submit (symbol-function 'emacsvox-aural-submit)))
    (emacsvox-test--with-aural-menu
      (let (submissions)
        (cl-letf (((symbol-function 'emacsvox-aural-submit)
                   (lambda (&rest args) (push (apply submit args) submissions))))
          (save-window-excursion
            (emacsvox-table-settings--preview)
            (emacsvox-table-settings--help)))
        (should (= 2 (length submissions)))
        (should (string-match-p "Engineer" (emacsvox-aural-submission-content (cadr submissions))))
        (should (string-match-p "Table reading settings" (emacsvox-aural-submission-content (car submissions))))
        (dolist (submission submissions)
          (should (eq (emacsvox-aural-submission-lane submission) 'main))
          (should (eq (emacsvox-aural-submission-delivery-policy submission) 'replaceable)))))))

(ert-deftest emacsvox-table-settings-graphical-choice-descriptions-and-help ()
  "Browsing explains each value; inheritance Help describes both save scopes."
  (emacsvox-test--with-settings
    (execute-kbd-macro (kbd "s T"))
    (dolist (key '("t" "o" "m" "a" "c" "e" "r" "v"))
      (execute-kbd-macro (kbd key))
      (dolist (object transient--suffixes)
        (when (and (string-match-p "^[1-5]$" (oref object key))
                   (emacsvox-table-settings--choice
                    (1- (string-to-number (oref object key)))))
          (let* ((emacsvox-transient-verbose-descriptions t)
                 (description (emacsvox-transient--choice-text object))
                 (emacsvox-transient-verbose-descriptions nil)
                 (transient--docsp nil)
                 (label (emacsvox-transient--choice-text object)))
            (should (> (length description) (length label)))
            (should-not (string-match-p "Stage this choice" description)))))
      (execute-kbd-macro (kbd "q")))
    (let ((emacsvox-transient-verbose-descriptions t) spoken)
      (cl-letf (((symbol-function 'emacsvox-transient--submit-text)
                 (lambda (text &rest _) (push text spoken))))
        (execute-kbd-macro (kbd "t <down> <down> <down> <down>")))
      (should (string-match-p "Apply follows the mode setting; Save mode follows common defaults" (car spoken)))
      (should-not (plist-get (emacsvox-table-settings--draft) :changed))
      (execute-kbd-macro (kbd "? 5"))
      (should (string-match-p "Common defaults cannot inherit" (buffer-string)))
      (should (string-match-p "saving inheritance for Org" (buffer-string)))
      (execute-kbd-macro (kbd "q"))
      (with-selected-window transient--window
        (should (equal (oref (button-get (button-at (point)) 'button-data) key) "5")))
      (execute-kbd-macro (kbd "q"))
      (should-not (plist-get (emacsvox-table-settings--draft) :changed)))))

(provide 'emacsvox-table-settings-tests)
;;; emacsvox-table-settings-tests.el ends here

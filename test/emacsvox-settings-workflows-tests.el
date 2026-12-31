;;; emacsvox-settings-workflows-tests.el --- Linked workflow tests -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later
;;; Commentary:
;; Check real editor return and captured source ownership.
;;; Code:
(require 'emacsvox-settings-tests)
(require 'emacsvox-settings-workflows)
(require 'emacsvox-settings-integrations)
(require 'emacsvox-settings-changes)
(require 'emacsvox-aural-voice-editor-tests)
(require 'emacsvox-aural-change-feedback-tests)

(ert-deftest emacsvox-settings-small-discovery-header-line ()
  "Action search stays passive, then toggles only the captured buffer's header."
  (emacsvox-test--with-settings
    (let ((original-default (default-value 'header-line-format))
          (other (generate-new-buffer " *header-other*")))
      (unwind-protect
          (progn
            (with-current-buffer other (setq-local header-line-format "Other header"))
            (with-current-buffer source (setq-local header-line-format "Original header"))
            (execute-kbd-macro (vconcat (kbd "a") "header-line" (kbd "RET")))
            (should (eq (emacsvox-test--menu-focused-command)
                        'emacsvox-settings-workflows--header-line))
            (should (equal (buffer-local-value 'header-line-format source) "Original header"))
            (execute-kbd-macro (kbd "RET"))
            (should-not (buffer-local-value 'header-line-format source))
            (execute-kbd-macro (kbd "RET"))
            (should (equal (buffer-local-value 'header-line-format source)
                           emacsvox-header-line-format))
            (should (equal (buffer-local-value 'header-line-format other) "Other header"))
            (should (equal (default-value 'header-line-format) original-default))
            (should-not (file-exists-p custom-file))
            (execute-kbd-macro (kbd "q"))
            (should (eq (oref transient--prefix command) 'emacsvox-aural-menu)))
        (kill-buffer other)))))

(ert-deftest emacsvox-settings-small-discovery-unicode ()
  "Charset search opens a passive editor; Apply and Save update actual conversion."
  (let ((original (default-value 'tts-unicode-untouched-charsets))
        (properties (copy-tree (symbol-plist 'tts-unicode-untouched-charsets)))
        (filter tts-unicode-charset-filter-regexp)
        (tts-unicode-handlers (list (lambda (_) "replacement"))))
    (unwind-protect
        (emacsvox-test--with-settings
          (tts-unicode-update-untouched-charsets '(ascii))
          (execute-kbd-macro (vconcat (kbd "/") "untouched charsets" (kbd "RET")))
          (should (eq (emacsvox-test--menu-focused-command)
                      'emacsvox-settings-workflows--reading-unicode))
          (execute-kbd-macro (kbd "RET"))
          (should (derived-mode-p 'Custom-mode))
          (should (equal (default-value 'tts-unicode-untouched-charsets) '(ascii)))
          (let* ((widget (cl-find 'tts-unicode-untouched-charsets custom-options
                                  :key #'widget-value)))
            (should widget)
            (when (eq (widget-get widget :custom-state) 'hidden)
              (custom-toggle-hide widget))
            (widget-value-set (car (widget-get widget :children)) '(ascii latin-iso8859-1))
            (should (equal (default-value 'tts-unicode-untouched-charsets) '(ascii)))
            (custom-variable-set widget)
            (with-temp-buffer
              (insert "é") (tts-unicode-replace-chars 'all)
              (should (equal (buffer-string) "é")))
            (should-not (file-exists-p custom-file))
            (custom-variable-save widget))
          (should (file-exists-p custom-file))
          (execute-kbd-macro (kbd "M-< q"))
          (should (eq (emacsvox-test--menu-focused-command)
                      'emacsvox-settings-workflows--reading-unicode))
          (tts-unicode-update-untouched-charsets '(ascii))
          (load custom-file nil t)
          (with-temp-buffer
            (insert "é") (tts-unicode-replace-chars 'all)
            (should (equal (buffer-string) "é"))))
      (set-default 'tts-unicode-untouched-charsets original)
      (setq tts-unicode-charset-filter-regexp filter)
      (setplist 'tts-unicode-untouched-charsets properties))))

(ert-deftest emacsvox-settings-small-discovery-notmuch-limits ()
  "Depth and node aliases reach Advanced Notmuch without changing any limit."
  (require 'notmuch)
  (require 'emacsvox-notmuch)
  (emacsvox-test--with-settings
    (let ((before (list emacsvox-notmuch-mime-depth-limit emacsvox-notmuch-mime-node-limit))
          (customize (symbol-function 'customize-group)) opened)
      (cl-letf (((symbol-function 'customize-group)
                 (lambda (group &rest arguments)
                   (setq opened group) (apply customize group arguments))))
        (dolist (query '("MIME depth limit" "MIME node limit" "attachment inspection"))
          (setq opened nil)
          (execute-kbd-macro (vconcat (kbd "/") query (kbd "RET")))
          (should-not opened)
          (should (eq (emacsvox-test--menu-focused-command)
                      'emacsvox-settings-integrations--notmuch-custom))
          (execute-kbd-macro (kbd "RET"))
          (should (eq opened 'emacsvox-notmuch))
          (should (derived-mode-p 'Custom-mode))
          (execute-kbd-macro (kbd "M-< q"))
          (should (eq (emacsvox-test--menu-focused-command)
                      'emacsvox-settings-integrations--notmuch-custom))
          (execute-kbd-macro (kbd "q"))))
      (should (equal before (list emacsvox-notmuch-mime-depth-limit emacsvox-notmuch-mime-node-limit)))
      (should-not (file-exists-p custom-file)))))

(defun emacsvox-test--open-reading-workflow (command)
  "Capture COMMAND's real setup context without requiring a graphical popup."
  (cl-letf (((symbol-function 'transient-setup)
             (lambda (prefix _arg _layout &rest options)
               (setq transient--prefix
                     (transient-prefix :command prefix :scope (plist-get options :scope))))))
    (funcall command)))

(defmacro emacsvox-test--with-reading-store (&rest body)
  "Run BODY with isolated reading defaults and a temporary column store."
  (declare (indent 0) (debug t))
  `(let* ((directory (make-temp-file "emacsvox-reading-store-" t))
          (emacsvox-speak-filter-persistent-store (expand-file-name ".filters" directory))
          (emacsvox-speak-filter-table (make-hash-table))
          (emacsvox-speak-filters-loaded-p nil)
          (kill-emacs-hook nil)
          (repeat-default (default-value 'tts-cleanup-repeats))
          (chunk-default (default-value 'tts-chunk-separator-syntax)))
     (unwind-protect
         (progn (set-default 'tts-cleanup-repeats '("-" "=")) ,@body)
       (set-default 'tts-cleanup-repeats repeat-default)
       (set-default 'tts-chunk-separator-syntax chunk-default)
       (dolist (buffer (buffer-list))
         (when-let* ((file (buffer-file-name buffer)) ((file-in-directory-p file directory)))
           (with-current-buffer buffer (set-buffer-modified-p nil))
           (kill-buffer buffer)))
       (delete-directory directory t))))

(ert-deftest emacsvox-settings-reading-protects-pattern-labels-and-spelling ()
  "Mask concealed patterns and keep public names around a marked character."
  (let* ((marked (concat "*" (propertize "%" 'secret t) "!"))
         (first (propertize "Peach" 'eww-form '(:type "password" :value "Peach")))
         (second (propertize "Berry" 'emacsvox-aural--password-source 'concealed-text))
         (tts-cleanup-repeats (list marked first second))
         choices)
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_prompt items &rest _)
                 (should-not (string-match-p "Peach\\|Berry" (prin1-to-string items)))
                 (setq choices (all-completions "" items))
                 (nth 2 choices))))
      (should (eq second (emacsvox-settings-workflows--repeat-choice))))
    (should (equal (length (delete-dups (copy-sequence choices))) 3))
    (dolist (label (cdr choices))
      (should (string-search "hidden" label))
      (should-not (string-match-p "Peach\\|Berry\\|latin" (prin1-to-string label))))
    (let* ((label (car choices)) (saved (emacsvox-aural--history-string label)))
      (should (string-prefix-p "\"*%!\"" label))
      (should (string-search "percent sign" label))
      (should-not (string-match-p "%\\|percent sign" saved))
      (should (string-search "asterisk" saved))
      (should (string-search "exclamation mark" saved)))
    (should (equal tts-cleanup-repeats '("*%!" "Peach" "Berry")))))

(ert-deftest emacsvox-settings-reading-separator-label-keeps-marks ()
  "Read the source's actual syntax classes without printing their properties."
  (with-temp-buffer
    (setq-local tts-chunk-separator-syntax (concat "." (propertize "w" 'secret t) "_"))
    (cl-letf (((symbol-function 'emacsvox-settings-workflows--reading-source) #'current-buffer))
      (let ((label (emacsvox-settings-workflows--chunk-label)))
        (should (equal label "Separator syntax: \".w_\""))
        (should-not (string-search ".w_" (emacsvox-aural--history-string label)))))))

(ert-deftest emacsvox-settings-reading-repeats-global-preview-and-recovery ()
  "Pattern changes are global, literal, reversible, and use actual cleanup rules."
  (emacsvox-test--with-reading-store
    (emacsvox-test--with-aural-menu
      (emacsvox-test--open-reading-workflow #'emacsvox-settings-reading-repeats)
      (dolist (bad '("" "a\nb" "\r"))
        (cl-letf (((symbol-function 'read-string) (lambda (&rest _) bad)))
          (should-error (emacsvox-settings-workflows--repeat-add) :type 'user-error)))
      (should (equal (default-value 'tts-cleanup-repeats) '("-" "=")))
      (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "[")))
        (with-temp-buffer (emacsvox-settings-workflows--repeat-add)))
      (should (equal (default-value 'tts-cleanup-repeats) '("[" "-" "=")))
      (dolist (punctuation '(all some none))
        (with-temp-buffer
          (insert "a[[[b")
          (tts-handle-repeating-patterns punctuation)
          (should (equal (buffer-string) (if (eq punctuation 'all) "a aw 3 [ b" "a b")))))
      (let ((tts-speaker-process (make-pipe-process :name "repeat-preview" :noquery t)) heard)
        (unwind-protect
            (cl-letf (((symbol-function 'emacsvox-aural-ui--read-choice)
                       (lambda (_prompt choices &rest _)
                         (should (string-search "left square bracket" (caar choices)))
                         (caar choices)))
                      ((symbol-function 'tts-speak)
                       (lambda (text) (setq heard (list (current-buffer) text tts-quiet)))))
              (setq-local tts-quiet t)
              (emacsvox-settings-workflows--repeat-browse)
              (should (equal heard (list source "Before [[[[ after" nil)))
              (should tts-quiet)
              (should (equal (default-value 'tts-cleanup-repeats) '("[" "-" "=")))
              (emacsvox-settings-workflows--repeat-remove)
              (should (equal (default-value 'tts-cleanup-repeats) '("-" "="))))
          (delete-process tts-speaker-process)))
      (emacsvox-settings-workflows--repeat-disable)
      (should-not (default-value 'tts-cleanup-repeats))
      (emacsvox-settings-workflows--repeat-restore)
      (should (equal (default-value 'tts-cleanup-repeats) '("-" "=")))
      (should-not (file-exists-p emacsvox-speak-filter-persistent-store)))))

(ert-deftest emacsvox-settings-reading-columns-validation-persistence-and-undo ()
  "Ranges use inclusive input and preserve source identity and other store entries."
  (emacsvox-test--with-reading-store
    (emacsvox-test--with-aural-menu
      (setq buffer-file-name (expand-file-name "sample.log" directory))
      (let ((key (intern buffer-file-name)))
        (puthash key '((2 4)) emacsvox-speak-filter-table)
        (puthash 'other-mode '((8 10)) emacsvox-speak-filter-table)
        (emacsvox-test--open-reading-workflow #'emacsvox-settings-reading-columns)
        (dolist (bad '("0-2" "3-2" "1.5" "1-" "1,,2" "1," "(progn (error \"bad\"))"))
          (cl-letf (((symbol-function 'read-string) (lambda (&rest _) bad)))
            (should-error (emacsvox-settings-workflows--column-edit) :type 'user-error)))
        (should-not emacsvox-speak-filters-loaded-p)
        (should-not emacsvox-speak-line-column-filter)
        (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "1-2, 5")))
          (with-temp-buffer (emacsvox-settings-workflows--column-edit)))
        (should (equal emacsvox-speak-line-column-filter '((0 2) (4 5))))
        (should (equal (gethash key emacsvox-speak-filter-table) '((0 2) (4 5))))
        (should (memq #'emacsvox-speak-persist-filter-settings kill-emacs-hook))
        (should-not (file-exists-p emacsvox-speak-filter-persistent-store))
        (emacsvox-settings-workflows--column-direction)
        (should emacsvox-speak-line-invert-filter)
        (emacsvox-settings-workflows--column-disable)
        (should-not emacsvox-speak-line-column-filter)
        (emacsvox-settings-workflows--column-recall)
        (should (equal emacsvox-speak-line-column-filter '((0 2) (4 5))))
        (should emacsvox-speak-line-invert-filter)
        (let ((noninteractive nil)) (run-hooks 'kill-emacs-hook))
        (should (file-exists-p emacsvox-speak-filter-persistent-store))
        (emacsvox-settings-workflows--column-restore)
        (should-not (local-variable-p 'emacsvox-speak-line-column-filter))
        (should-not (local-variable-p 'emacsvox-speak-line-invert-filter))
        (should (equal (gethash key emacsvox-speak-filter-table) '((2 4))))
        (should (equal (gethash 'other-mode emacsvox-speak-filter-table) '((8 10))))
        (let ((noninteractive nil)) (run-hooks 'kill-emacs-hook))
        (setq emacsvox-speak-filter-table (make-hash-table) emacsvox-speak-filters-loaded-p nil)
        (emacsvox-speak-load-filter-settings)
        (should (equal (gethash key emacsvox-speak-filter-table) '((2 4))))
        (setq buffer-file-name (expand-file-name "renamed.log" directory))
        (should-error (emacsvox-settings-workflows--column-direction) :type 'user-error)
        (set-buffer-modified-p nil)))))

(ert-deftest emacsvox-settings-reading-columns-absent-empty-and-short-lines ()
  "Absent and explicitly empty stored ranges remain distinct; short lines retain legacy semantics."
  (emacsvox-test--with-reading-store
    (emacsvox-test--with-aural-menu
      (emacsvox-test--open-reading-workflow #'emacsvox-settings-reading-columns)
      (should-error (emacsvox-settings-workflows--column-recall) :type 'user-error)
      (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "")))
        (emacsvox-settings-workflows--column-edit))
      (should-not (gethash (intern (emacsvox-settings-workflows--column-key)) emacsvox-speak-filter-table 'absent))
      (emacsvox-settings-workflows--column-recall)
      (emacsvox-settings-workflows--column-restore)
      (should (eq 'absent (gethash (intern (emacsvox-settings-workflows--column-key)) emacsvox-speak-filter-table 'absent)))
      (let ((emacsvox-speak-line-column-filter (emacsvox-settings-workflows--column-parse "2-3, 5-9")))
        (dolist (invert '(nil t))
          (let ((line (emacsvox-speak-line-apply-column-filter (copy-sequence "a\tbcde") invert)))
            (should (equal line "a\tbcde"))
            (dotimes (index 6)
              (should (eq (get-text-property index 'personality line)
                          (when (if invert (not (memq index '(1 2))) (memq index '(1 2))) 'inaudible))))))))))

(ert-deftest emacsvox-settings-reading-chunks-source-syntax-and-recovery ()
  "Chunk choices retain other classes, change real boundaries, and recover mode scope."
  (emacsvox-test--with-reading-store
    (emacsvox-test--with-aural-menu
      (setq-local tts-chunk-separator-syntax ".)")
      (emacsvox-test--open-reading-workflow #'emacsvox-settings-reading-chunks)
      (with-temp-buffer (emacsvox-settings-workflows--chunk-words))
      (should (equal tts-chunk-separator-syntax ".)-"))
      (should (equal chunk-default (default-value 'tts-chunk-separator-syntax)))
      (dolist (case '((".)" "one two. ") (".)-" "one ")))
        ;; The actual boundary primitive uses the source mode's syntax table.
        (with-temp-buffer
          (insert "one two. three") (goto-char 1)
          (tts-move-across-a-chunk (car case) (concat "^" (car case)))
          (skip-syntax-forward "-")
          (should (equal (buffer-substring 1 (point)) (cadr case)))))
      (emacsvox-settings-workflows--chunk-clauses)
      (should (equal tts-chunk-separator-syntax ".)"))
      (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "^w")))
        (should-error (emacsvox-settings-workflows--chunk-edit) :type 'user-error))
      (should (equal tts-chunk-separator-syntax ".)"))
      (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "")))
        (emacsvox-settings-workflows--chunk-edit))
      (should (equal tts-chunk-separator-syntax ""))
      (emacsvox-settings-workflows--chunk-inherit)
      (should-not (local-variable-p 'tts-chunk-separator-syntax))
      (emacsvox-settings-workflows--chunk-restore)
      (should (local-variable-p 'tts-chunk-separator-syntax))
      (should (equal tts-chunk-separator-syntax ".)")))))

(ert-deftest emacsvox-settings-reading-workflow-preview-preserves-source ()
  "Actual line preview uses the captured point and preserves quiet, text and position."
  (emacsvox-test--with-aural-menu
    (let ((tts-speaker-process (make-pipe-process :name "reading-line-preview" :noquery t)) heard
          (before (buffer-string)))
      (unwind-protect
          (progn
            (setq-local tts-quiet t emacsvox-speak-line-column-filter '((0 2)))
            (goto-char (point-max))
            (cl-letf (((symbol-function 'emacsvox-aural-submit)
                       (lambda (text &rest _) (setq heard (list text (current-buffer) tts-quiet)))))
              (emacsvox-settings-workflows--reading-line-preview))
            (should (string-match-p "first item" (car heard)))
            (should (eq (get-text-property 0 'personality (car heard)) 'inaudible))
            (should (eq (nth 1 heard) source))
            (should-not (nth 2 heard))
            (should tts-quiet)
            (should (= (point) (point-max)))
            (should (equal before (buffer-string))))
        (delete-process tts-speaker-process)))))

(ert-deftest emacsvox-settings-reading-workflows-graphical-navigation-and-cancel ()
  "Real nested menus preserve parent scope, cancel input, and restore opening choices."
  (emacsvox-test--with-reading-store
    (emacsvox-test--with-settings
      (execute-kbd-macro (kbd "s g R a <down> <down>"))
      (should (equal (default-value 'tts-cleanup-repeats) '("-" "=")))
      (execute-kbd-macro (kbd "a C-g"))
      (execute-kbd-macro (kbd "a ~ RET x u q"))
      (should (equal (default-value 'tts-cleanup-repeats) '("-" "=")))
      (should (eq (oref transient--prefix command) 'emacsvox-settings-reading-controls))
      (execute-kbd-macro (kbd "f <down> <down> e C-g"))
      (should-not emacsvox-speak-filters-loaded-p)
      (execute-kbd-macro (kbd "e 1 - 2 RET v x r u q"))
      (should-not (buffer-local-value 'emacsvox-speak-line-column-filter source))
      (should (= 0 (hash-table-count emacsvox-speak-filter-table)))
      (execute-kbd-macro (kbd "s <down> <down>"))
      (let ((before (buffer-local-value 'tts-chunk-separator-syntax source)))
        (execute-kbd-macro (kbd "e C-g w"))
        (should (string-search "-" (buffer-local-value 'tts-chunk-separator-syntax source)))
        (execute-kbd-macro (kbd "u q"))
        (should (equal before (buffer-local-value 'tts-chunk-separator-syntax source))))
      (should (cdr (plist-get (emacsvox-aural-menu--context) :settings)))
      (should-not (file-exists-p custom-file))
      (should-not (file-exists-p emacsvox-speak-filter-persistent-store)))))

(ert-deftest emacsvox-settings-reading-workflows-search-then-edit ()
  "Search captures the same undo state as ordinary submenu entry."
  (emacsvox-test--with-reading-store
    (emacsvox-test--with-settings
      (let ((before (buffer-local-value 'tts-chunk-separator-syntax source)))
        (dolist (case '(("Repeat cleanup patterns" "x u q")
                        ("Column filtering for line speech" "e 1 - 2 RET u q")
                        ("Speech chunking and whitespace boundaries" "w u q")))
          (execute-kbd-macro (vconcat (kbd "/") (car case) (kbd "RET")))
          (execute-kbd-macro (kbd (cadr case)))
          (should (eq (oref transient--prefix command) 'emacsvox-aural-menu))
          (should (equal (default-value 'tts-cleanup-repeats) '("-" "=")))
          (should-not (buffer-local-value 'emacsvox-speak-line-column-filter source))
          (should (equal before (buffer-local-value 'tts-chunk-separator-syntax source)))
          (should (= 0 (hash-table-count emacsvox-speak-filter-table))))))))

(defmacro emacsvox-test--with-reading-defaults (&rest body)
  "Run BODY with isolated session reading defaults."
  (declare (indent 0) (debug t))
  `(let* ((options '(tts-character-scale tts-quiet tts-speak-nonprinting-chars tts-strip-octals))
          (defaults (mapcar (lambda (s) (cons s (default-value s))) options)))
     (unwind-protect
         (progn
           (set-default 'tts-character-scale 1.1)
           (dolist (option (cdr options)) (set-default option nil))
           ,@body)
       (dolist (entry defaults) (set-default (car entry) (cdr entry))))))

(ert-deftest emacsvox-settings-reading-controls-scope-and-nonprinting-precedence ()
  "Reading switches target the captured source and retain stripping precedence."
  (emacsvox-test--with-reading-defaults
    (emacsvox-test--with-aural-menu
      (let ((before (buffer-string)))
        (with-temp-buffer
          (setq-local tts-speak-nonprinting-chars nil tts-strip-octals nil tts-quiet t)
          (emacsvox-settings-workflows--nonprinting)
          (should (buffer-local-value 'tts-speak-nonprinting-chars source))
          (should-not (default-value 'tts-speak-nonprinting-chars))
          (should-not tts-speak-nonprinting-chars)
          (setcdr (plist-get context :settings) t)
          (emacsvox-settings-workflows--octals)
          (should (default-value 'tts-strip-octals))
          (should (buffer-local-value 'tts-strip-octals source))
          (should-not tts-strip-octals)
          (setcdr (plist-get context :settings) nil)
          (should (string-search "suppressed" (emacsvox-settings-workflows--nonprinting-label)))
          (let ((tts-speak-nonprinting-chars t) (tts-strip-octals t))
            (insert "\001é" (unibyte-string 233) "Z")
            (tts-fix-control-chars)
            (should (equal (buffer-string) "\001é Z")))
          (emacsvox-settings-workflows--restore-reading-speech)
          (should tts-quiet)
          (should-not (buffer-local-value 'tts-quiet source)))
        (should (equal before (buffer-string)))))))

(ert-deftest emacsvox-settings-reading-controls-character-validation-and-preview ()
  "Invalid input writes nothing; valid scaling and preview preserve captured scope."
  (emacsvox-test--with-reading-defaults
    (emacsvox-test--with-aural-menu
      (let ((tts-speaker-process (make-pipe-process :name "reading-scale-test" :noquery t))
            sent preview)
        (unwind-protect
            (cl-letf (((symbol-function 'tts--protocol-set-character-scale)
                       (lambda (value) (push (list (current-buffer) value) sent))))
              (dolist (invalid '(0 -1 4.1 "bad"))
                (cl-letf (((symbol-function 'emacsvox-aural-menu--read-number)
                           (lambda (&rest _) invalid)))
                  (should-error (emacsvox-settings-workflows--character-scale) :type 'user-error)))
              (should-not sent)
              (should-not (local-variable-p 'tts-character-scale source))
              (cl-letf (((symbol-function 'emacsvox-aural-menu--read-number)
                         (lambda (&rest _) 0.7)))
                (emacsvox-settings-workflows--character-scale))
              (should (equal sent (list (list source 0.7))))
              (should (= (default-value 'tts-character-scale) 1.1))
              (setq-local tts-quiet t)
              (setcdr (plist-get context :settings) t)
              (cl-letf (((symbol-function 'tts-letter)
                         (lambda (letter)
                           (setq preview (list letter (current-buffer) tts-character-scale tts-quiet)))))
                (emacsvox-settings-workflows--reading-preview))
              (should (equal preview (list "a" source 1.1 nil)))
              (should tts-quiet)
              (should (= tts-character-scale 0.7))
              (emacsvox-settings-workflows--character-scale 1)
              (should (< (abs (- tts-character-scale 1.2)) 0.00001))
              (should (= tts-character-scale (default-value 'tts-character-scale)))
              (emacsvox-settings-workflows--reading-inherit)
              (dolist (option options) (should-not (local-variable-p option source))))
          (delete-process tts-speaker-process))))))

(ert-deftest emacsvox-settings-reading-controls-graphical-quiet-and-restore ()
  "Quiet stays reversible through real menu navigation in both scopes."
  (emacsvox-test--with-reading-defaults
    (emacsvox-test--with-settings
      (let (heard)
        (cl-letf (((symbol-function 'emacsvox-aural-submit)
                   (lambda (text &rest _)
                     (should-not tts-quiet)
                     (push (substring-no-properties text) heard))))
          (execute-kbd-macro (kbd "s R Q"))
          (should (buffer-local-value 'tts-quiet source))
          (should-not (default-value 'tts-quiet))
          (execute-kbd-macro (kbd "<down> g Q"))
          (should (default-value 'tts-quiet))
          (should (buffer-local-value 'tts-quiet source))
          (setq heard nil)
          ;; Re-enter through the parent menus while the global default is quiet.
          (execute-kbd-macro (kbd "q q s R <down> r"))
          (should (cl-some (lambda (text) (string-search "Reading controls (session)" text)) heard))
          (should-not (default-value 'tts-quiet))
          (should-not (buffer-local-value 'tts-quiet source))
          (should-not (local-variable-p 'tts-quiet source))
          (execute-kbd-macro (kbd "n o"))
          (with-selected-window transient--window
            (should (string-search "suppressed by octal stripping" (buffer-string))))
          (execute-kbd-macro (kbd "g i"))
          (dolist (option options) (should-not (local-variable-p option source)))
          (should-not (file-exists-p custom-file)))))))

(ert-deftest emacsvox-settings-reading-controls-graphical-rate-and-cancel ()
  "Numeric edits retain focus, cancel safely and support shifted arrows."
  (emacsvox-test--with-reading-defaults
    (emacsvox-test--with-settings
      (let ((tts-speaker-process (make-pipe-process :name "reading-rate-gui" :noquery t)))
        (unwind-protect
            (cl-letf (((symbol-function 'tts--protocol-set-character-scale) #'ignore))
              (set-default 'tts-quiet t)
              (setq-local tts-quiet t)
              (let (quiet-in-minibuffer)
                (minibuffer-with-setup-hook
                    (lambda () (push (cons (current-buffer) tts-quiet) quiet-in-minibuffer))
                  (execute-kbd-macro (kbd "s R c 0 . 8 RET")))
                (should (equal (mapcar #'cdr quiet-in-minibuffer) '(nil)))
                (dolist (entry quiet-in-minibuffer)
                  (should-not (local-variable-p 'tts-quiet (car entry)))
                  (should (buffer-local-value 'tts-quiet (car entry)))))
              (should (default-value 'tts-quiet))
              (should (buffer-local-value 'tts-quiet source))
              (should (= (buffer-local-value 'tts-character-scale source) 0.8))
              (execute-kbd-macro (kbd "c C-g"))
              (should (= (buffer-local-value 'tts-character-scale source) 0.8))
              (with-selected-window transient--window
                (should (equal (oref (button-get (button-at (point)) 'button-data) key) "c")))
              (execute-kbd-macro (kbd "S-<right>"))
              (should (< (abs (- (buffer-local-value 'tts-character-scale source) 0.9)) 0.00001))
              (should (= (default-value 'tts-character-scale) 1.1))
              (should-not (file-exists-p custom-file)))
          (delete-process tts-speaker-process))))))

(ert-deftest emacsvox-settings-reading-customize-and-return ()
  "Advanced reading links preserve source scope and never apply on entry."
  (emacsvox-test--with-settings
    (require 'emacsvox-emoji)
    (require 'emacsvox-advice)
    (let* ((options '(tts-speech-rate-base tts-speech-rate-step
                      tts-punctuation-mode-policy-alist emacsvox-emoji-naming-enabled
                      emacsvox-emoji-greek-letters
                      emacsvox-emoji-approved-sequences emacsvox-emoji-maximum-count
                      emacsvox-emoji-custom-names tts-unicode-untouched-charsets
                      tts-unicode-character-replacement-alist
                      tts-unicode-name-transformation-rules-alist
                      emacsvox-speak-messages-filter emacsvox-speak-tooltips))
           (before (mapcar (lambda (symbol) (copy-tree (default-value symbol))) options)))
      (execute-kbd-macro (kbd "s A"))
      (dolist (entry '(("r" . "Predefined Speech Rates") ("p" . "Punctuation Policy")
                       ("e" . "Emoji Speech") ("u" . "Unicode Speech")
                       ("m" . "Message Speech")))
        (execute-kbd-macro (kbd (car entry)))
        (should (derived-mode-p 'Custom-mode))
        (should (string-search (cdr entry) (buffer-name)))
        (when (equal (car entry) "e")
          (goto-char (point-min))
          (should (search-forward "Emoji Greek Letters" nil t))
          (beginning-of-line)
          (when (looking-at "Show Value")
            (widget-button-press (point)))
          (should (string-search "Always name" (buffer-string))))
        (execute-kbd-macro (kbd "q"))
        (should (eq (oref transient--prefix command) 'emacsvox-settings-reading))
        (should (eq (emacsvox-aural-menu--source (emacsvox-aural-menu--context)) source))
        (with-selected-window transient--window
          (should (equal (oref (button-get (button-at (point)) 'button-data) key)
                         (car entry)))))
      (should (equal before (mapcar #'default-value options)))
      (should-not (file-exists-p custom-file))
      (execute-kbd-macro (kbd "q q"))
      (should (eq (oref transient--prefix command) 'emacsvox-aural-menu)))))

(ert-deftest emacsvox-settings-workflows-task-section-targets ()
  "Section arrows name their task and select its first action without applying."
  (emacsvox-test--with-settings
    (dolist (style '(continuous section-wrap section-stop))
      (let ((emacsvox-transient-navigation-style style)
            (emacsvox-transient-section-announcement-order 'by-movement)
            speech)
        (cl-letf (((symbol-function 'emacsvox-aural-submit)
                   (lambda (text &rest _) (push text speech))))
          (dolist (case '(("s p" 2 "Pronunciation editing" "e" emacsvox-aural-menu--pronunciations)
                          ("o" 2 "Output routing" "n" emacsvox-output-settings)
                          ("r" 1 "Feedback rules: save inside each editor" "o" emacsvox-settings-workflows--overrides)
                          ("j" nil "Finish" "q" transient-quit-one)))
            (execute-kbd-macro (kbd (car case)))
            ;; Transient can omit an empty conditional section. Navigate the
            ;; sections actually displayed, rather than counting that empty group.
            (dotimes (_ (or (nth 1 case)
                            (with-selected-window transient--window
                              (1- (length (emacsvox-transient--sections))))))
              (execute-kbd-macro (kbd "<right>")))
            (should (string-prefix-p (concat (nth 2 case) ".") (car speech)))
            (with-selected-window transient--window
              (let ((suffix (button-get (button-at (point)) 'button-data)))
                (should (equal (oref suffix key) (nth 3 case)))
                (should (eq (oref suffix command) (nth 4 case)))))
            (should (eq (emacsvox-aural-menu--source (emacsvox-aural-menu--context)) source))
            (should-not (file-exists-p custom-file))
            (execute-kbd-macro (kbd "C-q <f8>"))))))))

(ert-deftest emacsvox-settings-integrations-limit-shortcut-focus ()
  "Integration limits retain their invoking control after entry or cancellation."
  (dolist (case '((agent-shell "Agent automatic content limit" "a")
                  (notmuch "Notmuch per-field characters" "f")))
    (skip-unless (require (car case) nil t))
    (emacsvox-test--with-settings
      (execute-kbd-macro (vconcat (kbd "/") (nth 1 case) (kbd "RET")))
      (let* ((command (emacsvox-test--menu-focused-command))
             (option (nth 2 (emacsvox-settings-integrations--option command)))
             (old (default-value option))
             (properties (copy-tree (symbol-plist option))))
        (unwind-protect
            (progn
              (emacsvox-settings-test--select-key "q")
              (execute-kbd-macro (kbd (concat (nth 2 case) " C-a C-k 5 0 0 RET")))
              (should (= 500 (default-value option)))
              (should (eq command (emacsvox-test--menu-focused-command)))
              (emacsvox-settings-test--select-key "q")
              (let ((this-command command))
                (cl-letf (((symbol-function 'read-string)
                           (lambda (&rest _) (signal 'quit nil))))
                  (should (eq 'cancelled
                              (condition-case nil (call-interactively command)
                                (quit 'cancelled))))))
              (should (eq command (emacsvox-test--menu-focused-command)))
              (should (= 500 (default-value option)))
              (should-not (file-exists-p custom-file)))
          (set-default option old)
          (setplist option properties))))))

(ert-deftest emacsvox-tone-editor-linked-draft-help-and-bounds ()
  "Linked tone actions explain the parent draft and bounds without saving it."
  (dolist (route '("s Y l T" "s R w 1 t"))
    (emacsvox-test--with-settings
      (execute-kbd-macro (kbd route))
      (let ((before (copy-tree emacsvox-aural-user-rules)) speech)
        (emacsvox-settings-test--select-key "W")
        (cl-letf (((symbol-function 'emacsvox-aural-submit)
                   (lambda (text &rest _) (push text speech))))
          (execute-kbd-macro (kbd "C-c l")))
        (should (string-search "draft" (car speech)))
        (should-not (string-search "persistence mechanism" (car speech)))
        (should (string-search "does not write saved preferences"
                               (documentation 'emacsvox-tone-editor--save t)))
        (execute-kbd-macro (kbd "p 5 0 RET"))
        (setq speech nil)
        (cl-letf (((symbol-function 'emacsvox-aural-submit)
                   (lambda (text &rest _) (push text speech))))
          (execute-kbd-macro (kbd "S-<left>")))
        (should (equal '("Minimum. 50 Hz") speech))
        (execute-kbd-macro (kbd "W"))
        (should (equal before emacsvox-aural-user-rules))
        (should-not (file-exists-p custom-file))
        (if (string-prefix-p "s Y" route)
            (should (= 50 (plist-get (emacsvox-tree-settings--tone-read) :pitch)))
          (should (= 50 (plist-get (plist-get (emacsvox-reading-settings--values) :first-tone) :pitch))))))))

(ert-deftest emacsvox-settings-editors-open-settings-with-source ()
  "Editor h opens Transient with the captured item, never the old Home buffer."
  (emacsvox-test--with-settings
    (dolist (path '("D d" "r h" "r o" "r s" "p p" "v p" "o p"))
      (execute-kbd-macro (kbd path))
      (should (emacsvox-aural-ui-interface-buffer-p))
      (let ((editor (current-buffer)))
        (should (eq (key-binding (kbd "h")) 'emacsvox-aural-menu))
        (cl-letf (((symbol-function 'emacsvox-aural)
                   (lambda () (interactive) (error "Unexpected Home entry"))))
          (execute-kbd-macro (kbd "h")))
        (should (eq (oref transient--prefix command) 'emacsvox-aural-menu))
        (let ((context (emacsvox-aural-menu--context)))
          (should (eq (plist-get context :source) source))
          (should (= (plist-get context :position) 3)))
        (execute-kbd-macro (kbd "q"))
        (should (eq (current-buffer) editor))
        (execute-kbd-macro (kbd "q"))
        (should
         (eq (oref transient--prefix command)
             (cdr (assoc (substring path 0 1)
                         '(("D" . emacsvox-settings-diagnostics)
                           ("r" . emacsvox-settings-presentation)
                           ("p" . emacsvox-settings-setups)
                           ("v" . emacsvox-aural-menu-voices)
                           ("o" . emacsvox-aural-menu-sounds))))))
        ;; Re-enter from the original source for the next independent route.
        (when transient--prefix (execute-kbd-macro (kbd "C-q")))
        (switch-to-buffer source)
        (execute-kbd-macro (kbd "<f8>"))))
    (should-not (file-exists-p custom-file))))

(ert-deftest emacsvox-settings-diagnostics-inspect-and-return ()
  "Reports and Customize return directly, preserving scope and selected entry."
  (emacsvox-test--with-settings
    (let ((emacsvox-aural-diagnostic-log-file nil)
          (before (emacsvox-aural-read-user-data)))
      (execute-kbd-macro (kbd "D"))
      (dolist (entry '(("d" emacsvox-aural-doctor-mode emacsvox-settings-workflows--doctor)
                       ("s" help-mode emacsvox-settings-workflows--spatial)
                       ("A" Custom-mode emacsvox-settings-workflows--diagnostic-options)))
        (execute-kbd-macro (kbd (car entry)))
        (should (derived-mode-p (nth 1 entry)))
        (execute-kbd-macro (kbd "q"))
        (should (eq (oref transient--prefix command) 'emacsvox-settings-diagnostics))
        (should (eq (emacsvox-aural-menu--source (emacsvox-aural-menu--context)) source))
        (with-selected-window transient--window
          (should (eq (oref (button-get (button-at (point)) 'button-data) command)
                      (nth 2 entry)))))
      (should-not emacsvox-aural-diagnostic-log-file)
      (should-not (file-exists-p custom-file))
      (should (equal before (emacsvox-aural-read-user-data)))
      (execute-kbd-macro (kbd "q q"))
      (should (eq (current-buffer) source))
      (should (= (point) 3)))))

(ert-deftest emacsvox-settings-diagnostics-enter-activation ()
  "Both Enter events open the selected report and q restores its selection."
  (emacsvox-test--with-settings
    (execute-kbd-macro (kbd "D"))
    (dolist (key '("RET" "<return>"))
      (with-selected-window transient--window
        (transient--goto-button
         (transient-suffix-object 'emacsvox-settings-workflows--doctor)))
      (execute-kbd-macro (kbd key))
      (should (derived-mode-p 'emacsvox-aural-doctor-mode))
      (execute-kbd-macro (kbd "q <down>"))
      (execute-kbd-macro (kbd key))
      (should (derived-mode-p 'help-mode))
      (execute-kbd-macro (kbd "q"))
      (should (eq (oref transient--prefix command) 'emacsvox-settings-diagnostics))
      (with-selected-window transient--window
        (should (eq (oref (button-get (button-at (point)) 'button-data) command)
                    'emacsvox-settings-workflows--spatial)))
      (execute-kbd-macro (kbd "<up>")))))

(ert-deftest emacsvox-settings-diagnostics-help-does-not-capture-later-help ()
  "Reusing the report's Help buffer preserves Transient's normal Help return."
  (emacsvox-test--with-settings
    (execute-kbd-macro (kbd "D s q q ? s"))
    (should (derived-mode-p 'help-mode))
    (execute-kbd-macro (kbd "q"))
    (should (eq (oref transient--prefix command) 'emacsvox-aural-menu))))

(ert-deftest emacsvox-settings-diagnostics-speech-status-returns-to-item ()
  "The report retains the original buffer and the Diagnostics selection."
  (emacsvox-test--with-settings
    (with-current-buffer source (setq-local tts-punctuation-mode-override 'most))
    (execute-kbd-macro (kbd "D v"))
    (should (derived-mode-p 'emacsvox-speech-status-mode))
    (should (eq emacsvox-aural-ui-source-buffer source))
    (should (string-match-p "Punctuation most" (buffer-string)))
    (execute-kbd-macro (kbd "<down> SPC g q"))
    (should (eq (oref transient--prefix command) 'emacsvox-settings-diagnostics))
    (with-selected-window transient--window
      (should (eq (oref (button-get (button-at (point)) 'button-data) command)
                  'emacsvox-settings-workflows--speech-status)))
    (execute-kbd-macro (kbd "q q"))
    (should (eq (current-buffer) source))))

(ert-deftest emacsvox-settings-diagnostics-retained-output ()
  "Both retained server buffers keep their contents and original maps on return."
  (emacsvox-test--with-settings
    (execute-kbd-macro (kbd "D"))
    (dolist (entry '(("m" "Speaker") ("n" "Notify")))
      (let* ((buffer (tts--diagnostic-buffer (cadr entry) t))
             (map (buffer-local-value 'major-mode buffer)))
        (unwind-protect
            (progn
              (with-current-buffer buffer (insert "retained diagnostic output"))
              (execute-kbd-macro (kbd (car entry)))
              (should (eq (current-buffer) buffer))
              (should (equal (buffer-string) "retained diagnostic output"))
              (execute-kbd-macro (kbd "q"))
              (should (eq (oref transient--prefix command) 'emacsvox-settings-diagnostics))
              (with-current-buffer buffer
                (should (eq major-mode map))
                (should-not (local-key-binding (kbd "q")))))
          (when (buffer-live-p buffer) (kill-buffer buffer)))))))

(ert-deftest emacsvox-settings-diagnostics-logging-is-explicit ()
  "Browsing does not log; activation toggles session logging without saving."
  (emacsvox-test--with-settings
    (let ((emacsvox-aural-diagnostic-log-file nil)
          (emacsvox-aural--diagnostic-log-toggle-file
           (expand-file-name "speech.log" (file-name-directory custom-file))))
      (execute-kbd-macro (kbd "D <down> <up>"))
      (should-not (file-exists-p emacsvox-aural--diagnostic-log-toggle-file))
      (execute-kbd-macro (kbd "l"))
      (should (equal emacsvox-aural-diagnostic-log-file
                     emacsvox-aural--diagnostic-log-toggle-file))
      (should (file-exists-p emacsvox-aural-diagnostic-log-file))
      (execute-kbd-macro (kbd "l"))
      (should-not emacsvox-aural-diagnostic-log-file)
      (should-not (file-exists-p custom-file)))))

(ert-deftest emacsvox-settings-context-shortcut-and-return ()
  "The real prefix binding captures the current buffer and q closes its menu."
  (require 'emacsvox-keymap)
  (emacsvox-test--with-settings
    (execute-kbd-macro (kbd "C-q"))
    (should (eq (lookup-key emacsvox-keymap (kbd "S")) 'emacsvox-settings-for-buffer))
    (dolist (mode '(text-mode comint-mode))
      (with-current-buffer source (funcall mode))
      (execute-kbd-macro (kbd "C-e S"))
      (should (eq (oref transient--prefix command)
                  (if (eq mode 'comint-mode) 'emacsvox-settings-integrations--comint
                    'emacsvox-settings-buffer)))
      (should (eq (emacsvox-aural-menu--source (emacsvox-aural-menu--context)) source))
      (execute-kbd-macro (kbd "q"))
      (should-not transient--prefix)
      (should-not transient--stack)
      (should (eq (current-buffer) source)))
    (should-not (file-exists-p custom-file))))

(ert-deftest emacsvox-settings-context-close-announces-source ()
  "Direct exits announce the restored buffer once; nested Back stays in the menu."
  (skip-unless (require 'eat nil t))
  (require 'emacsvox-eat)
  (require 'org)
  (emacsvox-test--with-settings
   (execute-kbd-macro (kbd "C-q"))
   (let (closed)
     (cl-letf (((symbol-function 'emacsvox-aural-submit)
                (lambda (text &rest args)
                  (when (memq 'command-menu-closed
                              (plist-get (plist-get args :facts) :events))
                    (push (cons text args) closed)))))
       (dolist (mode '(text-mode comint-mode eat-mode org-mode))
         (with-current-buffer source (funcall mode))
         (dolist (key '("q" "C-g" "C-q"))
           (ert-info ((format "Mode %S, exit %s" mode key))
             (execute-kbd-macro (kbd "C-e S"))
             (setq closed nil)
             (execute-kbd-macro (kbd key))
             (should-not transient--prefix)
             (should (eq (current-buffer) source))
             (should (= (length closed) 1))
             (should (string-prefix-p (buffer-name source) (caar closed)))
             (let ((args (cdar closed)))
               (should (eq (plist-get args :interruption-policy) 'lane))
               (should (equal
                        (mapcar #'emacsvox-aural-compatibility-action-value
                                (plist-get args :compatibility-actions))
                        '(close-object)))))))
       (with-current-buffer source (eat-mode))
       (execute-kbd-macro (kbd "C-e S p"))
       (setq closed nil)
       (execute-kbd-macro (kbd "q"))
       (should (eq (oref transient--prefix command) 'emacsvox-settings-integrations--eat))
       (should-not closed)
       (execute-kbd-macro (kbd "c ["))
       (should (eq (plist-get (emacsvox-line-cues--current) :kind) 'starts-offscreen))
       (execute-kbd-macro (kbd "q q"))
       (should (eq (oref transient--prefix command) 'emacsvox-settings-integrations--eat))
       (should-not closed)
       (execute-kbd-macro (kbd "q"))
       (should (= (length closed) 1))
       (execute-kbd-macro (kbd "C-e H j c"))
       (setq closed nil)
       (execute-kbd-macro (kbd "q"))
       (should (eq (oref transient--prefix command) 'emacsvox-settings-integrations))
       (should-not closed)))))

(ert-deftest emacsvox-settings-workflows-feedback-draft-return ()
  "A guided draft previews without saving and returns to its exact menu entry."
  (emacsvox-test--with-settings
    (let* ((facts '(:role heading :content "Example heading"))
           (context '(:mode org-mode :occasion navigation))
           (render (emacsvox-aural-resolve-active facts context))
           (concrete (emacsvox-aural-compile-plan render facts context))
           editor)
      (cl-letf (((symbol-function 'emacsvox-aural-tools--remap-source-input)
                 (lambda (&optional _)
                   (list :source source :facts facts :context context :render render :concrete concrete))))
        (execute-kbd-macro (kbd "f c")))
      (setq editor (current-buffer))
      (unwind-protect
          (progn
            (should (derived-mode-p 'emacsvox-aural-change-feedback-mode))
            (emacsvox-test--guided-choose "Change the content voice" "bolden")
            (should (emacsvox-test--guided-proposed))
            (should-not emacsvox-aural-user-rules)
            (execute-kbd-macro (kbd "q q q"))
            (should (eq (oref transient--prefix command) 'emacsvox-settings-feedback))
            (with-selected-window transient--window
              (should (eq (oref (button-get (button-at (point)) 'button-data) command)
                          'emacsvox-settings-workflows--change)))
            (should (buffer-local-value 'emacsvox-aural-change-feedback-render editor))
            (execute-kbd-macro (kbd "q q"))
            (should (eq (current-buffer) source))
            (should (= (point) 3)))
        (when (buffer-live-p editor) (kill-buffer editor))))))

(ert-deftest emacsvox-settings-workflows-reject-replaced-item ()
  "Captured-item editing rejects replaced source content before opening a draft."
  (emacsvox-test--with-settings
    (execute-kbd-macro (kbd "f"))
    (with-current-buffer source (erase-buffer) (insert "replacement"))
    (should-error (emacsvox-settings-workflows--change) :type 'user-error)))
(ert-deftest emacsvox-settings-workflows-presentation-references-return ()
  "Both reference views use the captured source and return without changing rules."
  (emacsvox-test--with-settings
    (let ((before (emacsvox-aural-read-user-data)))
      (execute-kbd-macro (kbd "r"))
      (dolist (entry '(("o" emacsvox-aural-overrides-mode emacsvox-settings-workflows--overrides)
                       ("h" emacsvox-aural-semantics-mode emacsvox-settings-workflows--semantics)))
        (execute-kbd-macro (kbd (car entry)))
        (should (derived-mode-p (nth 1 entry)))
        (should (eq (emacsvox-aural-inspection-source-buffer) source))
        (execute-kbd-macro (kbd "q"))
        (should (eq (oref transient--prefix command) 'emacsvox-settings-presentation))
        (with-selected-window transient--window
          (should (eq (oref (button-get (button-at (point)) 'button-data) command)
                      (nth 2 entry)))))
      (should (equal before (emacsvox-aural-read-user-data)))
      (should-not (file-exists-p custom-file)))))

(ert-deftest emacsvox-settings-workflows-training-before-first-use ()
  "Report training as off before its module has initialized the mode."
  (cl-letf (((symbol-value 'emacsvox-aural-training-mode)))
    (makunbound 'emacsvox-aural-training-mode)
    (should (string-suffix-p "off" (emacsvox-settings-workflows--training-label)))
    (should-not (boundp 'emacsvox-aural-training-mode))))

(ert-deftest emacsvox-settings-workflows-training-is-explicit-and-temporary ()
  "Training navigation is passive; activation installs and removes its hooks."
  (emacsvox-test--with-settings
    (unwind-protect
        (progn
          (execute-kbd-macro (kbd "r <down> <up>"))
          (should-not emacsvox-aural-training-mode)
          (execute-kbd-macro (kbd "t"))
          (should emacsvox-aural-training-mode)
          (should (memq 'emacsvox-aural-explanation--training-presented
                        emacsvox-aural-plan-presented-hook))
          (execute-kbd-macro (kbd "t"))
          (should-not emacsvox-aural-training-mode)
          (should-not (memq 'emacsvox-aural-explanation--training-presented
                            emacsvox-aural-plan-presented-hook))
          (should-not (file-exists-p custom-file)))
      (emacsvox-aural-training-mode -1))))

(ert-deftest emacsvox-settings-workflows-tune-retains-draft-and-source ()
  "Contextual tuning preserves source text, a changed draft, and return focus."
  (emacsvox-test--with-settings
    (emacsvox-test--with-voice-editor
      (let ((before (emacsvox-aural-read-user-data)) seen)
        (cl-letf (((symbol-function 'emacsvox-aural-tools--remap-source-input)
                   (lambda (&rest _)
                     (setq seen (list (current-buffer) (point)))
                     (list :source source :facts '(:content "Captured heading"))))
                  ((symbol-function 'emacsvox-aural-change-feedback--named-voice)
                   (lambda (_) '(reading-owned bolden))))
          (execute-kbd-macro (kbd "f t")))
        (should (equal seen (list source 3)))
        (should (derived-mode-p 'emacsvox-aural-voice-editor-mode))
        (should (equal (emacsvox-aural-voice-editor--get :text) "Captured heading"))
        (should (eq (emacsvox-aural-voice-editor--get :voice) 'bolden))
        (emacsvox-aural-voice-editor--put :automatic-sample nil)
        (emacsvox-aural-voice-editor--set 'average-pitch 7)
        (let ((editor (current-buffer)))
          (execute-kbd-macro (kbd "h"))
          (should (eq (oref transient--prefix command) 'emacsvox-aural-menu))
          (should (eq (plist-get (emacsvox-aural-menu--context) :source) source))
          (execute-kbd-macro (kbd "q"))
          (should (eq (current-buffer) editor)))
        (let ((draft (emacsvox-aural-voice-editor--draft)))
          (cl-letf (((symbol-function 'completing-read)
                     (lambda (&rest _) "Continue editing")))
            (execute-kbd-macro (kbd "q")))
          (should (derived-mode-p 'emacsvox-aural-voice-editor-mode))
          (should emacsvox-aural-ui--return-function)
          (cl-letf (((symbol-function 'completing-read)
                     (lambda (&rest _) "Keep draft and return")))
            (execute-kbd-macro (kbd "q")))
          (should (eq (oref transient--prefix command) 'emacsvox-settings-feedback))
          (with-selected-window transient--window
            (should (eq (oref (button-get (button-at (point)) 'button-data) command)
                        'emacsvox-settings-workflows--tune)))
          (should (emacsvox-aural-voice-drafts--dirty-fields draft))
          (execute-kbd-macro (kbd "q p d"))
          (should (derived-mode-p 'emacsvox-aural-voice-editor-mode))
          (should (eq (emacsvox-aural-voice-editor--draft) draft))
          (cl-letf (((symbol-function 'completing-read)
                     (lambda (&rest _) "Keep draft and return")))
            (execute-kbd-macro (kbd "q")))
          (should (eq (oref transient--prefix command) 'emacsvox-settings-setups))
          (with-selected-window transient--window
            (should (eq (oref (button-get (button-at (point)) 'button-data) command)
                        'emacsvox-settings-workflows--drafts))))
        (should (equal before (emacsvox-aural-read-user-data)))
        (should-not requests)))))

(ert-deftest emacsvox-settings-workflows-rule-scopes-and-return ()
  "Each rule route owns its advertised scope and returns to its exact entry."
  (emacsvox-test--with-settings
    (execute-kbd-macro (kbd "r"))
    (dolist (entry '(("p" personal emacsvox-settings-workflows--personal)
                     ("s" session emacsvox-settings-workflows--session)
                     ("b" buffer emacsvox-settings-workflows--buffer)))
      (execute-kbd-macro (kbd (car entry)))
      (should (derived-mode-p 'emacsvox-aural-scheme-editor-mode))
      (should (eq emacsvox-aural-editor-scope (cadr entry)))
      (should (eq emacsvox-aural-editor-target source))
      (execute-kbd-macro (kbd "q"))
      (should (eq (oref transient--prefix command) 'emacsvox-settings-presentation))
      (with-selected-window transient--window
        (should (eq (oref (button-get (button-at (point)) 'button-data) command)
                    (nth 2 entry)))))
    (should-not (file-exists-p custom-file))))

(ert-deftest emacsvox-settings-workflows-face-save-is-explicit ()
  "Face feedback changes immediately; only the explicit save writes Customize."
  (emacsvox-test--with-settings
    (let ((emacsvox-aural-face-presentation-enabled t))
      (execute-kbd-macro (kbd "r v"))
      (should-not emacsvox-aural-face-presentation-enabled)
      (should-not (file-exists-p custom-file))
      (execute-kbd-macro (kbd "w"))
      (should (file-exists-p custom-file))
      (with-temp-buffer
        (insert-file-contents custom-file)
        (should (search-forward "emacsvox-aural-face-presentation-enabled nil" nil t))))))

(ert-deftest emacsvox-settings-workflows-setups-return-without-activation ()
  "Opening profile and palette managers changes no setup or persistent data."
  (emacsvox-test--with-settings
    (let ((before (emacsvox-aural-read-user-data)))
      (execute-kbd-macro (kbd "p p"))
      (should (derived-mode-p 'emacsvox-aural-profiles-mode))
      (execute-kbd-macro (kbd "q"))
      (should (eq (oref transient--prefix command) 'emacsvox-settings-setups))
      (execute-kbd-macro (kbd "v"))
      (should (derived-mode-p 'emacsvox-aural-voice-palettes-mode))
      (should (eq (key-binding (kbd "i")) 'emacsvox-aural-voice-palettes-import))
      (should (eq (key-binding (kbd "w")) 'emacsvox-aural-voice-palettes-export))
      (should (eq (key-binding (kbd "W")) 'emacsvox-aural-voice-palettes-backup))
      (should (eq (key-binding (kbd "R")) 'emacsvox-aural-voice-palettes-reset-entry))
      (execute-kbd-macro (kbd "q"))
      (with-selected-window transient--window
        (should (eq (oref (button-get (button-at (point)) 'button-data) command)
                    'emacsvox-settings-workflows--palettes)))
      (should (equal before (emacsvox-aural-read-user-data)))
      (should-not (file-exists-p custom-file)))))

(ert-deftest emacsvox-settings-workflows-cancel-draft-chooser ()
  "Cancelling a choice among retained drafts restores Saved setups unchanged."
  (emacsvox-test--with-settings
    (let ((first (generate-new-buffer " *first retained draft*"))
          (second (generate-new-buffer " *second retained draft*")))
      (unwind-protect
          (cl-letf (((symbol-function 'emacsvox-aural-home--pending-drafts)
                     (lambda () (list first second))))
            (execute-kbd-macro (kbd "p"))
            (condition-case nil (execute-kbd-macro (kbd "d C-g")) (quit nil))
            (should (eq (oref transient--prefix command) 'emacsvox-settings-setups))
            (should-not (get-buffer-window first))
            (should-not (get-buffer-window second))
            (should-not (file-exists-p custom-file)))
        (kill-buffer first)
        (kill-buffer second)))))

(ert-deftest emacsvox-settings-workflows-no-drafts-keeps-menu ()
  "An empty draft registry reports the absence without opening Home or saving."
  (emacsvox-test--with-settings
    (execute-kbd-macro (kbd "p"))
    (cl-letf (((symbol-function 'emacsvox-aural-home--pending-drafts) (lambda () nil)))
      (should-error (emacsvox-settings-workflows--drafts) :type 'user-error))
    (should (eq (oref transient--prefix command) 'emacsvox-settings-setups))
    (should-not (file-exists-p custom-file))))

(ert-deftest emacsvox-settings-integrations-comint-is-local ()
  "The terminal control uses the captured buffer and cannot save a global default."
  (emacsvox-test--with-settings
    (require 'emacsvox-comint)
    (let ((before (default-value 'emacsvox-comint-autospeak)))
      (with-current-buffer source (comint-mode) (setq-local emacsvox-comint-autospeak nil))
      (execute-kbd-macro (kbd "j s"))
      (should (buffer-local-value 'emacsvox-comint-autospeak source))
      (should (eq before (default-value 'emacsvox-comint-autospeak)))
      (should-not (file-exists-p custom-file))
      (execute-kbd-macro (kbd "q q"))
      (should (eq (current-buffer) source)))))

(ert-deftest emacsvox-settings-integrations-customize-and-context ()
  "Integration discovery uses the actual source and returns from its Custom group."
  (emacsvox-test--with-settings
    (require 'org)
    (with-current-buffer source (org-mode))
    (execute-kbd-macro (kbd ". j"))
    (should (eq (emacsvox-settings-integrations--kind) 'org))
    (execute-kbd-macro (kbd "c A"))
    (should (derived-mode-p 'Custom-mode))
    (should (save-excursion (goto-char (point-min))
                           (search-forward "Table After Movement Function" nil t)))
    (execute-kbd-macro (kbd "q q q"))
    (should (eq (oref transient--prefix command) 'emacsvox-settings-buffer))
    (should-not (file-exists-p custom-file))))

(ert-deftest emacsvox-settings-integrations-comint-menu-navigation ()
  "Arrows speak current values; Enter changes only the captured shell buffer."
  (emacsvox-test--with-settings
    (require 'emacsvox-comint)
    (let ((autospeak-default (default-value 'emacsvox-comint-autospeak))
          (monitor-default (default-value 'emacsvox-comint-output-monitor))
          (other (generate-new-buffer " *other-comint*"))
          spoken)
      (unwind-protect
          (progn
            (with-current-buffer other
              (comint-mode)
              (setq-local emacsvox-comint-autospeak nil
                          emacsvox-comint-output-monitor nil))
            (with-current-buffer source
              (shell-mode)
              (setq-local emacsvox-comint-autospeak nil
                          emacsvox-comint-output-monitor nil))
            (cl-letf (((symbol-function 'emacsvox-aural-submit)
                       (lambda (text &rest _) (when (stringp text) (push text spoken)))))
              (execute-kbd-macro (kbd ". j c"))
              (should (eq (oref transient--prefix command)
                          'emacsvox-settings-integrations--comint))
              (should (seq-some (lambda (text) (string-match-p "this buffer, temporary" text)) spoken))
              (should-not (buffer-local-value 'emacsvox-comint-autospeak source))
              (with-selected-window transient--window
                (transient--goto-button
                 (transient-suffix-object 'emacsvox-settings-integrations--comint-autospeak)))
              (setq spoken nil)
              (execute-kbd-macro (kbd "<down>"))
              (should (string-match-p "Background monitoring.*off.*b" (car spoken)))
              (should-not (buffer-local-value 'emacsvox-comint-output-monitor source))
              (execute-kbd-macro (kbd "RET"))
              (should (buffer-local-value 'emacsvox-comint-output-monitor source))
              (should-not (buffer-local-value 'emacsvox-comint-autospeak source))
              (execute-kbd-macro (kbd "<up>"))
              (should (string-match-p "Automatic output speech: off.*s" (car spoken)))
              (execute-kbd-macro (kbd "RET"))
              (should (buffer-local-value 'emacsvox-comint-autospeak source))
              (execute-kbd-macro (kbd "<down>"))
              (should (string-match-p "Background monitoring.*on.*b" (car spoken))))
            (should (eq autospeak-default (default-value 'emacsvox-comint-autospeak)))
            (should (eq monitor-default (default-value 'emacsvox-comint-output-monitor)))
            (should-not (buffer-local-value 'emacsvox-comint-autospeak other))
            (should-not (buffer-local-value 'emacsvox-comint-output-monitor other))
            (should-not (file-exists-p custom-file))
            (execute-kbd-macro (kbd "q"))
            (should (eq (oref transient--prefix command) 'emacsvox-settings-integrations))
            (with-selected-window transient--window
              (should (equal (oref (button-get (button-at (point)) 'button-data) key) "c")))
            (execute-kbd-macro (kbd "q q q"))
            (should (eq (current-buffer) source))
            (should (= (point) 3)))
        (kill-buffer other)))))

(ert-deftest emacsvox-settings-integrations-comint-chooser-and-cancel ()
  "The chooser preserves the source and returns to its entry, including cancel."
  (emacsvox-test--with-settings
    (require 'emacsvox-comint)
    (with-current-buffer source
      (comint-mode)
      (setq-local emacsvox-comint-autospeak nil emacsvox-comint-output-monitor nil))
    (execute-kbd-macro (kbd "j a S h e l l / c o m i n t RET"))
    (should (eq (oref transient--prefix command) 'emacsvox-settings-integrations--comint))
    (should-not (buffer-local-value 'emacsvox-comint-output-monitor source))
    (let ((current-prefix-arg '(4))
          (before (default-value 'emacsvox-comint-output-monitor))
          (tts-speaker-process (make-pipe-process :name "comint-menu-test" :noquery t))
          synced)
      (unwind-protect
          (cl-letf (((symbol-function 'tts--protocol-sync)
                     (lambda () (setq synced (current-buffer)))))
            (emacsvox-settings-integrations--comint-monitor)
            (should (eq synced source))
            (should (eq before (default-value 'emacsvox-comint-output-monitor))))
        (delete-process tts-speaker-process)))
    (should (buffer-local-value 'emacsvox-comint-output-monitor source))
    (execute-kbd-macro (kbd "q"))
    (should (eq (oref transient--prefix command) 'emacsvox-settings-integrations))
    (with-selected-window transient--window
      (should (equal (oref (button-get (button-at (point)) 'button-data) key) "a")))
    (condition-case nil (execute-kbd-macro (kbd "a C-g")) (quit nil))
    (should (eq (oref transient--prefix command) 'emacsvox-settings-integrations))
    (with-selected-window transient--window
      (should (equal (oref (button-get (button-at (point)) 'button-data) key) "a")))
    (should-not (file-exists-p custom-file))))

(ert-deftest emacsvox-settings-integrations-comint-unavailable ()
  "Discovery outside Comint explains the missing source without changing it."
  (emacsvox-test--with-settings
    (execute-kbd-macro (kbd "j"))
    (should (string-match-p "use a to choose" (emacsvox-settings-integrations--current-label)))
    (execute-kbd-macro (kbd "a S h e l l / c o m i n t RET"))
    (should (eq (oref transient--prefix command) 'emacsvox-settings-integrations--comint))
    (let ((text (emacsvox-transient--choice-text
                 (transient-suffix-object 'emacsvox-settings-integrations--comint-autospeak))))
      (should (string-match-p "open from a shell or Comint buffer" text))
      (should (string-match-p "Unavailable" text)))
    (should-error (emacsvox-settings-integrations--comint-autospeak) :type 'user-error)
    (should-error (emacsvox-settings-integrations--comint-monitor) :type 'user-error)
    (should-not (local-variable-p 'emacsvox-comint-autospeak source))
    (should-not (local-variable-p 'emacsvox-comint-output-monitor source))
    (execute-kbd-macro (kbd "q q q"))
    (should (eq (current-buffer) source))
    (should-not (file-exists-p custom-file))))

(ert-deftest emacsvox-settings-integrations-comint-search ()
  "Search selects a shell control without activating it and preserves its source."
  (emacsvox-test--with-settings
    (require 'emacsvox-comint)
    (with-current-buffer source
      (comint-mode)
      (setq-local emacsvox-comint-autospeak nil emacsvox-comint-output-monitor nil))
    (execute-kbd-macro (kbd "/ m o n i t o r i n g RET"))
    (should (eq (oref transient--prefix command) 'emacsvox-settings-integrations--comint))
    (with-selected-window transient--window
      (should (equal (oref (button-get (button-at (point)) 'button-data) key) "b")))
    (should-not (buffer-local-value 'emacsvox-comint-output-monitor source))
    (execute-kbd-macro (kbd "RET"))
    (should (buffer-local-value 'emacsvox-comint-output-monitor source))
    (should-not (buffer-local-value 'emacsvox-comint-autospeak source))
    (execute-kbd-macro (kbd "q"))
    (should (eq (oref transient--prefix command) 'emacsvox-aural-menu))
    (with-selected-window transient--window
      (should (equal (oref (button-get (button-at (point)) 'button-data) key) "/")))
    (should-not (file-exists-p custom-file))))

(ert-deftest emacsvox-settings-integrations-all-and-unavailable-control ()
  "All integrations is usable outside an integration; unrelated controls refuse."
  (emacsvox-test--with-settings
    (execute-kbd-macro (kbd "j"))
    (should-not (emacsvox-settings-integrations--control-p))
    (should-error (emacsvox-settings-integrations--control) :type 'user-error)
    (execute-kbd-macro (kbd "a O r g SPC t a b l e s RET A"))
    (should (derived-mode-p 'Custom-mode))
    (execute-kbd-macro (kbd "q q"))
    (should (eq (oref transient--prefix command) 'emacsvox-settings-integrations))
    (should-not (file-exists-p custom-file))))

(ert-deftest emacsvox-settings-eat-application-profile-shortcut ()
  "Browse and cancel from EAT, then select and restore a local profile."
  (skip-unless (require 'eat nil t))
  (require 'emacsvox-eat)
  (emacsvox-test--with-settings
    (execute-kbd-macro (kbd "C-q"))
    (eat-mode)
    (let (spoken)
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (lambda (text &rest _) (when (stringp text) (push text spoken)))))
        (execute-kbd-macro (kbd "C-e q a"))
        (should (string-match-p "Automatic.*Terminal.*selected" (car spoken)))
        (execute-kbd-macro (kbd "<up>"))
        (should (string-match-p "Vim.*command results" (car spoken)))
        (should (eq (buffer-local-value 'emacsvox-eat-application-profile source) 'terminal))
        (execute-kbd-macro (kbd "q"))
        (should (eq (current-buffer) source))
        (should (eq emacsvox-terminal--profile-choice 'automatic))
        (execute-kbd-macro (kbd "C-e q a <up> RET"))
        (should (eq (current-buffer) source))
        (should (eq emacsvox-eat-application-profile 'vim))
        (should (eq emacsvox-terminal--profile-choice 'vim))
        (should (eq (default-value 'emacsvox-eat-application-profile) 'terminal))
        (execute-kbd-macro (kbd "C-e q a"))
        (should (string-match-p "Vim.*selected" (car spoken)))
        (execute-kbd-macro (kbd "<up> RET"))
        (should (eq emacsvox-eat-application-profile 'terminal))
        (should (eq emacsvox-terminal--profile-choice 'terminal))
        (execute-kbd-macro (kbd "C-e q a 3 C-e q a <down>"))
        (should (string-match-p "Nano.*search and save prompts" (car spoken)))
        (should (eq emacsvox-terminal--profile-choice 'automatic))
        (execute-kbd-macro (kbd "RET"))
        (should (eq emacsvox-eat-application-profile 'nano))
        (execute-kbd-macro (kbd "C-e q a"))
        (should (string-match-p "Nano.*selected" (car spoken)))
        (execute-kbd-macro (kbd "q"))
        (dolist (choice '(("2" vim) ("1" terminal) ("4" nano) ("3" automatic)))
          (execute-kbd-macro (kbd (concat "C-e q a " (car choice))))
          (should (eq (current-buffer) source))
          (should (eq emacsvox-terminal--profile-choice (cadr choice))))
        (should (eq emacsvox-eat-application-profile 'terminal))
        (should-not (file-exists-p custom-file))))))

(defvar emacsvox-terminal--readers)

(ert-deftest emacsvox-settings-eat-additional-profile ()
  "A new profile is searchable, browsable and selectable without changing the menu."
  (skip-unless (require 'eat nil t))
  (require 'emacsvox-eat)
  (let* ((options (copy-sequence (cdr (assq 'vim emacsvox-terminal--readers))))
         (emacsvox-terminal--readers
          (let ((sample (plist-put options :name "Example")))
            (setq sample (plist-put sample :menu-key "5")
                  sample (plist-put sample :menu-help "hear the current example"))
            (cons (cons 'sample sample) emacsvox-terminal--readers))))
    (emacsvox-test--with-settings
      (with-current-buffer source (eat-mode))
      (execute-kbd-macro (vconcat (kbd "/") "Ghostel Example profile" (kbd "RET")))
      (should (eq (emacsvox-test--menu-focused-command) 'emacsvox-settings-integrations--eat-profile))
      (execute-kbd-macro (kbd "RET <down> <down>"))
      (should (string-match-p "hear the current example"
                              (documentation (emacsvox-test--menu-focused-command))))
      (should (eq (buffer-local-value 'emacsvox-terminal--profile-choice source) 'automatic))
      (execute-kbd-macro (kbd "RET"))
      (should (eq (buffer-local-value 'emacsvox-terminal--profile-choice source) 'sample))
      (execute-kbd-macro (kbd "C-q"))
      (execute-kbd-macro (kbd "C-e q a"))
      (should (string-match-p "hear the current example"
                              (documentation (emacsvox-test--menu-focused-command))))
      (execute-kbd-macro (kbd "3 C-e q a 5"))
      (should (eq emacsvox-terminal--profile-choice 'sample))
      (should-not (file-exists-p custom-file)))))

(ert-deftest emacsvox-settings-eat-profile-stale-pane ()
  "An open profile menu cannot override the reader in a different pane."
  (skip-unless (require 'eat nil t))
  (require 'emacsvox-eat)
  (emacsvox-test--with-settings
    (execute-kbd-macro (kbd "C-q"))
    (eat-mode)
    (execute-kbd-macro (kbd "C-e q a"))
    (with-current-buffer source (emacsvox-terminal--leave-application))
    (should-error (call-interactively
                   (oref (cl-find "2" transient--suffixes
                                  :key (lambda (item) (oref item key)) :test #'equal)
                         command)) :type 'user-error)
    (should (eq (buffer-local-value 'emacsvox-terminal--profile-choice source) 'automatic))))

(ert-deftest emacsvox-settings-integrations-eat-local-controls ()
  "EAT controls speak their values and preserve local lifecycle and independence."
  (skip-unless (require 'eat nil t))
  (require 'emacsvox-eat)
  (emacsvox-test--with-settings
    (with-current-buffer source
      (eat-mode)
      (setq-local emacsvox-eat-autospeak t
                  emacsvox-eat-monitor-background-output nil
                  emacsvox-eat-prompt-feedback 'earcon
                  emacsvox-eat-verbosity 'normal))
    (let ((defaults (mapcar #'default-value emacsvox-settings-integrations--eat-options))
          (discard (symbol-function 'emacsvox-terminal--discard-automatic-feedback))
          discarded spoken)
      (cl-letf (((symbol-function 'emacsvox-terminal--discard-automatic-feedback)
                 (lambda () (push (current-buffer) discarded) (funcall discard)))
                ((symbol-function 'emacsvox-aural-submit)
                 (lambda (text &rest _) (when (stringp text) (push text spoken)))))
        (execute-kbd-macro (kbd ". j c"))
        (should (eq (oref transient--prefix command) 'emacsvox-settings-integrations--eat))
        (should (seq-some (lambda (text) (string-match-p "captured terminal, local changes" text)) spoken))
        (with-selected-window transient--window
          (transient--goto-button
           (transient-suffix-object 'emacsvox-settings-integrations--eat-autospeak)))
        (setq discarded nil)
        (execute-kbd-macro (kbd "RET"))
        (should (memq source discarded))
        (should-not (buffer-local-value 'emacsvox-eat-autospeak source))
        (execute-kbd-macro (kbd "<down>"))
        (should (string-match-p "Background cues and unread count: off.*b" (car spoken)))
        (execute-kbd-macro (kbd "RET"))
        (should (buffer-local-value 'emacsvox-eat-monitor-background-output source))
        (with-current-buffer source (setq emacsvox-terminal--unread-output-count 3))
        (execute-kbd-macro (kbd "b"))
        (should (zerop (buffer-local-value 'emacsvox-terminal--unread-output-count source)))
        (execute-kbd-macro (kbd "<down>"))
        (should (string-match-p "Prompt feedback.*ready cue.*p" (car spoken)))
        (execute-kbd-macro (kbd "RET"))
        (should (eq (oref transient--prefix command) 'emacsvox-settings-integrations--eat-choice))
        (should (eq (buffer-local-value 'emacsvox-eat-prompt-feedback source) 'earcon))
        (should (string-match-p "Ready cue, selected" (car spoken)))
        (execute-kbd-macro (kbd "<down>"))
        (should (eq (buffer-local-value 'emacsvox-eat-prompt-feedback source) 'earcon))
        (execute-kbd-macro (kbd "RET"))
        (should (eq (buffer-local-value 'emacsvox-eat-prompt-feedback source) 'text))
        (should (string-match-p "Prompt feedback: read prompt" (car spoken)))
        (with-selected-window transient--window
          (should (equal (oref (button-get (button-at (point)) 'button-data) key) "p")))
        (execute-kbd-macro (kbd "p <down> q"))
        (should (eq (buffer-local-value 'emacsvox-eat-prompt-feedback source) 'text))
        (execute-kbd-macro (kbd "p 3"))
        (should (eq (buffer-local-value 'emacsvox-eat-prompt-feedback source) 'silent))
        (execute-kbd-macro (kbd "p 1"))
        (should (eq (buffer-local-value 'emacsvox-eat-prompt-feedback source) 'earcon))
        (execute-kbd-macro (kbd "<down>"))
        (should (string-match-p "Automatic feedback detail: normal.*d" (car spoken)))
        (execute-kbd-macro (kbd "RET"))
        (should (eq (buffer-local-value 'emacsvox-eat-verbosity source) 'normal))
        (should (string-match-p "Normal:.*selected" (car spoken)))
        (execute-kbd-macro (kbd "<down> RET"))
        (should (eq (buffer-local-value 'emacsvox-eat-verbosity source) 'verbose))
        (should (string-match-p "Automatic feedback detail: verbose" (car spoken)))
        (execute-kbd-macro (kbd "d 1 d 2"))
        (should (eq (buffer-local-value 'emacsvox-eat-verbosity source) 'normal))
        (execute-kbd-macro (kbd "r"))
        (should (string-match-p "Short groups.*selected" (car spoken)))
        (execute-kbd-macro (kbd "<down>"))
        (should (string-match-p "Latest line" (car spoken)))
        (should (eq (buffer-local-value 'emacsvox-eat-running-output source) 'groups))
        (execute-kbd-macro (kbd "RET"))
        (should (equal (car spoken) "Running output: latest line"))
        (should (eq (buffer-local-value 'emacsvox-eat-running-output source) 'latest))
        (execute-kbd-macro (kbd "r 3"))
        (should (eq (buffer-local-value 'emacsvox-eat-running-output source) 'all))
        (execute-kbd-macro (kbd "r 1"))
        (should (eq (buffer-local-value 'emacsvox-eat-running-output source) 'groups))
        (execute-kbd-macro (kbd "g"))
        (should (string-match-p "Milestones.*selected" (car spoken)))
        (execute-kbd-macro (kbd "<down>"))
        (should (string-match-p "Periodic" (car spoken)))
        (should (eq (buffer-local-value 'emacsvox-eat-progress-feedback source) 'milestones))
        (execute-kbd-macro (kbd "RET"))
        (should (equal (car spoken) "Progress feedback: periodic"))
        (execute-kbd-macro (kbd "i"))
        (should (string-match-p "5 seconds.*selected" (car spoken)))
        (execute-kbd-macro (kbd "<down>"))
        (should (equal (buffer-local-value 'emacsvox-eat-progress-interval source) 5))
        (execute-kbd-macro (kbd "RET"))
        (should (equal (car spoken) "Periodic interval: 10 seconds"))
        (should (eq (buffer-local-value 'emacsvox-eat-progress-feedback source) 'periodic))
        (execute-kbd-macro (kbd "g 4"))
        (should (eq (buffer-local-value 'emacsvox-eat-progress-feedback source) 'detailed))
        (execute-kbd-macro (kbd "g 1"))
        (should (eq (buffer-local-value 'emacsvox-eat-progress-feedback source) 'off))
        (should (equal (buffer-local-value 'emacsvox-eat-progress-interval source) 10))
        (execute-kbd-macro (kbd "g 2"))
        (should (eq (buffer-local-value 'emacsvox-eat-progress-feedback source) 'milestones))
        (execute-kbd-macro (kbd "t"))
        (should (string-match-p "Automatic.*selected" (car spoken)))
        (execute-kbd-macro (kbd "<down>"))
        (should (eq (buffer-local-value 'emacsvox-terminal--alternate-screen-editing source) 'automatic))
        (execute-kbd-macro (kbd "RET"))
        (should (eq (buffer-local-value 'emacsvox-terminal--alternate-screen-editing source) t))
        (should (equal (car spoken) "Editing on alternate screens: on"))
        (execute-kbd-macro (kbd "t 3"))
        (should-not (buffer-local-value 'emacsvox-terminal--alternate-screen-editing source))
        (execute-kbd-macro (kbd "o <down>"))
        (should (string-match-p "empty Return" (car spoken)))
        (should (eq (buffer-local-value 'emacsvox-terminal--alternate-screen-output source) 'automatic))
        (execute-kbd-macro (kbd "RET"))
        (should (equal (car spoken) "Output on alternate screens: on"))
        (should (eq (buffer-local-value 'emacsvox-terminal--alternate-screen-output source) t))
        (should-not (buffer-local-value 'emacsvox-terminal--alternate-screen-editing source))
        (execute-kbd-macro (kbd "o 3"))
        (should (equal (car spoken) "Output on alternate screens: off"))
        (should-not (buffer-local-value 'emacsvox-terminal--alternate-screen-output source))
        (execute-kbd-macro (kbd "o"))
        (should (string-match-p "Off.*selected" (car spoken)))
        (execute-kbd-macro (kbd "<up> q"))
        (should-not (buffer-local-value 'emacsvox-terminal--alternate-screen-output source))
        (execute-kbd-macro (kbd "t 1 o 1"))
        (should (eq (buffer-local-value 'emacsvox-terminal--alternate-screen-editing source) 'automatic))
        (should (eq (buffer-local-value 'emacsvox-terminal--alternate-screen-output source) 'automatic)))
      (should (equal defaults (mapcar #'default-value emacsvox-settings-integrations--eat-options)))
      (should-not (file-exists-p custom-file))
      (execute-kbd-macro (kbd "q"))
      (with-selected-window transient--window
        (should (equal (oref (button-get (button-at (point)) 'button-data) key) "c")))
      (execute-kbd-macro (kbd "q q q"))
      (should (eq (current-buffer) source)))))

(ert-deftest emacsvox-settings-integrations-eat-confirmations-interrupt ()
  "Each Enter confirmation replaces main speech on its first activation."
  (skip-unless (require 'eat nil t))
  (require 'emacsvox-eat)
  (let ((submit (symbol-function 'emacsvox-aural-submit)))
    (emacsvox-test--with-settings
     (with-current-buffer source
       (eat-mode)
       (setq-local emacsvox-eat-autospeak t
                   emacsvox-eat-monitor-background-output nil))
     (execute-kbd-macro (kbd "j c"))
     (let (submissions)
       ;; Keep real policy normalization, intercept only before rendering/audio.
       (cl-letf (((symbol-function 'emacsvox-aural-submit) submit)
                 ((symbol-function 'emacsvox-aural--submit-content)
                  (lambda (text _actions)
                    (when (eq emacsvox-aural-submission-occasion 'state-change)
                      (push (list text emacsvox-aural-submission-lane
                                  emacsvox-aural-submission-delivery-policy
                                  emacsvox-aural-submission-replacement-key
                                  emacsvox-aural-submission-interruption-policy)
                            submissions))
                    nil)))
         (dolist (key '("s" "b" "p 2" "d 3" "r 2" "g 3" "i 4" "t 2" "o 2"))
           (setq submissions nil)
           (execute-kbd-macro (kbd key))
           (should (= (length submissions) 1))
           (should (equal (cdar submissions) '(main replaceable speaker lane)))))))))

(ert-deftest emacsvox-settings-integrations-ghostel-only ()
  "Reach the shared terminal controls from Ghostel with EAT unavailable."
  (require 'emacsvox-ghostel)
  (emacsvox-test--with-settings
    (execute-kbd-macro (kbd "C-q"))
    (with-current-buffer source
      (setq-local major-mode 'ghostel-mode ghostel--term nil
                  emacsvox-eat-prompt-feedback 'text)
      (emacsvox-ghostel--setup))
    (let ((default (default-value 'emacsvox-eat-prompt-feedback))
          (available (symbol-function 'featurep))
          (load-feature (symbol-function 'require)) saved)
      (cl-letf (((symbol-function 'featurep)
                 (lambda (feature &optional subfeature)
                   (pcase feature
                     ('ghostel t)
                     ((or 'eat 'emacsvox-eat) nil)
                     (_ (funcall available feature subfeature)))))
                ((symbol-function 'require)
                 (lambda (feature &rest args)
                   (should-not (memq feature '(eat emacsvox-eat)))
                   (apply load-feature feature args))))
        (execute-kbd-macro (kbd "C-e S"))
        (should (eq (oref transient--prefix command) 'emacsvox-settings-integrations--eat))
        (execute-kbd-macro (kbd "p 1"))
        (should (eq 'earcon (buffer-local-value 'emacsvox-eat-prompt-feedback source)))
        (should (eq default (default-value 'emacsvox-eat-prompt-feedback)))
        (execute-kbd-macro (kbd "g 3 i 1"))
        (should (eq 'periodic (buffer-local-value 'emacsvox-eat-progress-feedback source)))
        (should (= 2 (buffer-local-value 'emacsvox-eat-progress-interval source)))
        (should-not (file-exists-p custom-file))
        (cl-letf (((symbol-function 'customize-save-variable)
                   (lambda (option value &rest _) (push (cons option value) saved))))
          (execute-kbd-macro (kbd "w")))
        (should (equal emacsvox-settings-integrations--eat-options
                       (mapcar #'car (reverse saved))))
        (should (eq 'earcon (alist-get 'emacsvox-terminal-prompt-feedback saved)))
        (should (eq 'periodic (alist-get 'emacsvox-terminal-progress-feedback saved)))
        (should (= 2 (alist-get 'emacsvox-terminal-progress-interval saved)))))))

(ert-deftest emacsvox-settings-integrations-eat-save-is-explicit ()
  "Only Save persists the terminal's defaults, retaining other local overrides."
  (skip-unless (require 'eat nil t))
  (require 'emacsvox-eat)
  (emacsvox-test--with-settings
    (let* ((options emacsvox-settings-integrations--eat-options)
           (defaults (mapcar (lambda (option) (cons option (default-value option))) options))
           (properties (mapcar (lambda (option) (cons option (copy-tree (symbol-plist option)))) options))
           (other (generate-new-buffer " *other-eat-settings*")))
      (unwind-protect
          (progn
            (with-current-buffer source
              (eat-mode)
              (setq-local emacsvox-eat-autospeak nil
                          emacsvox-eat-monitor-background-output t
                          emacsvox-eat-prompt-feedback 'earcon
                          emacsvox-eat-verbosity 'verbose
                          emacsvox-eat-running-output 'latest
                          emacsvox-eat-progress-feedback 'periodic
                          emacsvox-eat-progress-interval 30))
            (with-current-buffer other
              (eat-mode)
              (setq-local emacsvox-eat-autospeak t
                          emacsvox-eat-monitor-background-output nil
                          emacsvox-eat-prompt-feedback 'silent
                          emacsvox-eat-verbosity 'terse
                          emacsvox-eat-running-output 'all
                          emacsvox-eat-progress-feedback 'off
                          emacsvox-eat-progress-interval 2))
            (execute-kbd-macro (vconcat (kbd "j a") "Term, EAT and Ghostel terminals" (kbd "RET")))
            (should (eq (oref transient--prefix command) 'emacsvox-settings-integrations--eat))
            (should-not (file-exists-p custom-file))
            (execute-kbd-macro (kbd "w"))
            (should (equal (mapcar #'default-value options) '(nil t earcon verbose latest periodic 30)))
            (should (equal (mapcar (lambda (option) (buffer-local-value option other)) options)
                           '(t nil silent terse all off 2)))
            (should (file-exists-p custom-file))
            ;; Reload the saved defaults after replacing them, as on startup.
            (dolist (entry defaults) (set-default (car entry) (cdr entry)))
            (load custom-file nil t)
            (should (equal (mapcar #'default-value options) '(nil t earcon verbose latest periodic 30)))
            (execute-kbd-macro (kbd "q"))
            (with-selected-window transient--window
              (should (equal (oref (button-get (button-at (point)) 'button-data) key) "a"))))
        (kill-buffer other)
        (dolist (entry defaults) (set-default (car entry) (cdr entry)))
        (dolist (entry properties) (setplist (car entry) (cdr entry)))))))

(ert-deftest emacsvox-settings-integrations-eat-review-and-stale-source ()
  "Frozen review controls the terminal; stale sources cannot change review values."
  (skip-unless (require 'eat nil t))
  (require 'emacsvox-eat)
  (emacsvox-test--with-settings
    (let ((terminal (generate-new-buffer " *eat-settings-source*")))
      (unwind-protect
          (progn
            (with-current-buffer terminal
              (eat-mode)
              (setq-local emacsvox-eat-autospeak t
                          emacsvox-eat-prompt-feedback 'earcon))
            (with-current-buffer source
              (emacsvox-eat-review-mode)
              (setq-local emacsvox-terminal-review--source-buffer terminal))
            (execute-kbd-macro (kbd "j c s p 2 t 2 o 2 r 3"))
            (should (eq (buffer-local-value 'emacsvox-eat-running-output terminal) 'all))
            (should-not (local-variable-p 'emacsvox-eat-running-output source))
            (should (eq (buffer-local-value 'emacsvox-terminal--alternate-screen-output terminal) t))
            (should-not (local-variable-p 'emacsvox-terminal--alternate-screen-output source))
            (should (eq (buffer-local-value 'emacsvox-terminal--alternate-screen-editing terminal) t))
            (should-not (local-variable-p 'emacsvox-terminal--alternate-screen-editing source))
            (should-not (buffer-local-value 'emacsvox-eat-autospeak terminal))
            (should (eq (buffer-local-value 'emacsvox-eat-prompt-feedback terminal) 'text))
            (should-not (local-variable-p 'emacsvox-eat-prompt-feedback source))
            (kill-buffer terminal)
            (should-not (emacsvox-settings-integrations--eat-p))
            (should-error (emacsvox-settings-integrations--eat-prompt) :type 'user-error)
            (should-error (emacsvox-settings-integrations--eat-editing) :type 'user-error)
            (should-error (emacsvox-settings-integrations--eat-output) :type 'user-error)
            (should-error (emacsvox-settings-integrations--eat-save) :type 'user-error)
            (execute-kbd-macro (kbd "q q q"))
            (should (eq (current-buffer) source))
            (should-not (file-exists-p custom-file)))
        (when (buffer-live-p terminal) (kill-buffer terminal))))))

(ert-deftest emacsvox-settings-integrations-eat-profile-search ()
  "Find the EAT profile by name or by editor without switching profiles."
  (skip-unless (require 'eat nil t))
  (require 'emacsvox-eat)
  (dolist (query '("vim" "nano" "EAT application profile" "EAT automatic profile"
                   "Term Vim profile" "Term application profile"
                   "Ghostel Vim profile" "Ghostel application profile"))
    (ert-info (query)
      (emacsvox-test--with-settings
        (with-current-buffer source (eat-mode))
        (execute-kbd-macro (vconcat (kbd "/") query (kbd "RET")))
        (should (eq (emacsvox-test--menu-focused-command)
                    'emacsvox-settings-integrations--eat-profile))
        (should (eq (buffer-local-value 'emacsvox-eat-application-profile source)
                    'terminal))
        (execute-kbd-macro (kbd "RET"))
        (should (eq (oref transient--prefix command)
                    'emacsvox-settings-integrations--eat-choice))
        (execute-kbd-macro (kbd "<down> q"))
        (should (eq (buffer-local-value 'emacsvox-eat-application-profile source)
                    'terminal))))))

(ert-deftest emacsvox-settings-integrations-eat-stale-choice ()
  "Never apply a pending override to a replacement process."
  (skip-unless (require 'eat nil t))
  (require 'emacsvox-eat)
  (emacsvox-test--with-settings
    (with-current-buffer source (eat-mode))
    (execute-kbd-macro (kbd "j c o"))
    (with-current-buffer source (emacsvox-terminal--advance-generation))
    (should-error (call-interactively
                   (oref (cl-find "2" transient--suffixes
                                  :key (lambda (item) (oref item key)) :test #'equal)
                         command)) :type 'user-error)
    (should (eq (buffer-local-value 'emacsvox-terminal--alternate-screen-output source) 'automatic))))

(ert-deftest emacsvox-settings-integrations-eat-editing-search ()
  "Search for tmux without changing editing until a choice is applied."
  (skip-unless (require 'eat nil t))
  (require 'emacsvox-eat)
  (emacsvox-test--with-settings
    (with-current-buffer source (eat-mode))
    (execute-kbd-macro (kbd "/ t m u x RET"))
    (should (eq (emacsvox-test--menu-focused-command)
                'emacsvox-settings-integrations--eat-editing))
    (should (eq (buffer-local-value 'emacsvox-terminal--alternate-screen-editing source) 'automatic))
    (execute-kbd-macro (kbd "RET <down> RET"))
    (should (eq (buffer-local-value 'emacsvox-terminal--alternate-screen-editing source) t))
    (should-not (memq 'emacsvox-terminal--alternate-screen-editing
                      emacsvox-settings-integrations--eat-options))
    (should-not (file-exists-p custom-file))))

(ert-deftest emacsvox-settings-integrations-eat-search-by-application ()
  "Find the relevant switch by application without changing either value."
  (skip-unless (require 'eat nil t))
  (require 'emacsvox-eat)
  (dolist (term '("GNU Screen editing" "tmux editing" "dialogue field editing" "GNU Screen output"
                  "terminal panes" "pane changes" "window changes"
                  "less pages" "whiptail menus" "dialog menus" "Git staging" "git add -p"))
    (ert-info ((format "Search for %s" term))
      (emacsvox-test--with-settings
        (with-current-buffer source (eat-mode))
        (execute-kbd-macro (vconcat (kbd "/") term (kbd "RET")))
        (should (eq (emacsvox-test--menu-focused-command)
                    (if (string-suffix-p "editing" term)
                        'emacsvox-settings-integrations--eat-editing
                      'emacsvox-settings-integrations--eat-output)))
        (should (eq (buffer-local-value 'emacsvox-terminal--alternate-screen-editing source) 'automatic))
        (should (eq (buffer-local-value 'emacsvox-terminal--alternate-screen-output source) 'automatic))))))

(ert-deftest emacsvox-settings-integrations-eat-running-search ()
  "Find running output by effect and cancel without changing the terminal."
  (skip-unless (require 'eat nil t))
  (require 'emacsvox-eat)
  (emacsvox-test--with-settings
    (with-current-buffer source (eat-mode))
    (execute-kbd-macro (vconcat (kbd "/") "short groups" (kbd "RET")))
    (should (eq (emacsvox-test--menu-focused-command)
                'emacsvox-settings-integrations--eat-running))
    (execute-kbd-macro (kbd "RET <down> q"))
    (should (eq (buffer-local-value 'emacsvox-eat-running-output source) 'groups))
    (should-not (file-exists-p custom-file))))

(ert-deftest emacsvox-settings-integrations-eat-progress-search ()
  "Find the two progress settings by effect without applying a choice."
  (skip-unless (require 'eat nil t))
  (require 'emacsvox-eat)
  (dolist (query '(("terminal progress" emacsvox-settings-integrations--eat-progress)
                   ("progress bars" emacsvox-settings-integrations--eat-progress)
                   ("progress interval" emacsvox-settings-integrations--eat-interval)))
    (emacsvox-test--with-settings
      (with-current-buffer source (eat-mode))
      (execute-kbd-macro (vconcat (kbd "/") (car query) (kbd "RET")))
      (should (eq (emacsvox-test--menu-focused-command) (cadr query)))
      (execute-kbd-macro (kbd "RET <down> q"))
      (should (eq (buffer-local-value 'emacsvox-eat-progress-feedback source) 'milestones))
      (should (= (buffer-local-value 'emacsvox-eat-progress-interval source) 5))
      (should-not (file-exists-p custom-file)))))

(ert-deftest emacsvox-settings-integrations-eat-output-search ()
  "Finding output feedback focuses the switch without enabling or saving it."
  (skip-unless (require 'eat nil t))
  (require 'emacsvox-eat)
  (emacsvox-test--with-settings
    (with-current-buffer source (eat-mode))
    (execute-kbd-macro (kbd "/ E A T SPC o u t p u t RET"))
    (should (eq (emacsvox-test--menu-focused-command)
                'emacsvox-settings-integrations--eat-output))
    (execute-kbd-macro (kbd "<up>"))
    (should (eq (emacsvox-test--menu-focused-command)
                'emacsvox-settings-integrations--eat-editing))
    (execute-kbd-macro (kbd "<down>"))
    (should (eq (emacsvox-test--menu-focused-command)
                'emacsvox-settings-integrations--eat-output))
    (should (eq (buffer-local-value 'emacsvox-terminal--alternate-screen-editing source) 'automatic))
    (should (eq (buffer-local-value 'emacsvox-terminal--alternate-screen-output source) 'automatic))
    (execute-kbd-macro (kbd "RET 2"))
    (should (eq (buffer-local-value 'emacsvox-terminal--alternate-screen-output source) t))
    (should-not (memq 'emacsvox-terminal--alternate-screen-output
                      emacsvox-settings-integrations--eat-options))
    (should-not (file-exists-p custom-file))))

(ert-deftest emacsvox-settings-integrations-eat-search-and-advanced ()
  "Search selects without acting; advanced Customize returns to the EAT entry."
  (skip-unless (require 'eat nil t))
  (require 'emacsvox-eat)
  (emacsvox-test--with-settings
    (with-current-buffer source
      (eat-mode)
      (setq-local emacsvox-eat-prompt-feedback 'earcon))
    (execute-kbd-macro (kbd "/ E A T SPC p r o m p t RET"))
    (should (eq (oref transient--prefix command) 'emacsvox-settings-integrations--eat))
    (with-selected-window transient--window
      (should (equal (oref (button-get (button-at (point)) 'button-data) key) "p")))
    (should (eq (buffer-local-value 'emacsvox-eat-prompt-feedback source) 'earcon))
    (execute-kbd-macro (kbd "A"))
    (should (derived-mode-p 'Custom-mode))
    (execute-kbd-macro (kbd "q"))
    (should (eq (oref transient--prefix command) 'emacsvox-settings-integrations--eat))
    (with-selected-window transient--window
      (should (equal (oref (button-get (button-at (point)) 'button-data) key) "A")))
    (execute-kbd-macro (kbd "q"))
    (should (eq (oref transient--prefix command) 'emacsvox-aural-menu))
    (should-not (file-exists-p custom-file))))

(ert-deftest emacsvox-settings-integrations-eat-unavailable ()
  "Outside supported terminals, local controls and Save explain the required terminal context."
  (skip-unless (require 'eat nil t))
  (require 'emacsvox-eat)
  (emacsvox-test--with-settings
    (execute-kbd-macro (vconcat (kbd "j a") "Term, EAT and Ghostel terminals" (kbd "RET")))
    (should-not (emacsvox-settings-integrations--eat-p))
    (let ((text (emacsvox-transient--choice-text
                 (transient-suffix-object 'emacsvox-settings-integrations--eat-autospeak))))
      (should (string-match-p "Open from a supported terminal or its review" text))
      (should (string-match-p "Unavailable" text)))
    (should-error (emacsvox-settings-integrations--eat-autospeak) :type 'user-error)
    (should-error (emacsvox-settings-integrations--eat-save) :type 'user-error)
    (should-not (file-exists-p custom-file))))

(ert-deftest emacsvox-settings-integrations-eat-embedded-eshell ()
  "An active Eshell EAT terminal gets the same local controls."
  (skip-unless (require 'eat nil t))
  (require 'emacsvox-eat)
  (emacsvox-test--with-settings
    (with-current-buffer source
      (setq major-mode 'eshell-mode)
      (setq-local eat-terminal (eat-term-make source (point-min))
                  emacsvox-eat-autospeak t)
      (emacsvox-eat--eshell-process-started))
    (unwind-protect
        (progn
          (execute-kbd-macro (kbd "j c s"))
          (should (eq (oref transient--prefix command) 'emacsvox-settings-integrations--eat))
          (should-not (buffer-local-value 'emacsvox-eat-autospeak source))
          (with-current-buffer source (eat-term-delete eat-terminal))
          (should-not (emacsvox-settings-integrations--eat-p))
          (should-error (emacsvox-settings-integrations--eat-autospeak) :type 'user-error)
          (should-not (file-exists-p custom-file)))
      (with-current-buffer source
        (when (eat-term-live-p eat-terminal) (eat-term-delete eat-terminal))))))

(defun emacsvox-test--integration-defaults (feature function)
  "Call FUNCTION with FEATURE's global defaults and Customize metadata isolated."
  (require feature)
  (let* ((options (mapcar (lambda (entry) (nth 2 entry))
                         (seq-filter (lambda (entry) (eq (nth 1 entry) feature))
                                     emacsvox-settings-integrations--options)))
         (defaults (mapcar (lambda (option) (cons option (default-value option))) options))
         (properties (mapcar (lambda (option) (cons option (copy-tree (symbol-plist option)))) options)))
    (unwind-protect (funcall function)
      (dolist (entry defaults) (set-default (car entry) (cdr entry)))
      (dolist (entry properties) (setplist (car entry) (cdr entry))))))

(ert-deftest emacsvox-settings-integrations-agent-session-and-defaults ()
  "Session overrides use the existing lifecycle and stay out of saved defaults."
  (skip-unless (require 'agent-shell nil t))
  (emacsvox-test--integration-defaults 'emacsvox-agent-shell
   (lambda ()
     (emacsvox-test--with-settings
       (with-current-buffer source
         (setq major-mode 'agent-shell-mode)
         (setq-local emacsvox-agent-shell-speech-level 'auto))
       (execute-kbd-macro (kbd "j c s 5"))
       (should (eq (buffer-local-value 'emacsvox-agent-shell-speech-level source) 'quiet))
       (should-not (file-exists-p custom-file))
       (let (cancelled)
         (set-default 'emacsvox-agent-shell-background-speech-level 'response)
         (cl-letf (((symbol-function 'emacsvox-agent-shell--cancel-background-pending-speech)
                    (lambda () (setq cancelled t))))
           (execute-kbd-macro (kbd "b"))
           (should-not cancelled)
           (execute-kbd-macro (kbd "3")))
         (should cancelled)
         (should (eq (default-value 'emacsvox-agent-shell-background-speech-level) 'notify)))
       (execute-kbd-macro (kbd "w"))
       (should (file-exists-p custom-file))
       (with-temp-buffer
         (insert-file-contents custom-file)
         (should (search-forward "emacsvox-agent-shell-background-speech-level" nil t))
         (goto-char (point-min))
         (should-not (search-forward "emacsvox-agent-shell-speech-level" nil t)))
       (execute-kbd-macro (kbd "q"))
       (with-selected-window transient--window
         (should (equal (oref (button-get (button-at (point)) 'button-data) key) "c")))))))

(ert-deftest emacsvox-settings-integrations-agent-input-activation ()
  "The input preference browses, applies to shells, and saves without losing drafts."
  (skip-unless (require 'agent-shell nil t))
  (emacsvox-test--integration-defaults 'emacsvox-agent-shell
   (lambda ()
     (emacsvox-test--with-settings
       (set-default 'emacsvox-agent-shell-input-activation 'automatic)
       (with-current-buffer source
         (setq major-mode 'agent-shell-mode)
         (insert "Unsent draft")
         (setq-local emacsvox-agent-shell--speech-control-active t)
         (emacsvox-agent-shell--input-setup))
       (unwind-protect
           (progn
             (execute-kbd-macro (kbd "C-q C-e S i <down> q"))
             (should (eq (default-value 'emacsvox-agent-shell-input-activation) 'automatic))
             (should-not (buffer-local-value 'buffer-read-only source))
             (execute-kbd-macro (kbd "i ? 2"))
             (should (derived-mode-p 'help-mode))
             (should (string-match-p "C-c e" (buffer-string)))
             (should (string-match-p "viewport editors" (buffer-string)))
             (execute-kbd-macro (kbd "q 2"))
             (should (buffer-local-value 'buffer-read-only source))
             (should (eq (default-value 'emacsvox-agent-shell-input-activation) 'explicit))
             (should-not (file-exists-p custom-file))
             (execute-kbd-macro (kbd "w q"))
             (should (eq (current-buffer) source))
             (should (string-match-p "Unsent draft" (buffer-string)))
             (customize-set-variable 'emacsvox-agent-shell-input-activation 'automatic)
             (should-not buffer-read-only)
             (load custom-file nil t)
             (should (eq (default-value 'emacsvox-agent-shell-input-activation) 'explicit))
             (should buffer-read-only)
             ;; A local Automatic preference wins over another global selection.
             (setq-local emacsvox-agent-shell-input-activation 'automatic)
             (customize-set-variable 'emacsvox-agent-shell-input-activation 'explicit)
             (should-not buffer-read-only))
         (with-current-buffer source (emacsvox-agent-shell--input-cleanup)))))))

(ert-deftest emacsvox-settings-integrations-corfu-input-feedback ()
  "Find the input label, browse passively, then apply and save the default."
  (emacsvox-test--integration-defaults 'emacsvox-corfu
   (lambda ()
     (emacsvox-test--with-settings
       (set-default 'emacsvox-corfu-input-feedback 'speech)
       (with-current-buffer source
         (setq-local emacsvox-corfu-input-feedback 'both))
       ;; The pinned menu environment does not include the optional popup.
       (cl-letf* ((loaded (symbol-function 'emacsvox-settings-integrations--loaded-p))
                  ((symbol-function 'emacsvox-settings-integrations--loaded-p)
                   (lambda (kind) (or (eq kind 'corfu) (funcall loaded kind)))))
         (execute-kbd-macro (vconcat (kbd "/") "Corfu" (kbd "TAB RET"))))
       (should (eq (emacsvox-test--menu-focused-command)
                   'emacsvox-settings-integrations--corfu-input))
       (execute-kbd-macro (kbd "RET <down> q"))
       (should (eq (default-value 'emacsvox-corfu-input-feedback) 'speech))
       (execute-kbd-macro (kbd "i ? 2"))
       (should (derived-mode-p 'help-mode))
       (should (string-search "corfu-input" (buffer-string)))
       (execute-kbd-macro (kbd "q 2"))
       (should (eq (default-value 'emacsvox-corfu-input-feedback) 'earcon))
       (should (eq (buffer-local-value 'emacsvox-corfu-input-feedback source) 'both))
       (should-not (file-exists-p custom-file))
       (execute-kbd-macro (kbd "w q"))
       (should (eq (oref transient--prefix command) 'emacsvox-aural-menu))
       (set-default 'emacsvox-corfu-input-feedback 'speech)
       (load custom-file nil t)
       (should (eq (default-value 'emacsvox-corfu-input-feedback) 'earcon))))))

(ert-deftest emacsvox-settings-integrations-agent-input-feedback ()
  "Feedback choices support browsing, Help, local overrides and explicit Save."
  (skip-unless (require 'agent-shell nil t))
  (emacsvox-test--integration-defaults 'emacsvox-agent-shell
   (lambda ()
     (emacsvox-test--with-settings
       (set-default 'emacsvox-agent-shell-input-state-feedback 'speech)
       (with-current-buffer source
         (setq major-mode 'agent-shell-mode)
         (setq-local emacsvox-agent-shell-input-state-feedback 'both))
       (execute-kbd-macro (kbd "C-q C-e S e <down> q"))
       (should (eq (default-value 'emacsvox-agent-shell-input-state-feedback) 'speech))
       (execute-kbd-macro (kbd "e ? 2"))
       (should (derived-mode-p 'help-mode))
       (should (string-match-p "Submission confirmations" (buffer-string)))
       (should (string-match-p "auditory icons" (buffer-string)))
       (execute-kbd-macro (kbd "q 2"))
       (should (eq (default-value 'emacsvox-agent-shell-input-state-feedback) 'earcon))
       (should (eq (buffer-local-value 'emacsvox-agent-shell-input-state-feedback source) 'both))
       (should-not (file-exists-p custom-file))
       (execute-kbd-macro (kbd "w q"))
       (should (eq (current-buffer) source))
       (set-default 'emacsvox-agent-shell-input-state-feedback 'speech)
       (load custom-file nil t)
       (should (eq (default-value 'emacsvox-agent-shell-input-state-feedback) 'earcon))
       (execute-kbd-macro
        (vconcat (kbd "<f8> /")
                 "Agent Shell input state feedback speech earcon or both"
                 (kbd "RET")))
       (should (eq (oref transient--prefix command) 'emacsvox-settings-integrations--agent))
       (with-selected-window transient--window
         (should (equal (oref (button-get (button-at (point)) 'button-data) key) "e")))))))

(ert-deftest emacsvox-settings-integrations-agent-choice-lists ()
  "Choices browse without applying, preserve global scope and return to their control."
  (skip-unless (require 'agent-shell nil t))
  (emacsvox-test--integration-defaults 'emacsvox-agent-shell
   (lambda ()
     (emacsvox-test--with-settings
       (with-current-buffer source
         (setq major-mode 'agent-shell-mode)
         (setq-local emacsvox-agent-shell-speech-level 'quiet))
       (execute-kbd-macro (kbd "C-q C-e S"))
       (dolist (case '(("f" emacsvox-agent-shell-foreground-speech-level
                       (full response notify quiet))
                      ("b" emacsvox-agent-shell-background-speech-level
                       (full response notify quiet))
                      ("t" emacsvox-agent-shell-speak-thought-process
                       (icon speak nil))
                      ("o" emacsvox-agent-shell-tool-output-verbosity
                       (summary status full))))
         (let ((key (nth 0 case)) (option (nth 1 case)) (values (nth 2 case))
               spoken cancelled)
           (set-default option (car values))
           (cl-letf (((symbol-function 'emacsvox-aural-submit)
                      (lambda (text &rest args) (push (cons text args) spoken)))
                     ((symbol-function 'emacsvox-agent-shell--cancel-background-pending-speech)
                      (lambda () (setq cancelled t))))
             (execute-kbd-macro (kbd key))
             (should (eq (oref transient--prefix command) 'emacsvox-settings-integrations--choice))
             (should (string-match-p "selected" (caar spoken)))
             (should (eq (default-value option) (car values)))
             (with-selected-window transient--window
               (should (= (how-many "^ +[1-5] " (point-min) (point-max)) (length values))))
             (execute-kbd-macro (kbd "<down>"))
             (should (eq (default-value option) (car values)))
             (should-not cancelled)
             (execute-kbd-macro (kbd "q"))
             (should (eq (default-value option) (car values)))
             (should-not cancelled)
             (execute-kbd-macro (vconcat (kbd key) (kbd "<down> RET")))
             (should (eq (default-value option) (cadr values)))
             (should (eq (plist-get (cdar spoken) :interruption-policy) 'lane))
             (should (eq (plist-get (cdar spoken) :delivery-policy) 'replaceable))
             (should (eq (oref transient--prefix command) 'emacsvox-settings-integrations--agent))
             (with-selected-window transient--window
               (should (equal (oref (button-get (button-at (point)) 'button-data) key) key)))
             ;; Exercise every choice, including nil (silent) and both cancellation levels.
             (cl-loop for value in values for index from 1 do
                      (setq cancelled nil)
                      (execute-kbd-macro (vconcat (kbd key) (number-to-string index)))
                      (should (eq (default-value option) value))
                      (should (eq (not (null cancelled))
                                  (and (eq option 'emacsvox-agent-shell-background-speech-level)
                                       (not (null (memq value '(notify quiet))))))))
             (execute-kbd-macro (kbd key))
             (should (string-match-p "selected" (caar spoken)))
             (with-selected-window transient--window
               (should (equal (oref (button-get (button-at (point)) 'button-data) key)
                              (number-to-string (length values)))))
             (execute-kbd-macro (kbd "q")))
           (should-not (local-variable-p option source))
           (should (eq (buffer-local-value 'emacsvox-agent-shell-speech-level source) 'quiet))
           (should-not (file-exists-p custom-file))))))))

(ert-deftest emacsvox-settings-integrations-agent-session-choice-help ()
  "Session choices explain their effect and retain cancellation and interruption."
  (skip-unless (require 'agent-shell nil t))
  (require 'emacsvox-agent-shell)
  (let ((submit (symbol-function 'emacsvox-aural-submit)))
    (emacsvox-test--with-settings
      (with-current-buffer source
        (setq major-mode 'agent-shell-mode)
        (setq-local emacsvox-agent-shell-speech-level 'auto))
      (let ((foreground (default-value 'emacsvox-agent-shell-foreground-speech-level))
            (background (default-value 'emacsvox-agent-shell-background-speech-level))
            spoken confirmations cancelled)
        (cl-letf (((symbol-function 'emacsvox-aural-submit) submit)
                  ((symbol-function 'emacsvox-aural--submit-content)
                   (lambda (text _actions)
                     (push text spoken)
                     (when (eq emacsvox-aural-submission-occasion 'state-change)
                       (push (list emacsvox-aural-submission-lane
                                   emacsvox-aural-submission-delivery-policy
                                   emacsvox-aural-submission-interruption-policy)
                             confirmations))
                     nil))
                  ((symbol-function 'emacsvox-agent-shell--cancel-pending-speech)
                   (lambda () (push (current-buffer) cancelled))))
          (execute-kbd-macro (kbd "C-q C-e S s"))
          (should (string-match-p "Auto: follow foreground and background defaults.*selected" (car spoken)))
          (execute-kbd-macro (kbd "<down>"))
          (should (string-match-p "Full: responses and configured thought, plan and tool feedback" (car spoken)))
          (should (eq (buffer-local-value 'emacsvox-agent-shell-speech-level source) 'auto))
          (execute-kbd-macro (kbd "? 2"))
          (should (derived-mode-p 'help-mode))
          (should (string-match-p "only the captured session" (car spoken)))
          (should (save-excursion (goto-char (point-min))
                                 (search-forward "Full: responses and configured thought, plan and tool feedback" nil t)))
          (should (save-excursion (goto-char (point-min))
                                 (search-forward "only the captured session" nil t)))
          (execute-kbd-macro (kbd "q"))
          (should (eq (oref transient--prefix command) 'emacsvox-settings-integrations--choice))
          (execute-kbd-macro (kbd "? ?"))
          (should (derived-mode-p 'emacsvox-transient-mode))
          (should (save-excursion (goto-char (point-min))
                                 (search-forward "Auto: follow foreground and background defaults" nil t)))
          (should (save-excursion (goto-char (point-min))
                                 (search-forward "Quiet: suppress routine feedback" nil t)))
          (execute-kbd-macro (kbd "q q"))
          (should (eq (oref transient--prefix command) 'emacsvox-settings-integrations--agent))
          (should (eq (buffer-local-value 'emacsvox-agent-shell-speech-level source) 'auto))
          (should-not cancelled)
          (cl-loop for level in '(auto full response notify quiet) for index from 1 do
                   (setq confirmations nil cancelled nil)
                   (execute-kbd-macro (vconcat (kbd "s") (number-to-string index)))
                   (should (eq (buffer-local-value 'emacsvox-agent-shell-speech-level source) level))
                   (should (equal confirmations '((main replaceable lane))))
                   (should (equal cancelled (when (memq level '(notify quiet)) (list source)))))
          (should (eq foreground (default-value 'emacsvox-agent-shell-foreground-speech-level)))
          (should (eq background (default-value 'emacsvox-agent-shell-background-speech-level)))
          (should-not (file-exists-p custom-file)))))))

(ert-deftest emacsvox-settings-integrations-agent-limits-and-search ()
  "Search focuses a limit; shifted arrows and exact input preserve selection."
  (skip-unless (require 'agent-shell nil t))
  (emacsvox-test--integration-defaults 'emacsvox-agent-shell
   (lambda ()
     (emacsvox-test--with-settings
       (set-default 'emacsvox-agent-shell-automatic-content-max-characters 2000)
       (execute-kbd-macro (kbd "/ A g e n t SPC a u t o m a t i c RET"))
       (should (eq (oref transient--prefix command) 'emacsvox-settings-integrations--agent))
       (should (= (default-value 'emacsvox-agent-shell-automatic-content-max-characters) 2000))
       (let (spoken)
         (cl-letf (((symbol-function 'emacsvox-aural-submit)
                    (lambda (text &rest _) (when (stringp text) (push text spoken)))))
           (execute-kbd-macro (kbd "S-<right>"))
           (should (string-match-p "Automatic content characters: 2100" (car spoken)))))
       (execute-kbd-macro (kbd "RET C-a C-k 3 0 0 RET S-<left>"))
       (should (= (default-value 'emacsvox-agent-shell-automatic-content-max-characters) 200))
       (execute-kbd-macro (kbd "S-<left> S-<left>"))
       (should (= (default-value 'emacsvox-agent-shell-automatic-content-max-characters) 1))
       (should (string-match-p
                "Answer needed.*C-c q"
                (emacsvox-agent-shell--limit-automatic-content
                 "Answer needed. Choose a destination."
                 '(:role agent-question :events (agent-question-requested)))))
       (execute-kbd-macro (kbd "RET C-a C-k n o n e RET"))
       (should-not (default-value 'emacsvox-agent-shell-automatic-content-max-characters))
       (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "0")))
         (should-error (emacsvox-settings-integrations--agent-automatic-limit) :type 'user-error))
       (should-not (default-value 'emacsvox-agent-shell-automatic-content-max-characters))
       (should-not (file-exists-p custom-file))))))

(ert-deftest emacsvox-settings-integrations-agent-direct-viewport ()
  "The direct shortcut controls the viewport's session and returns to the viewport."
  (skip-unless (require 'agent-shell nil t))
  (require 'emacsvox-agent-shell)
  (require 'emacsvox-keymap)
  (emacsvox-test--with-settings
    (let ((shell (generate-new-buffer " *settings-agent-session*")))
      (unwind-protect
          (progn
            (with-current-buffer shell
              (setq major-mode 'agent-shell-mode)
              (setq-local emacsvox-agent-shell-speech-level 'auto))
            (with-current-buffer source (setq major-mode 'agent-shell-viewport-view-mode))
            (cl-letf (((symbol-function 'agent-shell-shell-buffer) (lambda (&rest _) shell)))
              (execute-kbd-macro (kbd "C-q C-e S s 5"))
              (should (eq (buffer-local-value 'emacsvox-agent-shell-speech-level shell) 'quiet))
              (should-not (local-variable-p 'emacsvox-agent-shell-speech-level source))
              (execute-kbd-macro (kbd "q"))
              (should-not transient--prefix)
              (should (eq (current-buffer) source))))
        (kill-buffer shell)))))

(ert-deftest emacsvox-settings-integrations-org-feedback-and-editors ()
  "Each table choice changes real spoken output; editors return without saving."
  (emacsvox-test--integration-defaults 'emacsvox-org
   (lambda ()
     (emacsvox-test--with-settings
       (set-default 'emacsvox-org-table-after-movement-function
                    'emacsvox-org-table-speak-current-element)
       (with-current-buffer source
         (org-mode)
         (erase-buffer)
         (insert "| Name | Count |\n|------+-------|\n| Apples | 5 |\n")
         (goto-char (point-min)) (search-forward "5"))
       (execute-kbd-macro (kbd "C-q C-e S"))
       (should (eq (oref transient--prefix command) 'emacsvox-settings-integrations--org))
       (cl-loop for expected in '("5" "Count" "Apples" "Count 5" "Apples 5" "Apples Count 5")
                for index from 1 do
         (execute-kbd-macro (vconcat (kbd "c") (number-to-string index)))
         (let (spoken)
           (cl-letf (((symbol-function 'emacsvox-aural-submit)
                      (lambda (text &rest _) (setq spoken (substring-no-properties text)))))
             (with-current-buffer source (emacsvox-org--present-table-after-movement)))
           (should (equal spoken expected))))
       (should-not (file-exists-p custom-file))
       (execute-kbd-macro (kbd "t"))
       (should (derived-mode-p 'Custom-mode))
       (execute-kbd-macro (kbd "q"))
       (should (eq (oref transient--prefix command) 'emacsvox-settings-integrations--org))
       (with-selected-window transient--window
         (should (equal (oref (button-get (button-at (point)) 'button-data) key) "t")))
       (should-not (file-exists-p custom-file))
       (execute-kbd-macro (kbd "c 2 w q"))
       (should-not transient--prefix)
       (should (eq (current-buffer) source))
       (should (file-exists-p custom-file))
       (set-default 'emacsvox-org-table-after-movement-function 'emacsvox-org-table-speak-current-element)
       (load custom-file nil t)
       (should (eq (default-value 'emacsvox-org-table-after-movement-function)
                   'emacsvox-org-table-speak-column-header))))))

(ert-deftest emacsvox-settings-integrations-org-and-notmuch-choice-help ()
  "Choice browsing and Help preserve defaults and local overrides until applying."
  (skip-unless (require 'notmuch nil t))
  (dolist (case '((emacsvox-org org-mode emacsvox-settings-integrations--org
                  emacsvox-org-table-after-movement-function
                  emacsvox-org-table-speak-current-element
                  emacsvox-org-table-speak-column-header
                  emacsvox-org-table-speak-both-headers-and-element
                  6 "Both headers and cell: read row, column, then cell"
                  "Buffer-local settings take precedence")
                 (emacsvox-notmuch notmuch-search-mode emacsvox-settings-integrations--notmuch
                  emacsvox-notmuch-search-completion-style adaptive summary silent
                  4 "Silent: suppress successful completion feedback"
                  "Failures remain audible in every style")))
    (emacsvox-test--integration-defaults (nth 0 case)
     (lambda ()
       (emacsvox-test--with-settings
         (let ((option (nth 3 case)) (initial (nth 4 case))
               (second (nth 5 case)) (last (nth 6 case))
               (count (nth 7 case)) spoken)
           (set-default option initial)
           (with-current-buffer source
             (setq major-mode (nth 1 case))
             (set (make-local-variable option) last))
           (cl-letf (((symbol-function 'emacsvox-aural-submit)
                      (lambda (text &rest args) (push (cons text args) spoken))))
             (execute-kbd-macro (kbd "C-q C-e S c"))
             (should (eq (oref transient--prefix command) 'emacsvox-settings-integrations--choice))
             (should (string-match-p "selected" (caar spoken)))
             (with-selected-window transient--window
               (should (equal (oref (button-get (button-at (point)) 'button-data) key) "1"))
               (should (= (how-many "^ +[1-6] " (point-min) (point-max)) count)))
             (execute-kbd-macro (kbd "<down> q"))
             (should (eq (default-value option) initial))
             (should (eq (oref transient--prefix command) (nth 2 case)))
             (execute-kbd-macro (kbd "c <down> RET"))
             (should (eq (default-value option) second))
             (should (eq (buffer-local-value option source) last))
             (should (eq (plist-get (cdar spoken) :interruption-policy) 'lane))
             (should (eq (plist-get (cdar spoken) :delivery-policy) 'replaceable))
             (with-selected-window transient--window
               (should (equal (oref (button-get (button-at (point)) 'button-data) key) "c")))
             (execute-kbd-macro (kbd "c"))
             (should (string-match-p "selected" (caar spoken)))
             (with-selected-window transient--window
               (should (equal (oref (button-get (button-at (point)) 'button-data) key) "2")))
             ;; Browse to the last choice, including Org's sixth row, without applying.
             (dotimes (_ (- count 2)) (execute-kbd-macro (kbd "<down>")))
             (should (string-match-p (nth 8 case) (caar spoken)))
             (should (eq (default-value option) second))
             ;; Asking about another key must still restore the browsed choice.
             (execute-kbd-macro (kbd "? 1"))
             (should (derived-mode-p 'help-mode))
             (should (string-match-p (nth 9 case) (caar spoken)))
             (should (string-match-p "global default" (caar spoken)))
             (should (string-match-p "Use w" (caar spoken)))
             (should-not (string-match-p "Permissions and errors" (caar spoken)))
             (execute-kbd-macro (kbd "q"))
             (should (string-match-p (nth 8 case) (caar spoken)))
             (with-selected-window transient--window
               (should (equal (oref (button-get (button-at (point)) 'button-data) key)
                              (number-to-string count))))
             (execute-kbd-macro (kbd "RET"))
             (should (eq (default-value option) last))
             (should (eq (oref transient--prefix command) (nth 2 case)))
             (should (eq (buffer-local-value option source) last))
             (should-not (file-exists-p custom-file))
             (execute-kbd-macro (kbd "c"))
             (should (string-match-p "selected" (caar spoken)))
             (with-selected-window transient--window
               (should (equal (oref (button-get (button-at (point)) 'button-data) key)
                              (number-to-string count))))
             (execute-kbd-macro (kbd "q q"))
             (should-not transient--prefix)
             (should (eq (current-buffer) source)))))))))

(ert-deftest emacsvox-settings-integrations-markdown-startup-and-save ()
  "The default affects new Markdown buffers and survives an explicit Save."
  (skip-unless (require 'markdown-mode nil t))
  (emacsvox-test--integration-defaults 'emacsvox-markdown
   (lambda ()
     (emacsvox-test--with-settings
       (set-default 'emacsvox-markdown-auto-reading-mode nil)
       (with-current-buffer source (markdown-mode))
       (execute-kbd-macro (kbd "C-q C-e S"))
       (should (eq (oref transient--prefix command) 'emacsvox-settings-integrations--markdown))
       (execute-kbd-macro (kbd "r"))
       (should (default-value 'emacsvox-markdown-auto-reading-mode))
       (should-not (buffer-local-value 'emacsvox-markdown-reading-mode source))
       (with-temp-buffer
         (markdown-mode)
         (should emacsvox-markdown-reading-mode))
       (should-not (file-exists-p custom-file))
       (execute-kbd-macro (kbd "? r"))
       (should (derived-mode-p 'help-mode))
       (should (string-match-p "without switching existing buffers" (buffer-string)))
       (execute-kbd-macro (kbd "q w q"))
       (should-not transient--prefix)
       (should (eq (current-buffer) source))
       (set-default 'emacsvox-markdown-auto-reading-mode nil)
       (load custom-file nil t)
       (should (default-value 'emacsvox-markdown-auto-reading-mode))
       ;; GFM has the same contextual entry; switching off preserves active readers.
       (with-current-buffer source
         (gfm-mode)
         (should emacsvox-markdown-reading-mode)
         (setq-local emacsvox-markdown-auto-reading-mode 'local-override))
       (execute-kbd-macro (kbd "C-e S r q"))
       (should-not (default-value 'emacsvox-markdown-auto-reading-mode))
       (should (buffer-local-value 'emacsvox-markdown-reading-mode source))
       (should (eq (buffer-local-value 'emacsvox-markdown-auto-reading-mode source) 'local-override))
       (with-temp-buffer
         (markdown-mode)
         (should-not emacsvox-markdown-reading-mode))))))

(ert-deftest emacsvox-settings-integrations-info-choice-help-and-save ()
  "Browse, Help and cancel preserve Info defaults; selection and Save are explicit."
  (emacsvox-test--integration-defaults 'emacsvox-info
   (lambda ()
     (emacsvox-test--with-settings
       (set-default 'emacsvox-info-select-node-speak-chunk 'screenfull)
       (with-current-buffer source
         (setq major-mode 'Info-mode)
         (setq-local emacsvox-info-select-node-speak-chunk 'local-override))
       (execute-kbd-macro (kbd "C-q C-e S c"))
       (with-selected-window transient--window
         (should (= (how-many "^ +[1-6] " (point-min) (point-max)) 2)))
       (execute-kbd-macro (kbd "<down> ? 1"))
       (should (derived-mode-p 'help-mode))
       (should (string-match-p "window height" (buffer-string)))
       (should-not (string-match-p "Permissions and errors" (buffer-string)))
       (execute-kbd-macro (kbd "q"))
       (with-selected-window transient--window
         (should (equal (oref (button-get (button-at (point)) 'button-data) key) "2")))
       (execute-kbd-macro (kbd "q"))
       (should (eq (default-value 'emacsvox-info-select-node-speak-chunk) 'screenfull))
       (with-selected-window transient--window
         (should (equal (oref (button-get (button-at (point)) 'button-data) key) "c")))
       (execute-kbd-macro (kbd "c 2"))
       (should (eq (default-value 'emacsvox-info-select-node-speak-chunk) 'node))
       (should (eq (buffer-local-value 'emacsvox-info-select-node-speak-chunk source) 'local-override))
       (should-not (file-exists-p custom-file))
       (execute-kbd-macro (kbd "w q"))
       (should (eq (current-buffer) source))
       (set-default 'emacsvox-info-select-node-speak-chunk 'screenfull)
       (load custom-file nil t)
       (should (eq (default-value 'emacsvox-info-select-node-speak-chunk) 'node))
       ;; The saved choice reaches the existing node reader; local values survive.
       (let (read)
         (cl-letf (((symbol-function 'emacsvox-speak--buffer) (lambda (&rest _) (setq read 'node)))
                   ((symbol-function 'emacsvox-info-speak-current-window) (lambda () (setq read 'screenfull)))
                   ((symbol-function 'emacsvox--present-code-line) (lambda (&rest _) (setq read 'line))))
           (with-temp-buffer (emacsvox-info-visit-node))
           (should (eq read 'node))
           (with-current-buffer source (emacsvox-info-visit-node))
           (should (eq read 'line))))
       ;; Preserve a previously configured value outside the menu's two choices.
       (set-default 'emacsvox-info-select-node-speak-chunk 'line)
       (execute-kbd-macro (kbd "C-e S c q q"))
       (should (eq (default-value 'emacsvox-info-select-node-speak-chunk) 'line))))))

(ert-deftest emacsvox-settings-integrations-eww-outline-session-choices ()
  "Outline choices preserve drafts, source text, point, and other buffers."
  (require 'emacsvox-eww)
  (emacsvox-test--with-settings
    (with-current-buffer source
      (eww-mode)
      (setq-local outline-search-function #'ignore))
    (let ((before (with-current-buffer source (list (buffer-string) (point))))
          (defaults (mapcar #'default-value '(outline-search-function outline-regexp outline-level))))
      (cl-letf (((symbol-function 'eww-reload) (lambda (&rest _) (ert-fail "Unexpected page reload"))))
        (execute-kbd-macro (kbd "C-q C-e S o <down>"))
        (should (eq (buffer-local-value 'outline-search-function source) #'ignore))
        (execute-kbd-macro (kbd "? 2"))
        (should (derived-mode-p 'help-mode))
        (should (string-search "captured EWW buffer" (buffer-string)))
        (execute-kbd-macro (kbd "q q"))
        (should (eq (emacsvox-test--menu-focused-command) 'emacsvox-settings-integrations--eww-outline))
        (should (eq (buffer-local-value 'outline-search-function source) #'ignore))
        (execute-kbd-macro (kbd "o 2"))
        (should-not (buffer-local-value 'outline-search-function source))
        (should (equal (buffer-local-value 'outline-regexp source) "^ *[•0-9]+\\.? "))
        (execute-kbd-macro (kbd "o 1"))
        (should (eq (buffer-local-value 'outline-search-function source) #'shr-outline-search))
        (should (eq (buffer-local-value 'outline-level source) #'shr-outline-level))
        (should (equal before (with-current-buffer source (list (buffer-string) (point))))))
      (should (equal defaults (mapcar #'default-value '(outline-search-function outline-regexp outline-level))))
      (should-not (file-exists-p custom-file))
      (with-current-buffer source (text-mode))
      (should-error (emacsvox-settings-integrations--eww-outline) :type 'user-error))))

(ert-deftest emacsvox-settings-integrations-eww-identity-global-session ()
  "Identity choices affect URL headers globally only on selection and are not saved."
  (require 'emacsvox-eww)
  (require 'url-http)
  (let ((original (default-value 'emacsvox-eww-masquerade))
        (emacsvox-eww-masquerade-as "User-Agent: TestBrowser\r\n"))
    (unwind-protect
        (emacsvox-test--integration-defaults 'emacsvox-eww
         (lambda ()
           (emacsvox-test--with-settings
             (set-default 'emacsvox-eww-masquerade t)
             (execute-kbd-macro
              (vconcat (kbd "/") "EWW browser identity default for Emacs HTTP requests" (kbd "RET")))
             (should (eq (emacsvox-test--menu-focused-command) 'emacsvox-settings-integrations--eww-identity))
             (execute-kbd-macro (kbd "RET <down> ? 2"))
             (should (string-search "outside EWW" (buffer-string)))
             (should (default-value 'emacsvox-eww-masquerade))
             (execute-kbd-macro (kbd "q q"))
             (should (default-value 'emacsvox-eww-masquerade))
             (execute-kbd-macro (kbd "m 2"))
             (with-temp-buffer
               (should (equal (url-http-user-agent-string) "User-Agent: URL/Emacs \r\n")))
             (should (equal
                      (emacsvox--advice-eww-follow-link-around #'url-http-user-agent-string)
                      "User-Agent: TestBrowser\r\n"))
             (should-not (default-value 'emacsvox-eww-masquerade))
             (execute-kbd-macro (kbd "m 1"))
             (with-temp-buffer
               (should (equal (url-http-user-agent-string) "User-Agent: TestBrowser\r\n")))
             (should-not (file-exists-p custom-file))
             (execute-kbd-macro (kbd "w"))
             (with-temp-buffer
               (insert-file-contents custom-file)
               (should-not (string-search "emacsvox-eww-masquerade" (buffer-string)))))))
      (set-default 'emacsvox-eww-masquerade original))))

(ert-deftest emacsvox-settings-integrations-eww-rendering-and-save ()
  "Image changes affect subsequent rendering without reloading or losing overrides."
  (require 'shr)
  (let ((old-shr (default-value 'shr-inhibit-images)))
    (unwind-protect
        (emacsvox-test--integration-defaults 'emacsvox-eww
         (lambda ()
           (emacsvox-test--with-settings
             (set-default 'emacsvox-eww-autospeak t)
             (set-default 'emacsvox-eww-inhibit-images nil)
             (set-default 'shr-inhibit-images nil)
             (with-current-buffer source
               (eww-mode)
               (setq-local shr-inhibit-images 'local-override))
             (cl-letf (((symbol-function 'eww-reload)
                        (lambda (&rest _) (ert-fail "Settings must not reload a page"))))
               (execute-kbd-macro (kbd "C-q C-e S"))
               (should (eq (oref transient--prefix command) 'emacsvox-settings-integrations--eww))
               (execute-kbd-macro (kbd "s i"))
               (should-not (default-value 'emacsvox-eww-autospeak))
               (should (default-value 'emacsvox-eww-inhibit-images))
               (should (default-value 'shr-inhibit-images))
               (should (eq (buffer-local-value 'shr-inhibit-images source) 'local-override))
               (let (displayed)
                 (emacsvox--advice-eww-display-image-around (lambda (_) (setq displayed t)) source)
                 (should-not displayed)
                 (execute-kbd-macro (kbd "i"))
                 (emacsvox--advice-eww-display-image-around (lambda (_) (setq displayed t)) source)
                 (should displayed))
               (should-not (file-exists-p custom-file))
               (execute-kbd-macro (kbd "A"))
               (should (derived-mode-p 'Custom-mode))
               (execute-kbd-macro (kbd "q"))
               (with-selected-window transient--window
                 (should (equal (oref (button-get (button-at (point)) 'button-data) key) "A")))
               (execute-kbd-macro (kbd "i w q"))
               (should-not transient--prefix)
               (should (eq (current-buffer) source))
               (set-default 'emacsvox-eww-autospeak t)
               (set-default 'emacsvox-eww-inhibit-images nil)
               (load custom-file nil t)
               (should-not (default-value 'emacsvox-eww-autospeak))
               (should (default-value 'emacsvox-eww-inhibit-images))))))
      (set-default 'shr-inhibit-images old-shr))))

(ert-deftest emacsvox-settings-integrations-notmuch-limits-and-save ()
  "Mail limits support arrows, exact input and explicit persistence from each view."
  (skip-unless (require 'notmuch nil t))
  (emacsvox-test--integration-defaults 'emacsvox-notmuch
   (lambda ()
     (emacsvox-test--with-settings
       (set-default 'emacsvox-notmuch-search-completion-style 'adaptive)
       (set-default 'emacsvox-notmuch-automatic-field-character-limit 256)
       (execute-kbd-macro (kbd "C-q"))
       (dolist (mode '(notmuch-hello-mode notmuch-search-mode notmuch-show-mode notmuch-tree-mode))
         ;; Identify each view without opening a database or starting a search.
         (with-current-buffer source (setq major-mode mode))
         (execute-kbd-macro (kbd "C-e S"))
         (should (eq (oref transient--prefix command) 'emacsvox-settings-integrations--notmuch))
         (execute-kbd-macro (kbd "q"))
         (should-not transient--prefix)
         (should (eq (current-buffer) source)))
       (execute-kbd-macro (kbd "C-e S"))
       (cl-loop for expected in '(adaptive summary cue silent)
                for index from 1 do
         (execute-kbd-macro (vconcat (kbd "c") (number-to-string index)))
         (should (eq (default-value 'emacsvox-notmuch-search-completion-style) expected)))
       (with-selected-window transient--window
         (transient--goto-button (transient-suffix-object 'emacsvox-settings-integrations--notmuch-field-characters)))
       (let (spoken)
         (cl-letf (((symbol-function 'emacsvox-aural-submit)
                    (lambda (text &rest _) (when (stringp text) (push text spoken)))))
           (execute-kbd-macro (kbd "S-<right>"))
           (should (string-match-p "Per-field characters: 356" (car spoken)))))
       (execute-kbd-macro (kbd "RET C-a C-k 5 0 0 RET S-<left>"))
       (should (= (default-value 'emacsvox-notmuch-automatic-field-character-limit) 400))
       (execute-kbd-macro (kbd "b C-a C-k n o n e RET t C-a C-k 9 0 0 RET B C-a C-k 2 0 0 0 RET"))
       (should-not (default-value 'emacsvox-notmuch-automatic-field-byte-limit))
       (should (= (default-value 'emacsvox-notmuch-automatic-total-character-limit) 900))
       (should (= (default-value 'emacsvox-notmuch-automatic-total-byte-limit) 2000))
       (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "-1")))
         (should-error (emacsvox-settings-integrations--notmuch-total-bytes) :type 'user-error))
       (should-not (file-exists-p custom-file))
       (execute-kbd-macro (kbd "c 2 w q"))
       (set-default 'emacsvox-notmuch-search-completion-style 'silent)
       (set-default 'emacsvox-notmuch-automatic-field-character-limit 1)
       (load custom-file nil t)
       (should (eq (default-value 'emacsvox-notmuch-search-completion-style) 'summary))
       (should (= (default-value 'emacsvox-notmuch-automatic-field-character-limit) 400))
       (with-temp-buffer
         (insert-file-contents custom-file)
         (should-not (string-match-p "search-result-fields\\|show-message-fields\\|status-icons" (buffer-string))))))))

(ert-deftest emacsvox-settings-integrations-discovery-custom-options ()
  "Named searches focus the option, then open its editor and restore focus."
  (require 'agent-shell)
  (require 'emacsvox-agent-shell)
  (require 'notmuch)
  (require 'emacsvox-notmuch)
  (emacsvox-test--with-settings
    (dolist (case '(("Notmuch spoken search field separator"
                     emacsvox-settings-integrations--notmuch-search-separator
                     emacsvox-notmuch-search-field-separator)
                    ("Notmuch spoken message field separator"
                     emacsvox-settings-integrations--notmuch-show-separator
                     emacsvox-notmuch-show-field-separator)
                    ("Agent Shell status icon spoken labels"
                     emacsvox-settings-integrations--agent-status-labels
                     emacsvox-agent-shell-status-speech-labels)
                    ("Agent Shell out-of-turn speech delay"
                     emacsvox-settings-integrations--agent-speech-delay
                     emacsvox-agent-shell-speech-delay)))
      (let ((before (copy-tree (symbol-value (nth 2 case))))
            (customize (symbol-function 'customize-option)) opened)
        (cl-letf (((symbol-function 'customize-option)
                   (lambda (option &rest args)
                     (setq opened option)
                     (apply customize option args))))
          (execute-kbd-macro (vconcat (kbd "/") (car case) (kbd "RET")))
          (should-not opened)
          (should (eq (emacsvox-test--menu-focused-command) (nth 1 case)))
          (execute-kbd-macro (kbd "RET"))
          (should (eq opened (nth 2 case)))
          (should (derived-mode-p 'Custom-mode))
          (execute-kbd-macro (kbd "q"))
          (should (eq (emacsvox-test--menu-focused-command) (nth 1 case)))
          (should (equal (symbol-value (nth 2 case)) before))
          (should-not (file-exists-p custom-file))
          (execute-kbd-macro (kbd "q")))))))

(ert-deftest emacsvox-settings-integrations-notmuch-structured-return ()
  "Structured editors preserve order, custom formatters and their own save boundary."
  (skip-unless (require 'notmuch nil t))
  (require 'emacsvox-notmuch)
  (emacsvox-test--with-settings
    (let* ((formatter (lambda (_) "Custom field"))
           (emacsvox-notmuch-search-result-fields (list 'subject formatter 'authors))
           (emacsvox-notmuch-show-message-fields '(tags from))
           (emacsvox-notmuch-search-status-icons '(("unread") ("flagged" . mark-object)))
           (emacsvox-notmuch-show-status-icons '(("replied" . mail-replied)))
           (fields (copy-sequence emacsvox-notmuch-search-result-fields)))
      (with-current-buffer source (setq major-mode 'notmuch-search-mode))
      (execute-kbd-macro (kbd "C-q C-e S"))
      (dolist (style '(continuous section-wrap section-stop))
        (let ((emacsvox-transient-navigation-style style)
              (emacsvox-transient-section-announcement-order 'by-movement)
              speech)
          (cl-letf (((symbol-function 'emacsvox-aural-submit)
                     (lambda (text &rest _) (push text speech))))
            (dolist (section '(("Status feedback (global)" "c")
                               ("Reading limits (global); w saves" "f")
                               ("Defaults and advanced settings" "w")
                               ("Finish" "q")))
              (execute-kbd-macro (kbd "<right>"))
              (should (string-prefix-p (concat (car section) ".") (car speech)))
              (with-selected-window transient--window
                (should (equal (oref (button-get (button-at (point)) 'button-data) key)
                               (cadr section)))))
            (execute-kbd-macro (kbd "<left> <left> <left> <left>"))
            (should (string-prefix-p "Spoken content: save inside each editor."
                                     (car speech)))))
        (should (equal emacsvox-notmuch-search-result-fields fields))
        (should-not (file-exists-p custom-file)))
      (dolist (key '("s" "m" "i" "I" "A"))
        (execute-kbd-macro (kbd key))
        (should (derived-mode-p 'Custom-mode))
        (execute-kbd-macro (kbd "q"))
        (should (eq (oref transient--prefix command) 'emacsvox-settings-integrations--notmuch))
        (with-selected-window transient--window
          (should (equal (oref (button-get (button-at (point)) 'button-data) key) key)))
        (should-not (file-exists-p custom-file)))
      (should (equal emacsvox-notmuch-search-result-fields fields))
      (should (eq (cadr emacsvox-notmuch-search-result-fields) formatter))
      (should (equal emacsvox-notmuch-show-message-fields '(tags from)))
      (should (equal emacsvox-notmuch-search-status-icons '(("unread") ("flagged" . mark-object))))
      (execute-kbd-macro (kbd "p"))
      (should (derived-mode-p 'emacsvox-aural-feature-fragments-mode))
      (execute-kbd-macro (kbd "q"))
      (should (eq (oref transient--prefix command) 'emacsvox-settings-integrations--notmuch))
      (with-selected-window transient--window
        (should (equal (oref (button-get (button-at (point)) 'button-data) key) "p")))
      (should-not (file-exists-p custom-file))
      (execute-kbd-macro (kbd "q"))
      (should-not transient--prefix)
      (should (eq (current-buffer) source)))))

(ert-deftest emacsvox-settings-changes-separates-local-default-saved-and-draft ()
  "The snapshot distinguishes three option values and an unsaved cue without writes."
  (emacsvox-test--with-settings
    (let* ((symbol 'emacsvox-test-changed-setting)
           (old-plist (symbol-plist symbol))
           (emacsvox-line-cues--drafts (make-hash-table :test #'eq))
           before)
      (unwind-protect
          (progn
            (put symbol 'custom-type 'integer)
            (put symbol 'standard-value '(0))
            (customize-save-variable symbol 3)
            (set-default symbol 5)
            (with-current-buffer source (set (make-local-variable symbol) 7))
            (setq before (with-temp-buffer (insert-file-contents custom-file) (buffer-string)))
            (puthash 'boundary '(:initial bundled :value silent) emacsvox-line-cues--drafts)
            (execute-kbd-macro (kbd "d"))
            (should (derived-mode-p 'emacsvox-settings-changes-mode))
            (should (eq emacsvox-settings-changes--source source))
            (let ((row (cadr (assq symbol tabulated-list-entries))))
              (should (equal (aref row 1) "7"))
              (should (equal (aref row 2) "5"))
              (should (equal (aref row 3) "3"))
              (should (string-match-p "Buffer override; default changed" (aref row 4))))
            (should (assoc '(emacsvox-line-cues--drafts boundary) tabulated-list-entries))
            (emacsvox-aural-ui-goto-row symbol)
            (execute-kbd-macro (kbd "g"))
            (should (eq (tabulated-list-get-id) symbol))
            (should (equal before (with-temp-buffer (insert-file-contents custom-file) (buffer-string))))
            (should (eq (plist-get (gethash 'boundary emacsvox-line-cues--drafts) :value) 'silent))
            (execute-kbd-macro (kbd "q"))
            (should (eq (oref transient--prefix command) 'emacsvox-aural-menu))
            (with-selected-window transient--window
              (should (eq (oref (button-get (button-at (point)) 'button-data) command)
                          'emacsvox-settings-changes))))
        (with-current-buffer source (kill-local-variable symbol))
        (makunbound symbol)
        (setplist symbol old-plist)))))

(ert-deftest emacsvox-settings-changes-protects-unfinished-editor-names ()
  "Keep a marked part of an editor name live across draft views."
  (require 'emacsvox-test-speech)
  (with-temp-buffer
    (rename-buffer "Blue Pears Pie" t)
    (setq-local header-line-format (propertize "Pears" 'secret t))
    (let ((draft (current-buffer)) (emacsvox-aural-history-record-interface-presentations t)
          names opened)
      (with-temp-buffer
        (cl-letf (((symbol-function 'emacsvox-aural-home--pending-drafts)
                   (lambda () (list draft (current-buffer))))
                  ((symbol-function 'emacsvox-aural-voice-workbench--dirty-buffer) (lambda () draft))
                  ((symbol-function 'completing-read)
                   (lambda (_prompt choices &rest _)
                     (setq names (mapcar #'car choices))
                     (buffer-name draft)))
                  ((symbol-function 'emacsvox-aural-ui-pop-to-buffer)
                   (lambda (buffer) (setq opened buffer))))
          (emacsvox-aural-home-drafts)
          (should (eq draft opened))
          (let ((warning (should-error (emacsvox-aural-voice-workbench--ensure-clean) :type 'user-error)))
            (dolist (text (list (car names) (cadr warning)))
              (should (string-search "Pears" text))
              (should-not (string-search "Pears" (emacsvox-aural--history-string text)))))
          (emacsvox-settings-changes-mode)
          (setq tabulated-list-entries (emacsvox-settings-changes--drafts))
          (tabulated-list-print)
          (should (emacsvox-aural-ui-goto-row (list 'draft (buffer-name draft))))
          (emacsvox-test--check-live-only
           (emacsvox-test--command-output (key-binding (kbd "RET"))) "Pears"))))))

(ert-deftest emacsvox-settings-changes-route-restart-advice-matches-worker ()
  "Distinguish a live route, a lost reply and a worker needing restart."
  (let ((tts-program "omnivox") (tts-notification-device "left")
        (tts-speaker-process (make-pipe-process :name "route-state" :noquery t))
        (omnivox-audio-channels--pending nil))
    (unwind-protect
        (cl-flet ((state () (aref (cadr (emacsvox-settings-changes--option
                                         'tts-notification-device (current-buffer))) 4)))
          (should (string-search "restart speech" (state)))
          (process-put tts-speaker-process 'omnivox--control-capabilities
                       '(:features ("audio_channel_selection_v1")))
          (should (omnivox-audio-channels--live-p))
          (should-not (string-search "restart speech" (state)))
          (setq omnivox-audio-channels--pending '(("omnivox" :channel "right")))
          (should (string-search "unconfirmed" (state)))
          (should (equal tts-notification-device "left"))
          (should omnivox-audio-channels--pending))
      (delete-process tts-speaker-process))))

(ert-deftest emacsvox-settings-changes-speech-and-saved-nil ()
  "Saved nil is distinct from no save, and row speech names each scope."
  (emacsvox-test--with-settings
    (let* ((symbol (make-symbol "emacsvox-test-saved-nil")) heard)
      (put symbol 'saved-value '(nil))
      (should (equal "nil" (emacsvox-settings-changes--saved symbol)))
      (put symbol 'saved-value nil)
      (should (equal "No Customize save" (emacsvox-settings-changes--saved symbol)))
      (execute-kbd-macro (kbd ". d"))
      (let ((row (tabulated-list-get-entry)))
        (cl-letf (((symbol-function 'emacsvox-aural-ui-speak) (lambda (text) (setq heard text))))
          (emacsvox-settings-changes--speak))
        (should (string-match-p (regexp-quote (aref row 0)) heard))
        (should (string-match-p "Current:.*Global default:.*Saved startup or draft baseline:" heard)))
      (execute-kbd-macro (kbd "q"))
      (should (eq (oref transient--prefix command) 'emacsvox-settings-buffer))
      (should-not (file-exists-p custom-file)))))

(ert-deftest emacsvox-settings-changes-protects-printed-values-and-speech ()
  "Keep visible values in the row, including marked parts of a saved list."
  (require 'emacsvox-test-speech)
  (let* ((symbol (make-symbol "emacsvox-sample"))
         (current (concat "Blue " (propertize "Pears" 'secret t)
                          (propertize " Mute" 'personality 'inaudible) " Pie"))
         (saved (list "Plum" (propertize "Lemon" 'secret t)))
         (global (concat "Red " (propertize "Peach" 'eww-form '(:type "password" :value "Peach"))))
         (emacsvox-aural-history-record-interface-presentations t))
    (put symbol 'custom-type 'sexp)
    (put symbol 'standard-value '(nil))
    (put symbol 'saved-value (list (list 'quote saved)))
    (set-default symbol global)
    (with-temp-buffer
      (set (make-local-variable symbol) current)
      (let ((source (current-buffer)))
        (with-temp-buffer
          (emacsvox-settings-changes-mode)
          (setq-local voice-lock-mode t)
          (setq emacsvox-settings-changes--source source
                tabulated-list-entries (list (emacsvox-settings-changes--option symbol source)))
          (tabulated-list-print)
          (goto-char (point-min))
          (let ((row (tabulated-list-get-entry)))
            (should (equal (aref row 1) "\"Blue Pears Mute Pie\""))
            (should (equal (aref row 2) "\"Red hidden password\""))
            (should (equal (aref row 3) "(\"Plum\" \"Lemon\")"))
            (should-not (string-search "Peach" (prin1-to-string row))))
          (let ((out (emacsvox-test--command-output (key-binding (kbd "RET")))))
            (emacsvox-test--check-live-only out "Pears")
            (emacsvox-test--check-live-only out "Lemon")
            (should-not (string-search "Mute" (car out)))
            (should-not (string-search "Peach" (prin1-to-string out)))
            (dolist (word '("Blue" "Pie" "Plum"))
              (should (string-search word (nth 2 out))))))))
    (should (get-text-property 5 'secret current))
    (should (string-search "Peach" global))
    (should (get-text-property 0 'secret (cadr saved)))))

(ert-deftest emacsvox-settings-changes-bounds-marked-expressions ()
  "Keep quoting and abbreviation from exposing the original string."
  (let* ((marked (propertize "Blue \"Pears\"" 'secret t))
         (plain '((a b . c) (quote (one two))))
         (symbol (make-symbol "emacsvox-sample"))
         (form (propertize "Peach" 'emacsvox-aural--password-source 'concealed-text)))
    (should (equal (emacsvox-settings-changes--print symbol plain) (prin1-to-string plain)))
    (let ((text (emacsvox-settings-changes--print symbol (vector (cons 'sample marked)))))
      (should (equal text "[(sample . \"Blue \\\"Pears\\\"\")]"))
      (should (equal (emacsvox-aural--history-string text) "[(sample . \"hidden password\")]")))
    (dotimes (_ 6) (setq form (list 'quote form)))
    (put symbol 'saved-value (list form))
    (should-not (string-search "Peach" (emacsvox-settings-changes--saved symbol)))
    (should-not (string-search "Pears" (emacsvox-settings-changes--print
                                        symbol (append (make-list 12 nil) (list marked)))))
    (let ((cycle (list marked)))
      (setcdr cycle cycle)
      (let ((text (emacsvox-settings-changes--print symbol cycle)))
        (should (string-search "..." text))
        (should-not (string-search "Pears" (emacsvox-aural--history-string text)))))))

(ert-deftest emacsvox-settings-changes-keeps-api-keys-out-of-rows-and-speech ()
  "Keep the scope of each API key visible without disclosing its value."
  (require 'emacsvox-bookshare)
  (require 'emacsvox-google)
  (dolist (symbol '(emacsvox-bookshare-api-key emacsvox-google-kg-key))
    (cl-letf (((default-value symbol) "example-secret-default")
              ((get symbol 'saved-value) '("example-secret-saved")))
      (with-temp-buffer
        (set (make-local-variable symbol) "example-secret-local")
        (let ((source (current-buffer)) spoken)
          (with-temp-buffer
            (emacsvox-settings-changes-mode)
            (setq emacsvox-settings-changes--source source)
            (emacsvox-settings-changes-refresh)
            (should (emacsvox-aural-ui-goto-row symbol))
            (let ((row (tabulated-list-get-entry)))
              (should (equal (seq-subseq row 1 4)
                             ["Configured" "Configured" "Configured"]))
              (should (string-match-p "Buffer override" (aref row 4))))
            (should-not (string-search "example-secret" (buffer-string)))
            (cl-letf (((symbol-function 'tts-speak)
                       (lambda (text) (setq spoken text))))
              (call-interactively (key-binding (kbd "RET"))))
            (should (string-search "Configured" spoken))
            (should-not (string-search "example-secret" spoken))))
        (set symbol "")
        (set-default symbol nil)
        (put symbol 'saved-value '((getenv "example-secret-name")))
        (let ((row (cadr (emacsvox-settings-changes--option symbol (current-buffer)))))
          (should (equal (seq-subseq row 1 4)
                         ["Unset" "Unset" "Expression hidden"]))))
      (put symbol 'saved-value '((quote "example-secret-quoted")))
      (should (equal (emacsvox-settings-changes--saved symbol) "Configured"))
      (put symbol 'saved-value '(nil))
      (should (equal (emacsvox-settings-changes--saved symbol) "Unset"))
      (put symbol 'saved-value nil)
      (should (equal (emacsvox-settings-changes--saved symbol) "No Customize save")))))

(ert-deftest emacsvox-settings-changes-retained-voice-status-is-read-only ()
  "A pending voice draft is reported through its owning status without saving it."
  (emacsvox-test--with-voice-editor
    (emacsvox-aural-voice-editor-open 'reading-owned 'bolden)
    (emacsvox-aural-voice-editor--put :automatic-sample nil)
    (emacsvox-aural-voice-editor--set 'average-pitch 7)
    (let* ((before (emacsvox-aural-read-user-data))
           (draft (emacsvox-aural-voice-editor--draft))
           (working (copy-tree (emacsvox-aural-voice-draft-working draft)))
           (row (assoc '(draft "Voice bolden in reading-owned") (emacsvox-settings-changes--drafts))))
      (should row)
      (should (equal (aref (cadr row) 4) (plist-get (emacsvox-aural-voice-drafts--status draft) :label)))
      (should (equal working (emacsvox-aural-voice-draft-working draft)))
      (should (equal before (emacsvox-aural-read-user-data)))
      (should-not requests)
      (should-not callbacks))))

(ert-deftest emacsvox-settings-training-voice-editor-apply-save-and-return ()
  "Training voice discovery preserves state until Apply and saves separately."
  (require 'emacsvox-aural-explanation)
  (let ((original (default-value 'emacsvox-aural-training-voice))
        (properties (copy-tree (symbol-plist 'emacsvox-aural-training-voice)))
        (emacsvox-aural-training-mode nil))
    (unwind-protect
        (emacsvox-test--with-settings
          (set-default 'emacsvox-aural-training-voice 'annotate)
          (execute-kbd-macro
           (vconcat (kbd "/") "Training explanation voice" (kbd "RET")))
          (should (eq (emacsvox-test--menu-focused-command) 'emacsvox-settings-workflows--training-voice))
          (should (eq (default-value 'emacsvox-aural-training-voice) 'annotate))
          (execute-kbd-macro (kbd "RET"))
          (should (derived-mode-p 'Custom-mode))
          (should (equal (mapcar #'widget-value custom-options) '(emacsvox-aural-training-voice)))
          (let* ((widget (car custom-options))
                 (child (car (widget-get widget :children))))
            (widget-value-set child 'bolden)
            (should (eq (default-value 'emacsvox-aural-training-voice) 'annotate))
            (custom-variable-set widget)
            (should (eq (default-value 'emacsvox-aural-training-voice) 'bolden))
            (should-not (file-exists-p custom-file))
            (should-not emacsvox-aural-training-mode)
            (let (voice)
              (cl-letf (((symbol-function 'emacsvox-aural-compile-voice)
                         (lambda (name) (setq voice name) 'inaudible)))
                (emacsvox-aural-explanation--queue-training-explanation "Example"))
              (should (eq voice 'bolden)))
            (custom-variable-save widget))
          (should (file-exists-p custom-file))
          (should (derived-mode-p 'Custom-mode))
          ;; Inside the editable symbol field, q must remain ordinary text.
          (execute-kbd-macro (kbd "M-<"))
          (should (eq (key-binding (kbd "q")) #'emacsvox-settings--custom-quit))
          (should (functionp emacsvox-aural-ui--return-function))
          (execute-kbd-macro (kbd "q"))
          (should (eq (oref transient--prefix command) 'emacsvox-settings-presentation))
          (should (eq (emacsvox-test--menu-focused-command) 'emacsvox-settings-workflows--training-voice))
          (set-default 'emacsvox-aural-training-voice 'annotate)
          (load custom-file nil t)
          (should (eq (default-value 'emacsvox-aural-training-voice) 'bolden))
          (should-not emacsvox-aural-training-mode))
      (set-default 'emacsvox-aural-training-voice original)
      (setplist 'emacsvox-aural-training-voice properties))))

(ert-deftest emacsvox-settings-history-enter-and-return ()
  "Enter opens history policy from its parent and restores the invoking item."
  (emacsvox-test--with-settings
    (let ((emacsvox-transient-navigation-style 'continuous))
      (execute-kbd-macro (kbd "f <right> <down>"))
      (dolist (key '("RET" "<return>"))
        (with-selected-window transient--window
          (should (eq (oref (button-get (button-at (point)) 'button-data) command)
                      'emacsvox-settings-history)))
        (execute-kbd-macro (kbd key))
        (should (eq (oref transient--prefix command) 'emacsvox-settings-history))
        (should (eq (emacsvox-aural-menu--source (emacsvox-aural-menu--context)) source))
        (execute-kbd-macro (kbd "q"))
        (should (eq (oref transient--prefix command) 'emacsvox-settings-feedback)))
      (should-not (file-exists-p custom-file)))))

(ert-deftest emacsvox-settings-history-controls ()
  "Navigation is inert; adjustments trim oldest records and Save is explicit."
  (emacsvox-test--with-settings
    (let ((emacsvox-aural-presentation-history-limit 3)
          (emacsvox-aural-history-record-interface-presentations nil)
          (emacsvox-aural-presentation-history (list 'new 'middle 'old))
          speech)
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (lambda (text &rest args) (push (cons text args) speech)))
                ;; Numeric entry can play minibuffer cues. This test controls
                ;; the history records so it can check trimming and saving.
                ((symbol-function 'emacsvox-icon) #'ignore))
        (execute-kbd-macro (kbd "f H <down> <down> <up>"))
        (should (= emacsvox-aural-presentation-history-limit 3))
        (should (equal emacsvox-aural-presentation-history '(new middle old)))
        (execute-kbd-macro (kbd "S-<left>"))
        (should (= emacsvox-aural-presentation-history-limit 2))
        (should (equal (caar speech) "History limit: 2"))
        (should (equal emacsvox-aural-presentation-history '(new middle)))
        (should (eq (plist-get (cdar speech) :delivery-policy) 'replaceable))
        (should (eq (plist-get (cdar speech) :interruption-policy) 'lane))
        (execute-kbd-macro (kbd "S-<right> RET 3 RET i"))
        (should (= emacsvox-aural-presentation-history-limit 3))
        (should (= (length emacsvox-aural-presentation-history) 2))
        (should emacsvox-aural-history-record-interface-presentations)
        (should-not (file-exists-p custom-file))
        (execute-kbd-macro (kbd "w"))
        (with-temp-buffer
          (insert-file-contents custom-file)
          (should (search-forward "emacsvox-aural-presentation-history-limit 3" nil t))
          (goto-char (point-min))
          (should (search-forward "emacsvox-aural-history-record-interface-presentations t" nil t)))
        (execute-kbd-macro (kbd "q"))
        (should (eq (oref transient--prefix command) 'emacsvox-settings-feedback))
        (with-selected-window transient--window
          (should (equal (oref (button-get (button-at (point)) 'button-data) key) "H")))))))

(ert-deftest emacsvox-settings-history-validation-and-zero ()
  "Invalid limits preserve records; zero clears and disables through lifecycle."
  (emacsvox-test--with-settings
    (let ((emacsvox-aural-presentation-history-limit 2)
          (emacsvox-aural-presentation-history (list 'new 'old)))
      (cl-letf (((symbol-function 'emacsvox-aural-submit) #'ignore))
        (execute-kbd-macro (kbd "f H <down>"))
        (dolist (value '(-1 1.5))
          (cl-letf (((symbol-function 'emacsvox-aural-menu--read-number)
                     (lambda (&rest _) value)))
            (should-error (emacsvox-settings-workflows--history-limit) :type 'user-error))
          (should (= emacsvox-aural-presentation-history-limit 2))
          (should (equal emacsvox-aural-presentation-history '(new old))))
        (cl-letf (((symbol-function 'emacsvox-aural-menu--read-number)
                   (lambda (&rest _) (signal 'quit nil))))
          (should (eq (condition-case nil
                          (emacsvox-settings-workflows--history-limit)
                        (quit 'cancelled)) 'cancelled)))
        (execute-kbd-macro (kbd "S-<left> S-<left> S-<left>"))
        (should (zerop emacsvox-aural-presentation-history-limit))
        (should-not emacsvox-aural-presentation-history)
        (should-not (file-exists-p custom-file))))))

(ert-deftest emacsvox-settings-switches-source-and-default-scopes ()
  "Buffer switches and inherited earcon defaults have distinct effects."
  (emacsvox-test--with-settings
    (let ((old-default (default-value 'emacsvox-use-icons))
          (other (generate-new-buffer " *settings other*")) events)
      (unwind-protect
          (progn
            (set-default 'emacsvox-use-icons t)
            (with-current-buffer source
              (kill-local-variable 'emacsvox-use-icons)
              (voice-lock-mode 1))
            (with-current-buffer other (voice-lock-mode 1))
            (let ((emacsvox-aural-compatibility-voice-changed-hook
                   (list (lambda (buffer enabled) (push (cons buffer enabled) events)))))
              (execute-kbd-macro (kbd "r l <down> <down> <up> RET")))
            (should-not (buffer-local-value 'voice-lock-mode source))
            (should (buffer-local-value 'voice-lock-mode other))
            (should (equal events (list (cons source nil))))
            (execute-kbd-macro (kbd "v e"))
            (should (buffer-local-value 'voice-lock-mode source))
            (should-not (buffer-local-value 'emacsvox-use-icons source))
            (should (buffer-local-value 'emacsvox-use-icons other))
            (execute-kbd-macro (kbd "E E"))
            (should-not (buffer-local-value 'emacsvox-use-icons source))
            (should (buffer-local-value 'emacsvox-use-icons other))
            (execute-kbd-macro (kbd "i"))
            (should (buffer-local-value 'emacsvox-use-icons source))
            (should-not (local-variable-p 'emacsvox-use-icons source))
            (should-not (file-exists-p custom-file))
            (execute-kbd-macro (kbd "? e"))
            (should (derived-mode-p 'help-mode))
            (should (string-match-p "local override" (buffer-string)))
            (execute-kbd-macro (kbd "q q"))
            (should (eq (oref transient--prefix command) 'emacsvox-settings-presentation)))
        (set-default 'emacsvox-use-icons old-default)
        (kill-buffer other)))))

(ert-deftest emacsvox-settings-switches-global-voice-lock ()
  "Global Voice Lock uses its lifecycle and only its explicit Save persists."
  (emacsvox-test--with-settings
    (let ((original global-voice-lock-mode)
          (states (mapcar (lambda (buffer)
                            (cons buffer (buffer-local-value 'voice-lock-mode buffer)))
                          (buffer-list))))
      (unwind-protect
          (progn
            (execute-kbd-macro (kbd "r l V"))
            (should (eq global-voice-lock-mode (not original)))
            (should (eq (buffer-local-value 'voice-lock-mode source) (not original)))
            (should-not (file-exists-p custom-file))
            (execute-kbd-macro (kbd "V w"))
            (should (eq global-voice-lock-mode original))
            (with-temp-buffer
              (insert-file-contents custom-file)
              (should (search-forward "global-voice-lock-mode" nil t))
              (should-not (search-forward "emacsvox-use-icons" nil t))))
        (global-voice-lock-mode (if original 1 -1))
        (dolist (entry states)
          (when (buffer-live-p (car entry))
            (with-current-buffer (car entry)
              (voice-lock-mode (if (cdr entry) 1 -1)))))))))

(ert-deftest emacsvox-settings-switches-caps-lock ()
  "Search stays passive; toggle is global and only explicit Save persists."
  (require 'emacsvox-caps-lock)
  (let ((properties (copy-tree (symbol-plist 'emacsvox-caps-lock-mode)))
        (find-program (symbol-function 'executable-find)))
    (unwind-protect
        (emacsvox-test--with-settings
          (cl-letf (((symbol-function 'emacsvox-caps-lock--focused-display) #'ignore)
                    ((symbol-function 'executable-find)
                     (lambda (program &rest arguments)
                       (if (equal program "xset") "/test/xset"
                         (apply find-program program arguments)))))
            (execute-kbd-macro (vconcat (kbd "/") "capslock" (kbd "RET")))
            (should (eq (emacsvox-test--menu-focused-command)
                        'emacsvox-settings-workflows--caps-lock))
            (should-not emacsvox-caps-lock-mode)
            (should-not emacsvox-caps-lock--timer)
            (execute-kbd-macro (kbd "RET"))
            (should emacsvox-caps-lock-mode)
            (should (timerp emacsvox-caps-lock--timer))
            (should-not (file-exists-p custom-file))
            (execute-kbd-macro (kbd "K"))
            (with-temp-buffer
              (insert-file-contents custom-file)
              (should (search-forward "emacsvox-caps-lock-mode" nil t))
              (should-not (search-forward "global-voice-lock-mode" nil t)))
            (emacsvox-caps-lock-mode -1)
            (load custom-file nil t)
            (should emacsvox-caps-lock-mode)
            (should (timerp emacsvox-caps-lock--timer))
            (execute-kbd-macro (kbd "k K"))
            (should-not emacsvox-caps-lock-mode)
            (should-not emacsvox-caps-lock--timer)
            (execute-kbd-macro (kbd "q"))
            (should (eq (oref transient--prefix command) 'emacsvox-aural-menu))))
      (emacsvox-caps-lock-mode -1)
      (setplist 'emacsvox-caps-lock-mode properties))))

(defmacro emacsvox-settings-test--with-caps-lock (&rest body)
  "Run BODY with isolated Caps Lock choices and a capable test worker."
  (declare (indent 0) (debug t))
  `(progn
     (require 'emacsvox-caps-lock-settings)
     (let* ((options '(emacsvox-caps-lock-reminder-presentation
                       emacsvox-caps-lock-reminder-tone))
            (values (mapcar (lambda (s) (cons s (default-value s))) options))
            (properties (mapcar (lambda (s) (cons s (copy-tree (symbol-plist s)))) options)))
       (unwind-protect
           (emacsvox-test--with-settings
             (dolist (s options)
               (set-default s (eval (car (get s 'standard-value)) t)))
             (let ((capability (process-get tts-speaker-process
                                            emacsvox-aural--presentation-tone-process-property)))
               (unwind-protect
                   (progn
                     (process-put tts-speaker-process
                                  emacsvox-aural--presentation-tone-process-property 2)
                     ,@body)
                 (process-put tts-speaker-process
                              emacsvox-aural--presentation-tone-process-property capability))))
         (dolist (entry values) (set-default (car entry) (cdr entry)))
         (dolist (entry properties) (setplist (car entry) (cdr entry)))))))

(defun emacsvox-settings-test--caps-lock-restart (file expected)
  "Load saved FILE before Caps Lock definitions and check EXPECTED values."
  (with-temp-buffer
    (should
     (zerop
      (call-process
       (expand-file-name invocation-name invocation-directory) nil t nil
       "-Q" "--batch" "-L" emacsvox-lisp-directory "-l" "emacsvox-preamble"
       "--eval"
       (format
        "(progn (load %S nil t) (load %S nil t) (prin1 (list emacsvox-caps-lock-reminder-presentation emacsvox-caps-lock-reminder-tone emacsvox-caps-lock-mode)))"
        file (symbol-file 'emacsvox-caps-lock-mode)))))
    (should (string-match-p (regexp-quote (prin1-to-string expected)) (buffer-string)))))

(ert-deftest emacsvox-settings-caps-lock-choice-preview-and-save ()
  "Browse without applying; choose, preview and save without enabling a watcher."
  (emacsvox-settings-test--with-caps-lock
    (execute-kbd-macro (vconcat (kbd "/") "caps lock reminder style" (kbd "RET")))
    (should (eq (emacsvox-test--menu-focused-command)
                'emacsvox-caps-lock-settings--presentation))
    (execute-kbd-macro (kbd "RET"))
    (should (eq (emacsvox-test--menu-focused-command) 'emacsvox-caps-lock-settings--tone))
    (execute-kbd-macro (kbd "<down>"))
    (should (eq (emacsvox-test--menu-focused-command) 'emacsvox-caps-lock-settings--spoken))
    (should (eq emacsvox-caps-lock-reminder-presentation 'tone))
    (execute-kbd-macro (kbd "q r <down> RET"))
    (should (eq (oref transient--prefix command) 'emacsvox-caps-lock-settings))
    (should (eq emacsvox-caps-lock-reminder-presentation 'spoken))
    (let (preview)
      (cl-letf (((symbol-function 'emacsvox-aural-preview-play-plan)
                 (lambda (plan) (setq preview plan))))
        (execute-kbd-macro (kbd "SPC")))
      (should (equal "Caps Lock" (emacsvox-aural-concrete-content-text
                                 (emacsvox-aural-concrete-plan-content preview)))))
    (should-not (file-exists-p custom-file))
    (should-not emacsvox-caps-lock-mode)
    (should-not emacsvox-caps-lock--timer)
    (execute-kbd-macro (kbd "w"))
    (emacsvox-settings-test--caps-lock-restart
     custom-file (list 'spoken emacsvox-caps-lock-reminder-tone nil))
    (with-temp-buffer
      (insert-file-contents custom-file)
      (should-not (search-forward "emacsvox-caps-lock-reminder-tone" nil t)))
    (execute-kbd-macro (kbd "C-q"))
    (should (eq (current-buffer) source))
    (should (= (point) 3))
    ;; The public command also captures context when opened without a parent.
    (local-set-key (kbd "<f9>") #'emacsvox-caps-lock-settings)
    (execute-kbd-macro (kbd "<f9> r"))
    (should (eq (emacsvox-test--menu-focused-command) 'emacsvox-caps-lock-settings--spoken))
    (should (eq source (emacsvox-aural-menu--source (emacsvox-aural-menu--context))))))

(ert-deftest emacsvox-settings-caps-lock-tone-private-draft-and-persistence ()
  "Preview, discard, Apply and Save use the shared editor and preserve enablement."
  (emacsvox-settings-test--with-caps-lock
    (set-default 'emacsvox-caps-lock-reminder-presentation 'spoken)
    (execute-kbd-macro (vconcat (kbd "/") "caps lock tone" (kbd "RET")))
    (should (eq (emacsvox-test--menu-focused-command) 'emacsvox-caps-lock-settings--edit-tone))
    (execute-kbd-macro (kbd "RET"))
    (should (eq (oref transient--prefix command) 'emacsvox-tone-editor))
    (should (string-search "Customize" (documentation 'emacsvox-tone-editor--save t)))
    (should (eq source (emacsvox-aural-menu--source (emacsvox-aural-menu--context))))
    (emacsvox-settings-test--select-key "p")
    (execute-kbd-macro (kbd "S-<right>"))
    (should (= 160 (plist-get emacsvox-caps-lock-reminder-tone :pitch)))
    (let (preview)
      (cl-letf (((symbol-function 'emacsvox-aural-preview-play-plan)
                 (lambda (plan) (setq preview plan))))
        (execute-kbd-macro (kbd "SPC"))
        (should-not (emacsvox-aural-concrete-content-speak
                     (emacsvox-aural-concrete-plan-content preview)))
        (should (= 185 (emacsvox-aural-concrete-action-pitch
                        (car (emacsvox-aural-concrete-plan-before preview)))))
        (execute-kbd-macro (kbd "P"))
        (should (equal "Capital A" (emacsvox-aural-concrete-content-text
                                   (emacsvox-aural-concrete-plan-content preview))))))
    (execute-kbd-macro (kbd "q e"))
    (should (= 160 (emacsvox-tone-editor--get :pitch)))
    (emacsvox-settings-test--select-key "p")
    (execute-kbd-macro (kbd "S-<right> A"))
    (should (= 185 (plist-get emacsvox-caps-lock-reminder-tone :pitch)))
    (should-not (file-exists-p custom-file))
    (emacsvox-settings-test--select-key "v")
    (execute-kbd-macro (kbd "S-<left> W"))
    (should (= 0.25 (plist-get emacsvox-caps-lock-reminder-tone :volume)))
    (should (eq emacsvox-caps-lock-reminder-presentation 'spoken))
    (should-not emacsvox-caps-lock-mode)
    (should-not emacsvox-caps-lock--timer)
    (emacsvox-settings-test--caps-lock-restart
     custom-file (list 'tone emacsvox-caps-lock-reminder-tone nil))
    (with-temp-buffer
      (insert-file-contents custom-file)
      (should-not (search-forward "emacsvox-caps-lock-reminder-presentation" nil t)))
    (execute-kbd-macro (kbd "C-q"))
    (should (eq (current-buffer) source))
    (should (= (point) 3))))

(ert-deftest emacsvox-settings-switches-silence-captured-item ()
  "Local suppression targets the captured personality, and can be restored."
  (emacsvox-test--with-settings
    (require 'voice-setup)
    (with-current-buffer source
      (put-text-property 3 4 'personality 'bolden)
      (goto-char 3))
    (execute-kbd-macro (kbd "C-q <f8>"))
    (with-current-buffer source (goto-char (point-max)))
    (let (speech)
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (lambda (text &rest args) (push (cons text args) speech))))
        (execute-kbd-macro (kbd "r l s"))
        (should (gethash 'bolden (buffer-local-value 'emacsvox-aural-suppressed-personalities source)))
        (should (string-match-p "Silenced personality bolden" (caar speech)))
        (should (eq (plist-get (cdar speech) :interruption-policy) 'lane))
        (with-current-buffer source (should (= (point) (point-max))))
        (execute-kbd-macro (kbd "s"))
        (should-not (gethash 'bolden (buffer-local-value 'emacsvox-aural-suppressed-personalities source)))
        (should (string-match-p "Made personality bolden audible" (caar speech)))
        (with-current-buffer source (remove-text-properties 3 4 '(personality nil)))
        (should-error (emacsvox-settings-workflows--silence) :type 'user-error)
        (execute-kbd-macro (kbd "C-q <f8> r l s"))
        (should (equal (caar speech) "No personality or mapped face here."))
        (should-not (file-exists-p custom-file))))))

(ert-deftest emacsvox-settings-voice-presentation-label-choices ()
  "Labels are browsable without changing samples; Enter applies and returns."
  (emacsvox-test--with-settings
    (require 'emacsvox-aural-preview)
    (let ((emacsvox-aural-preview-label-verbosity 'names)
          (entry '(:text "same sentence" :voice "sample")))
      (execute-kbd-macro (kbd "v o l <down>"))
      (should (eq emacsvox-aural-preview-label-verbosity 'names))
      (execute-kbd-macro (kbd "? b"))
      (should (string-match-p "sample text stays unchanged" (buffer-string)))
      (execute-kbd-macro (kbd "q q"))
      (should (eq (oref transient--prefix command) 'emacsvox-settings-voice-presentation))
      (execute-kbd-macro (kbd "l <down> RET"))
      (should (eq emacsvox-aural-preview-label-verbosity 'brief))
      (should (eq (oref transient--prefix command) 'emacsvox-settings-voice-presentation))
      (with-selected-window transient--window
        (should (equal (oref (button-get (button-at (point)) 'button-data) key) "l")))
      (should (equal (emacsvox-aural-preview-labelled-entry entry "Engine, voice" "A")
                     (list '(:text "A." :voice "sample") entry)))
      (execute-kbd-macro (kbd "l <down> RET"))
      (should-not emacsvox-aural-preview-label-verbosity)
      (should (equal (emacsvox-aural-preview-labelled-entry entry "Engine, voice" "A") (list entry)))
      (execute-kbd-macro (kbd "l n"))
      (should (eq emacsvox-aural-preview-label-verbosity 'names))
      (should-not (file-exists-p custom-file)))))

(ert-deftest emacsvox-settings-voice-presentation-contrast-and-save ()
  "Pitch changes validate, schedule registration, and save only on request."
  (emacsvox-test--with-settings
    (require 'omnivox-voices)
    (require 'emacsvox-aural-preview)
    (let ((omnivox-average-pitch-contrast 0.5)
          (emacsvox-aural-preview-label-verbosity 'brief)
          (registrations 0) speech)
      (cl-letf (((symbol-function 'omnivox--schedule-logical-registration)
                 (lambda () (cl-incf registrations)))
                ((symbol-function 'emacsvox-aural-submit)
                 (lambda (text &rest args) (push (cons text args) speech))))
        (execute-kbd-macro (kbd "v o <down> <down>"))
        (should (zerop registrations))
        (execute-kbd-macro (kbd "S-<right> S-<left>"))
        (should (= omnivox-average-pitch-contrast 0.5))
        (should (= registrations 2))
        (should (eq (plist-get (cdar speech) :interruption-policy) 'lane))
        (execute-kbd-macro (kbd "RET 2 RET S-<right>"))
        (should (= omnivox-average-pitch-contrast 2))
        (dolist (value '(-0.1 2.1))
          (cl-letf (((symbol-function 'emacsvox-aural-menu--read-number)
                     (lambda (&rest _) value)))
            (should-error (emacsvox-settings-workflows--pitch-contrast) :type 'user-error)))
        (cl-letf (((symbol-function 'emacsvox-aural-menu--read-number)
                   (lambda (&rest _) (signal 'quit nil))))
          (should (eq (condition-case nil (emacsvox-settings-workflows--pitch-contrast)
                        (quit 'cancelled)) 'cancelled)))
        (should (= omnivox-average-pitch-contrast 2))
        (should-not (file-exists-p custom-file))
        (execute-kbd-macro (kbd "RET 0 RET S-<left> w"))
        (should (zerop omnivox-average-pitch-contrast))
        (with-temp-buffer
          (insert-file-contents custom-file)
          (should (search-forward "omnivox-average-pitch-contrast 0.0" nil t))
          (goto-char (point-min))
          (should (search-forward "emacsvox-aural-preview-label-verbosity 'brief" nil t)))))))

(ert-deftest emacsvox-settings-dictionaries-definition-save-and-load ()
  "Define in source scope; only persistent dictionaries go to their own file."
  (emacsvox-test--with-settings
    (let ((emacsvox-pronounce-dictionaries (make-hash-table :test #'eq))
          (emacsvox-pronounce-dictionaries-loaded t)
          (emacsvox-pronounce-dictionaries-file
           (expand-file-name "dictionary.el" (file-name-directory custom-file))))
      (execute-kbd-macro (kbd "s p d"))
      (should-not (buffer-local-value 'emacsvox-pronounce-table source))
      (execute-kbd-macro (vconcat (kbd "d") "buffer" (kbd "RET") "localword" (kbd "RET") "local speech" (kbd "RET")))
      (should (equal (gethash "localword" (buffer-local-value 'emacsvox-pronounce-table source)) "local speech"))
      (should (zerop (hash-table-count emacsvox-pronounce-dictionaries)))
      (execute-kbd-macro (vconcat (kbd "d") "mode" (kbd "RET") "modeword" (kbd "RET") "mode speech" (kbd "RET")))
      (should (equal (emacsvox-pronounce-get-dictionary 'text-mode) '(("modeword" . "mode speech"))))
      (should-not (gethash "localword" (buffer-local-value 'emacsvox-pronounce-table source)))
      (should-not (file-exists-p emacsvox-pronounce-dictionaries-file))
      (cl-letf (((symbol-function 'read-file-name) (lambda (&rest _) emacsvox-pronounce-dictionaries-file)))
        (execute-kbd-macro (kbd "w")))
      (should-not (file-exists-p custom-file))
      (with-temp-buffer
        (insert-file-contents emacsvox-pronounce-dictionaries-file)
        (should (search-forward "modeword" nil t))
        (should-not (search-forward "localword" nil t)))
      (setq emacsvox-pronounce-dictionaries (make-hash-table :test #'eq))
      (with-current-buffer source (setq emacsvox-pronounce-table nil))
      (cl-letf (((symbol-function 'read-file-name) (lambda (&rest _) emacsvox-pronounce-dictionaries-file)))
        (execute-kbd-macro (kbd "l")))
      (should (equal (emacsvox-pronounce-get-dictionary 'text-mode) '(("modeword" . "mode speech"))))
      (should-not (buffer-local-value 'emacsvox-pronounce-table source))
      (execute-kbd-macro (kbd "r"))
      (should (equal (gethash "modeword" (buffer-local-value 'emacsvox-pronounce-table source)) "mode speech"))
      (execute-kbd-macro (kbd "t"))
      (should-not (buffer-local-value 'emacsvox-pronounce-table source))
      (execute-kbd-macro (kbd "t q"))
      (should (gethash "modeword" (buffer-local-value 'emacsvox-pronounce-table source)))
      (should (eq (oref transient--prefix command) 'emacsvox-aural-menu-punctuation)))))

(ert-deftest emacsvox-settings-dictionaries-editor-fields-and-return ()
  "Widget text remains editable; return/reopen preserves fields without saving."
  (emacsvox-test--with-settings
    (let ((emacsvox-pronounce-dictionaries (make-hash-table :test #'eq))
          (emacsvox-pronounce-dictionaries-loaded t)
          editor before)
      (emacsvox-pronounce-set-dictionary 'emacsvox-test-menu-dictionary '(("word" . "speech")))
      (unwind-protect
          (progn
            (execute-kbd-macro (kbd "s p d"))
            (execute-kbd-macro (vconcat (kbd "e") "emacsvox-test-menu-dictionary" (kbd "RET")))
            (setq editor (current-buffer))
            (should (string-prefix-p "*Dict:" (buffer-name)))
            (should-not (buffer-local-value 'emacsvox-pronounce-table source))
            (goto-char (point-min))
            (search-forward "word")
            (should (widget-field-at (point)))
            (should (eq (key-binding (kbd "q")) 'self-insert-command))
            (execute-kbd-macro "q")
            (should (string-match-p "wordq" (buffer-string)))
            (setq before (buffer-string))
            (execute-kbd-macro (kbd "C-c C-c"))
            (should (eq (oref transient--prefix command) 'emacsvox-settings-dictionaries))
            (with-selected-window transient--window
              (should (equal (oref (button-get (button-at (point)) 'button-data) key) "e")))
            (should (equal (emacsvox-pronounce-get-dictionary 'emacsvox-test-menu-dictionary)
                           '(("wordq" . "speech"))))
            (with-current-buffer editor
              (should-not emacsvox-settings-workflows--dictionary-return-mode)
              (should (eq (current-local-map) widget-keymap)))
            (execute-kbd-macro (vconcat (kbd "e") "emacsvox-test-menu-dictionary" (kbd "RET")))
            (should (eq (current-buffer) editor))
            (should (equal (buffer-string) before))
            (goto-char (point-min))
            (execute-kbd-macro (kbd "q"))
            (should (eq (oref transient--prefix command) 'emacsvox-settings-dictionaries))
            (should-not (file-exists-p custom-file)))
        (when (buffer-live-p editor)
          (with-current-buffer editor (set-buffer-modified-p nil))
          (kill-buffer editor))))))

(ert-deftest emacsvox-settings-dictionaries-cancel-and-failed-open ()
  "Cancelled prompts and absent dictionaries retain the menu and its source."
  (emacsvox-test--with-settings
    (let ((emacsvox-pronounce-dictionaries (make-hash-table :test #'eq)))
      (execute-kbd-macro (kbd "s p d"))
      (condition-case nil (execute-kbd-macro (kbd "e")) (user-error nil))
      (should (eq (oref transient--prefix command) 'emacsvox-settings-dictionaries))
      (emacsvox-pronounce-set-dictionary 'text-mode '(("word" . "speech")))
      (execute-kbd-macro (kbd "e C-g"))
      (should (eq (oref transient--prefix command) 'emacsvox-settings-dictionaries))
      (should (eq (emacsvox-aural-menu--source (emacsvox-aural-menu--context)) source))
      (should-not (buffer-local-value 'emacsvox-pronounce-table source))
      (cl-letf (((symbol-function 'read-file-name) (lambda (&rest _) "/nonexistent/emacsvox-test-dictionary")))
        (should-error (emacsvox-settings-workflows--dictionary-load) :type 'user-error))
      (should-not (file-exists-p custom-file)))))

(provide 'emacsvox-settings-workflows-tests)
;;; emacsvox-settings-workflows-tests.el ends here

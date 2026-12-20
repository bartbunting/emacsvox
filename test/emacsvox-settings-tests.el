;;; emacsvox-settings-tests.el --- Settings discovery tests -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later
;;; Commentary:
;; Exercise real search destinations, captured context, and return paths.
;;; Code:
(require 'emacsvox-capitalization-tests)
(require 'emacsvox-settings)
(require 'emacsvox-aural-provider-notmuch)
(defmacro emacsvox-test--with-settings (&rest body)
  "Run BODY from the root menu with an isolated source."
  (declare (indent 0) (debug t))
  `(progn
     (skip-unless (display-graphic-p))
     (save-window-excursion
       (emacsvox-test--with-capitalization
         ;; The outer fixture clears provider registries after modules have
         ;; already loaded. Populate the destinations this menu browses.
         (emacsvox-aural-register-workflow-provider)
         (emacsvox-notmuch-register-aural-preview-examples)
         (let ((transient--prefix nil) (transient--stack nil) (transient-show-menu t))
           (switch-to-buffer source)
           (text-mode)
           (local-set-key (kbd "<f8>") #'emacsvox-aural-menu)
           (unwind-protect
               (progn (execute-kbd-macro (kbd "<f8>")) ,@body)
             (when transient--prefix (execute-kbd-macro (kbd "C-q")))))))))

(defun emacsvox-settings-test--select-key (key)
  "Browse to KEY with real Down events, failing if it cannot be reached."
  (let ((emacsvox-transient-navigation-style 'continuous) (remaining 100))
    (while (and (> remaining 0)
                (not (with-selected-window transient--window
                       (when-let* ((button (button-at (point))))
                         (equal key (oref (button-get button 'button-data) key))))))
      (execute-kbd-macro (kbd "<down>"))
      (setq remaining (1- remaining)))
    (should (> remaining 0))))

(ert-deftest emacsvox-settings-reading-enter-activation ()
  "Every reading menu activates its selected item with either Enter event."
  (dolist (enter '("RET" "<return>"))
    (dolist (route '("s R" "s R a" "s R f" "s R s" "s R w" "s R w 1" "s R w m"))
      (emacsvox-test--with-settings
        (execute-kbd-macro (kbd route))
        (let ((prefix (oref transient--prefix command)))
          (emacsvox-settings-test--select-key "q")
          (execute-kbd-macro (kbd enter))
          (should-not (eq prefix (oref transient--prefix command)))))))
  (emacsvox-test--with-settings
    (execute-kbd-macro (kbd "s R w m"))
    (emacsvox-settings-test--select-key "2")
    (execute-kbd-macro (kbd "RET"))
    (should (eq 'visual (plist-get (emacsvox-reading-settings--values) :mode)))
    (should-not (buffer-local-value 'visual-line-mode source))
    (execute-kbd-macro (kbd "d g"))
    ;; Scope itself cannot inherit; only preferences have this choice.
    ;; Transient retains inactive suffixes in its keymap, but does not offer
    ;; or dispatch them. Check availability as well as the rendered menu.
    (should (oref (emacsvox-transient--menu-suffix 'emacsvox-reading-settings--choice-inherit) inactive))
    (with-current-buffer (window-buffer transient--window)
      (should-not (string-search "Follow wider settings" (buffer-string))))
    (execute-kbd-macro (kbd "q"))))

(ert-deftest emacsvox-settings-focused-reading-enter ()
  "Markdown and Info honour Enter after focused settings entry."
  (dolist (mode '(markdown-mode Info-mode))
    (emacsvox-test--with-settings
      (execute-kbd-macro (kbd "C-q"))
      (funcall mode)
      (local-set-key (kbd "C-e S") #'emacsvox-settings-for-buffer)
      (execute-kbd-macro (kbd "C-e S"))
      (let ((prefix (oref transient--prefix command)))
        (emacsvox-settings-test--select-key "q")
        (execute-kbd-macro (kbd "RET"))
        (should-not (and transient--prefix (eq prefix (oref transient--prefix command))))))))

(ert-deftest emacsvox-settings-tone-search-keeps-parent-context ()
  "Tone aliases focus the correct parent without applying or saving a draft."
  (dolist (entry '(("tree tone" emacsvox-tree-settings "l")
                   ("wrapped row volume" emacsvox-reading-settings "m")
                   ("indentation tone editor" emacsvox-indentation-tone "b")
                   ("capital tone presets" emacsvox-capitalization "l")))
    (emacsvox-test--with-settings
      (let ((before (copy-tree emacsvox-aural-user-rules)))
        (execute-kbd-macro (vconcat (kbd "/") (car entry) (kbd "TAB RET")))
        (should (eq (nth 1 entry) (oref transient--prefix command)))
        (with-selected-window transient--window
          (should (equal (nth 2 entry) (oref (button-get (button-at (point)) 'button-data) key))))
        (should (eq source (if (eq (nth 1 entry) 'emacsvox-indentation-tone)
                               (emacsvox-indentation--source)
                             (emacsvox-aural-menu--source (emacsvox-aural-menu--context)))))
        (should (equal before emacsvox-aural-user-rules))
        (should-not (file-exists-p custom-file))))))

(ert-deftest emacsvox-settings-menu-search-every-destination ()
  "Every searchable destination opens and selects its actual control."
  (emacsvox-test--with-settings
    (dolist (entry (seq-filter #'emacsvox-settings--entry-available-p
                              emacsvox-settings--destinations))
      (execute-kbd-macro (vconcat (kbd "/") (car entry) (kbd "RET")))
      (should (eq (oref transient--prefix command) (nth 2 entry)))
      (with-selected-window transient--window
        (should (equal (oref (button-get (button-at (point)) 'button-data) key)
                       (nth 3 entry))))
      (execute-kbd-macro (kbd "q"))
      (should (eq (oref transient--prefix command) 'emacsvox-aural-menu)))
    (should-not (file-exists-p custom-file))))

(ert-deftest emacsvox-settings-discovery-requires-loaded-packages ()
  "Installed packages stay out of search until loaded; discovery never loads them."
  (require 'emacsvox-settings-integrations)
  (let* ((packages (flatten-tree (mapcar (lambda (entry) (nth 2 entry))
                                         emacsvox-settings-integrations--catalogue)))
         (real-featurep (symbol-function 'featurep))
         (real-require (symbol-function 'require))
         loaded searched)
    (cl-letf (((symbol-function 'featurep)
               (lambda (feature &optional subfeature)
                 (if (memq feature packages) (memq feature loaded)
                   (funcall real-featurep feature subfeature))))
              ((symbol-function 'require)
               (lambda (feature &rest args)
                 (should-not (memq feature packages))
                 (apply real-require feature args)))
              ((symbol-function 'completing-read)
               (lambda (_prompt table &rest _)
                 (setq searched (all-completions "" table))
                 "Speech rate"))
              ((symbol-function 'emacsvox-settings--open) #'ignore))
      (dolist (package (cons nil packages))
        ;; Either emulator must expose the shared menu on its own.
        (setq loaded (and package (list package)))
        (emacsvox-settings-search)
        (dolist (entry emacsvox-settings--destinations)
          (let* ((kind (car (rassq (nth 2 entry) emacsvox-settings-integrations--menus)))
                 (libraries (ensure-list (nth 2 (assq kind emacsvox-settings-integrations--catalogue)))))
            (when kind
              (should (eq (not (null (member (car entry) searched)))
                          (not (null (memq package libraries))))))))))))

(ert-deftest emacsvox-settings-discovery-chooser-and-context-require-loaded-package ()
  "Chooser and contextual entry reject unloaded packages even with mode names."
  (require 'emacsvox-settings-integrations)
  (emacsvox-test--with-aural-menu
    (let* ((packages (flatten-tree (mapcar (lambda (entry) (nth 2 entry))
                                           emacsvox-settings-integrations--catalogue)))
           (real-featurep (symbol-function 'featurep))
           loaded selected)
      (cl-letf (((symbol-function 'featurep)
                 (lambda (feature &optional subfeature)
                   (if (memq feature packages) (memq feature loaded)
                     (funcall real-featurep feature subfeature)))))
        (setq major-mode 'notmuch-search-mode)
        (should-not (emacsvox-settings-integrations--kind))
        (should-error (emacsvox-settings-integrations--open 'notmuch 'ignore) :type 'user-error)
        (should-error (emacsvox-settings-integrations--all) :type 'user-error)
        (push 'notmuch loaded)
        (should (eq (emacsvox-settings-integrations--kind) 'notmuch))
        (cl-letf (((symbol-function 'completing-read)
                   (lambda (_prompt choices &rest _)
                     (should (equal choices '(("Notmuch mail" . notmuch))))
                     "Notmuch mail"))
                  ((symbol-function 'emacsvox-settings-integrations--open)
                   (lambda (kind _suffix) (setq selected kind))))
          (emacsvox-settings-integrations--all))
        (should (eq selected 'notmuch))))))

(ert-deftest emacsvox-settings-library-preview-browses-applies-saves-and-returns ()
  "Preview choices stay passive until applied and are reachable from the library."
  (require 'emacsvox-sound-library)
  (emacsvox-test--with-settings
    (let* ((emacsvox-sound-library-preview-timing 'alongside)
           (properties (copy-tree (symbol-plist 'emacsvox-sound-library-preview-timing)))
           (emacsvox-sound-library-directory (make-temp-file "library-settings-" t)))
      (unwind-protect
          (progn
            (execute-kbd-macro (vconcat (kbd "/") "Library preview off before alongside or after announcement" (kbd "RET")))
            (should (eq (oref transient--prefix command) 'emacsvox-aural-menu-sounds))
            (should (eq (emacsvox-test--menu-focused-command) 'emacsvox-aural-menu-library-preview))
            (execute-kbd-macro (kbd "RET"))
            (should (eq (oref transient--prefix command) 'emacsvox-aural-menu-library-preview))
            (should (eq (emacsvox-test--menu-focused-command)
                        'emacsvox-aural-menu--library-preview-alongside))
            (execute-kbd-macro (kbd "<up>"))
            (should (eq emacsvox-sound-library-preview-timing 'alongside))
            (execute-kbd-macro (kbd "q"))
            (should (eq (oref transient--prefix command) 'emacsvox-aural-menu-sounds))
            (should (eq (emacsvox-test--menu-focused-command) 'emacsvox-aural-menu-library-preview))
            (execute-kbd-macro (kbd "L <up> RET"))
            (should (eq emacsvox-sound-library-preview-timing 'before))
            (should-not (file-exists-p custom-file))
            (execute-kbd-macro (kbd "<down> <down> RET S"))
            (should (eq emacsvox-sound-library-preview-timing 'after))
            (with-temp-buffer
              (should (zerop
                       (call-process (expand-file-name invocation-name invocation-directory)
                                     nil t nil "-Q" "--batch" "-l" custom-file
                                     "-L" emacsvox-lisp-directory "-l" "emacsvox-preamble"
                                     "--eval" "(setq load-prefer-newer t)" "-l" "emacsvox-sound-library"
                                     "--eval" "(prin1 emacsvox-sound-library-preview-timing)")))
              (should (string-suffix-p "after" (buffer-string))))
            (execute-kbd-macro (kbd "q l"))
            (should (derived-mode-p 'emacsvox-sound-library-mode))
            (let ((library (current-buffer)))
              (execute-kbd-macro
               (vconcat (kbd "C-c C-a") "Library preview: automatic playback and timing" (kbd "RET")))
              (should (eq (oref transient--prefix command) 'emacsvox-aural-menu-library-preview))
              (execute-kbd-macro (kbd "o q"))
              (should (eq emacsvox-sound-library-preview-timing 'off))
              (should (eq library (current-buffer)))
              (should (string-match-p "Preview: off" header-line-format)))
            (execute-kbd-macro (kbd "q"))
            (should (eq (oref transient--prefix command) 'emacsvox-aural-menu-sounds)))
        (setplist 'emacsvox-sound-library-preview-timing properties)
        (when (get-buffer "*Sound Library*") (kill-buffer "*Sound Library*"))
        (delete-directory emacsvox-sound-library-directory t)))))

(ert-deftest emacsvox-settings-search-capitalization-insensitive ()
  "Lowercase prefixes match labels and typed casing preserves the destination."
  (let ((completion-ignore-case nil) opened)
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_prompt collection &rest _)
                 (let ((matches (all-completions "cap" collection)))
                   (should (member "Capital-letter beep" matches))
                   (should (member "Capitalisation indication and camel case" matches)))
                 "capital-letter beep"))
              ((symbol-function 'emacsvox-settings--open)
               (lambda (entry) (setq opened entry))))
      (emacsvox-settings-search))
    (should (equal (car opened) "Capital-letter beep"))
    (should-not completion-ignore-case)))

(ert-deftest emacsvox-settings-search-substrings-and-aliases ()
  "Search labels and aliases consistently without duplicate or arbitrary choices."
  (let ((completion-ignore-case nil)
        (completion-styles '(basic))
        (completion-category-defaults '((emacsvox-settings (styles basic))))
        (completion-category-overrides '((emacsvox-settings (styles basic))))
        opened)
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_prompt table &rest _)
                 (dolist (case '(("cap" "Capitalisation indication and camel case"
                                  "Capital-letter beep" "All-caps beep" "Spatial capabilities"
                                  "Caps Lock announcements"
                                  "Caps Lock reminder style" "Caps Lock reminder tone"
                                  "Silence mapped voice at captured item")
                                 ("CAPS BEEP" "Capital-letter beep" "All-caps beep")
                                 ("capslock" "Caps Lock announcements")
                                 ("keyboard lock state" "Caps Lock announcements")
                                 ("caps lock tone" "Caps Lock reminder tone")
                                 ("allcaps" "All-caps beep")
                                 ("allcaps beep" "All-caps beep")
                                 ("all caps" "All-caps beep")
                                 ("pitch and" "Indentation pitch and duration")
                                 ("[")))
                   (let ((matches (completion-all-completions
                                   (car case) table nil (length (car case)))))
                     ;; Completion styles append the replacement base position.
                     (when matches (setcdr (last matches) nil))
                     (should (equal (sort matches #'string-lessp)
                                    (sort (copy-sequence (cdr case)) #'string-lessp)))))
                 (should (equal (completion-try-completion "cap" table nil 3)
                                '("cap" . 3)))
                 (should (equal (completion-try-completion "allcaps" table nil 7)
                                '("All-caps beep" . 13)))
                 "All-caps beep"))
              ((symbol-function 'emacsvox-settings--open)
               (lambda (entry) (setq opened entry))))
      (emacsvox-settings-search))
    (should (equal (car opened) "All-caps beep"))
    (should (equal completion-styles '(basic)))
    (should (equal completion-category-defaults '((emacsvox-settings (styles basic)))))
    (should (equal completion-category-overrides '((emacsvox-settings (styles basic)))))
    (should-not completion-ignore-case)))

(ert-deftest emacsvox-settings-menu-search-partial-name-and-mixed-case ()
  "Complete a lowercase prefix or accept mixed case without activating a control."
  (emacsvox-test--with-settings
    (let ((completion-ignore-case nil)
          (completion-styles '(basic))
          (completion-category-overrides nil))
      (dolist (input (list (vconcat "capital-l" (kbd "TAB RET"))
                           (vconcat "cApItAl-LeTtEr BeEp" (kbd "RET"))))
        (execute-kbd-macro (vconcat (kbd "/") input))
        (should (eq (oref transient--prefix command) 'emacsvox-capitalization))
        (with-selected-window transient--window
          (should (equal (oref (button-get (button-at (point)) 'button-data) key) "l")))
        (should (zerop (hash-table-count emacsvox-capitalization--drafts)))
        (should-not (file-exists-p custom-file))
        (execute-kbd-macro (kbd "q"))
        (should (eq (oref transient--prefix command) 'emacsvox-aural-menu)))
      (should-not completion-ignore-case))))

(ert-deftest emacsvox-settings-menu-search-alias-and-substring-selection ()
  "Real completion accepts an alias or inner words and focuses without activation."
  (emacsvox-test--with-settings
    (let ((completion-styles '(basic)))
      ;; Both ambiguous searches must remain in the prompt until a choice is made.
      (execute-kbd-macro
       (vconcat (kbd "/") "cap" (kbd "TAB C-a C-k")
                "caps beep" (kbd "TAB C-a C-k") "ALLCAPS" (kbd "TAB RET")))
      (should (eq (oref transient--prefix command) 'emacsvox-capitalization))
      (with-selected-window transient--window
        (should (equal (oref (button-get (button-at (point)) 'button-data) key) "a")))
      (should (zerop (hash-table-count emacsvox-capitalization--drafts)))
      (execute-kbd-macro (kbd "q"))
      (execute-kbd-macro (vconcat (kbd "/") "pitch and" (kbd "TAB RET")))
      (should (eq (oref transient--prefix command) 'emacsvox-indentation-tone))
      (with-selected-window transient--window
        (should (equal (oref (button-get (button-at (point)) 'button-data) key) "b")))
      (should-not (file-exists-p custom-file))
      (execute-kbd-macro (kbd "q"))
      (should (eq (oref transient--prefix command) 'emacsvox-aural-menu))
      (should (equal completion-styles '(basic))))))

(ert-deftest emacsvox-settings-menu-search-preserves-source-and-scope ()
  "Search edits the captured source and returns without moving source point."
  (emacsvox-test--with-settings
    (execute-kbd-macro (vconcat (kbd "/") "Indentation pitch and duration" (kbd "RET")))
    (execute-kbd-macro (kbd "RET 5 0 0 RET"))
    (should (= (buffer-local-value 'emacsvox-indentation-pitch-tone-base source) 500))
    (should (= (default-value 'emacsvox-indentation-pitch-tone-base) 250.0))
    (execute-kbd-macro (kbd "q q"))
    (should (eq (current-buffer) source))
    (should (= (point) 3))))

(ert-deftest emacsvox-settings-menu-buffer-mode-and-custom-return ()
  "Buffer discovery starts locally and Customize q returns to its menu."
  (emacsvox-test--with-settings
    (setcdr (plist-get (emacsvox-aural-menu--context) :settings) t)
    (execute-kbd-macro (kbd "."))
    (should-not (cdr (plist-get (emacsvox-aural-menu--context) :settings)))
    (should (eq (emacsvox-settings--mode-group) 'text))
    (execute-kbd-macro (kbd "m"))
    (should (derived-mode-p 'Custom-mode))
    (execute-kbd-macro (kbd "q"))
    (should (eq (oref transient--prefix command) 'emacsvox-settings-buffer))
    (execute-kbd-macro (kbd "i q q"))
    (should (eq (oref transient--prefix command) 'emacsvox-aural-menu))
    (should (cdr (plist-get (emacsvox-aural-menu--context) :settings)))))

(ert-deftest emacsvox-settings-menu-action-search-and-return ()
  "Partial action search focuses a control, then opens it without visiting Home."
  (emacsvox-test--with-settings
    (cl-letf (((symbol-function 'emacsvox-aural)
               (lambda () (interactive) (error "Unexpected Home entry"))))
      (execute-kbd-macro (kbd "a p a c k s RET"))
      (should (eq (oref transient--prefix command) 'emacsvox-aural-menu-sounds))
      (with-selected-window transient--window
        (should (eq (oref (button-get (button-at (point)) 'button-data) command)
                    'emacsvox-aural-menu--sound-packs)))
      (execute-kbd-macro (kbd "RET"))
      (should (derived-mode-p 'emacsvox-aural-sound-packs-mode))
      (execute-kbd-macro (kbd "q"))
      (should (eq (oref transient--prefix command) 'emacsvox-aural-menu-sounds))
      (should (eq (emacsvox-aural-menu--source (emacsvox-aural-menu--context)) source))
      (execute-kbd-macro (kbd "q"))
      (should (eq (oref transient--prefix command) 'emacsvox-aural-menu)))))

(ert-deftest emacsvox-settings-actions-cover-home-without-activation ()
  "Every named Home action and alias has a passive focused-menu destination."
  (require 'emacsvox-aural-home)
  (emacsvox-test--with-settings
    (should-not (seq-find (lambda (suffix) (equal (oref suffix key) "h"))
                         transient--suffixes))
    (with-selected-window transient--window
      (should-not (string-match-p "Aural Home" (buffer-string))))
    (let ((emacsvox-aural-ui--search-aliases emacsvox-settings--search-aliases))
      (dolist (row (emacsvox-aural-home--all-entries))
        (should (emacsvox-aural-ui--search-matches
                 (aref (cadr row) 0) emacsvox-settings--actions nil))))
    (cl-letf (((symbol-function 'emacsvox-aural)
               (lambda () (interactive) (error "Unexpected Home entry"))))
      (dolist (entry emacsvox-settings--actions)
        (execute-kbd-macro (vconcat (kbd "a") (car entry) (kbd "RET")))
        (should (eq (oref transient--prefix command) (nth 2 entry)))
        (with-selected-window transient--window
          (should (equal (oref (button-get (button-at (point)) 'button-data) key)
                         (nth 3 entry))))
        (execute-kbd-macro (kbd "q"))
        (should (eq (oref transient--prefix command) 'emacsvox-aural-menu))))
    (should-not (file-exists-p custom-file))))

(ert-deftest emacsvox-settings-action-aliases-have-one-destination ()
  "Old names resolve to one displayed action, including mixed-case substrings."
  (let ((destinations (mapcar #'cdr emacsvox-settings--actions)))
    (should (= (length destinations) (length (delete-dups destinations)))))
  (dolist (case '(("Feedback for this item" "Explain this item")
                  ("recent AURAL" "Recent feedback")
                  ("MANUAL" "Read the Emacsvox manual")))
    (let ((emacsvox-aural-ui--search-aliases emacsvox-settings--search-aliases))
      (should (equal (emacsvox-aural-ui--search-matches
                      (car case) emacsvox-settings--actions nil)
                     (cdr case)))))
  (emacsvox-test--with-settings
    (dolist (case '(("Feedback for this item" emacsvox-settings-feedback "x")
                    ("Recent aural feedback" emacsvox-settings-feedback "h")
                    ("MANUAL" emacsvox-aural-menu "i")))
      (execute-kbd-macro (vconcat (kbd "a") (car case) (kbd "RET")))
      (should (eq (oref transient--prefix command) (nth 1 case)))
      (with-selected-window transient--window
        (should (equal (oref (button-get (button-at (point)) 'button-data) key)
                       (nth 2 case))))
      (should-not (derived-mode-p 'Info-mode))
      (execute-kbd-macro (kbd "q"))
      (should (eq (oref transient--prefix command) 'emacsvox-aural-menu)))
    ;; Search selects the manual first; the second Enter opens it.
    (execute-kbd-macro (kbd "a m a n u a l RET RET"))
    (should (derived-mode-p 'Info-mode))
    (execute-kbd-macro (kbd "q q"))
    (should (eq (oref transient--prefix command) 'emacsvox-aural-menu))
    (should (eq (emacsvox-aural-menu--source (emacsvox-aural-menu--context)) source))
    (should-not (file-exists-p custom-file))))

(ert-deftest emacsvox-settings-search-literal-spaces-and-prompt-isolation ()
  "Space preserves typed queries in both searches and leaves other prompts alone."
  (emacsvox-test--with-settings
    (let ((original-map minibuffer-local-must-match-map)
          (original-space (lookup-key minibuffer-local-must-match-map (kbd "SPC"))))
      (dolist (case '(("/" "all caps " "All-caps beep")
                      ("a" "Feedback for " "Explain this item")))
        (let (typed)
          (minibuffer-with-setup-hook
              (lambda ()
                (use-local-map (copy-keymap (current-local-map)))
                (local-set-key
                 (kbd "<f9>")
                 (lambda () (interactive)
                   (setq typed (minibuffer-contents-no-properties))
                   (delete-minibuffer-contents)
                   (insert (nth 2 case))
                   (exit-minibuffer))))
            (execute-kbd-macro (vconcat (kbd (car case)) (cadr case) (kbd "<f9>"))))
          (should (equal typed (cadr case)))
          (execute-kbd-macro (kbd "q"))
          (should (eq (oref transient--prefix command) 'emacsvox-aural-menu))))
      (should (eq original-map minibuffer-local-must-match-map))
      (should (equal original-space (lookup-key original-map (kbd "SPC"))))
      (let (ordinary-space)
        (minibuffer-with-setup-hook
            (lambda ()
              (setq ordinary-space (key-binding (kbd "SPC")))
              (signal 'quit nil))
          (condition-case nil
              (completing-read "Unrelated prompt: " '("one two") nil t)
            (quit nil)))
        (should (equal ordinary-space original-space)))
      (should-not (file-exists-p custom-file)))))

(ert-deftest emacsvox-settings-return-source-restores-captured-position ()
  "The explicit source action leaves all menus and restores the captured point."
  (emacsvox-test--with-settings
    (with-current-buffer source (goto-char (point-max)))
    (execute-kbd-macro (kbd "a R e t u r n SPC t o SPC s o u r c e RET"))
    (execute-kbd-macro (kbd "RET"))
    (should-not transient--prefix)
    (should-not transient--stack)
    (should (eq (current-buffer) source))
    (should (= (point) 3))))

(ert-deftest emacsvox-settings-menu-search-cancel-keeps-menu ()
  "Cancelling completion returns to the original menu without a mutation."
  (emacsvox-test--with-settings
    (dolist (entry '(("/ C-g" . emacsvox-settings-search)
                     ("a C-g" . emacsvox-settings-search-actions)))
      (condition-case nil (execute-kbd-macro (kbd (car entry))) (quit nil))
      (should (eq (oref transient--prefix command) 'emacsvox-aural-menu))
      (should (eq (emacsvox-test--menu-focused-command) (cdr entry))))
    (should (eq (oref transient--prefix command) 'emacsvox-aural-menu))
    (should (= (with-current-buffer source (point)) 3))
    (should-not (file-exists-p custom-file))))
(provide 'emacsvox-settings-tests)
;;; emacsvox-settings-tests.el ends here

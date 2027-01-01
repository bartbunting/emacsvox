;;; emacsvox-org-tests.el --- Org advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated Org advice.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'emacsvox-test-speech)
(require 'emacsvox-aural-explanation)
(require 'emacsvox-advice)

(defconst emacsvox-org-test--libraries
  (let ((directory (expand-file-name "../lisp/integrations/org/"
                                     (file-name-directory (or load-file-name buffer-file-name))))
        (suffix (if (equal (getenv "EMACSVOX_ORG_TEST_LOAD") "compiled") ".elc" ".el")))
    (mapcar (lambda (entry)
              (cons (expand-file-name (concat (car entry) suffix) directory) (cdr entry)))
            '(("emacsvox-org-agenda-reading" . emacsvox-org--agenda-reading-text)
              ("emacsvox-org-presentation" . emacsvox-org--line-content)
              ("emacsvox-org-agenda-navigation" . emacsvox-org--agenda-navigate)
              ("emacsvox-org-agenda-editing" . emacsvox-org--agenda-edit)
              ("emacsvox-org-tables" . emacsvox-org--table-snapshot)
              ("emacsvox-org-outline" . emacsvox-org-heading-facts)
              ("emacsvox-org-checkboxes" . emacsvox-org--checkbox-state)
              ("emacsvox-org-editing" . emacsvox-org--deletion-facts)
              ("emacsvox-org-context" . emacsvox-org--cycle)
              ("emacsvox-org-tasks" . emacsvox-org--present-todo)
              ("emacsvox-org-capture" . emacsvox-org--refile-location)
              ("emacsvox-org-babel" . emacsvox-org--babel-result-summary)
              ("emacsvox-org-links" . emacsvox-org--word-move)
              ("emacsvox-org-export-feedback" . emacsvox-org--publish-finished)
              ("emacsvox-org" . emacsvox-org-mode-setup))))
  "Org libraries in load order and a definition from each.")

;; Loading only the entry point could reuse earlier definitions in this Emacs.
(dolist (entry emacsvox-org-test--libraries)
  (load (car entry) nil t t)
  (unless (file-equal-p (car entry) (symbol-file (cdr entry) 'defun))
    (error "Org tests loaded the wrong implementation of %s" (cdr entry))))

(ert-deftest emacsvox-org-libraries-load-without-activation ()
  "Read a marked time, then check that the helpers leave Org and its tools alone."
  (let* ((files (mapcar #'car (butlast emacsvox-org-test--libraries)))
         (form
          `(progn
             (emacsvox-paths--register ,emacsvox-lisp-directory)
             (load ,(car files) nil t t)
             (with-temp-buffer
               (insert (propertize "13:00....." 'face 'org-time-grid))
               (let ((mark (make-overlay (point-min) (point-max))))
                 (overlay-put mark 'type 'org-marked-entry-overlay)
                 (overlay-put mark 'before-string "*"))
               (unless (equal "Marked 1 pm" (emacsvox-org--agenda-reading-text
                                             (buffer-string) (point-min) (point-max) 'line))
                 (error "The standalone reader did not interpret a marked time")))
             (when (featurep 'emacsvox-preamble)
               (error "The agenda reader loaded the desktop"))
             (dolist (file ',(cdr files))
               (load file nil t t))
             (when (or (featurep 'emacsvox-org) (featurep 'org-agenda)
                       (featurep 'org-capture) (featurep 'ox-md)
                       (memq 'emacsvox-org--publish-finished
                             (bound-and-true-p org-publish-after-publishing-hook))
                       (org-link-get-parameter "ebook" :follow)
                       (advice-member-p 'emacsvox-org-link-motion 'forward-char)
                       (advice-member-p 'emacsvox-org-link-word-motion 'forward-word)
                       (advice-member-p 'emacsvox-org-link-entry 'forward-word)
                       (assq 'org-mode emacsvox-table-reader--adapters)
                       (memq 'emacsvox-org-enable-aural-annotations org-mode-hook)
                       (memq 'emacsvox-org-mode-setup org-mode-hook)
                       (memq 'emacsvox-org--agenda-mode-setup
                             (bound-and-true-p org-agenda-mode-hook)))
               (error "The Org helpers activated buffer setup"))
             (dolist (command '(org-agenda-next-line org-agenda-set-tags org-toggle-tag
                                org-next-visible-heading org-table-next-field
                                org-toggle-checkbox org-delete-char
                                org-cycle org-ctrl-c-ctrl-c org-todo org-clock-in
                                org-capture-finalize org-refile org-agenda-refile
                                org-edit-special org-babel-execute-src-block
                                org-insert-link org-open-at-point
                                org-export-to-file org-md-export-as-markdown))
               (when (advice-member-p 'emacsvox command)
                 (error "The Org helpers advised %s" command)))
             ;; The manual exporter must still load after the speech libraries.
             (require 'emacsvox-org-export)
             (unless (fboundp 'emacsvox-org-export)
               (error "An Org helper shadowed the manual exporter")))))
    (with-temp-buffer
      (unless (zerop (call-process
                      (expand-file-name invocation-name invocation-directory) nil t nil
                      "-Q" "--batch" "-L" emacsvox-lisp-directory
                      "-L" (expand-file-name "../utils" emacsvox-lisp-directory)
                      "-l" "emacsvox-paths"
                      "--eval" (prin1-to-string form)))
        (ert-fail (buffer-string))))))

;; Verify that direct advice survives definition of lazily loaded Org commands.
(require 'org-goto)

(ert-deftest emacsvox-org-spoken-heading-uses-palette-level ()
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (insert "******** Deep heading\n")
    (goto-char (point-min))
    (let* ((prepared (emacsvox-aural-prepare-text
                      (emacsvox-org--line-content) (emacsvox-org-heading-facts)
                      '(:module org :occasion navigation)))
           (plan (emacsvox-aural-concrete-plan-at (string-match "Deep" prepared) prepared)))
      (should (eq 'heading-8 (emacsvox-aural-concrete-content-voice-request
                             (emacsvox-aural-concrete-plan-content plan))))
      (should (eq 'link (voice-setup-get-voice-for-face 'org-link))))))
(require 'org-agenda)
(require 'org-archive)
(require 'org-capture)
(require 'org-refile)
(require 'bookmark)
(require 'org-src)
(require 'ox)
(require 'ox-md)

(define-derived-mode emacsvox-test-org-derived-mode org-mode
  "Emacsvox-Test-Org"
  "Derived Org mode used to verify aural mode ancestry.")

(defun emacsvox-test--org-context (&optional occasion)
  "Return captured Org context for OCCASION."
  (emacsvox-aural-capture-context
   'org (or occasion 'navigation)))

(defun emacsvox-test--activate-org-mode (mode)
  "Activate Org-derived MODE without unrelated full-startup setup."
  (let ((org-mode-hook
         (remove
          #'emacsvox-org-mode-setup
          (copy-sequence org-mode-hook))))
    (funcall mode)))

(defmacro emacsvox-test--capture-org-submissions (&rest body)
  "Evaluate BODY and return native Org text submissions in call order."
  (declare (indent 0) (debug t))
  `(let (captured)
     (cl-letf
         (((symbol-function 'emacsvox-aural-submit)
           (lambda (content &rest arguments)
             (push (cons content arguments) captured))))
       ,@body)
     (nreverse captured)))

(defun emacsvox-test--org-command-output (command &optional prefix include-history)
  "Collect packets and plans for COMMAND with PREFIX.
If INCLUDE-HISTORY is non-nil, return Recent Feedback as the third value."
  (let* ((speaker (make-pipe-process :name "org-test" :noquery t))
         (tts-speaker-process speaker)
         (tts-notify-process nil)
         (tts-program "log-null")
         (tts-quiet nil)
         (tts-stop-immediately t)
         (tts-stopped-hook nil)
         (tts-handle-unicode nil)
         (tts-get-voice-command (lambda (_voice) ""))
         (emacsvox-play-program nil)
         (emacsvox-use-icons t)
         (emacsvox-aural--pending-deliveries (make-hash-table :test #'equal))
         (emacsvox-aural-presentation-history nil)
         (current-prefix-arg prefix)
         (this-command command)
         (real-this-command command)
         writes plans
         (emacsvox-aural-plan-presented-hook (list (lambda (plan) (push plan plans)))))
    (unwind-protect
        (cl-letf (((symbol-function 'tts-voice-reset-code) (lambda () ""))
                  ((symbol-function 'process-send-string)
                   (lambda (process text) (when (eq process speaker) (push text writes)))))
          (call-interactively command)
          (emacsvox-aural-flush-pending-deliveries speaker)
          (append (list (apply #'concat (nreverse writes)) (nreverse plans))
                  (when include-history (list emacsvox-aural-presentation-history))))
      (delete-process speaker))))

(defun emacsvox-test--org-line-runs (&optional command arg)
  "Return final TTS runs for COMMAND with ARG, defaulting to line reading."
  (let ((tts-stop-immediately nil)
        (tts-handle-unicode nil)
        (tts-caps nil)
        (tts-chunk-separator-syntax ".>)$\"")
        (emacsvox-pronounce-table nil)
        runs)
    (cl-letf
        (((symbol-function 'tts-speak) #'tts--speak-transaction)
         ((symbol-function 'tts--protocol-sync) #'ignore)
         ((symbol-function 'tts--protocol-dispatch) #'ignore)
         ((symbol-function 'emacsvox-aural-queue-concrete-runs)
          (lambda (new-runs)
            (setq runs (append runs new-runs)))))
      (funcall (or command #'emacsvox-speak-line) arg))
    runs))

(ert-deftest emacsvox-org-character-navigation-reads-visible-link-text ()
  "Arrow feedback and point follow the displayed characters in both directions."
  (dolist (descriptive '(t nil))
    (save-window-excursion
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (let* ((source "x[[#one][Wa]][[#two][B]]y")
               (visible (if descriptive "xWaBy" source))
               (tts-stop-immediately nil)
               spoken cues)
          (insert source)
          (emacsvox-test--activate-org-mode #'org-mode)
          (setq-local org-link-descriptive descriptive)
          (font-lock-ensure)
          (goto-char (point-min))
          (cl-letf (((symbol-function 'emacsvox-icon) #'ignore)
                    ((symbol-function 'emacsvox-aural-present-legacy-icon)
                     (lambda (icon _context) (push icon cues)))
                    ((symbol-function 'emacsvox-speak-matching-paren) #'ignore)
                    ((symbol-function 'emacsvox-speak-char)
                     (lambda (prefix)
                       (should prefix)
                       (push (following-char) spoken))))
            (dolist (key '([right] [left] "\C-f" "\C-b"))
              (let* ((forward (member key '([right] "\C-f")))
                     (entries (and descriptive (if forward '(?W ?B) '(?a ?B))))
                     (letters (if forward
                                  (substring visible 1)
                                (substring (reverse visible) 1))))
                (dolist (letter (string-to-list letters))
                  (setq spoken nil cues nil)
                  (execute-kbd-macro key)
                  (should (equal spoken (list letter)))
                  (should (equal cues (when (memq letter entries) '(button))))
                  (should (eq letter (following-char))))))))))))

(ert-deftest emacsvox-org-character-navigation-at-buffer-start ()
  "A link at the start of the buffer has no preceding visible character."
  (with-temp-buffer
    (insert "[[#one][Water]]")
    (emacsvox-test--activate-org-mode #'org-mode)
    (font-lock-ensure)
    (goto-char (point-min))
    (let ((tts-stop-immediately nil)
          spoken)
      (cl-letf (((symbol-function 'emacsvox-speak-char)
                 (lambda (_) (push (following-char) spoken))))
        ;; At column zero the cursor already displays W.
        (call-interactively #'forward-char)
        (call-interactively #'backward-char)
        (should (equal (reverse spoken) '(?a ?W)))
        (should-error (call-interactively #'backward-char) :type 'beginning-of-buffer)
        (should (eq ?W (following-char)))))))

(ert-deftest emacsvox-org-word-navigation-reads-link-labels ()
  "One word step reaches each visible word across descriptive links."
  (dolist (keys '(([C-right] . [C-left]) ("\M-f" . "\M-b")))
    (save-window-excursion
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (insert "Before.\n\n[[#asset-217][DAB JET]][[#asset-217][pump]] after")
        (emacsvox-test--activate-org-mode #'org-mode)
        (font-lock-ensure)
        (goto-char (point-min))
        (dolist (path `((,(car keys) ("DAB" button) ("JET") ("pump" button) ("after"))
                        (,(cdr keys) ("pump" button) ("JET" button) ("DAB") ("Before"))))
          (pcase-dolist (`(,word . ,icons) (cdr path))
            (let (cues)
              (cl-letf (((symbol-function 'emacsvox-aural-present-legacy-icon)
                         (lambda (icon context)
                           (should (eq 'org (plist-get context :module)))
                           (should (eq 'navigation (plist-get context :occasion)))
                           (should (eq 'org-link (plist-get emacsvox-aural-submission-facts :role)))
                           (push icon cues))))
                (let ((runs (emacsvox-test--org-line-runs
                             (lambda (_) (execute-kbd-macro (car path))))))
                  (should (equal (mapconcat #'cadr runs "") word))
                  (when (member word '("DAB" "JET" "pump"))
                    (should (eq 'link (emacsvox-aural-concrete-content-voice-request
                                       (emacsvox-aural-concrete-plan-content (caar runs))))))))
              (should (equal cues icons))
              (should (looking-at-p word)))))))))

(ert-deftest emacsvox-org-edit-link-prompts-for-target-and-description ()
  "Accepting the target lets you edit the existing link label."
  (with-temp-buffer
    (insert "[[#pump][DAB]]")
    (emacsvox-test--activate-org-mode #'org-mode)
    (search-backward "DAB")
    (let (prompts)
      (cl-letf (((symbol-function 'read-string)
                 (lambda (prompt initial &rest _)
                   (push (list prompt initial) prompts)
                   (if (equal prompt "Description: ") "Dam pump" initial)))
                ((symbol-function 'emacsvox-org--submit-text) #'ignore))
        (call-interactively (key-binding (kbd "C-c C-l"))))
      (should (equal (reverse prompts)
                     '(("Link: " "#pump") ("Description: " "DAB"))))
      (should (equal (buffer-string) "[[#pump][Dam pump]]")))))

(ert-deftest emacsvox-org-folding-preserves-link-speech ()
  "Opening a fold preserves Org's choice of literal or descriptive links."
  (dolist (style '(overlays text-properties))
    (dolist (descriptive '(t nil))
      (with-temp-buffer
        (insert "* Setup\nSee [[*Host][Host]] and [[https://example.org][the guide]].\n* Host\n")
        (let ((org-fold-core-style style))
          (emacsvox-test--activate-org-mode #'org-mode)
          (setq-local org-link-descriptive descriptive)
          (font-lock-ensure)
          (goto-char (point-min))
          (forward-line 1)
          (cl-flet ((read-line () (mapconcat #'cadr (emacsvox-test--org-line-runs) "")))
            (let ((before (read-line)))
              (if descriptive
                  (should (equal before "See Host and the guide."))
                (should (string-match-p (regexp-quote "https://example.org") before)))
              (goto-char (point-min))
              (org-fold-hide-subtree)
              (org-fold-show-subtree)
              (forward-line 1)
              (should (equal before (read-line))))))))))

(ert-deftest emacsvox-org-contents-view-reports-the-first-tab-transition ()
  "A parent with visible children folds on Tab; a folded leaf opens."
  (dolist (style '(overlays text-properties))
    (with-temp-buffer
      (insert "#+startup: content\n* Parent\nIntroduction.\n** Child\nBody.\n* Last\n")
      (let ((org-fold-core-style style))
        (emacsvox-test--activate-org-mode #'org-mode)
        (org-set-startup-visibility)
        (goto-char (point-min))
        (search-forward "* Parent")
        (let ((child (save-excursion (outline-next-heading) (point)))
              (last-command 'next-line)
              (this-command 'org-cycle))
          (should-not (invisible-p child))
          (should (eq 'expanded (plist-get (emacsvox-org-heading-facts) :visibility)))
          (call-interactively #'org-cycle)
          (should (invisible-p child))
          (should (eq 'folded (plist-get (emacsvox-org-heading-facts) :visibility)))
          (call-interactively #'org-cycle)
          (should-not (invisible-p child))
          (goto-char child)
          (should (emacsvox-org-heading-folded-p))
          (call-interactively #'org-cycle)
          (should-not (invisible-p (line-beginning-position 2)))
          (should-not (emacsvox-org-heading-folded-p)))))))

(ert-deftest emacsvox-org-heading-reading-distinguishes-editing-units ()
  "Whole headings suppress markers; editing reads count selected stars."
  (dolist (level '(1 2 3 4 5 6 7 8))
    (dolist (punctuation '(none some all))
      (ert-info ((format "Level %s, punctuation %s" level punctuation))
        (with-temp-buffer
          (emacsvox-test--activate-org-mode #'org-mode)
          (insert (make-string level ?*) " Heading words\nBody *** text\n")
          (font-lock-ensure)
          (let ((tts-punctuation-mode punctuation)
                (emacsvox-show-point nil))
            (goto-char (point-min))
            (should
             (equal
              (mapconcat #'cadr (emacsvox-test--org-line-runs) "")
              (concat (when (eq punctuation 'all)
                        (format "%d * " level))
                      "Heading words")))
            ;; Word selection at each marker must count the selected suffix,
            ;; not the full heading level, even with punctuation disabled.
            (dotimes (offset level)
              (goto-char (+ (point-min) offset))
              (let* ((count (- level offset))
                     (expected
                      (format "%d %s Heading" count
                              (if (eq punctuation 'all) "*" "star"))))
                (should
                 (equal (mapconcat #'cadr
                                   (emacsvox-test--org-line-runs
                                    #'emacsvox-speak-word) "")
                        expected))
                (should
                 (equal (mapconcat #'cadr
                                   (emacsvox-test--org-line-runs
                                    #'emacsvox-speak-line 1) "")
                        (concat expected " words")))))
            (goto-char (+ (point-min) level 1))
            (should
             (equal (mapconcat #'cadr
                               (emacsvox-test--org-line-runs
                                #'emacsvox-speak-word) "")
                    "Heading"))
            (should
             (equal (string-trim
                     (mapconcat #'cadr
                                (emacsvox-test--org-line-runs
                                 #'emacsvox-speak-line -1) ""))
                    (format "%d %s" level (if (eq punctuation 'all) "*" "star"))))
            (when (> level 1)
              (goto-char (+ (point-min) 1))
              (should
               (equal (mapconcat #'cadr
                                 (emacsvox-test--org-line-runs
                                  #'emacsvox-speak-line -1) "")
                      (if (eq punctuation 'all) "1 *" "1 star"))))))))))

(ert-deftest emacsvox-org-heading-counts-use-configured-character-names ()
  "Editing counts share character pronunciation and preserve custom names."
  (dolist (name '("asterisk" "étoile" "custom marker name"))
    (with-temp-buffer
      (emacsvox-test--activate-org-mode #'org-mode)
      (insert "*** Heading words\n")
      (font-lock-ensure)
      (let ((tts-character-to-speech-table
             (copy-sequence tts-character-to-speech-table))
            (emacsvox-show-point nil)
            (emacsvox-delayed-phonetic-mode nil))
        (aset tts-character-to-speech-table ?* name)
        (dolist (punctuation '(none some))
          (let ((tts-punctuation-mode punctuation))
            (goto-char (point-min))
            (should
             (equal (mapconcat #'cadr
                               (emacsvox-test--org-line-runs #'emacsvox-speak-char) "")
                    name))
            (should
             (equal (mapconcat #'cadr
                               (emacsvox-test--org-line-runs #'emacsvox-speak-word) "")
                    (concat "3 " name " Heading")))
            (goto-char 2)
            (should
             (equal (mapconcat #'cadr
                               (emacsvox-test--org-line-runs #'emacsvox-speak-line 1) "")
                    (concat "2 " name " Heading words")))
            (goto-char 3)
            (should
             (equal (mapconcat #'cadr
                               (emacsvox-test--org-line-runs #'emacsvox-speak-word) "")
                    (concat "1 " name " Heading")))
            (goto-char 13)
            (should
             (equal (mapconcat #'cadr
                               (emacsvox-test--org-line-runs
                                (lambda (_arg) (call-interactively #'backward-word))) "")
                    (concat "3 " name " Heading")))))))))

(ert-deftest emacsvox-org-all-punctuation-leaves-counted-marker-for-server ()
  "All punctuation sends the marker through the active server pronunciation."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (insert "*** Heading words\nBody\n")
    (font-lock-ensure)
    (goto-char (point-min))
    (org-fold-hide-subtree)
    (let ((emacsvox-show-point nil)
          (emacsvox-aural-enabled-feature-fragments '(org-heading-level-labels)))
      (dolist (punctuation '(all (profile "proofreading" all)))
        (let* ((tts-punctuation-mode punctuation)
               (runs (emacsvox-test--org-line-runs))
               (actions (mapcan
                         (lambda (run)
                           (copy-sequence
                            (emacsvox-aural-concrete-plan-before (car run))))
                         runs)))
          ;; A literal marker lets the running server use its own name or
          ;; Preserve-character policy, without consulting saved UI drafts.
          (should (equal (mapconcat #'cadr runs "") "3 * Heading words"))
          (should (member "Heading 3" (mapcar #'emacsvox-aural-concrete-action-text actions)))
          (should (= 1 (cl-count 'ellipses actions
                                 :key #'emacsvox-aural-concrete-action-cue))))))
    (let ((tts-punctuation-mode 'all))
      (goto-char 2)
      (should
       (equal (mapconcat #'cadr (emacsvox-test--org-line-runs #'emacsvox-speak-word) "")
              "2 * Heading")))))

(ert-deftest emacsvox-org-heading-word-navigation-keeps-normal-movement ()
  "Word movement speaks title words without repeating the heading label."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (insert "*** Heading words\n")
    (font-lock-ensure)
    (goto-char (point-min))
    (let ((emacsvox-aural-enabled-feature-fragments '(org-heading-level-labels))
          (tts-punctuation-mode 'some)
          (emacsvox-show-point nil))
      (let ((runs (emacsvox-test--org-line-runs)))
        (should
         (member "Heading 3"
                 (mapcan (lambda (run)
                           (mapcar #'emacsvox-aural-concrete-action-text
                                   (emacsvox-aural-concrete-plan-before (car run))))
                         runs))))
      (dolist (case '((forward-word 13 "words")
                      (backward-word 5 "3 star Heading")))
        (goto-char (point-min))
        (when (eq (car case) 'backward-word) (goto-char 13))
        (let ((runs
               (emacsvox-test--org-line-runs
                (lambda (_arg) (call-interactively (car case))))))
          (should (= (point) (cadr case)))
          (should (equal (mapconcat #'cadr runs "") (caddr case)))
          (dolist (run runs)
            (should-not (emacsvox-aural-concrete-plan-before (car run)))
            (should-not (emacsvox-aural-concrete-plan-after (car run)))))))))

(ert-deftest emacsvox-org-word-navigation-counts-heading-stars-in-both-directions ()
  "Reaching the first heading word counts stars without moving its boundary."
  (dolist (level '(1 2 3 4 5 6 7 8))
    (dolist (punctuation '(none some all))
      (dolist (hidden-stars '(nil t))
        (with-temp-buffer
          (emacsvox-test--activate-org-mode #'org-mode)
          (setq-local org-hide-leading-stars hidden-stars)
          (insert "Before\n" (make-string level ?*) " Heading words\nAfter\n")
          (font-lock-ensure)
          (goto-char (point-min))
          (forward-line 1)
          (let* ((heading-start (point))
                 (title-start (+ heading-start level 1))
                 (second-word (+ title-start (length "Heading ")))
                 (tts-punctuation-mode punctuation)
                 (emacsvox-aural-enabled-feature-fragments '(org-heading-level-labels))
                 (emacsvox-show-point nil))
            (dolist (command '(forward-word right-word backward-word left-word))
              (ert-info ((format "%s level=%s punctuation=%s hidden=%s"
                                 command level punctuation hidden-stars))
                (let ((forward (memq command '(forward-word right-word))))
                  (goto-char (if forward (point-min) second-word))
                  (let ((runs
                         (emacsvox-test--org-line-runs
                          (lambda (_arg) (call-interactively command)))))
                    (should (= (point) (if forward heading-start title-start)))
                    (should
                     (equal (mapconcat #'cadr runs "")
                            (format "%d %s Heading" level
                                    (if (eq punctuation 'all) "*" "star"))))
                    (dolist (run runs)
                      (should-not (emacsvox-aural-concrete-plan-before (car run)))
                      (should-not (emacsvox-aural-concrete-plan-after (car run))))))))))))))

(ert-deftest emacsvox-org-heading-marker-reading-preserves-point-and-icons ()
  "Removing marker text retains point feedback and emits its icon once."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (insert "*** Heading\n")
    (font-lock-ensure)
    (put-text-property 1 4 'auditory-icon 'select-object)
    (goto-char 2)
    (let ((tts-punctuation-mode 'some)
          (emacsvox-show-point t)
          (emacsvox-show-point-presentation 'voice)
          spoken icons)
      (cl-letf (((symbol-function 'emacsvox-icon)
                 (lambda (icon) (push icon icons))))
        (emacsvox-speak-line-with-speaker
         (lambda (text) (setq spoken text))))
      (should (equal (substring-no-properties spoken) "Heading"))
      (should (equal icons '(select-object)))
      (should-not (text-property-not-all 0 (length spoken) 'auditory-icon nil spoken))
      (should (memq 'point-located
                    (plist-get (get-text-property
                                0 emacsvox-aural-facts-property spoken)
                               :events)))
      (should (= (point) 2))
      (should (equal (buffer-substring-no-properties (point-min) (point-max))
                     "*** Heading\n")))))

(ert-deftest emacsvox-org-heading-policy-leaves-body-and-character-reading-alone ()
  "Body punctuation, escaped source stars, spelling, and characters stay literal."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (insert "*** Heading\nBody *** text\n#+begin_src text\n,*** code\n#+end_src\n")
    (font-lock-ensure)
    (let ((tts-punctuation-mode 'some)
          (emacsvox-show-point nil)
          (emacsvox-delayed-phonetic-mode nil)
          (emacsvox-character-echo t)
          spoken)
      (goto-char (point-min))
      (cl-letf (((symbol-function 'tts-speak)
                 (lambda (text) (setq spoken text)))
                ((symbol-function 'emacsvox-icon) #'ignore)
                ((symbol-function 'tts-stop) #'ignore))
        (dotimes (_ 3)
          (emacsvox-speak-char)
          (should (equal spoken "star"))
          (forward-char))
        (goto-char (point-min))
        (let ((noninteractive nil)
              (emacsvox-speak-last-spoken-word-position (point)))
          (call-interactively #'emacsvox-speak-word))
        (should (string-prefix-p "* * * " spoken)))
      (dolist (line '(2 4))
        (goto-char (point-min))
        (forward-line (1- line))
        (emacsvox-speak-line-with-speaker
         (lambda (text) (setq spoken text)))
        (should (equal (substring-no-properties spoken)
                       (buffer-substring-no-properties
                        (line-beginning-position) (line-end-position))))))))

(ert-deftest emacsvox-org-empty-heading-is-spoken ()
  "An empty full heading still produces speech and folding feedback."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (insert "*** \nBody\n")
    (goto-char (point-min))
    (font-lock-ensure)
    (org-fold-hide-subtree)
    (let* ((tts-punctuation-mode 'some)
           (runs (emacsvox-test--org-line-runs)))
      (should (equal (mapconcat #'cadr runs "") "Empty heading"))
      (should
       (equal (mapcar #'emacsvox-aural-concrete-action-cue
                      (emacsvox-aural-concrete-plan-before (caar runs)))
              '(ellipses))))))

(ert-deftest emacsvox-org-reading-counts-source-stars-with-display-options ()
  "Hidden stars and reduced levels do not alter editing counts or filtering."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (setq-local org-hide-leading-stars t)
    (setq-local org-odd-levels-only t)
    (insert "***** Heading words\n")
    (goto-char (point-min))
    (font-lock-ensure)
    (let ((tts-punctuation-mode 'all)
          (emacsvox-show-point nil))
      (should (= (plist-get (emacsvox-org-heading-facts) :level) 3))
      (should
       (equal (mapconcat #'cadr (emacsvox-test--org-line-runs) "")
              "5 * Heading words"))
      (goto-char 3)
      (should
       (equal (mapconcat #'cadr
                         (emacsvox-test--org-line-runs #'emacsvox-speak-word) "")
              "3 * Heading")))
    (goto-char (point-min))
    (let ((tts-punctuation-mode 'some)
          (emacsvox-show-point nil)
          (emacsvox-speak-line-column-filter '((6 13)))
          (emacsvox-speak-line-invert-filter nil)
          spoken)
      (emacsvox-speak-line-with-speaker
       (lambda (text) (setq spoken text)))
      (should (equal (substring-no-properties spoken) "Heading words"))
      (should (eq (get-text-property 0 'personality spoken) 'inaudible))
      (should-not (get-text-property 8 'personality spoken)))))

(ert-deftest emacsvox-org-line-reading-preserves-fold-cues-at-every-level ()
  "Reading folded headings retains one collapse cue after TTS cleanup."
  (let ((emacsvox-aural-active-scheme 'default)
        (emacsvox-aural-enabled-feature-fragments nil)
        (emacsvox-aural-user-rules nil)
        (emacsvox-aural-session-rules nil)
        (emacsvox-aural-buffer-rules nil))
    (dolist (level '(1 2 3 4 5 6 7 8))
      (dolist (punctuation '(none some all))
        (dolist (folded '(nil t))
          (ert-info ((format "Level %s, punctuation %s, folded %s"
                             level punctuation folded))
            (with-temp-buffer
              (emacsvox-test--activate-org-mode #'org-mode)
              (setq-local org-hide-leading-stars nil)
              (insert (make-string level ?*) " Heading. More text.\nBody\n")
              (goto-char (point-min))
              (font-lock-ensure)
              (when folded (org-fold-hide-subtree))
              (let* ((tts-punctuation-mode punctuation)
                     (runs (emacsvox-test--org-line-runs))
                     (before
                      (mapcan
                       (lambda (run)
                         (mapcar #'emacsvox-aural-concrete-action-cue
                                 (emacsvox-aural-concrete-plan-before (car run))))
                       runs)))
                (should (> (length runs) 1))
                (should (equal before (when folded '(ellipses))))
                (should
                 (equal
                  (mapcar #'emacsvox-aural-concrete-action-cue
                          (emacsvox-aural-concrete-plan-before (caar runs)))
                  before))
                (dolist (run runs)
                  (should-not
                   (emacsvox-aural-concrete-plan-after (car run))))))))))))

(defun emacsvox-test--org-resolved-voice
    (mode user-rules &optional buffer-rules)
  "Resolve a heading voice in MODE with USER-RULES and BUFFER-RULES."
  (let ((emacsvox-aural-active-scheme 'default)
        (emacsvox-aural-user-rules user-rules)
        (emacsvox-aural-session-rules nil))
    (with-temp-buffer
      (emacsvox-test--activate-org-mode mode)
      (insert "* Heading\n")
      (goto-char (point-min))
      (setq emacsvox-aural-buffer-rules buffer-rules)
      (emacsvox-aural-content-style-voice
       (emacsvox-aural-render-plan-content
        (emacsvox-aural-resolve-active
         (emacsvox-org-heading-facts)
         (emacsvox-test--org-context)))))))

(ert-deftest emacsvox-org-sentence-keys-speak-only-the-destination-sentence ()
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (insert "First sentence here.  Second sentence here.  Third one.")
    (goto-char (point-min))
    (dolist (step '(("M-e" "Second sentence here.") ("M-a" "First sentence here.")))
      (let (spoken)
        (cl-letf (((symbol-function 'tts-speak)
                   (lambda (text) (push text spoken)))
                  ((symbol-function 'emacsvox-aural-submit)
                   (lambda (text &rest _) (push text spoken))))
          (call-interactively (key-binding (kbd (car step)))))
        (should (equal spoken (cdr step)))))))

(ert-deftest emacsvox-org-sentence-keys-speak-only-the-destination-field ()
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (insert "| Name  | Value |\n| Alpha | Bravo |\n")
    (goto-char (point-min))
    (search-forward "Alp")
    (let ((emacsvox-org-table-after-movement-function
           #'emacsvox-org-table-speak-column-header-and-element))
      (dolist (step '(("M-e" "Name Alpha") ("M-e" "Value Bravo")
                      ("M-a" "Value Bravo") ("M-a" "Name Alpha")))
        (let ((submissions (emacsvox-test--capture-org-submissions
                             (call-interactively (key-binding (kbd (car step)))))))
          (should (equal (mapcar #'car submissions) (cdr step))))))))

(defconst emacsvox-test--org-structure-after-targets
  '(org-next-item org-previous-item
    org-backward-element org-forward-element
    org-next-block org-previous-block
    org-up-element org-down-element org-up-heading
    org-toggle-link-display
    org-goto org-goto-ret org-goto-left org-goto-right org-goto-quit
    org-mark-element
    org-cycle-list-bullet
    org-tree-to-indirect-buffer)
  "Native after-advice targets in the Org structure and folding slice.")

(defconst emacsvox-test--org-agenda-table-after-targets
  '(org-eval-in-calendar
    org-agenda-next-date-line org-agenda-previous-date-line
    org-agenda-end-of-line org-agenda-recenter
    org-agenda-goto-mouse org-agenda-goto-today
    org-agenda-goto org-agenda-switch-to
    org-agenda-open-link org-agenda-clock-goto
    org-agenda-tree-to-indirect-buffer org-agenda-goto-calendar
    org-agenda-holidays org-agenda-phases-of-moon
    org-agenda-sunrise-sunset org-agenda
    orgtbl-mode org-return
    org-table-next-field org-table-previous-field
    org-table-next-row)
  "Native after-advice targets in the Org agenda and table slice.")

(defconst emacsvox-test--org-editing-after-targets
  '(org-delete-indentation
    org-insert-heading org-insert-todo-heading org-insert-structure-template
    org-promote-subtree org-demote-subtree org-do-promote org-do-demote
    org-move-subtree-up org-move-subtree-down
    org-convert-to-odd-levels org-convert-to-oddeven-levels
    org-toggle-archive-tag org-toggle-comment
    end-of-line
    org-beginning-of-item org-beginning-of-item-list
    org-end-of-item org-end-of-item-list
    org-beginning-of-line org-end-of-line
    org-edit-src-exit org-edit-src-abort
    org-edit-src-code org-edit-special org-switchb
    org-fill-paragraph)
  "Native after-advice targets in the Org editing slice.")

(defconst emacsvox-test--org-capture-after-targets
  '(org-capture-goto-target org-capture-kill org-md-export-as-markdown)
  "Native after-advice targets in the Org capture slice.")

(defconst emacsvox-test--org-document-state-around-targets
  '(org-todo org-priority org-priority-up org-priority-down
    org-set-tags-command org-schedule org-deadline
    org-set-effort org-inc-effort org-set-property
    org-set-property-and-value org-toggle-ordered-property
    org-update-statistics-cookies org-toggle-checkbox org-toggle-radio-button
    org-reset-checkbox-state-subtree
    org-toggle-fixed-width org-toggle-pretty-entities
    org-toggle-timestamp-overlays
    org-insert-heading-respect-content
    org-insert-todo-heading-respect-content
    org-ctrl-c-ret org-ctrl-c-star org-ctrl-c-minus
    org-list-make-subtree org-clone-subtree-with-time-shift
    org-transpose-element org-sort
    org-date-from-calendar org-timestamp org-timestamp-inactive
    org-time-stamp org-time-stamp-inactive
    org-timestamp-down-day org-timestamp-up-day
    org-timestamp-down org-timestamp-up org-toggle-timestamp-type
    org-shiftleft org-shiftright org-shiftup org-shiftdown
    org-shiftcontrolleft org-shiftcontrolright
    org-shiftcontrolup org-shiftcontroldown
    org-toggle-tags-groups org-dblock-update
    org-dynamic-block-insert-dblock org-insert-drawer
    org-emphasize org-comment-dwim org-kill-note-or-show-branches
    org-return-and-maybe-indent org-open-line org-add-note
    org-paste-special org-increase-number-at-point
    org-decrease-number-at-point org-footnote-action
    org-latex-preview org-narrow-to-block org-narrow-to-element
    org-cut-subtree org-copy-subtree org-paste-subtree
    org-narrow-to-subtree org-toggle-narrow-to-subtree
    org-ctrl-c-ctrl-c)
  "Quiet native around-advice targets for Org document state changes.")

(defconst emacsvox-test--org-agenda-line-around-targets
  '(org-agenda-todo org-agenda-todo-nextset org-agenda-todo-previousset
    org-agenda-quit org-agenda-exit org-agenda-Quit
    org-agenda-priority org-agenda-priority-up org-agenda-priority-down
    org-agenda-do-date-earlier org-agenda-do-date-later
    org-agenda-date-earlier org-agenda-date-later org-agenda-date-prompt
    org-agenda-date-earlier-hours org-agenda-date-later-hours
    org-agenda-date-earlier-minutes org-agenda-date-later-minutes
    org-agenda-schedule org-agenda-deadline
    org-agenda-set-tags org-agenda-set-effort org-agenda-set-property
    org-agenda-toggle-archive-tag
    org-agenda-drag-line-forward org-agenda-drag-line-backward
    org-agenda-clock-in org-agenda-clock-out org-agenda-clock-cancel
    org-agenda-bulk-mark org-agenda-bulk-mark-all
    org-agenda-bulk-mark-regexp org-agenda-bulk-unmark
    org-agenda-bulk-unmark-all org-agenda-bulk-toggle
    org-agenda-bulk-toggle-all org-agenda-bulk-action
    org-agenda-ctrl-c-ctrl-c org-agenda-add-note
    org-agenda-diary-entry org-agenda-columns org-agenda-undo)
  "Agenda commands whose native result is the resulting entry line.")

(defconst emacsvox-test--org-agenda-message-around-targets
  '(org-agenda-archive org-agenda-archive-default-with-confirmation
    org-agenda-archive-default org-agenda-archive-to-archive-sibling
    org-agenda-kill org-agenda-refile
    org-agenda-filter org-agenda-filter-by-category
    org-agenda-filter-by-effort org-agenda-filter-by-regexp
    org-agenda-filter-by-tag org-agenda-filter-by-top-headline
    org-agenda-filter-remove-all org-agenda-limit-interactively
    org-agenda-manipulate-query-add org-agenda-manipulate-query-add-re
    org-agenda-manipulate-query-subtract
    org-agenda-manipulate-query-subtract-re
    org-agenda-earlier org-agenda-later org-agenda-goto-date
    org-agenda-day-view org-agenda-week-view
    org-agenda-year-view org-agenda-view-mode-dispatch
    org-agenda-toggle-deadlines org-agenda-toggle-diary
    org-agenda-toggle-time-grid org-agenda-dim-blocked-tasks
    org-agenda-entry-text-mode org-agenda-follow-mode
    org-agenda-log-mode org-agenda-clockreport-mode
    org-agenda-append-agenda org-agenda-redo org-agenda-redo-all
    org-agenda-set-restriction-lock-from-agenda
    org-agenda-remove-restriction-lock org-agenda-convert-date
    org-agenda-show-tags org-agenda-show-the-flagging-note
    org-agenda-write org-save-all-org-buffers
    org-mobile-pull org-mobile-push)
  "Agenda commands whose native result prefers Org's final message.")

(defconst emacsvox-test--org-table-change-around-targets
  '(org-table-delete-column org-table-move-column org-table-move-column-left
    org-table-move-column-right org-table-insert-column
    org-table-kill-row org-table-insert-row
    org-table-move-row org-table-move-row-up org-table-move-row-down
    org-table-paste-rectangle org-table-wrap-region
    org-table-insert-hline org-table-copy-down org-table-blank-field
    org-table-eval-formula org-table-recalculate org-table-sort-lines
    org-table-rotate-recalc-marks
    org-table-create-or-convert-from-region
    org-table-create-with-table.el)
  "Org table commands whose native result is the resulting cell.")

(defconst emacsvox-test--org-table-message-around-targets
  '(org-table-sum org-table-field-info
    org-table-toggle-coordinate-overlays
    org-table-toggle-formula-debugger orgtbl-ascii-plot)
  "Org table commands whose native result prefers Org's message.")

(defconst emacsvox-test--org-table-editor-around-targets
  '(org-table-edit-formulas org-table-edit-field
    org-table-finish-edit-field org-table-follow-fields-with-editor
    org-table-fedit-finish org-table-fedit-abort
    org-table-fedit-ref-up org-table-fedit-ref-down
    org-table-fedit-ref-left org-table-fedit-ref-right
    org-table-fedit-line-up org-table-fedit-line-down
    org-table-fedit-toggle-ref-type
    org-table-fedit-toggle-coordinates org-table-show-reference)
  "Org table editor commands with native lifecycle and editing feedback.")

(defconst emacsvox-test--org-babel-around-targets
  '(org-babel-execute-src-block org-babel-execute-maybe
    org-babel-execute-buffer org-babel-execute-subtree
    org-babel-next-src-block org-babel-previous-src-block
    org-babel-goto-named-src-block org-babel-goto-src-block-head
    org-babel-goto-named-result org-babel-open-src-block-result
    org-babel-load-in-session org-babel-switch-to-session
    org-babel-switch-to-session-with-code
    org-babel-do-key-sequence-in-edit-buffer
    org-babel-tangle org-babel-tangle-file
    org-babel-remove-result-one-or-many org-babel-demarcate-block
    org-babel-insert-header-arg org-babel-mark-block
    org-babel-view-src-block-info org-babel-expand-src-block
    org-babel-check-src-block org-babel-sha1-hash)
  "Org Babel commands with native result and lifecycle feedback.")

(defconst emacsvox-test--org-clock-timer-around-targets
  '(org-clock-in org-clock-in-last org-clock-out org-clock-cancel
    org-clock-display org-resolve-clocks
    org-clock-modify-effort-estimate org-clock-goto
    org-timer-start org-timer-pause-or-continue org-timer-stop
    org-timer-set-timer org-timer org-timer-item)
  "Org clock and timer commands with native lifecycle feedback.")

(defconst emacsvox-test--org-link-refile-around-targets
  '(org-next-link org-previous-link org-mark-ring-goto org-mark-ring-push
    org-open-at-point org-insert-link org-insert-last-stored-link
    org-insert-all-links org-cite-insert org-store-link
    org-link-preview org-link-preview-refresh
    org-refile org-refile-copy org-refile-reverse
    org-archive-subtree org-archive-subtree-default
    org-archive-to-archive-sibling)
  "Org link and refile commands with native result ownership.")

(defconst emacsvox-test--org-visibility-around-targets
  '(org-cycle org-shifttab org-cycle-global org-global-cycle org-force-cycle-archived
    org-fold-hide-block-toggle org-fold-hide-drawer-toggle
    org-overview org-cycle-overview org-content org-cycle-content
    org-fold-hide-sublevels org-fold-hide-block-all org-fold-hide-drawer-all
    org-fold-hide-entry org-fold-show-entry org-fold-hide-subtree org-fold-show-subtree
    org-fold-reveal org-fold-show-children org-fold-show-branches org-fold-show-all
    org-cycle-force-archived org-ctrl-c-tab org-occur org-sparse-tree
    org-match-sparse-tree org-tags-sparse-tree org-show-todo-tree org-check-deadlines
    org-check-before-date org-check-after-date org-check-dates-range)
  "Org visibility and outline-search commands with native feedback.")

(defconst emacsvox-test--org-misc-around-targets
  '(org-agenda-file-to-front org-agenda-set-restriction-lock
    org-columns org-copy-visible org-evaluate-time-range
    org-remove-file org-babel-lob-ingest org-cycle-agenda-files)
  "Miscellaneous Org commands with message or buffer result ownership.")

(ert-deftest emacsvox-org-structure-advice-is-directly-registered ()
  "Org structure advice uses native advice directly."
  (dolist (target '(org-mark-subtree org-next-visible-heading org-previous-visible-heading
                    org-backward-paragraph org-forward-paragraph
                    org-forward-heading-same-level org-backward-heading-same-level
                    org-metaleft org-metaright org-metaup org-metadown org-meta-return
                    org-shiftmetaleft org-shiftmetaright org-shiftmetaup org-shiftmetadown))
    (let ((function (intern (format "emacsvox--advice-%s-around" target))))
      (should (advice-member-p function target))))
  (dolist (target emacsvox-test--org-structure-after-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (should (or (fboundp target)
                  ;; These commands arrived with Org 9.8 in Emacs 31.
                  (and (version< (org-version) "9.8")
                       (memq target '(org-up-heading)))))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-org-visibility-advice-is-directly-registered ()
  "Org visibility and outline-search commands have named quiet adapters."
  (dolist (target emacsvox-test--org-visibility-around-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-around" target))))
      (should (fboundp target))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-org-occur-is-outline-navigation-not-an-item ()
  "Org occur results identify outline search rather than list-item movement."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (insert "* Match")
    (goto-char (point-min))
    (let ((ems--interactive-fn-name 'org-occur)
          submissions)
      (cl-letf
          (((symbol-function 'emacsvox-aural-submit)
            (lambda (content &rest arguments)
              (push (cons content arguments) submissions))))
        (should (= 1 (org-occur "Match"))))
      (should (= (length submissions) 1))
      (should (equal (caar submissions) "1 match"))
      (should
       (equal
        (plist-get (cdar submissions) :facts)
        '(:role org-content
          :events (focus-entered) :org-action sparse-tree-opened)))
      (should (eq (plist-get (cdar submissions) :occasion) 'navigation)))))

(ert-deftest emacsvox-org-item-feedback-is-target-aware ()
  "Only the matching Org item movement submits the item."
  (let ((ems--interactive-fn-name 'org-previous-item)
        events)
    (cl-letf (((symbol-function 'emacsvox-org-speak-item)
               (lambda () (push 'speak-item events))))
      (emacsvox--advice-org-next-item-after)
      (emacsvox--advice-org-previous-item-after))
    (should (equal events '(speak-item)))))

(ert-deftest emacsvox-org-item-feedback-captures-semantic-boundary ()
  "Item movement submits source, stable intent, and its cue atomically."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (insert "- first\n- second\n")
    (goto-char (point-min))
    (let ((ems--interactive-fn-name 'org-next-item)
          submission)
      (cl-letf
          (((symbol-function 'emacsvox-aural-submit)
            (lambda (content &rest arguments)
              (setq submission (cons content arguments)))))
        (emacsvox--advice-org-next-item-after))
      (should (equal (substring-no-properties (car submission))
                     "- first\n"))
      (should
       (equal
        (plist-get (cdr submission) :facts)
        '(:role org-item :events (focus-entered)
          :org-action item-navigation)))
      (should (eq (plist-get (cdr submission) :module) 'org))
      (should
       (eq (plist-get (cdr submission) :occasion) 'navigation))
      (let ((action
             (car
              (plist-get
               (cdr submission) :compatibility-actions))))
        (should
         (eq
          (emacsvox-aural-compatibility-action-value action)
          'item))))))

(ert-deftest emacsvox-org-list-style-feedback-is-one-native-submission ()
  "Cycling a list bullet submits the changed line and cue together."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (insert "- item\n")
    (goto-char (point-min))
    (let ((ems--interactive-fn-name 'org-cycle-list-bullet)
          submission)
      (cl-letf
          (((symbol-function 'emacsvox-aural-submit)
            (lambda (content &rest arguments)
              (setq submission (cons content arguments)))))
        (emacsvox--advice-org-cycle-list-bullet-after))
      (should (equal (substring-no-properties (car submission)) "- item"))
      (should
       (equal
        (plist-get (cdr submission) :facts)
        '(:role org-item :events (state-changed)
          :org-action list-style-changed)))
      (should
       (eq
        (emacsvox-aural-compatibility-action-value
         (car
          (plist-get
           (cdr submission) :compatibility-actions)))
        'item)))))

(ert-deftest emacsvox-org-checkbox-words-states-and-review ()
  "Read the actual checkbox state once even with punctuation off."
  (dolist (key '("C-c C-c" "C-c C-x C-b"))
    (with-temp-buffer
      (emacsvox-test--activate-org-mode #'org-mode)
      (insert "- [ ] Review mail\n")
      (search-backward "mail")
      (let ((tts-punctuation-mode 'none))
        (dolist (step '((nil "[X]" checked "Checked")
                        (nil "[ ]" unchecked "Unchecked")
                        ((16) "[-]" partial "Partial")
                        ((4) nil absent "Checkbox removed")
                        ((4) "[ ]" unchecked "Unchecked")))
          (ert-info ((format "%s %S" key step))
            (font-lock-ensure)
            (pcase-let* ((`(,prefix ,box ,state ,word) step)
                         (`(,wire ,plans ,history)
                          (emacsvox-test--org-command-output (key-binding (kbd key)) prefix t))
                         (plan (car plans))
                         (facts (emacsvox-aural-concrete-plan-facts plan))
                         (context (emacsvox-aural-concrete-plan-context plan)))
              (should (equal (buffer-string)
                             (concat "- " (when box (concat box " ")) "Review mail\n")))
              (should (equal (emacsvox-test--org-queued-words wire)
                             (split-string (concat word " Review mail"))))
              (should (string-search "/button." wire))
              (should (= 1 (length plans)))
              (should (= 1 (length history)))
              (should (eq (plist-get context :module) 'org))
              (should (eq (plist-get context :occasion) 'state-change))
              (should (eq (plist-get facts :role) 'org-item))
              (should (eq (plist-get facts :org-action) 'checkbox-toggled))
              (should (eq (plist-get facts :org-checkbox-state) state))
              (should (equal (plist-get facts :events) '(state-changed)))
              (dolist (run (emacsvox-aural-presentation-record-effective-plans (car history)))
                (should (eq (plist-get (emacsvox-aural-concrete-plan-facts run)
                                       :org-checkbox-state)
                            state))))))))))

(ert-deftest emacsvox-org-checkbox-no-change ()
  "A plain item or a mixed parent can stay as it was after a direct toggle."
  (dolist (sample '(("- Read\n" absent ("No" "checkbox"))
                    ("- [-] Read\n  - [ ] First\n  - [X] Second\n"
                     partial ("Partial" "Read"))))
    (with-temp-buffer
      (emacsvox-test--activate-org-mode #'org-mode)
      (insert (car sample))
      (search-backward "Read")
      (pcase-let* ((`(,wire ,plans) (emacsvox-test--org-command-output 'org-toggle-checkbox))
                   (plan (car plans))
                   (facts (emacsvox-aural-concrete-plan-facts plan)))
        (should (equal (buffer-string) (car sample)))
        (should (equal (emacsvox-test--org-queued-words wire) (nth 2 sample)))
        (should-not (string-search "/button." wire))
        (should (eq (plist-get facts :org-checkbox-state) (cadr sample)))
        (should-not (plist-get facts :events))
        (should-not (plist-get facts :org-action))
        (should (eq (plist-get (emacsvox-aural-concrete-plan-context plan) :occasion)
                    'inspection))))))

(ert-deftest emacsvox-org-checkbox-group-heading ()
  "Count final states under a heading, leaving the next heading alone."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (insert "* Plan [/]\n- [-] Fruit\n  - [X] Apple\n  - [ ] Pear\n- Notes\n"
            "* Later\n- [ ] Review\n")
    (goto-char 1)
    (let ((tts-punctuation-mode 'none))
      (pcase-let* ((`(,wire ,plans ,history)
                    (emacsvox-test--org-command-output (key-binding (kbd "C-c C-x C-b")) nil t))
                   (plan (car plans))
                   (facts (emacsvox-aural-concrete-plan-facts plan)))
        (should (equal (buffer-string)
                       (concat "* Plan [1/1]\n- [X] Fruit\n  - [X] Apple\n  - [X] Pear\n"
                               "- Notes\n* Later\n- [ ] Review\n")))
        (should (equal (emacsvox-test--org-queued-words wire) '("2" "checked," "1" "unchanged")))
        (should (= 1 (cl-count-if (lambda (line) (string-search "/button." line))
                                  (split-string wire "\n"))))
        (should (= 1 (length plans)))
        (should (= 1 (length history)))
        (should (eq (plist-get facts :role) 'org-content))
        (should (eq (plist-get facts :org-action) 'checkbox-toggled))
        (should (equal (plist-get facts :events) '(state-changed)))
        (should-not (plist-get facts :org-checkbox-state))))))

(ert-deftest emacsvox-org-checkbox-group-region ()
  "Use Org's item bounds, including a last sibling at the end of the region."
  (dolist (reverse '(nil t))
    (with-temp-buffer
      (emacsvox-test--activate-org-mode #'org-mode)
      (insert "- [ ] Read\n- [X] Send\n- [ ] Phone\n- [X] Later\n")
      (goto-char 1)
      (search-forward "Read")
      (let ((transient-mark-mode t) (tts-punctuation-mode 'none))
        (set-mark (line-beginning-position 3))
        (activate-mark)
        (when reverse (exchange-point-and-mark))
        (let ((output (emacsvox-test--org-command-output 'org-toggle-checkbox)))
          (should (equal (buffer-string) "- [ ] Read\n- [ ] Send\n- [ ] Phone\n- [X] Later\n"))
          (should (equal (emacsvox-test--org-queued-words (car output))
                         '("1" "unchecked," "1" "unchanged"))))))))

(ert-deftest emacsvox-org-checkbox-group-prefix ()
  "At list start, C-c C-c can affect all siblings, leaving children alone."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (insert "- Read\n  - Note\n- Send\n")
    (dolist (step '(((4) "2 unchecked" "- [ ] Read\n  - Note\n- [ ] Send\n")
                    ((16) "2 partial" "- [-] Read\n  - Note\n- [-] Send\n")
                    ((4) "2 removed" "- Read\n  - Note\n- Send\n")))
      (goto-char 1)
      (let ((output (emacsvox-test--org-command-output (key-binding (kbd "C-c C-c")) (car step))))
        (should (equal (buffer-string) (nth 2 step)))
        (should (equal (emacsvox-test--org-queued-words (car output))
                       (split-string (cadr step))))
        (should (string-search "/button." (car output)))))))

(ert-deftest emacsvox-org-checkbox-group-unchanged ()
  "Distinguish intact boxes from plain items, without claiming a change."
  (dolist (sample '(("- [-] Read\n- [-] Send\n" ("2" "unchanged"))
                    ("- Read\n- Send\n" ("No" "checkbox"))))
    (with-temp-buffer
      (emacsvox-test--activate-org-mode #'org-mode)
      (insert "* Plan\n" (car sample))
      (goto-char 1)
      (pcase-let* ((`(,wire ,plans) (emacsvox-test--org-command-output 'org-toggle-checkbox '(16)))
                   (plan (car plans))
                   (facts (emacsvox-aural-concrete-plan-facts plan)))
        (should (equal (buffer-string) (concat "* Plan\n" (car sample))))
        (should (equal (emacsvox-test--org-queued-words wire) (cadr sample)))
        (should-not (string-search "/button." wire))
        (should-not (plist-get facts :org-action))
        (should-not (plist-get facts :events))
        (should (eq (plist-get (emacsvox-aural-concrete-plan-context plan) :occasion)
                    'inspection))))))

(ert-deftest emacsvox-org-checkbox-radio-choice ()
  "The command and the two radio list shortcuts report the selected item."
  (dolist (key '("C-c C-c" "C-c C-x C-b" "C-c C-x C-r"))
    (with-temp-buffer
      (emacsvox-test--activate-org-mode #'org-mode)
      (insert "#+ATTR_ORG: :radio t\n- [ ] Red\n- [X] Blue\n")
      (search-backward "Red")
      (dolist (step '(("Checked" checked "[X]") ("Unchecked" unchecked "[ ]")))
        (pcase-let* ((`(,wire ,plans) (emacsvox-test--org-command-output (key-binding (kbd key))))
                     (facts (emacsvox-aural-concrete-plan-facts (car plans))))
          (should (string-suffix-p (concat "- " (nth 2 step) " Red\n- [ ] Blue\n")
                                   (buffer-string)))
          (should (equal (emacsvox-test--org-queued-words wire) (list (car step) "Red")))
          (should (eq (plist-get facts :org-action) 'radio-button-toggled))
          (should (eq (plist-get facts :org-checkbox-state) (cadr step)))
          (should (= 1 (length plans))))))))

(ert-deftest emacsvox-org-checkbox-context-respects-other-actions ()
  "C-c C-c can act on a timestamp or a plain list without toggling a box."
  (dolist (sample '(("- [ ] Call <2026-12-18 Fri>\n" "2026") ("- Call\n" "Call")))
    (with-temp-buffer
      (emacsvox-test--activate-org-mode #'org-mode)
      (insert (car sample))
      (search-backward (cadr sample))
      (let* ((output (emacsvox-test--org-command-output 'org-ctrl-c-ctrl-c))
             (facts (emacsvox-aural-concrete-plan-facts (caadr output))))
        (should (equal (buffer-string) (car sample)))
        (should-not (plist-get facts :org-checkbox-state))
        (should (eq (plist-get facts :org-action) 'context-action))))))

(ert-deftest emacsvox-org-context-defers-to-a-hook-that-reported-the-action ()
  "Leave the generic button cue out when a hook claims C-c C-c."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (insert "Question")
    (let ((org-ctrl-c-ctrl-c-hook
           (list (lambda ()
                   (when (ems-interactive-p 'org-ctrl-c-ctrl-c)
                     (tts-speak "Calling LLM")
                     t)))))
      (let ((wire (car (emacsvox-test--org-command-output 'org-ctrl-c-ctrl-c))))
        (should (string-search "Calling LLM" wire))
        (should-not (string-search "button.ogg" wire))))))

(ert-deftest emacsvox-org-checkbox-preserves-item-presentation ()
  "Preserve the description, suppressed text and emphasis of the item."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (insert "- [ ] Title :: Review notes quiet\n")
    (goto-char 1)
    (search-forward "Title")
    (font-lock-ensure)
    (save-excursion
      (search-forward "notes")
      (put-text-property (- (point) 5) (point) 'secret ?x)
      (search-forward "quiet")
      (put-text-property (- (point) 5) (point) 'personality 'inaudible))
    (let* ((tts-punctuation-mode 'none)
           (output (emacsvox-test--org-command-output 'org-toggle-checkbox nil t))
           (words (emacsvox-test--org-queued-words (car output))))
      (should (equal (car words) "Checked"))
      (dolist (word '("Title" "Review")) (should (member word words)))
      (should-not (member "quiet" words))
      (emacsvox-test--check-live-only output "notes")
      (should (string-search "notes quiet" (buffer-string))))))

(ert-deftest emacsvox-org-checkbox-uses-the-box-voice ()
  "Use the mapped checkbox voice for its state word and retain item voices."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (insert "- [ ] Read mail\n")
    (search-backward "mail")
    (font-lock-ensure)
    (put-text-property (point) (+ (point) 4) 'personality 'voice-bolden)
    (setq-local voice-lock-mode t)
    (let* ((runs (emacsvox-test--org-line-runs
                  (lambda (_) (call-interactively 'org-toggle-checkbox))))
           (voices (mapcar (lambda (run)
                             (emacsvox-aural-concrete-content-voice-request
                              (emacsvox-aural-concrete-plan-content (car run))))
                           runs)))
      (should (eq (car voices) 'animate))
      (should (memq 'bolden voices)))))

(ert-deftest emacsvox-org-checkbox-rules-can-distinguish-outcomes ()
  "A rule for checked items leaves the usual cue on unchecking."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (insert "- [ ] Answer\n")
    (goto-char 3)
    (let ((emacsvox-aural-user-rules
           '((:id suppress-checked-cue
              :match (:role org-item :module org :org-checkbox-state checked
                      :legacy-cue button)
              :render (:before (:remove (legacy-cue)))))))
      (dolist (step '(("Checked" nil) ("Unchecked" t)))
        (let ((wire (car (emacsvox-test--org-command-output 'org-toggle-checkbox))))
          (should (equal (emacsvox-test--org-queued-words wire) (list (car step) "Answer")))
          (should (eq (and (string-search "/button." wire) t) (cadr step))))))))

(ert-deftest emacsvox-org-checkbox-repeated-partial ()
  "Requesting the existing partial state must not announce a fresh change."
  (dolist (command '(org-ctrl-c-ctrl-c org-toggle-checkbox))
    (with-temp-buffer
      (emacsvox-test--activate-org-mode #'org-mode)
      (insert "- [-] Answer\n")
      (search-backward "Answer")
      (pcase-let* ((`(,wire ,plans) (emacsvox-test--org-command-output command '(16)))
                   (facts (emacsvox-aural-concrete-plan-facts (car plans))))
        (should (equal (emacsvox-test--org-queued-words wire) '("Partial" "Answer")))
        (should-not (string-search "/button." wire))
        (should (eq (plist-get facts :org-checkbox-state) 'partial))
        (should-not (plist-get facts :events))))))

(ert-deftest emacsvox-org-checkbox-ordinary-review-does-not-announce-toggle ()
  "Do not turn a programmatic edit or ordinary line review into a command result."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (insert "- [ ] Answer\n")
    (goto-char 5)
    (should-not (emacsvox-test--capture-org-submissions (org-toggle-checkbox)))
    (should (equal (buffer-string) "- [X] Answer\n"))
    (let* ((result (emacsvox-test--org-command-output 'emacsvox-speak-line))
           (words (emacsvox-test--org-queued-words (car result))))
      (should (member "Answer" words))
      (should-not (member "Checked" words))
      (should-not (string-search "/button." (car result))))))

(ert-deftest emacsvox-org-owned-semantics-are-registered ()
  "Org roles and operation intent are part of the inspectable contract."
  (dolist
      (semantic
       '(org-content org-item org-paragraph org-agenda-entry org-table
                     org-capture org-edit-buffer org-export
                     org-source-block org-babel-result org-clock org-timer
                     org-link org-action org-checkbox-state
                     org-table-row org-table-column
                     org-table-presentation))
    (should (emacsvox-aural-semantic semantic)))
  (should
   (eq
    (emacsvox-aural-semantic-kind
    (emacsvox-aural-semantic 'org-action))
    'attribute)))

(ert-deftest emacsvox-org-face-presentation-covers-current-org ()
  "Every face provided by the current Org interface has one voice mapping."
  (dolist
      (feature
       '(org-agenda org-clock org-colview org-habit org-indent
                    org-inlinetask org-src org-table ox-beamer))
    (require feature))
  (let* ((mapped (mapcar #'car emacsvox-org--face-voice-map))
         (current
          (seq-filter
           (lambda (face)
             (string-prefix-p "org-" (symbol-name face)))
           (face-list))))
    (should (= (length mapped) (length (delete-dups (copy-sequence mapped)))))
    (should-not (assq 'org-coverlay emacsvox-org--face-voice-map))
    (dolist (face current)
      (should (assq face emacsvox-org--face-voice-map)))))

(ert-deftest emacsvox-org-action-allows-specific-cue-overrides ()
  "A user rule can alter one Org operation without changing other modules."
  (let ((emacsvox-aural-active-scheme 'default)
        (emacsvox-aural-user-rules
         '((:id suppress-org-item-navigation
            :match
            (:role org-item :module org :org-action item-navigation)
            :render (:before (:remove (legacy-cue))))))
        (emacsvox-aural-session-rules nil)
        (emacsvox-aural-buffer-rules nil))
    (should-not
     (emacsvox-aural-render-plan-before
      (emacsvox-aural-resolve-legacy-icon
       'item
       (emacsvox-test--org-context)
       (emacsvox-org--feedback-facts
        'org-item 'focus-entered 'item-navigation))))))

(ert-deftest emacsvox-org-structure-feedback-uses-one-native-submission ()
  "Org structure movement submits its source line and semantic intent once."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (insert "* Start\n* Heading\n")
    (goto-char (point-min))
    (let ((tts-punctuation-mode 'some)
          (ems--interactive-fn-name 'org-next-visible-heading)
          submissions)
      (cl-letf
          (((symbol-function 'emacsvox-aural-submit)
            (lambda (content &rest arguments)
              (push (cons content arguments) submissions))))
        (org-next-visible-heading 1))
      (should (= (length submissions) 1))
      (let ((submission (car submissions)))
        (should (equal (substring-no-properties (car submission))
                       "Heading"))
        (should
         (equal
          (plist-get (cdr submission) :facts)
          '(:role heading :level 1 :visibility expanded
            :events (focus-entered)
            :org-action structure-navigation)))
        (should (eq (plist-get (cdr submission) :module) 'org))
        (should
         (eq (plist-get (cdr submission) :occasion) 'navigation))))))

(ert-deftest emacsvox-org-headings-carry-live-semantic-facts ()
  "Fontified Org headings expose level and refreshed folded-state facts."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (insert "* Parent\nBody\n** Child\n")
    (goto-char (point-min))
    (font-lock-ensure)
    (should (eq emacsvox-aural-module 'org))
    (should
     (equal
      (get-text-property
       (point) emacsvox-aural-facts-property)
      '(:role heading :level 1 :visibility expanded)))
    (org-fold-hide-subtree)
    (emacsvox-org-refresh-aural-heading)
    (should
     (equal
      (get-text-property
       (point) emacsvox-aural-facts-property)
      '(:role heading :level 1 :visibility folded
        :states (folded))))))

(ert-deftest emacsvox-org-navigation-captures-event-and-context ()
  "Heading navigation submits one semantic speech operation."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (insert "* Start\n** Heading\n")
    (goto-char (point-min))
    (let ((ems--interactive-fn-name 'org-next-visible-heading)
          submission)
      (cl-letf
          (((symbol-function 'emacsvox-aural-submit)
            (lambda (content &rest arguments)
              (setq submission (cons content arguments)))))
        (org-next-visible-heading 1))
      (should
       (equal
        (plist-get (cdr submission) :facts)
        '(:role heading :level 2 :visibility expanded
          :events (focus-entered)
          :org-action structure-navigation)))
      (should (eq (plist-get (cdr submission) :module) 'org))
      (should
       (eq (plist-get (cdr submission) :occasion) 'navigation)))))

(ert-deftest emacsvox-org-default-plan-preserves-navigation-output-order ()
  "Explicit Org structure navigation starts its cue before heading content."
  (let ((emacsvox-aural-active-scheme 'default)
        (emacsvox-aural-user-rules nil)
        (emacsvox-aural-session-rules nil)
        (emacsvox-aural-buffer-rules nil))
    (with-temp-buffer
      (emacsvox-test--activate-org-mode #'org-mode)
      (insert "* Heading\n")
      (goto-char (point-min))
      (let* ((facts
              (emacsvox-org-heading-facts
               'focus-entered 'structure-navigation))
             (plan
              (emacsvox-aural-resolve-active
               facts (emacsvox-test--org-context))))
        (should
         (emacsvox-aural-content-style-speak
          (emacsvox-aural-render-plan-content plan)))
        (should-not (emacsvox-aural-render-plan-after plan))
        (should
         (equal
          (mapcar
           (lambda (action)
             (list
              (emacsvox-aural-action-kind action)
              (emacsvox-aural-action-cue action)))
           (emacsvox-aural-render-plan-before plan))
          '((cue large-movement))))))))

(ert-deftest emacsvox-org-heading-navigation-overlays-cue-at-start ()
  "Forward and backward heading commands start one cue with their speech."
  (let ((emacsvox-aural-active-scheme 'default)
        (emacsvox-aural-enabled-feature-fragments nil)
        (emacsvox-aural-user-rules nil)
        (emacsvox-aural-session-rules nil)
        (emacsvox-aural-buffer-rules nil)
        (emacsvox-use-icons t))
    (with-temp-buffer
      (emacsvox-test--activate-org-mode #'org-mode)
      (insert "* First heading with several words\n* Second heading with more words\n")
      (goto-char (point-min))
      (dolist (command '(org-next-visible-heading org-previous-visible-heading))
        (let* ((ems--interactive-fn-name command)
               (runs (emacsvox-test--org-line-runs command 1))
               (envelope (car (emacsvox-aural--build-structured-timeline 1 1 runs)))
               (audio (seq-filter
                       (lambda (action) (equal (plist-get action :type) "audio"))
                       (append (plist-get envelope :actions) nil))))
          (should (org-at-heading-p))
          (should (= (length audio) 1))
          (should (equal (file-name-base (plist-get (car audio) :path))
                         "large-movement"))
          (should (equal (plist-get (car audio) :mode) "overlay"))
          (should (equal (plist-get (car audio) :position)
                         '(:position "span_boundary" :span_id 1 :affinity "before"))))))))

(ert-deftest emacsvox-org-explanation-infers-navigation-and-speaks-options ()
  "Org point help explains the option occasion and multimodal order."
  (let ((emacsvox-aural-active-scheme 'default)
        (emacsvox-aural-enabled-feature-fragments
         '(org-heading-level-labels org-heading-section-cues))
        (emacsvox-aural-user-rules nil)
        (emacsvox-aural-session-rules nil)
        (emacsvox-aural-buffer-rules nil))
    (with-temp-buffer
      (emacsvox-test--activate-org-mode #'org-mode)
      (insert "* Heading\n")
      (goto-char (point-min))
      (emacsvox-org-refresh-aural-heading)
      (pcase-let*
          ((`(,facts ,context)
            (emacsvox-aural-explanation--read-explanation-input nil))
           (explanation (emacsvox-aural-explain facts context))
           (matches
            (mapcar
             (lambda (entry) (plist-get entry :id))
             (emacsvox-aural-explanation-matching-rules explanation)))
           (summary
            (emacsvox-aural-explanation--spoken-explanation explanation)))
        (should (eq (plist-get context :occasion) 'navigation))
        (should
         (equal
          matches
          '(org-heading-1-voice org-fragment-heading-section-cue
            org-fragment-heading-level-label)))
        (should
         (string-match-p
          "Compatibility baseline default" summary))
        (should
         (string-match-p
          (concat
           "Before the content, say Heading 1 once for the object, "
           "then play the section cue once for the object")
          summary))
        (should-not (string-match-p "After the content" summary))))))

(ert-deftest emacsvox-org-feature-fragments-are-optional-built-ins ()
  "Org feature fragments are registered read-only and remain opt-in."
  (dolist
      (fragment
       '(org-heading-level-labels
         org-heading-section-cues
         org-heading-visibility-changes))
    (let ((entry (emacsvox-aural-feature-fragment-entry fragment)))
      (should entry)
      (should (emacsvox-aural-feature-fragment-entry-built-in entry))
      (should
       (eq
        (emacsvox-aural-feature-fragment-entry-collection entry)
        'org))
      (should
       (equal
        (emacsvox-aural-feature-fragment-entry-source entry)
        "emacsvox-aural-provider-org"))
      (should-not
       (emacsvox-aural-feature-fragment-enabled-p fragment))))
  (dolist
      (definition
       '((org-heading-level-labels org-level-three
          org-fragment-heading-level-label)
         (org-heading-visibility-changes org-level-two-folded
          org-fragment-heading-folded)))
    (let ((example
           (emacsvox-aural-feature-fragment-example
            (nth 0 definition) (nth 1 definition))))
      (should example)
      (should
       (eq
        (emacsvox-aural-feature-fragment-example-rule example)
        (nth 2 definition)))
      (should
       (equal
        (emacsvox-aural-feature-fragment-example-source example)
        "emacsvox-aural-provider-org")))))

(ert-deftest emacsvox-org-feature-fragments-compose-with-the-base-scheme ()
  "Optional Org features add to rather than replace inherited presentation."
  (let ((emacsvox-aural-active-scheme 'default)
        (emacsvox-aural-enabled-feature-fragments
         '(org-heading-level-labels org-heading-section-cues))
        (emacsvox-aural-user-rules nil)
        (emacsvox-aural-session-rules nil)
        (emacsvox-aural-buffer-rules nil))
    (let* ((facts
            '(:role heading :level 3 :visibility expanded
              :events (focus-entered) :content "Title"))
           (context
            '(:module org :mode org-mode
              :mode-lineage (org-mode outline-mode)
              :occasion navigation))
           (plan (emacsvox-aural-resolve-active facts context))
           (explanation (emacsvox-aural-explain facts context))
           (level-rule
            (cl-find
             'org-fragment-heading-level-label
             (emacsvox-aural-explanation-matching-rules explanation)
             :key (lambda (entry) (plist-get entry :id))))
           (concrete (emacsvox-aural-compile-plan plan facts context)))
      (should
       (equal
        (mapcar
         #'emacsvox-aural-action-id
         (emacsvox-aural-render-plan-before plan))
        '(org-fragment-heading-level-label-action
          org-fragment-heading-section-cue-action)))
      (should
       (eq (emacsvox-aural-content-style-voice
            (emacsvox-aural-render-plan-content plan)) 'heading-3))
      (should
       (equal
        (emacsvox-aural-concrete-action-text
         (car (emacsvox-aural-concrete-plan-before concrete)))
        "Heading 3"))
      (should (eq (plist-get level-rule :origin) 'fragment))
      (should
       (equal
        (plist-get level-rule :source)
        "emacsvox-aural-provider-org")))))

(ert-deftest emacsvox-org-structure-navigation-owns-movement-cue ()
  "Arrow movement shares heading labels but reserves the cue for Org commands."
  (let ((emacsvox-aural-active-scheme 'default)
        (emacsvox-aural-enabled-feature-fragments
         '(org-heading-level-labels))
        (emacsvox-aural-user-rules nil)
        (emacsvox-aural-session-rules nil)
        (emacsvox-aural-buffer-rules nil))
    (with-temp-buffer
      (emacsvox-test--activate-org-mode #'org-mode)
      (insert "** Heading\n")
      (goto-char (point-min))
      (font-lock-ensure)
      (let ((ems--interactive-fn-name 'next-line)
            (line-move-visual nil)
            (visual-line-mode nil)
            plans)
        (cl-letf
            (((symbol-function 'tts-speak)
              (lambda (text)
                (let ((prepared
                       (if
                           (emacsvox-aural-concrete-plan-at 0 text)
                           text
                         (emacsvox-aural-prepare-text text))))
                  (push
                   (emacsvox-aural-concrete-plan-at 0 prepared)
                   plans)))))
          (emacsvox--advice-next-line-after)
          (emacsvox-org-speak-line-semantically
           'navigation 'focus-entered 'structure-navigation))
        (should (= (length plans) 2))
        (dolist (plan plans)
          (should
           (eq
            (plist-get
             (emacsvox-aural-concrete-plan-context plan)
             :occasion)
            'navigation))
          (should
           (equal
            (mapcar
             #'emacsvox-aural-concrete-action-text
             (seq-filter
              (lambda (action)
                (eq (emacsvox-aural-concrete-action-kind action) 'speech))
              (emacsvox-aural-concrete-plan-before plan)))
            '("Heading 2"))))
        (should
         (equal
          (delq nil (mapcar
                     #'emacsvox-aural-concrete-action-cue
                     (emacsvox-aural-concrete-plan-before (nth 0 plans))))
          '(large-movement)))
        (should-not
         (cl-some #'emacsvox-aural-concrete-action-cue
                  (emacsvox-aural-concrete-plan-before (nth 1 plans))))
        (should-not
         (emacsvox-aural-concrete-plan-after (nth 0 plans)))
        (should-not
         (emacsvox-aural-concrete-plan-after (nth 1 plans)))))))

(ert-deftest emacsvox-org-mixed-face-heading-has-one-object-presentation ()
  "A fontified Org heading does not repeat semantic feedback per face run."
  (let ((emacsvox-aural-active-scheme 'default)
        (emacsvox-aural-enabled-feature-fragments
         '(org-heading-level-labels org-heading-section-cues))
        (emacsvox-aural-user-rules nil)
        (emacsvox-aural-session-rules nil)
        (emacsvox-aural-buffer-rules nil)
        (voice-lock-mode t))
    (with-temp-buffer
      (emacsvox-test--activate-org-mode #'org-mode)
      (insert "** TODO Mixed heading :tag:\n")
      (goto-char (point-min))
      (font-lock-ensure)
      (emacsvox-org-refresh-aural-heading)
      (let* ((text
              (buffer-substring
               (line-beginning-position) (line-end-position)))
             (prepared
              (let ((emacsvox-aural-submission-context
                     (emacsvox-test--org-context 'navigation)))
                (emacsvox-aural-prepare-text text)))
             (position 0)
             plans)
        (while (< position (length prepared))
          (push
           (emacsvox-aural-concrete-plan-at position prepared)
           plans)
          (setq
           position
           (next-single-property-change
            position emacsvox-aural-concrete-plan-property
            prepared (length prepared))))
        (setq plans (nreverse plans))
        (should (> (length plans) 1))
        (should
         (equal
          (mapcan
           (lambda (plan)
             (mapcar
              #'emacsvox-aural-concrete-action-text
              (cl-remove-if-not
               (lambda (action)
                 (eq
                  (emacsvox-aural-concrete-action-kind action)
                  'speech))
               (emacsvox-aural-concrete-plan-before plan))))
           plans)
          '("Heading 2")))
        (should
         (=
          (cl-count
           'org-fragment-heading-section-cue-action
           (mapcan
            (lambda (plan)
              (mapcar
               #'emacsvox-aural-concrete-action-id
               (emacsvox-aural-concrete-plan-before plan)))
            plans))
          1))))))

(ert-deftest emacsvox-org-visibility-fragment-speaks-level-and-new-state ()
  "The optional visibility fragment renders folded and opened wording."
  (let ((emacsvox-aural-active-scheme 'default)
        (emacsvox-aural-enabled-feature-fragments
         '(org-heading-visibility-changes))
        (emacsvox-aural-user-rules nil)
        (emacsvox-aural-session-rules nil)
        (emacsvox-aural-buffer-rules nil)
        (context
         '(:module org :mode org-mode
           :mode-lineage (org-mode outline-mode)
           :occasion state-change)))
    (dolist
        (case
         '((folded (folded) "Heading 3 is now folded")
           (expanded nil "Heading 3 is now opened")))
      (let* ((visibility (nth 0 case))
             (states (nth 1 case))
             (expected (nth 2 case))
             (facts
              (append
               (list
                :role 'heading
                :level 3
                :visibility visibility)
               (when states (list :states states))
               '(:events (state-changed) :org-action visibility-changed
                 :content "Title")))
             (plan (emacsvox-aural-resolve-active facts context))
             (concrete
              (emacsvox-aural-compile-plan plan facts context)))
        (should
         (equal
          (mapcar
           #'emacsvox-aural-concrete-action-text
           (emacsvox-aural-concrete-plan-after concrete))
          (list expected)))))))

(ert-deftest emacsvox-org-presentation-options-queue-one-concrete-plan ()
  "Queue the level and cues before speaking the title in its heading voice."
  (let* ((emacsvox-aural-active-scheme 'default)
         (emacsvox-aural-voice-palette-override 'acss-default)
         (emacsvox-aural-enabled-feature-fragments
          '(org-heading-level-labels org-heading-section-cues))
         (emacsvox-aural-user-rules nil)
         (emacsvox-aural-session-rules nil)
         (emacsvox-aural-buffer-rules nil)
         (emacsvox-use-icons t)
         (facts
          '(:role heading :level 1 :events (focus-entered)
            :org-action structure-navigation
            :content "Title"))
         (context
          '(:module org :mode org-mode
            :mode-lineage (org-mode outline-mode)
            :occasion navigation))
         (tts-voice-capabilities-function
          (lambda () '(:adapter test :dimensions (average-pitch))))
         (voice-setup--generated-acss-table (make-hash-table :test #'eq))
         (voice-commands (make-hash-table :test #'eq))
         events)
    (cl-letf
        (((symbol-function 'tts-define-voice-from-acss)
          (lambda (voice style)
            (puthash voice (format "PITCH %s" (acss-average-pitch style))
                     voice-commands)))
         ((symbol-function 'tts-voice-defined-p)
          (lambda (voice) (gethash voice voice-commands)))
         ((symbol-function 'tts-get-voice-command)
          (lambda (voice) (gethash voice voice-commands)))
         ((symbol-function 'tts-voice-reset-code)
          (lambda () "RESET"))
         ((symbol-function 'tts--protocol-queue-code)
          (lambda (code) (push (list 'code code) events)))
         ((symbol-function 'tts--protocol-queue-text)
          (lambda (text) (push (list 'text text) events)))
         ((symbol-function 'emacsvox-queue-resource)
          (lambda (resource)
            (push (list 'cue (file-name-base resource)) events))))
      (emacsvox-aural-queue-concrete-plan
       (emacsvox-aural-compile-plan
        (emacsvox-aural-resolve-active facts context)
        facts context)))
    (should
     (equal
      (nreverse events)
      '((text "Heading 1")
        (cue "large-movement")
        (cue "section")
        (code "RESET")
        (code "PITCH 3")
        (text "Title")
        (code "RESET"))))))

(ert-deftest emacsvox-org-user-overrides-cover-every-context-axis ()
  "Org headings honor global, mode, derived-mode, module, and buffer rules."
  (should
   (eq
    (emacsvox-test--org-resolved-voice
     #'org-mode
     '((:id org-test-global
        :match (:role heading)
        :render (:content (:voice animate)))))
    'animate))
  (should
   (eq
    (emacsvox-test--org-resolved-voice
     #'org-mode
     '((:id org-test-mode
        :match (:role heading :mode org-mode)
        :render (:content (:voice bolden)))))
    'bolden))
  (should
   (eq
    (emacsvox-test--org-resolved-voice
     #'emacsvox-test-org-derived-mode
     '((:id org-test-derived
        :match (:role heading :mode emacsvox-test-org-derived-mode)
        :render (:content (:voice lighten)))))
    'lighten))
  (should
   (eq
    (emacsvox-test--org-resolved-voice
     #'org-mode
     '((:id org-test-module
        :match (:role heading :module org)
        :render (:content (:voice smoothen)))))
    'smoothen))
  (should
   (eq
    (emacsvox-test--org-resolved-voice
     #'org-mode nil
     '((:id org-test-buffer
        :match (:role heading)
        :render (:content (:voice monotone)))))
    'monotone)))

(ert-deftest emacsvox-org-paragraph-feedback-is-one-native-submission ()
  "Org paragraph movement submits the paragraph with one leading cue."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (insert "* Start\nFirst paragraph.\n\nSecond paragraph.\n")
    (goto-char (point-min))
    (let ((ems--interactive-fn-name 'org-forward-paragraph)
          submission)
      (cl-letf
          (((symbol-function 'emacsvox-aural-submit)
            (lambda (content &rest arguments)
              (setq submission (cons content arguments)))))
        (org-forward-paragraph 1))
      (should
       (equal
        (string-trim-right
         (substring-no-properties (car submission)))
        "First paragraph."))
      (should
       (equal
        (plist-get (cdr submission) :facts)
        '(:role org-paragraph :events (focus-entered)
          :org-action paragraph-navigation)))
      (let ((action
             (car
              (plist-get
               (cdr submission) :compatibility-actions))))
        (should
         (eq
          (emacsvox-aural-compatibility-action-value action)
          'paragraph))
        (should
         (eq
          (emacsvox-aural-compatibility-action-phase action)
          'before))))))

(ert-deftest emacsvox-org-cycle-keeps-table-feedback-unconditional ()
  "Direct and interactive cycling both call the selected reader once."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (insert "| Blue | North |\n| Gold | South |\n")
    (goto-char (point-min))
    (search-forward "Blu")
    (let* ((ems--interactive-fn-name nil)
           (calls 0)
           (emacsvox-org-table-after-movement-function
            (lambda ()
              (cl-incf calls)
              (emacsvox-org-table-speak-current-element))))
      (dolist (sample '(("TAB" "North" 2) ("<backtab>" "Blue" 1)))
        (pcase-let* ((`(,key ,word ,column) sample)
                     (command (key-binding (kbd key)))
                     (output (emacsvox-test--org-command-output command))
                     (wire (car output))
                     (facts (emacsvox-aural-concrete-plan-facts (caadr output))))
          (should (= 1 calls))
          (should (= 1 (cl-count "s" (split-string wire "\n") :test #'equal)))
          (should (string-search word wire))
          (should (= column (org-table-current-column)))
          (should (= column (plist-get facts :org-table-column)))
          (should (eq 'table-navigation (plist-get facts :org-action)))
          (setq calls 0)))
      (let ((tts-quiet t)) (org-cycle))
      (should (= 1 calls))
      (should (= 2 (org-table-current-column))))))

(ert-deftest emacsvox-org-cycle-nontable-feedback-is-target-aware ()
  "Only matching interactive non-table cycling submits the line."
  (with-temp-buffer
    (insert "Body")
    (goto-char (point-min))
    (let ((ems--interactive-fn-name 'org-shifttab)
          submissions)
      (cl-letf (((symbol-function 'org-at-table-p)
                 (lambda (&rest _) nil))
                ((symbol-function 'emacsvox-aural-submit)
                 (lambda (content &rest arguments)
                   (push (cons content arguments) submissions))))
        (emacsvox--advice-org-cycle-around #'ignore)
        (emacsvox--advice-org-shifttab-around #'ignore))
      (should (= (length submissions) 1))
      (should
       (equal
        (plist-get (cdar submissions) :facts)
        '(:role org-content :events (state-changed)))))))

(ert-deftest emacsvox-org-cycle-submits-explicit-visibility-change ()
  "Check the actual fold, facts and words after each interactive command."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (insert "* Parent\nBody\n** Child\nText\n")
    (goto-char (point-min))
    (font-lock-ensure)
    (let ((emacsvox-aural-enabled-feature-fragments '(org-heading-visibility-changes))
          (emacsvox-speak-messages nil)
          (org-cycle-global-status nil) (org-cycle-subtree-status nil))
      (dolist (step '((org-cycle nil folded)
                      (org-cycle nil expanded)
                      (org-shifttab 1 folded)
                      (org-shifttab 1 folded)
                      (org-fold-show-subtree nil expanded)
                      (org-fold-show-subtree nil expanded)
                      (org-ctrl-c-tab nil expanded)))
        (ert-info ((format "%S" step))
          (pcase-let* ((`(,command ,prefix ,expected) step)
                       (before (emacsvox-org-heading-folded-p))
                       (`(,wire ,plans) (emacsvox-test--org-command-output command prefix))
                       (words (emacsvox-test--org-queued-words wire))
                       (folded (emacsvox-org-heading-folded-p))
                       (plan (car plans))
                       (facts (emacsvox-aural-concrete-plan-facts plan))
                       (context (emacsvox-aural-concrete-plan-context plan)))
            (should (eq (if folded 'folded 'expanded) expected))
            (should (eq (plist-get facts :role) 'heading))
            (should (= (plist-get facts :level) 1))
            (should (eq (plist-get facts :visibility) expected))
            (should (eq (plist-get context :module) 'org))
            (should (member "Parent" words))
            (if (eq before folded)
                (progn
                  (should-not (member "now" words))
                  (if (eq command 'org-ctrl-c-tab)
                      ;; Only the body changed.  The heading remains open.
                      (progn
                        (should (string-search "Children" wire))
                        (should (equal (plist-get facts :events) '(state-changed)))
                        (should-not (plist-get facts :org-action))
                        (should (eq (plist-get context :occasion) 'state-change)))
                    (should-not (plist-get facts :events))
                    (should (eq (plist-get context :occasion) 'inspection))))
              (should (equal (last words 5)
                             (list "Heading" "1" "is" "now" (if folded "folded" "opened"))))
              (should (= 1 (cl-count "Heading" words :test #'equal)))
              (should (equal (plist-get facts :events) '(state-changed)))
              (should (eq (plist-get facts :org-action) 'visibility-changed))
              (should (eq (plist-get context :occasion) 'state-change)))))))))

(ert-deftest emacsvox-org-visibility-fragment-ignores-other-heading-edits ()
  "Task and priority changes should never claim to open or fold the heading."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (insert "* TODO Work\nBody\n** Child\n")
    (goto-char (point-min))
    (font-lock-ensure)
    (let ((emacsvox-aural-enabled-feature-fragments '(org-heading-visibility-changes))
          (emacsvox-speak-messages nil) (org-use-fast-todo-selection nil)
          (org-log-done nil))
      (dolist (step '((org-todo 2) (org-shiftup nil) (org-todo 1)))
        (when (eq (cadr step) 1) (org-fold-hide-subtree))
        (let* ((before (emacsvox-org-heading-folded-p))
               (output (apply #'emacsvox-test--org-command-output step))
               (words (emacsvox-test--org-queued-words (car output))))
          (should (eq before (emacsvox-org-heading-folded-p)))
          (should words)
          (should-not (member "now" words))
          (should-not (member "Heading" words)))))))

(ert-deftest emacsvox-org-agenda-table-advice-is-directly-registered ()
  "Org agenda and table advice uses native advice directly."
  (should (advice-member-p #'emacsvox--advice-org-table-previous-row-around
                           'org-table-previous-row))
  (dolist (target '(org-agenda-forward-block org-agenda-backward-block
                    org-agenda-show-and-scroll-up org-agenda-show-scroll-down
                    org-agenda-show org-agenda-show-mouse))
    (should (advice-member-p (intern (format "emacsvox--advice-%s-around" target)) target)))
  (dolist (target emacsvox-test--org-agenda-table-after-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (should (fboundp target))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-org-timestamp-feedback-is-target-aware ()
  "Only the matching timestamp command submits one complete presentation."
  (let ((system-time-locale "C") submissions)
    (with-temp-buffer
      (emacsvox-test--activate-org-mode #'org-mode)
      (insert "<2026-07-23 Thu>")
      (goto-char 10)
      (cl-letf
          (((symbol-function 'emacsvox-aural-submit)
            (lambda (content &rest arguments)
              (push (cons content arguments) submissions))))
        (org-timestamp-down)
        (should-not submissions)
        (call-interactively #'org-timestamp-up)))
    (should (= (length submissions) 1))
    (let* ((submission (car submissions))
           (arguments (cdr submission))
           (action (car (plist-get arguments :compatibility-actions))))
      (should (equal (car submission) "<2026-07-23 Thu>"))
      (should
       (equal
        (plist-get arguments :facts)
        '(:role org-content :events (object-changed)
          :org-action timestamp-changed)))
      (should (eq (plist-get arguments :module) 'org))
      (should (eq (plist-get arguments :occasion) 'edit))
      (should
       (eq
        (emacsvox-aural-compatibility-action-value action)
        'select-object))
      (should
       (eq
        (emacsvox-aural-compatibility-action-phase action)
        'before)))))

(ert-deftest emacsvox-org-timestamp-native-plan-resolves-cue-once ()
  "Timestamp speech and its compatibility cue share one resolved object."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (insert "<2026-07-22 Wed>")
    (goto-char 10)
    (let ((system-time-locale "C") prepared)
      (cl-letf
          (((symbol-function 'tts-speak)
            (lambda (text) (setq prepared text)))
           ((symbol-function 'emacsvox-icon)
            (lambda (&rest _)
              (ert-fail "Native timestamp feedback called legacy icon transport"))))
        (call-interactively #'org-timestamp-up))
      (let* ((plan (emacsvox-aural-concrete-plan-at 0 prepared))
             (before (emacsvox-aural-concrete-plan-before plan)))
        (should
         (equal
          (substring-no-properties prepared)
          "<2026-07-23 Thu>"))
        (should
         (= 1
            (cl-count
             'select-object before
             :key #'emacsvox-aural-concrete-action-cue)))
        (should
         (equal
          (plist-get
           (emacsvox-aural-concrete-plan-facts plan)
           :events)
          '(object-changed)))
        (should
         (natnump
          (plist-get
           (emacsvox-aural-concrete-plan-context plan)
           :presentation-transaction-id)))))))

(ert-deftest emacsvox-org-calendar-feedback-remains-unconditional ()
  "Calendar expression results submit even outside an interactive call."
  (let ((ems--interactive-fn-name nil)
        (org-ans2 "Thursday")
        submissions)
    (setq submissions
          (emacsvox-test--capture-org-submissions
            (emacsvox--advice-org-eval-in-calendar-after)))
    (should (= (length submissions) 1))
    (should (equal (caar submissions) "Thursday"))
    (should
     (equal
      (plist-get (cdar submissions) :facts)
      '(:role org-content :events (focus-entered)
        :org-action calendar-evaluated)))
    (should (eq (plist-get (cdar submissions) :occasion) 'inspection))))

(ert-deftest emacsvox-org-clock-timer-advice-is-directly-registered ()
  "Every covered Org clock and timer command has its named quiet adapter."
  (dolist (target emacsvox-test--org-clock-timer-around-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-around" target))))
      (should (fboundp target))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-org-clock-lifecycle-preserves-message-once ()
  "An interactive clock result keeps Org's message under semantic ownership."
  (let ((ems--interactive-fn-name 'org-clock-in)
        (emacsvox-speak-messages t)
        (messages '("Before" "Clock starts at 09:30"))
        message-state
        submissions)
    (cl-letf
        (((symbol-function 'current-message)
          (lambda () (pop messages)))
         ((symbol-function 'emacsvox-aural-submit)
          (lambda (content &rest arguments)
            (push (cons content arguments) submissions))))
      (emacsvox--advice-org-clock-in-around
       (lambda (&rest _)
         (setq message-state emacsvox-speak-messages))))
    (should-not message-state)
    (should (= (length submissions) 1))
    (should (equal (caar submissions) "Clock starts at 09:30"))
    (should
     (equal
      (plist-get (cdar submissions) :facts)
      '(:role org-clock :events (state-changed)
        :org-action clock-started)))
    (should (eq (plist-get (cdar submissions) :occasion) 'state-change))))

(ert-deftest emacsvox-org-clock-navigation-speaks-destination ()
  "Clock navigation submits its destination instead of a generic message."
  (with-temp-buffer
    (insert "* Clocked task")
    (goto-char (point-min))
    (let ((ems--interactive-fn-name 'org-clock-goto)
          submissions)
      (cl-letf
          (((symbol-function 'emacsvox-aural-submit)
            (lambda (content &rest arguments)
              (push (cons content arguments) submissions))))
        (emacsvox--advice-org-clock-goto-around
         (lambda (&rest _))))
      (should (= (length submissions) 1))
      (should (equal (caar submissions) "* Clocked task"))
      (should
       (equal
        (plist-get (cdar submissions) :facts)
        '(:role org-clock :events (focus-entered)
          :org-action clock-navigation)))
      (should (eq (plist-get (cdar submissions) :occasion) 'navigation)))))

(ert-deftest emacsvox-org-link-refile-advice-is-directly-registered ()
  "Every covered Org link and refile command has its named quiet adapter."
  (dolist (target emacsvox-test--org-link-refile-around-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-around" target))))
      (should (or (fboundp target)
                  ;; These commands arrived with Org 9.8 in Emacs 31.
                  (and (version< (org-version) "9.8")
                       (memq target '(org-link-preview org-link-preview-refresh)))))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-org-internal-link-presents-destination ()
  "An internal link submits its Org destination exactly once."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (insert "[[*Target]]\n* Target\nDestination\n")
    (goto-char (point-min))
    (let ((tts-punctuation-mode 'some)
          (ems--interactive-fn-name 'org-open-at-point)
          submissions)
      (cl-letf
          (((symbol-function 'emacsvox-aural-submit)
            (lambda (content &rest arguments)
              (push (cons content arguments) submissions))))
        (emacsvox--advice-org-open-at-point-around
         (lambda (&rest _)
           (search-forward "* Target")
           (beginning-of-line))))
      (should (= (length submissions) 1))
      (should (equal (caar submissions) "Target"))
      (should
       (equal
        (plist-get (cdar submissions) :facts)
        '(:role org-link :events (focus-entered)
          :org-action link-opened)))
      (should (eq (plist-get (cdar submissions) :occasion) 'navigation)))))

(ert-deftest emacsvox-org-external-link-cues-transition-once ()
  "A link that changes buffers cues opening without claiming destination text."
  (let ((source (generate-new-buffer " *Org link source*"))
        (destination (generate-new-buffer " *Org link destination*"))
        text-submissions
        action-submissions)
    (unwind-protect
        (with-current-buffer source
          (insert "[[file:destination]]")
          (goto-char (point-min))
          (let ((ems--interactive-fn-name 'org-open-at-point))
            (cl-letf
                (((symbol-function 'emacsvox-aural-submit)
                  (lambda (content &rest arguments)
                    (push (cons content arguments) text-submissions)))
                 ((symbol-function 'emacsvox-aural-submit-actions)
                  (lambda (&rest arguments)
                    (push arguments action-submissions))))
              (emacsvox--advice-org-open-at-point-around
               (lambda (&rest _) (set-buffer destination))))))
      (kill-buffer destination)
      (kill-buffer source))
    (should-not text-submissions)
    (should (= (length action-submissions) 1))
    (let ((submission (car action-submissions)))
      (should
       (equal
        (plist-get submission :facts)
        '(:role org-link :events (focus-entered)
          :org-action link-opened)))
      (should (eq (plist-get submission :module) 'org))
      (should (eq (plist-get submission :occasion) 'navigation))
      (let ((action (car (plist-get submission :compatibility-actions))))
        (should
         (eq
          (emacsvox-aural-compatibility-action-value action)
          'open-object))))))

(defun emacsvox-test--org-with-tasks (agenda check &optional text)
  "Run CHECK with a disposable Org file containing TEXT, optionally from its AGENDA."
  (let* ((file (make-temp-file "tasks-" nil ".org"
                              (or text "* TODO Apples\n* TODO Bananas\n* Destination\n")))
         (org-agenda-files (list file))
         (org-agenda-buffer-tmp-name (generate-new-buffer-name " *Agenda*"))
         (org-agenda-window-setup 'current-window)
         (org-agenda-follow-mode nil)
         (org-agenda-sorting-strategy '((todo category-keep)))
         (org-agenda-sticky nil)
         (org-mode-hook (remq #'emacsvox-org-mode-setup (copy-sequence org-mode-hook)))
         (org-bookmark-names-plist nil)
         (org-log-refile nil)
         (org-clock-hd-marker (make-marker))
         (org-refile-keep nil)
         (org-refile-cache nil)
         (org-refile-markers nil)
         (org-refile-history nil)
         (org-mark-ring (let ((ring (list (make-marker) (make-marker))))
                          (setcdr (cdr ring) ring) ring))
         (org-mark-ring-last-goto nil)
         (org-after-refile-insert-hook nil)
         (kill-ring nil) (kill-ring-yank-pointer nil)
         (interprogram-cut-function nil)
         (tts-punctuation-mode 'none)
         (tts-quiet t)
         (source (find-file-noselect file)))
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer source)
          (when agenda (org-todo-list))
          (goto-char 1)
          (search-forward "Apples")
          (beginning-of-line)
          (funcall check source))
      (when (get-buffer org-agenda-buffer-tmp-name) (kill-buffer org-agenda-buffer-tmp-name))
      (when (buffer-live-p source)
        (with-current-buffer source (set-buffer-modified-p nil) (kill-buffer)))
      (delete-file file))))

(ert-deftest emacsvox-org-refile-cache-clear-repeats-without-a-move ()
  "Every deliberate cache clear gets the same words, even on an empty cache."
  (dolist (agenda '(nil t))
    (emacsvox-test--org-with-tasks
     agenda
     (lambda (source)
       (let ((cached (point-marker)))
         (setq org-refile-markers (list cached))
         (dolist (prefix '(0 (64) 0))
           (pcase-let* ((`(,wire ,plans)
                         (emacsvox-test--org-command-output (key-binding (kbd "C-c C-w")) prefix))
                        (facts (emacsvox-aural-concrete-plan-facts (car plans))))
             (should-not (marker-buffer cached))
             (should-not (buffer-modified-p source))
             (should (equal (emacsvox-test--org-queued-words wire)
                            '("Refile" "cache" "has" "been" "cleared")))
             (should-not (string-search "/yank-object." wire))
             (should (eq (plist-get facts :org-action) 'refile-cache-cleared))
             (should-not (memq 'object-changed (plist-get facts :events))))))))))

(ert-deftest emacsvox-org-refile-visits-the-displayed-heading ()
  "A visit can leave the agenda current behind the selected window."
  (dolist (step '((org-refile (4)) (org-refile-reverse (16)) (org-refile 2)
                  (org-refile-goto-last-stored nil) (org-agenda-refile (16)) (org-agenda-refile 2)))
    (ert-info ((format "%S" step))
      (emacsvox-test--org-with-tasks
       (eq (car step) 'org-agenda-refile)
       (lambda (source)
         (let* ((org-bookmark-names-plist '(:last-refile "Latest"))
                (bookmark-alist nil) (bookmark-save-flag nil)
                (bookmark-default-file (concat (buffer-file-name source) ".bookmarks"))
                (target (with-current-buffer source
                          (save-excursion
                            (goto-char (point-max))
                            (search-backward "* Destination")
                            (bookmark-set "Latest")
                            (list "Destination" buffer-file-name "" (point))))))
           (cl-letf (((symbol-function 'org-refile-get-location) (lambda (&rest _) target)))
             (pcase-let* ((`(,wire ,plans) (apply #'emacsvox-test--org-command-output step))
                          (facts (emacsvox-aural-concrete-plan-facts (car plans))))
               (should-not (buffer-modified-p source))
               (should (eq source (window-buffer)))
               ;; With 2 but no clock, Agenda restores the source's old point.
               (unless (equal step '(org-agenda-refile 2))
                 (should (= (window-point) (nth 3 target))))
               (should (equal (emacsvox-test--org-queued-words wire)
                              (if (= (window-point) 1) '("TODO" "Apples") '("Destination"))))
               (should (string-search "/large-movement." wire))
               (should-not (string-search "/yank-object." wire))
               (should (eq (plist-get facts :org-action) 'refile-target))
               (should (memq 'focus-entered (plist-get facts :events)))))))))))

(ert-deftest emacsvox-org-agenda-refile-visit-keeps-the-agenda ()
  "C-u C-c C-w visits the chosen heading without deleting or refreshing rows."
  (emacsvox-test--org-with-tasks
   t
   (lambda (source)
     (org-agenda-bulk-mark)
     (let* ((agenda (current-buffer))
            (tick (buffer-chars-modified-tick))
            (marks (copy-sequence org-agenda-bulk-marked-entries))
            (target (with-current-buffer source
                      (goto-char 1)
                      (save-excursion
                        (search-forward "Destination")
                        (list "Destination" buffer-file-name "" (line-beginning-position)))))
            (unread-command-events (list ?\r)))
       (should marks)
       (cl-letf (((symbol-function 'org-refile-get-location)
                  (lambda (prompt buffer &rest _)
                    (should (equal prompt "Goto"))
                    (should (eq buffer source))
                    target)))
         (pcase-let* ((`(,wire ,plans)
                       (emacsvox-test--org-command-output (key-binding (kbd "C-c C-w")) '(4)))
                      (facts (emacsvox-aural-concrete-plan-facts (car plans))))
           (should (eq (window-buffer) source))
           (should (= (window-point) (nth 3 target)))
           (should-not (buffer-modified-p source))
           (with-current-buffer agenda
             (should (= tick (buffer-chars-modified-tick)))
             (should (equal marks org-agenda-bulk-marked-entries)))
           (should (equal (emacsvox-test--org-queued-words wire) '("Destination")))
           (should (string-search "/large-movement." wire))
           (should-not (string-search "/yank-object." wire))
           (should (eq (plist-get facts :org-action) 'refile-target))))))))

(ert-deftest emacsvox-org-agenda-refile-visit-requires-an-entry ()
  "A visit on the agenda header still gives Org's own error."
  (emacsvox-test--org-with-tasks
   t
   (lambda (source)
     (goto-char (point-min))
     (should-error (emacsvox-test--org-command-output 'org-agenda-refile '(4)) :type 'user-error)
     (should-not (buffer-modified-p source)))))

(ert-deftest emacsvox-org-refile-completion-matches-the-insertion ()
  "Verify moves, copies and a running clock against real source and target text."
  (dolist (step '((org-refile nil refile-completed) (org-refile 2 refile-completed)
                  (org-refile-copy nil refile-copied) (org-refile 3 refile-copied)
                  (org-agenda-refile nil agenda-entry-refiled) (org-agenda-refile 3 refile-copied)))
    (ert-info ((format "%S" step))
      (emacsvox-test--org-with-tasks
       (eq (car step) 'org-agenda-refile)
       (lambda (source)
         (let* ((copy (eq (nth 2 step) 'refile-copied))
                (target (with-current-buffer source
                          (save-excursion
                            (goto-char (point-max))
                            (search-backward "* Destination")
                            (when (eq (cadr step) 2) (set-marker org-clock-hd-marker (point)))
                            (list "Destination" buffer-file-name "" (point))))))
           (cl-letf (((symbol-function 'org-refile-get-location) (lambda (&rest _) target)))
             (pcase-let* ((`(,wire ,plans ,history)
                           (emacsvox-test--org-command-output (car step) (cadr step) t))
                          (words (emacsvox-test--org-queued-words wire)))
               (with-current-buffer source
                 (should (string-suffix-p "* Destination\n** TODO Apples\n" (buffer-string)))
                 (should (eq (string-prefix-p "* TODO Apples" (buffer-string)) copy)))
               (should (equal words (list (if copy "Copied" "Refiled") "to" "Destination")))
               (should (string-search "/yank-object." wire))
               (should (= 1 (length history)))
               (dolist (plan plans)
                 (let ((facts (emacsvox-aural-concrete-plan-facts plan)))
                   (should (eq (plist-get facts :org-action) (nth 2 step)))
                   (should (memq 'object-changed (plist-get facts :events)))))))))))))

(ert-deftest emacsvox-org-refile-keeps-the-selection-and-the-clipboard ()
  "Move the selected entry, independent of the clipboard and copy filters."
  (dolist (operation '(move copy region))
    (dolist (filter '(refuse transform plain imported))
      (ert-info ((format "%s with %s" operation filter))
        (emacsvox-test--org-with-tasks
         nil
         (lambda (_)
           (let* ((target (save-excursion
                            (search-forward "* Orchard")
                            (list "Orchard" buffer-file-name "" (match-beginning 0))))
                  (kill-ring (list "* Lemon\n")) (kill-ring-yank-pointer kill-ring)
                  (org-subtree-clip (car kill-ring))
                  (voice-lock-mode t) (transient-mark-mode t)
                  (save-interprogram-paste-before-kill nil)
                  (calls 0)
                  (interprogram-cut-function (lambda (&rest _) (cl-incf calls)))
                  (interprogram-paste-function
                   (and (eq filter 'imported) (lambda () (cl-incf calls) "* Orange\n")))
                  (kill-transform-function
                   (pcase filter
                     ('refuse (lambda (_) nil))
                     ('transform (lambda (_) "* Plum\n"))
                     ('plain #'substring-no-properties))))
             (save-excursion
               (search-forward "Apples")
               (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)
               (search-forward "Stem")
               (overlay-put (make-overlay (match-beginning 0) (point)) 'personality 'inaudible))
             (when (eq operation 'region)
               (push-mark (save-excursion (search-forward "* Berry") (match-beginning 0)) t t))
             (cl-letf (((symbol-function 'org-refile-get-location) (lambda (&rest _) target)))
               (emacsvox-test--org-command-output #'org-refile (and (eq operation 'copy) 3)))
             (should (equal (buffer-substring-no-properties (point-min) (point-max))
                            (concat (when (eq operation 'copy) "* TODO Apples\nStem\n")
                                    (unless (eq operation 'region) "* Citrus\n")
                                    "* Berry\n* Orchard\n** TODO Apples\nStem\n"
                                    (when (eq operation 'region) "** Citrus\n"))))
             (goto-char (point-min))
             (search-forward "* Orchard")
             (search-forward "Apples")
             (should (eq (emacsvox-aural--word-protection (match-beginning 0) (point)) 'hidden))
             (search-forward "Stem")
             (should (emacsvox-speak--muted-character-p (1- (point))))
             (should-not (emacsvox-speak--muted-character-p (point)))
             (should (zerop calls))
             (should (equal kill-ring '("* Lemon\n")))
             (should (eq kill-ring-yank-pointer kill-ring))
             (should (equal org-subtree-clip (car kill-ring)))))
         "* TODO Apples\nStem\n* Citrus\n* Berry\n* Orchard\n")))))

(ert-deftest emacsvox-org-refile-allows-a-copy-in-the-insertion-hook ()
  "A deliberate copy after the move still sets the next subtree to paste."
  (emacsvox-test--org-with-tasks
   nil
   (lambda (_)
     (let* ((target (save-excursion
                      (search-forward "* Destination")
                      (list "Destination" buffer-file-name "" (match-beginning 0))))
            (kill-ring (list "* Lemon\n")) (kill-ring-yank-pointer kill-ring)
            (org-subtree-clip (car kill-ring))
            (interprogram-paste-function nil)
            (org-after-refile-insert-hook (list (lambda () (org-copy-subtree)))))
       (cl-letf (((symbol-function 'org-refile-get-location) (lambda (&rest _) target)))
         (emacsvox-test--org-command-output #'org-refile))
       (should (equal kill-ring '("** TODO Apples\n" "* Lemon\n")))
       (should (equal org-subtree-clip (car kill-ring)))))))

(ert-deftest emacsvox-org-refile-another-file ()
  "Disambiguate the destination file and handle filing at its top level."
  (dolist (root '(t nil))
    (emacsvox-test--org-with-tasks
     nil
     (lambda (source)
       (let* ((file (make-temp-file "target-" nil ".org" "* Later\n"))
              (other (find-file-noselect file))
              (target (list "Later" file "" (unless root 1))))
         (unwind-protect
             (cl-letf (((symbol-function 'org-refile-get-location) (lambda (&rest _) target)))
               (let* ((output (emacsvox-test--org-command-output 'org-refile 3))
                      (wire (car output)))
                 (should (string-search "Copied to" wire))
                 (should (string-search (file-name-nondirectory file) wire))
                 (unless root (should (string-search "Later" wire)))
                 (should-not (buffer-modified-p source))
                 (with-current-buffer other
                   (should (string-suffix-p (if root "\n* TODO Apples\n" "\n** TODO Apples\n")
                                            (buffer-string))))))
           (with-current-buffer other (set-buffer-modified-p nil) (kill-buffer))
           (delete-file file)))))))

(ert-deftest emacsvox-org-refile-no-completion-on-declined-target ()
  "Declining a new target can return normally without inserting anything."
  (emacsvox-test--org-with-tasks
   nil
   (lambda (source)
     (cl-letf (((symbol-function 'org-refile-get-location) (lambda (&rest _) nil)))
       (let ((output (emacsvox-test--org-command-output 'org-refile)))
         (should-not (buffer-modified-p source))
         (should-not (cadr output))
         (should-not (string-search "/yank-object." (car output))))))))

(ert-deftest emacsvox-org-refile-protected-target ()
  "The plain label in Org's result message loses the heading's secret mark."
  (emacsvox-test--org-with-tasks
   nil
   (lambda (source)
     (let ((target (save-excursion
                     (goto-char (point-max))
                     (search-backward "Destination")
                     (put-text-property (+ (point) 7) (+ (point) 11) 'secret ?x)
                     (list "Destination" buffer-file-name "" (line-beginning-position)))))
       (cl-letf (((symbol-function 'org-refile-get-location) (lambda (&rest _) target)))
         (pcase-let ((`(,wire ,_ ,history)
                      (emacsvox-test--org-command-output 'org-refile 3 t)))
           (should (eq source (window-buffer)))
           (should (string-search "Destination" wire))
           (should (string-search "Destina" (prin1-to-string history)))
           (should-not (string-search "Destination" (prin1-to-string history)))))))))

(ert-deftest emacsvox-org-visibility-and-indirect-feedback-is-native ()
  "Overview, contents, and indirect-buffer results have semantic ownership."
  (let ((indirect-buffer (generate-new-buffer " *Org indirect test*"))
        submissions)
    (unwind-protect
        (progn
          (with-current-buffer indirect-buffer
            (insert "* Cloned heading\nBody"))
          (let ((org-last-indirect-buffer indirect-buffer))
            (cl-letf
                (((symbol-function 'emacsvox-org--submit-message-feedback)
                  (lambda (facts occasion icon text)
                    (push (list facts occasion icon text) submissions))))
              (let ((ems--interactive-fn-name 'org-overview))
                (emacsvox--advice-org-overview-around #'ignore))
              (let ((ems--interactive-fn-name 'org-content))
                (emacsvox--advice-org-content-around #'ignore))
              (let ((ems--interactive-fn-name
                     'org-tree-to-indirect-buffer))
                (emacsvox--advice-org-tree-to-indirect-buffer-after)))))
      (kill-buffer indirect-buffer))
    (should
     (equal
      (nreverse submissions)
      '(((:role org-content :events (state-changed)
          :org-action overview-shown)
         state-change nil "Showing top-level overview.")
        ((:role org-content :events (state-changed)
          :org-action contents-shown)
         state-change nil "Showing table of contents.")
        ((:role org-content :events (focus-entered)
          :org-action indirect-buffer-opened)
         navigation nil "Cloned * Cloned heading"))))))

(ert-deftest emacsvox-org-agenda-navigation-includes-the-outline-once ()
  "Read the whole enabled outline with its row, preserving source protections."
  (dolist (mode '(t title nil))
    (emacsvox-test--org-with-tasks
     nil
     (lambda (source)
       (let ((org-agenda-show-outline-path mode)
             (file (file-name-nondirectory (buffer-file-name source))))
         (with-current-buffer source
           (goto-char 1)
           (font-lock-ensure)
           (save-excursion
             (search-forward "Bananas") (beginning-of-line)
             (emacsvox-org-refresh-aural-heading))
           (with-silent-modifications
             (dotimes (_ 2)
               (search-forward "Mango")
               (put-text-property (- (point) 5) (point) 'secret ?x))
             (search-forward "Muted")
             (put-text-property (- (point) 5) (point) 'personality 'inaudible))
           (goto-char 1) (search-forward "Projects")
           (org-fold-hide-subtree))
         (org-todo-list)
         (dolist (messages '(t nil))
           (goto-char 1) (search-forward "Apples") (beginning-of-line)
           (let ((emacsvox-speak-messages messages)
                 (expected (and messages mode t)))
             (pcase-let* ((`(,wire ,plans ,history)
                           (emacsvox-test--org-command-output (key-binding "n") nil t))
                          (plan (car (last plans)))
                          (facts (emacsvox-aural-concrete-plan-facts plan)))
               (should (= (length history) 1))
               (should (string-search "Bananas" wire))
               (should (eq expected (and (string-search "Projects" wire) t)))
               (when expected
                 (should (string-search (if (eq mode 'title) "Green Book" file) wire))
                 (should (string-search "Instructions" wire))
                 (should (string-search "Tail" wire)))
               (should (eq expected (and (string-search "Mango" wire) t)))
               (should-not (string-search "Mango" (format "%S" (list plans history))))
               (should-not (string-search "Muted" wire))
               (should (eq (plist-get facts :role) 'org-agenda-entry))
               (should-not (plist-get facts :level))
               (should-not (plist-get facts :visibility))
               (should (equal (emacsvox-aural-concrete-plan-object-id plan)
                              (list 'org-agenda-entry (line-beginning-position)))))))))
     (concat "#+TITLE: Mango Green Book\n* TODO Apples\n* Projects\n"
             "** [[https://example.org/][Instructions]] [1/3]\n"
             "*** Mango Muted " (make-string 99 ?a) " Tail\n**** TODO Bananas\n"))))

(ert-deftest emacsvox-org-agenda-quit-reads-the-displayed-buffer ()
  "Respect the visible window, protected title and mutes after burying an agenda."
  (dolist (style '(current-window other-window))
    (dolist (case '(close sticky restore exit))
      (ert-info ((format "Agenda %s %s" style case))
        (emacsvox-test--org-with-tasks
         nil
         (lambda (source)
           (let ((org-agenda-window-setup style)
                 (org-agenda-restore-windows-after-quit (eq case 'restore))
                 (org-agenda-sticky (eq case 'sticky))
                 (org-agenda-new-buffers nil)
                 (emacsvox-speak-messages t)
                 (original (selected-window))
                 (command (if (eq case 'exit) #'org-agenda-exit #'org-agenda-quit)))
             (rename-buffer (concat "Orchard " (propertize "Mint" 'personality 'inaudible)) t)
             (setq-local voice-lock-mode t frame-title-format nil
                         header-line-format (concat (propertize "Orchard" 'secret t) " Mint"))
             (org-todo-list)
             (let ((agenda (current-buffer)))
               (unwind-protect
                   (progn
                     (when (eq case 'exit) (org-agenda-columns))
                     (let ((out (emacsvox-test--command-output command)))
                       (should (eq original (selected-window)))
                       (should (eq source (window-buffer)))
                       (should (eq (buffer-live-p agenda) (eq case 'sticky)))
                       (should (length= (cadr out) 1))
                       (should (string-search "/close-object." (car out)))
                       (should-not (string-search "Mint" (car out)))
                       (emacsvox-test--check-live-only out "Orchard")))
                 (when (buffer-live-p agenda) (kill-buffer agenda)))))))))))

(ert-deftest emacsvox-org-agenda-quit-column-view-or-refused-close ()
  "Leaving column view reads the row.  A refused close gives no success cue."
  (dolist (command '(org-agenda-quit org-agenda-Quit))
    (emacsvox-test--org-with-tasks
     nil
     (lambda (source)
       (let ((org-agenda-restore-windows-after-quit nil)
             (org-agenda-prefix-format '((todo . " ")))
             (inhibit-message nil)
             (emacsvox-speak-messages (eq command 'org-agenda-quit)))
         (search-forward "Apples")
         (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)
         (org-todo-list)
         (goto-char (point-min))
         (search-forward "Apples")
         (beginning-of-line)
         (let ((agenda (current-buffer)))
           (org-agenda-columns)
           (should org-agenda-columns-active)
           (let ((out (emacsvox-test--command-output command)))
             (should (eq agenda (window-buffer)))
             (should-not org-agenda-columns-active)
             (should (length= (cadr out) 1))
             (should (string-search "/off." (car out)))
             (should-not (string-search "/close-object." (car out)))
             (should (eq (and (string-search "to refresh" (car out)) t)
                         emacsvox-speak-messages))
             (emacsvox-test--check-live-only out "Apples"))
           (let* ((kill-buffer-query-functions (list (lambda () nil)))
                  (out (emacsvox-test--command-output command)))
             (should (eq agenda (window-buffer)))
             (should (buffer-live-p source))
             (should-not (cadr out))
             (should-not (string-search "/close-object." (car out))))))))))

(ert-deftest emacsvox-org-agenda-preview-selected-window ()
  "Use the entry at point even when the source reuses the selected window."
  (skip-unless (display-graphic-p))
  (dolist (command '(org-agenda-show-and-scroll-up org-agenda-show))
    (emacsvox-test--org-with-tasks
     t
     (lambda (source)
       (let* ((display-buffer-overriding-action
               '((display-buffer-same-window) (inhibit-same-window . nil)))
              (last-command nil) (org-agenda-show-window nil)
              (window (selected-window))
              (wire (car (emacsvox-test--org-command-output command))))
         (should (eq window (selected-window)))
         (should (eq (window-buffer window) source))
         (should (looking-at "Apples"))
         (should (string-search "Apples" wire))
         (should (string-search "Paragraph" wire))
         (should-not (string-search "Bananas" wire))))
     "* TODO Apples\nParagraph\n* TODO Bananas\n")))

(ert-deftest emacsvox-org-agenda-preview-entry ()
  "Describe the revealed entry without reading unrelated headings or folded drawers."
  (skip-unless (display-graphic-p))
  (emacsvox-test--org-with-tasks
   t
   (lambda (source)
     (let ((split-height-threshold 0)
           (agenda (selected-window))
           (org-agenda-show-window nil)
           (last-command nil))
       (with-current-buffer source
         (setq-local org-agenda-after-show-hook '(ignore))
         (emacsvox-org-enable-aural-annotations)
         (font-lock-ensure)
         (save-excursion
           (goto-char 1)
           (with-silent-modifications
             (search-forward "Private")
             (put-text-property (- (point) 7) (point) 'secret ?x)
             (search-forward "Muted")
             (put-text-property (- (point) 5) (point) 'personality 'inaudible))))
       (dolist (command (list (key-binding (kbd "SPC")) #'org-agenda-show))
         (pcase-let* ((`(,wire ,plans ,history)
                       (emacsvox-test--org-command-output command '(4) t))
                      (plan (car plans))
                      (context (emacsvox-aural-concrete-plan-context plan)))
           (should (eq (selected-window) agenda))
           (should (derived-mode-p 'org-agenda-mode))
           (should (get-buffer-window source))
           (should (string-search (if (eq command 'org-agenda-show)
                                      "/open-object." "/select-object.") wire))
           (should (string-search "Apples" wire))
           (should (string-search "Paragraph" wire))
           (should (string-search "Ending" wire))
           (should (string-search "Private" wire))
           (should-not (string-match-p "Otherwords\\|Bananas\\|Muted\\|Drawerword" wire))
           (should (= 1 (length history)))
           (should (equal (emacsvox-aural-presentation-record-source-buffer-name (car history))
                          (buffer-name source)))
           (should-not (string-match-p
                        "Private\\|Drawerword\\|Otherwords\\|Bananas"
                        (emacsvox-aural-presentation-record-payload-preview (car history))))
           (should (eq 'org (plist-get context :module)))
           (should (eq 'navigation (plist-get context :occasion)))
           (let ((roles (mapcar (lambda (p) (plist-get (emacsvox-aural-concrete-plan-facts p)
                                                       :role))
                                plans)))
             (should (memq 'heading roles))
             (should (memq 'org-content roles))
             (should-not (memq 'org-agenda-entry roles)))))))
   (concat "* Earlier\nOtherwords\n* TODO Apples\n:PROPERTIES:\n:TEST: Drawerword\n:END:\n"
           "Paragraph Private Muted Ending\n* TODO Bananas\n")))

(ert-deftest emacsvox-org-agenda-preview-long-lines ()
  "Read through truncation and finish a word split between two wrapped pages."
  (skip-unless (display-graphic-p))
  (let ((words (mapcar (lambda (n) (format "Fruit%03d" n)) (number-sequence 1 700))))
    (emacsvox-test--org-with-tasks
     t
     (lambda (source)
       (let ((split-height-threshold 0)
             (org-agenda-show-window nil)
             (up (key-binding (kbd "SPC")))
             (last-command nil))
         (with-current-buffer source
           (setq-local truncate-lines t))
         (let ((wire (car (emacsvox-test--org-command-output up))))
           (should (string-search "Fruit700" wire))
           (should-not (string-search "Bananas" wire)))
         (with-current-buffer source
           (setq-local truncate-lines nil truncate-partial-width-windows nil))
         (redisplay t)
         (let* ((first (car (emacsvox-test--org-command-output up)))
                (received (member "Fruit001" (emacsvox-test--org-queued-words first))))
           (should received)
           (should (< (length received) (length words)))
           (setq last-command up)
           (dotimes (_ 2)
             (redisplay t)
             (let* ((wire (car (emacsvox-test--org-command-output up)))
                    (more (emacsvox-test--org-queued-words wire)))
               (should more)
               (setq received (append received more))))
           (should (equal received (take (length received) words))))))
     (concat "* TODO Apples\n" (string-join words " ") "\n* TODO Bananas\n"))))

(ert-deftest emacsvox-org-agenda-preview-scroll ()
  "Compare each page with the actual entry window, including overlap in both directions."
  (skip-unless (display-graphic-p))
  (emacsvox-test--org-with-tasks
   t
   (lambda (source)
     (let ((split-height-threshold 0)
           (agenda (selected-window))
           (org-agenda-show-window nil)
           (last-command nil)
           (up (key-binding (kbd "SPC")))
           (down (key-binding (kbd "DEL"))))
       (let ((wire (car (emacsvox-test--org-command-output down))))
         (should (equal (emacsvox-test--org-queued-words wire) '("No" "entry" "window")))
         (should-not (string-search "/select-object." wire)))
       (let* ((opening (car (emacsvox-test--org-command-output up)))
              (window org-agenda-show-window))
         (should (eq (window-buffer window) source))
         (should (string-search "Apples" opening))
         (should (string-search "Item001" opening))
         (should-not (string-search "Item100" opening))
         (redisplay t)
         (setq last-command up)
         (dolist (command (list up up down down))
           (let* ((old-start (window-start window))
                  (old-end (window-end window t))
                  (output (emacsvox-test--org-command-output command nil t))
                  (wire (car output))
                  (record (car (nth 2 output))))
             (redisplay t)
             (should (eq agenda (selected-window)))
             (should (string-search "/scroll." wire))
             (should-not (string-search "/select-object." wire))
             (let* ((start (if (eq command up) old-end (window-start window)))
                    (end (if (eq command up) (window-end window t) old-start))
                    (expected (with-current-buffer source
                                (split-string (buffer-substring-no-properties start end)))))
               (should (equal start (emacsvox-aural-presentation-record-source-position record)))
               (should (cl-some (lambda (word) (string-prefix-p "Item" word)) expected))
               (should (equal (seq-filter (lambda (word) (string-prefix-p "Item" word))
                                          (emacsvox-test--org-queued-words wire))
                              (seq-filter (lambda (word) (string-prefix-p "Item" word))
                                          expected))))
             (setq last-command command)))
         (dolist (step (list (cons down "Beginning") (cons up "End")))
           (with-selected-window window
             (goto-char (if (eq (car step) down) (point-min) (point-max)))
             (recenter (if (eq (car step) down) 0 -1)))
           (redisplay t)
           (setq last-command (car step))
           (let ((wire (car (emacsvox-test--org-command-output (car step)))))
             (should (equal (emacsvox-test--org-queued-words wire)
                            (list (cdr step) "of" "buffer")))
             (should-not (string-match-p "/scroll\\.\\|/select-object\\." wire)))))))
   (concat "* TODO Apples\n"
           (mapconcat (lambda (n) (format "Item%03d" n)) (number-sequence 1 120) "\n")
           "\n* TODO Bananas\n")))

(ert-deftest emacsvox-org-agenda-preview-held-keys ()
  "Held Space and Delete say each boundary once when the whole file fits."
  (skip-unless (display-graphic-p))
  (emacsvox-test--org-with-tasks
   t
   (lambda (_source)
     (let* ((split-height-threshold 0)
            (org-agenda-show-window nil)
            (overriding-terminal-local-map
             (let ((map (make-sparse-keymap)))
               (define-key map [f12] #'exit-recursive-edit)
               map))
            (unread-command-events (append (make-list 5 32) (make-list 5 127) '(f12)))
            ;; Let each key reach the transport so replacement cannot hide repeats.
            (post-command-hook
             (cons (lambda () (emacsvox-aural-flush-pending-deliveries tts-speaker-process))
                   post-command-hook))
            (wire (car (emacsvox-test--org-command-output
                        (lambda () (interactive) (recursive-edit)))))
            (words (emacsvox-test--org-queued-words wire)))
       (should (derived-mode-p 'org-agenda-mode))
       (should (= 1 (cl-count "Apples" words :test #'equal)))
       (should (equal (member "End" words)
                      '("End" "of" "buffer" "Beginning" "of" "buffer")))
       (should-not (string-search "/scroll." wire))))))

(ert-deftest emacsvox-org-agenda-held-line-boundaries ()
  "Holding n or p produces one boundary, while Org still signals each error."
  (skip-unless (display-graphic-p))
  (emacsvox-test--org-with-tasks
   t
   (lambda (_source)
     (dolist (start '(last end beginning))
       (goto-char (if (eq start 'beginning) (point-min) (point-max)))
       (when (eq start 'last) (forward-line -1))
       (let* ((beginning (eq start 'beginning))
              (org-agenda-show-outline-path nil)
              (overriding-terminal-local-map
               (let ((map (make-sparse-keymap)))
                 (define-key map [f12] #'exit-recursive-edit)
                 map))
              (unread-command-events (append (make-list 5 (if beginning ?p ?n)) '(f12)))
              errors
              (command-error-function
               (lambda (data context command)
                 (push (car data) errors)
                 (emacsvox-error-handler data context command))))
         (pcase-let ((`(,wire ,plans ,history)
                      (emacsvox-test--org-command-output
                       (lambda () (interactive) (recursive-edit)) nil t)))
           (should (equal errors
                          (make-list (if (eq start 'last) 4 5)
                                     (if beginning 'beginning-of-buffer 'end-of-buffer))))
           (should (equal (emacsvox-test--org-queued-words wire)
                          (list (if beginning "Beginning" "End") "of" "agenda")))
           (should-not (string-search "/select-object." wire))
           (should (= (length history) 1))
           (let ((context (emacsvox-aural-concrete-plan-context (car (last plans)))))
             (should (eq (plist-get context :module) 'org))
             (should (eq (plist-get context :occasion) 'navigation)))))))))

(ert-deftest emacsvox-org-agenda-item-boundaries ()
  "A failed step or a move to the empty end of the list has no selection cue."
  (emacsvox-test--org-with-tasks
   t
   (lambda (_source)
     (dolist (step '(("Apples" "P" "Beginning of agenda")
                     ("Bananas" "N" "End of agenda")
                     ("Bananas" "n" "End of agenda")))
       (goto-char (point-min))
       (search-forward (car step))
       (beginning-of-line)
       (let ((start (point)))
         (pcase-let ((`(,wire ,plans ,history)
                      (emacsvox-test--org-command-output (key-binding (nth 1 step)) nil t)))
           (should (= (point) (if (equal (nth 1 step) "n") (point-max) start)))
           (should (= 1 (length history)))
           (should (equal (emacsvox-test--org-queued-words wire) (split-string (nth 2 step))))
           (should-not (string-search "/select-object." wire))
           (should (equal (emacsvox-aural-concrete-plan-facts (car plans))
                          '(:role org-content)))))))))

(ert-deftest emacsvox-org-agenda-navigation-prefix-results ()
  "Use the actual destination, including no motion for a nonpositive item count."
  (emacsvox-test--org-with-tasks
   t
   (lambda (_source)
     (dolist (step '(("N" 2 "Cherries" t) ("n" -1 "Bananas" t)
                     ("N" -1 "Bananas" nil) ("P" 0 "Bananas" nil)
                     ("n" 0 "Bananas" nil) ("P" 4 "Apples" t)))
       (pcase-let* ((`(,key ,prefix ,title ,moved) step)
                    (`(,wire ,plans) (emacsvox-test--org-command-output (key-binding key) prefix))
                    (plan (car (last plans)))
                    (facts (emacsvox-aural-concrete-plan-facts plan)))
         (should (string-search title (thing-at-point 'line t)))
         (should (string-search title wire))
         (should (eq moved (and (string-search "/select-object." wire) t)))
         (should (equal (plist-get facts :events) (when moved '(focus-entered))))
         (should (eq (plist-get facts :org-action) (when moved 'agenda-navigation)))
         (should (equal (emacsvox-aural-concrete-plan-object-id plan)
                        (list 'org-agenda-entry (line-beginning-position)))))))
   "* TODO Apples\n* TODO Bananas\n* TODO Cherries\n"))

(ert-deftest emacsvox-org-agenda-navigation-is-one-native-submission ()
  "Agenda navigation submits the destination and leading cue together."
  (dolist (target '(org-agenda-next-line org-agenda-previous-line
                    org-agenda-next-item org-agenda-previous-item))
    (should (advice-member-p (intern (format "emacsvox--advice-%s-around" target)) target)))
  (emacsvox-test--org-with-tasks
   t
   (lambda (_source)
     (let* ((submissions (emacsvox-test--capture-org-submissions
                          (call-interactively (key-binding "n"))))
            (arguments (cdar submissions))
            (action (car (plist-get arguments :compatibility-actions))))
       (should (= (length submissions) 1))
       (should (string-search "Bananas" (caar submissions)))
       (should (equal (plist-get arguments :facts)
                      '(:role org-agenda-entry :events (focus-entered)
                        :org-action agenda-navigation)))
       (should (eq (emacsvox-aural-compatibility-action-value action) 'select-object))
       (should (eq (emacsvox-aural-compatibility-action-phase action) 'before))))))

(ert-deftest emacsvox-org-agenda-todo-reports-the-task-once ()
  "Keep a single task's result distinct from an unchanged state."
  (emacsvox-test--org-with-tasks
   t
   (lambda (source)
     (let ((org-log-done nil) (org-use-fast-todo-selection nil)
           (start (line-beginning-position)))
       (dolist (step '((1 "TODO" nil) (nil "DONE" t) (2 "DONE" nil) (1 "TODO" t)))
         (pcase-let* ((`(,prefix ,state ,changed) step)
                      (`(,wire ,plans ,history)
                       (emacsvox-test--org-command-output (key-binding (kbd "t")) prefix t)))
           (with-current-buffer source
             (goto-char (point-min))
             (should (equal (org-get-todo-state) state)))
           (should (equal (emacsvox-test--org-queued-words wire) (list state "Apples")))
           (should (= (length history) 1))
           (should (= (if changed 1 0)
                      (cl-count-if (lambda (packet) (string-search "/button." packet))
                                   (split-string wire "\n"))))
           (dolist (plan plans)
             (let ((facts (emacsvox-aural-concrete-plan-facts plan)))
               (should (eq (plist-get facts :role) 'org-agenda-entry))
               (should (eq (plist-get facts :org-action) (and changed 'todo-changed)))
               (should (equal (emacsvox-aural-concrete-plan-object-id plan)
                              (list 'org-agenda-entry start)))))))))))

(ert-deftest emacsvox-org-agenda-task-voice-after-review ()
  "Marking and editing use the agenda title's voice even after source review."
  (emacsvox-test--org-with-tasks
   t
   (lambda (source)
     (with-current-buffer source
       (goto-char 1)
       (font-lock-ensure)
       (search-forward "Apples")
       (put-text-property (- (point) 6) (point) 'face 'org-level-1))
     (let ((tts-quiet nil) (emacsvox-use-icons nil)
           (org-log-done nil) (org-use-fast-todo-selection nil))
       (setq-local voice-lock-mode t)
       (dolist (command '(org-agenda-bulk-mark org-agenda-bulk-unmark org-agenda-todo
                          org-agenda-priority-up))
         (goto-char 1)
         (search-forward "Apples")
         (beginning-of-line)
         (let* ((runs (emacsvox-test--org-line-runs
                       (lambda (_) (call-interactively command))))
                (title (seq-find (lambda (run) (string-search "Apples" (cadr run))) runs))
                (voice (and title (emacsvox-aural-concrete-content-voice-request
                                   (emacsvox-aural-concrete-plan-content (car title))))))
           (should title)
           (if (memq command '(org-agenda-bulk-mark org-agenda-bulk-unmark))
               (should (memq voice '(nil default)))
             (should (eq voice 'monotone-extra)))))))))

(ert-deftest emacsvox-org-agenda-task-voice-distinguishes-tag ()
  "Do not borrow a matching tag's voice for the title."
  (emacsvox-test--org-with-tasks
   t
   (lambda (_source)
     (let* ((tts-quiet nil) (emacsvox-use-icons nil)
            (tag (save-excursion (search-forward ":Apples:") (- (point) 7))))
       (let ((inhibit-read-only t))
         (put-text-property tag (+ tag 6) 'face 'org-priority))
       (setq-local voice-lock-mode t)
       (let* ((runs (emacsvox-test--org-line-runs
                     (lambda (_) (call-interactively 'org-agenda-bulk-mark))))
              (title (seq-find (lambda (run) (string-search "Apples" (cadr run))) runs)))
         (should title)
         (should-not (eq (emacsvox-aural-concrete-content-voice-request
                          (emacsvox-aural-concrete-plan-content (car title))) 'bolden-extra)))))
   "* TODO Apples :Apples:\n* TODO Bananas\n"))

(ert-deftest emacsvox-org-agenda-task-voice-preserves-emphasis ()
  "Do not let a completed task's base voice override emphasis or muted words."
  (emacsvox-test--org-with-tasks
   t
   (lambda (source)
     (with-current-buffer source
       (goto-char 1)
       (font-lock-ensure)
       (search-forward "Apples")
       (put-text-property (- (point) 6) (point) 'face '(org-priority org-level-1))
       (search-forward "quiet")
       (put-text-property (- (point) 5) (point) 'personality 'inaudible))
     (setq-local voice-lock-mode t)
     (let* ((tts-quiet nil) (emacsvox-use-icons nil)
            (org-log-done nil) (org-use-fast-todo-selection nil)
            (runs (emacsvox-test--org-line-runs
                   (lambda (_) (call-interactively 'org-agenda-todo))))
            (title (seq-find (lambda (run) (string-search "Apples" (cadr run))) runs)))
       (should title)
       (should (eq (emacsvox-aural-concrete-content-voice-request
                    (emacsvox-aural-concrete-plan-content (car title))) 'bolden-extra))
       (let ((wire (car (emacsvox-test--org-command-output 'org-agenda-bulk-mark))))
         (should (string-search "Apples" wire))
         (should-not (string-search "quiet" wire)))))
   "* TODO Apples quiet\n* TODO Bananas\n"))

(ert-deftest emacsvox-org-agenda-todo-after-source-review ()
  "A fontified source heading must not turn an agenda entry into a heading."
  (dolist (key '("m" "t"))
    (emacsvox-test--org-with-tasks
     t
     (lambda (source)
       (with-current-buffer source
         (goto-char 1)
         (emacsvox-org-enable-aural-annotations)
         (font-lock-ensure)
         (should (emacsvox-org-refresh-aural-heading)))
       (let* ((org-use-fast-todo-selection nil) (org-log-done nil)
              (result (emacsvox-test--org-command-output (key-binding (kbd key)))))
         (should (string-search "Apples" (car result)))
         (dolist (plan (cadr result))
           (let ((facts (emacsvox-aural-concrete-plan-facts plan)))
             (should (eq (plist-get facts :role) 'org-agenda-entry))
             (should-not (plist-get facts :level)))))))))

(ert-deftest emacsvox-org-agenda-todo-repeating-task ()
  "Announce the actual new date without duplicating the task or its cue."
  (dolist (emacsvox-speak-messages '(nil t))
    (emacsvox-test--org-with-tasks
     t
     (lambda (source)
       (let* ((org-use-fast-todo-selection nil) (org-log-repeat nil) (org-log-done nil)
              (output (emacsvox-test--org-command-output 'org-agenda-todo 2 t))
              (wire (car output))
              (words (emacsvox-test--org-queued-words wire)))
         (with-current-buffer source
           (goto-char (point-min))
           (should (equal (org-get-todo-state) "TODO"))
           (should (search-forward "2026-12-12" nil t)))
         (should (= 1 (length (nth 2 output))))
         (should (= 1 (cl-count "TODO" words :test #'equal)))
         (should-not (member "DONE" words))
         (should (string-search "/button." wire))
         (if emacsvox-speak-messages
             (progn
               (should (string-prefix-p "TODO Apples" (string-join words " ")))
               (should (string-search "2026-12-12" wire)))
           (should (equal words '("TODO" "Apples"))))))
     "* TODO Apples\nSCHEDULED: <2026-12-11 Fri +1d>\n* TODO Bananas\n")))

(ert-deftest emacsvox-org-agenda-check-upstream-final-row ()
  "Check whether Org still needs the final row guard, without changing tasks."
  (emacsvox-test--org-with-tasks
   t
   (lambda (_source)
     (let ((org-agenda-loop-over-headlines-in-active-region t)
           (next (symbol-function 'org-agenda-next-item))
           visits)
       (cl-letf (((symbol-function 'org-agenda-next-item)
                  (lambda (n)
                    (let ((emacsvox-org--agenda-region-buffer nil))
                      (funcall next n)))))
         (catch 'repeat
           (org-agenda-do-in-region
            (line-beginning-position) (point-max)
            (lambda ()
              (push (org-get-at-bol 'txt) visits)
              (when (= (length visits) 3) (throw 'repeat t))))))
       (pcase (nreverse visits)
         ('("TODO Apples" "TODO Bananas" "TODO Bananas"))
         ('("TODO Apples" "TODO Bananas")
          (display-warning
           'emacsvox
           (format "Org %s finishes Agenda selections. Review the final row guard." org-version)))
         (other (ert-fail (list "Unexpected Org selection order" other))))))
   "* TODO Apples\n* TODO Bananas\n"))

(ert-deftest emacsvox-org-agenda-final-row-diagnostic ()
  "A failed step in the loop gives a diagnostic with no task text."
  (emacsvox-test--org-with-tasks
   t
   (lambda (_source)
     (let* ((file (make-temp-file "org-agenda-" nil ".log"))
            (emacsvox-aural-diagnostic-log-file file)
            (here (line-beginning-position)))
       (unwind-protect
           (progn
             ;; Simulate the failed step even on an Org that advances.
             (let ((emacsvox-org--agenda-region-buffer (current-buffer)))
               (emacsvox-org--guard-agenda-step #'ignore 1)
               (should (eobp)))
             (goto-char here)
             (emacsvox-org--guard-agenda-step #'ignore 1)
             (should (= here (point)))
             (with-temp-buffer
               (insert-file-contents file)
               (goto-char (point-min))
               (let ((record (read (current-buffer))))
                 (should (eq (plist-get record :event) 'org-agenda-region-stopped))
                 (should (eq (plist-get record :reason) 'no-progress))
                 (should (equal (plist-get record :org-version) org-version)))
               (should-error (read (current-buffer)) :type 'end-of-file)
               (should-not (string-search "Apples" (buffer-string)))))
         (delete-file file))))))

(ert-deftest emacsvox-org-agenda-todo-including-final-newline ()
  "Visit the last selected task once, including when the region ends at point-max."
  (dolist (backward '(nil t))
    (emacsvox-test--org-with-tasks
     t
     (lambda (source)
       (let ((transient-mark-mode t) (org-log-done nil)
             (org-use-fast-todo-selection nil)
             (org-agenda-loop-over-headlines-in-active-region t)
             (steps 0)
             (next (symbol-function 'org-agenda-next-item)))
         (set-mark (point-max))
         (when backward (exchange-point-and-mark))
         (activate-mark)
         ;; Keep a regression from cycling forever in the final task.
         (cl-letf (((symbol-function 'org-agenda-next-item)
                    (lambda (n)
                      (when (> (cl-incf steps) 2) (ert-fail "Repeated last task"))
                      (funcall next n))))
           (let ((wire (car (emacsvox-test--org-command-output 'org-agenda-todo))))
             (should (equal (emacsvox-test--org-queued-words wire) '("2" "DONE")))
             (should (= 2 steps))
             (with-current-buffer source
               (should (equal (buffer-string) "* DONE Apples\n* DONE Bananas\n")))))))
     "* TODO Apples\n* TODO Bananas\n")))

(ert-deftest emacsvox-org-agenda-todo-respects-region-setting ()
  "Change exactly the tasks Org would process and report their final states."
  (dolist (org-agenda-loop-over-headlines-in-active-region '(t nil))
    (emacsvox-test--org-with-tasks
     t
     (lambda (source)
       (let ((org-use-fast-todo-selection nil) (org-log-done nil)
             (transient-mark-mode t))
         (set-mark (line-beginning-position 3))
         (activate-mark)
         (should (org-region-active-p))
         (pcase-let ((`(,wire ,_ ,history)
                      (emacsvox-test--org-command-output 'org-agenda-todo 2 t)))
           (with-current-buffer source
             (should (equal (buffer-string)
                            (if org-agenda-loop-over-headlines-in-active-region
                                "* DONE Apples\n* DONE Bananas\n* TODO Cherries\n"
                              "* DONE Apples\n* TODO Bananas\n* TODO Cherries\n"))))
           (should (equal (emacsvox-test--org-queued-words wire)
                          (if org-agenda-loop-over-headlines-in-active-region
                              '("2" "DONE") '("DONE" "Apples"))))
           (should (= 1 (length history))))))
     "* TODO Apples\n* TODO Bananas\n* TODO Cherries\n")))

(ert-deftest emacsvox-org-agenda-mark-and-unmark-identify-both-rows ()
  "Change Apples and arrive at Bananas without attributing the change to it."
  (emacsvox-test--org-with-tasks
   t
   (lambda (_source)
     (dolist (step '(("m" ("Marked" "Apples") "/mark-object." t)
                     ("m" ("Already" "marked") nil t)
                     ("u" ("Unmarked" "Apples") "/deselect-object." nil)))
       (goto-char 1)
       (search-forward "Apples")
       (beginning-of-line)
       (pcase-let* ((`(,key ,change ,cue ,marked) step)
                    (start (point))
                    (`(,wire ,plans ,history)
                     (emacsvox-test--org-command-output (key-binding (kbd key)) nil t))
                    (words (emacsvox-test--org-queued-words wire))
                    (facts (emacsvox-aural-concrete-plan-facts (car plans)))
                    (last (car (last plans))))
         (should (equal marked (save-excursion (goto-char start) (org-agenda-bulk-marked-p))))
         (should (string-search "Bananas" (thing-at-point 'line t)))
         (should (equal (take 2 words) change))
         (should (equal (last words 2) '("TODO" "Bananas")))
         (should (= 2 (length history)))
         (should (eq (plist-get facts :org-action) (and cue 'agenda-mark-changed)))
         (should (eq (not (memq 'marked (plist-get facts :states))) (not marked)))
         (should (eq (plist-get (emacsvox-aural-concrete-plan-facts last) :org-action)
                     'agenda-navigation))
         (should (equal (emacsvox-aural-concrete-plan-object-id (car plans))
                        (list 'org-agenda-entry start)))
         (should-not (equal (emacsvox-aural-concrete-plan-object-id last)
                            (emacsvox-aural-concrete-plan-object-id (car plans))))
         (if cue (should (string-search cue wire))
           (should-not (string-search "/mark-object." wire)))
         (should-not (string-search "\ns\n" (substring wire (string-search "q {" wire)))))))))

(ert-deftest emacsvox-org-agenda-mark-folded-source ()
  "Name the task visible in the agenda without exposing protected words."
  (emacsvox-test--org-with-tasks
   t
   (lambda (source)
     (with-current-buffer source
       (goto-char 1)
       (org-fold-hide-subtree)
       (save-excursion
         (search-forward "Oranges")
         (overlay-put (make-overlay (- (point) 7) (point)) 'secret ?x)))
     (pcase-let ((`(,wire ,_ ,history)
                  (emacsvox-test--org-command-output (key-binding (kbd "m")) nil t)))
       (should (equal (take 2 (emacsvox-test--org-queued-words wire)) '("Marked" "Apples")))
       (should (string-search "Oranges" wire))
       (should-not (string-search "Oranges" (prin1-to-string history)))
       (with-current-buffer source
         (goto-char 1)
         (should (invisible-p (search-forward "Apples"))))))
   "* Fruit\n** TODO Apples Oranges\n* TODO Bananas\n"))

(ert-deftest emacsvox-org-agenda-mark-bulk-counts-once ()
  "Give the actual total once, even if Org marks individual tasks interactively."
  (emacsvox-test--org-with-tasks
   t
   (lambda (_source)
     (dolist (step '((org-agenda-bulk-mark-all 2 "2 marked" "/mark-object.")
                     (org-agenda-bulk-mark-all 2 "No new marks" nil)
                     (org-agenda-bulk-unmark-all 0 "0 marked" "/deselect-object.")
                     (org-agenda-bulk-unmark-all 0 "No entry to unmark" nil)))
       (pcase-let* ((`(,command ,total ,text ,cue) step)
                    (`(,wire ,plans ,history)
                     (emacsvox-test--org-command-output command nil t)))
         (should (= total (length org-agenda-bulk-marked-entries)))
         (should (equal (emacsvox-test--org-queued-words wire) (split-string text)))
         (should (= 1 (length history)))
         (should (eq (plist-get (emacsvox-aural-concrete-plan-facts (car plans)) :org-action)
                     (and cue 'agenda-mark-changed)))
         (should (= (if cue 1 0) (cl-count-if (lambda (line) (string-prefix-p "a " line))
                                              (split-string wire "\n"))))
         (when cue (should (string-search cue wire))))))))

(ert-deftest emacsvox-org-agenda-bulk-regexp-has-one-result-for-a-large-list ()
  "Mark 177 completed tasks with % without dispatching speech for each row."
  (emacsvox-test--org-with-tasks
   nil
   (lambda (_)
     (let ((org-agenda-bulk-marked-entries nil) (emacsvox-speak-messages nil))
       (org-tags-view nil "TODO=\"DONE\"")
       (goto-char (point-min))
       (search-forward "Apples")
       (beginning-of-line)
       (let ((emacsvox-speak-messages t)
             (mark (key-binding "%")))
         (should (eq mark 'org-agenda-bulk-mark-regexp))
         (pcase-let ((`(,wire ,plans ,history)
                      (emacsvox-test--org-command-output
                       (lambda () (interactive) (funcall-interactively mark ".")) nil t)))
           (should (= 177 (length org-agenda-bulk-marked-entries)))
           (should (= 177 (length (delete-dups (mapcar #'marker-position
                                                      org-agenda-bulk-marked-entries)))))
           (should (length= plans 1))
           (should (length= history 1))
           (should (equal (emacsvox-test--org-queued-words wire) '("177" "marked")))
           (should (string-search "/mark-object." wire))))))
   (mapconcat (lambda (n) (format "* DONE Apples %03d\n" n)) (number-sequence 1 177) "")))

(ert-deftest emacsvox-org-agenda-bulk-archive-reports-processed-and-skipped-once ()
  "Read the count from Org, including skipped entries and persistent marks."
  (dolist (keep '(nil t))
    (emacsvox-test--org-with-tasks
     t
     (lambda (source)
       (let* ((org-agenda-bulk-marked-entries nil) (org-agenda-persistent-marks nil)
              (archive (concat (buffer-file-name source) "_archive"))
              (org-archive-location (concat archive "::"))
              (org-archive-subtree-save-file-p t)
              (keys (if keep (list ?p ?$) (list ?$))))
         (unwind-protect
             (progn
               (org-agenda-bulk-mark-all)
               (should (length= org-agenda-bulk-marked-entries 3))
               ;; One task left the view since it was marked.
               (save-excursion
                 (goto-char (point-min))
                 (search-forward "Pears")
                 (let ((inhibit-read-only t))
                   (delete-region (line-beginning-position) (line-beginning-position 2))))
               (cl-letf (((symbol-function 'read-char-exclusive) (lambda (&rest _) (pop keys))))
                 (pcase-let* ((emacsvox-speak-messages t)
                              (`(,wire ,plans ,history)
                               (emacsvox-test--org-command-output (key-binding "B") nil t)))
                   (should-not keys)
                   (should (length= plans 1))
                   (should (length= history 1))
                   (should (string-search "Acted on 2 entries" wire))
                   (should (string-search "skipped 1" wire))
                   (should (eq (and (string-search "kept marked" wire) t) keep))))
               (with-current-buffer source
                 (should (equal (buffer-string) "* TODO Pears\n")))
               (with-temp-buffer
                 (insert-file-contents archive)
                 (should (string-search "Apples" (buffer-string)))
                 (should (string-search "Bananas" (buffer-string)))
                 (should-not (string-search "Pears" (buffer-string)))))
           (when-let* ((buf (get-file-buffer archive)))
             (with-current-buffer buf (set-buffer-modified-p nil) (kill-buffer)))
           (when (file-exists-p archive) (delete-file archive)))))
     "* TODO Apples\n* TODO Bananas\n* TODO Pears\n")))

(ert-deftest emacsvox-org-agenda-bulk-no-change-when-all-were-skipped ()
  "A valid source marker absent from the agenda gets no success sound."
  (emacsvox-test--org-with-tasks
   t
   (lambda (source)
     (let ((org-agenda-bulk-marked-entries
            (list (with-current-buffer source (copy-marker (point-max)))))
           (org-agenda-persistent-marks nil)
           (emacsvox-speak-messages t))
       (cl-letf (((symbol-function 'read-char-exclusive) (lambda (&rest _) ?$)))
         (let ((output (emacsvox-test--org-command-output (key-binding "B"))))
           (should (length= (cadr output) 1))
           (should (string-search "Acted on 0 entries" (car output)))
           (should (string-search "skipped 1" (car output)))
           (should-not (string-search "/button." (car output)))
           (should-not (buffer-modified-p source))))))))

(ert-deftest emacsvox-org-agenda-mark-same-total-can-be-a-change ()
  "Inverting one of two marks exchanges the tasks even though the total stays one."
  (emacsvox-test--org-with-tasks
   t
   (lambda (_source)
     (org-agenda-bulk-mark)
     (let ((original (car org-agenda-bulk-marked-entries))
           (output (emacsvox-test--org-command-output 'org-agenda-bulk-toggle-all)))
       (should (= 1 (length org-agenda-bulk-marked-entries)))
       (should-not (equal original (car org-agenda-bulk-marked-entries)))
       (should (equal (emacsvox-test--org-queued-words (car output)) '("1" "marked")))
       (should (string-search "/button." (car output)))))))

(ert-deftest emacsvox-org-agenda-mark-last-row-and-partial-error ()
  "Keep a successful last mark clear even if a second mark fails."
  (emacsvox-test--org-with-tasks
   t
   (lambda (_source)
     (search-forward "Bananas")
     (beginning-of-line)
     (let ((here (point)) (command (key-binding (kbd "m"))))
       (should (equal (emacsvox-test--org-queued-words
                       (car (emacsvox-test--org-command-output command)))
                      '("Marked" "Bananas" "End" "of" "agenda")))
       (should (eobp))
       (goto-char here)
       (org-agenda-bulk-unmark-all)
       (let ((failure (should-error (emacsvox-test--org-command-output command 2)
                                    :type 'user-error)))
         (should (= 1 (length org-agenda-bulk-marked-entries)))
         (should (equal (error-message-string failure) "1 marked. Nothing to mark at point")))))))

(ert-deftest emacsvox-org-agenda-marked-line-and-navigation ()
  "Real marks survive navigation and line review independently of the mark character."
  (emacsvox-test--org-with-tasks
   t
   (lambda (_source)
     (let ((org-agenda-bulk-mark-char "FLAG")
           (org-agenda-show-outline-path nil)
           (emacsvox-speak-messages nil))
       (org-agenda-bulk-mark)
       (dolist (key '("p" "P" "review"))
         (ert-info (key)
           (goto-char 1)
           (search-forward (if (equal key "review") "Apples" "Bananas"))
           (unless (equal key "review") (beginning-of-line))
           (pcase-let* ((command (if (equal key "review") 'emacsvox-speak-line (key-binding (kbd key))))
                        (`(,wire ,plans ,history)
                         (emacsvox-test--org-command-output command nil t))
                        (words (emacsvox-test--org-queued-words wire)))
             (should (org-agenda-bulk-marked-p))
             (should (equal "Marked" (car words)))
             (should (equal 1 (cl-count "Marked" words :test #'equal)))
             (should (member "Apples" words))
             (should-not (member "FLAG" words))
             (should (= 1 (length history)))
             (dolist (plan plans)
               (let ((facts (emacsvox-aural-concrete-plan-facts plan)))
                 (should (equal (emacsvox-aural-concrete-plan-object-id plan)
                                (list 'org-agenda-entry (line-beginning-position))))
                 (should (eq (plist-get facts :role) 'org-agenda-entry))
                 (should (memq 'marked (plist-get facts :states))))))))
       (backward-char 2)
       (let ((result (emacsvox-test--org-command-output 'emacsvox-speak-line 1)))
         (should (equal (emacsvox-test--org-queued-words (car result)) '("es"))))
       (pcase-let ((`(,wire ,plans) (emacsvox-test--org-command-output 'org-agenda-next-line)))
         (should (member "Bananas" (emacsvox-test--org-queued-words wire)))
         (should-not (memq 'marked (plist-get (emacsvox-aural-concrete-plan-facts (car plans))
                                             :states))))))))

(ert-deftest emacsvox-org-agenda-event-grid-filler ()
  "Suppress drawing characters only in the generated time prefix of an entry."
  (dolist (filler '(" ┄┄┄ " "......" " local "))
    (let ((org-agenda-use-time-grid t)
          (org-agenda-time-grid (list '(daily) '(800 1000) filler "----"))
          (org-agenda-timegrid-use-ampm (equal filler "......"))
          (org-agenda-show-outline-path nil))
      (emacsvox-test--org-with-tasks
       nil
       (lambda (_source)
         (org-agenda-list nil "2026-12-15" 1)
         (goto-char 1)
         (search-forward "Apples")
         (beginning-of-line)
         (let* ((raw (thing-at-point 'line t))
                (time (get-text-property (point) 'time))
                (content (emacsvox-org--line-content)))
           (should (string-search (string-trim filler) time))
           (should (string-search "10:00" content))
           (should (string-search "Apples ┄┄┄ Tail" content))
           (should (= 3 (cl-count ?┄ content)))
           (should-not (string-search "......" content))
           (when (equal filler " local ") (should (string-search "local" content)))
           (when org-agenda-timegrid-use-ampm (should (string-search "10:00am" content)))
           (should (equal (thing-at-point 'line t) raw))
           (should (equal (emacsvox-org--agenda-reading-text raw 1 2 'word) raw)))
         (save-excursion
           (org-agenda-bulk-mark)
           (goto-char 1)
           (search-forward "Apples")
           (beginning-of-line)
           (let ((line (emacsvox-org--line-content)))
             (should (string-prefix-p "Marked " line))
             (should (= 3 (cl-count ?┄ line)))
             (should-not (string-search "......" line))))
         (let ((wire (car (emacsvox-test--org-command-output (key-binding "N")))))
           (should (string-search "Bananas" wire))
           (should-not (string-match-p "box drawings\\|┄┄┄\\|\\.\\.\\.\\.\\.\\." wire))
           (when (equal filler " local ") (should (string-search "local" wire)))))
       "* TODO Apples ┄┄┄ Tail\n<2026-12-15 Tue 10:00>\n* TODO Bananas\n<2026-12-15 Tue 11:00>\n"))))

(ert-deftest emacsvox-org-agenda-grid-speech-keeps-editing-detail ()
  "Generated grid decorations disappear from speech, not source or editing."
  (dolist (sample '(("  8:00 ┄┄┄ ┄┄┄┄" org-time-grid "8 am")
                    ("  9:31 ┄┄ ← now ─────" org-agenda-current-time "Now, 9:31 am")
                    ("  0:00 ----" org-time-grid "12 am")
                    (" 12:00 ----" org-time-grid "12 pm")
                    (" 20:05 ----" org-time-grid "8:05 pm")
                    ("  8:00...... ..." org-time-grid "8 am")
                    (" 12:00am ┄┄┄" org-time-grid "12 am")
                    ("  1:05pm ┄┄┄" org-time-grid "1:05 pm")
                    (" 12:00pm......" org-agenda-current-time "Now, 12 pm")))
    (pcase-let* ((`(,raw ,face ,expected) sample)
                 (text (propertize raw 'face face 'personality 'voice-bolden)))
      (should (equal (emacsvox-org--agenda-reading-text text 1 (1+ (length text)) 'line)
                     expected))
      (should (eq (get-text-property 0 'personality
                                    (emacsvox-org--agenda-reading-text text 1 20 'line))
                  'voice-bolden))
      (dolist (unit '(word word-navigation partial-line))
        (should (equal text (emacsvox-org--agenda-reading-text text 1 20 unit))))
      (should (equal text raw)))))

(ert-deftest emacsvox-org-agenda-retains-event-text-and-symbols ()
  "Only generated time rows qualify; real entries and unstyled text survive."
  (dolist (text (list "8:00 ┄┄┄"
                      (propertize "8:00 Meeting ┄┄" 'face 'org-time-grid
                                  'org-marker (point-marker))
                      (propertize "8:00 Meeting ──" 'face 'org-agenda-current-time
                                  'org-hd-marker (point-marker))
                      (propertize "25:00 ┄┄" 'face 'org-time-grid)))
    (should (equal text (emacsvox-org--agenda-reading-text text 1 20 'line)))))

(defun emacsvox-test--with-real-agenda (function)
  "Call FUNCTION in a real Org agenda with one synthetic meeting."
  (let* ((file (make-temp-file "emacsvox-org-agenda-" nil ".org"))
         (org-agenda-files (list file))
         (org-agenda-buffer-name " *Emacsvox agenda test*")
         (org-agenda-span 1)
         (org-agenda-start-on-weekday nil)
         (org-agenda-time-grid '((daily today require-timed) (800 2000) " ┄┄┄ " "┄┄┄┄"))
         (org-agenda-show-current-time-in-grid t)
         (org-agenda-current-time-string "← now ─────")
         (org-agenda-follow-mode nil)
         (org-mode-hook (remove #'emacsvox-org-mode-setup (copy-sequence org-mode-hook)))
         (emacsvox-speak-messages nil))
    (unwind-protect
        (save-window-excursion
          (with-temp-file file
            (insert "* Fixture meeting ──\n<" (format-time-string "%Y-%m-%d %a") " 10:00-11:00>\n"))
          (org-agenda-list nil (format-time-string "%Y-%m-%d") 1)
          (funcall function))
      (when (get-buffer org-agenda-buffer-name) (kill-buffer org-agenda-buffer-name))
      (when (find-buffer-visiting file) (kill-buffer (find-buffer-visiting file)))
      (delete-file file))))

(ert-deftest emacsvox-org-agenda-real-navigation-submits-once ()
  "Real nested interactive movement produces one semantic announcement."
  (emacsvox-test--with-real-agenda
   (lambda ()
     (goto-char (point-min))
     (search-forward "8:00")
     (beginning-of-line)
     (forward-line -1)
     (let* ((submissions (emacsvox-test--capture-org-submissions
                          (call-interactively #'org-agenda-next-line))))
       (should (= (length submissions) 1))
       (should (equal (caar submissions) "8 am"))
       (should (eq (plist-get (plist-get (cdar submissions) :facts) :role) 'org-agenda-entry)))
     (forward-line 1)
     (let ((submissions (emacsvox-test--capture-org-submissions
                         (call-interactively #'org-agenda-previous-line))))
       (should (= (length submissions) 1))
       (should (equal (caar submissions) "8 am"))))))

(ert-deftest emacsvox-org-agenda-real-line-reading-and-source ()
  "Line reading cleans time rows while preserving actual agenda rendering."
  (emacsvox-test--with-real-agenda
   (lambda ()
     (goto-char (point-min))
     (search-forward "8:00")
     (beginning-of-line)
     (let ((before (buffer-string)))
       (should (equal (mapconcat #'cadr (emacsvox-test--org-line-runs) "") "8 am"))
       (should (equal before (buffer-string))))
     (goto-char (point-min))
     (search-forward "← now")
     (beginning-of-line)
     (let ((speech (mapconcat #'cadr (emacsvox-test--org-line-runs) "")))
       (should (string-prefix-p "Now, " speech))
       (should-not (string-match-p "box drawings\\|─\\|┄\\|arrow" speech)))
     (goto-char (point-min))
     (search-forward "Fixture meeting")
     (beginning-of-line)
     (should (string-match-p "Fixture meeting ──" (emacsvox-org--line-content))))))

(ert-deftest emacsvox-org-agenda-navigation-restores-reading-on-error ()
  "Temporary suppression is unwound when Org movement fails."
  (let ((ems--interactive-fn-name 'org-agenda-next-line)
        (line-reader (symbol-function 'emacsvox-speak-line))
        (visual-reader (symbol-function 'emacsvox-speak-visual-line)))
    (should-error (emacsvox--advice-org-agenda-next-line-around
                   (lambda () (error "Movement failed"))))
    (should (eq line-reader (symbol-function 'emacsvox-speak-line)))
    (should (eq visual-reader (symbol-function 'emacsvox-speak-visual-line)))))

(ert-deftest emacsvox-org-agenda-state-advice-is-directly-registered ()
  "Agenda state, filter, and view commands have named quiet adapters."
  (dolist
      (target
       (append emacsvox-test--org-agenda-line-around-targets
               emacsvox-test--org-agenda-message-around-targets))
    (let ((function
           (intern (format "emacsvox--advice-%s-around" target))))
      (should (fboundp target))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-org-agenda-planning-date-and-removal ()
  "Read the new date or its removal even when the TODO list omits it."
  (dolist (command '(org-agenda-schedule org-agenda-deadline))
    (emacsvox-test--org-with-tasks
     t
     (lambda (source)
       (let* ((schedule (eq command 'org-agenda-schedule))
              (field (if schedule "SCHEDULED" "DEADLINE"))
              (label (if schedule "Scheduled" "Deadline"))
              (org-log-reschedule nil) (org-log-redeadline nil)
              (emacsvox-speak-messages nil))
         (dolist (action '(set repeat remove missing))
           (let* ((remove (memq action '(remove missing)))
                  (changed (memq action '(set remove)))
                  (org-time-was-given nil)
                  (output
                   (cl-letf (((symbol-function 'org-read-date)
                              (lambda (&rest _) (encode-time 0 0 0 18 12 2026))))
                     (emacsvox-test--org-command-output command (and remove '(4)) t)))
                  (words (emacsvox-test--org-queued-words (car output)))
                  (facts (emacsvox-aural-concrete-plan-facts (car (cadr output)))))
             (with-current-buffer source
               (goto-char 1)
               (should (equal (org-entry-get nil field)
                              (unless remove "<2026-12-18 Fri>"))))
             (should (= 1 (length (nth 2 output))))
             (should (eq (not changed) (not (string-search "/button." (car output)))))
             (should (eq (plist-get facts :org-action) (and changed 'planning-changed)))
             (should (eq (plist-get facts :role) 'org-agenda-entry))
             (should (equal (car (last words)) "Apples"))
             (cond
              ((eq action 'missing) (should-not (member "removed" words)))
              (remove (should (equal words (list (if schedule "Schedule" "Deadline")
                                                 "removed" "Apples"))))
              (t (should (equal words (list label "2026-12-18" "Fri" "Apples"))))))))))))

(ert-deftest emacsvox-org-agenda-edit-tags ()
  "Read the change and title once, even if more than one tag changed."
  (emacsvox-test--org-with-tasks
   t
   (lambda (source)
     (let ((org-use-fast-tag-selection nil) (emacsvox-speak-messages nil))
       (dolist (step '((("blue" "red") ("Added" "blue," "red" "Apples"))
                       (("red" "green") ("Added" "green," "removed" "blue" "Apples"))
                       (("red" "green") ("Tags" "unchanged" "Apples") same)
                       (nil ("Removed" "red," "green" "Apples"))))
         (cl-letf (((symbol-function 'completing-read-multiple)
                    (lambda (&rest _) (copy-sequence (car step)))))
           (pcase-let ((`(,wire ,plans ,history)
                        (emacsvox-test--org-command-output (key-binding ":") nil t)))
             (with-current-buffer source
               (goto-char 1)
               (should (equal (org-get-tags nil t) (car step))))
             (should (= 1 (length history)))
             (should (equal (emacsvox-test--org-queued-words wire) (nth 1 step)))
             (should (eq (not (nth 2 step)) (and (string-search "/button." wire) t)))
             (let ((facts (emacsvox-aural-concrete-plan-facts (car plans))))
               (should (eq (plist-get facts :role) 'org-agenda-entry))
               (should (eq (plist-get facts :org-action) (unless (nth 2 step) 'tags-changed)))))))))))

(ert-deftest emacsvox-org-agenda-tag-selection ()
  "Org applies a tag to a region even when other region commands are disabled."
  (dolist (remove '(nil t))
    (emacsvox-test--org-with-tasks
     t
     (lambda (source)
       (let ((org-agenda-loop-over-headlines-in-active-region nil)
             (org-use-fast-tag-selection nil) (transient-mark-mode t)
             (emacsvox-speak-messages nil)
             (unread-command-events (list (if remove ?r ?s))))
         (set-mark (line-beginning-position 3))
         (activate-mark)
         (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "blue"))
                   ((symbol-function 'completing-read-multiple) (lambda (&rest _) '("blue"))))
           (pcase-let ((`(,wire ,plans ,history)
                        (emacsvox-test--org-command-output (key-binding ":") nil t)))
             (with-current-buffer source
               (goto-char 1)
               (dotimes (_ 2)
                 (should (equal (org-get-tags nil t) (unless remove '("blue"))))
                 (outline-next-heading))
               (should-not (org-get-tags nil t)))
             (should-not unread-command-events)
             (should (equal (emacsvox-test--org-queued-words wire)
                            (append '("s" "to" "set," "r" "to" "remove")
                                    (if remove '("Removed" "blue" "from") '("Added" "blue" "to"))
                                    '("1" "task," "1" "unchanged"))))
             (should (= 2 (length history)))
             (should (eq (plist-get (emacsvox-aural-concrete-plan-facts (car plans)) :role)
                         'confirmation-request))
             (should (eq (plist-get (emacsvox-aural-concrete-plan-facts (car (last plans)))
                                    :org-action) 'tags-changed))))))
     "* TODO Apples :blue:\n* TODO Bananas\n* TODO Cherries\n")))

(ert-deftest emacsvox-org-agenda-archive-tag ()
  "Announce the tag action once and only apply it to tasks Org selected."
  (dolist (loop '(t nil))
    (let ((org-agenda-skip-archived-trees nil))
      (emacsvox-test--org-with-tasks
       t
       (lambda (source)
         (let ((org-agenda-loop-over-headlines-in-active-region loop)
               (transient-mark-mode t)
               (emacsvox-speak-messages nil))
           (dolist (remove '(t nil))
             (set-mark (line-beginning-position 3))
             (activate-mark)
             (pcase-let ((`(,wire ,plans ,history)
                          (emacsvox-test--org-command-output
                           (key-binding (kbd "C-c C-x a")) nil t)))
               (with-current-buffer source
                 (goto-char 1)
                 (should (equal (org-get-tags nil t) (unless remove '("ARCHIVE"))))
                 (outline-next-heading)
                 (should (equal (org-get-tags nil t) (when (and loop remove) '("ARCHIVE"))))
                 (outline-next-heading)
                 (should-not (org-get-tags nil t)))
               (should (= 1 (length history)))
               (should (= 1 (cl-count-if (lambda (line) (string-search "/button." line))
                                         (split-string wire "\n"))))
               (should (equal (emacsvox-test--org-queued-words wire)
                              (if loop '("2" "archive" "tags" "changed")
                                (list "Archive" "tag" (if remove "removed" "added") "Apples"))))
               (should (eq (plist-get (emacsvox-aural-concrete-plan-facts (car plans))
                                      :org-action) 'option-toggled))))))
       "* TODO Apples :ARCHIVE:\n* TODO Bananas\n* TODO Cherries\n"))))

(ert-deftest emacsvox-org-agenda-property-and-effort ()
  "Confirm one property or effort edit once, without reading arbitrary values."
  (dolist (effort '(nil t))
    (emacsvox-test--org-with-tasks
     t
     (lambda (source)
       (let* ((org-last-set-property nil) (org-last-set-property-value nil)
              (command (key-binding (kbd (if effort "e" "C-c C-x p"))))
              (value (if effort "1:30" "Violet"))
              (field (if effort org-effort-property "SAMPLE"))
              (action (if effort 'effort-changed 'property-changed)))
         (dolist (repeat '(nil t))
           (cl-letf (((symbol-function 'org-read-property-name) (lambda () field))
                     ((symbol-function 'org-read-property-value) (lambda (&rest _) value))
                     ((symbol-function 'completing-read) (lambda (&rest _) value)))
             (pcase-let ((`(,wire ,plans ,history)
                          (emacsvox-test--org-command-output command nil t)))
               (should (equal (org-entry-get (org-get-at-bol 'org-hd-marker) field) value))
               (should (eq (marker-buffer (org-get-at-bol 'org-hd-marker)) source))
               (should (= 1 (length history)))
               (should-not (string-search "Violet" (format "%S" (list wire plans history))))
               (should (equal (emacsvox-test--org-queued-words wire)
                              (if effort '("Effort" "1:30" "Apples")
                                (list "Property" "SAMPLE" (if repeat "unchanged" "set") "Apples"))))
               (should (eq repeat (not (string-search "/button." wire))))
               (let ((facts (emacsvox-aural-concrete-plan-facts (car plans))))
                 (should (eq (plist-get facts :role) 'org-agenda-entry))
                 (should (eq (plist-get facts :org-action) (unless repeat action))))))))))))

(ert-deftest emacsvox-org-agenda-property-and-effort-selection ()
  "Compare actual edits when one selected task already has the requested value."
  (dolist (effort '(nil t))
    (emacsvox-test--org-with-tasks
     t
     (lambda (source)
       (let ((org-agenda-loop-over-headlines-in-active-region t)
             (transient-mark-mode t) (org-last-set-property nil) (org-last-set-property-value nil)
             (command (if effort 'org-agenda-set-effort 'org-agenda-set-property))
             (emacsvox-speak-messages nil))
         (set-mark (point-max))
         (activate-mark)
         (cl-letf (((symbol-function 'org-read-property-name) (lambda () "SAMPLE"))
                   ((symbol-function 'org-read-property-value) (lambda (&rest _) "Violet"))
                   ((symbol-function 'completing-read) (lambda (&rest _) "1:00")))
           (pcase-let ((`(,wire ,_ ,history)
                        (emacsvox-test--org-command-output command nil t)))
             (with-current-buffer source
               (goto-char 1)
               (dotimes (_ 3)
                 (should (equal (org-entry-get nil (if effort org-effort-property "SAMPLE"))
                                (if effort "1:00" "Violet")))
                 (outline-next-heading)))
             (should (= 1 (length history)))
             (should (equal (emacsvox-test--org-queued-words wire)
                            (list "2" (if effort "efforts" "properties") "set,"
                                  "1" "unchanged")))))))
     (concat "* TODO Apples\n* TODO Bananas\n"
             ":PROPERTIES:\n:SAMPLE: Violet\n:Effort: 1:00\n:END:\n* TODO Cherries\n"))))

(ert-deftest emacsvox-org-agenda-kill-selection-and-confirmations ()
  "C-k follows Org's region setting and asks about each deletion when configured."
  (dolist (loop '(t nil))
    (dolist (confirm '(t nil))
      (emacsvox-test--org-with-tasks
       t
       (lambda (source)
         (let ((org-agenda-loop-over-headlines-in-active-region loop)
               (org-agenda-confirm-kill confirm) (transient-mark-mode t)
               (emacsvox-speak-messages nil) (asked 0))
           (set-mark (line-beginning-position 3))
           (activate-mark)
           (cl-letf (((symbol-function 'y-or-n-p)
                      (lambda (&rest _) (cl-incf asked) t)))
             (pcase-let ((`(,wire ,plans ,history)
                          (emacsvox-test--org-command-output (key-binding (kbd "C-k")) nil t)))
               (with-current-buffer source
                 (should (equal (buffer-string)
                                (if loop "* TODO Cherries\n"
                                  "* TODO Bananas\n* TODO Cherries\n"))))
               (should (= asked (cond ((not confirm) 0) (loop 2) (t 1))))
               (should (= 1 (length history)))
               (should (= 1 (cl-count-if (lambda (line) (string-search "/delete-object." line))
                                         (split-string wire "\n"))))
               (when loop
                 (should (equal (emacsvox-test--org-queued-words wire) '("2" "deleted"))))
               (should (eq (plist-get (emacsvox-aural-concrete-plan-facts (car plans))
                                      :org-action) 'agenda-entry-deleted))))))
       "* TODO Apples\n* TODO Bananas\n* TODO Cherries\n"))))

(ert-deftest emacsvox-org-agenda-kill-refused ()
  "Report earlier deletions when a later question is refused or cancelled."
  (dolist (refuse '(first second quit))
    (emacsvox-test--org-with-tasks
     t
     (lambda (source)
       (let ((org-agenda-loop-over-headlines-in-active-region t)
             (org-agenda-confirm-kill t) (transient-mark-mode t)
             (emacsvox-speak-messages nil) (asked 0)
             (this-command 'org-agenda-kill) (current-prefix-arg nil))
         (set-mark (point-max))
         (activate-mark)
         (cl-letf (((symbol-function 'y-or-n-p)
                    (lambda (&rest _)
                      (cond ((= (cl-incf asked) 1) (not (eq refuse 'first)))
                            ((eq refuse 'quit) (signal 'quit nil))
                            (t nil)))))
           (let ((failure (condition-case err (call-interactively this-command)
                            ((quit error) err))))
             (should (= asked (if (eq refuse 'first) 1 2)))
             (should (eq (car failure) (if (eq refuse 'quit) 'quit 'error)))
             (with-current-buffer source
               (should (equal (buffer-string)
                              (concat (when (eq refuse 'first) "* TODO Apples\n")
                                      "* TODO Bananas\n* Destination\n"))))
             (should (equal (emacsvox--command-error-text failure)
                            (pcase refuse
                              ('first "Abort")
                              ('second "Abort, 1 deleted")
                              ('quit "Quit, 1 deleted")))))))))))

(ert-deftest emacsvox-org-agenda-interrupted-dates ()
  "An interrupted selection keeps its edits and reports them with the original quit."
  (dolist (command '(org-agenda-schedule org-agenda-deadline org-schedule org-deadline))
    (dolist (completed '(0 1))
      (emacsvox-test--org-with-tasks
       (memq command '(org-agenda-schedule org-agenda-deadline))
       (lambda (source)
         (let* ((org-agenda-loop-over-headlines-in-active-region t)
                (org-loop-over-headlines-in-active-region t)
                (transient-mark-mode t) (org-time-was-given nil)
                (org-log-reschedule nil) (org-log-redeadline nil)
                (schedule (memq command '(org-agenda-schedule org-schedule)))
                (field (if schedule "SCHEDULED" "DEADLINE"))
                (this-command command) (current-prefix-arg nil)
                (emacsvox-speak-messages nil) (asked 0))
           (set-mark (point-max))
           (activate-mark)
           (cl-letf (((symbol-function 'org-read-date)
                      (lambda (&rest _)
                        (if (> (cl-incf asked) completed)
                            (signal 'minibuffer-quit nil)
                          (encode-time 0 0 0 18 12 2026)))))
             (let ((failure (condition-case err (call-interactively command)
                              (quit err))))
               (should (eq (car failure) 'minibuffer-quit))
               (should (= asked (1+ completed)))
               (with-current-buffer source
                 (goto-char 1)
                 (should (equal (org-entry-get nil field)
                                (and (= completed 1) "<2026-12-18 Fri>")))
                 (outline-next-heading)
                 (should-not (org-entry-get nil field)))
               (should (equal (emacsvox--command-error-text failure)
                              (cond ((zerop completed) "Quit")
                                    (schedule "Quit, 1 scheduled")
                                    (t "Quit, 1 deadline set"))))))))))))

(ert-deftest emacsvox-org-agenda-planning-folded-source ()
  "Give the actual date, including its repeater, when changing a folded task."
  (emacsvox-test--org-with-tasks
   t
   (lambda (source)
     (with-current-buffer source
       (goto-char 1)
       (org-fold-hide-subtree))
     (let ((org-log-reschedule nil) (org-time-was-given nil))
       (cl-letf (((symbol-function 'org-read-date)
                  (lambda (&rest _) (encode-time 0 0 0 18 12 2026))))
         (let ((wire (car (emacsvox-test--org-command-output 'org-agenda-schedule))))
           (with-current-buffer source
             (goto-char 1)
             (should (invisible-p (line-end-position)))
             (should (equal (org-entry-get nil "SCHEDULED") "<2026-12-18 Fri +1w>")))
           (should (string-search "2026-12-18" wire))
           (should (string-search "1w" wire))))))
   "* TODO Apples\nSCHEDULED: <2026-12-11 Fri +1w> DEADLINE: <2026-12-21 Mon>\n* TODO Bananas\n"))

(ert-deftest emacsvox-org-agenda-planning-total-counts-selected-tasks ()
  "Count only the dates actually removed in the selection."
  (dolist (command '(org-agenda-schedule org-agenda-deadline org-schedule org-deadline))
    (let* ((schedule (memq command '(org-agenda-schedule org-schedule)))
           (stamp (concat (if schedule "SCHEDULED" "DEADLINE") ": <2026-12-18 Fri>\n")))
      (emacsvox-test--org-with-tasks
       (memq command '(org-agenda-schedule org-agenda-deadline))
       (lambda (source)
         (let ((org-agenda-loop-over-headlines-in-active-region t)
               (org-loop-over-headlines-in-active-region t)
               (transient-mark-mode t)
               (org-log-reschedule nil) (org-log-redeadline nil))
           (set-mark (point-max))
           (activate-mark)
           (pcase-let ((`(,wire ,plans ,history)
                        (emacsvox-test--org-command-output command '(4) t)))
             (with-current-buffer source
               (should (equal (buffer-string) "* TODO Apples\n* TODO Bananas\n* TODO Cherries\n")))
             (should (equal (emacsvox-test--org-queued-words wire)
                            (list "2" (if schedule "schedules" "deadlines") "removed,"
                                  "1" "unchanged")))
             (should (= 1 (length history)))
             (should (= 1 (cl-count-if (lambda (packet) (string-search "/button." packet))
                                       (split-string wire "\n"))))
             (should (eq (plist-get (emacsvox-aural-concrete-plan-facts (car plans))
                                    :role) 'org-content)))))
       (concat "* TODO Apples\n" stamp "* TODO Bananas\n* TODO Cherries\n" stamp)))))

(ert-deftest emacsvox-org-agenda-priority-changes-and-removal ()
  "Check the edited heading, priority voice, action and cue against the command."
  (emacsvox-test--org-with-tasks
   t
   (lambda (source)
     (let ((emacsvox-speak-messages nil))
       (dolist (step '((org-agenda-priority ?b "B" t) (org-agenda-priority ?b "B" nil)
                       (org-agenda-priority-up nil "A" t) (org-agenda-priority-up nil nil t)
                       (org-agenda-priority-down nil "B" t)))
         (pcase-let* ((`(,command ,key ,priority ,changed) step)
                      (unread-command-events (when key (list key)))
                      (`(,wire ,plans ,history)
                       (emacsvox-test--org-command-output command nil t)))
           (with-current-buffer source
             (goto-char (point-min))
             (should (equal (and (looking-at org-priority-regexp) (match-string 2))
                            priority)))
           (should (equal (emacsvox-test--org-queued-words wire)
                          (list "Priority" (or priority "removed") "Apples")))
           (should (eq (not (string-search "/button." wire)) (not changed)))
           (should (= 1 (length history)))
           (dolist (plan plans)
             (let ((facts (emacsvox-aural-concrete-plan-facts plan)))
               (should (eq (plist-get facts :role) 'org-agenda-entry))
               (should (eq (plist-get facts :org-action) (and changed 'priority-changed)))))))))))

(ert-deftest emacsvox-org-priority-score-is-an-inspection ()
  "Read Org's actual score on each request in the agenda and the source file."
  (dolist (agenda '(t nil))
    (emacsvox-test--org-with-tasks
     agenda
     (lambda (source)
       (let ((emacsvox-speak-messages nil)
             (snapshot (with-current-buffer source (buffer-string))))
         (dolist (command (list (if agenda 'org-agenda-priority 'org-priority)
                                'org-priority-show 'org-show-priority))
           (dotimes (_ 2)
             (pcase-let* ((prefix (when (memq command '(org-agenda-priority org-priority)) '(4)))
                          (`(,wire ,plans ,history)
                           (emacsvox-test--org-command-output command prefix t))
                          (facts (emacsvox-aural-concrete-plan-facts (car plans))))
               (should (equal snapshot (with-current-buffer source (buffer-string))))
               (should (equal (emacsvox-test--org-queued-words wire) '("Priority" "is" "2000")))
               (should-not (string-search "/button." wire))
               (should (= 1 (length history)))
               (should (eq (plist-get facts :role) (if agenda 'org-agenda-entry 'heading)))
               (should-not (plist-get facts :events))
               (should-not (plist-get facts :org-action)))))))
     "* TODO [#A] Apples\n* TODO Bananas\n")))

(ert-deftest emacsvox-org-agenda-filter-preserves-informative-message ()
  "An agenda filter submits Org's final message once through native policy."
  (let ((ems--interactive-fn-name 'org-agenda-filter)
        (emacsvox-speak-messages t)
        (messages '("Before" "Filtered by tag work"))
        submissions)
    (cl-letf
        (((symbol-function 'current-message)
          (lambda () (pop messages)))
         ((symbol-function 'emacsvox-aural-submit)
          (lambda (content &rest arguments)
            (push (cons content arguments) submissions))))
      (emacsvox--advice-org-agenda-filter-around
       (lambda (&rest _)
         (should-not emacsvox-speak-messages))))
    (should (= (length submissions) 1))
    (should (equal (caar submissions) "Filtered by tag work"))
    (should
     (equal
      (plist-get (cdar submissions) :facts)
      '(:role org-agenda-entry :events (state-changed)
        :org-action agenda-filter-changed)))))

(ert-deftest emacsvox-org-table-movement-feedback-remains-unconditional ()
  "Table movement always reports the current cell."
  (let* ((ems--interactive-fn-name nil)
         events
         (emacsvox-org-table-after-movement-function
          (lambda () (push 'table-cell events))))
    (emacsvox--advice-org-table-next-field-after)
    (should (equal events '(table-cell)))))

(ert-deftest emacsvox-org-table-copy-down-keeps-the-inputs-of-an-increment ()
  "Follow marked numbers through ordinary copies and fixed or inferred steps."
  (dolist (step '((nil "12345670" "12345670" t)
                  (1 "12345670" "12345671" t)
                  (1 "12345660" "12345671" nil)
                  (t "12345660" "12345680" t)
                  (t "12345670" "12345680" t)
                  (t "Count" "12345671" nil)))
    (dolist (kind '(marked muted concealed))
      (with-temp-buffer
        (emacsvox-test--activate-org-mode #'org-mode)
        (pcase-let ((`(,org-table-copy-increment ,from ,expected ,protected) step)
                    (voice-lock-mode t))
          (insert "| Tree  | " (if (equal from "Count") "Count" "12345660")
                  " |\n| Pears | 12345670 |\n| Lemon | 3467 |\n")
          (goto-char (point-min))
          (search-forward from)
          (let ((beg (match-beginning 0)))
            (pcase kind
              ('marked (overlay-put (make-overlay beg (point)) 'secret t))
              ('muted (overlay-put (make-overlay beg (point)) 'personality 'inaudible))
              ('concealed
               (put-text-property beg (point) 'emacsvox-aural--password-source 'concealed))))
          (goto-char (point-min))
          (search-forward "1234567")
          (let ((out (emacsvox-test--command-output #'org-table-copy-down)))
            (ert-info ((format "%S %S" step kind))
              (should (equal (org-table-get nil nil) expected))
              (should (length= (cadr out) 1))
              (if protected
                  (pcase kind
                    ('marked (emacsvox-test--check-live-only out expected))
                    ('muted (should-not (string-search expected (car out))))
                    ('concealed (should-not (string-search expected (prin1-to-string out)))))
                (should (string-search expected (car out)))
                (should (string-search expected (nth 2 out)))))))))))

(ert-deftest emacsvox-org-table-increment-uses-matching-labels-and-dates ()
  "Carry the step from matching rows while keeping unrelated headings separate."
  (dolist (step '(("Card42" "Card51" "Card60" t)
                  ("Item42" "Card51" "Card52" nil)
                  ("132Box" "190Box" "248Box" t)
                  ("132Tin" "190Box" "191Box" nil)
                  ("<2027-02-01 Mon>" "<2027-02-03 Wed>" "<2027-02-05 Fri>" t)))
    (with-temp-buffer
      (emacsvox-test--activate-org-mode #'org-mode)
      (let ((org-table-copy-increment t))
        (insert "| " (car step) " |\n| " (cadr step) " |\n| Old |\n")
        (goto-char (point-min))
        (search-forward (car step))
        (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)
        (search-forward (cadr step))
        (let ((out (emacsvox-test--command-output #'org-table-copy-down))
              (expected (nth 2 step)))
          (should (equal (org-table-get nil nil) expected))
          (if (nth 3 step)
              (emacsvox-test--check-live-only out (string-trim expected "<" ">"))
            (should (string-search expected (nth 2 out)))))))))

(ert-deftest emacsvox-org-table-copy-down-reports-only-the-result ()
  "The intermediate row move sees the displaced value before Org replaces it."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (insert "| Name | State |\n|------+-------|\n| Blue | North |\n| Gold | South |\n")
    (goto-char (point-min))
    (search-forward "Nor")
    (let* ((org-table-copy-increment nil)
           (emacsvox-org-table-after-movement-function #'emacsvox-org-table-speak-current-element)
           (output (emacsvox-test--org-command-output 'org-table-copy-down))
           (wire (car output))
           (facts (mapcar #'emacsvox-aural-concrete-plan-facts (cadr output))))
      (should (equal (org-table-get 3 2) "North"))
      (should-not (string-search "South" wire))
      (should (string-search "/yank-object." wire))
      (should (string-search "North" wire))
      (should-not (seq-find (lambda (f) (eq (plist-get f :org-action) 'table-navigation))
                            facts))
      (should (seq-find
               (lambda (f)
                 (and (eq (plist-get f :org-action) 'table-changed)
                      (equal (plist-get f :org-table-row) 3)
                      (equal (plist-get f :org-table-column) 2)))
               facts)))))

(defun emacsvox-test--org-queued-words (wire)
  "Collect spoken words from the plain text packets in WIRE."
  (cl-loop for line in (split-string wire "\n")
           when (string-match "\\`q {\\(.*\\)}\\'" line)
           append (split-string (match-string 1 line))))

(ert-deftest emacsvox-org-table-shift-return-moves-up-without-overwriting ()
  "Both forms of Shift Return must skip separators without copying a value."
  (require 'emacsvox-keymap)
  (dolist (key '("S-<return>" "S-RET"))
    (with-temp-buffer
      (let ((org-mode-map (copy-keymap org-mode-map))
            (source (concat "Before\n| Name | State |\n|------+-------|\n"
                            "| Blue | North |\n| Gold | South |\n| Grey | East  |\n"))
            (emacsvox-org-table-after-movement-function
             #'emacsvox-org-table-speak-current-element))
        (emacsvox-test--activate-org-mode #'org-mode)
        (emacsvox-org-update-keys)
        (insert source)
        (goto-char (point-min))
        (search-forward "Sou")
        (let ((command (key-binding (kbd key)))
              (org-table-may-need-update nil))
          (dolist (step '((2 "North") (1 "State") (1 "First row") (1 "First row")))
            (pcase-let* ((before (point))
                         (`(,wire ,plans) (emacsvox-test--org-command-output command))
                         (facts (emacsvox-aural-concrete-plan-facts (car plans))))
              (should (equal source (buffer-string)))
              (should (equal (org-table-current-line) (car step)))
              (should (= 2 (org-table-current-column)))
              (should-not (org-at-table-hline-p))
              (should (= (length plans) 1))
              (should (equal (emacsvox-test--org-queued-words wire) (split-string (cadr step))))
              (should-not (string-search "/yank-object." wire))
              (should (eq (plist-get facts :role) 'org-table))
              (should (= (car step) (plist-get facts :org-table-row)))
              (should (= 2 (plist-get facts :org-table-column)))
              (if (equal (cadr step) "First row")
                  (progn
                    (should (= before (point)))
                    (should-not (memq 'focus-entered (plist-get facts :events))))
                (should (memq 'focus-entered (plist-get facts :events)))))))))))

(ert-deftest emacsvox-org-table-previous-row-requires-a-data-field ()
  "No new line or movement outside a table cell, including at the separator."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (let ((source "Before\n| Data |\n|------|\n| Row  |\n"))
      (insert source)
      (dolist (pos '(1 4 8 19))
        (goto-char pos)
        (should-error (emacsvox-test--org-command-output 'org-table-previous-row)
                      :type 'user-error)
        (should (= pos (point)))
        (should (equal source (buffer-string)))))))

(ert-deftest emacsvox-org-table-previous-row-keeps-point-without-matching-column ()
  "Preserve point when the previous row lacks this field and alignment is off."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (insert "| One |\n| Two | Here |\n")
    (search-backward "Here")
    (let ((before (point)) (org-table-automatic-realign nil))
      (should-error (call-interactively 'org-table-previous-row) :type 'user-error)
      (should (= before (point)))
      (should (equal "Here" (org-table-get nil nil))))))

(ert-deftest emacsvox-org-table-move-describes-the-resulting-cell ()
  "Use one table change for direct row and column moves and their Meta keys."
  (dolist (step '(("M-<left>" nil 2 1)
                  ("M-<right>" nil 2 3)
                  ("M-<up>" nil 1 2)
                  ("M-<down>" nil 3 2)
                  (org-table-move-column (4) 2 1)
                  (org-table-move-column nil 2 3)
                  (org-table-move-row (4) 1 2)
                  (org-table-move-row nil 3 2)
                  (org-table-move-column-left nil 2 1)
                  (org-table-move-row-down nil 3 2)))
    (with-temp-buffer
      (emacsvox-test--activate-org-mode #'org-mode)
      (insert "| Blue | West  | 1 |\n| Gold | North | 2 |\n| Grey | South | 3 |\n")
      (goto-char (point-min))
      (search-forward "Nor")
      (pcase-let* ((`(,key ,prefix ,row ,column) step)
                   (command (if (symbolp key) key (key-binding (kbd key))))
                   (`(,wire ,plans) (emacsvox-test--org-command-output command prefix))
                   (plan (car plans)))
        (ert-info ((format "%S" step))
          (should (equal (org-table-get row column) "North"))
          (should (equal (org-table-get nil nil) "North"))
          (should (= 1 (length plans)))
          (should (equal (emacsvox-test--org-queued-words wire) '("North")))
          (should (string-search "/button." wire))
          (should-not (string-search "/large-movement." wire))
          (let ((facts (emacsvox-aural-concrete-plan-facts plan)))
            (should (eq (plist-get facts :role) 'org-table))
            (should (eq (plist-get facts :org-action) 'table-changed))
            (should (equal (plist-get facts :events) '(state-changed)))
            (should (= row (plist-get facts :org-table-row)))
            (should (= column (plist-get facts :org-table-column)))))))))

(ert-deftest emacsvox-org-table-moves-follow-speech-overlays-through-undo ()
  "Keep a standalone speech overlay with its cell through moves, undo and redo."
  (dolist (command '(org-table-move-column-right org-table-move-column-left
                     org-table-move-row-up org-table-move-row-down))
    (dolist (kind '(marked muted))
      (with-temp-buffer
        (emacsvox-test--activate-org-mode #'org-mode)
        (insert "| Tree |   11 | Plum |\n| Pears | North | South |\n| Lemon | 3467 | East |\n")
        (goto-char (point-min))
        (search-forward "North")
        (let* ((voice-lock-mode t) (org-table-fix-formulas-confirm nil)
               (ov (make-overlay (match-beginning 0) (point)))
               (marked (eq kind 'marked)))
          (if marked (overlay-put ov 'secret t) (overlay-put ov 'personality 'inaudible))
          (backward-char)
          (buffer-enable-undo)
          (setq buffer-undo-list nil)
          (let ((out (emacsvox-test--command-output command)))
            (if marked (emacsvox-test--check-live-only out "North")
              (should-not (string-search "North" (car out)))))
          (dotimes (n 5)
            (when (> n 0)
              (undo-boundary)
              (if (cl-oddp n) (undo-only 1) (undo-redo 1)))
            (save-excursion
              (goto-char (point-min))
              (search-forward "North")
              (should (= (overlay-start ov) (match-beginning 0)))
              (should (= (overlay-end ov) (point)))
              (dolist (bounds (list (cons (point-min) (overlay-start ov))
                                    (cons (overlay-end ov) (point-max))))
                (should-not (emacsvox-org--field-protection (car bounds) (cdr bounds))))))
          (delete-overlay ov)
          (should-not (emacsvox-org--field-protection (point-min) (point-max))))))))

(ert-deftest emacsvox-org-table-align-keeps-equal-fields-distinct ()
  "Tab, alignment and undo should keep a mute and a mark on separate cells."
  (dolist (command '(org-table-align org-table-next-field org-ctrl-c-ctrl-c))
    (with-temp-buffer
      (emacsvox-test--activate-org-mode #'org-mode)
      (insert "| Head | Description | Another |\n|--+--+--|\n|A|Pears|Pears|\n")
      (goto-char (point-min))
      (search-forward "Pears")
      (let* ((quiet (make-overlay (match-beginning 0) (point)))
             (marked (progn (search-forward "Pears")
                            (make-overlay (match-beginning 0) (point))))
             (voice-lock-mode t)
             (org-table-may-need-update t))
        (overlay-put quiet 'personality 'inaudible)
        (overlay-put marked 'secret t)
        (goto-char (1+ (overlay-start quiet)))
        (buffer-enable-undo)
        (setq buffer-undo-list nil)
        (let ((out (emacsvox-test--command-output command)))
          (when (eq command 'org-table-next-field)
            (emacsvox-test--check-live-only out "Pears")))
        (should-not (string-search "|A|" (buffer-string)))
        (dotimes (n 3)
          (when (> n 0)
            (undo-boundary)
            (if (= n 1) (undo-only 1) (undo-redo 1)))
          (save-excursion
            (goto-char (point-min))
            (dolist (ov (list quiet marked))
              (search-forward "Pears")
              (let ((beg (match-beginning 0)))
                (should (= beg (overlay-start ov)))
                (should (= (point) (overlay-end ov)))
                (should (eq (emacsvox-aural--word-protection beg (point))
                            (and (eq ov marked) 'hidden)))
                (should (eq (not (emacsvox-speak--muted-character-p beg)) (eq ov marked)))))))
        (delete-overlay quiet)
        (delete-overlay marked)
        (should-not (emacsvox-org--field-protection (point-min) (point-max)))))))

(ert-deftest emacsvox-org-table-columns-keep-adjacent-marks-apart ()
  "Realigning a whole row should keep speech marks on the correct equal cells."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (insert "| Apple Cake | Pineapple | Orange Cream |\n| Left | Same | Same |\n")
    (goto-char (point-min))
    (search-forward "Same")
    (let ((voice-lock-mode t) (org-table-fix-formulas-confirm nil)
          (quiet (make-overlay (match-beginning 0) (point)))
          (face (make-overlay 3 6)))
      (overlay-put quiet 'personality 'inaudible)
      (overlay-put face 'face 'bold)
      (search-forward "Same")
      (let ((marked (make-overlay (match-beginning 0) (point))))
        (overlay-put marked 'secret t)
        (goto-char (1+ (overlay-start quiet)))
        (let ((out (emacsvox-test--command-output #'org-table-move-column-right)))
          (should-not (string-search "Same" (car out))))
        (goto-char (point-min))
        (search-forward "Same")
        (should (= (overlay-start marked) (match-beginning 0)))
        (should (eq (emacsvox-aural--word-protection (match-beginning 0) (point)) 'hidden))
        (search-forward "Same")
        (should (= (overlay-start quiet) (match-beginning 0)))
        (should-not (emacsvox-aural--word-protection (match-beginning 0) (point)))
        (should (eq (overlay-get face 'face) 'bold))
        (delete-overlay quiet)
        (delete-overlay marked)
        (should-not (emacsvox-org--field-protection (point-min) (point-max)))))))

(ert-deftest emacsvox-org-table-undo-honours-removed-speech-mark ()
  "Undo the table edit without reintroducing an explicitly removed mark."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (insert "| North | West |\n")
    (goto-char 4)
    (let ((mark (make-overlay 3 8)) (org-table-fix-formulas-confirm nil))
      (overlay-put mark 'secret t)
      (buffer-enable-undo)
      (setq buffer-undo-list nil)
      (emacsvox-test--command-output #'org-table-move-column-right)
      (delete-overlay mark)
      (undo-boundary)
      (undo-only 1)
      (should (equal (buffer-string) "| North | West |\n"))
      (should-not (overlay-buffer mark))
      (should-not (emacsvox-org--field-protection (point-min) (point-max))))))

(ert-deftest emacsvox-org-table-refused-move-keeps-undo-history ()
  "Keep the existing undo list and overlay on a failed move."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (buffer-enable-undo)
    (insert "| North | West |\n")
    (goto-char 4)
    (let ((mark (make-overlay 3 8)))
      (overlay-put mark 'secret t)
      (let ((before buffer-undo-list))
        (dolist (cmd '(org-table-move-column-left org-table-move-row-up))
          (should-error (emacsvox-test--command-output cmd) :type 'user-error)
          (should (eq buffer-undo-list before))
          (should (equal (buffer-substring (overlay-start mark) (overlay-end mark)) "North")))))))

(ert-deftest emacsvox-org-table-move-error-does-not-report-success ()
  "Keep the table and the original error when the row cannot move."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (insert "| North | West |\n")
    (goto-char 4)
    (should-not (emacsvox-test--capture-org-submissions
                  (should-error (call-interactively 'org-table-move-row)
                                :type 'user-error)))
    (should (= (point) 4))
    (should (equal (buffer-string) "| North | West |\n"))))

(ert-deftest emacsvox-org-meta-table-keys-keep-only-the-edit-result ()
  "Table editing through the Meta keys must not interrupt the new cell."
  (dolist (step '(("M-S-<up>" "South" delete-object 2 2)
                  ("M-S-<down>" "space" open-object 2 1)
                  ("M-S-<left>" "2" delete-object 2 2)
                  ("M-S-<right>" "space" open-object 2 2)))
    (with-temp-buffer
      (emacsvox-test--activate-org-mode #'org-mode)
      (insert "| Name | State | Count |\n|------+-------+-------|\n"
              "| Blue | North |     2 |\n| Gold | South |     4 |\n")
      (goto-char (point-min))
      (search-forward "Nort")
      (pcase-let* ((`(,key ,word ,icon ,row ,column) step)
                   (`(,wire ,plans)
                    (emacsvox-test--org-command-output (key-binding (kbd key))))
                   (facts (emacsvox-aural-concrete-plan-facts (car plans))))
        (should (= (length plans) 1))
        (should (equal (emacsvox-test--org-queued-words wire) (list word)))
        (should (string-search (format "/%s." icon) wire))
        (should-not (string-search "/large-movement." wire))
        (should (eq (plist-get facts :org-action) 'table-changed))
        (should (= row (org-table-current-line) (plist-get facts :org-table-row)))
        (should (= column (org-table-current-column) (plist-get facts :org-table-column)))
        (should (equal (org-table-get row column)
                       (if (equal word "space") "" word)))))))

(ert-deftest emacsvox-org-meta-keys-keep-one-heading-edit-and-list-fallback ()
  "Check delegated edits and a Meta command with no nested feedback."
  (dolist (step '(("M-<down>" "Plan" 5 ("Plan") heading-edited)
                  ("M-<right>" "Draft" 3 ("Draft") heading-edited)
                  ("M-RET" "Pl" 3 ("an") heading-edited)
                  ("M-<up>" "blue" 4 ("-" "blue") nil)))
    (with-temp-buffer
      (emacsvox-test--activate-org-mode #'org-mode)
      (insert "* Work\n** Plan\n** Draft\n- red\n- blue\n")
      (goto-char (point-min))
      (pcase-let* ((`(,key ,source ,line ,expected ,action) step)
                   (_ (search-forward source))
                   (`(,wire ,plans)
                    (emacsvox-test--org-command-output (key-binding (kbd key))))
                   (facts (emacsvox-aural-concrete-plan-facts (car plans))))
        (should (= (line-number-at-pos) line))
        (should (= (length plans) 1))
        (should (equal (emacsvox-test--org-queued-words wire) expected))
        (when action
          (should (eq (plist-get facts :org-action) action))
          (should (eq (plist-get facts :role) 'heading))
          (should (equal (plist-get facts :events) '(object-changed)))
          (should (= (org-outline-level) (plist-get facts :level))))))))

(ert-deftest emacsvox-org-table-headers-distinguish-positions-with-equal-text ()
  "Read each requested cell once even at the top or left edge."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (insert "| Name | State |\n|------+-------|\n| Blue | Blue  |\n")
    (dolist (sample '((1 1 ("Name") cell)
                      (1 2 ("Name" "State") cell-with-row-header)
                      (2 1 ("Name" "Blue") cell-with-column-header)
                      (2 2 ("Blue" "State" "Blue") cell-with-both-headers)
                      (2 1 ("Blue") cell emacsvox-org-table-speak-row-header-and-element)
                      (1 2 ("State") cell emacsvox-org-table-speak-column-header-and-element)))
      (pcase-let* ((`(,row ,column ,words ,presentation . ,command) sample))
        (goto-char (point-min))
        (org-table-goto-line row)
        (org-table-goto-column column)
        (let* ((output (emacsvox-test--org-command-output
                        (or (car command) #'emacsvox-org-table-speak-both-headers-and-element)))
               (facts (emacsvox-aural-concrete-plan-facts (caadr output))))
          (should (equal (emacsvox-test--org-queued-words (car output)) words))
          (should (eq (plist-get facts :org-table-presentation) presentation))
          (should (= row (plist-get facts :org-table-row)))
          (should (= column (plist-get facts :org-table-column))))))))

(ert-deftest emacsvox-org-table-reads-empty-fields-and-skips-empty-titles ()
  "Give empty values a word and identify the headers actually spoken."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (insert "|      | Count |      |\n|------+-------+------|\n| Gold |       | West |\n|      |     2 |      |\n")
    (dolist (sample '((1 1 ("space") cell)
                      (2 2 ("Gold" "Count" "space") cell-with-both-headers)
                      (2 3 ("Gold" "West") cell-with-row-header)
                      (3 2 ("Count" "2") cell-with-column-header)
                      (3 3 ("space") cell)
                      (2 3 ("space") column-header emacsvox-org-table-speak-column-header)
                      (3 2 ("space") row-header emacsvox-org-table-speak-row-header)))
      (pcase-let ((`(,row ,column ,words ,presentation . ,command) sample))
        (goto-char (point-min))
        (org-table-goto-line row)
        (org-table-goto-column column)
        (pcase-let* ((before (point))
                     (`(,wire ,plans)
                      (emacsvox-test--org-command-output
                       (or (car command) #'emacsvox-org-table-speak-both-headers-and-element))))
          (should (= before (point)))
          (should (equal words (emacsvox-test--org-queued-words wire)))
          (should (= 1 (length plans)))
          (let ((facts (emacsvox-aural-concrete-plan-facts (car plans))))
            (should (eq (plist-get facts :org-table-presentation) presentation))
            (should (= row (plist-get facts :org-table-row)))
            (should (= column (plist-get facts :org-table-column)))))))))

(ert-deftest emacsvox-org-table-custom-empty-phrase ()
  "Read an empty value or requested header with the shared wording."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (insert "| Name |      |\n|------+------|\n| Gold |      |\n| Blue | West |\n")
    (goto-char (point-min))
    (search-forward "Gold")
    (org-table-goto-column 2)
    (let ((emacsvox-table-reader-empty-cell-phrase "No value"))
      (dolist (command '(emacsvox-org-table-speak-current-element
                         emacsvox-org-table-speak-column-header
                         emacsvox-org-table-speak-both-headers-and-element
                         org-table-move-row))
        (let* ((output (emacsvox-test--org-command-output command))
               (words (emacsvox-test--org-queued-words (car output))))
          (should (equal words (if (eq command 'emacsvox-org-table-speak-both-headers-and-element)
                                   '("Gold" "No" "value")
                                 '("No" "value"))))))
      (should (equal (org-table-get 3 2) "")))
    (let ((emacsvox-table-reader-empty-cell-phrase "  "))
      (should (equal (emacsvox-test--org-queued-words
                      (car (emacsvox-test--org-command-output
                            'emacsvox-org-table-speak-current-element)))
                     '("space"))))))

(ert-deftest emacsvox-org-table-separator-has-no-cell-coordinates ()
  "Review the horizontal rule in place even in a table with no data."
  (dolist (text '("| Name | Size |\n|------+------|\n| Gold |    2 |\n" "|------+------|\n"))
    (with-temp-buffer
      (emacsvox-test--activate-org-mode #'org-mode)
      (insert text)
      (goto-char (point-min))
      (search-forward "+")
      (let ((before (point)))
        (dolist (command '(emacsvox-org-table-speak-current-element
                           emacsvox-org-table-speak-row-header
                           emacsvox-org-table-speak-column-header
                           emacsvox-org-table-speak-coordinates
                           emacsvox-org-table-speak-both-headers-and-element
                           emacsvox-org-table-speak-row-header-and-element
                           emacsvox-org-table-speak-column-header-and-element))
          (pcase-let ((`(,wire ,plans) (emacsvox-test--org-command-output command)))
            (should (= before (point)))
            (should (equal text (buffer-string)))
            (should (equal (emacsvox-test--org-queued-words wire) '("Table" "separator")))
            (should (= 1 (length plans)))
            (let ((facts (emacsvox-aural-concrete-plan-facts (car plans))))
              (should (eq 'org-table (plist-get facts :role)))
              (should (eq 'table-inspection (plist-get facts :org-action)))
              (dolist (key '(:org-table-presentation :org-table-row :org-table-column))
                (should-not (plist-member facts key))))))))))

(ert-deftest emacsvox-org-table-review-preserves-the-next-edit ()
  "Review the field from its middle, then type at the original position."
  (dolist (command '(emacsvox-org-table-speak-current-element
                     emacsvox-org-table-speak-both-headers-and-element
                     emacsvox-org-table-speak-row-header-and-element
                     emacsvox-org-table-speak-column-header-and-element))
    (with-temp-buffer
      (emacsvox-test--activate-org-mode #'org-mode)
      (insert "| Name | State |\n|------+-------|\n| Blue | North |\n")
      (goto-char (point-min))
      (search-forward "Nor")
      (let* ((point-before (point))
             (output (emacsvox-test--org-command-output command))
             (facts (emacsvox-aural-concrete-plan-facts (caadr output))))
        (should (string-search "North" (car output)))
        (should (eq 'table-inspection (plist-get facts :org-action)))
        (should (= 2 (plist-get facts :org-table-row)))
        (should (= 2 (plist-get facts :org-table-column)))
        (should (= point-before (point)))
        (insert "X")
        (should (equal "NorXth" (org-table-get nil nil)))))))

(ert-deftest emacsvox-org-table-presentation-is-semantic-and-contextual ()
  "Table inspection and movement identify the cell, coordinates, and occasion."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (insert "| Name | Value |\n| Row | Cell  |\n")
    (goto-char (point-min))
    (search-forward "Cell")
    (let (submissions)
      (cl-letf
          (((symbol-function 'emacsvox-org--submit-message-feedback)
            (lambda (facts occasion icon text)
              (push (list facts occasion icon text) submissions))))
        (emacsvox-org-table-speak-current-element)
        (let ((emacsvox-org-table-after-movement-function
               #'emacsvox-org-table-speak-column-header-and-element))
          (emacsvox-org--present-table-after-movement)))
      (setq submissions (nreverse submissions))
      (should (= (length submissions) 2))
      (pcase-let ((`(,facts ,occasion ,icon ,text) (nth 0 submissions)))
        (should (eq occasion 'inspection))
        (should-not icon)
        (should (equal text "Cell"))
        (should (eq (plist-get facts :org-action) 'table-inspection))
        (should (= (plist-get facts :org-table-row) 2))
        (should (= (plist-get facts :org-table-column) 2))
        (should (eq (plist-get facts :org-table-presentation) 'cell)))
      (pcase-let ((`(,facts ,occasion ,icon ,text) (nth 1 submissions)))
        (should (eq occasion 'navigation))
        (should-not icon)
        (should (equal (substring-no-properties text) "Value Cell"))
        (should (eq (plist-get facts :org-action) 'table-navigation))
        (should
         (eq
          (plist-get facts :org-table-presentation)
          'cell-with-column-header))))))

(ert-deftest emacsvox-org-table-command-advice-is-directly-registered ()
  "Org table mutation and inspection commands have named quiet adapters."
  (dolist
      (target
       (append emacsvox-test--org-table-change-around-targets
               emacsvox-test--org-table-message-around-targets))
    (let ((function
           (intern (format "emacsvox--advice-%s-around" target))))
      (should (fboundp target))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-org-table-editor-advice-is-directly-registered ()
  "Org field and formula editor commands have named quiet adapters."
  (dolist (target emacsvox-test--org-table-editor-around-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-around" target))))
      (should (fboundp target))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-org-table-rectangle-keeps-marks-and-reports-each-step-once ()
  "Follow a cut or copied rectangle into a paste that adds a new row."
  (dolist (emacsvox-speak-messages '(nil t))
    (dolist (command '(org-table-copy-region org-table-cut-region org-copy-special org-cut-special))
      (with-temp-buffer
        (emacsvox-test--activate-org-mode #'org-mode)
        (let ((transient-mark-mode t) (voice-lock-mode t)
              (kill-ring (list "Old")) (org-table-clip nil)
              (cut (memq command '(org-table-cut-region org-cut-special))))
          (insert "| Tree  | North | West |\n| Pears | East  | Plum |\n| Lemon | Red | Blue |\n")
          (goto-char (point-min))
          (search-forward "North")
          (overlay-put (make-overlay (match-beginning 0) (point)) 'personality 'inaudible)
          (backward-char)
          (push-mark (point) t t)
          (search-forward "East")
          (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)
          (search-forward "Plum")
          (backward-char)
          (ert-info ((format "%S" command))
            (let ((out (emacsvox-test--command-output command)))
              (should (length= (cadr out) 1))
              (should (string-search (if cut "/delete-object." "/mark-object.") (car out)))
              (should (equal (mapcar (lambda (row) (mapcar #'string-trim row)) org-table-clip)
                             '(("North" "West") ("East" "Plum"))))
              (should (equal (org-table-get 1 2) (if cut "" "North"))))
            (deactivate-mark)
            (goto-char (point-min))
            (search-forward "Red")
            (backward-char)
            (let* ((paste (if (memq command '(org-copy-special org-cut-special))
                              #'org-paste-special #'org-table-paste-rectangle))
                   (out (emacsvox-test--command-output paste)))
              (should (equal (org-table-get 3 2) "North"))
              (should (equal (org-table-get 4 2) "East"))
              (should (length= (cadr out) 1))
              (should (string-search "/yank-object." (car out)))
              (should-not (string-search "North" (car out)))
              (should-not (string-search "space" (car out)))
              (goto-char (point-max))
              (search-backward "East")
              (should (eq (emacsvox-aural--word-protection (point) (+ (point) 4)) 'hidden))
              (should (equal kill-ring '("Old"))))))))))

(ert-deftest emacsvox-org-table-blank-field-respects-the-selected-rectangle ()
  "Clear the selected cells and leave the rest of the table and clipboard alone."
  (dolist (active '(nil t))
    (with-temp-buffer
      (emacsvox-test--activate-org-mode #'org-mode)
      (let ((transient-mark-mode t) (org-table-clip '(("Old"))))
        (insert "|       | ColG | ColV |\n|-------+------+------|\n"
                "| Apple | 1234 | 6881 |\n| Pears | 3467 | 2900 |\n")
        (goto-char (point-min))
        (search-forward "1234")
        (backward-char)
        (when active
          (push-mark (point) t t)
          (search-forward "2900")
          (backward-char))
        (let ((out (emacsvox-test--command-output #'org-table-blank-field)))
          (should (equal (org-table-to-lisp)
                         (list '("" "ColG" "ColV") 'hline
                               (list "Apple" "" (if active "" "6881"))
                               (if active '("Pears" "" "") '("Pears" "3467" "2900")))))
          (should (equal org-table-clip '(("Old"))))
          (should (length= (cadr out) 1))
          (should (string-search "/delete-object." (car out))))))))

(ert-deftest emacsvox-org-table-unchanged-fields-use-inspection-feedback ()
  "Read the cell without an edit cue when there is nothing to change."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (insert "| Pears |       |\n| Apple |  Plum |\n")
    (goto-char (point-min))
    (search-forward "Pea")
    (dolist (step '((org-table-recalculate "Pears")
                    (org-table-blank-field "space")))
      (when (eq (car step) 'org-table-blank-field)
        (search-forward "|  "))
      (let* ((out (emacsvox-test--command-output (car step)))
             (wire (car out))
             (plan (car (cadr out))))
        (should (length= (cadr out) 1))
        (should (equal (emacsvox-test--org-queued-words wire) (cdr step)))
        (should-not (string-match-p "/\\(button\\|delete-object\\)\\." wire))
        (should (eq (plist-get (emacsvox-aural-concrete-plan-facts plan) :org-action)
                    'table-inspected))))))

(ert-deftest emacsvox-org-table-formula-reports-resulting-cell ()
  "Formula evaluation submits the resulting cell and coordinates once."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (insert "| Name | Value |\n| Row  | 1     |\n")
    (goto-char (point-min))
    (search-forward "1")
    (let ((ems--interactive-fn-name 'org-table-eval-formula)
          (emacsvox-speak-messages t)
          message-state
          submissions)
      (cl-letf
          (((symbol-function 'emacsvox-aural-submit)
            (lambda (content &rest arguments)
              (push (cons content arguments) submissions))))
        (emacsvox--advice-org-table-eval-formula-around
         (lambda (&rest _)
           (setq message-state emacsvox-speak-messages)
           (org-table-put 2 2 "42"))))
      (should-not message-state)
      (should (= (length submissions) 1))
      (should (equal (caar submissions) "42"))
      (should
       (equal
        (plist-get (cdar submissions) :facts)
        '(:role org-table :events (state-changed)
          :org-action table-formula-evaluated
          :org-table-row 2 :org-table-column 2
          :org-table-presentation cell)))
      (should (eq (plist-get (cdar submissions) :occasion) 'state-change)))))

(ert-deftest emacsvox-org-table-inspection-repeats-the-result-once ()
  "Read the actual total, coordinates and toggle state on repeated requests."
  (dolist (emacsvox-speak-messages '(nil t))
    (with-temp-buffer
      (emacsvox-test--activate-org-mode #'org-mode)
      (let ((kill-ring nil) (kill-ring-yank-pointer nil)
            (interprogram-cut-function nil) (interprogram-paste-function nil)
            (org-table-overlay-coordinates nil) (org-table-coordinate-overlays nil)
            (org-table-formula-debug nil))
        (insert "| Name  | Count |\n|-------+-------|\n| Pears |  1234 |\n| Apple |  3467 |\n")
        (goto-char (point-min))
        (search-forward "123")
        (dolist (step '((org-table-sum "4701") (org-table-sum "4701")
                        (org-table-field-info "@2$2") (org-table-field-info "@2$2")
                        (org-table-toggle-coordinate-overlays "on")
                        (org-table-toggle-coordinate-overlays "off")
                        (org-table-toggle-formula-debugger "on")
                        (org-table-toggle-formula-debugger "off")))
          (ert-info ((format "%S" step))
            (let ((out (emacsvox-test--command-output (car step))))
              (should (length= (cadr out) 1))
              (should (string-search (cadr step) (car out)))
              (should (equal (car kill-ring) "4701")))))))))

(ert-deftest emacsvox-org-table-sum-uses-only-contributing-cells ()
  "Carry speech protection to the spoken and copied sum of a rectangle."
  (dolist (kind '(marked concealed muted outside))
    (with-temp-buffer
      (emacsvox-test--activate-org-mode #'org-mode)
      (let ((transient-mark-mode t) (voice-lock-mode t)
            (kill-ring nil) (kill-ring-yank-pointer nil)
            (interprogram-cut-function nil) (interprogram-paste-function nil)
            (kill-transform-function #'substring-no-properties))
        (insert "| 8222 |  125 | 1109 |\n| 9972 | 3467 | Text |\n")
        (goto-char (point-min))
        (dolist (word '("8222" "Text"))
          (goto-char (point-min))
          (search-forward word)
          (put-text-property (match-beginning 0) (point)
                             'emacsvox-aural--password-source 'concealed))
        (goto-char (point-min))
        (search-forward "1109")
        (let ((mark (make-overlay (match-beginning 0) (point))))
          (pcase kind
            ('marked (overlay-put mark 'secret t))
            ('muted (overlay-put mark 'personality 'inaudible))
            ('concealed
             (put-text-property (overlay-start mark) (overlay-end mark)
                                'emacsvox-aural--password-source 'concealed))))
        (search-backward "125")
        (push-mark (point) t t)
        (search-forward "Text")
        (let* ((out (emacsvox-test--command-output #'org-table-sum))
               (copied (car kill-ring)))
          (should (length= (cadr out) 1))
          (should (equal copied "4701"))
          (pcase kind
            ('marked
             (emacsvox-test--check-live-only out "4701")
             (should (eq (get-text-property 0 'emacsvox-aural--password-source copied) 'hidden)))
            ('concealed
             (should-not (string-search "4701" (prin1-to-string out)))
             (should (eq (get-text-property 0 'emacsvox-aural--password-source copied)
                         'concealed-text)))
            ('muted
             (should-not (string-search "4701" (car out)))
             (should (eq (get-text-property 0 'personality copied) 'inaudible)))
            ('outside
             (should (string-search "4701" (car out)))
             (should (string-search "4701" (nth 2 out)))
             (should-not (get-text-property 0 'emacsvox-aural--password-source copied)))))))))

(ert-deftest emacsvox-org-table-sum-omits-yank-hint-for-unsaved-results ()
  "Keep the time sum protected and omit a stale yank hint after filtering."
  (dolist (replacement '(nil "Other"))
    (with-temp-buffer
      (emacsvox-test--activate-org-mode #'org-mode)
      (let* ((kill-ring (list "Old")) (kill-ring-yank-pointer kill-ring)
             (interprogram-cut-function nil) (interprogram-paste-function nil)
             (calls 0)
             (kill-transform-function (lambda (_text) (cl-incf calls) replacement)))
        (insert "| First  | 1:40 |\n| Second | 2:24 |\n")
        (goto-char (point-min))
        (search-forward "1:40")
        (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)
        (search-forward "2:24")
        (let ((out (emacsvox-test--command-output #'org-table-sum)))
          (should (= calls 1))
          (should (equal (car kill-ring) (or replacement "Old")))
          (emacsvox-test--check-live-only out "4:04:00")
          (should-not (string-search "will insert" (car out))))))))

(ert-deftest emacsvox-org-table-inspection-preserves-message ()
  "Table inspection submits Org's informative message through native policy."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (insert "| Value |\n| 12    |\n")
    (goto-char (point-min))
    (forward-line)
    (search-forward "12")
    (let ((ems--interactive-fn-name 'org-table-sum)
          (messages '("Before" "Sum: 12"))
          submissions)
      (cl-letf
          (((symbol-function 'current-message)
            (lambda () (pop messages)))
           ((symbol-function 'emacsvox-aural-submit)
            (lambda (content &rest arguments)
              (push (cons content arguments) submissions))))
        (emacsvox--advice-org-table-sum-around
         (lambda (&rest _))))
      (should (= (length submissions) 1))
      (should (equal (caar submissions) "Sum: 12"))
      (should
       (eq
        (plist-get (plist-get (cdar submissions) :facts) :org-action)
        'table-inspected))
      (should (eq (plist-get (cdar submissions) :occasion) 'inspection)))))

(ert-deftest emacsvox-org-table-field-info-uses-the-referenced-sources ()
  "Keep coordinates public and use the selected field, names and equation."
  (dolist (standard '(nil t))
    (dolist (kind '(marked muted concealed other))
      (with-temp-buffer
        (emacsvox-test--activate-org-mode #'org-mode)
        (let ((voice-lock-mode t) (org-table-use-standard-references standard))
          (insert "| ! | ColG  | ColV  |\n|---+-------+-------|\n"
                  "|   |  1234 |  6881 |\n| ^ | NameG | NameV |\n"
                  "#+TBLFM: $2=48675291+$3::$3=84257613+1\n")
          (goto-char (point-min))
          (dolist (word (if (eq kind 'other) '("ColV" "NameV" "84257613")
                          '("ColG" "NameG" "48675291")))
            (search-forward word)
            (let ((beg (match-beginning 0)))
              (pcase kind
                ('marked (overlay-put (make-overlay beg (point)) 'secret t))
                ('muted (overlay-put (make-overlay beg (point)) 'personality 'inaudible))
                (_ (put-text-property beg (point) 'emacsvox-aural--password-source 'concealed)))))
          (goto-char (point-min))
          (search-forward "123")
          (let ((out (emacsvox-test--command-output #'org-table-field-info)))
            (should (length= (cadr out) 1))
            (should (string-search "@2$2" (car out)))
            (dolist (word '("ColG" "NameG" "48675291"))
              (pcase kind
                ('marked (emacsvox-test--check-live-only out word))
                ('muted (should-not (string-search word (car out))))
                ('concealed (should-not (string-search word (prin1-to-string out))))
                ('other (should (string-search word (car out)))
                        (should (string-search word (nth 2 out))))))))))))

(ert-deftest emacsvox-org-table-formula-marks-survive-the-editor ()
  "Keep the original numbers and marks while opening and installing formulas."
  (skip-when (get-buffer "*Edit Formulas*"))
  (dolist (standard '(nil t))
    (save-window-excursion
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (emacsvox-test--activate-org-mode #'org-mode)
        (let ((source (current-buffer)) (org-table-use-standard-references standard))
          (insert "| 42 | 15 |\n#+TBLFM: $2=48675291+$1::$1=84257613+1\n")
          (goto-char (point-min))
          (search-forward "48675291")
          (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)
          (goto-char (point-min))
          (search-forward "15")
          (let ((out (emacsvox-test--command-output #'org-table-edit-formulas)))
            (should-not (eq source (current-buffer)))
            (emacsvox-test--check-live-only out "48675291")
            (save-excursion
              (goto-char (point-min))
              (search-forward "84257613")
              (should-not (emacsvox-aural--word-protection (match-beginning 0) (point))))
            (emacsvox-test--command-output #'org-table-fedit-finish)
            (should (eq source (current-buffer)))
            (goto-char (point-min))
            (search-forward "$2=48675291+$1")
            (search-backward "48675291")
            (should (eq (emacsvox-aural--word-protection (point) (+ (point) 8))
                        'hidden))))))))

(defun emacsvox-test--org-with-table-editor (kind check &optional text)
  "Open a KIND editor on a disposable table with TEXT and run CHECK."
  (let* ((formula (eq kind 'formula))
         (name (if formula "*Edit Formulas*" "*Org Table Edit Field*"))
         (command (if formula #'org-table-edit-formulas #'org-table-edit-field)))
    (when (get-buffer name) (ert-skip "An existing Org table editor is open"))
    (save-window-excursion
      (unwind-protect
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (emacsvox-test--activate-org-mode #'org-mode)
            (let ((source (current-buffer)) (org-table-formula-debug nil)
                  (org-table-use-standard-references nil) (emacsvox-speak-messages t)
                  (org-mode-hook (remq #'emacsvox-org-mode-setup (copy-sequence org-mode-hook))))
              (insert (or text "| Pears | 0 |\n| Nuts | 0 |\n#+TBLFM: $2=32+7\n"))
              (goto-char 4)
              (emacsvox-test--org-command-output command)
              (should (eq (current-buffer) (get-buffer name)))
              (funcall check source (current-buffer))))
        (when-let* ((editor (get-buffer name)))
          (with-current-buffer editor (set-buffer-modified-p nil) (kill-buffer)))))))

(ert-deftest emacsvox-org-table-opening-another-editor-keeps-an-unfinished-draft ()
  "Reuse a clean editor, keep an edited draft and allow reuse after undo."
  (dolist (kind '(field formula))
    (emacsvox-test--org-with-table-editor
     kind
     (lambda (source editor)
       (let ((command (if (eq kind 'field) #'org-table-edit-field #'org-edit-special)))
         (select-window (get-buffer-window source))
         (search-forward "Nuts")
         (emacsvox-test--org-command-output command)
         (should (eq (current-buffer) editor))
         (goto-char (point-max))
         (let ((start (point)))
           (insert " Ginger")
           (select-window (get-buffer-window source))
           (goto-char 4)
           (let ((out (emacsvox-test--org-warning command)))
             (should (length= (cadr out) 1))
             (should (string-search (if (eq kind 'field) "field draft" "formula draft")
                                    (car out)))
             (should-not (string-search "/open-object." (car out))))
           (should (eq (current-buffer) source))
           (with-current-buffer editor
             (should (string-suffix-p " Ginger" (buffer-string)))
             (delete-region start (point-max)))
           (emacsvox-test--org-command-output command)
           (should (eq (current-buffer) editor))
           (when (eq kind 'field) (should (looking-at-p "Pears")))))))))

(ert-deftest emacsvox-org-table-follow-field-pauses-with-an-edited-draft ()
  "Following point, leaving the table and switching off must keep the draft."
  (emacsvox-test--org-with-table-editor
   'field
   (lambda (source editor)
     (with-current-buffer source (org-table-follow-field-mode 1))
     (goto-char (point-max))
     (insert " Ginger")
     (select-window (get-buffer-window source))
     (let ((org-table-exit-follow-field-mode-when-leaving-table t))
       (search-forward "Nuts")
       (org-table-follow-fields-with-editor)
       (should (eq (current-buffer) source))
       (goto-char (point-max))
       (org-table-follow-fields-with-editor)
       (should-error (org-table-follow-field-mode -1) :type 'user-error)
       (should org-table-follow-field-mode)
       (with-current-buffer editor
         (should (string-suffix-p "Pears Ginger" (buffer-string)))
         (should (eq (marker-buffer org-field-marker) source)))))))

(ert-deftest emacsvox-org-table-aborted-formula-does-not-block-another-edit ()
  "An explicit abort discards the edit even when Org leaves its buffer alive."
  (emacsvox-test--org-with-table-editor
   'formula
   (lambda (source _)
     (insert "Changed")
     (emacsvox-test--org-command-output #'org-table-fedit-abort)
     (should (eq (current-buffer) source))
     (emacsvox-test--org-command-output #'org-table-edit-formulas)
     (should (string-search "32+7" (buffer-string)))
     (should-not (string-search "Changed" (buffer-string))))))

(ert-deftest emacsvox-org-table-field-saves-number-signs-below-the-instructions ()
  "The header belongs to Org.  Every line in the body belongs to the cell."
  (emacsvox-test--org-with-table-editor
   'field
   (lambda (source editor)
     (goto-char (point-max))
     (insert "\n#Ginger")
     (overlay-put (make-overlay (- (point) 6) (point)) 'secret t)
     (let ((out (emacsvox-test--command-output (key-binding (kbd "C-c C-c")))))
       (should-not (buffer-live-p editor))
       (should (eq source (current-buffer)))
       (should (equal (org-table-get nil nil) "#Pears #Ginger"))
       (should (length= (cadr out) 1))
       (emacsvox-test--check-live-only out "Ginger")
       (should (string-search "Pears" (car out)))))
   "| #Pears | Pears |\n"))

(ert-deftest emacsvox-org-table-field-cancel-returns-to-the-original-cell ()
  "C-c C-k can discard a draft even when the source was updated."
  (dolist (updated '(nil t))
    (emacsvox-test--org-with-table-editor
     'field
     (lambda (source editor)
       (goto-char (point-max))
       (insert " Ginger")
       (when updated
         (with-current-buffer source
           (save-excursion (search-forward "ars") (insert " Fresh"))))
       (let* ((before (with-current-buffer source (buffer-string)))
              (out (emacsvox-test--command-output (key-binding (kbd "C-c C-k")))))
         (should-not (buffer-live-p editor))
         (should (eq source (current-buffer)))
         (should (= (point) 4))
         (should (equal (buffer-string) before))
         (should (length= (cadr out) 1))
         (should (string-search "/close-object." (car out)))
         (should (string-search (if updated "Pears Fresh" "Pears") (car out)))
         (should-not (string-search "Ginger" (car out))))))))

(ert-deftest emacsvox-org-table-field-failed-finish-keeps-both-copies ()
  "Keep the source and editor intact on a conflict or a failed update."
  (dolist (case '(changed marked removed narrowed read-only locked align veto))
    (ert-info ((format "Field failure %s" case))
      (emacsvox-test--org-with-table-editor
       'field
       (lambda (source editor)
         (goto-char (point-max))
         (insert " Ginger")
         (with-current-buffer source
           (save-excursion
             (pcase case
               ('changed (search-forward "ars") (insert " Fresh"))
               ('marked (overlay-put (make-overlay 3 8) 'secret t))
               ('removed (delete-region 1 (line-beginning-position 2)))
               ('narrowed (narrow-to-region (line-beginning-position 2) (point-max)))
               ('read-only (setq buffer-read-only t))
               ('locked (put-text-property 3 4 'read-only t)))))
         (let* ((before (with-current-buffer source (buffer-string)))
                (draft (buffer-string)) (start (point))
                (out
                 (let ((kill-buffer-query-functions
                        (if (eq case 'veto) (list (lambda () nil)) kill-buffer-query-functions))
                       (align (symbol-function 'org-table-align)))
                   (cl-letf (((symbol-function 'org-table-align)
                              (lambda (&rest args)
                                (prog1 (apply align args)
                                  (when (eq case 'align) (user-error "Alignment failed"))))))
                     (emacsvox-test--org-warning #'org-ctrl-c-ctrl-c)))))
           (should (length= (cadr out) 1))
           (should-not (string-search "/close-object." (car out)))
           (should (string-search (pcase case
                                    ((or 'changed 'marked) "Cell changed") ('removed "missing")
                                    ('narrowed "narrowed") ('align "Alignment failed")
                                    ('veto "could not close") (_ "read-only"))
                                  (car out)))
           (should (eq (current-buffer) editor))
           (should (eq (window-buffer) editor))
           (should (= (point) start))
           (should (equal draft (buffer-string)))
           (should (equal before (with-current-buffer source (buffer-string))))
           (when (eq case 'marked)
             (should-not (string-search "Pears" (prin1-to-string out)))
             (with-current-buffer source
               (should (eq (emacsvox-aural--word-protection 3 8) 'hidden))))
           (when (memq case '(align veto narrowed read-only))
             (with-current-buffer source (widen) (setq buffer-read-only nil))
             (emacsvox-test--org-command-output #'org-ctrl-c-ctrl-c)
             (should (eq (current-buffer) source))
             (should (equal (org-table-get nil nil) "Pears Ginger")))))))))

(ert-deftest emacsvox-org-table-formula-conflicts-keep-the-draft-and-source ()
  "Do not replace newer definitions, reveal marked formulas or apply over newer cells."
  (dolist (case '(changed marked removed added narrowed read-only protected data))
    (ert-info ((format "Formula conflict %s" case))
      (emacsvox-test--org-with-table-editor
       'formula
       (lambda (source editor)
         (goto-char (point-min))
         (if (eq case 'added)
             (insert "$2 = 54+1\n")
           (search-forward "32")
           (replace-match "54"))
         (with-current-buffer source
           (save-excursion
             (pcase case
               ('changed (search-forward "32") (replace-match "88"))
               ('marked (search-forward "32")
                        (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t))
               ('removed (search-forward "32") (delete-region (line-beginning-position) (point-max)))
               ('added (goto-char (point-max)) (insert "#+TBLFM: $2=1200\n"))
               ('narrowed (narrow-to-region (point-min) (line-beginning-position 3)))
               ('read-only (setq buffer-read-only t))
               ('protected (search-forward "32")
                           (put-text-property (match-beginning 0) (point) 'read-only t))
               ('data (search-forward "0") (replace-match "437")))))
         (let* ((draft (buffer-string))
                (before (with-current-buffer source
                          (save-restriction (widen) (buffer-string))))
                (out (emacsvox-test--org-warning
                      #'org-table-fedit-finish (when (eq case 'data) '(4)))))
           (should (length= (cadr out) 1))
           (should (string-search "Formula draft kept" (car out)))
           (should-not (string-search "/close-object." (car out)))
           (should (eq (current-buffer) editor))
           (should (eq (window-buffer) editor))
           (should (equal draft (buffer-string)))
           (with-current-buffer source
             (save-restriction (widen) (should (equal before (buffer-string))))
             (when (eq case 'marked)
               (search-forward "32")
               (should (eq (emacsvox-aural--word-protection (match-beginning 0) (point)) 'hidden))))
           (when (eq case 'data)
             ;; Installing without recalculating leaves the newer number alone.
             (emacsvox-test--org-command-output #'org-table-fedit-finish)
             (should (eq (current-buffer) source))
             (should (equal (org-table-get 1 2) "437"))
             (should (string-search "$2=54+7" (buffer-string))))))
       (and (eq case 'added) "| Pears | 0 |\n| Nuts | 0 |\n")))))

(ert-deftest emacsvox-org-table-formula-failure-rolls-back-both-buffers ()
  "Keep spreadsheet notation, focus and the previous table until a retry succeeds."
  (dolist (case '(store apply veto))
    (ert-info ((format "Formula failure %s" case))
      (emacsvox-test--org-with-table-editor
       'formula
       (lambda (source editor)
         (emacsvox-test--org-command-output #'org-table-fedit-toggle-ref-type)
         (goto-char (point-min))
         (search-forward "32")
         (replace-match "54")
         (let* ((before (with-current-buffer source (buffer-string)))
                (start (point))
                (draft (buffer-string))
                (target (if (eq case 'store) 'org-table-store-formulas 'org-table-recalculate))
                (original (symbol-function target))
                (out
                 (let ((kill-buffer-query-functions
                        (if (eq case 'veto) (list (lambda () nil)) kill-buffer-query-functions)))
                   (cl-letf (((symbol-function target)
                              (lambda (&rest args)
                                (prog1 (apply original args)
                                  (unless (eq case 'veto) (user-error "Update failed"))))))
                     (emacsvox-test--org-warning #'org-table-fedit-finish '(4))))))
           (should (length= (cadr out) 1))
           (should (string-search (if (eq case 'veto) "could not close" "Update failed") (car out)))
           (should-not (string-search "/close-object." (car out)))
           (should (eq (window-buffer) editor))
           (should (eq (current-buffer) editor))
           (should (equal draft (buffer-string)))
           (should org-table-buffer-is-an)
           (should (= (point) start))
           (should (equal before (with-current-buffer source (buffer-string))))
           (emacsvox-test--org-command-output #'org-table-fedit-finish '(4))
           (should-not (buffer-live-p editor))
           (should (eq (current-buffer) source))
           (should (equal (org-table-get 1 2) "61"))
           (should (equal (org-table-get 2 2) "61"))))))))

(ert-deftest emacsvox-org-table-formula-finish-never-closes-a-different-draft ()
  "A renamed editor can finish after the other formula editor closes."
  (emacsvox-test--org-with-table-editor
   'formula
   (lambda (source editor)
     (unwind-protect
         (progn
           (rename-buffer " *Previous formula draft*" t)
           (goto-char (point-min))
           (search-forward "32")
           (replace-match "54")
           (with-temp-buffer
             (rename-buffer "*Edit Formulas*")
             (insert "$2 = 37+81")
             (with-current-buffer editor
               (should-error (org-table-fedit-finish) :type 'user-error))
             (should (equal (buffer-string) "$2 = 37+81")))
           (should (string-search "54+7" (buffer-string)))
           (emacsvox-test--org-command-output #'org-table-fedit-finish)
           (should (eq source (current-buffer)))
           (should (string-search "$2=54+7" (buffer-string))))
       (when (buffer-live-p editor) (kill-buffer editor))))))

(ert-deftest emacsvox-org-table-field-editor-keeps-marked-words-separate ()
  "Carry the cell's speech marks through editing without muting added text."
  (skip-when (get-buffer "*Org Table Edit Field*"))
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (emacsvox-test--activate-org-mode #'org-mode)
      (let ((source (current-buffer)) (emacsvox-speak-messages t) (voice-lock-mode t)
            (org-mode-hook (remove #'emacsvox-org-mode-setup org-mode-hook)))
        (insert "| Pears | North East West |\n")
        (goto-char (point-min))
        (search-forward "North")
        (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)
        (search-forward "West")
        (overlay-put (make-overlay (match-beginning 0) (point)) 'personality 'inaudible)
        (let ((opened (emacsvox-test--command-output #'org-table-edit-field)))
          (should-not (eq source (current-buffer)))
          (goto-char (point-max))
          (insert " South")
          (let ((closed (emacsvox-test--command-output #'org-ctrl-c-ctrl-c)))
            (should (eq source (current-buffer)))
            (should (equal (org-table-get nil nil) "North East West South"))
            (dolist (out (list opened closed))
              (should (length= (cadr out) 1))
              (emacsvox-test--check-live-only out "North")
              (should (string-search "East" (car out)))
              (should-not (string-search "West" (car out))))
            (should (string-search "South" (car closed)))))))))

(ert-deftest emacsvox-org-table-field-prefix-reports-display-and-follow-mode ()
  "Use the display cue only when revealing text, and report each follow toggle."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (insert "| Pears | North |\n")
    (goto-char (point-min))
    (search-forward "North")
    (put-text-property (match-beginning 0) (point) 'invisible t)
    (backward-char)
    (let ((font-lock-mode nil) (emacsvox-speak-messages t))
      (dolist (first '(t nil))
        (let ((out (emacsvox-test--command-output #'org-table-edit-field '(4))))
          (should (length= (cadr out) 1))
          (should (string-search "North" (car out)))
          (should (eq first (and (string-search "/button." (car out)) t)))))
      (dolist (command '(org-table-edit-field org-table-follow-field-mode))
        (dolist (enabled '(t nil))
          (let ((out (emacsvox-test--command-output
                      command (and (eq command 'org-table-edit-field) '(16)))))
            (should (eq org-table-follow-field-mode enabled))
            (should (length= (cadr out) 1))
            (should (string-search (if enabled "/on." "/off.") (car out)))
            (should (string-search "follow" (downcase (car out))))
            (should-not (string-search "North" (car out)))))))))

(ert-deftest emacsvox-org-table-formula-keeps-its-inputs-private ()
  "Test unchanged values, chains, relative ranges and explicit rows."
  (dolist (case '(("$1+1;N" "48675292" marked)
                  ("$-2+1" "48675292" muted)
                  ("vsum($1..$2)" "48675303" concealed)
                  ("@2$1" "48675291" marked)
                  ("vsum(@2$1..@3$1)" "48675300" muted)
                  ("@3$1" "9" public)
                  ("$2+1" "13" public)))
    (pcase-let ((`(,formula ,answer ,kind) case))
      (with-temp-buffer
        (emacsvox-test--activate-org-mode #'org-mode)
        (let ((voice-lock-mode t) (org-table-formula-debug nil))
          (insert "| Row | Qty | Sum | Next |\n|---+---+---+---|\n"
                  "| 48675291 | 12 | 48675292 | 0 |\n| 9 | 8 | 3 | 4 |\n"
                  "#+TBLFM: $3=" formula "::$4=$3+1\n")
          (goto-char (point-min))
          (search-forward "48675291")
          (let ((start (match-beginning 0)))
            (pcase kind
              ('muted (overlay-put (make-overlay start (point)) 'personality 'inaudible))
              ('concealed (put-text-property start (point) 'emacsvox-aural--password-source
                                             'concealed))
              (_ (overlay-put (make-overlay start (point)) 'secret t))))
          (search-forward "48675292")
          (backward-char)
          (let ((out (emacsvox-test--command-output #'org-table-recalculate '(4))))
            (should (equal (org-table-get 2 3) answer))
            (pcase kind
              ('marked (emacsvox-test--check-live-only out answer))
              ('muted (should-not (string-search answer (car out))))
              ('concealed (should-not (string-search answer (prin1-to-string out))))
              ('public (should (string-search answer (car out)))
                       (should (string-search answer (nth 2 out)))))
            (when (equal formula "$1+1;N")
              (should (equal (org-table-get 2 4) "48675293"))
              (org-table-goto-line 2)
              (org-table-goto-column 4)
              (emacsvox-test--check-live-only
               (emacsvox-test--command-output #'emacsvox-org-table-speak-current-element)
               "48675293")
              (org-table-goto-line 3)
              (org-table-goto-column 4)
              (should-not (emacsvox-aural--word-protection (point) (1+ (point)))))))))))

(ert-deftest emacsvox-org-table-formula-from-another-table ()
  "Follow a remote value into a local calculation and its dependent cell."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (insert "#+NAME: fruit\n| 48675291 |\n\n"
            "| Row | Sum | Next |\n|---+---+---|\n| 14 | 1234 | 0 |\n"
            "#+TBLFM: $2=remote(fruit,@1$1)+1::$3=$2+1\n")
    (goto-char (point-min))
    (search-forward "48675291")
    (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)
    (search-forward "123")
    (let ((org-table-formula-debug nil))
      (emacsvox-test--check-live-only
       (emacsvox-test--command-output #'org-table-recalculate '(4))
       "48675292")
      (org-table-goto-column 3)
      (emacsvox-test--check-live-only
       (emacsvox-test--command-output #'emacsvox-org-table-speak-current-element)
       "48675293"))))

(ert-deftest emacsvox-org-table-formula-default-and-application-keep-marks ()
  "Accept a stored formula through a plain minibuffer and apply it again."
  (skip-when (get-buffer "*Edit Formulas*"))
  (dolist (standard '(nil t))
    (save-window-excursion
      (unwind-protect
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (emacsvox-test--activate-org-mode #'org-mode)
            (let ((org-table-use-standard-references standard)
                  (org-table-formula-debug nil))
              (insert "| Value | Sum |\n|---+---|\n| 11 | 2 |\n"
                      "#+TBLFM: $2=48675291+$1;N\n")
              (goto-char (point-min))
              (search-forward "48675291")
              (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)
              (goto-char (point-min))
              (search-forward " 2")
              (cl-letf (((symbol-function 'read-string)
                         (lambda (_ initial &rest _) (substring-no-properties initial))))
                (emacsvox-test--check-live-only
                 (emacsvox-test--command-output #'org-table-eval-formula)
                 "48675302"))
              (save-excursion
                (search-forward "48675291")
                (should (eq (emacsvox-aural--word-protection (match-beginning 0) (point))
                            'hidden)))
              (org-table-put 2 2 "0")
              (org-table-goto-line 2)
              (org-table-goto-column 2)
              (emacsvox-test--command-output #'org-edit-special)
              (emacsvox-test--check-live-only
               (emacsvox-test--command-output #'org-table-fedit-finish '(4))
               "48675302")))
        (when-let* ((editor (get-buffer "*Edit Formulas*"))) (kill-buffer editor))))))

(ert-deftest emacsvox-org-table-formula-shortcut-and-real-exits ()
  "Read the formula once, then the save notice or the resulting source field."
  (skip-when (get-buffer "*Edit Formulas*"))
  (dolist (action '(abort save apply))
    (save-window-excursion
      (unwind-protect
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (emacsvox-test--activate-org-mode #'org-mode)
            (let ((source (current-buffer)) (org-table-formula-debug nil)
                  (org-table-use-standard-references nil) (emacsvox-speak-messages t))
              (insert "| Row | Sum |\n|---+---|\n| Plum | 1234 |\n| Tree | 6881 |\n"
                      "#+TBLFM: $2=12+32\n")
              (goto-char (point-min))
              (search-forward "123")
              (let* ((start (point))
                     (opened (emacsvox-test--command-output #'org-edit-special))
                     (closed (emacsvox-test--command-output
                              (if (eq action 'abort)
                                  #'org-table-fedit-abort #'org-table-fedit-finish)
                              (and (eq action 'apply) '(4)))))
                (should (eq source (current-buffer)))
                (should (length= (cadr opened) 1))
                (should (string-search "12+32" (car opened)))
                (should (length= (cadr closed) 1))
                (should (string-search "/close-object." (car closed)))
                (should-not (string-search "{space " (car closed)))
                (if (eq action 'abort) (should (= (point) start)) (should (bolp)))
                (pcase action
                  ('abort (should (string-search "1234" (car closed))))
                  ('save
                   (should (equal (org-table-get 2 2) "1234"))
                   (should (string-search "New formulas installed" (car closed))))
                  ('apply
                   (should (equal (org-table-get 2 2) "44"))
                   (should (equal (emacsvox-test--org-queued-words (car closed)) '("44"))))))))
        (when-let* ((editor (get-buffer "*Edit Formulas*"))) (kill-buffer editor))))))

(ert-deftest emacsvox-org-table-formula-navigates-the-source ()
  "Keep focus in the formula editor and read the cell in the source window."
  (skip-when (get-buffer "*Edit Formulas*"))
  (save-window-excursion
    (unwind-protect
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (emacsvox-test--activate-org-mode #'org-mode)
          (let ((source (current-buffer)) (org-table-use-standard-references nil)
                (org-table-overlay-coordinates nil)
                (emacsvox-org-table-after-movement-function
                 #'emacsvox-org-table-speak-current-element))
            (insert "| Fruit | Kind |\n|-------+------|\n| Pears | 1234 |\n"
                    "| Berry | 6881 |\n#+TBLFM: $2=@1$1+$1+13\n")
            (goto-char (point-min))
            (search-forward "6881")
            (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)
            (search-backward "1234")
            (forward-char 2)
            (emacsvox-test--command-output #'org-edit-special)
            (let ((editor (selected-window)) (start (point)) (table (get-buffer-window source)))
              (dolist (step '((org-table-fedit-line-down "6881")
                              (org-table-fedit-line-down "6881")
                              (org-table-fedit-line-up "1234")
                              (org-table-fedit-line-up "Kind")))
                (let ((out (emacsvox-test--command-output (car step))))
                  (should (length= (cadr out) 1))
                  (if (equal (cadr step) "6881")
                      (emacsvox-test--check-live-only out "6881")
                    (should (string-search (cadr step) (car out))))
                  (should-not (string-search "Pears" (prin1-to-string (cdr out))))
                  (should-not (string-search "/button." (car out)))
                  (should (= (window-point table) (marker-position org-pos)))
                  (should (eq editor (selected-window)))
                  (should (= start (point)))))
              (let ((before (window-point table)))
                (should-error (emacsvox-test--command-output #'org-table-fedit-line-up)
                              :type 'beginning-of-buffer)
                (should (eq editor (selected-window)))
                (should (= (window-point table) before))
                (should (= start (point)))))
            (emacsvox-test--command-output #'org-table-fedit-abort)))
      (when-let* ((editor (get-buffer "*Edit Formulas*"))) (kill-buffer editor)))))

(ert-deftest emacsvox-org-table-formula-references-and-toggles ()
  "Read the actual reference or toggle result, even on a repeated request."
  (skip-when (get-buffer "*Edit Formulas*"))
  (save-window-excursion
    (unwind-protect
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (emacsvox-test--activate-org-mode #'org-mode)
          (let ((org-table-use-standard-references nil)
                (org-table-overlay-coordinates nil) (org-table-coordinate-overlays nil))
            (insert "| Fruit | Kind |\n|-------+------|\n| Pears | 1234 |\n"
                    "#+TBLFM: $2=@1$1+$1+13\n")
            (goto-char (point-min))
            (search-forward "Fruit")
            (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)
            (search-forward "123")
            (emacsvox-test--command-output #'org-edit-special)
            (search-forward "@1$1")
            (backward-char)
            (dotimes (_ 2)
              (emacsvox-test--check-live-only
               (emacsvox-test--command-output #'org-table-show-reference) "Fruit"))
            (search-forward "+$1")
            (backward-char)
            (dotimes (_ 2)
              (let* ((inhibit-message nil) (emacsvox-speak-messages t)
                     (out (emacsvox-test--command-output
                           (lambda ()
                             (interactive)
                             (let ((this-command 'org-table-show-reference))
                               (call-interactively this-command)
                               (org-table-fedit-post-command))))))
                (should (length= (cadr out) 1))
                (should (string-search "Column 1" (car out)))))
            (let ((quiet (make-overlay (1- (point)) (1+ (point))))
                  (voice-lock-mode t))
              (overlay-put quiet 'personality 'inaudible)
              (should-not (string-search
                           "Column 1" (car (emacsvox-test--command-output #'org-table-show-reference))))
              (delete-overlay quiet))
            (search-forward "13")
            (backward-char)
            (should-not (string-search
                         "highlighted" (car (emacsvox-test--command-output #'org-table-show-reference))))
            (search-backward "@1$1")
            (forward-char)
            (should-not (string-search
                         "/button." (car (emacsvox-test--command-output #'org-table-fedit-ref-up))))
            (let ((out (emacsvox-test--command-output #'org-table-fedit-ref-down)))
              (should (string-search "@2$1" (car out)))
              (should (string-search "/button." (car out))))
            (dolist (step '((org-table-fedit-toggle-ref-type "A1")
                            (org-table-fedit-toggle-ref-type "@row$column")
                            (org-table-fedit-toggle-coordinates "turned on")
                            (org-table-fedit-toggle-coordinates "turned off")))
              (let ((out (emacsvox-test--command-output (car step))))
                (should (length= (cadr out) 1))
                (should (string-search (cadr step) (car out)))))
            (emacsvox-test--command-output #'org-table-fedit-abort)))
      (when-let* ((editor (get-buffer "*Edit Formulas*"))) (kill-buffer editor)))))

(ert-deftest emacsvox-org-table-formula-saves-the-selected-notation ()
  "Keep cell and column formulas when the editor explicitly switches to A1."
  (skip-when (get-buffer "*Edit Formulas*"))
  (dolist (lhs '("$2" "@2$2"))
    (save-window-excursion
      (unwind-protect
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (emacsvox-test--activate-org-mode #'org-mode)
            (let ((org-table-use-standard-references nil)
                  (org-table-overlay-coordinates nil) (org-table-formula-debug nil))
              (insert "| Fruit | Qty |\n|-------+-----|\n| 48675291 | 5   |\n"
                      "#+TBLFM: " lhs "=@1$1+12\n")
              (goto-char (point-min))
              (search-forward "@1$1")
              (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)
              (search-backward "5")
              (emacsvox-test--command-output #'org-table-edit-formulas)
              (search-forward "@1$1")
              (backward-char)
              (emacsvox-test--command-output #'org-table-fedit-ref-down)
              (emacsvox-test--command-output #'org-table-fedit-toggle-ref-type)
              (search-forward "A2")
              (should (eq (emacsvox-aural--word-protection (match-beginning 0) (point)) 'hidden))
              (search-forward "12")
              (should-not (emacsvox-org--field-protection (match-beginning 0) (point)))
              (emacsvox-test--check-live-only
               (emacsvox-test--command-output #'org-table-fedit-finish '(4)) "48675303")
              (should-not org-table-use-standard-references)
              (should (equal (org-table-get 2 2) "48675303"))
              (goto-char (point-min))
              (search-forward (concat "#+TBLFM: " lhs "=@2$1"))
              (should (eq (emacsvox-aural--word-protection (- (point) 4) (point)) 'hidden))
              (search-forward "12")
              (should-not (emacsvox-org--field-protection (match-beginning 0) (point)))))
        (when-let* ((editor (get-buffer "*Edit Formulas*"))) (kill-buffer editor))))))

(ert-deftest emacsvox-org-table-formula-respects-later-marks-on-constants ()
  "Use current marks for a cached constant without changing Org's cache."
  (skip-when (get-buffer "*Edit Formulas*"))
  (dolist (kind '(marked muted concealed))
    (save-window-excursion
      (unwind-protect
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (insert "#+CONSTANTS: price=48675291 cost=80438726\n\n"
                    "| Item | Qty | Extra |\n|---+---+---|\n| 14 | 1234 | 0 |\n"
                    "#+TBLFM: $2=$price::$3=$cost\n")
            (emacsvox-test--activate-org-mode #'org-mode)
            (let ((org-table-use-standard-references nil) (voice-lock-mode t)
                  (org-table-formula-debug nil) (cache org-table-formula-constants-local))
              (goto-char (point-min))
              (search-forward "48675291")
              (let ((beg (match-beginning 0)))
                (pcase kind
                  ('marked (overlay-put (make-overlay beg (point)) 'secret t))
                  ('muted (overlay-put (make-overlay beg (point)) 'personality 'inaudible))
                  ('concealed (put-text-property beg (point) 'emacsvox-aural--password-source
                                                 'concealed))))
              (search-forward "123")
              (emacsvox-test--command-output #'org-table-edit-formulas)
              (search-forward "$price")
              (backward-char 2)
              (let ((reference (emacsvox-test--command-output #'org-table-show-reference)))
                (emacsvox-test--command-output #'org-table-fedit-abort)
                (dolist (out (list reference
                                   (emacsvox-test--command-output #'org-table-recalculate '(4))))
                  (pcase kind
                    ('marked (emacsvox-test--check-live-only out "48675291"))
                    ('muted (should-not (string-search "48675291" (car out))))
                    ('concealed (should-not (string-search "48675291" (prin1-to-string out)))))))
              (should (eq cache org-table-formula-constants-local))
              (should-not (text-properties-at 0 (cdr (assoc "price" cache))))
              (should (equal (org-table-get 2 2) "48675291"))
              (should (equal (org-table-get 2 3) "80438726"))
              (org-table-goto-column 3)
              (should (string-search
                       "80438726"
                       (nth 2 (emacsvox-test--command-output
                               #'emacsvox-org-table-speak-current-element))))))
        (when-let* ((editor (get-buffer "*Edit Formulas*"))) (kill-buffer editor))))))

(ert-deftest emacsvox-org-table-editor-lifecycle-is-semantic ()
  "Opening and closing a formula editor identifies both lifecycle states."
  (let ((source (generate-new-buffer " *Org table source*"))
        (editor (generate-new-buffer " *Org formula editor*"))
        submissions)
    (unwind-protect
        (progn
          (with-current-buffer source
            (emacsvox-test--activate-org-mode #'org-mode)
            (insert "| Name | Value |\n| Row  | 42    |\n")
            (goto-char (point-min))
            (forward-line)
            (search-forward "42"))
          (with-current-buffer editor
            (insert "$2 = $1 * 2")
            (goto-char (point-min)))
          (with-current-buffer source
            (let ((ems--interactive-fn-name 'org-table-edit-formulas))
              (cl-letf
                  (((symbol-function 'emacsvox-aural-submit)
                    (lambda (content &rest arguments)
                      (push (cons content arguments) submissions))))
                (emacsvox--advice-org-table-edit-formulas-around
                 (lambda (&rest _) (set-buffer editor))))))
          (with-current-buffer editor
            (let ((ems--interactive-fn-name 'org-table-fedit-finish))
              (cl-letf
                  (((symbol-function 'emacsvox-aural-submit)
                    (lambda (content &rest arguments)
                      (push (cons content arguments) submissions))))
                (emacsvox--advice-org-table-fedit-finish-around
                 (lambda (&rest _) (set-buffer source)))))))
      (kill-buffer editor)
      (kill-buffer source))
    (setq submissions (nreverse submissions))
    (should (= (length submissions) 2))
    (should
     (equal
      (plist-get (cdar submissions) :facts)
      '(:role org-edit-buffer :events (focus-entered)
        :org-action table-editor-opened)))
    (should
     (eq (plist-get (cdar submissions) :occasion) 'navigation))
    (should
     (eq
      (plist-get (plist-get (cdr (nth 1 submissions)) :facts) :org-action)
      'table-editor-closed))
    (should
     (equal (car (nth 1 submissions)) "42"))))

(ert-deftest emacsvox-org-field-editor-context-action-reports-close ()
  "C-c C-c reports a field-editor close instead of a generic context action."
  (let ((source (generate-new-buffer " *Org field source*"))
        (editor (generate-new-buffer " *Org field editor*"))
        submission)
    (unwind-protect
        (progn
          (with-current-buffer source
            (emacsvox-test--activate-org-mode #'org-mode)
            (insert "| Value |\n| Cell  |\n")
            (goto-char (point-min))
            (forward-line)
            (search-forward "Cell"))
          (with-current-buffer editor
            (setq-local org-finish-function 'org-table-finish-edit-field)
            (let ((ems--interactive-fn-name 'org-ctrl-c-ctrl-c))
              (cl-letf
                  (((symbol-function 'emacsvox-aural-submit)
                    (lambda (content &rest arguments)
                      (setq submission (cons content arguments)))))
                (emacsvox--advice-org-ctrl-c-ctrl-c-around
                 (lambda (&rest _) (set-buffer source)))))))
      (kill-buffer editor)
      (kill-buffer source))
    (should (equal (car submission) "Cell"))
    (should
     (eq
      (plist-get (plist-get (cdr submission) :facts) :org-action)
      'table-editor-closed))))

(ert-deftest emacsvox-org-return-selects-table-or-line-feedback ()
  "Org return defers table feedback and owns its non-table destination."
  (with-temp-buffer
    (insert "Destination")
    (goto-char (point-min))
    (let* ((ems--interactive-fn-name 'org-return)
           at-table
           (submissions
            (cl-letf (((symbol-function 'org-at-table-p)
                       (lambda (&rest _) at-table)))
              (emacsvox-test--capture-org-submissions
                (setq at-table t)
                (emacsvox--advice-org-return-after)
                (setq at-table nil
                      ems--interactive-fn-name 'org-return)
                (emacsvox--advice-org-return-after))))
           (action
            (car
             (plist-get
              (cdar submissions) :compatibility-actions))))
      (should (= (length submissions) 1))
      (should
       (eq
        (emacsvox-aural-compatibility-action-value action)
        'select-object))
      (should
       (eq
        (emacsvox-aural-compatibility-action-phase action)
        'before)))))

(ert-deftest emacsvox-org-return-reports-a-real-table-move-once ()
  "The table command called by `org-return' owns its one cell announcement."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (insert "| A | B |\n| 1 | 2 |\n")
    (goto-char (point-min))
    (search-forward "A")
    (let* ((ems--interactive-fn-name 'org-return)
           events
           (emacsvox-org-table-after-movement-function
            (lambda () (push 'cell events))))
      (org-return)
      (should (equal events '(cell)))
      (should (= (line-number-at-pos) 2)))))

(ert-deftest emacsvox-org-editing-advice-is-directly-registered ()
  "Org editing advice uses native advice directly."
  (dolist (target emacsvox-test--org-editing-after-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (should (fboundp target))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-org-heading-edit-feedback-is-native-and-target-aware ()
  "Only the matching heading edit submits its resulting heading."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (insert "* Heading\n")
    (goto-char (point-min))
    (let ((ems--interactive-fn-name 'org-insert-heading)
          submissions)
      (cl-letf
          (((symbol-function 'emacsvox-aural-submit)
            (lambda (content &rest arguments)
              (push (cons content arguments) submissions))))
        (emacsvox--advice-org-insert-todo-heading-after)
        (emacsvox--advice-org-insert-heading-after))
      (should (= (length submissions) 1))
      (should
       (equal
        (plist-get (cdar submissions) :facts)
        '(:role heading :level 1 :visibility expanded
          :events (object-changed)
          :org-action heading-edited)))
      (should (eq (plist-get (cdar submissions) :occasion) 'edit)))))

(ert-deftest emacsvox-org-document-state-advice-is-directly-registered ()
  "Every covered Org document state command has its named quiet adapter."
  (dolist (target emacsvox-test--org-document-state-around-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-around" target))))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-org-misc-advice-is-directly-registered ()
  "Miscellaneous Org result commands have named quiet adapters."
  (dolist (target emacsvox-test--org-misc-around-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-around" target))))
      (should (fboundp target))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-org-agenda-file-cycle-presents-buffer ()
  "Cycling agenda files presents the destination buffer once."
  (with-temp-buffer
    (rename-buffer "Org project")
    (let ((ems--interactive-fn-name 'org-cycle-agenda-files)
          submissions)
      (cl-letf
          (((symbol-function 'emacsvox-aural-submit)
            (lambda (content &rest arguments)
              (push (cons content arguments) submissions))))
        (emacsvox--advice-org-cycle-agenda-files-around
         (lambda (&rest _))))
      (should (= (length submissions) 1))
      (should
       (string-match-p "Org project"
                       (substring-no-properties (caar submissions))))
      (should
       (equal
        (plist-get (cdar submissions) :facts)
        '(:role org-content :events (focus-entered)
          :org-action agenda-file-navigation)))
      (should (eq (plist-get (cdar submissions) :occasion) 'navigation)))))

(ert-deftest emacsvox-org-document-state-owns-message-and-result ()
  "A priority edit announces the changed heading once, even on a repeated value."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (insert "* Task")
    (goto-char (point-min))
    (let ((emacsvox-speak-messages t))
      (dolist (change '(priority-changed nil))
        (pcase-let* ((unread-command-events (list ?a))
                     (`(,wire ,plans ,history)
                      (emacsvox-test--org-command-output 'org-priority nil t))
                     (facts (emacsvox-aural-concrete-plan-facts (car plans))))
          (should (equal (buffer-string) "* [#A] Task"))
          (should (string-search "Task" wire))
          (should (= 1 (length history)))
          (should (eq (plist-get facts :role) 'heading))
          (should (eq (plist-get facts :org-action) change))
          (should (equal (plist-get facts :events) (and change '(state-changed)))))))))

(ert-deftest emacsvox-org-subtree-feedback-is-target-aware ()
  "Only the matching subtree command submits its resulting line."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (let* ((ems--interactive-fn-name 'org-paste-subtree)
           (submissions
            (emacsvox-test--capture-org-submissions
              (emacsvox--advice-org-copy-subtree-around #'ignore)
              (emacsvox--advice-org-paste-subtree-around
               (lambda () (insert "* Pasted subtree") (goto-char (point-min))))))
           (arguments (cdar submissions))
           (action
            (car (plist-get arguments :compatibility-actions))))
      (should (= (length submissions) 1))
      (should
       (equal
        (plist-get arguments :facts)
        '(:role org-content :events (object-changed)
          :org-action subtree-changed)))
      (should
       (eq
        (emacsvox-aural-compatibility-action-value action)
        'yank-object))
      (should
       (eq
        (emacsvox-aural-compatibility-action-phase action)
        'before)))))

(ert-deftest emacsvox-org-generic-end-of-line-delegates-in-org-mode ()
  "Interactive generic line movement invokes Org's line endpoint logic."
  (let ((ems--interactive-fn-name 'end-of-line)
        (major-mode 'org-mode)
        delegated)
    (cl-letf (((symbol-function 'org-end-of-line)
               (lambda (&rest _) (setq delegated t))))
      (emacsvox--advice-end-of-line-after))
    (should delegated)))

(ert-deftest emacsvox-org-item-boundary-navigation-is-native ()
  "Org item-boundary navigation submits the line before its selection cue."
  (with-temp-buffer
    (insert "- Item")
    (goto-char (point-min))
    (let* ((ems--interactive-fn-name 'org-end-of-item)
           (submissions
            (emacsvox-test--capture-org-submissions
              (emacsvox--advice-org-end-of-item-after)))
           (arguments (cdar submissions))
           (action
            (car (plist-get arguments :compatibility-actions))))
      (should (= (length submissions) 1))
      (should
       (eq
        (emacsvox-aural-compatibility-action-value action)
        'select-object))
      (should
       (eq
        (emacsvox-aural-compatibility-action-phase action)
        'before)))))

(ert-deftest emacsvox-org-source-edit-feedback-is-target-aware ()
  "Only the matching source edit command reports its window transition."
  (with-temp-buffer
    (insert "Source block")
    (goto-char (point-min))
    (let* ((ems--interactive-fn-name 'org-edit-src-exit)
           (submissions
            (emacsvox-test--capture-org-submissions
              (emacsvox--advice-org-edit-src-abort-after)
              (emacsvox--advice-org-edit-src-exit-after)))
           (arguments (cdar submissions))
           (action
            (car (plist-get arguments :compatibility-actions))))
      (should (= (length submissions) 1))
      (should
       (eq
        (emacsvox-aural-compatibility-action-value action)
        'close-object))
      (should
       (eq
        (emacsvox-aural-compatibility-action-phase action)
        'before)))))

(ert-deftest emacsvox-org-babel-advice-is-directly-registered ()
  "Every covered Org Babel command has its named quiet adapter."
  (dolist (target emacsvox-test--org-babel-around-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-around" target))))
      (should (fboundp target))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-org-babel-execution-speaks-the-result ()
  "A real Babel execution submits its result instead of the source line."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (insert
     "#+begin_src emacs-lisp\n"
     "(+ 20 22)\n"
     "#+end_src\n")
    (goto-char (point-min))
    (let ((ems--interactive-fn-name 'org-babel-execute-src-block)
          (org-confirm-babel-evaluate nil)
          submissions)
      (cl-letf
          (((symbol-function 'emacsvox-aural-submit)
            (lambda (content &rest arguments)
              (push (cons content arguments) submissions))))
        (org-babel-execute-src-block))
      (should (= (length submissions) 1))
      (should (equal (caar submissions) "42"))
      (should
       (equal
        (plist-get (cdar submissions) :facts)
        '(:role org-babel-result :events (object-changed)
          :org-action source-block-executed)))
      (should (eq (plist-get (cdar submissions) :occasion) 'notification))
      (should (search-forward "#+RESULTS:" nil t))
      (should (search-forward ": 42" nil t)))))

(ert-deftest emacsvox-org-babel-execution-selects-the-relevant-result ()
  "Prefer the block result for one block and the summary for a whole buffer."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (insert "#+begin_src emacs-lisp\n42\n#+end_src\n\n#+RESULTS:\n: 42\n")
    (goto-char (point-min))
    (dolist (step '((org-babel-execute-src-block "42")
                    (org-babel-execute-buffer "Two blocks executed")))
      (let ((ems--interactive-fn-name (car step))
            (advice (intern (format "emacsvox--advice-%s-around" (car step))))
            (notice "Earlier message"))
        (cl-letf (((symbol-function 'current-message) (lambda () notice)))
          (let ((spoken (emacsvox-test--capture-org-submissions
                          (funcall advice (lambda () (setq notice "Two blocks executed"))))))
            (should (equal (mapcar #'car spoken) (cdr step)))))))))

(ert-deftest emacsvox-org-babel-inspection-ignores-stale-messages ()
  "Use the command's fallback when an inspection leaves an old message."
  (let ((ems--interactive-fn-name 'org-babel-check-src-block))
    (cl-letf (((symbol-function 'current-message) (lambda () "Earlier message")))
      (let ((spoken (emacsvox-test--capture-org-submissions
                      (emacsvox--advice-org-babel-check-src-block-around #'ignore))))
        (should (equal (mapcar #'car spoken) '("Source block checked")))
        (should (eq (plist-get (cdar spoken) :occasion) 'inspection))))))

(ert-deftest emacsvox-org-babel-navigation-identifies-source-block ()
  "Babel block navigation submits the destination as source-block semantics."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (insert
     "#+begin_src emacs-lisp\n1\n#+end_src\n\n"
     "#+begin_src emacs-lisp\n2\n#+end_src\n")
    (goto-char (point-min))
    (let ((ems--interactive-fn-name 'org-babel-next-src-block)
          submissions)
      (cl-letf
          (((symbol-function 'emacsvox-aural-submit)
            (lambda (content &rest arguments)
              (push (cons content arguments) submissions))))
        (org-babel-next-src-block))
      (should (= (length submissions) 1))
      (should
       (string-match-p
        "#\\+begin_src emacs-lisp"
        (substring-no-properties (caar submissions))))
      (should
       (equal
        (plist-get (cdar submissions) :facts)
        '(:role org-source-block :events (focus-entered)
          :org-action source-block-navigation)))
      (should (eq (plist-get (cdar submissions) :occasion) 'navigation)))))

(ert-deftest emacsvox-org-shift-arrows-report-the-command-they-ran-once ()
  "Keep the actual state, bullet or list destination after a Shift arrow."
  (dolist (step '(("Buy" "S-<right>" "DONE Buy" ("DONE") todo-changed state-change)
                  ("Buy" "S-<left>" "** Buy" ("State" "unset") todo-changed state-change)
                  ("red" "S-<right>" "+ red" ("+" "red") list-style-changed state-change)
                  ("red" "S-<down>" "- blue" ("-" "blue") item-navigation navigation)
                  ("blue" "S-<up>" "- red" ("-" "red") item-navigation navigation)))
    (with-temp-buffer
      (emacsvox-test--activate-org-mode #'org-mode)
      (insert "* Work\n** TODO Buy\n- red\n- blue\n")
      (goto-char (point-min))
      (let ((org-support-shift-select nil)
            (org-use-fast-todo-selection nil)
            (org-log-done nil))
        (pcase-let* ((`(,source ,key ,result ,words ,action ,occasion) step)
                     (_ (search-forward source))
                     (`(,wire ,plans)
                      (emacsvox-test--org-command-output (key-binding (kbd key))))
                     (plan (car plans)))
          (should (string-search result (thing-at-point 'line t)))
          (should (= (length plans) 1))
          (should (equal (emacsvox-test--org-queued-words wire) words))
          (should (eq (plist-get (emacsvox-aural-concrete-plan-facts plan) :org-action)
                      action))
          (should (eq (plist-get (emacsvox-aural-concrete-plan-context plan) :occasion)
                      occasion)))))))

(ert-deftest emacsvox-org-shift-right-leaves-a-blocked-task-alone ()
  "Let Org explain the blocking child without confirming a state change."
  (with-temp-buffer
    ;; Org signals a blocked edit only when called interactively.
    (let ((noninteractive nil)
          (org-enforce-todo-dependencies t)
          (org-blocker-hook nil)
          (org-treat-S-cursor-todo-selection-as-state-change t)
          (org-use-fast-todo-selection nil))
      (emacsvox-test--activate-org-mode #'org-mode)
      (insert "* TODO Project\n** TODO Buy\n")
      (goto-char (point-min))
      (let ((submissions
             (emacsvox-test--capture-org-submissions
               (should-error (call-interactively (key-binding (kbd "S-<right>")))
                             :type 'user-error))))
        (should-not submissions)
        (should (equal "TODO" (org-get-todo-state)))))))

(ert-deftest emacsvox-org-todo-feedback-reports-current-state ()
  "Check the task's actual state and heading, including an unset keyword."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (insert "* Work\n** TODO Buy\nBody\n")
    (search-backward "Body")
    (let ((org-use-fast-todo-selection nil)
          (org-log-done nil))
      (dolist (step '(("DONE" ("DONE")) (nil ("State" "unset")) ("TODO" ("TODO"))))
        (pcase-let* ((`(,wire ,plans)
                      (emacsvox-test--org-command-output (key-binding (kbd "C-c C-t"))))
                     (facts (emacsvox-aural-concrete-plan-facts (car plans))))
          (should (equal (org-get-todo-state) (car step)))
          (should (= (line-number-at-pos) 3))
          (should (= 1 (length plans)))
          (should (equal (emacsvox-test--org-queued-words wire) (cadr step)))
          (should (string-search "/button." wire))
          (should (eq (plist-get facts :role) 'heading))
          (should (= 2 (plist-get facts :level)))
          (should (equal (plist-get facts :events) '(state-changed)))
          (should (eq (plist-get facts :org-action) 'todo-changed)))))))

(ert-deftest emacsvox-org-todo-numeric-prefix-can-leave-state-unchanged ()
  "Ask repeatedly for the existing keyword with and without message speech."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (insert "* TODO Work\n")
    (goto-char (point-min))
    (dolist (emacsvox-speak-messages '(t t nil))
      (pcase-let* ((`(,wire ,plans) (emacsvox-test--org-command-output 'org-todo 1))
                   (plan (car plans))
                   (facts (emacsvox-aural-concrete-plan-facts plan)))
        (should (equal (org-get-todo-state) "TODO"))
        (should (= 1 (length plans)))
        (should-not (string-search "/button." wire))
        (should (equal (emacsvox-test--org-queued-words wire)
                       (if emacsvox-speak-messages
                           '("TODO" "state" "was" "already" "TODO")
                         '("TODO"))))
        (should (eq (plist-get (emacsvox-aural-concrete-plan-context plan) :occasion)
                    'inspection))
        (should (eq (plist-get facts :role) 'heading))
        (should-not (memq 'state-changed (plist-get facts :events)))
        (should-not (eq (plist-get facts :org-action) 'todo-changed))))))

(ert-deftest emacsvox-org-todo-selection-reports-final-states-once ()
  "Count one result per heading, including a task that immediately repeats."
  (dolist (emacsvox-speak-messages '(t nil))
    (dolist (step '((nil ("1" "state" "unset," "2" "TODO"))
                    (1 ("2" "TODO," "1" "unchanged"))
                    (8 ("2" "state" "unset," "1" "unchanged"))))
      (with-temp-buffer
        (emacsvox-test--activate-org-mode #'org-mode)
        (insert "Notes\n* DONE Send\n** Buy\n* TODO Walk\nSCHEDULED: <2026-12-11 Fri +1d>\n")
        (goto-char (point-min))
        (set-mark (point-max))
        (let ((org-use-fast-todo-selection nil)
              (org-log-done nil) (org-log-repeat nil)
              (org-loop-over-headlines-in-active-region t)
              (transient-mark-mode t) (mark-active t)
              (tts-punctuation-mode 'none))
          (pcase-let* ((`(,wire ,plans)
                        (emacsvox-test--org-command-output
                         (key-binding (kbd "C-c C-t")) (car step)))
                       (facts (emacsvox-aural-concrete-plan-facts (car plans))))
            (should (equal (emacsvox-test--org-queued-words wire) (cadr step)))
            (should (= 1 (length plans)))
            (should (= 1 (cl-count-if (lambda (line) (string-search "/button." line))
                                      (split-string wire "\n"))))
            (should (eq (plist-get facts :role) 'org-content))
            (should (eq (plist-get facts :org-action) 'todo-changed))
            (should (equal (plist-get facts :events) '(state-changed)))
            (when (null (car step))
              (should (string-search "* Send\n** TODO Buy\n* TODO Walk\nSCHEDULED: <2026-12-12"
                                     (buffer-string))))))))))

(ert-deftest emacsvox-org-todo-selection-counts-only-processed-headings ()
  "Respect Org's start-level selection and do not claim an edit for a no-op."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (insert "* TODO One\n** Nested\n* TODO Two\n")
    (goto-char (point-min))
    (set-mark (point-max))
    (let* ((org-loop-over-headlines-in-active-region 'start-level)
           (org-use-fast-todo-selection nil)
           (transient-mark-mode t) (mark-active t)
           (output (emacsvox-test--org-command-output 'org-todo 1))
           (plan (caadr output)))
      (should (equal (buffer-string) "* TODO One\n** Nested\n* TODO Two\n"))
      (should (equal (emacsvox-test--org-queued-words (car output)) '("2" "unchanged")))
      (should-not (string-search "/button." (car output)))
      (should-not (plist-get (emacsvox-aural-concrete-plan-facts plan) :events))
      (should (eq (plist-get (emacsvox-aural-concrete-plan-context plan) :occasion)
                  'inspection)))))

(ert-deftest emacsvox-org-todo-selected-blocked-parent-does-not-stop-other-edits ()
  "A selected parent can be blocked while Org still updates the other tasks."
  (with-temp-buffer
    (let ((noninteractive nil)
          (org-enforce-todo-dependencies t)
          (org-blocker-hook nil)
          (org-use-fast-todo-selection nil)
          (org-log-done nil)
          (org-loop-over-headlines-in-active-region t)
          (transient-mark-mode t))
      (emacsvox-test--activate-org-mode #'org-mode)
      (insert "* TODO Parent\n** TODO Child\n* TODO Other\n")
      (goto-char (point-min))
      (set-mark (point-max))
      (let* ((mark-active t) (tts-punctuation-mode 'none)
             (output (emacsvox-test--org-command-output 'org-todo 2)))
        (should (equal (emacsvox-test--org-queued-words (car output))
                       '("2" "DONE," "1" "unchanged")))
        (should (= 1 (length (cadr output)))))
      (should (equal (buffer-string) "* TODO Parent\n** DONE Child\n* DONE Other\n")))))

(ert-deftest emacsvox-org-todo-totals-do-not-inherit-an-individual-heading ()
  "The totals describe the selection, including the spoken keyword."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (insert "* TODO First\n** TODO Second\n")
    (goto-char (point-min))
    (font-lock-ensure)
    (set-mark (point-max))
    (let* ((org-use-fast-todo-selection nil) (org-log-done nil)
           (org-loop-over-headlines-in-active-region t)
           (transient-mark-mode t) (mark-active t)
           (runs (emacsvox-test--org-line-runs (lambda (_) (call-interactively 'org-todo)))))
      (should (equal (string-trim (mapconcat #'cadr runs "")) "2 DONE"))
      (dolist (run runs)
        (let ((facts (emacsvox-aural-concrete-plan-facts (car run))))
          (should (eq 'org-content (plist-get facts :role)))
          (should-not (plist-get facts :level)))))))

(ert-deftest emacsvox-org-todo-empty-selection-before-headings ()
  "Do not look up the current heading when Org has processed none."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (insert "Notes\nBody\n* TODO Other\n")
    (goto-char (point-min))
    (set-mark (1- (line-beginning-position 3)))
    (let* ((org-loop-over-headlines-in-active-region t)
           (transient-mark-mode t) (mark-active t)
           (output (emacsvox-test--org-command-output 'org-todo)))
      (should (equal (emacsvox-test--org-queued-words (car output)) '("0" "changed")))
      (should-not (string-search "/button." (car output)))
      (should (equal (buffer-string) "Notes\nBody\n* TODO Other\n")))))

(ert-deftest emacsvox-org-todo-single-blocked-task-still-signals ()
  "The interactive command must preserve Org's refusal and its explanation."
  (with-temp-buffer
    (let ((noninteractive nil) (org-enforce-todo-dependencies t)
          (org-blocker-hook nil) (org-use-fast-todo-selection nil))
      (emacsvox-test--activate-org-mode #'org-mode)
      (insert "* TODO Parent\n** TODO Child\n")
      (goto-char (point-min))
      (should-error (emacsvox-test--org-command-output 'org-todo 2) :type 'user-error)
      (should (equal (buffer-string) "* TODO Parent\n** TODO Child\n")))))

(ert-deftest emacsvox-org-todo-date-keeps-its-own-presentation ()
  "Keep the task and planning information in one object with distinct roles."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (insert "* TODO Walk\nSCHEDULED: <2026-12-11 Fri +1d>\n")
    (goto-char (point-min))
    (font-lock-ensure)
    (let* ((emacsvox-speak-messages t) (org-log-done nil) (org-log-repeat nil)
           (org-use-fast-todo-selection nil)
           (runs (emacsvox-test--org-line-runs (lambda (_) (call-interactively 'org-todo))))
           (keyword (caar runs))
           (date (car (seq-find (lambda (run) (string-search "2026-12-12" (cadr run))) runs))))
      (should (eq (plist-get (emacsvox-aural-concrete-plan-facts keyword) :role) 'heading))
      (should date)
      (should (eq (plist-get (emacsvox-aural-concrete-plan-facts date) :role) 'org-content))
      (should (equal (emacsvox-aural-concrete-plan-object-id keyword)
                     (emacsvox-aural-concrete-plan-object-id date))))))

(ert-deftest emacsvox-org-todo-recurring-task-keeps-its-change-cue ()
  "Read the actual state with the new date when message speech is on."
  (dolist (emacsvox-speak-messages '(t nil))
    (with-temp-buffer
      (emacsvox-test--activate-org-mode #'org-mode)
      (insert "* TODO Walk\nSCHEDULED: <2026-12-11 Fri +1d>\n")
      (goto-char (point-min))
      (let* ((org-log-done nil) (org-log-repeat nil)
             (org-use-fast-todo-selection nil)
             (output (emacsvox-test--org-command-output 'org-todo))
             (spoken (string-join (emacsvox-test--org-queued-words (car output)) " ")))
        (should (equal (org-get-todo-state) "TODO"))
        (should (search-forward "2026-12-12" nil t))
        (should (string-search "/button." (car output)))
        (should (= 1 (length (cadr output))))
        (should (eq (plist-get (emacsvox-aural-concrete-plan-facts (caadr output))
                               :org-action)
                    'todo-changed))
        (if emacsvox-speak-messages
            (progn
              (should (string-prefix-p "TODO" spoken))
              (should (string-search "2026-12-12" spoken)))
          (should (equal spoken "TODO")))))))

(ert-deftest emacsvox-org-state-messages-use-native-submission ()
  "Org state messages remain visible but have one native audible owner."
  (let ((emacsvox-speak-messages t)
        events)
    (cl-letf
        (((symbol-function 'message)
          (lambda (format-string &rest arguments)
            (push
             (list
              'message
              (apply #'format format-string arguments)
              emacsvox-speak-messages)
             events)))
         ((symbol-function 'emacsvox-aural-submit)
          (lambda (content &rest arguments)
            (push (list 'submit content arguments) events))))
      (emacsvox-org--submit-message-feedback
       '(:role org-content :events (state-changed)
         :org-action todo-changed)
       'state-change 'button "DONE"))
    (should (eq (caar events) 'submit))
    (should (equal (cadr (car events)) "DONE"))
    (let* ((arguments (nth 2 (car events)))
           (action
            (car (plist-get arguments :compatibility-actions))))
      (should
       (equal
        (plist-get arguments :facts)
        '(:role org-content :events (state-changed)
          :org-action todo-changed)))
      (should (eq (plist-get arguments :module) 'org))
      (should (eq (plist-get arguments :occasion) 'state-change))
      (should
       (eq
        (emacsvox-aural-compatibility-action-value action)
        'button)))
    (should
     (equal
      (cadr events)
      '(message "DONE" nil)))))

(ert-deftest emacsvox-org-table-and-fill-state-feedback-is-explicit ()
  "Table toggling and paragraph fill submit stable text and semantics."
  (let ((ems--interactive-fn-name 'orgtbl-mode)
        (orgtbl-mode t)
        submitted)
    (cl-letf
        (((symbol-function 'emacsvox-org--submit-message-feedback)
          (lambda (facts occasion icon text)
            (push (list facts occasion icon text) submitted))))
      (emacsvox--advice-orgtbl-mode-after)
      (setq ems--interactive-fn-name 'org-fill-paragraph)
      (emacsvox--advice-org-fill-paragraph-after))
    (should
     (equal
      (nreverse submitted)
      '(((:role org-table :events (state-changed)
          :org-action table-mode-toggled)
         state-change on "Turned on org table mode.")
        ((:role org-paragraph :events (object-changed)
          :org-action paragraph-filled)
         edit fill-object "Filled current paragraph"))))))

(ert-deftest emacsvox-org-capture-advice-is-directly-registered ()
  "Org capture advice uses native advice directly."
  (should (advice-member-p #'emacsvox--advice-org-capture-finalize-around 'org-capture-finalize))
  (should (advice-member-p #'emacsvox--advice-org-capture-refile-around 'org-capture-refile))
  (should (advice-member-p #'emacsvox--advice-org-capture-goto-last-stored-around
                           'org-capture-goto-last-stored))
  (dolist (target emacsvox-test--org-capture-after-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (should (fboundp target))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-org-capture-target-feedback-remains-unconditional ()
  "Internally selected capture targets still cue and speak."
  (with-temp-buffer
    (insert "Capture target")
    (goto-char (point-min))
    (let* ((ems--interactive-fn-name nil)
           (submissions
            (emacsvox-test--capture-org-submissions
              (emacsvox--advice-org-capture-goto-target-after)))
           (arguments (cdar submissions)))
      (should (= (length submissions) 1))
      (should
       (equal
        (plist-get arguments :facts)
        '(:role org-capture :events (focus-entered)
          :org-action capture-target)))
      (should
       (eq
        (emacsvox-aural-compatibility-action-value
         (car
          (plist-get arguments :compatibility-actions)))
        'large-movement)))))

(defun emacsvox-test--org-with-capture (options check)
  "Open a capture with OPTIONS and run CHECK with the temporary file."
  (let* ((file (make-temp-file "org-capture-" nil ".org" "* Existing\n"))
         (org-capture-templates
          (list (append (list "t" "Test" 'entry (list 'file file) "* Note %?") options)))
         (org-capture-last-stored-marker (make-marker))
         (org-capture-plist nil)
         (org-capture-bookmark nil)
         (org-capture-after-finalize-hook nil)
         (org-capture-before-finalize-hook nil)
         (org-capture-prepare-finalize-hook nil)
         (org-mode-hook (remq #'emacsvox-org-mode-setup org-mode-hook))
         (org-note-abort nil)
         (kill-ring nil)
         (kill-ring-yank-pointer nil)
         (interprogram-cut-function nil)
         (emacsvox-speak-messages t)
         (tts-punctuation-mode 'none)
         (tts-quiet t))
    (unwind-protect
        (save-window-excursion
          (org-capture nil "t")
          (insert "sample")
          (funcall check file))
      (when-let* ((base (find-buffer-visiting file)))
        (with-current-buffer base (set-buffer-modified-p nil) (kill-buffer)))
      (delete-file file))))

(ert-deftest emacsvox-org-capture-save-and-cancel-match-the-stored-note ()
  "Only play Save for a capture written to the file."
  (dolist (case '(cancel save in-memory close))
    (ert-info ((format "Capture %s" case))
      (emacsvox-test--org-with-capture
       (pcase case ('in-memory '(:no-save t)) ('close '(:no-save t :kill-buffer t)))
       (lambda (file)
         (pcase-let* ((command (key-binding (kbd (if (eq case 'cancel) "C-c C-k" "C-c C-c"))))
                      (`(,wire ,plans) (emacsvox-test--org-command-output command))
                      (action (plist-get (emacsvox-aural-concrete-plan-facts (car plans))
                                         :org-action))
                      (saved (memq case '(save close))))
           (should (= 1 (length plans)))
           (should (eq action (pcase case ('cancel 'capture-cancelled)
                                     ('in-memory 'note-changed) (_ 'capture-saved))))
           (should (equal (emacsvox-test--org-queued-words wire)
                          (when (eq case 'in-memory) '("Captured" "in" "buffer"))))
           (should (string-search (pcase case ('cancel "/close-object.")
                                         ('in-memory "/task-done.") (_ "/save-object.")) wire))
           (unless saved (should-not (string-search "/save-object." wire)))
           (unless (eq case 'cancel) (should-not (string-search "/close-object." wire)))
           (when (eq case 'in-memory)
             (with-current-buffer (find-buffer-visiting file)
               (should (buffer-modified-p))
               (should (string-match-p "Note sample" (buffer-string)))))
           (with-temp-buffer
             (insert-file-contents file)
             (should (eq (not (search-forward "Note sample" nil t)) (not saved))))))))))

(ert-deftest emacsvox-org-capture-jump-reads-the-destination ()
  "After finalizing, describe the actual destination once with the save result."
  (dolist (case '(prefix template quiet in-memory))
    (ert-info ((format "Capture and jump %s" case))
      (emacsvox-test--org-with-capture
       (pcase case ('template '(:jump-to-captured t)) ('in-memory '(:no-save t)))
       (lambda (file)
         (let ((emacsvox-speak-messages (not (eq case 'quiet))))
           (pcase-let* ((`(,wire ,plans ,history)
                         (emacsvox-test--org-command-output
                          (key-binding (kbd "C-c C-c")) (unless (eq case 'template) '(4)) t))
                        (facts (emacsvox-aural-concrete-plan-facts (car plans)))
                        (memory (eq case 'in-memory)))
             (should (eq (current-buffer) (find-buffer-visiting file)))
             (should (looking-at-p "[*] Note sample"))
             (should (equal (emacsvox-test--org-queued-words wire)
                            (append (and memory '("Captured" "in" "buffer,")) '("Note" "sample"))))
             (should (< (string-search (if memory "/task-done." "/save-object.") wire)
                        (string-search "Note" wire)))
             (should-not (string-search "/large-movement." wire))
             (should-not (string-search "last note stored" wire))
             (should (= 1 (length history)))
             (should (eq (plist-get facts :role) 'org-capture))
             (should (eq (plist-get facts :org-action) (if memory 'note-changed 'capture-saved)))
             (should (equal (plist-get facts :events) '(object-changed focus-entered))))))))))

(ert-deftest emacsvox-org-capture-return-to-last-note ()
  "Direct and double prefix jumps both read the line without the generic message."
  (dolist (step '((org-capture-goto-last-stored nil t) (org-capture (16) t) (org-capture (16) nil)))
    (emacsvox-test--org-with-capture
     nil
     (lambda (file)
       (org-capture-finalize)
       (let ((emacsvox-speak-messages (nth 2 step)))
         (pcase-let* ((`(,wire ,plans) (emacsvox-test--org-command-output (car step) (cadr step)))
                      (facts (emacsvox-aural-concrete-plan-facts (car plans))))
           (should (eq (current-buffer) (find-buffer-visiting file)))
           (should (looking-at-p "[*] Note sample"))
           (should (equal (emacsvox-test--org-queued-words wire) '("Note" "sample")))
           (should (string-search "/large-movement." wire))
           (should (eq (plist-get facts :org-action) 'capture-target))
           (should (equal (plist-get facts :events) '(focus-entered)))))))))

(ert-deftest emacsvox-org-capture-jump-omits-marked-text-from-history ()
  "Read the note on landing and omit the marked word from history."
  (emacsvox-test--org-with-capture
   nil
   (lambda (_file)
     (put-text-property (- (point) 6) (point) 'secret ?x)
     (pcase-let ((`(,wire ,_ ,history)
                  (emacsvox-test--org-command-output 'org-capture-finalize '(4) t)))
       (should (looking-at-p "[*] Note sample"))
       (should (member "Note" (emacsvox-test--org-queued-words wire)))
       (should (string-search "sample" wire))
       (should history)
       (should-not (string-search "sample" (prin1-to-string history)))))))

(ert-deftest emacsvox-org-capture-keeps-editor-mutes-on-the-stored-note ()
  "Carry the muted word into the base buffer on both save and memory-only capture."
  (dolist (options '(nil (:no-save t)))
    (emacsvox-test--org-with-capture
     options
     (lambda (file)
       (let ((voice-lock-mode t))
         (overlay-put (make-overlay (- (point) 6) (point)) 'personality 'inaudible)
         (insert " Pears")
         (dolist (out (list (emacsvox-test--command-output #'org-capture-finalize '(4))
                            (emacsvox-test--command-output #'org-capture-goto-last-stored)))
           (should (length= (cadr out) 1))
           (should (string-search "Note" (car out)))
           (should (string-search "Pears" (car out)))
           (should-not (string-search "sample" (car out))))
         (should (eq (current-buffer) (find-buffer-visiting file)))
         (should (eq (buffer-modified-p) (and options t)))
         (should (looking-at-p "[*] Note sample Pears"))
         (search-forward "sample")
         (should (emacsvox-speak--muted-character-p (1- (point))))
         (should-not (emacsvox-speak--muted-character-p (point))))))))

(ert-deftest emacsvox-org-capture-refile-reports-only-the-final-result ()
  "Report a move, copy or stored note once, including a lasting jump."
  (dolist (case '(move copy memory jump decline unsaved visit))
    (ert-info ((format "Capture and refile %s" case))
      (emacsvox-test--org-with-capture
       (pcase case ((or 'memory 'unsaved) '(:no-save t)) ('jump '(:jump-to-captured t)))
       (lambda (file)
         (let* ((org-bookmark-names-plist nil)
                (org-refile-last-stored-marker (make-marker))
                (org-refile-keep nil) (org-log-refile nil)
                (org-refile-use-cache nil) (org-after-refile-insert-hook nil)
                (org-refile-history nil) (voice-lock-mode t)
                (inhibit-message nil)
                (base (find-buffer-visiting file))
                (moved (memq case '(move copy memory jump))))
           (overlay-put (make-overlay (- (point) 6) (point)) 'secret t)
           (with-current-buffer base
             (overlay-put (make-overlay 3 11) 'secret t))
           (cl-letf (((symbol-function 'org-refile-get-location)
                      (lambda (&rest _)
                        (unless (memq case '(decline unsaved))
                          (list "Existing" file "" 1)))))
             (let* ((out (emacsvox-test--command-output
                          #'org-capture-refile (pcase case ('copy 3) ('visit '(4)))))
                    (wire (car out))
                    (facts (emacsvox-aural-concrete-plan-facts (car (cadr out)))))
               (should (length= (cadr out) 1))
               (should (eq (plist-get facts :org-action)
                           (cond ((eq case 'copy) 'refile-copied) (moved 'refile-completed)
                                 ((eq case 'unsaved) 'note-changed) (t 'capture-saved))))
               (should-not (string-search "Saving file" wire))
               (should-not (string-search "last note stored" wire))
               (if moved
                   (progn
                     (should (string-search "/yank-object." wire))
                     (should-not (string-search "/save-object." wire))
                     (should (string-search (if (eq case 'copy) "Copied" "Refiled") wire))
                     (emacsvox-test--check-live-only out "Existing"))
                 (should-not (string-search "Existing" wire))
                 (should (string-search (if (eq case 'unsaved) "Captured in buffer" "/save-object.")
                                        wire)))
               (if (eq case 'jump)
                   (progn
                     (should (eq (window-buffer) base))
                     (should (looking-at-p "[*][*] Note sample"))
                     (should (equal (plist-get facts :events) '(object-changed focus-entered)))
                     (emacsvox-test--check-live-only out "sample"))
                 (should-not (string-search "sample" wire)))
               (with-current-buffer base
                 (should (eq (and (string-search "** Note sample" (buffer-string)) t)
                             (and moved t))))))))))))

(ert-deftest emacsvox-org-capture-refile-carries-speech-marks-to-the-destination ()
  "Visit a refiled capture without retaining private words or reading muted text."
  (let ((org-bookmark-names-plist nil)
        (org-refile-last-stored-marker (make-marker))
        (org-refile-keep nil) (org-log-refile nil)
        (org-refile-use-cache nil) (org-after-refile-insert-hook nil)
        (org-refile-history nil) (voice-lock-mode t))
    (emacsvox-test--org-with-capture
     nil
     (lambda (file)
       (let ((target (list "Existing" file "" 1)))
         (overlay-put (make-overlay (- (point) 6) (point)) 'personality 'inaudible)
         (insert " Pears")
         (overlay-put (make-overlay (- (point) 5) (point)) 'secret t)
         (cl-letf (((symbol-function 'org-refile-get-location) (lambda (&rest _) target)))
           (emacsvox-test--org-command-output #'org-capture-refile))
         (let ((out (emacsvox-test--command-output #'org-capture-goto-last-stored)))
           (should (length= (cadr out) 1))
           (should (string-search "Note" (car out)))
           (should-not (string-search "sample" (car out)))
           (emacsvox-test--check-live-only out "Pears"))
         (should (looking-at-p "[*][*] Note sample Pears")))))))

(ert-deftest emacsvox-org-capture-bookmark-keeps-marks-only-on-the-saved-text ()
  "Restore marks after a file closes, without marking a replacement note."
  (dolist (case '(jump later changed refile))
    (ert-info ((format "Capture bookmark %s" case))
      (emacsvox-test--org-with-capture
       (if (eq case 'refile) '(:kill-buffer t :jump-to-captured t) '(:kill-buffer t))
       (lambda (file)
         (let ((org-capture-bookmark t)
               (org-bookmark-names-plist '(:last-capture "Test note"))
               (bookmark-default-file (concat file ".bookmarks"))
               (bookmark-alist nil) (bookmark-save-flag nil)
               (org-refile-last-stored-marker (make-marker))
               (org-refile-keep nil) (org-log-refile nil)
               (org-refile-use-cache nil) (org-after-refile-insert-hook nil)
               (org-refile-history nil) (voice-lock-mode t)
               (emacsvox-org--closed-capture nil)
               (emacsvox-org--reopened-capture nil)
               (org-mode-hook nil))
           (overlay-put (make-overlay (- (point) 6) (point)) 'personality 'inaudible)
           (insert " Pears")
           (overlay-put (make-overlay (- (point) 5) (point)) 'secret t)
           (insert "\nFruit")
           (put-text-property (- (point) 5) (point) 'secret t)
           (pcase case
             ('refile
              (cl-letf (((symbol-function 'org-refile-get-location)
                         (lambda (&rest _) (list "Existing" file "" 1))))
                (let* ((inhibit-message nil)
                       (out (emacsvox-test--command-output #'org-capture-refile)))
                  (should (length= (cadr out) 1))
                  (should (string-search "Refiled to Existing" (car out)))
                  (should-not (string-search "sample" (car out)))
                  (should-not (string-search "Saving file" (car out)))
                  (emacsvox-test--check-live-only out "Pears"))))
             ('jump
              (let ((out (emacsvox-test--command-output #'org-capture-finalize '(4))))
                (emacsvox-test--check-live-only out "Pears")
                (should-not (string-search "sample" (car out)))))
             (_
              (emacsvox-test--org-command-output #'org-capture-finalize)
              (should-not (find-buffer-visiting file))
              (should-not (string-search "Pears" (prin1-to-string emacsvox-org--closed-capture)))
              (when (eq case 'changed)
                (with-temp-file file (insert "* Existing\n* Note orange Plums\nSeeds\n")))))
           (let ((out (emacsvox-test--command-output #'org-capture-goto-last-stored)))
             (should (length= (cadr out) 1))
             (should (eq (current-buffer) (find-buffer-visiting file)))
             (should-not (buffer-modified-p))
             (if (eq case 'changed)
                 (progn
                   (should (string-search "orange" (car out)))
                   (should-not (emacsvox-aural--word-protection (point) (point-max))))
               (emacsvox-test--check-live-only out "Pears")
               (should-not (string-search "sample" (car out)))
               (search-forward "Fruit")
               (should (eq (emacsvox-aural--word-protection (match-beginning 0) (point))
                           'hidden))
               (kill-buffer)
               (let ((again (emacsvox-test--command-output #'org-capture-goto-last-stored)))
                 (emacsvox-test--check-live-only again "Pears")
                 (should-not (string-search "sample" (car again))))))))))))

(ert-deftest emacsvox-org-capture-failed-visit-keeps-the-error ()
  "A saved note can lose its destination before a requested visit."
  (emacsvox-test--org-with-capture
   nil
   (lambda (file)
     (let ((org-bookmark-names-plist nil)
           (org-capture-after-finalize-hook
            (list (lambda () (set-marker org-capture-last-stored-marker nil)))))
       (should (equal (should-error (emacsvox-test--org-command-output 'org-capture-finalize '(4)))
                      '(error "Cannot find location")))
       (should-not (eq (current-buffer) (find-buffer-visiting file)))
       (with-temp-buffer
         (insert-file-contents file)
         (should (search-forward "Note sample" nil t)))))))

(ert-deftest emacsvox-org-capture-lifecycle-cues-remain-unconditional ()
  "Finalizing and cancelling captures submit their lifecycle cues natively."
  (let ((ems--interactive-fn-name nil)
        submissions)
    (cl-letf
        (((symbol-function 'emacsvox-aural-submit-actions)
          (lambda (&rest arguments)
            (push arguments submissions))))
      (emacsvox-test--org-with-capture nil (lambda (_file) (org-capture-finalize)))
      (emacsvox-test--org-with-capture nil (lambda (_file) (org-capture-kill))))
    (setq submissions (nreverse submissions))
    (should (= (length submissions) 2))
    (should
     (equal
      (mapcar
       (lambda (arguments)
         (emacsvox-aural-compatibility-action-value
          (car
           (plist-get arguments :compatibility-actions))))
       submissions)
      '(save-object close-object)))
    (should
     (equal
      (mapcar
       (lambda (arguments)
         (plist-get (plist-get arguments :facts) :org-action))
       submissions)
      '(capture-saved capture-cancelled)))))

(ert-deftest emacsvox-org-markdown-export-feedback-is-target-aware ()
  "Interactive Markdown export submits completion and buffer context once."
  (let* ((ems--interactive-fn-name 'org-md-export-as-markdown)
         (submissions
          (emacsvox-test--capture-org-submissions
            (emacsvox--advice-org-md-export-as-markdown-after)))
         (arguments (cdar submissions))
         (action
          (car (plist-get arguments :compatibility-actions))))
    (should (= (length submissions) 1))
    (should
     (equal
      (plist-get arguments :facts)
      '(:role org-export :events (object-changed)
        :org-action export-completed)))
    (should
     (eq
      (emacsvox-aural-compatibility-action-value action)
      'task-done))))

(ert-deftest emacsvox-org-risky-advice-is-directly-registered ()
  "Org deletion and export advice uses native advice directly."
  (dolist
      (entry
       '((org-delete-char :around emacsvox--advice-org-delete-char-around)
         (org-export--dispatch-action
          :before emacsvox--advice-org-export--dispatch-action-before)
         (org-export-to-file :after
                             emacsvox--advice-org-export-to-file-after)))
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp target))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-org-delete-char-follows-the-signed-count ()
  "Control d should speak the deleted range just once, including backward edits."
  (dolist (case '(("abcXYZ" 4 -1 "abXYZ" "c") ("abcXYZ" 4 2 "abcZ" "XY")
                  ("abcXYZ" 4 -2 "aXYZ" "bc") ("abcXYZ" 4 0 "abcXYZ" nil)
                  ("ab?XYZ" 3 nil "abXYZ" "question mark")
                  ("abQxyz" 4 -1 "abxyz" "Q" secret)
                  ("abQxyz" 3 nil "abxyz" muted mute)
                  ("abQxyz" 3 nil "abxyz" "Deleted hidden text" fold)))
    (ert-info ((format "%S" case))
      (with-temp-buffer
        (emacsvox-test--activate-org-mode #'org-mode)
        (insert (car case))
        (goto-char (nth 1 case))
        (setq-local voice-lock-mode t tts-punctuation-mode 'none)
        (pcase (nth 5 case)
          ('secret (overlay-put (make-overlay 3 4) 'secret ?*))
          ('mute (put-text-property 3 4 'personality 'inaudible))
          ('fold (overlay-put (make-overlay 3 4) 'invisible t)))
        (let ((facts (emacsvox-test--check-deletion
                      'org (key-binding (kbd "C-d")) (nth 2 case)
                      (nth 3 case) (nth 4 case))))
          (when facts
            (should (eq 'org-content (plist-get facts :role)))
            (should (equal '(object-changed) (plist-get facts :events)))))))))

(ert-deftest emacsvox-org-delete-char-ignores-tag-realignment ()
  "Tag alignment can remove more whitespace even with a zero prefix."
  (dolist (count '(0 -2 1))
    (with-temp-buffer
      (emacsvox-test--activate-org-mode #'org-mode)
      (setq-local org-auto-align-tags t org-tags-column 24)
      (insert "* Alpha      :work:")
      (goto-char 6)
      (overlay-put (make-overlay 9 10) 'secret ?*)
      (let* ((title (pcase count (0 "* Alpha") (-2 "* Aha") (1 "* Alpa")))
             (label (pcase count (-2 "lp") (1 "h")))
             (facts (emacsvox-test--check-deletion
                     'org #'org-delete-char count
                     (concat title (make-string (- 24 (length title)) 32) ":work:")
                     label)))
        (when facts
          (should (eq 'heading (plist-get facts :role)))
          (should (= 1 (plist-get facts :level))))))))

(ert-deftest emacsvox-org-delete-char-follows-the-original-cell ()
  "Padding after a table edit leaves the line length unchanged."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (insert "| One | Two |\n|-----+-----|\n| Red | Blue |")
    (search-backward "Blue")
    (let ((facts (emacsvox-test--check-deletion
                  'org (key-binding (kbd "C-d")) nil
                  "| One | Two |\n|-----+-----|\n| Red | lue  |" "B")))
      (should (eq 'org-table (plist-get facts :role)))
      (should (= 2 (plist-get facts :org-table-row)))
      (should (= 2 (plist-get facts :org-table-column))))))

(ert-deftest emacsvox-org-delete-char-preserves-failure-and-no-op ()
  "A refusal or failed edit produces no deletion cue or premature boundary."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (let (calls feedback)
      (cl-letf (((symbol-function 'emacsvox-speak-edit-operation)
                 (lambda (&rest _) (push 'edit feedback)))
                ((symbol-function 'emacsvox-speak-char)
                 (lambda (&rest _) (push 'character feedback)))
                ((symbol-function 'emacsvox-aural-submit)
                 (lambda (&rest _) (push 'speech feedback)))
                ((symbol-function 'emacsvox-aural-submit-actions)
                 (lambda (&rest _) (push 'cue feedback))))
        (should-error (call-interactively #'org-delete-char) :type 'end-of-buffer)
        (let ((ems--interactive-fn-name 'org-delete-char))
          (should (eq 'result
                      (emacsvox--advice-org-delete-char-around
                       (lambda (n) (push n calls) 'result) 3))))
        (should (equal calls '(3)))
        (should-not feedback)))))

(ert-deftest emacsvox-org-delete-char-is-quiet-programmatically ()
  "A Lisp caller can remove text without announcing a separate edit."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (insert "abc")
    (goto-char (point-min))
    (let ((ems--interactive-fn-name nil) feedback)
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (lambda (&rest _) (push 'text feedback)))
                ((symbol-function 'emacsvox-aural-submit-actions)
                 (lambda (&rest _) (push 'cue feedback))))
        (org-delete-char 2)
        (should (equal (buffer-string) "c"))
        (should-not feedback)))))

(ert-deftest emacsvox-org-legacy-completion-calls-original-once ()
  "The optional legacy Org completion wrapper submits one native result."
  (with-temp-buffer
    (let ((calls 0)
          submissions)
      (cl-letf
          (((symbol-function 'emacsvox-get-minibuffer-contents)
            (lambda () ""))
           ((symbol-function 'emacsvox-aural-submit)
            (lambda (content &rest arguments)
              (push (cons content arguments) submissions))))
        (should
         (eq
          'result
          (emacsvox--advice-org-complete-around
           (lambda ()
             (cl-incf calls)
             (insert "completed")
             'result))))
      (should (= calls 1))
      (should (= (length submissions) 1))
      (should (equal (caar submissions) "completed"))
      (should
       (equal
        (plist-get (cdar submissions) :facts)
        '(:role org-content :events (object-changed))))
      (should (eq (plist-get (cdar submissions) :occasion) 'edit))))))

(ert-deftest emacsvox-org-legacy-completion-presents-visible-candidate ()
  "An unchanged legacy completion presents the visible candidate natively."
  (with-temp-buffer
    (insert "prefix")
    (goto-char (point-min))
    (let (submitted)
      (cl-letf
          (((symbol-function 'emacsvox-org--visible-completion-content)
            (lambda () "candidate"))
           ((symbol-function 'emacsvox-aural-submit)
            (lambda (content &rest arguments)
              (setq submitted (cons content arguments)))))
        (emacsvox--advice-org-complete-around
         (lambda () 'unchanged)))
      (should (equal (car submitted) "candidate"))
      (should
       (equal
        (plist-get (cdr submitted) :facts)
        '(:role candidate :events (focus-entered))))
      (should
       (equal
        (mapcar
         #'emacsvox-aural-compatibility-action-value
         (plist-get (cdr submitted) :compatibility-actions))
        '(help))))))

(ert-deftest emacsvox-org-legacy-completion-does-not-create-a-command ()
  "Absent legacy Org completion remains absent on current Org."
  (unless (symbol-file 'org-complete 'defun)
    (should-not (fboundp 'org-complete))))

(ert-deftest emacsvox-org-export-dispatch-uses-explicit-arguments ()
  "Export choices are one native submission without a forced delay."
  (let ((entries '((?a "Alpha") (?b "Beta")))
        submissions)
    (setq submissions
          (emacsvox-test--capture-org-submissions
            (emacsvox--advice-org-export--dispatch-action-before
             "Export" '(?a ?b) entries nil nil nil)))
    (should (= (length submissions) 1))
    (should (equal (caar submissions) "a: Alpha\nb: Beta"))
    (should
     (equal
      (plist-get (cdar submissions) :facts)
      '(:role org-export :events (focus-entered)
        :org-action export-menu-opened)))
    (should (eq (plist-get (cdar submissions) :occasion) 'inspection))))

(ert-deftest emacsvox-org-eww-preview-is-native-and-one-shot ()
  "An exported HTML preview submits once and removes its global callback."
  (with-temp-buffer
    (insert "Rendered preview")
    (let ((emacsvox-eww-post-hook nil)
          opened
          submitted)
      (cl-letf
          (((symbol-function 'funcall-interactively)
            (lambda (function &rest arguments)
              (setq opened (cons function arguments))
              (run-hooks 'emacsvox-eww-post-hook)))
           ((symbol-function 'emacsvox-aural-submit)
            (lambda (content &rest arguments)
              (setq submitted (cons content arguments)))))
        (emacsvox-org-eww-file "/tmp/preview.html" nil))
      (should (equal opened '(eww-open-file "/tmp/preview.html")))
      (should-not emacsvox-eww-post-hook)
      (should (equal (car submitted) "Rendered preview"))
      (should
       (equal
        (plist-get (cdr submitted) :facts)
        '(:role org-export :events (focus-entered)
          :org-action preview-changed)))
      (should (eq (plist-get (cdr submitted) :occasion) 'navigation)))))

(ert-deftest emacsvox-org-eww-preview-cleans-up-after-open-error ()
  "A failed EWW open does not leave the preview callback installed."
  (let ((emacsvox-eww-post-hook nil))
    (cl-letf
        (((symbol-function 'funcall-interactively)
          (lambda (&rest _) (error "open failed"))))
      (should-error
       (emacsvox-org-eww-file "/tmp/missing.html" nil)
       :type 'error))
    (should-not emacsvox-eww-post-hook)))

(ert-deftest emacsvox-org-export-to-file-uses-explicit-file ()
  "Export completion reports the FILE argument directly."
  (let (submitted)
    (cl-letf
        (((symbol-function 'emacsvox-org--submit-message-feedback)
          (lambda (facts occasion icon text)
            (setq submitted (list facts occasion icon text)))))
      (emacsvox--advice-org-export-to-file-after
       'html "/tmp/report.html" nil nil nil nil nil nil))
    (should
     (equal
      submitted
      '((:role org-export :events (object-changed)
         :org-action export-completed)
        notification save-object "Wrote /tmp/report.html")))))

(ert-deftest emacsvox-org-publish-hook-is-reload-safe-and-explicit ()
  "Publishing uses one named hook and reports the produced file."
  (should
   (= 1
      (cl-count
       #'emacsvox-org--publish-finished
       org-publish-after-publishing-hook)))
  (let (submitted)
    (cl-letf
        (((symbol-function 'emacsvox-org--submit-message-feedback)
          (lambda (facts occasion icon text)
            (setq submitted (list facts occasion icon text)))))
      (emacsvox-org--publish-finished
       "/tmp/source.org" "/tmp/site/index.html"))
    (should
     (equal
      submitted
      '((:role org-export :events (object-changed)
         :org-action publish-completed)
        notification save-object "Published /tmp/site/index.html")))))

(ert-deftest emacsvox-org-document-trees-respect-blocks-and-edits ()
  (dolist (case '(("#+begin_example" "#+end_example" t)
                  ("#+begin_example\n```text" "```\n#+end_example" t)
                  ("#+begin_example\n```python" "```\n#+end_example" nil)
                  ("#+begin_src text" "#+end_src" nil)
                  ("* Outline" "| A | B |" nil)
                  ("#+begin_example" "" nil)))
    (with-temp-buffer
      (emacsvox-test--activate-org-mode #'org-mode)
      (insert (car case) "\nRoot\n├── One\n│   └── Nested\n└── Two\n" (cadr case))
      (goto-char (point-min))
      (search-forward "Root")
      (beginning-of-line)
      (let ((source (buffer-string))
            (this-command 'next-line) (last-command 'next-line)
            spoken)
        (dotimes (_ 5)
          (emacsvox-speak-line-with-speaker (lambda (s) (push s spoken)))
          (forward-line 1))
        (setq spoken (nreverse spoken))
        (if (nth 2 case)
            (progn
              (should (equal (seq-take spoken 4)
                             '("Tree. Root" "Level 1. One" "Level 2. Nested" "Level 1. Two")))
              (should (string-prefix-p "End of tree." (nth 4 spoken))))
          (should (equal (nth 1 spoken) "├── One")))
        (should (equal source (buffer-string)))
        (goto-char (point-min))
        (search-forward "├──")
        (replace-match "word")
        ;; Reading an untouched sibling must also see the invalidated tree.
        (search-forward "Two")
        (let ((last-command 'self-insert-command))
          (emacsvox-speak-line-with-speaker (lambda (s) (should (equal s "└── Two")))))))))

(ert-deftest emacsvox-org-ebook-follow-never-deletes-the-mark ()
  "Org passes a prefix to the link handler.  Following a link only opens it."
  (require 'emacsvox-eww)
  (save-window-excursion
    (let ((emacsvox-eww-marks (make-hash-table :test #'equal))
          (emacsvox-eww-marks-file (make-temp-file "emacsvox-book-marks-"))
          (emacsvox-speak-messages nil)
          (tts-quiet t)
          (emacsvox-use-icons nil))
      (unwind-protect
          (with-temp-buffer
            (let ((eww-mode-hook nil)) (eww-mode))
            (setq-local eww-data '(:url "file:///example/reader.html"
                                   :source "First\nSaved place\n"))
            (let ((inhibit-read-only t)) (insert "First\nSaved place\n"))
            (let ((book (current-buffer)))
              (puthash "place" (make-emacsvox-eww-mark
                                :type 'local-file :book "/example/reader.html"
                                :name "place" :point 7)
                       emacsvox-eww-marks)
              (dolist (prefix '(nil (4) (16)))
                (with-current-buffer book (goto-char (point-min)))
                (with-temp-buffer
                  (switch-to-buffer (current-buffer))
                  (emacsvox-test--activate-org-mode #'org-mode)
                  (insert "[[ebook:place][My book]]")
                  (goto-char 3)
                  (let ((current-prefix-arg prefix))
                    (call-interactively (key-binding (kbd "C-c C-o"))))
                  (should (gethash "place" emacsvox-eww-marks))
                  (should (eq book (window-buffer)))
                  (should (looking-at "Saved place"))))))
        (delete-file emacsvox-eww-marks-file)))))

(ert-deftest emacsvox-org-table-reads-cell-and-header-marks-at-their-own-positions ()
  "Keep a live overlay on each requested cell out of recorded speech."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (insert "| Fruit | Pears |\n|---+---|\n| Apples | Plums |\n")
    (let ((emacsvox-speak-messages t) marks)
      (dolist (name '("Pears" "Apples" "Plums"))
        (goto-char (point-min))
        (search-forward name)
        (let ((overlay (make-overlay (match-beginning 0) (point))))
          (overlay-put overlay 'secret t)
          (push overlay marks)))
      (let* ((here (point))
             (command #'emacsvox-org-table-speak-both-headers-and-element)
             (out (emacsvox-test--command-output command)))
        (should (= here (point)))
        (dolist (name '("Pears" "Apples" "Plums"))
          (emacsvox-test--check-live-only out name))
        (mapc #'delete-overlay marks)
        (let ((again (emacsvox-test--command-output command)))
          (dolist (name '("Pears" "Apples" "Plums"))
            (should (string-search name (nth 2 again)))))))))

(ert-deftest emacsvox-org-narrow-reports-accessible-lines-and-real-changes ()
  "Keep the restriction, its spoken size and the change cue in agreement."
  (dolist (command '(org-narrow-to-subtree org-narrow-to-element org-narrow-to-block
                     org-toggle-narrow-to-subtree))
    (with-temp-buffer
      (emacsvox-test--activate-org-mode #'org-mode)
      (insert "* One\n** Two\nFirst line\nSecond\n\n#+begin_example\nAlpha\nBeta\n#+end_example\n* End\n")
      (goto-char (point-min))
      (search-forward (if (eq command 'org-narrow-to-block) "Alpha" "First"))
      (let* ((emacsvox-speak-messages t)
             (original (point))
             (first (emacsvox-test--command-output command))
             (text (format "Narrowed to %d lines" (count-lines (point-min) (point-max)))))
        (should (buffer-narrowed-p))
        (should (= original (point)))
        (should (length= (cadr first) 1))
        (should (string-search text (car first)))
        (should (string-search "mark-object" (car first)))
        (should-not (string-search "yank-object" (car first)))
        (should (eq 'narrowed (plist-get (emacsvox-aural-concrete-plan-facts (caadr first))
                                         :org-action)))
        (let ((again (emacsvox-test--command-output command)))
          (should (length= (cadr again) 1))
          (should-not (string-search "mark-object" (car again)))
          (if (eq command 'org-toggle-narrow-to-subtree)
              (progn
                (should-not (buffer-narrowed-p))
                (should (string-search "Whole buffer accessible" (car again)))
                (should (string-search "open-object" (car again))))
            (should (string-search text (car again)))
            (should-not (string-search "open-object" (car again)))))))))

(ert-deftest emacsvox-org-subtree-copy-reports-only-the-accepted-text ()
  "Check refused, filtered and duplicate copies without importing stale text."
  (dolist (case '(empty refused replace twice external save-previous))
    (with-temp-buffer
      (emacsvox-test--activate-org-mode #'org-mode)
      (let* ((tree "** Pears\nFirst body\n")
             (org-subtree-clip "* Older\n")
             (org-subtree-clip-folded t)
             (kill-ring (unless (eq case 'empty) (list org-subtree-clip)))
             (kill-ring-yank-pointer kill-ring)
             (kill-do-not-save-duplicates t)
             (declined (memq case '(empty refused)))
             (kill-transform-function
              (cond (declined #'ignore) ((eq case 'replace) (lambda (_) "Plum"))))
             (save-interprogram-paste-before-kill (eq case 'save-previous))
             (imports 0)
             (interprogram-paste-function
              (lambda () (cl-incf imports) "* External\n"))
             (interprogram-cut-function nil)
             (emacsvox-speak-messages t)
             (last-command nil))
        (insert "* Parent\n" tree "** Orange\n")
        (goto-char (point-min))
        (search-forward "First")
        (when (eq case 'twice)
          (emacsvox-test--command-output #'org-copy-subtree))
        (let* ((here (point))
               (out (emacsvox-test--command-output
                     (if (memq case '(refused save-previous)) #'org-copy-special
                       #'org-copy-subtree)))
               (saved (if (eq case 'replace) "Plum" tree)))
          (should (= here (point)))
          (should (equal (buffer-string) (concat "* Parent\n" tree "** Orange\n")))
          (should (= imports (if save-interprogram-paste-before-kill 1 0)))
          (should (length= (cadr out) 1))
          (should-not (string-match-p "yank-object\\|First body\\|Pears" (car out)))
          (if declined
              (progn
                (should (string-search "Nothing copied" (car out)))
                (should-not (string-search "mark-object" (car out)))
                (should (equal kill-ring (unless (eq case 'empty) '("* Older\n"))))
                (should (equal org-subtree-clip "* Older\n"))
                (should org-subtree-clip-folded))
            (should (string-search (format "Copied %d characters" (length saved)) (car out)))
            (should (string-search "mark-object" (car out)))
            (should (equal kill-ring (append (list saved)
                                             (when save-interprogram-paste-before-kill
                                               '("* External\n"))
                                             '("* Older\n"))))))))))

(ert-deftest emacsvox-org-subtree-paste-reads-the-inserted-level-and-heading-once ()
  "Keep one paste cue and the heading's speech protection when changing levels."
  (dolist (command '(org-paste-special org-paste-subtree))
    (dolist (prefix '(1 (4) (16) nil))
      (with-temp-buffer
        (emacsvox-test--activate-org-mode #'org-mode)
        (let ((org-subtree-clip nil) (org-subtree-clip-folded nil)
              (org-markers-to-move nil)
              (kill-ring nil) (kill-ring-yank-pointer nil)
              (interprogram-cut-function nil) (interprogram-paste-function nil)
              (emacsvox-speak-messages t) (last-command nil))
          (insert "* Parent\n** Red Pears\nFirst body\n** Orange\nAnother body\n*** Child\n")
          (goto-char (point-min))
          (search-forward "Pears")
          (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)
          (emacsvox-test--command-output #'org-copy-subtree)
          (search-forward "Another")
          (let ((out (emacsvox-test--command-output command prefix)))
            (should (looking-at-p "\\*+ Red Pears"))
            (should (length= (cadr out) 1))
            (should (string-search (format "level %d subtree" (org-outline-level)) (car out)))
            (should (string-search "yank-object" (car out)))
            (should-not (string-search "First body" (car out)))
            (emacsvox-test--check-live-only out "Pears")
            (emacsvox-test--check-live-only
             (emacsvox-test--command-output #'emacsvox-speak-line) "Pears")))))))

(ert-deftest emacsvox-org-subtree-paste-keeps-invalid-levels-out-of-the-buffer ()
  "Reject impossible promotions before inserting, retaining the unshifted paste."
  (dolist (command '(org-paste-special org-paste-subtree))
    (with-temp-buffer
      (emacsvox-test--activate-org-mode #'org-mode)
      (insert "* Parent\nBody\n* End\n")
      (goto-char (point-min))
      (search-forward "Body")
      (set-buffer-modified-p nil)
      (buffer-enable-undo)
      (let* ((here (point))
             (org-subtree-clip nil) (org-markers-to-move nil)
             (kill-ring '("** Pears\nFirst body\n"))
             (kill-ring-yank-pointer kill-ring)
             (interprogram-paste-function nil))
        (dolist (level '(0 -2))
          (should-error (emacsvox-test--command-output command level) :type 'user-error)
          (should (= (point) here))
          (should (equal (buffer-string) "* Parent\nBody\n* End\n"))
          (should-not (buffer-modified-p))
          (should-not buffer-undo-list))
        (let ((out (emacsvox-test--command-output command -1)))
          (should (looking-at-p "\\*\\* Pears"))
          (should (string-search "level 2 subtree" (car out))))))))

(ert-deftest emacsvox-org-heading-boundaries-follow-direction-and-visible-destinations ()
  "Reserve movement sounds for a heading that the command reached."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (insert "Front\n* Parent\n** Pears\nBody\n*** Hidden\n** Orange\nLast\n")
    (goto-char (point-min))
    (search-forward "Pears")
    (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)
    (font-lock-ensure)
    (pcase-dolist
        (`(,start ,key ,count ,result ,moved)
         '(("Parent" "C-c C-p" nil "No previous heading" nil)
           ("Last" "C-c C-n" nil "No next heading" nil)
           ("Pears" "C-c C-p" -9 "No next heading" nil)
           ("Pears" "C-c C-n" -9 "No previous heading" nil)
           ("Body" "C-c C-b" nil "No previous heading" nil)
           ("Last" "C-c C-f" nil "No next heading" nil)
           ("Body" "C-c C-f" -1 "No previous heading" nil)
           ("Body" "C-c C-n" 0 "Body" nil)
           ("Body" "C-c C-p" nil "Pears" t)
           ("Body" "C-c C-f" 9 "Orange" t)
           ("Orange" "C-c C-b" 1 "Pears" t)))
      (goto-char (point-min))
      (search-forward start)
      (let ((out (emacsvox-test--command-output (key-binding (kbd key)) count)))
        (should (length= (cadr out) 1))
        (should (string-search result (car out)))
        (should (eq moved (and (string-search "large-movement" (car out)) t)))
        (when (string-prefix-p "No " result)
          (should (equal '(operation-failed)
                         (plist-get (emacsvox-aural-concrete-plan-facts (caadr out)) :events))))
        (when (equal result "Pears")
          (emacsvox-test--check-live-only out "Pears"))))
    (goto-char (point-min))
    (search-forward "Pears")
    (org-fold-hide-subtree)
    (let ((out (emacsvox-test--command-output #'org-next-visible-heading)))
      (should (string-search "Orange" (car out)))
      (should-not (string-search "Hidden" (car out)))
      (should (string-search "large-movement" (car out))))))

(ert-deftest emacsvox-org-mark-reports-the-growing-selection-once ()
  "Check the extent, actual text and cue for nested and repeated marks."
  (pcase-dolist
      (`(,command ,prefix ,counts)
       '((org-mark-subtree nil (4 6 8)) (org-mark-element nil (1 3 5))
         (org-mark-subtree (4) (8)) (org-mark-subtree - (4))))
    (with-temp-buffer
      (emacsvox-test--activate-org-mode #'org-mode)
      (insert "* First\nBody\n** Red Pears\nFirst Peach\n*** Child\nChildren\n** Orange\nMore\n* Last\nEnd\n")
      (goto-char (point-min))
      (search-forward "Peach")
      (let ((last-command nil) (transient-mark-mode t) (mark-active nil)
            (select-enable-clipboard nil) (emacsvox-speak-messages t))
        (dolist (lines counts)
          (let* ((out (emacsvox-test--command-output command prefix))
                 (wire (car out)))
            (should mark-active)
            (should (= lines (count-lines (region-beginning) (region-end))))
            (should (string-search (format "containing %d line" lines) wire))
            (should (string-search "mark-object" wire))
            (should-not (string-search "large-movement" wire))
            (should (length= (cadr out) 1))
            (should (= (cl-count "s" (split-string wire "\n") :test #'equal) 1))
            (setq prefix nil last-command command)))))))

(ert-deftest emacsvox-org-paragraph-motion-follows-the-destination-element ()
  "Do not skip a heading or a row to read an unrelated paragraph."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (insert "Preamble\n\n* Red Pears\nFirst Peach\nsecond line\n\n** Orange\n"
            "| Field | Value |\n| A | New |\n\n- Plum\n- Apple\n\n* Last\nLast body\n")
    (goto-char (point-min))
    (dolist (word '("Pears" "Peach"))
      (search-forward word)
      (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t))
    (font-lock-ensure)
    (goto-char (point-min))
    (dolist (expected '("Pears" "First Peach second line" "Orange" "Field" "Plum"
                        "Last" "Last body" "End of buffer"))
      (let ((out (emacsvox-test--command-output #'org-forward-paragraph)))
        (should (length= (cadr out) 1))
        (should (string-search expected (car out)))
        (unless (equal expected "Last body")
          (should-not (string-search "Last body" (car out))))
        (when (string-match "\\(Pears\\|Peach\\)" expected)
          (emacsvox-test--check-live-only out (match-string 1 expected)))))
    (goto-char (point-min))
    (search-forward "Pears")
    (org-narrow-to-subtree)
    (goto-char (point-min))
    (org-fold-hide-subtree)
    (let ((out (emacsvox-test--command-output #'org-backward-paragraph)))
      (should (string-search "Beginning of buffer" (car out))))
    (org-fold-show-subtree)
    (search-forward "Apple")
    (let ((out (emacsvox-test--command-output #'org-forward-element)))
      (should (eobp))
      (should (string-search "End of buffer" (car out)))
      (should-not (string-search "large-movement" (car out))))))

(ert-deftest emacsvox-org-paragraph-motion-respects-narrowed-and-folded-headings ()
  "Read the visible heading and keep cached paragraph bounds inside the restriction."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (insert "* Parent\nBody\n** Red Pears\nFirst Peach\n*** Child\nChildren\n** Orange\n")
    (goto-char (point-min))
    (search-forward "Pears")
    (org-fold-hide-subtree)
    (goto-char (point-min))
    (search-forward "Body")
    (beginning-of-line)
    (let ((out (emacsvox-test--command-output #'org-forward-paragraph)))
      (should (string-search "Pears" (car out)))
      (should-not (string-search "Peach" (car out))))
    (org-fold-show-subtree)
    (search-forward "Children")
    (org-element-at-point)
    (org-narrow-to-subtree)
    (goto-char (point-max))
    (let ((out (emacsvox-test--command-output #'org-backward-paragraph)))
      (should (string-search "Children" (car out)))
      (should-not (string-search "Orange" (car out))))))

(defun emacsvox-test--org-warning (command &optional prefix)
  "Run COMMAND with PREFIX and report its user error through Emacsvox."
  (emacsvox-test--command-output
   (lambda ()
     (interactive)
     (let ((current-prefix-arg prefix) (this-command command))
       (condition-case data
           (call-interactively command)
         (user-error (emacsvox-error-handler data nil command)))))))

(ert-deftest emacsvox-org-indirect-parent-requests-stop-at-the-accessible-root ()
  "Keep the earlier buffer, selection and position when a parent is unreachable."
  (dolist (case '(source agenda narrowed missing))
    (let* ((agenda (eq case 'agenda))
           (command (if agenda #'org-agenda-tree-to-indirect-buffer
                      #'org-tree-to-indirect-buffer))
           (limited (memq case '(narrowed missing)))
           (org-indirect-buffer-display 'other-window)
           (org-last-indirect-buffer nil)
           (org-agenda-last-indirect-buffer nil)
           (up (symbol-function 'org-up-heading-safe))
           (visits 0))
      (emacsvox-test--org-with-tasks
       agenda
       (lambda (source)
         (let ((origin (current-buffer)) (pos (point)))
           (when (eq case 'narrowed) (org-narrow-to-subtree))
           (with-current-buffer source
             (save-excursion
               (goto-char (point-min))
               (search-forward (if limited "Apples" "Pears"))
               (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)))
           (unwind-protect
               (cl-letf (((symbol-function 'org-up-heading-safe)
                          (lambda ()
                            ;; Bound a regression in Org's parent loop.
                            (when (> (cl-incf visits) 12) (error "Parent loop"))
                            (funcall up))))
                 (let* ((out (emacsvox-test--command-output command (if limited 2 -1)))
                        (clone org-last-indirect-buffer))
                   (should (buffer-live-p clone))
                   (should (eq (buffer-base-buffer clone) source))
                   (should (length= (cadr out) 1))
                   (emacsvox-test--check-live-only out (if limited "Apples" "Pears"))
                   (switch-to-buffer origin)
                   (dolist (arg (if limited '(0 1 -1) '(0 -2 -3)))
                     (setq visits 0)
                     (let ((warning (emacsvox-test--org-warning command arg)))
                       (should (length= (cadr warning) 1))
                       (should (string-search "warn-user" (car warning)))
                       (should (string-search "No accessible parent heading" (car warning)))
                       (should-not (string-search "Cloned" (car warning)))
                       (should (eq (current-buffer) origin))
                       (should (= pos (point)))
                       (should (eq clone org-last-indirect-buffer))
                       (should (buffer-live-p clone))))))
             (when (buffer-live-p org-last-indirect-buffer)
               (kill-buffer org-last-indirect-buffer)))))
       (concat (unless (eq case 'missing) "* Pears\n") "** TODO Apples\nMore\n")))))

(ert-deftest emacsvox-org-subtree-refused-cuts-preserve-the-draft-and-clipboard ()
  "Check both cut commands with folded text, active marks and no usable undo."
  (dolist (style '(text-properties overlays))
    (dolist (case '(older empty append error invalid))
      (with-temp-buffer
        (let ((org-fold-core-style style))
          (emacsvox-test--activate-org-mode #'org-mode)
          (insert "* First\n** Pears\nDraft\n*** Child\nMore\n** Orange\n")
          (goto-char (point-min))
          (search-forward "Pears")
          (let* ((here (point)) (secret (make-overlay (- here 5) here))
                 (org-log-note-marker (copy-marker (1- here)))
                 (org-markers-to-move (list (cons org-log-note-marker 1)))
                 (previous org-markers-to-move)
                 (org-subtree-clip "* Older\n") (org-subtree-clip-folded nil)
                 (kill-ring (unless (eq case 'empty) (list org-subtree-clip)))
                 (kill-ring-yank-pointer kill-ring)
                 (interprogram-paste-function (lambda () (ert-fail "Read clipboard")))
                 (interprogram-cut-function (lambda (_) (ert-fail "Wrote clipboard")))
                 (save-interprogram-paste-before-kill t)
                 (last-command (and (eq case 'append) 'kill-region))
                 (command (if (eq case 'empty) #'org-cut-subtree #'org-cut-special))
                 (calls 0) (transient-mark-mode t)
                 (kill-transform-function
                  (lambda (_)
                    (cl-incf calls)
                    (when (eq case 'error) (error "Filter interrupted"))
                    (eq case 'invalid))))
            (overlay-put secret 'secret t)
            (overlay-put secret 'evaporate t)
            (org-fold-hide-subtree)
            (set-mark (1- here))
            (activate-mark)
            (set-buffer-modified-p nil)
            (when (eq case 'older) (buffer-enable-undo))
            (let ((tick (buffer-chars-modified-tick)) (undo buffer-undo-list))
              (if (eq case 'error)
                  (should-error (emacsvox-test--command-output command))
                (let ((out (emacsvox-test--org-warning command)))
                  (should (length= (cadr out) 1))
                  (should (string-search "warn-user" (car out)))
                  (should (string-search "Subtree cut cancelled" (car out)))
                  (should-not (string-match-p "delete-object\\|yank-object\\|Pears" (car out)))))
              (should (= calls 1))
              (should (= tick (buffer-chars-modified-tick)))
              (should (eq undo buffer-undo-list))
              (should-not (buffer-modified-p))
              (should (= here (point)))
              (should (and mark-active (= (mark) (1- here))))
              (should (equal (overlay-start secret) (- here 5)))
              (should (org-invisible-p (line-end-position)))
              (should (eq org-markers-to-move previous))
              (should (= org-log-note-marker (1- here)))
              (should (equal org-subtree-clip "* Older\n"))
              (should-not org-subtree-clip-folded)
              (should (equal kill-ring (unless (eq case 'empty) '("* Older\n")))))))))))

(ert-deftest emacsvox-org-subtree-cut-reports-the-actual-edit ()
  "Check a normal cut, acceptance, replacement and read-only copying."
  (dolist (case '(normal accepted replace read-only))
    (with-temp-buffer
      (emacsvox-test--activate-org-mode #'org-mode)
      (let* ((tree "** Red Pears\nBody\n")
             (org-subtree-clip nil) (org-subtree-clip-folded nil)
             (org-markers-to-move nil)
             (kill-ring (list "Old")) (kill-ring-yank-pointer kill-ring)
             (interprogram-cut-function nil)
             (interprogram-paste-function (lambda () (ert-fail "Read clipboard")))
             (save-interprogram-paste-before-kill nil)
             (last-command nil) (emacsvox-speak-messages t)
             (kill-read-only-ok t) (calls 0)
             (kill-transform-function
              (unless (eq case 'normal)
                (lambda (text)
                  (cl-incf calls)
                  (if (eq case 'replace) "* Plum\n" text)))))
        (insert "* First\n" tree "** Orange\n")
        (goto-char (point-min))
        (search-forward "Pears")
        (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)
        (set-buffer-modified-p nil)
        (buffer-enable-undo)
        (setq buffer-read-only (eq case 'read-only))
        (let* ((out (emacsvox-test--command-output #'org-cut-special)) (wire (car out)))
          (should (length= (cadr out) 1))
          (should-not (string-match-p "yank-object\\|Pears\\|Orange" wire))
          (should (= calls (if (eq case 'normal) 0 1)))
          (should (equal kill-ring (list (if (eq case 'replace) "* Plum\n" tree) "Old")))
          (if buffer-read-only
              (progn
                (should-not (buffer-modified-p))
                (should (string-search "mark-object" wire))
                (should-not (string-search "delete-object" wire)))
            (should (equal (buffer-string) "* First\n** Orange\n"))
            (should (string-search (format "Cut %d characters" (length tree)) wire))
            (should (string-search "delete-object" wire))
            (undo-boundary)
            (undo 1)
            (should (equal (buffer-string) (concat "* First\n" tree "** Orange\n")))
            (when (eq case 'accepted)
              (let ((interprogram-paste-function nil))
                (goto-char (point-max))
                (emacsvox-test--check-live-only
                 (emacsvox-test--command-output #'org-paste-subtree) "Pears")))))))))

(ert-deftest emacsvox-org-copy-visible-respects-the-region-and-the-filter ()
  "Stop inside folds and retain speech protection even for transformed copies."
  (dolist (style '(text-properties overlays))
    (dolist (case '(inside covered entire declined replaced))
      (with-temp-buffer
        (let ((org-fold-core-style style) (transient-mark-mode t)
              (select-enable-primary nil) (select-enable-clipboard nil)
              (interprogram-cut-function nil) (interprogram-paste-function nil)
              (kill-do-not-save-duplicates nil)
              (kill-transform-function
               (pcase case ('declined #'ignore) ('replaced (lambda (_) "Peach"))))
              (kill-ring (list "Older"))
              (emacsvox-speak-messages t) (deactivate-mark nil))
          (emacsvox-test--activate-org-mode #'org-mode)
          (insert "* Red Pears\nHidden\n** Child\nMore\n* Peach\n")
          (goto-char (point-min))
          (dolist (word '("Pears" "Peach"))
            (search-forward word)
            (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t))
          (goto-char (point-min))
          (org-fold-hide-subtree)
          (let* ((stop (line-end-position))
                 (next (symbol-function 'org-fold-next-visibility-change))
                 (calls 0) (kill-ring-yank-pointer kill-ring))
            (when (eq case 'covered) (goto-char (+ stop 2)))
            (set-mark (if (memq case '(inside covered)) (+ stop 5) (point-max)))
            (activate-mark)
            (cl-letf (((symbol-function 'org-fold-next-visibility-change)
                       (lambda (&rest args)
                         (when (> (cl-incf calls) 20) (error "Repeated fold boundary"))
                         (apply next args))))
              (let ((out (emacsvox-test--command-output #'org-copy-visible)))
                (should (eq deactivate-mark 'dont-save))
                (should (length= (cadr out) 1))
                (if (memq case '(covered declined))
                    (progn
                      (should (equal kill-ring '("Older")))
                      (should (string-search "Nothing copied" (car out)))
                      (should-not (string-search "mark-object" (car out))))
                  (should (string-search "mark-object" (car out)))
                  (should (equal (car kill-ring)
                                 (pcase case
                                   ('inside "* Red Pears")
                                   ('replaced "Peach")
                                   (_ "* Red Pears\n* Peach\n"))))
                  (with-temp-buffer
                    (let ((paste (emacsvox-test--command-output #'yank)))
                      (unless (eq case 'replaced)
                        (emacsvox-test--check-live-only paste "Pears"))
                      (unless (eq case 'inside)
                        (emacsvox-test--check-live-only paste "Peach")))))))))))))

(ert-deftest emacsvox-org-cycle-speaks-the-final-state-and-title-once ()
  "Keep the current visibility and visible title together, even after delegation."
  (dolist (messages '(nil t))
    (dolist (command '(org-cycle org-shifttab org-cycle-global org-cycle-force-archived))
      (with-temp-buffer
        (emacsvox-test--activate-org-mode #'org-mode)
        (insert "* Pears\nBody\n** Child\nMore\n*** Grandchild\nLast\n")
        (goto-char (point-min))
        (overlay-put (make-overlay 3 8) 'secret t)
        (font-lock-ensure)
        (let ((emacsvox-speak-messages messages)
              (emacsvox-aural-enabled-feature-fragments nil)
              (last-command nil)
              (org-cycle-subtree-status nil) (org-cycle-global-status nil))
          (dolist (state
                   (if (memq command '(org-shifttab org-cycle-global))
                       '("Overview" "Contents" "Show all")
                     '("Folded" "Children" "Subtree")))
            (let* ((out (emacsvox-test--command-output command))
                   (wire (car out)))
              (should (length= (cadr out) 1))
              (should (string-search state wire))
              (should-not (string-search "done" wire))
              (should (= 1 (cl-count "Pears" (emacsvox-test--org-queued-words wire)
                                     :test #'equal)))
              (emacsvox-test--check-live-only out "Pears")
              (setq last-command (if (eq command 'org-cycle-force-archived)
                                     'org-cycle command)))))))))

(ert-deftest emacsvox-org-cycle-hidden-line-and-rapid-repeats ()
  "Announce global views over hidden bodies and replace obsolete changes."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (insert "* Parent\nBody\n** Child\nMore\n*** Grandchild\nLast\n")
    (goto-char (point-min))
    (search-forward "Body")
    (let* ((emacsvox-speak-messages nil) (last-command nil)
           (org-cycle-global-status nil)
           (out (emacsvox-test--command-output #'org-shifttab)))
      (should (org-invisible-p))
      (should (string-search "Overview" (car out)))
      (should-not (string-search "Body" (car out)))
      (goto-char (point-min))
      (setq last-command 'org-shifttab org-cycle-global-status nil)
      (let ((rapid (emacsvox-test--command-output #'org-shifttab nil 3)))
        (should (eq org-cycle-global-status 'all))
        (should (length= (cadr rapid) 1))
        (should (string-search "Show all" (car rapid)))
        (should-not (string-match-p "Overview\\|Contents" (car rapid)))))))

(ert-deftest emacsvox-org-cycle-blocks-and-drawers-report-real-changes ()
  "Check Tab and direct toggles from the closing and opening lines."
  (dolist (style '(text-properties overlays))
    (dolist (step '(("end_example" "begin_example" org-cycle)
                    (":END:" ":PROPERTIES:" org-cycle)
                    ("begin_example" "begin_example" org-fold-hide-block-toggle)
                    (":PROPERTIES:" ":PROPERTIES:" org-fold-hide-drawer-toggle)))
      (with-temp-buffer
        (let ((org-fold-core-style style) (last-command nil))
          (emacsvox-test--activate-org-mode #'org-mode)
          (insert "* Parent\n:PROPERTIES:\n:Value: Pears\n:END:\n"
                  "#+begin_example\nPeach\n#+end_example\n* Next\n")
          (font-lock-ensure)
          (org-fold-show-all)
          (goto-char (point-min))
          (search-forward (car step))
          (dolist (fold '(t nil))
            (let* ((out (emacsvox-test--command-output (nth 2 step))) (wire (car out)))
              (should (length= (cadr out) 1))
              (should (eq fold (and (org-fold-folded-p (line-end-position) '(block drawer)) t)))
              (should (string-search (cadr step) wire))
              (should (string-search (if fold "Folded" "Opened") wire))
              (should (string-search (if fold "close-object" "open-object") wire))
              (should-not (string-match-p "Peach\\|Pears" (prin1-to-string out))))))))))

(ert-deftest emacsvox-org-fold-direct-commands-report-only-real-changes ()
  "Distinguish a hidden body from hidden children and a repeated command."
  (dolist (style '(overlays text-properties))
    (with-temp-buffer
      (let ((org-fold-core-style style)
            (emacsvox-aural-enabled-feature-fragments nil))
        (emacsvox-test--activate-org-mode #'org-mode)
        (insert "* Red Pears\nFirst Peach\n** Child\nBody\n*** Deep\nLast\n* Next\n")
        (goto-char (point-min))
        (overlay-put (make-overlay 7 12) 'secret t)
        (font-lock-ensure)
        (org-fold-show-all)
        (search-forward "First")
        (dolist (step '((org-fold-hide-entry "Body hidden" close-object t nil)
                        (org-fold-show-entry "Body shown" open-object nil nil)
                        (org-fold-hide-subtree "Folded" close-object t t)
                        (org-fold-show-children "Children" open-object t nil)
                        (org-fold-show-branches "Branches" open-object t nil)
                        (org-fold-show-subtree "Opened" open-object nil nil)))
          (ert-info ((format "%s %s" style step))
            (dolist (repeat '(nil t))
              (let* ((out (emacsvox-test--command-output (car step))) (wire (car out)))
                (should (length= (cadr out) 1))
                (should (eq (and (org-fold-folded-p (point) 'outline) t) (nth 3 step)))
                (should (eq (save-excursion
                              (search-forward "Child")
                              (and (org-fold-folded-p (match-beginning 0) 'outline) t))
                            (nth 4 step)))
                (emacsvox-test--check-live-only out "Pears")
                (should-not (string-search "Peach" wire))
                (if repeat
                    (should-not (string-match-p "open-object\\|close-object" wire))
                  (should (string-search (nth 1 step) wire))
                  (should (string-search (symbol-name (nth 2 step)) wire)))))))
        (org-fold-hide-entry)
        (dotimes (n 2)
          (let ((wire (car (emacsvox-test--command-output #'org-fold-show-all))))
            (should (string-search "Showing all" wire))
            (should (eq (zerop n) (and (string-search "open-object" wire) t)))))))))

(ert-deftest emacsvox-org-fold-contents-uses-the-requested-depth ()
  "Check the actual depth of direct requests, including the implicit one."
  (dolist (command '(org-content org-cycle-content))
    (with-temp-buffer
      (emacsvox-test--activate-org-mode #'org-mode)
      (insert "* Parent\nBody\n** Child\nMore\n*** Deep\nLast\n")
      (goto-char (point-min))
      (search-forward "Chi")
      (dolist (level '(nil 2 0))
        (let* ((out (emacsvox-test--command-output command level)) (wire (car out)))
          (should (length= (cadr out) 1))
          (should (eq (null level) (and (org-fold-folded-p (point) 'outline) t)))
          (should (string-search (pcase level
                                   ('nil "to level 1") (2 "to level 2")
                                   (0 "table of contents"))
                                 wire)))))))

(ert-deftest emacsvox-org-fold-compact-view-reads-the-visible-title ()
  "Read the current parent or depth when the compact view hides point."
  (dolist (style '(text-properties overlays))
    (with-temp-buffer
      (let ((org-fold-core-style style))
        (emacsvox-test--activate-org-mode #'org-mode)
        (insert "Preface\n* Main\n** Red Pears\nFirst Peach\n*** Child\nMore\n")
        (goto-char (point-min))
        (search-forward "Pears")
        (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)
        (font-lock-ensure)
        (search-forward "First")
        (let* ((out (emacsvox-test--command-output #'org-ctrl-c-tab)) (wire (car out)))
          (should (org-fold-folded-p (point) 'outline))
          (should (string-search "Children" wire))
          (should-not (string-search "Peach" wire))
          (emacsvox-test--check-live-only out "Pears"))
        (dotimes (n 2)
          (let* ((out (emacsvox-test--command-output #'org-fold-reveal)) (wire (car out)))
            (should (string-search "Peach" wire))
            (should (eq (zerop n) (and (string-search "button" wire) t)))))
        (org-back-to-heading)
        (should (string-search "to level 2"
                               (car (emacsvox-test--command-output #'org-fold-hide-sublevels))))
        (goto-char (point-min))
        (should (string-search "to level 1"
                               (car (emacsvox-test--command-output #'org-ctrl-c-tab))))))))

(ert-deftest emacsvox-org-fold-bulk-commands-require-a-new-fold ()
  "Announce successful bulk folding once without reading folded material."
  (dolist (style '(overlays text-properties))
    (with-temp-buffer
      (let ((org-fold-core-style style))
        (emacsvox-test--activate-org-mode #'org-mode)
        (insert "* Heading\n:PROPERTIES:\n:Value: Pears\n:END:\n"
                "#+begin_example\nPeach\n#+end_example\n")
        (goto-char (point-min))
        (font-lock-ensure)
        (org-fold-show-all)
        (dolist (step '((org-fold-hide-block-all "Blocks folded")
                        (org-fold-hide-drawer-all "Drawers folded")))
          (let* ((out (emacsvox-test--command-output (car step))) (wire (car out)))
            (should (string-search (cadr step) wire))
            (should (string-search "close-object" wire))
            (should-not (string-match-p "Pears\\|Peach" (prin1-to-string out)))
            (should-not (cadr (emacsvox-test--command-output (car step))))))))))

(ert-deftest emacsvox-org-sparse-counts-without-repeating-the-source-or-query ()
  "Read the current search count, ignoring previous or disabled highlights."
  (require 'org-agenda)
  (dolist (highlight '(t nil))
    (with-temp-buffer
      (emacsvox-test--activate-org-mode #'org-mode)
      (insert "* Start\nUnrelated Peach\n** TODO Red Pears :work:\nMore Pears\n"
              "** Other :work:\n* End\n")
      (goto-char (point-min))
      (search-forward "Peach")
      (let ((org-highlight-sparse-tree-matches highlight)
            (org-agenda-files nil) (org-occur-hook nil) (start (point))
            (emacsvox-speak-messages nil))
        (dolist (step '(((org-occur "Pears") "2 matches")
                        ((org-occur "Missing" t) "0 matches")
                        ((org-occur "TODO" t) "1 match")
                        ((org-match-sparse-tree nil "work") "2 matches")
                        ((org-tags-sparse-tree nil "none") "0 matches")
                        ((org-show-todo-tree nil) "1 TODO entry")))
          (ert-info ((format "%s %S" highlight step))
            (let* ((out (emacsvox-test--command-output
                         (lambda () (interactive)
                           (apply #'funcall-interactively (car step)))))
                   (wire (car out)))
              (should (length= (cadr out) 1))
              (should (= start (point)))
              (should (string-search (cadr step) wire))
              (should-not
               (cl-intersection '("Pears" "Peach" "Missing" "work")
                                (emacsvox-test--org-queued-words wire) :test #'equal))
              (when (string-prefix-p "0 " (cadr step))
                (should-not (string-search "large-movement" wire))))))
        (should-not (cadr (emacsvox-test--command-output
                           (lambda () (interactive) (org-occur "Pears")))))
        (let* ((queries '("Pears" "TODO" "Missing"))
               (out (emacsvox-test--command-output
                     (lambda () (interactive)
                       (funcall-interactively #'org-occur (pop queries))) nil 3)))
          (should (length= (cadr out) 1))
          (should (string-search "0 matches" (car out)))
          (should-not (string-match-p "[12] match" (car out))))))))

(ert-deftest emacsvox-org-sparse-menu-announces-each-count-once ()
  "Let the outer menu report one result after prompting and delegation."
  (skip-unless (display-graphic-p))
  (require 'org-agenda)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (emacsvox-test--activate-org-mode #'org-mode)
      (insert "* Start\nUnrelated Peach\n** TODO Red Pears :work:\n"
              "DEADLINE: <2000-01-01 Sat>\nMore Pears\n** Other :work:\n* End\n")
      (goto-char (point-min))
      (search-forward "Peach")
      (let ((org-agenda-files nil) (org-occur-hook nil) (org-ts-type nil)
            (org-highlight-sparse-tree-matches nil) (inhibit-message nil))
        (dolist (step '(("rPears" "2 matches") ("rMissing" "0 matches")
                        ("mwork" "2 matches") ("t" "1 TODO entry") ("d" "1 deadline")))
          (ert-info ((format "%S" step))
            (let* ((emacsvox-speak-messages t)
                   (unread-command-events (append (car step) '(13)))
                   (out (emacsvox-test--command-output #'org-sparse-tree))
                   (wire (car out)))
              (should (string-search (cadr step) wire))
              (should-not (string-search (cadr step) wire
                                         (1+ (string-search (cadr step) wire))))
              (should-not (string-search "Peach" wire))
              (should-not (string-search "match(es)" wire)))))))))

(ert-deftest emacsvox-org-link-motion-identifies-the-link-and-boundary ()
  "Read one label per move across the same line, a miss and a wrap."
  (dolist (fontified '(nil t))
    (with-temp-buffer
      (emacsvox-test--activate-org-mode #'org-mode)
      (insert "* Main\nSee [[https://example.invalid/Mute][Red Pears]] and [[*Main][Orange]].\n")
      (let ((org-link-descriptive t) (org-link--search-failed nil)
            (last-command nil) (emacsvox-speak-messages t) (inhibit-message nil))
        (goto-char (point-min))
        (search-forward "Pears")
        (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)
        (goto-char (point-min))
        (when fontified (font-lock-ensure) (org-fold-hide-subtree))
        (dolist (step '((org-next-link "Pears" "Orange")
                        (org-next-link "Orange" "Pears")
                        (org-next-link nil "Orange")
                        (org-next-link "Pears" "Orange" "Wrapped to beginning")
                        (org-previous-link nil "Pears")
                        (org-previous-link "Orange" "Pears" "Wrapped to end")
                        (org-previous-link "Pears" "Orange")))
          (ert-info ((format "%S %S" fontified step))
            (let* ((from (point))
                   (out (emacsvox-test--command-output (car step))) (wire (car out)))
              (should (length= (cadr out) 1))
              (should-not (string-search "Mute" (prin1-to-string out)))
              (should-not (string-search (nth 2 step) wire))
              (if (nth 1 step)
                  (progn
                    (should (string-search (nth 1 step) wire))
                    (should (string-search "large-movement" wire))
                    (when (equal "Pears" (nth 1 step))
                      (emacsvox-test--check-live-only out "Pears")))
                (should (= from (point)))
                (should (string-search "No further link" wire))
                (should-not (string-search "large-movement" wire)))
              (when (nth 3 step) (should (string-search (nth 3 step) wire)))
              (setq last-command (car step)))))))))

(ert-deftest emacsvox-org-link-motion-respects-multiline-and-literal-links ()
  "Read both label lines, following Org's choice of literal or descriptive display."
  (dolist (descriptive '(t nil))
    (with-temp-buffer
      (emacsvox-test--activate-org-mode #'org-mode)
      (setq-local org-link-descriptive descriptive)
      (insert "Start [[https://example.invalid/target][First\nLast]] finish\n")
      (goto-char (point-min))
      (font-lock-ensure)
      (let ((org-link--search-failed nil) (last-command nil))
        (dotimes (n 3)
          (let ((wire (car (emacsvox-test--command-output #'org-next-link))))
            (if (= n 1)
                (should (string-search "No further link" wire))
              (should (string-search "First" wire))
              (should (string-search "Last" wire))
              (should-not (string-search "finish" wire))
              (should (eq descriptive (not (string-search "target" wire))))
              (when (= n 2) (should (string-search "Wrapped" wire)))))
          (setq last-command 'org-next-link))))))

(ert-deftest emacsvox-org-mark-ring-returns-to-the-selected-link ()
  "Open each of two links on a line and return to that label only."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (emacsvox-test--activate-org-mode #'org-mode)
      (insert "* First\n** Second\nSee [[*First][Red Pears]] or [[*Second][Orange]].\n")
      (goto-char (point-min))
      (search-forward "Pears")
      (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)
      (goto-char (point-min))
      (font-lock-ensure)
      (let ((org-mark-ring-length 4) (org-mark-ring-last-goto nil)
            (org-mark-ring (cl-loop repeat 4 collect (make-marker)))
            (org-link--search-failed nil) (last-command nil)
            (inhibit-message nil) (emacsvox-speak-messages t))
        (setcdr (last org-mark-ring) org-mark-ring)
        (let ((out (emacsvox-test--command-output #'org-mark-ring-push)))
          (should (length= (cadr out) 1))
          (should (string-search "Position saved" (car out)))
          (should-not (string-search "large-movement" (car out))))
        (dolist (step '(("First" "Pears" "Orange") ("Second" "Orange" "Pears")))
          (org-next-link)
          (let ((origin (point)))
            (should (string-search (car step)
                                   (car (emacsvox-test--command-output #'org-open-at-point))))
            (let* ((out (emacsvox-test--command-output #'org-mark-ring-goto)) (wire (car out)))
              (should (= origin (point)))
              (should (length= (cadr out) 1))
              (should (string-search (nth 1 step) wire))
              (should-not (string-search (nth 2 step) wire))
              (when (equal "Pears" (nth 1 step))
                (emacsvox-test--check-live-only out "Pears")))))))))

(ert-deftest emacsvox-org-mark-ring-uses-the-prefix-and-keeps-the-window-on-error ()
  "Start at the requested mark, visit the next, then hit an unused slot."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (emacsvox-test--activate-org-mode #'org-mode)
      (insert "* One\n* Two\n* Three\n* End\n")
      (let ((source (current-buffer)) (org-mark-ring-length 4)
            (org-mark-ring (cl-loop repeat 4 collect (make-marker)))
            (org-mark-ring-last-goto nil) (last-command nil))
        (setcdr (last org-mark-ring) org-mark-ring)
        (should-error (emacsvox-test--command-output #'org-mark-ring-goto))
        (should (eq source (window-buffer)))
        (should (eobp))
        (goto-char (point-min))
        (dotimes (_ 3) (org-mark-ring-push) (forward-line))
        (let ((head org-mark-ring))
          (dolist (step '((2 "Two") (1 "One")))
            (let ((out (emacsvox-test--command-output #'org-mark-ring-goto (car step))))
              (should (looking-at (concat "\\* " (cadr step))))
              (should (string-search (cadr step) (car out)))
              (should (eq head org-mark-ring))
              (setq last-command 'org-mark-ring-goto)))
          (should-error (emacsvox-test--command-output #'org-mark-ring-goto))
          (should (eq source (window-buffer)))
          (should (bobp))
          (emacsvox-test--command-output #'org-mark-ring-goto)
          (should (looking-at "\\* Three")))))))

(ert-deftest emacsvox-org-mark-ring-respects-the-narrowed-destination ()
  "Stay in place when a saved mark is on either side of the visible section."
  (save-window-excursion
    (with-temp-buffer
      (emacsvox-test--activate-org-mode #'org-mode)
      (insert "* Pears\n* Middle\nBody\n* Last\n")
      (let ((target (current-buffer))
            (before (copy-marker (point-min))) (after (copy-marker (point-max))))
        (goto-char (point-min))
        (forward-line)
        (org-narrow-to-subtree)
        (forward-line)
        (let ((start (point-min)) (end (point-max)) (pos (point)))
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (emacsvox-test--activate-org-mode #'org-mode)
            (insert "* Origin\n")
            (let ((origin (current-buffer)) (here (point)) (window (selected-window))
                  (org-mark-ring (list before after))
                  (org-mark-ring-last-goto nil) (last-command nil))
              (dotimes (_ 2)
                (let ((out (emacsvox-test--org-warning #'org-mark-ring-goto)))
                  (should (length= (cadr out) 1))
                  (should (string-search "warn-user" (car out)))
                  (should (string-search "outside the narrowed section" (car out)))
                  (should-not (string-search "large-movement" (car out)))
                  (should (eq window (selected-window)))
                  (should (eq origin (window-buffer)))
                  (should (eq origin (current-buffer)))
                  (should (= here (point)))
                  (with-current-buffer target
                    (should (= start (point-min)))
                    (should (= end (point-max)))
                    (should (= pos (point))))
                  (setq last-command 'org-mark-ring-goto)))
              (should (eq after (car org-mark-ring-last-goto)))
              (with-current-buffer target (widen))
              (setq last-command nil)
              (let ((out (emacsvox-test--command-output #'org-mark-ring-goto)))
                (should (eq target (window-buffer)))
                (should (= before (point)))
                (should (string-search "Pears" (car out)))))))))))

(ert-deftest emacsvox-org-link-display-announces-only-the-new-mode ()
  "Confirm both display settings without repeating the label or target."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (setq-local org-link-descriptive t)
    (insert "[[https://example.invalid/Mute][Pears]]")
    (goto-char (point-min))
    (font-lock-ensure)
    (dolist (mode '("Literal links" "Descriptive links"))
      (let* ((out (emacsvox-test--command-output #'org-toggle-link-display)) (wire (car out)))
        (should (eq org-link-descriptive (equal mode "Descriptive links")))
        (should (length= (cadr out) 1))
        (should (string-search mode wire))
        (should (string-search "button" wire))
        (should-not (string-match-p "Mute\\|Pears" (prin1-to-string out)))))))

(ert-deftest emacsvox-org-occur-jumps-count-distinct-accessible-starts ()
  "Restart at point-min, visit adjacent hits and honour narrowing."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (emacsvox-test--activate-org-mode #'org-mode)
      (insert "PearsPears\n* Parent\nRed Pears\n* Last\n")
      (goto-char (point-min))
      (let ((next-error-last-buffer nil) (next-error-verbose t)
            (org-occur-hook nil) (org-highlight-sparse-tree-matches t)
            (emacsvox-speak-messages t) (inhibit-message nil))
        (should (= 3 (org-occur "Pears")))
        (goto-char (point-max))
        (dolist (step '((first-error nil 1) (next-error nil 6)
                        (next-error 0 6) (previous-error nil 1)
                        (first-error 2 6) (next-error (4) 1)))
          (ert-info ((format "%S" step))
            (let ((out (emacsvox-test--command-output (car step) (nth 1 step))))
              (should (= (nth 2 step) (point)))
              (should (length= (cadr out) 1))
              (should (string-search "Pears" (car out)))
              (should-not (string-search "locus from" (car out))))))
        (narrow-to-region 6 (point-max))
        (emacsvox-test--command-output #'first-error)
        (should (= 6 (point)))
        (should-error (emacsvox-test--command-output #'previous-error) :type 'user-error)
        (should (= 6 (point)))
        (should-error (emacsvox-test--command-output #'first-error 3) :type 'user-error)
        (should (= 6 (point)))))))

(ert-deftest emacsvox-org-occur-preview-finds-the-hidden-source-window ()
  "A preview stays in the caller, while a jump selects the revealed Org line."
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (let ((source (current-buffer)) (next-error-last-buffer nil)
            (next-error-verbose t) (org-occur-hook nil)
            (org-highlight-sparse-tree-matches t))
        (switch-to-buffer source)
        (emacsvox-test--activate-org-mode #'org-mode)
        (insert "* First\nRed Pears\n** Second\nMore Pears\n* Last\n")
        (goto-char (point-min))
        (while (search-forward "Pears" nil t)
          (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t))
        (goto-char (point-min))
        (org-occur "Pears")
        (org-fold-hide-subtree)
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (insert "Unrelated")
          (let ((home (selected-window)) (emacsvox-speak-messages t) (inhibit-message nil))
            (dolist (command '(next-error-no-select next-error))
              (let* ((preview (eq command 'next-error-no-select))
                     (out (emacsvox-test--command-output command)) (wire (car out)))
                (should (length= (cadr out) 1))
                (should (get-buffer-window source))
                (should (eq preview (eq (selected-window) home)))
                (should (eq (window-buffer) (if preview (current-buffer) source)))
                (should-not (with-current-buffer source (org-invisible-p)))
                (should (string-search (if preview "Red" "More") wire))
                (should (string-search (if preview "select-object" "large-movement") wire))
                (should-not (string-match-p "Unrelated\\|locus from" wire))
                (emacsvox-test--check-live-only out "Pears")))))))))

(ert-deftest emacsvox-org-occur-protects-pasted-queries-on-jumps-and-previews ()
  "Exercise both Org regexp prompts with public and protected input."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (dolist (command '(org-occur org-sparse-tree))
      (dolist (kind '(word pattern public))
        (ert-info ((format "%s %s" command kind))
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (emacsvox-test--activate-org-mode #'org-mode)
            (insert "* First\nRed Pears and Peach\n** Second\nRed Pears here\n")
            (goto-char (point-min))
            (let* ((kill-ring
                    (list (concat "Red " (pcase kind
                                           ('word (propertize "Pears" 'secret t))
                                           ('pattern (propertize "P.a.s" 'secret t))
                                           ('public (propertize "Pears" 'face 'bold))))))
                   (kill-ring-yank-pointer kill-ring)
                   (interprogram-cut-function nil) (interprogram-paste-function nil)
                   (minibuffer-history nil) (org-occur-hook nil)
                   (org-highlight-sparse-tree-matches t) (next-error-last-buffer nil)
                   (emacsvox-speak-messages t) (inhibit-message nil)
                   (unread-command-events
                    (append (and (eq command 'org-sparse-tree) (list ?r))
                            (listify-key-sequence (kbd "C-y RET"))))
                   (search (emacsvox-test--command-output command)))
              (should (string-search "2 matches" (car search)))
              (if (eq kind 'public)
                  (should-not (text-properties-at 4 (car minibuffer-history)))
                (should (emacsvox-search--masked-p (car minibuffer-history)))
                (should (emacsvox-search--masked-p (caar org-occur-parameters))))
              (dolist (move '(next-error next-error-no-select))
                (let ((out (emacsvox-test--command-output move)))
                  (should (length= (cadr out) 1))
                  (if (eq kind 'public)
                      (should (string-search "Pears" (nth 2 out)))
                    (emacsvox-test--check-live-only out "Pears"))
                  (when (and (eq kind 'word) (eq move 'next-error))
                    (should (string-search "Peach" (nth 2 out))))))
              (should-not (text-property-not-all (point-min) (point-max) 'secret nil)))))))))

(ert-deftest emacsvox-org-occur-protection-follows-only-the-matching-lines ()
  "Keep a protected older query without masking a separate public result."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (emacsvox-test--activate-org-mode #'org-mode)
      (insert "* First\nRed Pears and Red Pears\n* Last\nOrange\n")
      (goto-char (point-min))
      (let ((org-occur-hook nil) (org-highlight-sparse-tree-matches t)
            (next-error-last-buffer nil))
        (org-occur (concat "Red " (propertize "Pears" 'secret t)))
        (org-occur "Orange" t)
        (dotimes (_ 2)
          (emacsvox-test--check-live-only
           (emacsvox-test--command-output #'next-error) "Pears"))
        (let ((out (emacsvox-test--command-output #'next-error)))
          (should (string-search "Orange" (nth 2 out))))
        (org-occur "Pears")
        (should (string-search "Pears" (nth 2 (emacsvox-test--command-output #'first-error))))))))

(ert-deftest emacsvox-org-link-to-another-org-file-reads-the-destination ()
  "Visit a marked Org heading in either window, then return to the label."
  (dolist (open '(find-file find-file-other-window))
    (emacsvox-test--org-with-tasks
     nil
     (lambda (destination)
       (let ((file (buffer-file-name destination))
             (org-link-frame-setup (cons (cons 'file open) org-link-frame-setup))
             (org-mark-ring-length 2) (last-command nil))
         (save-excursion
           (search-forward "Pears")
           (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t))
         (with-temp-buffer
           (switch-to-buffer (current-buffer))
           (emacsvox-test--activate-org-mode #'org-mode)
           (insert (format "See [[file:%s::*Red Pears][Red fruit]] today." file))
           (goto-char (point-min))
           (search-forward "Red fruit")
           (let* ((source (current-buffer))
                  (out (emacsvox-test--command-output #'org-open-at-point))
                  (wire (car out)))
             (should (eq (window-buffer) destination))
             (should (length= (cadr out) 1))
             (should (string-search "open-object" wire))
             (should-not (string-search "Apples" wire))
             (emacsvox-test--check-live-only out "Pears")
             (let ((back (emacsvox-test--command-output #'org-mark-ring-goto)))
               (should (eq (window-buffer) source))
               (should (string-search "Red fruit" (car back)))
               (should-not (string-search file (car back))))))))
     "* Apples\n** Red Pears\nBody\n")))

(ert-deftest emacsvox-org-checkbox-reset-counts-only-the-current-tree ()
  "Check real resets from a heading and a folded body, then repeat."
  (dolist (origin '(heading body folded))
    (with-temp-buffer
      (emacsvox-test--activate-org-mode #'org-mode)
      (insert "* First [0/0]\n- [X] Pears\n- [ ] Other\n- [-] Yellow\n"
              "#+begin_example\n- [X] Example\n#+end_example\n"
              "** Child [1/1]\n- [X] Nested\n* Next\n- [X] Leave\n")
      (goto-char (point-min))
      (when (eq origin 'folded) (org-fold-hide-subtree))
      (unless (eq origin 'heading) (search-forward "Pears"))
      (dotimes (n 2)
        (let* ((out (emacsvox-test--command-output #'org-reset-checkbox-state-subtree))
               (wire (car out)))
          (should (length= (cadr out) 1))
          (should-not (string-match-p "Pears\\|Nested" (prin1-to-string out)))
          (if (zerop n)
              (progn
                (should (string-search "3 unchecked" wire))
                (should (string-search "1 unchanged" wire))
                (should (string-search "button" wire)))
            (should (string-search "4 unchanged" wire))
            (should-not (string-search "button" wire)))
          (should (string-search "[ ] Nested" (buffer-string)))
          (should (string-search "[X] Example" (buffer-string)))
          (should (string-suffix-p "- [X] Leave\n" (buffer-string))))))))

(ert-deftest emacsvox-org-checkbox-reports-blocked-commands-once ()
  "Retain the reason for a blocked item or ordered selection without a change cue."
  (dolist (messages '(nil t))
    (dolist (group '(nil t))
      (with-temp-buffer
        (emacsvox-test--activate-org-mode #'org-mode)
        (insert (if group
                    (concat "* Plan\n:PROPERTIES:\n:ORDERED: t\n:END:\n"
                            "- [ ] First\n- [ ] Red Pears\n- [ ] Last\n")
                  "* Plan\n- [-] Red Pears\n  - [X] First\n  - [ ] Second\n"))
        (goto-char (point-min))
        (search-forward "Pears")
        (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)
        (beginning-of-line)
        (let ((start (buffer-string)) (emacsvox-speak-messages messages)
              (transient-mark-mode t) (inhibit-message nil))
          (when group
            (set-mark (line-beginning-position 2))
            (activate-mark))
          (let* ((command (if group #'org-toggle-checkbox #'org-ctrl-c-ctrl-c))
                 (out (emacsvox-test--command-output command)) (wire (car out)))
            (should (equal start (buffer-string)))
            (should (length= (cadr out) 1))
            (should-not (string-search "button" wire))
            (if group
                (progn
                  (should (string-search "unchecked box at line 5" wire))
                  (should (string-search "2 unchanged" wire)))
              (should (string-search "Cannot update this checkbox" wire))
              (should (string-search "Partial" wire))
              (emacsvox-test--check-live-only out "Pears"))))))))

(ert-deftest emacsvox-org-checkbox-folded-item-announces-the-state-only ()
  "Keep the item hidden without losing the result of a direct toggle."
  (dolist (style '(overlays text-properties))
    (with-temp-buffer
      (let ((org-fold-core-style style))
        (emacsvox-test--activate-org-mode #'org-mode)
        (insert "* Parent\n- [ ] Pears\n* Other\n")
        (goto-char (point-min))
        (org-fold-hide-subtree)
        (search-forward "Pea")
        (dolist (state '("Checked" "Unchecked"))
          (let* ((out (emacsvox-test--command-output #'org-toggle-checkbox))
                 (wire (car out)))
            (should (org-fold-folded-p (point) 'outline))
            (should (length= (cadr out) 1))
            (should (string-search state wire))
            (should (string-search "button" wire))
            (should-not (string-search "Pears" (prin1-to-string out)))))))))

(ert-deftest emacsvox-org-timestamp-protection-follows-the-edited-date ()
  "Only the edited date inherits speech protection, even after a second edit."
  (dolist (case '(overlay property concealed muted))
    (with-temp-buffer
      (emacsvox-test--activate-org-mode #'org-mode)
      (setq-local voice-lock-mode t)
      (insert "* Meeting\n<2027-01-02 Sat 09:30> to <2027-01-03 Sun>\n")
      (goto-char (point-min))
      (search-forward "09")
      (let* ((start (match-beginning 0)) (end (point))
             (overlay (make-overlay start end)))
        (pcase case
          ('overlay (overlay-put overlay 'secret t))
          ('property (put-text-property start end 'secret t))
          ('concealed (put-text-property start end 'emacsvox-aural--password-source 'concealed-text))
          ('muted (overlay-put overlay 'personality 'inaudible)))
        (goto-char start)
        (dolist (hour '("10:30" "11:30"))
          (let ((out (emacsvox-test--command-output #'org-timestamp-up)))
            (should (looking-at hour))
            (should (length= (cadr out) 1))
            (pcase case
              ('muted (should-not (string-search hour (car out))))
              ('concealed (should-not (string-search hour (prin1-to-string out))))
              (_ (emacsvox-test--check-live-only out hour))))
          ;; Org discards the old overlay range when it replaces the timestamp.
          (when (eq case 'muted) (move-overlay overlay (point) (+ 2 (point)))))
        (search-forward " to ")
        (should-not (emacsvox-aural--word-protection (point) (line-end-position)))))))

(ert-deftest emacsvox-org-repeating-schedule-stays-muted-beside-deadline ()
  "Keep the schedule silent after rescheduling and completing the task twice."
  (dolist (agenda '(nil t))
    (emacsvox-test--org-with-tasks
     agenda
     (lambda (source)
       (let ((org-use-fast-todo-selection nil) (org-log-repeat nil)
             (org-log-done nil) (org-log-reschedule nil) (org-time-was-given nil)
             (voice-lock-mode t) (emacsvox-speak-messages t))
         (with-current-buffer source
           (save-excursion
             (goto-char (point-min))
             (search-forward "2027-01-03")
             (overlay-put (make-overlay (match-beginning 0) (point)) 'personality 'inaudible)))
         (cl-letf (((symbol-function 'org-read-date)
                    (lambda (&rest _) (encode-time 0 0 0 4 1 2027))))
           (let ((out (emacsvox-test--command-output
                       (if agenda #'org-agenda-schedule #'org-schedule))))
             (should-not (string-search "2027-01-04" (car out)))))
         (dolist (dates '(("2027-01-11" "2027-01-13") ("2027-01-18" "2027-01-20")))
           (let ((out (emacsvox-test--command-output
                       (if agenda #'org-agenda-todo #'org-todo) 2)))
             (with-current-buffer source
               (save-excursion
                 (goto-char (point-min))
                 (should (search-forward (car dates) nil t))))
             (should-not (string-search (car dates) (car out)))
             (should (string-search (cadr dates) (car out)))))))
     "* TODO Apples\nSCHEDULED: <2027-01-03 Sun +1w> DEADLINE: <2027-01-06 Wed +1w>\n")))

(ert-deftest emacsvox-org-todo-keeps-repeat-dates-out-of-records ()
  "Keep a repeating task's new date private in Org and Agenda."
  (dolist (agenda '(nil t))
    (emacsvox-test--org-with-tasks
     agenda
     (lambda (source)
       (let ((org-use-fast-todo-selection nil) (org-log-repeat nil)
             (org-log-done nil) (emacsvox-speak-messages t))
         (with-current-buffer source
           (save-excursion
             (goto-char (point-min))
             (search-forward "2027-01-02")
             (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)))
         (dolist (next '("2027-01-09" "2027-01-16"))
           (let ((out (emacsvox-test--command-output
                       (if agenda #'org-agenda-todo #'org-todo) 2)))
             (should (length= (cadr out) 1))
             (emacsvox-test--check-live-only out next)
             (with-current-buffer source
               (save-excursion
                 (goto-char (point-min))
                 (should (search-forward next nil t))))))))
     "* TODO Apples\nSCHEDULED: <2027-01-02 Sat +1w>\n")))

(ert-deftest emacsvox-org-timestamp-actions-read-only-the-edited-value ()
  "Do not repeat Shift feedback or read the previous date on bracket changes."
  (dolist (emacsvox-speak-messages '(nil t))
    (with-temp-buffer
      (emacsvox-test--activate-org-mode #'org-mode)
      (insert "* Plan\n<2027-01-02 Sat 09:30>--<2027-01-21 Thu>\n")
      (goto-char (point-min))
      (search-forward "<")
      (backward-char)
      (let ((org-last-changed-timestamp "<1999-01-02 Sat>")
            (org-edit-timestamp-down-means-later nil)
            (org-support-shift-select nil))
        (dolist (command '(org-shiftup org-toggle-timestamp-type))
          (let ((out (emacsvox-test--command-output command)))
            (should (length= (cadr out) 1))
            (should (equal (emacsvox-test--org-queued-words (car out))
                           (list "Timestamp" "is" "now" (if (eq (char-after) ?<) "active" "inactive"))))
            (should-not (string-search "1999-01-02" (prin1-to-string out)))))
        (search-forward "09")
        (backward-char)
        (dolist (step '((org-shiftup nil "10:30") (org-shiftdown nil "09:30")
                        (org-shiftright nil "2027-01-03") (org-shiftleft nil "2027-01-02")
                        (org-timestamp-down 0 "09:30") (org-timestamp-up-day 0 "2027-01-02")))
          (let* ((out (emacsvox-test--command-output (car step) (cadr step)))
                 (wire (car out)))
            (should (length= (cadr out) 1))
            (should (string-search (nth 2 step) wire))
            (should-not (string-search "2027-01-21" wire))
            (should (eq (not (string-search "/select-object." wire)) (eq (cadr step) 0)))))
        (goto-char (point-max))
        (should-not (cadr (emacsvox-test--command-output #'org-toggle-timestamp-type)))))))

(ert-deftest emacsvox-org-timestamp-day-away-from-a-date-reports-the-task ()
  "On a heading the day command can change its state without editing a date."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (insert "* Work\n")
    (goto-char 1)
    (let* ((org-use-fast-todo-selection nil)
           (out (emacsvox-test--command-output #'org-timestamp-up-day)))
      (should (equal (org-get-todo-state) "TODO"))
      (should (length= (cadr out) 1))
      (should (eq (plist-get (emacsvox-aural-concrete-plan-facts (caadr out)) :org-action)
                  'todo-changed))
      (should-not (string-search "/select-object." (car out))))))

(ert-deftest emacsvox-org-priority-from-body-and-shift-arrows ()
  "Confirm the priority and protected title, wherever the command started."
  (dolist (emacsvox-speak-messages '(nil t))
    (with-temp-buffer
      (emacsvox-test--activate-org-mode #'org-mode)
      (insert "* TODO Red Pears :shop:\nBody\n")
      (goto-char (point-min))
      (search-forward "Pears")
      (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)
      (let ((org-priority-start-cycle-with-default t)
            (org-support-shift-select nil) (last-command nil))
        (dolist (step '((org-priority-down nil "B") (org-priority ?B "B")
                        (org-priority-up nil "A") (org-shiftup nil "removed")
                        (org-shiftdown nil "B")))
          (goto-char 1)
          (if (memq (car step) '(org-shiftup org-shiftdown))
              (org-fold-hide-subtree)
            (forward-line))
          (let* ((out (emacsvox-test--command-output (car step) (cadr step)))
                 (wire (car out)) (expected (nth 2 step)))
            (should (length= (cadr out) 1))
            (should (equal (emacsvox-test--org-queued-words wire)
                           (list "Priority" expected "Red" "Pears")))
            (emacsvox-test--check-live-only out "Pears")
            (should (eq (not (string-search "/button." wire)) (eq (car step) 'org-priority)))
            (save-excursion
              (goto-char 1)
              (should (equal (if (looking-at org-priority-regexp) (match-string 2) "removed")
                             expected)))))))))

(ert-deftest emacsvox-org-planning-protects-the-replacement-date ()
  "Read the dated task from its body or agenda, keeping repeat and privacy."
  (dolist (agenda '(nil t))
    (dolist (schedule '(nil t))
      (let ((command (if agenda
                         (if schedule #'org-agenda-schedule #'org-agenda-deadline)
                       (if schedule #'org-schedule #'org-deadline)))
            (keyword (if schedule "SCHEDULED" "DEADLINE")))
        (emacsvox-test--org-with-tasks
         agenda
         (lambda (source)
           (let ((org-log-reschedule nil) (org-log-redeadline nil)
                 (emacsvox-speak-messages t) (org-time-was-given nil))
             (with-current-buffer source
               (goto-char 1)
               (search-forward "Apples")
               (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)
               (search-forward "2027-01-02")
               (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)
               (search-forward "body"))
             (cl-letf (((symbol-function 'org-read-date)
                        (lambda (&rest _) (encode-time 0 0 0 8 1 2027))))
               (dolist (action '(set repeat remove missing))
                 (let* ((remove (memq action '(remove missing)))
                        (out (emacsvox-test--command-output command (and remove '(4))))
                        (words (emacsvox-test--org-queued-words (car out))))
                   (should (length= (cadr out) 1))
                   (emacsvox-test--check-live-only out "Apples")
                   (should-not (member "body" words))
                   (should (eq (not (string-search "/button." (car out)))
                               (not (memq action '(set remove)))))
                   (with-current-buffer source
                     (should (equal (org-entry-get nil keyword)
                                    (unless remove "<2027-01-08 Fri +1w>"))))
                   (cond
                    ((eq action 'missing) (should-not (member "removed" words)))
                    (remove (should (equal words (list (if schedule "Schedule" "Deadline")
                                                       "removed" "Apples"))))
                    (t
                     (emacsvox-test--check-live-only out "2027-01-08")
                     (should (equal (car words) (if schedule "Scheduled" "Deadline")))
                     (should (string-search "1w" (car out))))))))))
         (concat "* TODO Apples\n" keyword ": <2027-01-02 Sat +1w>\nbody\n"))))))

(ert-deftest emacsvox-org-agenda-block-jumps-and-limits ()
  "Read the target header alone and respect both ends of a real block agenda."
  (let ((org-agenda-custom-commands
         '(("x" "Two views"
            ((todo "TODO" ((org-agenda-overriding-header "Buy fruit")))
             (todo "DONE" ((org-agenda-overriding-header "Finished Pears"))))))))
    (emacsvox-test--org-with-tasks
     nil
     (lambda (_source)
       (org-agenda nil "x")
       (goto-char (point-min))
       (search-forward "Pears")
       (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)
       (dolist (emacsvox-speak-messages '(nil t))
         (goto-char (point-min))
         (dolist (step '((org-agenda-backward-block "Already at the first block")
                         (org-agenda-forward-block "Finished Pears" move)
                         (org-agenda-forward-block "No further block")
                         (org-agenda-forward-block "Already at the last block")
                         (org-agenda-backward-block "Finished Pears" move)
                         (org-agenda-backward-block "Buy fruit" move)))
           (let* ((out (emacsvox-test--command-output (car step)))
                  (wire (car out)))
             (should (length= (cadr out) 1))
             (should (equal (emacsvox-test--org-queued-words wire) (split-string (cadr step))))
             (when (string-search "Pears" wire)
               (emacsvox-test--check-live-only out "Pears"))
             (if (nth 2 step)
                 (progn (should (looking-at (cadr step)))
                        (should (string-search "/select-object." wire)))
               (should-not (string-search "/select-object." wire)))))))
     "* TODO Apples\n* TODO Bananas\n* DONE Apricots\n")))

(ert-deftest emacsvox-org-timestamp-prompt-and-range ()
  "Read each inserted date once without transferring a mark to a new range end."
  (dolist (command '(org-timestamp org-timestamp-inactive org-time-stamp org-time-stamp-inactive))
    (with-temp-buffer
      (emacsvox-test--activate-org-mode #'org-mode)
      (insert "* Plan\n")
      (let ((emacsvox-speak-messages t) (last-command nil) (day 2)
            (inactive (memq command '(org-timestamp-inactive org-time-stamp-inactive))))
        (cl-letf (((symbol-function 'org-read-date)
                   (lambda (&rest _) (encode-time 0 0 0 day 1 2027))))
          (let ((out (emacsvox-test--command-output command)))
            (should (length= (cadr out) 1))
            (should (string-search "2027-01-02" (car out)))
            (should (= (char-before) (if inactive ?\] ?>))))
          (overlay-put (make-overlay (- (point) 12) (- (point) 8)) 'secret t)
          (setq day 8)
          (let ((out (emacsvox-test--command-output command)))
            (should (length= (cadr out) 1))
            (emacsvox-test--check-live-only out "2027-01-08"))
          (setq last-command command day 14)
          (let ((out (emacsvox-test--command-output command)))
            (should (length= (cadr out) 1))
            (should (string-search "2027-01-14" (car out)))
            (should (string-search "2027-01-14" (nth 2 out)))
            (should-not (string-search "2027-01-08" (prin1-to-string out)))
            (should (org-at-date-range-p t))))))))

(ert-deftest emacsvox-org-timestamp-prompt-between-range-dates ()
  "Keep the mark on the date replaced from the middle of a range separator."
  (with-temp-buffer
    (emacsvox-test--activate-org-mode #'org-mode)
    (insert "<2027-01-01 Fri>--<2027-01-02 Sat>")
    (search-backward "2027-01-02")
    (overlay-put (make-overlay (point) (+ 10 (point))) 'secret t)
    (backward-char 2)
    (let ((last-command nil))
      (cl-letf (((symbol-function 'org-read-date) (lambda (&rest _) (encode-time 0 0 0 19 1 2027))))
        (let ((out (emacsvox-test--command-output #'org-timestamp)))
          (should (equal (buffer-string) "<2027-01-01 Fri>--<2027-01-19 Tue>"))
          (emacsvox-test--check-live-only out "2027-01-19")
          (should-not (string-search "2027-01-01" (car out))))))))

(ert-deftest emacsvox-org-agenda-date-adjustments-follow-the-selected-occurrence ()
  "Read the second occurrence's edited date, even when the row shows an old time."
  (emacsvox-test--org-with-tasks
   nil
   (lambda (source)
     (let ((org-agenda-use-time-grid nil) (org-time-stamp-rounding-minutes '(0 5))
           (org-agenda-move-date-from-past-immediately-to-today nil)
           (emacsvox-speak-messages t) (last-command nil))
       (org-agenda-list nil "2027-01-02" 3)
       (goto-char 1)
       (search-forward "Apples" nil nil 2)
       (beginning-of-line)
       (with-current-buffer source
         (goto-char 1)
         (dolist (word '("Apples" "2027-01-03"))
           (search-forward word)
           (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)))
       (cl-letf (((symbol-function 'org-read-date)
                  (lambda (&rest _) (encode-time 0 0 0 19 1 2027))))
         (dolist (step '((org-agenda-do-date-later (4) "19:30")
                         (org-agenda-do-date-later (16) "19:35")
                         (org-agenda-date-earlier-hours nil "18:35")
                         (org-agenda-date-earlier-minutes nil "18:30")
                         (org-agenda-date-later nil "2027-01-04")
                         (org-agenda-do-date-earlier nil "2027-01-03")
                         (org-agenda-date-later 0 "2027-01-03")
                         (org-agenda-date-prompt nil "2027-01-19")))
           (let* ((out (emacsvox-test--command-output (car step) (cadr step)))
                  (wire (car out)))
             (should (length= (cadr out) 1))
             (emacsvox-test--check-live-only out "Apples")
             (emacsvox-test--check-live-only out (nth 2 step))
             (should-not (string-search "09:30" wire))
             (should (eq (not (string-search "/button." wire)) (eq (cadr step) 0)))
             (with-current-buffer source
               (goto-char 1)
               (should (search-forward "<2027-01-02 Sat 09:30>" nil t))
               (should (search-forward (nth 2 step) nil t))))))))
   "* TODO Apples\n<2027-01-02 Sat 09:30>\n<2027-01-03 Sun 18:30>\n"))

(ert-deftest emacsvox-org-agenda-date-range-reads-both-ends ()
  "Read both new dates, keeping protection on the marked end only."
  (emacsvox-test--org-with-tasks
   nil
   (lambda (source)
     (let ((org-agenda-use-time-grid nil) (org-agenda-move-date-from-past-immediately-to-today nil))
       (org-agenda-list nil "2027-01-02" 3)
       (goto-char 1)
       (search-forward "Apples")
       (with-current-buffer source
         (goto-char 1)
         (search-forward "2027-01-02")
         (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t))
       (let ((out (emacsvox-test--command-output #'org-agenda-do-date-later)))
         (should (length= (cadr out) 1))
         (emacsvox-test--check-live-only out "2027-01-03")
         (should (string-search "2027-01-05" (car out)))
         (should (string-search "2027-01-05" (nth 2 out))))))
   "* TODO Apples\n<2027-01-02 Sat 09:30>--<2027-01-04 Mon 12:00>\n"))

(ert-deftest emacsvox-org-agenda-source-protection-on-generated-rows ()
  "Check late marks, generated times, character review and an independent row."
  (dolist (case '(marked late concealed muted stronger))
    (emacsvox-test--org-with-tasks
     nil
     (lambda (source)
       (let ((org-agenda-use-time-grid nil) (org-agenda-show-outline-path nil)
             (org-agenda-timegrid-use-ampm nil) (emacsvox-speak-messages nil))
         (cl-flet ((protect ()
                     (with-current-buffer source
                       (setq-local voice-lock-mode t)
                       (goto-char 1)
                       (dolist (word '("Pears" "09:30"))
                         (search-forward word)
                         (let ((start (match-beginning 0)))
                           (pcase case
                             ('concealed
                              (put-text-property start (point)
                                                 'emacsvox-aural--password-source 'concealed-text))
                             ('muted (overlay-put (make-overlay start (point)) 'personality 'inaudible))
                             (_ (overlay-put (make-overlay start (point)) 'secret t))))))))
           (unless (memq case '(late stronger)) (protect))
           (org-agenda-list nil "2027-01-02" 1)
           (when (memq case '(late stronger)) (protect)))
         (setq-local voice-lock-mode t)
         (goto-char 1)
         (search-forward "9:30")
         (backward-char 4)
         (when (eq case 'stronger)
           (with-silent-modifications
             (put-text-property (point) (+ (point) 4) 'emacsvox-aural--password-source 'concealed)))
         (let* ((text (buffer-substring-no-properties 1 (point-max)))
                (modified (buffer-modified-p)) (undo buffer-undo-list)
                (out (emacsvox-test--command-output #'emacsvox-speak-char)))
           (pcase case
             ('muted (should-not (cadr out)))
             ((or 'concealed 'stronger) (should (string-search "dot" (car out))))
             (_ (emacsvox-test--check-live-only out "nine")))
           (forward-line -1)
           (let* ((out (emacsvox-test--command-output #'org-agenda-next-line))
                  (wire (car out)))
             (should (string-search "Apples" wire))
             (if (memq case '(muted concealed stronger))
                 (should-not (string-search "9:30" wire))
               (emacsvox-test--check-live-only out "9:30"))
             (if (memq case '(muted concealed))
                 (should-not (string-search "Pears" wire))
               (emacsvox-test--check-live-only out "Pears")))
           (should (equal (buffer-substring-no-properties 1 (point-max)) text))
           (should (eq (buffer-modified-p) modified))
           (should (eq buffer-undo-list undo))
           (let ((out (emacsvox-test--command-output #'org-agenda-next-line)))
             (should (string-search "Yellow" (car out)))
             (should (string-search "12:00" (nth 2 out)))))))
     (concat "* TODO Red Pears Apples\nSCHEDULED: <2027-01-02 Sat 09:30>\n"
             "* TODO Yellow\nSCHEDULED: <2027-01-02 Sat 12:00>\n"))))

(ert-deftest emacsvox-org-agenda-protection-is-limited-to-the-matching-field ()
  "Keep a duplicate tag and a clock in the title distinct from the marked fields."
  (emacsvox-test--org-with-tasks
   nil
   (lambda (source)
     (let ((org-agenda-use-time-grid nil) (org-agenda-timegrid-use-ampm nil))
       (org-agenda-list nil "2027-01-02" 1)
       (with-current-buffer source
         (goto-char 1)
         (dolist (word '("Pears" "09:30"))
           (search-forward word)
           (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)))
       (goto-char 1)
       (dolist (pair '(("9:30" t) ("Pears" t) ("9:30" nil) ("Pears" nil)))
         (search-forward (car pair))
         (let* ((start (match-beginning 0))
                (text (emacsvox-aural-source-substring (point) start)))
           (should (equal text (car pair)))
           (should (eq (and (emacsvox-aural--marked-string-p text) t) (cadr pair)))))))
   "* TODO Red Pears Apples 9:30 :Pears:\nSCHEDULED: <2027-01-02 Sat 09:30>\n"))

(provide 'emacsvox-org-tests)
;;; emacsvox-org-tests.el ends here

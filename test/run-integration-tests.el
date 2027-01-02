;;; run-integration-tests.el --- Pinned integration gate -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Commentary:
;; Exercise Agent Shell, Notmuch, and EAT with the reviewed dependency lock.
;; Run make test-deps first.  CI uses a fresh checkout and private HOME.
;; Missing dependencies, changed prepared files, and skipped selected tests fail.
;; Graphical cases run separately through make graphical-integration-test.

;;; Code:

(require 'ert)
(require 'json)
(require 'package)

(defconst emacsvox-integration-test--graphical-tests
  '(emacsvox-agent-shell-tree-graphical-level-feedback
    emacsvox-agent-shell-diagram-graphical-motion
    emacsvox-agent-shell-annotation-graphical-motion
    emacsvox-agent-shell-folded-heading-graphical-wrapping
    emacsvox-agent-shell-folded-prompt-padding-graphical-navigation
    emacsvox-agent-shell-explicit-input-graphical-wrapping
    emacsvox-agent-shell-explicit-input-graphical-prompt-label
    emacsvox-agent-shell-diff-headings-graphical-navigation
    emacsvox-agent-shell-question-graphical-controls
    emacsvox-agent-shell-document-preview-graphical-feedback
    emacsvox-agent-shell-pending-question-graphical-frames
    emacsvox-agent-shell-graphical-frame-processing-cues
    emacsvox-agent-shell-graphical-shared-speaker-focus
    emacsvox-agent-shell-graphical-pending-shared-speech
    emacsvox-agent-shell-streamed-output-graphical-reading
    emacsvox-agent-shell-live-input-graphical-expansion-from-fold
    emacsvox-agent-shell-live-input-graphical-visual-speech
    emacsvox-agent-shell-live-input-graphical-wrapped-speech
    emacsvox-agent-shell-live-input-graphical-kill-owns-one-edit
    emacsvox-agent-shell-response-graphical-bidirectional-speech
    emacsvox-agent-shell-divider-graphical-bidirectional-speech
    emacsvox-agent-shell-table-graphical-line-entry-speaks-once
    emacsvox-agent-shell-table-graphical-wrapped-navigation
    emacsvox-navigation-graphical-document-tree
    emacsvox-navigation-graphical-down-advances-and-speaks-once
    emacsvox-navigation-graphical-programmatic-movement-is-unchanged
    emacsvox-navigation-graphical-tall-image-keeps-partial-scrolling
    emacsvox-eat-graphical-same-buffer-different-frame
    emacsvox-eat-graphical-output-survives-scrolling
    emacsvox-notmuch-space-reads-complete-graphical-pages
    emacsvox-notmuch-space-from-search-reads-opening-page
    emacsvox-notmuch-boundary-preserves-the-reading-window
    emacsvox-notmuch-search-in-another-frame-keeps-results-private
    emacsvox-notmuch-html-table-graphical-wrapped-cells
    emacsvox-notmuch-part-save-and-overwrite-prompts-protect-the-name
    emacsvox-notmuch-part-save-all-keeps-marked-names-on-questions
    emacsvox-notmuch-tree-fold-speech-follows-visible-replies
    emacsvox-notmuch-tree-scroll-and-advance
    emacsvox-notmuch-tree-scroll-reads-just-new-lines
    emacsvox-notmuch-toggle-html-quotations
    emacsvox-eat-graphical-foreground-and-line-draft)
  "Cases owned by the graphical gate and excluded from the batch gate.")

(defun emacsvox-integration-test--run ()
  "Verify pinned inputs and run the cases for this Emacs display mode."
  (unless (version<= "30.2" emacs-version)
    (error "Integration tests require Emacs 30.2 or newer"))
  (dolist (program '("python3" "make" "git" "sh" "bash" "cat"))
    (unless (executable-find program)
      (error "Emacsvox integration tests require %s on PATH" program)))

  (setq load-prefer-newer t)
  (let* ((root (expand-file-name "../" (file-name-directory load-file-name)))
         (dependencies (expand-file-name
                        (or (getenv "EMACSVOX_TEST_DEPS_DIR") ".test-deps") root))
         (emacs (expand-file-name invocation-name invocation-directory)))
    ;; This gate verifies submissions, not audible playback.  Never inherit
    ;; the maintainer's live speech backend, including on the batch path.
    ;; Set this before loading any Emacsvox module that initializes tts-program.
    (setenv "TTS_PROGRAM" (expand-file-name "servers/log-null" root))
    ;; Verify before loading any third-party code, including autoloads.  Keep
    ;; checksum and prepared-tree validation in the preparer's single check path.
    (with-temp-buffer
      (unless (eq 0 (call-process
                     "python3" nil t nil
                     (expand-file-name "test/prepare-dependencies.py" root)
                     "--check" "--emacs" emacs "--directory" dependencies))
        (error "Integration dependencies failed verification:\n%s" (buffer-string)))
      (message "%s" (buffer-string)))
    (setq package-user-dir dependencies
          package-directory-list nil)
    (let* ((lock
           (with-temp-buffer
             (insert-file-contents
              (expand-file-name "test/integration-dependencies.json" root))
             (json-parse-buffer :object-type 'alist :array-type 'list)))
           (names (mapcar (lambda (package) (alist-get 'name package))
                          (alist-get 'packages lock))))
      (dolist (name names)
        (add-to-list 'load-path (expand-file-name name dependencies)))
      (dolist (name names)
        (load (expand-file-name (format "%s/%s-autoloads.el" name name) dependencies)
              nil nil t)))
    ;; Fail at startup instead of allowing optional-package tests to skip.
    (dolist (feature '(compat acp shell-maker agent-shell agent-shell-chat-mode
                             eat notmuch))
      (require feature))
    (add-to-list 'load-path (expand-file-name "lisp/" root))
    (add-to-list 'load-path (expand-file-name "test/" root))
    (load (expand-file-name "lisp/emacsvox-preamble.el" root) nil nil t)
    ;; Core navigation advice also enables message feedback.  ERT reporting
    ;; must not play auditory icons or submit speech in the graphical runner.
    (setq-default emacsvox-speak-messages nil)
    ;; Keep real UI hooks (including minibuffer entry) silent as well. Tests
    ;; observe semantic cue submissions rather than physical sound playback.
    (advice-add 'emacsvox-sounds-play-concrete-cue :override #'ignore)
    (require 'emacsvox-terminal-test-paths)
    ;; This order also covers core advice being installed after Agent Shell.
    (dolist (module '(emacsvox-agent-shell-render-tests
                      emacsvox-agent-shell-tests emacsvox-agent-shell-output-tests
                      emacsvox-notmuch-tests
                      emacsvox-vertical-navigation-tests
                                               emacsvox-eat-tests))
      (require module)))

  (let ((cases emacsvox-integration-test--graphical-tests))
    (unless noninteractive
      ;; Agent Shell renders plan status icons differently in graphical frames.
      (push 'emacsvox-agent-shell-rendered-plan-speaks-semantic-statuses cases)
      ;; Review ordinary text with Agent Shell and Notmuch advice active.
      (require 'emacsvox-speak-command-tests)
      (push 'emacsvox-speak-navigation-graphical-quiet-row-facts cases)
      (push 'emacsvox-speak-status-graphical-header-and-mode-line cases)
      (push 'emacsvox-speak-status-graphical-review-empty-header cases))
    (mapc #'ert-get-test cases)
    (let* ((selector (cons 'member cases))
           (stats (ert-run-tests-batch (if noninteractive (list 'not selector) selector))))
      (if (and (> (ert-stats-total stats) 0)
               (or noninteractive (= (ert-stats-total stats) (length cases)))
               (= (ert-stats-completed stats) (ert-stats-total stats))
               (zerop (ert-stats-completed-unexpected stats))
               (zerop (ert-stats-skipped stats)))
          0 1))))

(let ((log (getenv "EMACSVOX_GRAPHICAL_TEST_LOG"))
      (debug-on-error nil)
      (debug-on-quit nil)
      (ring-bell-function #'ignore)
      (status 2))
  (condition-case err
      (progn
        (unless noninteractive
          (unless (and log (display-graphic-p))
            (error "Use make graphical-integration-test for an isolated graphical frame"))
          ;; Preserve GUI diagnostics before the private frame exits.
          (advice-add 'message :after
                      (lambda (format-string &rest arguments)
                        (when format-string
                          (with-temp-buffer
                            (insert (apply #'format-message format-string arguments) "\n")
                            (write-region (point-min) (point-max) log t 'silent))))))
        (setq status (emacsvox-integration-test--run)))
    ((error quit)
     (let ((text (format "Integration test runner failed: %S\n" err)))
       (if log
           (with-temp-buffer
             (insert text)
             (write-region (point-min) (point-max) log t 'silent))
         (princ text)))))
  (kill-emacs status))

;;; run-integration-tests.el ends here

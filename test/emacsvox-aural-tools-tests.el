;;; emacsvox-aural-tools-tests.el --- Aural tools and editor tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Test disabled-rule semantics, validation, explanation, preview, training,
;; selection/copy/reset commands, and the accessible editor working model.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'emacsvox-sounds)
(require 'tts-speak)
(require 'voice-setup)
(require 'emacsvox-aural-provider-workflows)
(require 'emacsvox-aural-explanation)
(require 'emacsvox-aural-tools)
(require 'emacsvox-aural-recent-feedback)
(require 'emacsvox-aural-replay)
(require 'emacsvox-aural-feedback-details)
(require 'emacsvox-aural-feature-fragments)
(require 'emacsvox-aural-home)
(require 'emacsvox-aural-editor)
(require 'emacsvox-aural-overrides)
(require 'emacsvox-aural-voice-editor)
(require 'emacsvox-aural-voice-palettes)
(require 'emacsvox-aural-voice-workbench)
(require 'emacsvox-omnivox-components)

(defmacro emacsvox-test--with-aural-tools (&rest body)
  "Run BODY with isolated scheme, override, and training state."
  (declare (indent 0) (debug t))
  `(let ((emacsvox-aural-scheme-registry
          (make-hash-table :test #'eq))
         (emacsvox-aural-module-fragment-registry
          (make-hash-table :test #'eq))
         (emacsvox-aural-feature-fragment-registry
          (make-hash-table :test #'eq))
         (emacsvox-aural-feature-fragment-example-registry
          (make-hash-table :test #'equal))
         (emacsvox-aural-enabled-feature-fragments nil)
         (emacsvox-aural-feature-fragment-order nil)
         (emacsvox-aural-user-rules nil)
         (emacsvox-aural-session-rules nil)
         (emacsvox-aural-buffer-rules nil)
         (emacsvox-aural-configuration-generation 0)
         (emacsvox-aural-configuration-changed-hook nil)
         (emacsvox-aural--current-rules-cache
          (make-hash-table :test #'equal))
         (emacsvox-aural--provider-cache
          (make-hash-table :test #'equal))
         (emacsvox-aural--current-rules-cache-hits 0)
         (emacsvox-aural--current-rules-cache-misses 0)
         (emacsvox-aural-presentation-history nil)
         (emacsvox-aural-presentation-history-limit 20)
         (emacsvox-aural--presentation-sequence 0)
         (emacsvox-aural-history-record-interface-presentations nil)
         (emacsvox-aural-inspection-last-source-buffer nil)
         (emacsvox-aural-inspection-last-source-position nil)
         (emacsvox-aural-inspection-last-source-guard nil)
         (emacsvox-aural-feature-fragments--fragment-preview-last-examples
          (make-hash-table :test #'eq))
         (emacsvox-aural-active-scheme 'default)
         (emacsvox-aural-feature-fragments-changed-hook nil)
         (emacsvox-aural-face-presentation-enabled t)
         (emacsvox-aural-face-presentation-changed-hook nil)
         (emacsvox-aural-plan-presented-hook nil)
         (post-command-hook nil)
         (this-command nil)
         (real-this-command nil)
         (emacsvox-aural-training-mode nil)
         (emacsvox-aural-training-voice 'annotate)
         (emacsvox-aural-explanation--pending-training-explanations nil)
         (emacsvox-sounds-current-pack 'chimes)
         (emacsvox-use-icons nil)
         (emacsvox-aural-spatial-enabled t)
         (emacsvox-aural-spatial-speech-enabled t)
         (emacsvox-aural-spatial-cue-enabled t)
         (emacsvox-aural-spatial-output 'auto)
         (emacsvox-aural-spatial-maximum-separation 1.0)
         (emacsvox-aural-spatial-remapping 'normal)
         (emacsvox-aural-speech-balance-function nil)
         (emacsvox-aural-queued-cue-balance-function nil))
     (emacsvox-aural--register-default-scheme)
     ;; State tests must not launch a server for result announcements.
     ;; Individual speech assertions install their own inner capture stub.
     (cl-letf (((symbol-function 'tts-speak) #'ignore))
       ,@body)))

(defmacro emacsvox-test--with-home-context (&rest body)
  "Run BODY with an isolated source and Home, cleaning up created interfaces."
  (declare (indent 0) (debug t))
  `(emacsvox-test--with-aural-tools
     (save-window-excursion
       (let ((original-buffers (buffer-list))
             (source (generate-new-buffer " *aural-home-source*")))
         (unwind-protect
             (cl-letf (((symbol-function 'tts-speak) #'ignore)
                       ((symbol-function 'emacsvox-icon) #'ignore)
                       ((symbol-function 'emacsvox-speak-help) #'ignore)
                       ((symbol-function 'emacsvox-speak-mode-line) #'ignore))
               (with-current-buffer source
                 (insert "first\nsecond\n")
                 (goto-char (point-min)))
               (emacsvox-aural source)
               ,@body)
           (dolist (buffer (buffer-list))
             (unless (memq buffer original-buffers)
               (kill-buffer buffer))))))))

(ert-deftest emacsvox-aural-tools-home-preserves-target-and-help-return ()
  "Help and Home keep the captured source position and selected row."
  (emacsvox-test--with-home-context
    (emacsvox-aural-home--goto 'semantics)
    (with-current-buffer source (goto-char 7))
    (emacsvox-aural-home-help)
    (with-current-buffer (help-buffer)
      (should emacsvox-aural-ui-help-return-mode)
      (emacsvox-aural))
    (with-current-buffer "*Emacsvox Aural*"
      (should (eq (tabulated-list-get-id) 'explain))
      (should (eq (emacsvox-aural-home--source-buffer) source))
      (should (= (emacsvox-aural-inspection-call-in-source #'point) 1))
      (let (seen)
        (cl-letf (((symbol-function 'emacsvox-aural-explain-presentation)
                   (lambda () (interactive)
                     (setq seen (emacsvox-aural-inspection-call-in-source #'point)))))
          (emacsvox-aural-home-explain))
        (should (= seen 1))))
    (should (= (with-current-buffer source (point)) 7))))

(ert-deftest emacsvox-aural-home-search-reveals-collapsed-destinations ()
  "Search reaches every action and returns to its selected row and column."
  (emacsvox-test--with-home-context
    (let ((all (mapcar #'car (emacsvox-aural-home--all-entries)))
          (grouped (apply #'append (mapcar #'cddr emacsvox-aural-home-task-groups))))
      (should-not (memq 'engine-modules all))
      (should (= (length grouped) (length (delete-dups (copy-sequence grouped)))))
      (dolist (id all)
        (should (memq (or (alist-get id emacsvox-aural-home--shortcut-rows) id) grouped))))
    (emacsvox-aural-ui-goto-tabulated-column 1)
    (let (opened)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt choices &rest _)
                   (should (assoc "Browse voices" choices))
                   "Browse voices"))
                ((symbol-function 'emacsvox-aural-voice-workbench)
                 (lambda (view) (setq opened view))))
        (emacsvox-aural-home-search))
      (should (eq opened 'engines)))
    (should (memq 'resources emacsvox-aural-home-expanded-groups))
    (should (eq (tabulated-list-get-id) 'browse-voices))
    (should (= (emacsvox-aural-ui-tabulated-column-index) 1))
    (emacsvox-aural-home-toggle-group)
    (should (equal (tabulated-list-get-id) '(group resources)))
    (should-not (assq 'browse-voices tabulated-list-entries))))

(ert-deftest emacsvox-aural-home-search-retains-direct-feedback-actions ()
  "The short menu keeps old action names searchable with a visible return row."
  (emacsvox-test--with-home-context
    (emacsvox-aural-home-toggle-group)
    (should (equal (cl-loop for (id . _) in tabulated-list-entries
                           when (symbolp id) collect id)
                   '(explain recent-feedback return-source)))
    (dolist (choice '(("Change this feedback" . change-feedback)
                      ("Choose a voice for this item" . remap)
                      ("Edit the named voice used here" . tune-voice)
                      ("Change a sound for this item" . remap-earcon)
                      ("Semantic vocabulary" . semantics)
                      ("Explain this item" . explain)))
      (let (opened)
        (setq emacsvox-aural-home-expanded-groups nil)
        (emacsvox-aural-home-refresh)
        (cl-letf (((symbol-function 'completing-read)
                   (lambda (_prompt choices &rest _)
                     (should (assoc (car choice) choices))
                     (car choice)))
                  ((symbol-function 'emacsvox-aural-home--activate)
                   (lambda (id) (setq opened id))))
          (emacsvox-aural-home-search))
        (should (eq opened (cdr choice)))
        (should (eq (tabulated-list-get-id) 'explain))
        (should (memq 'understand emacsvox-aural-home-expanded-groups))))))

(ert-deftest emacsvox-aural-home-resumes-the-selected-unfinished-editor ()
  "Draft discovery visits the original editor without altering its rules or source."
  (emacsvox-test--with-home-context
    (let* ((rule '(:id unfinished :match (:role heading)
                  :render (:content (:voice bolden))))
           (editor (emacsvox-aural-editor-open-prefilled-rule 'buffer rule source)))
      (emacsvox-aural)
      (should (memq editor (emacsvox-aural-home--pending-drafts)))
      (emacsvox-aural-home-drafts)
      (should (eq (current-buffer) editor))
      (should (equal emacsvox-aural-editor-rules (list rule)))
      (should (eq emacsvox-aural-editor-target source)))))

(ert-deftest emacsvox-aural-tools-home-marker-follows-insertion-before-item ()
  "An insertion before the captured line moves its marker without changing target."
  (emacsvox-test--with-home-context
    (with-current-buffer source (goto-char 1) (insert "new\n"))
    (should (= (emacsvox-aural-inspection-call-in-source #'point) 5))
    (should (equal (emacsvox-aural-inspection-call-in-source
                    (lambda () (buffer-substring (point) (line-end-position))))
                   "first"))))

(ert-deftest emacsvox-aural-tools-home-rejects-replaced-source-item ()
  "A deleted source item must be adopted afresh even if the next row is identical."
  (emacsvox-test--with-home-context
    (with-current-buffer source
      (erase-buffer) (insert "first\nfirst\n") (goto-char 1)
      (emacsvox-aural))
    (with-current-buffer source (delete-region 1 7))
    (with-current-buffer "*Emacsvox Aural*"
      (should-error (emacsvox-aural-home-explain) :type 'user-error))
    (with-current-buffer source (emacsvox-aural))
    (with-current-buffer "*Emacsvox Aural*"
      (should (= (emacsvox-aural-inspection-call-in-source #'point) 1)))))

(ert-deftest emacsvox-aural-tools-editor-and-help-keep-source-name-marks ()
  "Read a buffer name live in the rule editor and Help and redact it in records."
  (require 'emacsvox-test-speech)
  (let ((speak (symbol-function 'tts-speak)))
    (emacsvox-test--with-home-context
      (setq emacsvox-aural-history-record-interface-presentations t)
      (with-current-buffer source
        (rename-buffer "Red Juniper.md" t)
        (setq-local header-line-format (propertize "Juniper" 'secret t))
        (setq-local emacsvox-aural-buffer-rules
                    '((:id heading-voice :match (:role heading)
                       :render (:content (:voice smoothen))))))
      (let* ((name (format "*Aural Editor: buffer %s*" (buffer-name source)))
             (other (generate-new-buffer name))
             (editor (emacsvox-edit-aural-rules 'buffer nil source)))
        (should-not (eq editor other))
        (should (string-prefix-p name (buffer-name editor)))
        (should-not (string-search "Juniper" (emacsvox-aural--feedback-buffer-name editor)))
        (with-current-buffer editor
          (goto-char (point-min))
          (cl-letf (((symbol-function 'tts-speak) speak))
            (dolist (key '(emacsvox-speak-line emacsvox-aural-editor--panel-speak))
              (let ((out (emacsvox-test--command-output key)))
                (should (string-search "Juniper" (car out)))
                ;; The live plan references the editor buffer itself.
                (dolist (record (cddr out))
                  (should-not (string-search "Juniper" record))))))))
      (emacsvox-aural-list-overrides source)
      (with-current-buffer "*Aural Feedback Rules*"
        (emacsvox-aural-overrides-describe))
      (with-current-buffer (help-buffer)
        (goto-char (point-min))
        (search-forward "Red Juniper.md")
        (cl-letf (((symbol-function 'tts-speak) speak))
          (emacsvox-test--check-live-only
           (emacsvox-test--command-output #'emacsvox-speak-line) "Juniper"))))))

(ert-deftest emacsvox-aural-tools-lifetime-keeps-source-name-marks ()
  "Keep source name marks in the confirmation of a buffer-local voice mapping."
  (require 'emacsvox-test-speech)
  (require 'emacsvox-aural-change-feedback)
  (let ((speak (symbol-function 'tts-speak)))
    (emacsvox-test--with-home-context
      (setq emacsvox-aural-history-record-interface-presentations t)
      (switch-to-buffer source)
      (rename-buffer "Red Juniper.md" t)
      (setq-local header-line-format (propertize "Juniper" 'secret t))
      (put-text-property (point-min) (point-max) 'face 'font-lock-keyword-face)
      (emacsvox-aural-change-feedback--remap-at-point)
      (cl-letf (((symbol-function 'tts-speak) speak)
                ((symbol-function 'completing-read)
                 (lambda (&rest _) "Current buffer, until it is killed")))
        (emacsvox-test--check-live-only
         (emacsvox-test--command-output #'emacsvox-aural-change-feedback-lifetime)
         "Juniper")))))

(ert-deftest emacsvox-aural-tools-editor-reentry-keeps-buffer-owned-drafts ()
  "Reopening and renaming sources preserve separate buffer-scoped drafts."
  (emacsvox-test--with-home-context
    (let* ((rule '(:id draft :match (:role heading)
                   :render (:content (:voice bolden))))
           (first (emacsvox-aural-editor-open-prefilled-rule 'buffer rule source))
           (other (generate-new-buffer " *aural-other-source*")))
      (emacsvox-aural)
      (emacsvox-aural-home--goto 'buffer-rules)
      (emacsvox-aural-home-activate)
      (with-current-buffer first
        (should emacsvox-aural-editor-dirty)
        (should (equal emacsvox-aural-editor-rules (list rule))))
      (let ((second (emacsvox-edit-aural-rules 'buffer nil other)))
        (should-not (eq first second))
        (with-current-buffer second
          (should (eq emacsvox-aural-editor-target other))
          (should-not emacsvox-aural-editor-rules)))
      (with-current-buffer source (rename-buffer " *aural-renamed-source*" t))
      (should (eq first (emacsvox-edit-aural-rules 'buffer nil source)))
      (with-current-buffer first
        (should emacsvox-aural-editor-dirty)
        (should (equal emacsvox-aural-editor-rules (list rule)))))))

(ert-deftest emacsvox-aural-tools-generated-change-rechecks-source-before-save ()
  "A prepared current-item rule cannot be applied after its target changed."
  (emacsvox-test--with-home-context
    (let* ((emacsvox-aural-editor-prepared-source-guard
            (emacsvox-aural-inspection-source-guard))
           (editor (emacsvox-aural-editor-open-prefilled-rule
                    'buffer '(:id guarded :match (:role heading)
                              :render (:content (:voice bolden))) source)))
      (with-current-buffer source (goto-char 2) (insert "changed"))
      (with-current-buffer editor
        (should-error (emacsvox-aural-editor-save) :type 'user-error)
        (should emacsvox-aural-editor-dirty))
      (should-not (buffer-local-value 'emacsvox-aural-buffer-rules source)))))

(ert-deftest emacsvox-aural-tools-current-item-does-not-remap-earlier-row ()
  "Current directory facts take precedence over a file heard at an earlier point."
  (emacsvox-test--with-aural-tools
    (with-temp-buffer
      (insert "file\ndirectory\n") (goto-char 1)
      (let* ((context (emacsvox-aural-capture-context 'dired 'navigation))
             (facts '(:role filesystem-entry :entry-kind file))
             (render (emacsvox-aural-resolve facts context nil))
             (plan (emacsvox-aural-compile-plan render facts context)))
        (emacsvox-aural-record-presentation plan)
        (goto-char 6)
        (cl-letf (((symbol-function 'emacsvox-aural-facts-at-point)
                   (lambda () '(:role filesystem-entry :entry-kind directory)))
                  ((symbol-function 'emacsvox-aural-context-at-point)
                   (lambda () context)))
          (should (eq (plist-get
                       (plist-get (emacsvox-aural-tools--remap-source-input) :facts)
                       :entry-kind) 'directory)))))))

(ert-deftest emacsvox-aural-tools-current-record-checks-buffer-identity-and-revision ()
  "Old history remains available but cannot identify edited or replacement sources."
  (emacsvox-test--with-aural-tools
    (let ((source (generate-new-buffer " *aural-record-identity*"))
          name record)
      (unwind-protect
          (progn
            (with-current-buffer source
              (setq name (buffer-name))
              (insert "first") (goto-char 1)
              (let* ((context (emacsvox-aural-capture-context nil 'navigation))
                     (facts '(:role heading :content "first"))
                     (plan (emacsvox-aural-compile-plan
                            (emacsvox-aural-resolve facts context nil) facts context)))
                (emacsvox-aural-record-presentation plan)
                (setq record (emacsvox-aural-presentation-at-point))
                (should record)
                (insert "edit") (goto-char 1)
                (should-not (emacsvox-aural-presentation-at-point))
                (should (eq (emacsvox-aural-last-presentation source) record))))
            (kill-buffer source)
            (setq source (get-buffer-create name))
            (with-current-buffer source
              (insert "first") (goto-char 1)
              (emacsvox-aural-capture-context)
              (should-not (emacsvox-aural-presentation-at-point))
              (should (eq (emacsvox-aural-last-presentation source) record))))
        (when (buffer-live-p source) (kill-buffer source))))))

(defun emacsvox-test--register-tools-scheme (id rules)
  "Register and use internal test scheme ID containing RULES."
  (emacsvox-aural-register-scheme
   (list
    :schema-version 1
    :id id
    :summary "Aural tools test scheme"
    :parent 'default
    :rules rules))
  (set 'emacsvox-aural-active-scheme id))

(defun emacsvox-test--tools-context (&optional mode)
  "Return a minimal inspection context for MODE."
  (list
   :mode (or mode 'text-mode)
   :mode-lineage (list (or mode 'text-mode))
   :occasion 'inspection))

(ert-deftest emacsvox-aural-tools-results-follow-completion-on-main-speech ()
  "A wizard result bypasses optional message speech and follows selection."
  (let ((emacsvox-speak-messages t)
        events)
    (cl-letf (((symbol-function 'message)
               (lambda (_format text)
                 (push (list 'message emacsvox-speak-messages text) events)))
              ((symbol-function 'tts-speak)
               (lambda (text) (push (list 'speech text) events))))
      (should
       (equal
        (emacsvox-aural-tools--announce-result "Prepared %s" "override")
        "Prepared override")))
    (should
     (equal
      (nreverse events)
      '((message nil "Prepared override")
        (speech "Prepared override"))))))

(ert-deftest emacsvox-aural-tools-disabled-rules-stay-valid-but-inactive ()
  "Schema-v1 disabled rules remain inspectable without entering resolution."
  (emacsvox-test--with-aural-tools
    (emacsvox-test--register-tools-scheme
     'disabled-test
     '((:id disabled-cue
        :enabled nil
        :match (:role heading)
        :render
        (:before
         ((:id disabled-item :kind cue :cue item))))))
    (let* ((entry (emacsvox-aural-scheme-entry 'disabled-test))
           (compiled
            (emacsvox-aural-scheme-entry-compiled entry))
           (report (emacsvox-aural-validate-scheme 'disabled-test)))
      (should
       (equal
        (mapcar
         #'emacsvox-aural-rule-id
         (emacsvox-aural-scheme-rules compiled))
        '(disabled-cue)))
      (should
       (equal
        (emacsvox-aural-effective-scheme-rules 'disabled-test)
        (emacsvox-aural-effective-scheme-rules 'default)))
      (should-not (emacsvox-aural-scheme-required-cues compiled))
      (should
       (equal
        (emacsvox-aural-validation-report-disabled-rules report)
        '(disabled-cue)))
      (should
       (emacsvox-aural-validation-report-valid report))
      (should-not
       (emacsvox-aural-render-plan-before
        (emacsvox-aural-resolve-active
         '(:role heading)
         (emacsvox-test--tools-context)))))))

(ert-deftest emacsvox-aural-tools-disabled-ids-remain-cross-layer-unique ()
  "A disabled override cannot park a duplicate identifier ambiguously."
  (emacsvox-test--with-aural-tools
    (emacsvox-test--register-tools-scheme
     'id-test
     '((:id shared
        :match (:role heading)
        :render (:content (:voice bolden)))))
    (let ((emacsvox-aural-user-rules
           '((:id shared
              :enabled nil
              :match (:role heading)
              :render (:content (:voice lighten))))))
      (should-error
       (emacsvox-aural-current-rules
        (emacsvox-test--tools-context))
       :type 'emacsvox-aural-scheme-error))))

(ert-deftest emacsvox-aural-tools-enabled-field-must-be-boolean ()
  "The schema-v1 enabled extension rejects ambiguous values."
  (should-error
   (emacsvox-aural-compile-rule
    '(:id invalid-enabled
      :enabled yes
      :match (:role heading)
      :render (:content (:voice bolden)))
    'user)
   :type 'emacsvox-aural-rule-error))

(ert-deftest emacsvox-aural-tools-capture-facts-and-context-at-point ()
  "Point inspection uses semantic facts and frozen concrete context."
  (emacsvox-test--with-aural-tools
    (with-temp-buffer
      (setq major-mode 'emacs-lisp-mode)
      (let* ((facts '(:role heading :level 2 :content "Title"))
             (context (emacsvox-aural-capture-context 'org 'navigation))
             (prepared (emacsvox-aural-prepare-text "Title" facts context)))
        (insert prepared)
        (goto-char (point-min))
        (should (equal (emacsvox-aural-facts-at-point) facts))
        (should
         (eq
          (plist-get (emacsvox-aural-context-at-point) :module)
          'org))
        (should
         (eq
          (plist-get (emacsvox-aural-context-at-point) :mode)
          'emacs-lisp-mode))))))

(ert-deftest emacsvox-aural-tools-voice-remap-derives-stable-dired-selector ()
  "Dired directory remaps use semantic identity, not transient movement."
  (let ((selector
         (emacsvox-aural-tools--voice-remap-selector
          '(:role filesystem-entry
            :entry-kind directory
            :events (focus-entered))
          '(:module dired
            :mode dired-mode
            :occasion navigation
            :legacy-faces (dired-directory)))))
    (should
     (equal
      selector
      '(:role filesystem-entry
        :entry-kind directory
        :module dired)))
    (should-not (plist-member selector :events))
    (should-not (plist-member selector :occasion))
    (should-not (plist-member selector :legacy-face))))

(ert-deftest emacsvox-aural-tools-voice-remap-prefills-named-voice-rule ()
  "The point wizard prepares a reviewable scoped rule without saving it."
  (emacsvox-test--with-aural-tools
    (let* ((source (generate-new-buffer " *aural-remap-source*"))
           (render
            (emacsvox-aural--make-render-plan
             :content
             (emacsvox-aural--make-content-style
              :voice 'voice-bolden)))
           (choice "animate")
           answers
           prepared
           spoken)
      (unwind-protect
          (cl-letf
              (((symbol-function
                 'emacsvox-aural-tools--remap-source-input)
                (lambda (&optional _record _component)
                  (list
                   :source source
                   :facts
                   '(:role filesystem-entry
                     :entry-kind directory
                     :events (focus-entered))
                   :context
                   '(:module dired
                     :mode dired-mode
                     :occasion navigation
                     :legacy-faces (dired-directory))
                   :render render)))
               ((symbol-function 'completing-read)
                (lambda (prompt &rest _)
                  (push prompt answers)
                  (if (string-prefix-p "Voice for " prompt)
                      choice
                    "always (personal)")))
               ((symbol-function
                 'emacsvox-aural-editor-open-prefilled-rule)
                (lambda (scope rule source-buffer)
                  (setq prepared
                        (list scope rule source-buffer))))
               ((symbol-function 'tts-speak)
                (lambda (text) (setq spoken text))))
            (emacsvox-aural-remap-voice-at-point)
            (should
             (string-prefix-p
              "Prepared personal voice override"
              spoken))
            (should
             (equal
              prepared
              (list
               'personal
               '(:id
                 personal-remap-dired-filesystem-entry-entry-kind-directory-voice
                 :match
                 (:role filesystem-entry
                  :entry-kind directory
                  :module dired)
                 :render (:content (:voice animate)))
               source)))
            (should
             (string-match-p
              "currently bolden"
              (car (last answers))))
            (setq choice "default")
            (emacsvox-aural-remap-voice-at-point)
            (should (equal (plist-get (cadr prepared) :render)
                           '(:content (:voice default)))))
        (kill-buffer source)))))

(ert-deftest emacsvox-aural-tools-home-remaps-unspoken-shell-prompt ()
  "Home can remap a real Comint prompt without first hearing it."
  (require 'shell)
  (require 'emacsvox-comint)
  (emacsvox-test--with-home-context
    (with-current-buffer source
      (erase-buffer)
      (shell-mode)
      ;; The original preview uses face voices.  Do not depend on when a
      ;; global mode hook enables them in this batch-created buffer.
      (setq-local voice-lock-mode t))
    (let ((process (make-pipe-process :name "aural-prompt-test"
                                      :buffer source :noquery t))
          (prompt "bart@URSYS-8M3WMB4:~/src/emacsvox$ "))
      (unwind-protect
          (progn
            (comint-output-filter process prompt)
            ;; Include the insertion point just after the trailing space.
            (dolist (position (list 1 10 (1+ (length prompt))))
              (switch-to-buffer source)
              (goto-char position)
              (should-not (emacsvox-aural-facts-at-point))
              (should-not emacsvox-aural-presentation-history)
              (emacsvox-aural source)
              (emacsvox-aural-home-remap-voice)
              (with-current-buffer (window-buffer (selected-window))
                (when (= position 1)
                  (cl-letf (((symbol-function 'emacsvox-aural-preview-play-plan)
                             (lambda (plan)
                               (should (equal (emacsvox-aural-concrete-content-text
                                               (emacsvox-aural-concrete-plan-content plan)) prompt))
                               (should (eq (emacsvox-aural-concrete-content-voice-request
                                            (emacsvox-aural-concrete-plan-content plan)) 'lighten-extra)))))
                    (emacsvox-aural-ui-goto-row 'original)
                    (emacsvox-aural-change-feedback-open-row)))
                (cl-letf (((symbol-function 'completing-read)
                           (lambda (question &rest _)
                             (if (string-prefix-p "Content voice" question)
                                 "animate"
                               "This Emacs session"))))
                  (emacsvox-aural-change-feedback-change)
                  (should (emacsvox-aural-ui-goto-row '(voice animate)))
                  (emacsvox-aural-change-feedback-open-row)
                  (emacsvox-aural-change-feedback-lifetime))
                (let ((before (copy-tree emacsvox-aural-session-rules)))
                  (cl-letf (((symbol-function 'emacsvox-aural-preview-play-plan)
                             (lambda (plan)
                               (should (eq (emacsvox-aural-concrete-content-voice-request
                                            (emacsvox-aural-concrete-plan-content plan)) 'animate)))))
                    (emacsvox-aural-ui-goto-row 'proposed)
                    (emacsvox-aural-change-feedback-open-row))
                  (should (equal before emacsvox-aural-session-rules)))
                (should (derived-mode-p 'emacsvox-aural-change-feedback-mode))
                (should-not emacsvox-aural-change-feedback-applied)
                (should
                 (equal (plist-get (emacsvox-aural-change-feedback--rule) :match)
                        '(:module shell :legacy-face comint-highlight-prompt)))
                (emacsvox-aural-ui-goto-row 'apply)
                (emacsvox-aural-change-feedback-open-row)
                (should emacsvox-aural-change-feedback-applied)
                (should (= 1 (length emacsvox-aural-session-rules)))))
            ;; Exercise speech planning with the saved rule, including a
            ;; different face for command input on the same shell line.
            (with-current-buffer source
              (let* ((text (concat (buffer-substring (point-min) (point-max))
                                   (propertize "echo hello" 'font-lock-face
                                               'comint-highlight-input)))
                     (prepared
                      (emacsvox-aural-prepare-text
                       text nil (emacsvox-aural-capture-context))))
                (dolist (offset (list 0 (length prompt)))
                  (let* ((plan (get-text-property
                                offset emacsvox-aural-concrete-plan-property
                                prepared))
                         (voice (emacsvox-aural-concrete-content-voice-request
                                 (emacsvox-aural-concrete-plan-content plan))))
                    (if (zerop offset)
                        (should (eq voice 'animate))
                      (should-not (eq voice 'animate))))))))
        (delete-process process)))))

(ert-deftest emacsvox-aural-tools-explain-then-remap-keeps-shell-item ()
  "Explaining a shell prompt must not replace the item subsequently remapped."
  (require 'shell)
  (require 'emacsvox-comint)
  (emacsvox-test--with-home-context
    (switch-to-buffer source)
    (erase-buffer)
    (shell-mode)
    (insert (propertize "user$ " 'font-lock-face 'comint-highlight-prompt))
    (goto-char (point-min))
    (let (spoken)
      ;; Use real source planning and history retention, with a device-free
      ;; speech sink so the explanation takes the same recording path.
      (cl-labels
          ((record-speech
            (text)
            (push text spoken)
            (let* ((prepared
                    (emacsvox-aural-prepare-text
                     text nil (or emacsvox-aural-submission-context
                                  (emacsvox-aural-capture-context))))
                   (position 0))
              (while (< position (length prepared))
                (let ((end (next-single-property-change
                            position emacsvox-aural-concrete-plan-property
                            prepared (length prepared))))
                  (emacsvox-aural-record-presentation
                   (emacsvox-aural-concrete-plan-at position prepared)
                   (substring prepared position end))
                  (setq position end))))))
        (record-speech (buffer-substring (point-min) (point-max)))
        (let ((original (emacsvox-aural-presentation-at-point))
              (history (copy-sequence emacsvox-aural-presentation-history)))
          (should original)
          (emacsvox-aural source)
          (let ((home (current-buffer)))
            (cl-letf (((symbol-function 'tts-speak) #'record-speech))
              (let ((noninteractive nil))
                (emacsvox-aural-home-explain)))
            (should (string-prefix-p "Feedback details" (car spoken)))
            (should (< (length (car spoken)) 150))
            (should (equal history emacsvox-aural-presentation-history))
            (with-current-buffer source
              (should (eq original (emacsvox-aural-presentation-at-point))))
            (switch-to-buffer home)
            (emacsvox-aural-home-remap-voice)
            (with-current-buffer (window-buffer (selected-window))
              (should (eq source (plist-get emacsvox-aural-change-feedback-input :source)))
              (should (equal emacsvox-aural-change-feedback-selector
                             '(:module shell :legacy-face comint-highlight-prompt)))
              (cl-letf (((symbol-function 'emacsvox-aural-preview-play-plan)
                         (lambda (plan &rest _)
                           (should (equal "user$ "
                                          (emacsvox-aural-concrete-content-text
                                           (emacsvox-aural-concrete-plan-content plan)))))))
                (emacsvox-aural-change-feedback-original)))))))))

(ert-deftest emacsvox-aural-tools-key-notification-does-not-retarget-shell-remap ()
  "Key echo cannot become the current item, with or without a prompt recording."
  (require 'shell)
  (require 'emacsvox-comint)
  (dolist (recorded-position '(nil 1 3))
    (emacsvox-test--with-home-context
      (switch-to-buffer source)
      (erase-buffer)
      (shell-mode)
      (insert (propertize "user$ " 'font-lock-face 'comint-highlight-prompt))
      (let (original notification)
        (when recorded-position
          (goto-char recorded-position)
          (let* ((context (emacsvox-aural-capture-context 'shell 'continuous))
                 (text (buffer-substring (point-min) (point-max)))
                 (plan (emacsvox-aural-concrete-plan-at
                        0 (emacsvox-aural-prepare-text text nil context))))
            (emacsvox-aural-record-presentation plan text)
            (setq original (emacsvox-aural-last-presentation source))))
        (goto-char 1)
        ;; Exercise the actual notification context capture, with a speech
        ;; sink that retains planned output without requiring an audio device.
        (cl-letf (((symbol-function 'tts-notify-process) (lambda () nil))
                  ((symbol-function 'tts-speak)
                   (lambda (text)
                     (let ((plan (emacsvox-aural-concrete-plan-at
                                  0 (emacsvox-aural-prepare-text
                                     text nil emacsvox-aural-submission-context))))
                       (emacsvox-aural-record-presentation plan text)))))
          (tts-notify "C-e H" t))
        (setq notification (emacsvox-aural-last-presentation source))
        (should (equal "C-e H" (emacsvox-aural-presentation-record-payload-preview notification)))
        (should (eq (emacsvox-aural-presentation-at-point)
                    (and (eq recorded-position 1) original)))
        (emacsvox-aural source)
        (emacsvox-aural-home-remap-voice)
        (with-current-buffer (window-buffer (selected-window))
          (should (equal emacsvox-aural-change-feedback-selector
                         '(:module shell :legacy-face comint-highlight-prompt)))
          (cl-letf (((symbol-function 'emacsvox-aural-preview-play-plan)
                     (lambda (plan &rest _)
                       (should (equal "user$ "
                                      (emacsvox-aural-concrete-content-text
                                       (emacsvox-aural-concrete-plan-content plan)))))))
            (emacsvox-aural-change-feedback-original)))
        ;; Notifications remain explicitly inspectable in Recent Feedback.
        (should (memq notification emacsvox-aural-presentation-history))))))

(ert-deftest emacsvox-aural-tools-remap-control-supports-ordinary-word-reading ()
  "Word reading on an actual voice control preserves its interface semantics."
  (require 'shell)
  (require 'emacsvox-comint)
  (emacsvox-test--with-home-context
    (switch-to-buffer source)
    (erase-buffer)
    (shell-mode)
    (insert (propertize "user$ " 'font-lock-face 'comint-highlight-prompt))
    (goto-char 1)
    (emacsvox-aural source)
    (emacsvox-aural-home-remap-voice)
    (with-current-buffer (window-buffer (selected-window))
      (dolist (expanded '(nil voices))
        (setq emacsvox-aural-change-feedback--expanded expanded)
        (emacsvox-aural-change-feedback-refresh 'change)
        (should (emacsvox-aural-ui-goto-row 'change))
        (search-forward "Voice")
        (backward-word)
        (let (spoken plan)
          (cl-letf (((symbol-function 'tts-speak)
                     (lambda (text)
                       (setq spoken text
                             plan (emacsvox-aural-concrete-plan-at
                                   0 (emacsvox-aural-prepare-text
                                      text nil (emacsvox-aural-capture-context))))
                       (emacsvox-aural-record-presentation plan text))))
            (emacsvox-speak-word))
          (should (equal spoken "Voice"))
          (should (eq 'aural-interface
                      (plist-get (emacsvox-aural-concrete-plan-facts plan) :role)))
          (should (eq (if expanded 'expanded 'folded)
                      (plist-get (emacsvox-aural-concrete-plan-facts plan) :visibility)))
          (should (eq 'continuous
                      (plist-get (emacsvox-aural-concrete-plan-context plan) :occasion)))
          (should-not emacsvox-aural-presentation-history))))))

(ert-deftest emacsvox-aural-tools-home-tunes-the-named-voice-at-source ()
  "Tuning follows the captured face, then its remap, without editing a rule."
  (require 'shell)
  (require 'emacsvox-comint)
  (require 'emacsvox-aural-voice-editor)
  (emacsvox-test--with-home-context
    (switch-to-buffer source)
    (erase-buffer)
    (shell-mode)
    (insert (propertize "prompt" 'font-lock-face 'comint-highlight-prompt)
            "\nplain input")
    (goto-char 1)
    (emacsvox-aural source)
    ;; Moving the source cursor must not retarget the Home command.
    (with-current-buffer source (goto-char (point-max)))
    (let (opened)
      (cl-letf (((symbol-function 'emacsvox-aural-voice-editor-open)
                 (lambda (&rest arguments) (setq opened arguments))))
        (emacsvox-aural-home-tune-voice)
        (should (equal (seq-take opened 3) (list 'acss-default 'lighten-extra source)))
        (should (equal (nth 3 opened) "prompt"))
        (should-not emacsvox-aural-session-rules)
        (setq emacsvox-aural-session-rules
              '((:id prompt-remap :match (:module shell :legacy-face comint-highlight-prompt)
                 :render (:content (:voice animate)))))
        (emacsvox-aural-configuration-changed)
        (emacsvox-aural-home-tune-voice)
        (should (eq (cadr opened) 'animate))
        (should (= 1 (length emacsvox-aural-session-rules)))
        ;; A contextual preset identifies its base; contextual dimensions
        ;; must not become edits to that base voice.
        (setf (plist-get (plist-get (car emacsvox-aural-session-rules) :render) :content)
              '(:voice (:preset bolden :average-pitch 2)))
        (emacsvox-aural-configuration-changed)
        (emacsvox-aural-home-tune-voice)
        (should (equal (seq-take opened 3) (list 'acss-default 'bolden source)))
        ;; An explicit reset must not accidentally tune the underlying face.
        (setf (plist-get (plist-get (car emacsvox-aural-session-rules) :render) :content)
              '(:voice nil))
        (emacsvox-aural-configuration-changed)
        (setq opened nil)
        (should-error (emacsvox-aural-home-tune-voice) :type 'user-error)
        (should-not opened)))))

(ert-deftest emacsvox-aural-tools-face-fallback-requires-a-voice-target ()
  "Plain text still needs a presentation; a face cannot identify an earcon."
  (emacsvox-test--with-aural-tools
    (with-temp-buffer
      (insert "plain text")
      (goto-char (point-min))
      (should-error (emacsvox-aural-tools--remap-source-input nil 'voice)
                    :type 'user-error)
      (put-text-property (point-min) (point-max) 'face 'bold)
      (should-error (emacsvox-aural-tools--remap-source-input nil 'earcon)
                    :type 'user-error))))

(ert-deftest emacsvox-aural-tools-earcon-remap-keeps-transition-context ()
  "Earcon remaps retain event and occasion unlike object-wide voice remaps."
  (let ((selector
         (emacsvox-aural-tools--earcon-remap-selector
          '(:role filesystem-entry
            :entry-kind directory
            :events (state-changed))
          '(:module dired
            :mode dired-mode
            :occasion state-change))))
    (should
     (equal
      selector
      '(:role filesystem-entry
        :entry-kind directory
        :module dired
        :events (state-changed)
        :occasion state-change)))))

(ert-deftest emacsvox-aural-overrides-manager-unifies-scopes-and-live-matches ()
  "The manager explains all override scopes against its remembered source."
  (emacsvox-test--with-aural-tools
    (let ((source (generate-new-buffer " *aural-overrides-source*")))
      (unwind-protect
          (progn
            (setq
             emacsvox-aural-user-rules
             '((:id personal-directory-voice
                :match
                (:role filesystem-entry
                 :entry-kind directory
                 :module dired)
                :render (:content (:voice animate)))))
            (setq
             emacsvox-aural-session-rules
             '((:id session-directory-cue
                :enabled nil
                :match
                (:role filesystem-entry
                 :entry-kind directory
                 :module dired)
                :render
                (:before
                 ((:id directory-cue
                   :kind cue
                   :cue open-object))))))
            (with-current-buffer source
              (insert
               (emacsvox-aural-prepare-text
                "src"
                '(:role filesystem-entry
                  :entry-kind directory
                  :content "src")
                (emacsvox-aural-capture-context
                 'dired 'navigation)))
              (goto-char (point-min))
              (setq-local
               emacsvox-aural-buffer-rules
               '((:id buffer-message-voice
                  :match (:role message :module notmuch)
                  :render (:content (:voice smoothen))))))
            (should
             (equal
              (emacsvox-aural-overrides-status source)
              "1 personal, 1 session, 1 this buffer"))
            (save-window-excursion
              (emacsvox-aural-list-overrides source)
              (with-current-buffer "*Aural Feedback Rules*"
                (should
                 (derived-mode-p 'emacsvox-aural-overrides-mode))
                (should
                 (equal
                  (mapcar #'car tabulated-list-entries)
                  '((personal personal-directory-voice)
                    (session session-directory-cue)
                    (buffer buffer-message-voice))))
                (let ((personal
                       (cadr
                        (assoc
                         '(personal personal-directory-voice)
                         tabulated-list-entries)))
                      (session
                       (cadr
                        (assoc
                         '(session session-directory-cue)
                         tabulated-list-entries)))
                      (buffer
                       (cadr
                        (assoc
                         '(buffer buffer-message-voice)
                         tabulated-list-entries))))
                  (should (equal (aref personal 0) "personal"))
                  (should
                   (string-match-p "voice animate" (aref personal 3)))
                  (should (equal (aref personal 4) "enabled"))
                  (should (equal (aref personal 5) "matches here"))
                  (should (equal (aref session 4) "disabled"))
                  (should (equal (aref session 5) "would match"))
                  (should (equal (aref buffer 5) "not here")))
                (dolist
                    (binding
                     '(("RET" . emacsvox-aural-overrides-edit)
                       ("P" . emacsvox-aural-overrides-preview)
                       ("t" . emacsvox-aural-overrides-toggle)
                       ("d" . emacsvox-aural-overrides-delete)
                       ("f" . emacsvox-aural-overrides-filter)
                       ("a" . emacsvox-aural-overrides-clear-filter)))
                  (should
                   (eq
                    (lookup-key
                     emacsvox-aural-overrides-mode-map
                     (kbd (car binding)))
                    (cdr binding)))))))
        (when (get-buffer "*Aural Feedback Rules*")
          (kill-buffer "*Aural Feedback Rules*"))
        (kill-buffer source)))))

(ert-deftest emacsvox-aural-overrides-toggle-applies-session-rule ()
  "Toggling in the manager immediately changes the existing session layer."
  (emacsvox-test--with-aural-tools
    (let ((source (generate-new-buffer " *aural-override-toggle*")))
      (unwind-protect
          (progn
            (setq
             emacsvox-aural-session-rules
             '((:id temporary-heading
                :match (:role heading)
                :render (:content (:voice bolden)))))
            (save-window-excursion
              (emacsvox-aural-list-overrides source)
              (with-current-buffer "*Aural Feedback Rules*"
                (emacsvox-aural-ui-goto-row
                 '(session temporary-heading))
                (cl-letf
                    (((symbol-function 'tts-speak) #'ignore))
                  (should-not (emacsvox-aural-overrides-toggle))
                  (should-not
                   (plist-get
                    (car emacsvox-aural-session-rules)
                    :enabled))
                  (should (emacsvox-aural-overrides-toggle))
                  (should
                   (plist-get
                    (car emacsvox-aural-session-rules)
                    :enabled))))))
        (when (get-buffer "*Aural Feedback Rules*")
          (kill-buffer "*Aural Feedback Rules*"))
        (kill-buffer source)))))

(ert-deftest emacsvox-aural-overrides-filter-and-clear-preserve-layers ()
  "Scope filtering narrows the unified view without changing rule data."
  (emacsvox-test--with-aural-tools
    (let ((source (generate-new-buffer " *aural-override-filter*")))
      (unwind-protect
          (progn
            (setq
             emacsvox-aural-user-rules
             '((:id personal-org
                :match (:role heading :module org)
                :render (:content (:voice bolden)))))
            (setq
             emacsvox-aural-session-rules
             '((:id session-mail
                :match (:role message :module notmuch)
                :render (:content (:voice smoothen)))))
            (save-window-excursion
              (emacsvox-aural-list-overrides source)
              (with-current-buffer "*Aural Feedback Rules*"
                (let ((answers '("session" "all" "all")))
                  (cl-letf
                      (((symbol-function 'completing-read)
                        (lambda (&rest _) (pop answers)))
                       ((symbol-function 'tts-speak) #'ignore))
                    (emacsvox-aural-overrides-filter)))
                (should
                 (equal
                  (mapcar #'car tabulated-list-entries)
                  '((session session-mail))))
                (cl-letf
                    (((symbol-function 'tts-speak) #'ignore))
                  (emacsvox-aural-overrides-clear-filter))
                (should
                 (equal
                  (mapcar #'car tabulated-list-entries)
                  '((personal personal-org)
                    (session session-mail))))
                (should (= (length emacsvox-aural-user-rules) 1))
                (should (= (length emacsvox-aural-session-rules) 1)))))
        (when (get-buffer "*Aural Feedback Rules*")
          (kill-buffer "*Aural Feedback Rules*"))
        (kill-buffer source)))))

(ert-deftest emacsvox-aural-overrides-retain-captured-position ()
  "Preview and match status follow capture until deliberate source re-entry."
  (emacsvox-test--with-aural-tools
    (let ((source (generate-new-buffer " *aural-captured-override*"))
          (emacsvox-aural-session-rules
           '((:id first-only :match (:role heading :level 1)
              :render (:content (:voice default)))))
          manager proposed)
      (unwind-protect
          (save-window-excursion
            (with-current-buffer source
              (insert "First\nSecond\n")
              (put-text-property 1 6 emacsvox-aural-facts-property
                                 '(:role heading :level 1 :content "First"))
              (put-text-property 7 13 emacsvox-aural-facts-property
                                 '(:role heading :level 2 :content "Second"))
              (goto-char 1)
              (setq manager (emacsvox-aural-list-overrides)))
            (with-current-buffer source (goto-char 7))
            (with-current-buffer manager
              (emacsvox-aural-overrides-refresh)
              (should (equal (aref (cadar tabulated-list-entries) 5) "matches here"))
              (goto-char (point-min))
              (cl-letf (((symbol-function 'emacsvox-aural-preview-play-plan)
                         (lambda (plan) (setq proposed plan))))
                (emacsvox-aural-overrides-preview))
              (should (equal (plist-get (emacsvox-aural-concrete-plan-facts proposed)
                                        :content) "First")))
            (with-current-buffer source
              (should (= (point) 7))
              (emacsvox-aural-list-overrides))
            (with-current-buffer manager
              (should (= (plist-get (emacsvox-aural-input-facts
                                      (emacsvox-aural-overrides--current-input)) :level) 2)))
            (with-current-buffer source (insert "changed"))
            (with-current-buffer manager
              (should-not (emacsvox-aural-overrides--current-input))
              (should-error (emacsvox-aural-overrides-preview) :type 'user-error)))
        (when (buffer-live-p source) (kill-buffer source))
        (when (buffer-live-p manager) (kill-buffer manager))))))

(ert-deftest emacsvox-aural-overrides-preview-resolves-complete-cascade ()
  "Override preview includes matching base-scheme and override behavior."
  (emacsvox-test--with-aural-tools
    (let ((source (generate-new-buffer " *aural-override-preview*"))
          played)
      (unwind-protect
          (progn
            (emacsvox-aural-register-scheme
             '(:schema-version 1
               :id preview-base
               :summary "Preview base"
               :parent default
               :rules
               ((:id base-heading-label
                 :match (:role heading)
                 :render
                 (:before
                  ((:id base-label
                    :kind speech
                    :text "Base heading"))))))
             :source "test")
            (set 'emacsvox-aural-active-scheme 'preview-base)
            (setq
             emacsvox-aural-user-rules
             '((:id personal-heading-voice
                :match (:role heading)
                :render (:content (:voice bolden)))))
            (with-current-buffer source
              (insert
               (emacsvox-aural-prepare-text
                "Title"
                '(:role heading :content "Title")
                (emacsvox-aural-capture-context
                 'org 'navigation)))
              (goto-char (point-min)))
            (save-window-excursion
              (emacsvox-aural-list-overrides source)
              (with-current-buffer "*Aural Feedback Rules*"
                (cl-letf
                    (((symbol-function 'emacsvox-aural-preview-play-plan)
                      (lambda (plan) (setq played plan))))
                  (let ((plan (emacsvox-aural-overrides-preview)))
                    (should (eq plan played))
                    (should
                     (equal
                      (emacsvox-aural-concrete-action-text
                       (car
                        (emacsvox-aural-concrete-plan-before plan)))
                      "Base heading"))
                    (should
                     (eq
                      (emacsvox-aural-concrete-content-voice-request
                       (emacsvox-aural-concrete-plan-content plan))
                      'bolden)))))))
        (when (get-buffer "*Aural Feedback Rules*")
          (kill-buffer "*Aural Feedback Rules*"))
        (kill-buffer source)))))

(ert-deftest emacsvox-aural-overrides-personal-delete-is-atomic ()
  "Personal removal persists, and a persistence failure restores the rule."
  (emacsvox-test--with-aural-tools
    (let ((source (generate-new-buffer " *aural-override-delete*"))
          saved)
      (unwind-protect
          (progn
            (setq
             emacsvox-aural-user-rules
             '((:id persistent-heading
                :match (:role heading)
                :render (:content (:voice bolden)))))
            (save-window-excursion
              (emacsvox-aural-list-overrides source)
              (with-current-buffer "*Aural Feedback Rules*"
                (emacsvox-aural-ui-goto-row
                 '(personal persistent-heading))
                (cl-letf
                    (((symbol-function 'yes-or-no-p)
                      (lambda (&rest _) t))
                     ((symbol-function 'emacsvox-aural-save-user-data)
                      (lambda (&rest _)
                        (error "simulated save failure"))))
                  (should-error
                   (emacsvox-aural-overrides-delete)
                   :type 'error))
                (should
                 (eq
                  (plist-get (car emacsvox-aural-user-rules) :id)
                  'persistent-heading))
                (cl-letf
                    (((symbol-function 'yes-or-no-p)
                      (lambda (&rest _) t))
                     ((symbol-function 'emacsvox-aural-save-user-data)
                      (lambda (&rest _) (setq saved t)))
                     ((symbol-function 'tts-speak) #'ignore))
                  (emacsvox-aural-overrides-delete))
                (should saved)
                (should-not emacsvox-aural-user-rules))))
        (when (get-buffer "*Aural Feedback Rules*")
          (kill-buffer "*Aural Feedback Rules*"))
        (kill-buffer source)))))

(ert-deftest emacsvox-aural-editor-opens-the-selected-override-rule ()
  "The manager-facing editor entry point preserves the selected rule."
  (emacsvox-test--with-aural-tools
    (let ((source (generate-new-buffer " *aural-override-editor*")))
      (unwind-protect
          (progn
            (setq
             emacsvox-aural-session-rules
             '((:id first
                :match (:role heading)
                :render (:content (:voice bolden)))
               (:id second
                :match (:role paragraph)
                :render (:content (:voice smoothen)))))
            (save-window-excursion
              (let ((buffer
                     (emacsvox-aural-editor-open-rule
                      'session 'second source)))
                (with-current-buffer buffer
                  (should (eq emacsvox-aural-editor--panel-rule 'second))
                  (should (equal (get-text-property (point) 'emacsvox-aural-editor--field)
                                 '(field (:match))))
                  (should
                   (= 1
                      (get-text-property
                       (point)
                       emacsvox-aural-editor-rule-index-property)))))))
        (when (get-buffer "*Aural Editor: session*")
          (kill-buffer "*Aural Editor: session*"))
        (kill-buffer source)))))

(ert-deftest emacsvox-aural-tools-earcon-remap-selects-one-exact-phase ()
  "Multiple earcons are distinguished by phase, action, and source."
  (let* ((before
          (emacsvox-aural--make-concrete-action
           :id 'open-cue :kind 'cue :cue 'open-object
           :source 'open-rule))
         (after
          (emacsvox-aural--make-concrete-action
           :id 'mark-cue :kind 'cue :cue 'mark-object
           :source 'mark-rule))
         (concrete
          (emacsvox-aural--make-concrete-plan
           :before (list before)
           :after (list after)))
         choice)
    (cl-letf
        (((symbol-function 'completing-read)
          (lambda (_prompt collection &rest _)
            (cl-find-if
             (lambda (candidate)
               (string-prefix-p "After position" candidate))
             collection))))
      (setq choice
            (emacsvox-aural-tools--earcon-remap-choice concrete)))
    (should (eq (plist-get choice :phase) 'after))
    (should (eq (plist-get choice :action) after))))

(ert-deftest emacsvox-aural-tools-earcon-remap-rejects-duplicate-action-id ()
  "An ambiguous remove-by-ID operation is never described as exact."
  (let* ((first
          (emacsvox-aural--make-concrete-action
           :id 'shared-cue :kind 'cue :cue 'item :anchor 'object))
         (second
          (emacsvox-aural--make-concrete-action
           :id 'shared-cue :kind 'cue :cue 'button :anchor 'object))
         (concrete
          (emacsvox-aural--make-concrete-plan
           :before (list first second))))
    (should-error
     (emacsvox-aural-tools--validate-earcon-remap-choice
      (list :phase 'before :action first)
      concrete)
     :type 'user-error)))

(ert-deftest emacsvox-aural-tools-earcon-replacement-preview-is-cue-only ()
  "A replacement resolves through the active pack and bypasses speech."
  (emacsvox-test--with-aural-tools
    (let (played)
      (cl-letf
          (((symbol-function 'emacsvox-aural-preview-play-cues)
            (lambda (cues) (setq played cues))))
        (let ((result
               (emacsvox-aural-tools--preview-replacement-earcon
                '(:id replacement :kind cue :cue button :anchor object)
                '(:role filesystem-entry)
                '(:module dired :occasion navigation))))
          (should (eq result (car played)))
          (should
           (eq
            (emacsvox-aural-concrete-action-cue result)
            'button))
          (should
           (string-suffix-p
            "/button.ogg"
            (emacsvox-aural-concrete-action-resource result))))))))

(ert-deftest emacsvox-aural-tools-earcon-remap-prefills-exact-action-rule ()
  "The earcon wizard replaces one anchored action without freezing its phase."
  (emacsvox-test--with-aural-tools
    (let* ((source (generate-new-buffer " *aural-earcon-remap-source*"))
           (action
            (emacsvox-aural--make-concrete-action
             :id 'directory-cue
             :kind 'cue
             :cue 'item
             :resource "/tmp/item.ogg"
             :sample-id 'item
             :source 'dired-directory-rule
             :anchor 'object
             :requested-volume 0.6
             :requested-space '(:balance -0.2)))
           (concrete
            (emacsvox-aural--make-concrete-plan
             :before (list action)))
           prepared
           previewed
           auditions
           spoken)
      (unwind-protect
          (cl-letf
              (((symbol-function
                 'emacsvox-aural-tools--remap-source-input)
                (lambda (&optional _record _component)
                  (list
                   :source source
                   :facts
                   '(:role filesystem-entry
                     :entry-kind directory
                     :events (state-changed))
                   :context
                   '(:module dired
                     :mode dired-mode
                     :occasion state-change)
                   :concrete concrete)))
               ((symbol-function 'completing-read)
                (lambda (prompt &rest _)
                  (cond
                   ((string-prefix-p "Change " prompt) "replace it")
                   ((string-prefix-p "Keep this " prompt)
                    "always (personal)")
                   ((string-prefix-p "Replacement " prompt) "button")
                   (t (ert-fail (format "Unexpected prompt: %s" prompt))))))
               ((symbol-function 'emacsvox-aural-preview-play-cues)
                (lambda (cues)
                  (push cues auditions)))
               ((symbol-function
                 'emacsvox-aural-tools--preview-replacement-earcon)
                (lambda (data facts context)
                  (setq previewed (list data facts context))))
               ((symbol-function
                 'emacsvox-aural-editor-open-prefilled-rule)
                (lambda (scope rule source-buffer)
                  (setq prepared (list scope rule source-buffer))))
               ((symbol-function 'tts-speak)
                (lambda (text) (setq spoken text))))
            (emacsvox-aural-remap-earcon-at-point)
            (should
             (string-prefix-p
              "Prepared personal before-earcon override"
              spoken))
            (should
             (equal
              prepared
              (list
               'personal
               '(:id
                 personal-remap-dired-filesystem-entry-event-state-changed-occasion-state-change-entry-kind-directory-earcon-before-directory-cue
                 :match
                 (:role filesystem-entry
                  :entry-kind directory
                  :module dired
                  :events (state-changed)
                  :occasion state-change)
                 :render
                 (:before
                  (:anchor object
                   :remove (directory-cue)
                   :prepend
                   ((:id directory-cue
                     :kind cue
                     :cue button
                     :anchor object
                     :volume 0.6
                     :space (:balance -0.2))))))
               source)))
            (should (equal auditions (list (list action))))
            (should
             (equal
              previewed
              (list
               '(:id directory-cue
                 :kind cue
                 :cue button
                 :anchor object
                 :volume 0.6
                 :space (:balance -0.2))
               '(:role filesystem-entry
                 :entry-kind directory
                 :events (state-changed))
               '(:module dired
                 :mode dired-mode
                 :occasion state-change))))
            (should
             (emacsvox-aural-compile-rule (cadr prepared) 'user))
            (let* ((base
                    (emacsvox-aural-compile-rule
                     '(:id base-directory-cue
                       :match
                       (:role filesystem-entry
                        :entry-kind directory
                        :module dired
                        :events (state-changed)
                        :occasion state-change)
                       :render
                       (:before
                        ((:id directory-cue
                          :kind cue
                          :cue item
                          :anchor object))))
                     'core))
                   (override
                    (emacsvox-aural-compile-rule
                     (cadr prepared) 'user))
                   (resolved
                    (emacsvox-aural-resolve
                     '(:role filesystem-entry
                       :entry-kind directory
                       :events (state-changed))
                     '(:module dired :occasion state-change)
                     (list base override)
                     'object))
                   (actions
                    (emacsvox-aural-render-plan-before resolved)))
              (should (= (length actions) 1))
              (should
               (eq (emacsvox-aural-action-cue (car actions)) 'button))))
        (kill-buffer source)))))

(ert-deftest emacsvox-aural-tools-earcon-remap-can-suppress-one-action ()
  "Suppressing an earcon removes only its exact ID at its frozen anchor."
  (emacsvox-test--with-aural-tools
    (let* ((source (generate-new-buffer " *aural-earcon-suppress-source*"))
           (action
            (emacsvox-aural--make-concrete-action
             :id 'marked-cue
             :kind 'cue
             :cue 'mark-object
             :resource "/tmp/mark.ogg"
             :sample-id 'mark
             :source 'dired-mark-rule
             :anchor 'transition))
           (concrete
            (emacsvox-aural--make-concrete-plan
             :after (list action)))
           prepared
           spoken)
      (unwind-protect
          (cl-letf
              (((symbol-function
                 'emacsvox-aural-tools--remap-source-input)
                (lambda (&optional _record _component)
                  (list
                   :source source
                   :facts
                   '(:role filesystem-entry
                     :states (marked)
                     :events (state-changed))
                   :context
                   '(:module dired :occasion state-change)
                   :concrete concrete)))
               ((symbol-function 'completing-read)
                (lambda (prompt &rest _)
                  (if (string-prefix-p "Change " prompt)
                      "suppress it"
                    "this Emacs session")))
               ((symbol-function 'emacsvox-aural-preview-play-cues)
                #'ignore)
               ((symbol-function
                 'emacsvox-aural-editor-open-prefilled-rule)
                (lambda (scope rule source-buffer)
                  (setq prepared (list scope rule source-buffer))))
               ((symbol-function 'tts-speak)
                (lambda (text) (setq spoken text))))
            (emacsvox-aural-remap-earcon-at-point)
            (should
             (string-prefix-p
              "Prepared session after-earcon override"
              spoken))
            (should
             (equal
              prepared
              (list
               'session
               '(:id
                 session-remap-dired-filesystem-entry-marked-event-state-changed-occasion-state-change-earcon-after-marked-cue
                 :match
                 (:role filesystem-entry
                  :states (marked)
                  :module dired
                  :events (state-changed)
                  :occasion state-change)
                 :render
                 (:after
                  (:anchor transition :remove (marked-cue))))
               source)))
            (should
             (emacsvox-aural-compile-rule (cadr prepared) 'user)))
        (kill-buffer source)))))

(ert-deftest emacsvox-aural-tools-earcon-remap-can-restore-generated-rule ()
  "Restoration targets the same stable scope-specific generated rule."
  (emacsvox-test--with-aural-tools
    (let* ((action
            (emacsvox-aural--make-concrete-action
             :id 'directory-cue
             :kind 'cue
             :cue 'button
             :resource "/tmp/button.ogg"
             :sample-id 'button
             :anchor 'object))
           (concrete
            (emacsvox-aural--make-concrete-plan
             :before (list action)))
           removed
           spoken)
      (cl-letf
          (((symbol-function
             'emacsvox-aural-tools--remap-source-input)
            (lambda (&optional _record _component)
              (list
               :facts
               '(:role filesystem-entry :entry-kind directory)
               :context
               '(:module dired :occasion navigation)
               :concrete concrete)))
           ((symbol-function 'completing-read)
            (lambda (prompt &rest _)
              (if (string-prefix-p "Change " prompt)
                  "restore inherited behavior"
                "this Emacs session")))
           ((symbol-function 'emacsvox-aural-preview-play-cues)
            #'ignore)
           ((symbol-function
             'emacsvox-aural-editor-open-without-rule)
            (lambda (scope rule-id source)
              (setq removed (list scope rule-id source))))
           ((symbol-function 'tts-speak)
            (lambda (text) (setq spoken text))))
        (emacsvox-aural-remap-earcon-at-point))
      (should
       (equal
        spoken
        (concat
         "Prepared removal of session earcon override; "
         "press w to restore inherited behavior")))
      (should
       (equal
        removed
        '(session
          session-remap-dired-filesystem-entry-occasion-navigation-entry-kind-directory-earcon-before-directory-cue
          nil))))))

(ert-deftest emacsvox-aural-editor-prefilled-rule-is-dirty-and-selected ()
  "A point remap replaces its stable draft and selects it for review."
  (emacsvox-test--with-aural-tools
    (let* ((name "*Aural Editor: session*")
           (buffer (get-buffer-create name))
           (source (generate-new-buffer " *aural-remap-editor-source*"))
           (old
            '(:id session-remap-dired-directory-voice
              :match (:module dired)
              :render (:content (:voice bolden))))
           (new
            '(:id session-remap-dired-directory-voice
              :match (:module dired :role filesystem-entry)
              :render (:content (:voice animate)))))
      (unwind-protect
          (progn
            (with-current-buffer buffer
              (emacsvox-aural-scheme-editor-mode)
              (setq
               emacsvox-aural-editor-scope 'session
               emacsvox-aural-editor-rules (list old)
               emacsvox-aural-editor-dirty nil))
            (cl-letf
                (((symbol-function 'emacsvox-edit-aural-rules)
                  (lambda (&rest _) buffer)))
              (should
               (eq
                (emacsvox-aural-editor-open-prefilled-rule
                 'session new source)
                buffer)))
            (with-current-buffer buffer
              (should emacsvox-aural-editor-dirty)
              (should (equal emacsvox-aural-editor-rules (list new)))
              (should
               (= (emacsvox-aural-editor--index-at-point) 0))))
        (kill-buffer buffer)
        (kill-buffer source)))))

(ert-deftest emacsvox-aural-editor-remap-removal-restores-inheritance-unsaved ()
  "Removing a generated remap opens as a reviewable unsaved deletion."
  (emacsvox-test--with-aural-tools
    (let* ((name "*Aural Editor: session*")
           (buffer (get-buffer-create name))
           (source
            (generate-new-buffer " *aural-remap-removal-source*"))
           (keep
            '(:id keep-rule
              :match (:module dired)
              :render (:content (:voice bolden))))
           (remove
            '(:id session-remap-dired-item-earcon-before-item-cue
              :match (:module dired :role filesystem-entry)
              :render (:before (:remove (item-cue))))))
      (unwind-protect
          (progn
            (with-current-buffer buffer
              (emacsvox-aural-scheme-editor-mode)
              (setq
               emacsvox-aural-editor-scope 'session
               emacsvox-aural-editor-rules (list keep remove)
               emacsvox-aural-editor-dirty nil))
            (cl-letf
                (((symbol-function 'emacsvox-edit-aural-rules)
                  (lambda (&rest _) buffer)))
              (should
               (eq
                (emacsvox-aural-editor-open-without-rule
                 'session
                 'session-remap-dired-item-earcon-before-item-cue
                 source)
                buffer)))
            (with-current-buffer buffer
              (should emacsvox-aural-editor-dirty)
              (should (equal emacsvox-aural-editor-rules (list keep)))))
        (kill-buffer buffer)
        (kill-buffer source)))))

(ert-deftest emacsvox-aural-tools-recent-feedback-navigation-retains-voices ()
  "Content navigation keeps each voice while labels use the reading default."
  (emacsvox-test--with-aural-tools
    (let* ((first (emacsvox-aural--make-concrete-content
                   :text "Hello " :speak t :voice-request 'bolden
                   :voice-command "[[logical_voice bolden]]"
                   :voice-style '(:average-pitch 3)))
           (second (emacsvox-aural--make-concrete-content
                    :text "world" :speak t :voice-request 'lighten
                    :voice-command "[[logical_voice lighten]]"
                    :voice-style '(:echo 4)))
           (plans (mapcar
                   (lambda (content)
                     (emacsvox-aural--make-concrete-plan
                      :content content
                      :context '(:module shell :occasion navigation)))
                   (list first second)))
           (record (emacsvox-aural--make-presentation-record
                    :id 1 :plan (car plans) :plans plans
                    :queued-at (seconds-to-time 100)))
           spoken)
      (with-temp-buffer
        (emacsvox-aural-recent-feedback-mode)
        (setq tabulated-list-entries
              (list (emacsvox-aural-recent-feedback--entry record)))
        (tabulated-list-print)
        (emacsvox-aural-ui-goto-row 1)
        (cl-letf (((symbol-function 'tts-speak)
                   (lambda (text) (setq spoken text)))
                  ((symbol-function 'emacsvox-icon) #'ignore))
          (dolist (value-first '(nil t))
            (emacsvox-aural-ui-speak-current-cell value-first)
            (should (emacsvox-aural-prepared-text-p spoken))
            (dolist (pair `(("Hello" . ,first) ("world" . ,second)))
              (let* ((start (string-match (car pair) spoken))
                     (plan (emacsvox-aural-concrete-plan-at start spoken))
                     (content (emacsvox-aural-concrete-plan-content plan)))
                (should (equal (emacsvox-aural-concrete-content-voice-request content)
                               (emacsvox-aural-concrete-content-voice-request (cdr pair))))
                (should (equal (emacsvox-aural-concrete-content-voice-style content)
                               (emacsvox-aural-concrete-content-voice-style (cdr pair))))
                (should
                 (equal
                  (mapcar #'emacsvox-aural-concrete-action-cue
                          (emacsvox-aural-concrete-plan-before plan))
                  (and value-first (equal (car pair) "Hello")
                       '(select-object))))
                (should-not (emacsvox-aural-concrete-plan-after plan))))
            (should
             (eq (emacsvox-aural-concrete-content-voice-request
                  (emacsvox-aural-concrete-plan-content
                   (emacsvox-aural-concrete-plan-at
                    (string-match "Content" spoken) spoken)))
                 'default)))
          (emacsvox-aural-ui-next-column)
          (should-not (get-text-property
                       0 'emacsvox-aural-recent-feedback-voice spoken)))
        (should (equal (emacsvox-aural-concrete-content-text first) "Hello "))
        (should (equal (emacsvox-aural-concrete-content-text second) "world"))))))

(ert-deftest emacsvox-aural-tools-recent-feedback-navigation-cues-once ()
  "Voice changes, cleaned whitespace, and truncation do not repeat UI cues."
  (emacsvox-test--with-aural-tools
    (let* ((plans
            (mapcar
             (lambda (entry)
               (emacsvox-aural--make-concrete-plan
                :content
                (emacsvox-aural--make-concrete-content
                 :text (car entry) :speak t :voice-request (cdr entry))))
             '(("UniFi controller, " . lighten)
               ("Network device has recorded another event near the front door. More details follow."
                . bolden))))
           (record (emacsvox-aural--make-presentation-record
                    :id 1 :plan (car plans) :plans plans
                    :queued-at (seconds-to-time 100))))
      (with-temp-buffer
        (emacsvox-aural-recent-feedback-mode)
        (setq tabulated-list-entries
              (list (emacsvox-aural-recent-feedback--entry record)))
        (tabulated-list-print)
        (emacsvox-aural-ui-goto-row 1)
        (dolist (emacsvox-use-icons '(t nil))
          (dolist (value-first '(nil t))
            (let (spoken cues speech)
              (cl-letf
                  (((symbol-function 'tts-speak)
                    (lambda (text) (setq spoken text)))
                   ((symbol-function 'emacsvox-queue-resource)
                    (lambda (resource) (push resource cues)))
                   ((symbol-function 'tts-voice-reset-code)
                    (lambda () "RESET"))
                   ((symbol-function 'tts--protocol-queue-code) #'ignore)
                   ((symbol-function 'tts--protocol-queue-text)
                    (lambda (text) (push text speech)))
                   ((symbol-function 'tts--protocol-silence) #'ignore))
                (emacsvox-aural-ui-speak-current-cell value-first)
                (should (string-match-p "\\.\\.\\." spoken))
                (with-temp-buffer
                  (insert spoken)
                  (tts-audio-format (point-min) (point-max))))
              (should
               (equal cues
                      (and emacsvox-use-icons
                           (list (car (emacsvox-aural--resolve-cue
                                       'select-object 'chimes))))))
              (should (equal (apply #'concat (nreverse speech))
                             (substring-no-properties spoken))))))))))

(ert-deftest emacsvox-aural-tools-recent-feedback-browses-frozen-output ()
  "Recent feedback exposes exact records for explanation and audition."
  (emacsvox-test--with-aural-tools
    (let* ((source (generate-new-buffer " *aural-feedback-source*"))
           (source-name (buffer-name source))
           (render
            (emacsvox-aural--make-render-plan
             :content
             (emacsvox-aural--make-content-style :voice 'bolden)))
           (cue
            (emacsvox-aural--make-concrete-action
             :id 'directory-cue
             :kind 'cue
             :cue 'item
             :resource "/tmp/item.ogg"
             :sample-id 'item-sample))
           (old-plan
            (emacsvox-aural--make-concrete-plan
             :content
             (emacsvox-aural--make-concrete-content
              :text "Documents"
              :speak t
              :voice-request 'lighten)
             :facts
             '(:role filesystem-entry :entry-kind directory)
             :context
             '(:module dired :mode dired-mode
               :mode-lineage (dired-mode) :occasion navigation)
             :source-plan render
             :degradations nil
             :rule-provenance nil))
           (new-plan
            (emacsvox-aural--make-concrete-plan
             :before (list cue)
             :content
             (emacsvox-aural--make-concrete-content
              :text "Network"
              :speak t
              :voice-request 'bolden)
             :facts
             '(:role filesystem-entry :entry-kind directory)
             :context
             '(:module dired :mode dired-mode
               :mode-lineage (dired-mode) :occasion navigation)
             :source-plan render
             :degradations '((:reason unsupported-space))
             :rule-provenance
             '((:id directory-rule
                :semantic-matches
                ((:kind role :selected object :actual filesystem-entry
                  :distance 1))))))
           (old-record
            (emacsvox-aural--make-presentation-record
             :id 1
             :queued-at (seconds-to-time 100)
             :plan old-plan
             :source-buffer-name source-name
             :source-position 1))
           (new-record
            (emacsvox-aural--make-presentation-record
             :id 2
             :queued-at (seconds-to-time 200)
             :plan new-plan
             :source-buffer-name source-name
             :source-position 2))
           spoken explained replayed auditioned remapped remapped-earcon)
      (setq
       emacsvox-aural-presentation-history
       (list new-record old-record))
      (unwind-protect
          (save-window-excursion
            (with-current-buffer source
              (emacsvox-aural-list-recent-feedback))
            (with-current-buffer "*Recent Aural Feedback*"
              (should
               (derived-mode-p 'emacsvox-aural-recent-feedback-mode))
              (should (eq emacsvox-aural-ui-source-buffer source))
              (should
               (equal
                (mapcar #'car tabulated-list-entries)
                '(2 1)))
              (should (= (tabulated-list-get-id) 2))
              (should
               (eq
                (key-binding (kbd "RET"))
                #'emacsvox-aural-recent-feedback-explain))
              (should
               (eq
                (key-binding (kbd "P"))
                #'emacsvox-aural-recent-feedback-replay))
              (should
               (eq
                (key-binding (kbd "p"))
                #'emacsvox-aural-ui-previous-row))
              (should
               (eq
                (key-binding (kbd "c"))
                #'emacsvox-aural-recent-feedback-audition-cues))
              (should
               (eq
                (key-binding (kbd "R"))
                #'emacsvox-aural-recent-feedback-remap-earcon))
              (should
               (eq
                (key-binding (kbd "i"))
                #'emacsvox-aural-toggle-interface-history-recording))
              (should
               (eq
                (key-binding (kbd "L"))
                #'emacsvox-aural-set-history-limit))
              (cl-letf
                  (((symbol-function 'tts-speak)
                    (lambda (text) (setq spoken text))))
                (emacsvox-aural-recent-feedback-speak-current))
              (dolist
                  (detail
                   '("Network"
                     "filesystem entry"
                     "Voice bolden"
                     "Earcons item"
                     "1 degradation"
                     "1 semantic fallback"))
                (should (string-match-p detail spoken)))
              (cl-letf
                  (((symbol-function
                     'emacsvox-aural-feedback-details)
                    (lambda (record)
                      (setq explained (emacsvox-aural-explain-record record))))
                   ((symbol-function 'emacsvox-aural-replay--play)
                    (lambda (record) (setq replayed record)))
                   ((symbol-function 'emacsvox-aural-preview-play-cues)
                    (lambda (cues) (setq auditioned cues)))
                   ((symbol-function
                     'emacsvox-aural-remap-voice-at-point)
                    (lambda (&optional record)
                      (setq remapped record)))
                   ((symbol-function
                     'emacsvox-aural-remap-earcon-at-point)
                    (lambda (&optional record)
                      (setq remapped-earcon record))))
                (emacsvox-aural-recent-feedback-explain)
                (should
                 (eq
                  (emacsvox-aural-explanation-basis explained)
                  'exact-queued))
                (should
                 (= (emacsvox-aural-explanation-presentation-id explained)
                    2))
                (emacsvox-aural-recent-feedback-replay)
                (should (eq replayed new-record))
                (emacsvox-aural-recent-feedback-audition-cues)
                (should (equal auditioned (list cue)))
                (emacsvox-aural-recent-feedback-remap-voice)
                (should (eq remapped new-record))
                (emacsvox-aural-recent-feedback-remap-earcon)
                (should (eq remapped-earcon new-record)))
              (cl-letf
                  (((symbol-function 'tts-speak)
                    (lambda (text) (setq spoken text))))
                (should
                 (emacsvox-aural-toggle-interface-history-recording))
                (should
                 (equal spoken
                        "Aural interface history recording on"))
                (should-not
                 (emacsvox-aural-toggle-interface-history-recording))
                (should
                 (equal spoken
                        "Aural interface history recording off"))
                (should (= (emacsvox-aural-set-history-limit 1) 1))
                (should (= (length emacsvox-aural-presentation-history) 1))
                (should (= (emacsvox-aural-set-history-limit 250) 250))
                (should
                 (= emacsvox-aural-presentation-history-limit 250)))))
        (when (get-buffer "*Recent Aural Feedback*")
          (kill-buffer "*Recent Aural Feedback*"))
        (kill-buffer source)))))

(ert-deftest emacsvox-aural-tools-history-limit-refreshes-other-browsers ()
  "Drop expired rows and keep the selected surviving cell in an open browser."
  (dolist (set-limit (list #'emacsvox-aural-set-history-limit
                           (lambda (limit)
                             (setopt emacsvox-aural-presentation-history-limit limit))))
    (emacsvox-test--with-aural-tools
      (cl-letf (((get 'emacsvox-aural-presentation-history-limit 'custom-check-value) nil))
        (dolist (text '("Old passage" "Middle passage" "New passage"))
          (emacsvox-aural-record-presentation
           (emacsvox-aural--make-concrete-plan
            :content (emacsvox-aural--make-concrete-content :speak t :text text))))
        (with-temp-buffer
          (emacsvox-aural-recent-feedback-mode)
          (emacsvox-aural-recent-feedback-refresh)
          (should (string-search "Old passage" (buffer-string)))
          (should (emacsvox-aural-ui-goto-row 2))
          (emacsvox-aural-ui-goto-tabulated-column 2)
          (with-temp-buffer (funcall set-limit 2))
          (should (equal (mapcar #'car tabulated-list-entries) '(3 2)))
          (should-not (string-search "Old passage" (buffer-string)))
          (should (= (tabulated-list-get-id) 2))
          (should (= (emacsvox-aural-ui-tabulated-column-index) 2))
          (with-temp-buffer (funcall set-limit 0))
          (should-not emacsvox-aural-presentation-history)
          (should-not tabulated-list-entries)
          (should (zerop (buffer-size)))
          (dolist (key '("SPC" "." "P"))
            (should-error (call-interactively (key-binding (kbd key))) :type 'user-error)))))))

(ert-deftest emacsvox-aural-tools-historical-remappers-require-source-identity ()
  "Both remappers accept original identity, including renames, and reject reuse."
  (dolist (state '(replaced original renamed missing-identity))
    (emacsvox-test--with-aural-tools
      (let ((source (generate-new-buffer " *aural-history-identity*"))
            (emacsvox-aural-session-rules
             '((:id heading-cue :match (:role heading)
                :render (:before ((:id cue :kind cue :cue item))))))
            record choices targets)
        (unwind-protect
            (progn
              (with-current-buffer source
                (insert "Old") (goto-char 1)
                (let* ((facts '(:role heading :level 1 :content "Old"))
                       (context (emacsvox-aural-capture-context))
                       (plan (emacsvox-aural-compile-plan
                              (emacsvox-aural-resolve-active facts context) facts context)))
                  (emacsvox-aural-record-presentation plan)
                  (setq record (emacsvox-aural-last-presentation))))
              (pcase state
                ('renamed (with-current-buffer source
                            (rename-buffer (generate-new-buffer-name " *aural-renamed*"))))
                ('replaced (let ((name (buffer-name source)))
                             (kill-buffer source)
                             (setq source (get-buffer-create name))))
                ('missing-identity
                 (setf (emacsvox-aural-concrete-plan-context
                        (emacsvox-aural-presentation-record-plan record))
                       (plist-put
                        (emacsvox-aural-concrete-plan-context
                         (emacsvox-aural-presentation-record-plan record))
                        :source-buffer-id nil))))
              (with-current-buffer source
                (cl-letf (((symbol-function 'tts-speak) #'ignore)
                          ((symbol-function 'emacsvox-aural-preview-play-cues) #'ignore)
                          ((symbol-function 'completing-read)
                           (lambda (prompt collection &rest _)
                             (cond ((string-prefix-p "Keep" prompt)
                                    (push collection choices) "this Emacs session")
                                   ((string-prefix-p "Change" prompt) "suppress it")
                                   (t "default"))))
                          ((symbol-function 'emacsvox-aural-editor-open-prefilled-rule)
                           (lambda (_scope _rule target) (push target targets))))
                  (emacsvox-aural-remap-voice-at-point record)
                  (emacsvox-aural-remap-earcon-at-point record)))
              (should (= (length choices) 2))
              (dolist (offered choices)
                (should (eq (not (null (member "this buffer" offered)))
                            (not (null (memq state '(original renamed)))))))
              (dolist (target targets)
                (should (eq target (and (memq state '(original renamed)) source)))))
          (when (buffer-live-p source) (kill-buffer source)))))))

(ert-deftest emacsvox-aural-tools-record-remap-requires-matching-source ()
  "Historical remapping never guesses a live buffer from a retained name."
  (emacsvox-test--with-aural-tools
    (let* ((source (generate-new-buffer " *aural-record-source*"))
           (plan
            (emacsvox-aural--make-concrete-plan
             :content
             (emacsvox-aural--make-concrete-content
              :text "Network" :speak t :voice-request 'bolden)
             :facts
             '(:role filesystem-entry :entry-kind directory)
             :context (with-current-buffer source
                        (emacsvox-aural-capture-context 'dired))
             :source-plan
             (emacsvox-aural--make-render-plan
              :content
              (emacsvox-aural--make-content-style :voice 'bolden))))
           (record
            (emacsvox-aural--make-presentation-record
             :id 1
             :queued-at (current-time)
             :plan plan
             :source-buffer-name (buffer-name source))))
      (unwind-protect
          (progn
            (with-current-buffer source
              (should
               (eq
                (plist-get
                 (emacsvox-aural-tools--remap-source-input record)
                 :source)
                source)))
            (with-temp-buffer
              (should-not
               (plist-get
                (emacsvox-aural-tools--remap-source-input record)
                :source)))
            (let (choices)
              (cl-letf
                  (((symbol-function 'completing-read)
                    (lambda (_prompt collection &rest _)
                      (setq choices collection)
                      "always (personal)")))
                (should
                 (eq
                  (emacsvox-aural-tools--voice-remap-scope nil)
                  'personal)))
              (should-not (member "this buffer" choices))))
        (kill-buffer source)))))

(ert-deftest emacsvox-aural-tools-recent-feedback-reports-empty-history ()
  "Opening recent feedback explains when no record is retained."
  (emacsvox-test--with-aural-tools
    (should-error
     (emacsvox-aural-list-recent-feedback)
     :type 'user-error)))

(ert-deftest emacsvox-aural-tools-recent-feedback-describes-tone-only-output ()
  "Recent feedback recognizes a tone as audible action-only output."
  (let* ((tone
          (emacsvox-aural--make-concrete-action
           :id 'empty
           :kind 'tone
           :tone 'line-empty
           :pitch 130.8
           :duration 150
           :force t))
         (plan
          (emacsvox-aural--make-concrete-plan
           :before (list tone)
           :content
           (emacsvox-aural--make-concrete-content
            :text nil :speak nil)))
         (record
          (emacsvox-aural--make-presentation-record
           :id 1
           :queued-at (current-time)
           :plan plan)))
    (should
     (equal
      (emacsvox-aural-recent-feedback--content record)
      "Tone: line empty"))))

(ert-deftest emacsvox-aural-tools-recent-feedback-replay-does-not-record ()
  "Single and grouped replays leave history intact, even with UI recording on."
  (emacsvox-test--with-aural-tools
    (dolist (grouped '(nil t))
      (dolist (emacsvox-aural-history-record-interface-presentations '(nil t))
        (let* ((plan (emacsvox-aural--make-concrete-plan
                      :content (emacsvox-aural--make-concrete-content
                                :text "Retained" :speak t :voice-request 'bolden)
                      :context '(:module shell :presentation-transaction-id 7)))
               (record (emacsvox-aural--make-presentation-record
                        :id 1 :plan plan
                        :plans (if grouped (list plan plan) (list plan))
                        :transaction-id (and grouped 7)))
               (emacsvox-aural-presentation-history (list record))
               (emacsvox-aural--presentation-sequence 1)
               (original-history emacsvox-aural-presentation-history)
               queued)
          (cl-letf
              (((symbol-function 'emacsvox-aural-recent-feedback--record)
                (lambda (&optional _) record))
               ((symbol-function 'emacsvox-aural-replay--play)
                (lambda (value)
                  (should (eq value record))
                  (should emacsvox-aural--history-recording-inhibited)
                  (dolist (run (emacsvox-aural-presentation-record-runs value))
                    (push (car run) queued)
                    (apply #'emacsvox-aural-record-presentation run))))
               ((symbol-function 'emacsvox-aural-recent-feedback-refresh) #'ignore)
               ((symbol-function 'emacsvox-aural-preview-message) #'ignore))
            (dotimes (_ 2) (emacsvox-aural-recent-feedback-replay)))
          (should (= (length queued) (if grouped 4 2)))
          (should (eq emacsvox-aural-presentation-history original-history))
          (should (= emacsvox-aural--presentation-sequence 1))
          (should-not (plist-get (emacsvox-aural-concrete-plan-context plan)
                                 :history-recording-inhibited))
          (emacsvox-aural-record-presentation plan)
          (should (= (length emacsvox-aural-presentation-history) 2)))))))

(ert-deftest emacsvox-aural-tools-recent-feedback-preserves-transaction-runs ()
  "Recent feedback summarizes and replays every frozen transaction run."
  (emacsvox-test--with-aural-tools
    (let* ((first
            (emacsvox-aural--make-concrete-plan
             :content
             (emacsvox-aural--make-concrete-content
              :text "First" :speak t :voice-request 'bolden)
             :context
             '(:occasion navigation :presentation-transaction-id 7)))
           (second
            (emacsvox-aural--make-concrete-plan
             :content
             (emacsvox-aural--make-concrete-content
              :text "Second" :speak t :voice-request 'animate)
             :context
             '(:occasion navigation :presentation-transaction-id 7)))
           (record
            (emacsvox-aural--make-presentation-record
             :id 1
             :queued-at (current-time)
             :plan first
             :plans (list first second)
             :pauses '(nil 0.1)
             :transaction-id 7))
           replayed replay-id)
      (should
       (equal
        (emacsvox-aural-recent-feedback--content record)
        "FirstSecond"))
      (should
       (equal
        (emacsvox-aural-recent-feedback--voice record)
        "2 voices"))
      (setq emacsvox-aural-presentation-history (list record))
      (cl-letf
          (((symbol-function 'emacsvox-aural-recent-feedback--record)
            (lambda (&optional _) record))
           ((symbol-function 'emacsvox-aural-replay--play)
            (lambda (value)
              (should (eq value record))
              (setq replayed (emacsvox-aural-presentation-record-runs value)
                    replay-id (emacsvox-aural-presentation-record-transaction-id value))))
           ((symbol-function 'emacsvox-aural-recent-feedback-refresh)
            #'ignore)
           ((symbol-function 'emacsvox-aural-preview-message)
            #'ignore))
        (emacsvox-aural-recent-feedback-replay))
      (should (= replay-id 7))
      (should
       (equal
        (mapcar #'cadr replayed)
        '("First" "Second")))
      (should
       (equal
        (mapcar (lambda (run) (nth 2 run)) replayed)
        '(nil 0.1))))))

(ert-deftest emacsvox-aural-tools-explain-and-preview-visual-faces ()
  "Point diagnosis and preview preserve ordered face compatibility context."
  (emacsvox-test--with-aural-tools
    (with-temp-buffer
      (insert
       (propertize
        "warning" 'face '(font-lock-warning-face bold)))
      (goto-char (point-min))
      (let ((context (emacsvox-aural-context-at-point)))
        (should
         (equal
          (plist-get context :legacy-faces)
          '(font-lock-warning-face bold)))
        (should
         (eq (plist-get context :legacy-face-source) 'face))
        (should
         (equal
          (mapcar
           (lambda (entry)
             (list
              (plist-get entry :face)
              (plist-get entry :source)
              (plist-get entry :property)))
           (plist-get context :legacy-face-provenance))
          '((font-lock-warning-face text-property face)
            (bold text-property face))))))
    (let* ((rule
            (emacsvox-aural-compile-rule
             '(:id warning-face
               :match (:legacy-face font-lock-warning-face)
               :render (:content (:voice bolden)))
             'user))
           (selector (emacsvox-aural-rule-selector rule))
           (input (emacsvox-aural-inspection-representative-input rule)))
      (should
       (equal
        (emacsvox-aural-describe-selector selector)
        "visual face font lock warning face"))
      (should
       (equal
        (plist-get (cadr input) :legacy-faces)
        '(font-lock-warning-face)))
      (should
       (string-match-p
        "visual face font lock warning face"
        (emacsvox-aural-concise-explanation nil (cadr input)))))))

(ert-deftest emacsvox-aural-tools-point-and-speech-face-capture-agree ()
  "Point diagnosis uses the authoritative source snapshot used by speech."
  (emacsvox-test--with-aural-tools
    (with-temp-buffer
      (insert
       (propertize
        "styled" 'font-lock-face "font-lock-keyword-face"))
      (let ((overlay (make-overlay (point-min) (point-max))))
        (overlay-put overlay 'priority 4)
        (overlay-put overlay 'face 'font-lock-warning-face)
        (goto-char (point-min))
        (let* ((snapshot (emacsvox-aural-capture-source-faces))
               (context (emacsvox-aural-context-at-point))
               (source
                (emacsvox-aural-source-substring
                 (point-min) (point-max))))
          (should
           (equal
            (plist-get context :legacy-face-provenance)
            snapshot))
          (should
           (equal
            (get-text-property
             0 emacsvox-aural-source-faces-property source)
            snapshot))
          (should
           (equal
            (plist-get context :legacy-faces)
            '(font-lock-warning-face font-lock-keyword-face))))))))

(ert-deftest emacsvox-aural-tools-validation-reports-rule-diagnostics ()
  "Validation reports ineffective rules, stable-ID ties, and disabled rules."
  (emacsvox-test--with-aural-tools
    (emacsvox-test--register-tools-scheme
     'diagnostics
     '((:id no-effect
        :match (:role heading)
        :render ())
       (:id tie-a
        :order 5
        :match (:role heading)
        :render (:content (:voice bolden)))
       (:id tie-b
        :order 5
        :match (:role heading)
        :render (:content (:voice lighten)))
       (:id parked
        :enabled nil
        :match (:role heading)
        :render (:content (:voice smoothen)))))
    (let ((report (emacsvox-aural-validate-scheme 'diagnostics)))
      (should (emacsvox-aural-validation-report-valid report))
      (should
       (equal
        (emacsvox-aural-validation-report-unreachable-rules report)
        '(no-effect)))
      (should
       (equal
        (emacsvox-aural-validation-report-ambiguous-ties report)
        '((tie-a . tie-b))))
      (should
       (equal
        (emacsvox-aural-validation-report-disabled-rules report)
        '(parked))))))

(ert-deftest emacsvox-aural-tools-validation-reports-semantic-diagnostics ()
  "Validation exposes deprecated aliases and fallback-shadow relationships."
  (let ((emacsvox-aural-semantic-registry
         (copy-hash-table emacsvox-aural-semantic-registry))
        (emacsvox-aural-semantic-alias-registry
         (copy-hash-table emacsvox-aural-semantic-alias-registry)))
    (emacsvox-aural-register-semantic
     'tools-general-event
     :kind 'event
     :summary "General event")
    (emacsvox-aural-register-semantic
     'tools-specific-event
     :kind 'event
     :summary "Specific event"
     :fallback 'tools-general-event)
    (emacsvox-aural-validate-registry)
    (emacsvox-test--with-aural-tools
      (emacsvox-test--register-tools-scheme
       'semantic-diagnostics
       '((:id general-event
          :match (:event tools-general-event)
          :render (:content (:voice bolden)))
         (:id specific-event
          :match (:event tools-specific-event)
          :render (:content (:voice lighten)))
         (:id deprecated-state
          :match (:role heading :state collapsed)
          :render (:content (:voice smoothen)))))
      (let* ((report
              (emacsvox-aural-validate-scheme
               'semantic-diagnostics))
             (diagnostics
              (emacsvox-aural-validation-report-semantic-diagnostics
               report)))
        (should (emacsvox-aural-validation-report-valid report))
        (should
         (cl-find
          'deprecated-alias diagnostics
          :key (lambda (entry) (plist-get entry :kind))))
        (should
         (cl-find
          'fallback-shadow diagnostics
          :key (lambda (entry) (plist-get entry :kind))))
        (should
         (cl-some
          (lambda (warning)
            (string-match-p "deprecated" warning))
          (emacsvox-aural-validation-report-warnings report)))))))

(ert-deftest emacsvox-aural-tools-explain-suppression-and-degradation ()
  "Explanation reproduces matches, removed actions, and backend fallback."
  (emacsvox-test--with-aural-tools
    (emacsvox-test--register-tools-scheme
     'explain-test
     '((:id add-cue
        :match (:role heading)
        :render
        (:before ((:id heading-cue :kind cue :cue item))
         :content (:volume 0.5)))
       (:id remove-cue
        :match (:role heading :state folded)
        :render (:before (:remove (heading-cue))))))
    (let* ((explanation
            (emacsvox-aural-explain
             '(:role heading :state folded :content "Title")
             (emacsvox-test--tools-context)))
           (matches
            (mapcar
             (lambda (entry) (plist-get entry :id))
             (emacsvox-aural-explanation-matching-rules explanation))))
      (should (equal matches '(add-cue remove-cue)))
      (should
       (equal
        (emacsvox-aural-explanation-suppressed-actions explanation)
        '(heading-cue)))
      (should
       (emacsvox-aural-concrete-plan-degradations
        (emacsvox-aural-explanation-concrete-plan explanation))))))

(ert-deftest emacsvox-aural-tools-explain-infers-matching-occasion ()
  "Point help prefers an occasion that exercises the current presentation."
  (emacsvox-test--with-aural-tools
    (emacsvox-test--register-tools-scheme
     'occasion-test
     '((:id navigation-heading
        :match (:role heading :module org :occasion navigation)
        :render
        (:before
         ((:id heading-label :kind speech :text "Heading"))))))
    (let ((facts '(:role heading :level 1))
          (context
           '(:module org :mode org-mode :mode-lineage (org-mode)
             :occasion continuous)))
      (should
       (eq
        (emacsvox-aural-explanation--best-explanation-occasion
         facts context)
        'navigation))
      (should
       (equal
        (emacsvox-aural-explanation--occasion-match-counts facts context)
        '((continuous . 0)
          (edit . 0)
          (inspection . 0)
          (navigation . 1)
          (notification . 0)
          (state-change . 0)))))))

(ert-deftest emacsvox-aural-tools-explain-prefix-chooses-occasion ()
  "A prefix prompt can override the automatically inferred occasion."
  (emacsvox-test--with-aural-tools
    (emacsvox-test--register-tools-scheme
     'occasion-test
     '((:id navigation-heading
        :match (:role heading :module org :occasion navigation)
        :render (:content (:voice bolden)))))
    (with-temp-buffer
      (setq-local emacsvox-aural-module 'org)
      (setq major-mode 'org-mode)
      (insert
       (propertize
        "Heading"
        emacsvox-aural-facts-property
        '(:role heading :level 1)))
      (goto-char (point-min))
      (let (default)
        (cl-letf
            (((symbol-function 'completing-read)
              (lambda (_prompt _collection &rest arguments)
                (setq default (nth 4 arguments))
                "continuous")))
          (pcase-let
              ((`(,facts ,context)
                (emacsvox-aural-explanation--read-explanation-input t)))
            (should (equal facts '(:role heading :level 1 :content "Heading")))
            (should (eq (plist-get context :occasion) 'continuous))
            (should (equal default "navigation"))))))))

(ert-deftest emacsvox-aural-tools-explain-preserves-frozen-occasion ()
  "Help on prepared output reports its actual occasion without inference."
  (emacsvox-test--with-aural-tools
    (emacsvox-test--register-tools-scheme
     'occasion-test
     '((:id navigation-heading
        :match (:role heading :occasion navigation)
        :render (:content (:voice bolden)))))
    (with-temp-buffer
      (insert
       (emacsvox-aural-prepare-text
        "Heading"
        '(:role heading :level 1)
        '(:mode text-mode :mode-lineage (text-mode)
          :occasion continuous)))
      (goto-char (point-min))
      (pcase-let
          ((`(,facts ,context)
            (emacsvox-aural-explanation--read-explanation-input nil)))
        (should (equal facts '(:role heading :level 1 :content "Heading")))
        (should (eq (plist-get context :occasion) 'continuous))))))

(ert-deftest emacsvox-aural-tools-explanation-speaks-concise-order ()
  "Interactive help speaks natural output order and keeps technical detail."
  (emacsvox-test--with-aural-tools
    (emacsvox-test--register-tools-scheme
     'occasion-test
     '((:id navigation-heading
        :match (:role heading :module org :occasion navigation)
        :render
        (:before
         ((:id heading-label :kind speech :text "Heading"))
         :content (:voice bolden)))))
    (let* ((facts '(:role heading :level 1 :state folded))
           (context
            '(:module org :mode org-mode :mode-lineage (org-mode)
              :occasion navigation))
           (explanation (emacsvox-aural-explain facts context))
           (counts
            (emacsvox-aural-explanation--occasion-match-counts facts context))
           icon spoken)
      (unwind-protect
          (progn
            (cl-letf
                (((symbol-function 'emacsvox-icon)
                  (lambda (value) (setq icon value)))
                 ((symbol-function 'tts-speak)
                  (lambda (text) (setq spoken text))))
              (save-window-excursion
                (emacsvox-aural-explanation-display
                 explanation t counts)))
            (should-not icon)
            (should (eq (get-text-property 0 'auditory-icon spoken) 'help))
            (should
             (string-match-p
              "Compatibility baseline occasion test" spoken))
            (should
             (string-match-p
              "Occasion navigation" spoken))
            (should
             (string-match-p
              "Before the content, say Heading" spoken))
            (should
             (string-match-p
              "content is spoken using the bolden voice" spoken))
            (with-current-buffer "*Help*"
              (should
               (string-match-p
                "Compatibility baseline: occasion-test" (buffer-string)))
              (should
               (string-match-p
                "Resolved presentation order" (buffer-string)))
              (should
               (string-match-p
                "Technical details" (buffer-string)))))
        (when (get-buffer "*Help*")
          (kill-buffer "*Help*"))))))

(ert-deftest emacsvox-aural-tools-explains-exact-queued-presentation ()
  "Heard output remains explainable after active configuration changes."
  (emacsvox-test--with-aural-tools
    (emacsvox-test--register-tools-scheme
     'heard-scheme
     '((:id heard-rule
        :match (:role heading)
        :render
        (:before
         ((:id heard-label :kind speech :text "Heard heading"))))))
    (with-temp-buffer
      (rename-buffer "aural-explanation-source" t)
      (let* ((facts '(:role heading :content "Title"))
             (context (emacsvox-aural-capture-context nil 'navigation))
             (render (emacsvox-aural-resolve-active facts context))
             (concrete (emacsvox-aural-compile-plan render facts context)))
        (cl-letf
            (((symbol-function 'tts-voice-reset-code)
              (lambda () "RESET"))
             ((symbol-function 'tts--protocol-queue-code) #'ignore)
             ((symbol-function 'tts--protocol-queue-text) #'ignore))
          (emacsvox-aural-queue-concrete-plan concrete "Title"))
        (let ((record (emacsvox-aural-last-presentation (current-buffer))))
          (should
           (equal
            (emacsvox-aural-explanation--interactive-explanation-input nil)
            (list nil nil record)))
          (emacsvox-aural-register-scheme
           '(:schema-version 1
             :id current-scheme
             :summary "Changed after queueing"
             :parent default
             :rules
             ((:id current-rule
               :match (:role heading)
               :render
               (:before
                ((:id current-label :kind speech
                  :text "Current heading")))))))
          (set 'emacsvox-aural-active-scheme 'current-scheme)
          (let* ((exact (emacsvox-aural-explain-record record))
                 (simulation (emacsvox-aural-explain facts context))
                 (spoken
                  (emacsvox-aural-explanation--spoken-explanation exact)))
            (should
             (eq
              (emacsvox-aural-explanation-basis exact)
              'exact-queued))
            (should
             (eq
              (emacsvox-aural-explanation-scheme exact)
              'heard-scheme))
            (should
             (equal
              (mapcar
               (lambda (entry) (plist-get entry :id))
               (emacsvox-aural-explanation-matching-rules exact))
              '(heard-rule)))
            (should
             (equal
              (emacsvox-aural-concrete-action-text
               (car
                (emacsvox-aural-concrete-plan-before
                 (emacsvox-aural-explanation-concrete-plan exact))))
              "Heard heading"))
            (should
             (eq
              (emacsvox-aural-explanation-basis simulation)
              'simulation))
            (should
             (equal
              (mapcar
               (lambda (entry) (plist-get entry :id))
               (emacsvox-aural-explanation-matching-rules simulation))
              '(current-rule)))
            (should
             (string-match-p "Exact queued presentation" spoken))
            (unwind-protect
                (save-window-excursion
                  (emacsvox-aural-explanation-display exact)
                  (with-current-buffer "*Help*"
                    (should
                     (string-match-p
                      "Basis: exact queued presentation"
                      (buffer-string)))))
              (when (get-buffer "*Help*")
                (kill-buffer "*Help*")))))))))

(ert-deftest emacsvox-aural-tools-labels-truncated-history-as-preview ()
  "Explanation never describes a bounded history payload as exact."
  (emacsvox-test--with-aural-tools
    (with-temp-buffer
      (rename-buffer "aural-preview-explanation-source" t)
      (let* ((emacsvox-aural--history-preview-max-bytes 4)
             (facts '(:role heading :content "Long heading"))
             (context (emacsvox-aural-capture-context nil 'navigation))
             (render (emacsvox-aural-resolve-active facts context))
             (concrete (emacsvox-aural-compile-plan render facts context)))
        (cl-letf
            (((symbol-function 'tts-voice-reset-code)
              (lambda () "RESET"))
             ((symbol-function 'tts--protocol-queue-code) #'ignore)
             ((symbol-function 'tts--protocol-queue-text) #'ignore))
          (emacsvox-aural-queue-concrete-plan concrete "Long heading"))
        (let* ((record (emacsvox-aural-last-presentation (current-buffer)))
               (explanation (emacsvox-aural-explain-record record))
               (spoken
                (emacsvox-aural-explanation--spoken-explanation explanation)))
          (should
           (emacsvox-aural-presentation-record-payload-truncated-p record))
          (should
           (eq
            (emacsvox-aural-explanation-basis explanation)
            'retained-preview))
          (should (string-match-p "Bounded queued preview" spoken))
          (unwind-protect
              (save-window-excursion
                (emacsvox-aural-explanation-display explanation)
                (with-current-buffer "*Help*"
                  (should
                   (string-match-p
                    "Basis: bounded queued preview"
                    (buffer-string)))))
            (when (get-buffer "*Help*")
              (kill-buffer "*Help*"))))))))

(ert-deftest emacsvox-aural-tools-explanation-names-matching-occasions ()
  "No-match spoken help identifies a useful alternative occasion."
  (emacsvox-test--with-aural-tools
    (emacsvox-test--register-tools-scheme
     'occasion-test
     '((:id navigation-heading
        :match (:role heading :occasion navigation)
        :render (:content (:voice bolden)))))
    (let* ((facts '(:role heading))
           (context
            '(:mode text-mode :mode-lineage (text-mode)
              :occasion continuous
              :face-presentation-enabled nil
              :voice-lock-enabled nil))
           (explanation (emacsvox-aural-explain facts context))
           (summary
            (emacsvox-aural-explanation--spoken-explanation
             explanation
             (emacsvox-aural-explanation--occasion-match-counts
              facts context))))
      (should
       (string-match-p
        "No rule matched" summary))
      (should
       (string-match-p
        "available for navigation, 1 rule" summary))
      (should
       (string-match-p
        "Visual face presentation is disabled" summary))
      (should
       (string-match-p
        "Legacy compatibility voices are disabled" summary)))))

(ert-deftest emacsvox-aural-tools-preview-uses-representative-context ()
  "Rule preview constructs selector-matching facts and mode context."
  (emacsvox-test--with-aural-tools
    (emacsvox-test--register-tools-scheme
     'preview-test
     '((:id elisp-preview
        :match (:role heading :mode emacs-lisp-mode)
        :render
        (:before
         ((:id label :kind speech :text "Heading"))))))
    (let ((tts-speaker-process 'speaker)
          queued)
      (cl-letf
          (((symbol-function 'process-live-p) (lambda (_) t))
           ((symbol-function 'emacsvox-aural-preview-stop) #'ignore)
           ((symbol-function 'emacsvox-aural-queue-concrete-plan)
            (lambda (plan &rest _) (setq queued plan)))
           ((symbol-function 'tts--protocol-dispatch) #'ignore))
        (emacsvox-preview-aural-rule 'elisp-preview))
      (should
       (eq
        (plist-get
         (emacsvox-aural-concrete-plan-context queued)
         :mode)
        'emacs-lisp-mode))
      (should
       (equal
        (emacsvox-aural-concrete-action-text
         (car (emacsvox-aural-concrete-plan-before queued)))
        "Heading")))))

(ert-deftest emacsvox-aural-tools-reset-each-override-scope ()
  "Reset clears only the requested personal, session, or buffer layer."
  (emacsvox-test--with-aural-tools
    (let* ((directory (make-temp-file "emacsvox-tools-reset-" t))
           (emacsvox-aural-schemes-file
            (expand-file-name "schemes.el" directory))
           (rule
            '(:id one :match (:role heading)
              :render (:content (:voice bolden)))))
      (unwind-protect
          (with-temp-buffer
            (setq
             emacsvox-aural-user-rules (list rule)
             emacsvox-aural-session-rules (list rule)
             emacsvox-aural-buffer-rules (list rule))
            (emacsvox-reset-aural-overrides 'buffer)
            (should-not emacsvox-aural-buffer-rules)
            (should emacsvox-aural-session-rules)
            (emacsvox-reset-aural-overrides 'session)
            (should-not emacsvox-aural-session-rules)
            (emacsvox-reset-aural-overrides 'personal)
            (should-not emacsvox-aural-user-rules)
            (should (file-exists-p emacsvox-aural-schemes-file)))
        (delete-directory directory t)))))

(ert-deftest emacsvox-aural-tools-training-follows-normal-plan ()
  "Training queues concise semantic identification after normal content."
  (emacsvox-test--with-aural-tools
    (let* ((facts '(:role heading :level 1 :content "Title"))
           (context (emacsvox-test--tools-context))
           (render (emacsvox-aural-resolve-active facts context))
           (plan (emacsvox-aural-compile-plan render facts context))
           events)
      (cl-letf
          (((symbol-function 'emacsvox-aural-compile-voice)
            (lambda (voice)
              (should (eq voice 'annotate))
              "TRAINING"))
           ((symbol-function 'tts-voice-reset-code) (lambda () "RESET"))
           ((symbol-function 'tts--protocol-queue-code)
            (lambda (code) (push (list 'code code) events)))
           ((symbol-function 'tts--protocol-queue-text)
            (lambda (text) (push (list 'text text) events))))
        (unwind-protect
            (progn
              (emacsvox-aural-training-mode 1)
              (emacsvox-aural-queue-concrete-plan plan))
          (emacsvox-aural-training-mode -1)))
      (let ((ordered (nreverse events)))
        (should
         (equal
          (last ordered 4)
          '((code "RESET")
            (code "TRAINING")
            (text "heading, level 1, inspection occasion.")
            (code "RESET"))))))))

(ert-deftest emacsvox-aural-tools-training-identifies-standalone-legacy-cue ()
  "A local compatibility cue is followed by its frozen semantic explanation."
  (emacsvox-test--with-aural-tools
    (let ((tts-speaker-process 'speaker)
          (emacsvox-use-icons t)
          events)
      (cl-letf
          (((symbol-function 'process-live-p) (lambda (_) t))
           ((symbol-function 'emacsvox-sounds-play-concrete-cue)
            (lambda (&rest _) (push 'local-cue events)))
           ((symbol-function 'emacsvox-aural-compile-voice)
            (lambda (voice)
              (should (eq voice 'annotate))
              "TRAINING"))
           ((symbol-function 'tts-voice-reset-code) (lambda () "RESET"))
           ((symbol-function 'tts--protocol-queue-code)
            (lambda (code) (push (list 'code code) events)))
           ((symbol-function 'tts--protocol-queue-text)
            (lambda (text) (push (list 'text text) events)))
           ((symbol-function 'tts--protocol-dispatch)
            (lambda () (push 'dispatch events))))
        (unwind-protect
            (progn
              (emacsvox-aural-training-mode 1)
              (emacsvox-icon 'emacsvox))
          (emacsvox-aural-training-mode -1)))
      (should
       (equal
        (nreverse events)
        '(local-cue
          (code "RESET")
          (code "TRAINING")
          (text
           "product identity, earcon emacsvox, notification occasion.")
          (code "RESET")
          dispatch))))))

(ert-deftest emacsvox-aural-tools-list-buffers-use-accessible-modes ()
  "Aural home and list commands populate predictable tabulated buffers."
  (emacsvox-test--with-aural-tools
    (let ((source (generate-new-buffer " *aural-home-source*")))
      (unwind-protect
          (save-window-excursion
            (with-current-buffer source
              (emacsvox-aural))
            (with-current-buffer "*Emacsvox Aural*"
              (should (derived-mode-p 'emacsvox-aural-home-mode))
              (should (eq emacsvox-aural-ui-source-buffer source))
              (should
               (equal
                (mapcar #'car tabulated-list-entries)
                '((group understand) (group resources) (group output) (group optional)
                  (group manage) (group troubleshoot))))
              (dolist (id '(explain remap remap-earcon overrides recent-feedback profiles
                            voices voice-workbench features buffer-rules
                            semantics sounds spatial spatial-settings training diagnostics))
                (should (assq id (emacsvox-aural-home--all-entries))))
              (dolist
                  (binding
                   '(("RET" . emacsvox-aural-home-activate)
                     ("x" . emacsvox-aural-home-explain)
                     ("r" . emacsvox-aural-home-remap-voice)
                     ("T" . emacsvox-aural-home-tune-voice)
                     ("R" . emacsvox-aural-home-remap-earcon)
                     ("O" . emacsvox-aural-home-overrides)
                     ("H" . emacsvox-aural-home-recent-feedback)
                     ("V" . emacsvox-aural-home-voice-palettes)
                     ("W" . emacsvox-aural-home-voice-workbench)
                     ("I" . emacsvox-aural-home-engine-modules)
                     ("?" . emacsvox-aural-home-help)))
                (should
                 (eq
                  (lookup-key
                   emacsvox-aural-home-mode-map
                   (kbd (car binding)))
                  (cdr binding))))
              (dolist
                  (binding
                   '(("SPC" . emacsvox-aural-ui-speak-current-row)
                     ("." . emacsvox-aural-ui-speak-current-cell)
                     ("n" . emacsvox-aural-ui-next-row)
                     ("C-n" . emacsvox-aural-ui-next-row)
                     ("<down>" . emacsvox-aural-ui-next-row)
                     ("p" . emacsvox-aural-ui-previous-row)
                     ("C-p" . emacsvox-aural-ui-previous-row)
                     ("<up>" . emacsvox-aural-ui-previous-row)
                     ("<right>" . emacsvox-aural-ui-next-column)
                     ("<left>" . emacsvox-aural-ui-previous-column)
                     ("g" . emacsvox-aural-ui-refresh)
                     ("q" . emacsvox-aural-quit)))
                (should
                 (eq
                  (key-binding (kbd (car binding)))
                  (cdr binding)))))
            (emacsvox-list-aural-semantics)
            (with-current-buffer "*Aural Semantics*"
              (should (derived-mode-p 'emacsvox-aural-semantics-mode))
              (should tabulated-list-entries)))
        (dolist
            (buffer
             '("*Emacsvox Aural*" "*Aural Semantics*"))
          (when (get-buffer buffer)
            (kill-buffer buffer)))
        (kill-buffer source)))))

(ert-deftest emacsvox-aural-home-speaks-navigation-and-source-explanation ()
  "The home buffer speaks cells and diagnoses its remembered source."
  (emacsvox-test--with-aural-tools
    (let ((source (generate-new-buffer " *aural-explanation-source*"))
          spoken
          explained-in)
      (unwind-protect
          (save-window-excursion
            (emacsvox-aural source)
            (cl-letf
                (((symbol-function 'tts-speak)
                  (lambda (text) (setq spoken text)))
                 ((symbol-function 'emacsvox-icon) #'ignore)
                 ((symbol-function 'emacsvox-aural-explain-presentation)
                  (lambda ()
                    (interactive)
                    (setq explained-in (emacsvox-aural-inspection-source-buffer)))))
              (with-current-buffer "*Emacsvox Aural*"
                (emacsvox-aural-home-previous)
                (should (equal spoken "Top of aural home."))
                (emacsvox-aural-home-toggle-group)
                (should (equal "Understand and change feedback" spoken))
                (emacsvox-aural-home-next)
                (should (string-prefix-p "Feedback for this item: " spoken))
                (emacsvox-aural-home-next)
                (should (string-prefix-p "Recent feedback: " spoken))
                (emacsvox-aural-home-next)
                (should (string-prefix-p "Return to source item: " spoken))
                (emacsvox-aural-home-next-column)
                (should
                 (string-prefix-p "Purpose, " spoken))
                (emacsvox-aural-home-next-column)
                (should
                 (string-prefix-p "Current status, " spoken))
                (emacsvox-aural-home-explain))
              (should (eq explained-in source))))
        (when (get-buffer "*Emacsvox Aural*")
          (kill-buffer "*Emacsvox Aural*"))
        (kill-buffer source)))))

(ert-deftest emacsvox-aural-interfaces-provide-settings-navigation ()
  "Aural child managers and editors use h for the source-aware settings menu."
  (dolist
      (map
       (list
        emacsvox-aural-semantics-mode-map
        emacsvox-aural-feature-fragments-mode-map
        emacsvox-aural-overrides-mode-map
        emacsvox-aural-recent-feedback-mode-map
        emacsvox-aural-voice-palettes-mode-map
        emacsvox-aural-voice-workbench-mode-map
        emacsvox-omnivox-components-mode-map
        emacsvox-aural-voice-palette-previews-mode-map
        emacsvox-aural-voice-editor-mode-map
        emacsvox-aural-scheme-editor-mode-map))
    (should
     (eq (lookup-key map (kbd "h")) 'emacsvox-aural-menu))))

(ert-deftest emacsvox-aural-interfaces-provide-dismissal ()
  "Aural managers use shared exit feedback and editors retain confirmation."
  (dolist
      (mode
       '(emacsvox-aural-home-mode
         emacsvox-aural-semantics-mode
         emacsvox-aural-feature-fragments-mode
         emacsvox-aural-overrides-mode
         emacsvox-aural-recent-feedback-mode
         emacsvox-aural-voice-palettes-mode
         emacsvox-aural-voice-workbench-mode
         emacsvox-omnivox-components-mode
         emacsvox-aural-voice-palette-previews-mode))
    (with-temp-buffer
      (funcall mode)
      (let ((dismissals 0))
        (cl-letf (((frame-parameter nil 'emacsvox-palette-parent) nil)
                  ((frame-parameter nil 'emacsvox-voice-list-parent) nil)
                  ((symbol-function 'emacsvox-aural-quit)
                   (lambda (&optional _kill) (interactive) (cl-incf dismissals))))
          (call-interactively (key-binding (kbd "q"))))
        (should (= dismissals 1)))))
  (should
   (eq
    (lookup-key emacsvox-aural-scheme-editor-mode-map (kbd "q"))
    #'emacsvox-aural-editor-quit))
  (should
   (eq
    (lookup-key emacsvox-aural-voice-editor-mode-map (kbd "q"))
    #'emacsvox-aural-voice-editor-leave)))

(ert-deftest emacsvox-aural-editors-use-consistent-write-bindings ()
  "Rule editors use w and C-c C-c for writing, leaving s unbound."
  (dolist
      (entry
       `((,emacsvox-aural-scheme-editor-mode-map
          . ,#'emacsvox-aural-editor-save)))
    (let ((map (car entry)) (command (cdr entry)))
      (should (eq (lookup-key map (kbd "w")) command))
      (should (eq (lookup-key map (kbd "C-c C-c")) command))
      (should-not (lookup-key map (kbd "s"))))))

(ert-deftest emacsvox-aural-quit-presents-mode-scoped-close-feedback ()
  "Dismissing an aural interface cues its close and speaks the destination."
  (let (events)
    (with-temp-buffer
      (emacsvox-aural-feature-fragments-mode)
      (cl-letf
          (((symbol-function 'quit-window)
            (lambda (&optional kill)
              (push (list 'quit kill) events)
              'dismissed))
           ((symbol-function 'tts-speak)
            (lambda (text)
              (push
               (list
                'speech (get-text-property 0 'emacsvox-aural-facts text)
                (plist-get emacsvox-aural-submission-context :module)
                emacsvox-aural-submission-occasion)
               events)))
           ((symbol-function 'emacsvox-speak-mode-line)
            (lambda () (push 'mode-line events))))
        (should (eq (emacsvox-aural-quit) 'dismissed))))
    (should
     (equal
      (nreverse events)
      '((quit nil)
        (speech
         (:role aural-interface :events (aural-interface-closed))
         aural-tools state-change))))))

(ert-deftest emacsvox-aural-editor-quit-confirms-before-shared-dismissal ()
  "Dirty editors still confirm before using shared aural exit feedback."
  (let ((emacsvox-aural-editor-dirty t)
        calls)
    (cl-letf
        (((symbol-function 'yes-or-no-p) (lambda (&rest _) nil))
         ((symbol-function 'emacsvox-aural-quit)
          (lambda (&optional kill) (push kill calls))))
      (emacsvox-aural-editor-quit)
      (should-not calls)
      (setq emacsvox-aural-editor-dirty nil)
      (emacsvox-aural-editor-quit)
      (should (equal calls '(t))))))

(ert-deftest emacsvox-aural-tools-expose-discoverable-command-namespace ()
  "Preferred aural command names coexist with established compatibility names."
  (dolist
      (entry
       '((emacsvox-aural-list-semantics
          . emacsvox-list-aural-semantics)
         (emacsvox-aural-describe-semantic
          . emacsvox-describe-aural-semantic)
         (emacsvox-aural-explain-presentation
          . emacsvox-explain-aural-presentation)
         (emacsvox-aural-edit-rules
          . emacsvox-edit-aural-rules)
         (emacsvox-aural-edit-feature-fragment
          . emacsvox-edit-aural-feature-fragment)))
    (should (commandp (car entry)))
    (should
     (eq
      (indirect-function (car entry))
      (indirect-function (cdr entry))))))

(ert-deftest emacsvox-aural-fragment-manager-rows-and-commands-are-complete ()
  "The fragment manager exposes state, accessible navigation, and operations."
  (emacsvox-test--with-aural-tools
    (emacsvox-aural-register-feature-fragment
     '(:schema-version 1
       :id built-in-fragment
       :summary "Built-in fragment"
       :rules
       ((:id built-in-heading
         :match (:role heading)
         :render (:content (:speak t)))))
     :built-in t :source "test" :collection 'org)
    (emacsvox-aural-register-feature-fragment
     '(:schema-version 1
       :id personal-fragment
       :summary "Personal fragment"
       :rules ())
     :source "test")
    (emacsvox-aural-set-enabled-feature-fragments
     '(personal-fragment built-in-fragment))
    (unwind-protect
        (save-window-excursion
          (emacsvox-aural-list-feature-fragments)
          (with-current-buffer "*Aural Feature Fragments*"
            (let ((personal
                   (cadr
                    (assq
                     'personal-fragment
                     tabulated-list-entries)))
                  (built-in
                   (cadr
                    (assq
                     'built-in-fragment
                     tabulated-list-entries))))
              (should (equal (aref personal 1) "enabled 1"))
              (should (equal (aref personal 2) "personal"))
              (should (equal (aref built-in 1) "enabled 2"))
              (should (equal (aref built-in 2) "built-in"))
              (should
               (assoc
                (cons 'collection 'org)
                tabulated-list-entries))
              (should
               (assoc
                (cons 'collection 'personal)
                tabulated-list-entries)))
            (dolist
                (binding
                 '(("RET" . emacsvox-aural-feature-fragments-activate)
                   ("TAB"
                    . emacsvox-aural-feature-fragments-toggle-collection)
                   ("a" . emacsvox-aural-feature-fragments-toggle-view)
                   ("P" . emacsvox-aural-feature-fragments-preview)
                   ("t" . emacsvox-aural-feature-fragments-toggle)
                   ("<M-up>" . emacsvox-aural-feature-fragments-move-up)
                   ("<M-down>" . emacsvox-aural-feature-fragments-move-down)
                   ("N" . emacsvox-aural-create-feature-fragment)
                   ("c" . emacsvox-aural-copy-feature-fragment)
                   ("e" . emacsvox-aural-feature-fragments-edit)
                   ("d" . emacsvox-aural-delete-feature-fragment)
                   ("v"
                    . emacsvox-aural-show-feature-fragment-validation)
                   ("h" . emacsvox-aural-menu)
                   ("?" . emacsvox-aural-feature-fragments-help)))
              (should
               (eq
                (lookup-key
                emacsvox-aural-feature-fragments-mode-map
                 (kbd (car binding)))
                (cdr binding)))))
            (dolist (key '("n" "C-n" "<down>"))
              (should
               (eq
                (key-binding (kbd key))
                #'emacsvox-aural-ui-next-row)))
            (dolist (key '("p" "C-p" "<up>"))
              (should
               (eq
                (key-binding (kbd key))
                #'emacsvox-aural-ui-previous-row))))
      (when (get-buffer "*Aural Feature Fragments*")
        (kill-buffer "*Aural Feature Fragments*")))))

(ert-deftest emacsvox-aural-fragment-manager-navigation-speaks-edges ()
  "Fragment movement speaks value-first cells and boundaries without repeats."
  (emacsvox-test--with-aural-tools
    (dolist (id '(first-fragment second-fragment))
      (emacsvox-aural-register-feature-fragment
       (list
        :schema-version 1
        :id id
        :summary (symbol-name id)
        :rules nil)
       :built-in t :source "test"))
    (emacsvox-aural-set-enabled-feature-fragments
     '(first-fragment second-fragment))
    (unwind-protect
        (save-window-excursion
          (emacsvox-aural-list-feature-fragments)
          (with-current-buffer "*Aural Feature Fragments*"
            (let (spoken)
              (cl-letf
                  (((symbol-function 'tts-speak)
                    (lambda (text) (setq spoken text)))
                   ((symbol-function 'emacsvox-icon) #'ignore))
                (emacsvox-aural-feature-fragments-previous)
                (should
                 (equal spoken "General: 2 of 2 enabled"))
                (emacsvox-aural-feature-fragments-previous)
                (should
                 (equal spoken "Top of presentation option list."))
                (emacsvox-aural-feature-fragments-next)
                (should
                 (equal spoken "first fragment: enabled 1"))
                (emacsvox-aural-feature-fragments-next)
                (should
                 (equal spoken "second fragment: enabled 2"))
                (emacsvox-aural-feature-fragments-next)
                (should
                 (equal spoken "Bottom of presentation option list."))
                (emacsvox-aural-feature-fragments-next-column)
                (should (equal spoken "Status, enabled 2"))))))
      (when (get-buffer "*Aural Feature Fragments*")
        (kill-buffer "*Aural Feature Fragments*")))))

(ert-deftest emacsvox-aural-fragment-toggle-preserves-stable-order ()
  "Disabling and re-enabling an option must not alter its precedence."
  (emacsvox-test--with-aural-tools
    (dolist (id '(notmuch-status notmuch-attachments))
      (emacsvox-aural-register-feature-fragment
       (list
        :schema-version 1
        :id id
        :summary (symbol-name id)
        :rules nil)
       :built-in t :source "test" :collection 'notmuch))
    (emacsvox-aural-set-enabled-feature-fragments
     '(notmuch-status notmuch-attachments))
    (cl-letf
        (((symbol-function 'emacsvox-aural-save-user-data) #'ignore))
      (emacsvox-aural-feature-fragments-toggle 'notmuch-status)
      (should
       (equal
        emacsvox-aural-enabled-feature-fragments
        '(notmuch-attachments)))
      (emacsvox-aural-feature-fragments-toggle 'notmuch-status))
    (should
     (equal
      emacsvox-aural-enabled-feature-fragments
      '(notmuch-status notmuch-attachments)))
    (should
     (equal
      emacsvox-aural-feature-fragment-order
      '(notmuch-status notmuch-attachments)))))

(ert-deftest emacsvox-aural-fragment-manager-groups-and-collapses-options ()
  "Collections are spoken, collapsible, and separate from active precedence."
  (emacsvox-test--with-aural-tools
    (dolist
        (definition
         '((org-levels org)
           (org-cues org)
           (personal-headings personal)))
      (emacsvox-aural-register-feature-fragment
       (list
        :schema-version 1
        :id (car definition)
        :summary (symbol-name (car definition))
        :rules nil)
       :built-in (not (eq (cadr definition) 'personal))
       :source "test"
       :collection (cadr definition)))
    (emacsvox-aural-set-enabled-feature-fragments
     '(org-levels personal-headings))
    (unwind-protect
        (save-window-excursion
          (emacsvox-aural-list-feature-fragments)
          (with-current-buffer "*Aural Feature Fragments*"
            (should
             (emacsvox-aural-feature-fragments--goto
              (cons 'collection 'org)))
            (let (spoken)
              (cl-letf
                  (((symbol-function 'tts-speak)
                    (lambda (text) (setq spoken text))))
                (emacsvox-aural-feature-fragments-toggle-collection))
              (should
               (equal
                spoken
                "Org")))
            (should-not (assq 'org-levels tabulated-list-entries))
            (cl-letf (((symbol-function 'tts-speak) #'ignore))
              (emacsvox-aural-feature-fragments-toggle-collection))
            (should (assq 'org-levels tabulated-list-entries))
            (emacsvox-aural-feature-fragments--goto 'org-levels)
            (cl-letf (((symbol-function 'tts-speak) #'ignore))
              (emacsvox-aural-feature-fragments-toggle-view))
            (should (eq emacsvox-aural-feature-fragments-view 'active))
            (should
             (equal
              (mapcar #'car tabulated-list-entries)
              '(org-levels personal-headings)))))
      (when (get-buffer "*Aural Feature Fragments*")
        (kill-buffer "*Aural Feature Fragments*")))))

(ert-deftest emacsvox-aural-fragment-preview-completes-curated-examples ()
  "Curated examples take precedence and uncovered rules derive simulations."
  (emacsvox-test--with-aural-tools
    (emacsvox-aural-register-feature-fragment
     '(:schema-version 1
       :id heading-levels
       :summary "Heading levels"
       :rules
       ((:id level-one-rule
         :match (:role heading :level 1 :occasion navigation)
         :render
         (:before
          ((:id level-one-label :kind speech :text "Level one"))))
        (:id level-two-rule
         :match (:role heading :level 2 :occasion navigation)
         :render
         (:before
          ((:id level-two-label :kind speech :text "Level two"))))))
     :built-in t :collection 'org)
    (emacsvox-aural-register-feature-fragment-example
     'heading-levels 'org-level-one
     :rule 'level-one-rule
     :summary "Level one Org heading"
     :facts '(:role heading :level 1 :content "Project roadmap")
     :context
     '(:module org :mode org-mode :occasion navigation)
     :source "test")
    (let ((examples
           (emacsvox-aural-feature-fragments--fragment-preview-examples 'heading-levels)))
      (should
       (equal
        (mapcar
         #'emacsvox-aural-feature-fragment-example-id examples)
        '(org-level-one automatic-level-two-rule)))
      (should
       (equal
        (mapcar
         #'emacsvox-aural-feature-fragment-example-source examples)
        '("test" automatic))))
    (let ((tts-speaker-process 'speaker)
          queued
          result)
      (cl-letf
          (((symbol-function 'process-live-p) (lambda (_) t))
           ((symbol-function 'emacsvox-aural-preview-stop) #'ignore)
           ((symbol-function 'emacsvox-aural-queue-concrete-plan)
            (lambda (plan &rest _) (setq queued plan)))
           ((symbol-function 'tts--protocol-dispatch) #'ignore))
        (setq
         result
         (emacsvox-aural-feature-fragments-preview
          nil 'heading-levels 'org-level-one)))
      (should (eq (plist-get result :kind) 'simulated))
      (should (eq (plist-get result :example) 'org-level-one))
      (should (eq (plist-get result :concrete) queued))
      (should
       (equal
        (emacsvox-aural-concrete-action-text
         (car (emacsvox-aural-concrete-plan-before queued)))
        "Level one"))
      (should-not emacsvox-aural-enabled-feature-fragments))))

(defun emacsvox-test--register-multiple-fragment-previews ()
  "Register a two-example presentation option for preview tests."
  (emacsvox-aural-register-feature-fragment
   '(:schema-version 1
     :id heading-earcons
     :summary "Heading earcons"
     :rules
     ((:id level-one-earcon
       :match (:role heading :level 1 :occasion navigation)
       :render
       (:before
        ((:id level-one-item :kind cue :cue item))))
      (:id level-two-earcon
       :match (:role heading :level 2 :occasion navigation)
       :render
       (:before
        ((:id level-two-section :kind cue :cue section))))))
   :built-in t :collection 'org)
  (emacsvox-aural-register-feature-fragment-example
   'heading-earcons 'level-one
   :rule 'level-one-earcon
   :summary "Level one heading"
   :facts '(:role heading :level 1 :content "Roadmap")
   :context '(:module org :mode org-mode :occasion navigation)
   :source "test")
  (emacsvox-aural-register-feature-fragment-example
   'heading-earcons 'level-two
   :rule 'level-two-earcon
   :summary "Level two heading"
   :facts '(:role heading :level 2 :content "Milestones")
   :context '(:module org :mode org-mode :occasion navigation)
   :source "test"))

(ert-deftest emacsvox-aural-fragment-preview-opens-multiple-example-browser ()
  "Interactive preview uses a persistent browser for multiple examples."
  (emacsvox-test--with-aural-tools
    (emacsvox-test--register-multiple-fragment-previews)
    (let ((tts-speaker-process 'speaker)
          queued
          spoken
          (stops 0))
      (unwind-protect
          (save-window-excursion
            (emacsvox-aural-list-feature-fragments)
            (with-current-buffer "*Aural Feature Fragments*"
              (should
               (emacsvox-aural-feature-fragments--goto
                'heading-earcons))
              (cl-letf
                  (((symbol-function 'completing-read)
                    (lambda (&rest _)
                      (ert-fail
                       "Multiple examples must not reopen completion")))
                   ((symbol-function 'tts-speak)
                    (lambda (text) (setq spoken text)))
                   ((symbol-function 'called-interactively-p)
                    (lambda (&rest _) t))
                   ((symbol-function 'emacsvox-icon) #'ignore))
                (call-interactively
                 #'emacsvox-aural-feature-fragments-preview)))
            (with-current-buffer "*Aural Option Preview*"
              (should
               (derived-mode-p
                'emacsvox-aural-feature-fragment-previews-mode))
              (should
               (eq
                emacsvox-aural-feature-fragment-previews-fragment
                'heading-earcons))
              (should (= (length tabulated-list-entries) 2))
              (should (eq (tabulated-list-get-id) 'level-one))
              (should
               (eq
                (key-binding (kbd "<down>"))
                #'emacsvox-aural-ui-next-row))
              (should (string-match-p "Level one heading" spoken))
              (cl-letf
                  (((symbol-function 'tts-speak) #'ignore)
                   ((symbol-function 'emacsvox-icon) #'ignore))
                (emacsvox-aural-feature-fragment-previews-next))
              (should (eq (tabulated-list-get-id) 'level-two))
              (should
               (eq
                (gethash
                 'heading-earcons
                 emacsvox-aural-feature-fragments--fragment-preview-last-examples)
                'level-two))
              (setq spoken nil)
              (cl-letf
                  (((symbol-function 'process-live-p) (lambda (_) t))
                   ((symbol-function 'tts-stop)
                    (lambda () (cl-incf stops)))
                   ((symbol-function 'tts-speak)
                    (lambda (text) (setq spoken text)))
                   ((symbol-function 'emacsvox-aural-queue-concrete-plan)
                    (lambda (plan &rest _) (setq queued plan)))
                   ((symbol-function 'tts--protocol-dispatch) #'ignore))
                (emacsvox-aural-feature-fragment-previews-play))
              (should (= stops 1))
              (should queued)
              (should-not spoken)))
        (dolist
            (buffer
             '("*Aural Option Preview*" "*Aural Feature Fragments*"))
          (when (get-buffer buffer)
            (kill-buffer buffer)))))))

(ert-deftest emacsvox-aural-fragment-preview-cue-audition-is-speech-free ()
  "Cue-only audition bypasses content, training, and presentation history."
  (emacsvox-test--with-aural-tools
    (emacsvox-test--register-multiple-fragment-previews)
    (let* ((example
            (emacsvox-aural-feature-fragment-example
             'heading-earcons 'level-one))
           (tts-speaker-process 'speaker)
           (emacsvox-aural-plan-presented-hook
            (list
             (lambda (_plan)
               (ert-fail "Cue audition must not run training hooks"))))
           played
           (stops 0))
      (cl-letf
          (((symbol-function 'process-live-p) (lambda (_) t))
           ((symbol-function 'tts-stop)
            (lambda () (cl-incf stops)))
           ((symbol-function 'tts-speak)
            (lambda (&rest _)
              (ert-fail "Cue audition must not speak")))
           ((symbol-function 'emacsvox-aural-queue-concrete-plan)
            (lambda (&rest _)
              (ert-fail "Cue audition must not queue a presentation")))
           ((symbol-function 'emacsvox-sounds-play-concrete-cue)
            (lambda (resource sample-id &optional balance)
              (push (list resource sample-id balance) played))))
        (let ((result
               (emacsvox-aural-feature-fragments--audition-fragment-preview-cues
                'heading-earcons example nil)))
          (should (= stops 1))
          (should (= (length played) 1))
          (should
           (string-suffix-p "/item.ogg" (caar played)))
          (should
           (eq
            (emacsvox-aural-concrete-action-cue
             (car (plist-get result :cues)))
            'item))
          (should-not emacsvox-aural-presentation-history))))))

(ert-deftest emacsvox-aural-fragment-preview-status-message-is-silent ()
  "Preview status remains visible without entering message speech."
  (let ((emacsvox-speak-messages t)
        observed)
    (cl-letf
        (((symbol-function 'message)
          (lambda (&rest _)
            (setq observed emacsvox-speak-messages))))
      (emacsvox-aural-preview-message "Preview status"))
    (should-not observed)))

(ert-deftest emacsvox-aural-overrides-preview-keeps-live-source-marks ()
  "Preview an override against plain facts for marked and folded text."
  (require 'emacsvox-test-speech)
  (emacsvox-test--with-aural-tools
    (save-window-excursion
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (insert "Open " (propertize "Pears" 'secret t) " "
                (propertize "Lime" 'personality 'inaudible) " Apple Jam")
        (overlay-put (make-overlay (- (point) 3) (point)) 'invisible t)
        (setq-local voice-lock-mode t)
        (setq-local emacsvox-aural-module 'org)
        (goto-char (point-min))
        (put-text-property
         (point-min) (point-max) emacsvox-aural-facts-property
         (list :role 'heading :content
               (buffer-substring-no-properties (point-min) (point-max))))
        (setq-local emacsvox-aural-buffer-rules
                    '((:id buffer-heading-voice
                       :match (:role heading :module org)
                       :render (:content (:voice smoothen)))))
        (emacsvox-aural-list-overrides (current-buffer))
        (with-current-buffer "*Aural Feedback Rules*"
          (let ((out (emacsvox-test--command-output #'emacsvox-aural-overrides-preview)))
            (emacsvox-test--check-live-only out "Pears")
            (should (string-search "Apple" (nth 2 out)))
            (should-not (string-search "Lime" (car out)))
            (should-not (string-search "Jam" (car out)))))))))

(ert-deftest emacsvox-aural-fragment-preview-keeps-live-source-boundaries ()
  "Read visible words live, omit folds and mutes, and redact marked words."
  (require 'emacsvox-test-speech)
  (emacsvox-test--with-aural-tools
    (emacsvox-test--register-multiple-fragment-previews)
    (with-temp-buffer
      (insert "Open Pears " (propertize "Lime" 'personality 'inaudible) " Apple Jam")
      (overlay-put (make-overlay 6 11) 'secret t)
      (overlay-put (make-overlay (- (point) 3) (point)) 'invisible t)
      (setq-local voice-lock-mode t)
      (goto-char (point-min))
      (setq emacsvox-aural-inspection-last-source-buffer (current-buffer))
      (dolist (content (list nil (buffer-substring-no-properties 1 (point-max))
                             (emacsvox-aural-source-substring 1 (point-max))))
        (put-text-property
         1 (point-max) emacsvox-aural-facts-property
         (append '(:role heading :level 2) (and content (list :content content))))
        (let ((out (emacsvox-test--command-output
                    (lambda ()
                      (interactive)
                      (emacsvox-aural-feature-fragments-preview nil 'heading-earcons)))))
          (emacsvox-test--check-live-only out "Pears")
          (should (string-search "Apple" (nth 2 out)))
          (should-not (string-search "Lime" (car out)))
          (should-not (string-search "Jam" (car out)))))
      (put-text-property 1 (point-max) 'personality 'inaudible)
      (put-text-property 1 (point-max) emacsvox-aural-facts-property
                         '(:role heading :level 2))
      (let ((out (emacsvox-test--command-output
                  (lambda ()
                    (interactive)
                    (emacsvox-aural-feature-fragments-preview nil 'heading-earcons)))))
        (should-not (string-search "Example" (car out)))
        (should-not (string-search "Apple" (car out))))
      (should (equal (buffer-string) "Open Pears Lime Apple Jam")))))

(ert-deftest emacsvox-aural-tools-rule-preview-respects-the-source-and-masks ()
  "A plain label can come from a marked span. A concealed field stays masked."
  (require 'emacsvox-test-speech)
  (emacsvox-test--with-aural-tools
    (emacsvox-test--register-tools-scheme
     'preview-test
     '((:id heading-preview :match (:role heading)
        :render (:before ((:id label :kind speech :text "Heading"))))))
    (with-temp-buffer
      (insert "Pears / " (propertize "Pears" 'secret t) " / "
              (propertize "Pears" 'personality 'inaudible))
      (setq-local voice-lock-mode t)
      (cl-flet ((preview (position content)
                  (goto-char position)
                  (put-text-property 1 (point-max) emacsvox-aural-facts-property
                                     (list :role 'heading :content content))
                  (emacsvox-test--command-output
                   (lambda () (interactive) (emacsvox-preview-aural-rule 'heading-preview)))))
        (should (string-search "Pears" (nth 2 (preview 2 "Pears"))))
        (emacsvox-test--check-live-only (preview 10 "Pears") "Pears")
        (should-not (string-search "Pears" (car (preview 19 "Pears"))))
        (setq-local voice-lock-mode nil)
        (should (string-search "Pears" (car (preview 19 "Pears"))))
        (let ((out (preview 1 (propertize "Lime" 'emacsvox-aural--password-source 'concealed))))
          (should (string-search "hidden password" (car out)))
          (should-not (string-search "Lime" (prin1-to-string out))))))))

(ert-deftest emacsvox-aural-tools-source-examples-keep-voices-and-redaction ()
  "Check a face example for remapping and a simulated Feedback Details replay."
  (require 'emacsvox-test-speech)
  (emacsvox-test--with-aural-tools
    (save-window-excursion
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (insert "Open " (propertize "Pears" 'secret t) " "
                (propertize "Lime" 'personality 'inaudible) " Apple Jam")
        (overlay-put (make-overlay (- (point) 3) (point)) 'invisible t)
        (put-text-property 1 (point-max) 'face 'font-lock-keyword-face)
        (goto-char 1)
        (setq-local voice-lock-mode t)
        (setq emacsvox-aural-inspection-last-source-buffer (current-buffer))
        (let* ((input (emacsvox-aural-tools--remap-source-input nil 'voice))
               (out (emacsvox-test--command-output
                     (lambda ()
                       (interactive)
                       (emacsvox-aural-preview-play-plan (plist-get input :concrete))))))
          (emacsvox-test--check-live-only out "Pears")
          (should (string-search "Apple" (car out)))
          (should-not (string-search "Lime" (car out)))
          (should-not (string-search "Jam" (car out))))
        (put-text-property 1 (point-max) emacsvox-aural-facts-property
                           '(:role heading :level 2))
        (let ((details
               (emacsvox-aural-feedback-details-explain
                (apply #'emacsvox-aural-explain
                       (emacsvox-aural-explanation--read-explanation-input nil)))))
          (unwind-protect
              (with-current-buffer details
                (let ((out (emacsvox-test--command-output
                            #'emacsvox-aural-feedback-details-play)))
                  (should (string-search "Apple" (car out)))
                  (dolist (word '("Pears" "Lime" "Jam"))
                    (should-not (string-search word (car out)))
                    (should-not (string-search
                                 word (prin1-to-string emacsvox-aural-feedback-details--record))))))
            (kill-buffer details)))))))

(ert-deftest emacsvox-aural-fragment-preview-prefers-live-source-context ()
  "Matching source facts and mode take precedence over simulated examples."
  (emacsvox-test--with-aural-tools
    (emacsvox-aural-register-feature-fragment
     '(:schema-version 1
       :id org-level
       :summary "Org level"
       :rules
       ((:id org-level-rule
         :match
         (:role heading :module org :occasion navigation :requires (level))
         :render
         (:before
          ((:id org-level-label :kind speech
            :text-template "Heading {level}"))))))
     :built-in t :collection 'org)
    (let ((source (generate-new-buffer " *aural-preview-source*"))
          (tts-speaker-process 'speaker)
          queued)
      (unwind-protect
          (progn
            (with-current-buffer source
              (insert "Roadmap")
              (add-text-properties
               (point-min) (point-max)
               (list
                emacsvox-aural-facts-property
                '(:role heading :level 2)))
              (setq major-mode 'org-mode)
              (setq-local emacsvox-aural-module 'org)
              (goto-char (point-min)))
            (setq emacsvox-aural-inspection-last-source-buffer source)
            (cl-letf
                (((symbol-function 'process-live-p) (lambda (_) t))
                 ((symbol-function 'emacsvox-aural-preview-stop) #'ignore)
                 ((symbol-function 'emacsvox-aural-queue-concrete-plan)
                  (lambda (plan &rest _) (setq queued plan)))
                 ((symbol-function 'tts--protocol-dispatch) #'ignore))
              (let ((result
                     (emacsvox-aural-feature-fragments-preview
                      nil 'org-level)))
                (should (eq (plist-get result :kind) 'live))
                (should-not (plist-get result :example))
                (should
                 (equal
                  (plist-get
                   (emacsvox-aural-concrete-plan-facts queued)
                   :content)
                  "Roadmap"))
                (should
                 (eq
                  (plist-get
                   (emacsvox-aural-concrete-plan-context queued)
                   :occasion)
                  'navigation)))))
        (kill-buffer source)))))

(ert-deftest emacsvox-aural-fragment-manager-mutates-persistent-state ()
  "Toggle, reorder, copy, create, and delete persist one coherent state."
  (emacsvox-test--with-aural-tools
    (let* ((directory (make-temp-file "emacsvox-fragments-" t))
           (emacsvox-aural-schemes-file
            (expand-file-name "schemes.el" directory)))
      (unwind-protect
          (progn
            (emacsvox-aural-register-feature-fragment
             '(:schema-version 1 :id built-in-fragment
               :summary "Built in" :rules ())
             :built-in t :source "test")
            (emacsvox-aural-register-feature-fragment
             '(:schema-version 1 :id disposable
               :summary "Disposable" :rules ())
             :source emacsvox-aural-schemes-file)
            (emacsvox-aural-feature-fragments-toggle
             'built-in-fragment)
            (emacsvox-aural-feature-fragments-toggle 'disposable)
            (should
             (equal
              emacsvox-aural-enabled-feature-fragments
              '(built-in-fragment disposable)))
            (cl-letf
                (((symbol-function
                   'emacsvox-aural-feature-fragments-speak-current)
                  #'ignore))
              (with-temp-buffer
                (emacsvox-aural-feature-fragments-mode)
                (setq emacsvox-aural-feature-fragments-view 'active)
                (setq
                 tabulated-list-entries
                 (list
                  (emacsvox-aural-feature-fragments--fragment-row 'disposable)))
                (tabulated-list-print)
                (emacsvox-aural-feature-fragments-move-up)))
            (should
             (equal
              emacsvox-aural-enabled-feature-fragments
              '(disposable built-in-fragment)))
            (emacsvox-aural-copy-feature-fragment
             'built-in-fragment 'copied-fragment)
            (emacsvox-aural-create-feature-fragment
             'new-fragment "New fragment")
            (should
             (emacsvox-aural-feature-fragment-entry 'copied-fragment))
            (should
             (emacsvox-aural-feature-fragment-entry 'new-fragment))
            (should-not
             (emacsvox-aural-feature-fragment-enabled-p
              'copied-fragment))
            (emacsvox-aural-delete-feature-fragment 'disposable)
            (should-not
             (emacsvox-aural-feature-fragment-entry 'disposable))
            (should
             (equal
              emacsvox-aural-enabled-feature-fragments
              '(built-in-fragment)))
            (let ((data
                   (emacsvox-aural-read-user-data
                    emacsvox-aural-schemes-file)))
              (should
               (equal
                (plist-get data :enabled-feature-fragments)
                '(built-in-fragment)))
              (should
               (equal
                (mapcar
                 (lambda (fragment) (plist-get fragment :id))
                 (plist-get data :feature-fragments))
                '(copied-fragment new-fragment)))))
        (delete-directory directory t)))))

(ert-deftest emacsvox-aural-fragment-manager-rolls-back-save-errors ()
  "A persistence failure restores the prior registry and enabled order."
  (emacsvox-test--with-aural-tools
    (emacsvox-aural-register-feature-fragment
     '(:schema-version 1 :id stable-fragment
       :summary "Stable" :rules ())
     :source "test")
    (let ((registry emacsvox-aural-feature-fragment-registry)
          (enabled emacsvox-aural-enabled-feature-fragments))
      (cl-letf
          (((symbol-function 'emacsvox-aural-save-user-data)
            (lambda (&rest _) (error "simulated save failure"))))
        (should-error
         (emacsvox-aural-feature-fragments-toggle 'stable-fragment)
         :type 'error))
      (should (eq emacsvox-aural-feature-fragment-registry registry))
      (should (eq emacsvox-aural-enabled-feature-fragments enabled))
      (should-not
       (emacsvox-aural-feature-fragment-enabled-p 'stable-fragment)))))

(ert-deftest emacsvox-aural-semantic-list-navigation-speaks-titles-and-edges ()
  "Semantic movement uses direction-aware order and announces boundaries."
  (emacsvox-test--with-aural-tools
    (unwind-protect
        (save-window-excursion
          (emacsvox-list-aural-semantics)
          (with-current-buffer "*Aural Semantics*"
            (let* ((ids
                    (mapcar
                     #'emacsvox-aural-semantic-id
                     (emacsvox-aural-semantics)))
                   (first (car ids))
                   (second (cadr ids))
                   (last (car (last ids)))
                   spoken)
              (cl-letf
                  (((symbol-function 'tts-speak)
                    (lambda (text) (setq spoken text)))
                   ((symbol-function 'emacsvox-icon) #'ignore))
                (should (eq (tabulated-list-get-id) first))
                (emacsvox-aural-semantics-previous)
                (should (equal spoken "Top of semantic list."))
                (emacsvox-aural-semantics-next)
                (should (eq (tabulated-list-get-id) second))
                (should
                 (equal
                  spoken
                  (format "%s, Identifier" second)))
                (emacsvox-aural-semantics-next-column)
                (should (string-prefix-p "Kind, " spoken))
                (emacsvox-aural-semantics--goto last)
                (emacsvox-aural-semantics-next)
                (should (eq (tabulated-list-get-id) last))
                (should (equal spoken "Bottom of semantic list."))))))
      (when (get-buffer "*Aural Semantics*")
        (kill-buffer "*Aural Semantics*")))))

(ert-deftest emacsvox-aural-editor-reads-portable-spatial-values ()
  "The guided editor produces validated balance and azimuth data."
  (cl-letf
      (((symbol-function 'completing-read)
        (lambda (&rest _) "balance"))
       ((symbol-function 'read-number)
        (lambda (&rest _) -0.35)))
    (should
     (equal
      (emacsvox-aural-editor--read-space nil "Speech")
      '(:balance -0.35))))
  (cl-letf
      (((symbol-function 'completing-read)
        (lambda (&rest _) "azimuth"))
       ((symbol-function 'read-number)
        (lambda (&rest _) 135)))
    (should
     (equal
      (emacsvox-aural-editor--read-space nil "Cue")
      '(:azimuth 135.0)))))

(defun emacsvox-test--open-rule-panel ()
  "Populate this test buffer with a complete rule and open its settings panel."
  (emacsvox-aural-scheme-editor-mode)
  (setq emacsvox-aural-editor-scope 'session
        emacsvox-aural-editor-rules
        (copy-tree '((:id authors :order 8 :enabled t
           :match (:role field :field-kind authors :states (unread) :module notmuch)
           :render (:before (:append ((:id cue :kind cue :cue select-object :anchor object)))
                    :content (:voice lighten :volume 70 :space (:balance -0.3))
                    :after (:append ((:id pause :kind pause :duration 50 :anchor object)))))
          (:id other :order 9 :match (:role heading) :render (:content (:voice bolden))))))
  (emacsvox-aural-editor-refresh)
  (emacsvox-aural-editor--panel-goto '(rule authors))
  (emacsvox-aural-editor-edit-rule))

(ert-deftest emacsvox-aural-editor-panel-edits-voice-without-changing-other-settings ()
  "Inline voice selection edits one setting and preserves the complete saved rule."
  (emacsvox-test--with-aural-tools
    (with-temp-buffer
      (emacsvox-test--open-rule-panel)
      (let ((original (copy-tree emacsvox-aural-editor-rules)))
        (cl-letf (((symbol-function 'completing-read)
                   (lambda (&rest _) (ert-fail "Voice choices should be inline")))
                  ((symbol-function 'emacsvox-aural-editor--read-rule)
                   (lambda (&rest _) (ert-fail "Editing must not run the whole-rule wizard"))))
          (should (emacsvox-aural-editor--panel-goto '(field (:render :content))))
          (emacsvox-aural-editor-edit-rule)
          (should (emacsvox-aural-editor--panel-goto '(field (:render :content :voice))))
          (emacsvox-aural-editor-edit-rule)
          (should (emacsvox-aural-editor--panel-goto '(choice (:render :content :voice) lighten)))
          (should (string-match-p "Current choice" (thing-at-point 'line t)))
          (should-not emacsvox-aural-editor-dirty)
          (emacsvox-aural-editor--panel-goto '(choice (:render :content :voice) bolden))
          (emacsvox-aural-editor-edit-rule))
        (should emacsvox-aural-editor-dirty)
        (should (equal (car emacsvox-aural-editor-rules)
                       (emacsvox-aural-editor--path-set (car original) '(:render :content :voice) 'bolden)))
        (should (equal (cadr emacsvox-aural-editor-rules) (cadr original)))
        (should-not emacsvox-aural-session-rules)
        (emacsvox-aural-editor-save)
        (should (eq (plist-get (car emacsvox-aural-session-rules) :id) 'authors))
        (should (= 2 (length emacsvox-aural-session-rules)))
        (should-not emacsvox-aural-editor-dirty)))))

(ert-deftest emacsvox-aural-editor-panel-isolates-selected-rule-and-restores-list ()
  "A focused panel retains the real rule index and all other rules on save."
  (emacsvox-test--with-aural-tools
    (with-temp-buffer
      (emacsvox-test--open-rule-panel)
      (emacsvox-aural-editor-quit)
      (should (emacsvox-aural-editor--panel-goto '(rule other)))
      (emacsvox-aural-editor-edit-rule)
      (should (= 1 (emacsvox-aural-editor--index-at-point)))
      (should-not (emacsvox-aural-editor--panel-goto '(rule authors)))
      (should-not (string-match-p "^[0-9]+\\. " (buffer-string)))
      (let ((untouched (copy-tree (car emacsvox-aural-editor-rules))))
        (emacsvox-aural-editor-toggle-rule)
        (should (equal untouched (car emacsvox-aural-editor-rules)))
        (emacsvox-aural-editor-save)
        ;; Saving normalizes order numbers for the complete layer.
        (should (equal (plist-put untouched :order 0)
                       (car emacsvox-aural-session-rules)))
        (should (= 2 (length emacsvox-aural-session-rules)))
        (should-not (emacsvox-aural-editor-rule-enabled-p
                     (cadr emacsvox-aural-session-rules))))
      (emacsvox-aural-editor-quit)
      (should (equal (get-text-property (point) 'emacsvox-aural-editor--field)
                     '(rule other)))
      (should (emacsvox-aural-editor--panel-goto '(rule authors)))
      (should (string-match-p "^1\\. authors" (buffer-string)))
      (should (string-match-p "^2\\. other" (buffer-string))))))

(ert-deftest emacsvox-aural-editor-panel-deletion-restores-remaining-rules ()
  "Deleting the focused rule returns to the list instead of an empty panel."
  (emacsvox-test--with-aural-tools
    (with-temp-buffer
      (emacsvox-test--open-rule-panel)
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
        (emacsvox-aural-editor-delete-rule))
      (should-not emacsvox-aural-editor--panel-rule)
      (should (emacsvox-aural-editor--panel-goto '(rule other)))
      (should (= 0 (emacsvox-aural-editor--index-at-point)))
      (should (= 1 (length emacsvox-aural-editor-rules))))))

(ert-deftest emacsvox-aural-panel-visibility-is-presented-with-the-control ()
  "Cues and optional state labels share one plan, honoring the icon setting."
  (emacsvox-test--with-aural-tools
    (emacsvox-aural-register-workflow-provider)
    (with-temp-buffer
      (emacsvox-aural-interface-mode)
      (dolist (labels '(nil t))
        (emacsvox-aural-set-enabled-feature-fragments
         (when labels '(aural-panel-state-labels)))
        (dolist (icons '(nil t))
          (dolist (expanded '(nil t))
            (let ((emacsvox-use-icons icons) prepared (calls 0))
              (cl-letf (((symbol-function 'emacsvox-icon)
                         (lambda (&rest _) (ert-fail "Separate cue can be interrupted")))
                        ((symbol-function 'tts-speak)
                         (lambda (text)
                           (cl-incf calls)
                           (setq prepared (emacsvox-aural-prepare-text text)))))
                (emacsvox-aural-ui--announce-expansion expanded "Content voice"))
              (should (= calls 1))
              (should (equal prepared "Content voice"))
              (let* ((plan (emacsvox-aural-concrete-plan-at 0 prepared))
                     (context (emacsvox-aural-concrete-plan-context plan))
                     (cue (car (emacsvox-aural-concrete-plan-before plan)))
                     (after (emacsvox-aural-concrete-plan-after plan)))
                (should (eq (plist-get context :occasion) 'state-change))
                (should (eq (emacsvox-aural-concrete-action-cue cue)
                            (if expanded 'open-object 'close-object)))
                (should (eq (not (null (emacsvox-aural--concrete-action-output-p cue context))) icons))
                (should (equal (mapcar #'emacsvox-aural-concrete-action-text after)
                               (when labels (list (if expanded "expanded" "collapsed")))))))))))))

(ert-deftest emacsvox-aural-ui-feedback-keeps-cues-in-the-spoken-plan ()
  "Feedback honors icon settings and saved cue remaps in one speech call."
  (emacsvox-test--with-aural-tools
    (with-temp-buffer
      (emacsvox-aural-interface-mode)
      (dolist (icons '(nil t))
        (dolist (remap '(nil t))
          (let ((emacsvox-use-icons icons) prepared (calls 0))
            (setq emacsvox-aural-user-rules
             (when remap
               (list (emacsvox-aural-make-legacy-cue-rule
                      'opening-cue 'open-object 'select-object))))
            (clrhash emacsvox-aural--current-rules-cache)
            (cl-letf (((symbol-function 'emacsvox-icon)
                       (lambda (&rest _) (ert-fail "Cue must accompany speech")))
                      ((symbol-function 'tts-speak)
                       (lambda (text)
                         (cl-incf calls)
                         (setq prepared (emacsvox-aural-prepare-text text)))))
              (emacsvox-aural-ui--speak-feedback
               "Voice settings" 'open-object 'aural-interface-opened))
            (should (= calls 1))
            (should (equal prepared "Voice settings"))
            (let* ((plan (emacsvox-aural-concrete-plan-at 0 prepared))
                   (context (emacsvox-aural-concrete-plan-context plan))
                   (cues (emacsvox-aural-concrete-plan-before plan)))
              (should (= (length cues) 1))
              (should (eq (emacsvox-aural-concrete-action-cue (car cues))
                          (if remap 'select-object 'open-object)))
              (should (eq (not (null (emacsvox-aural--concrete-action-output-p
                                     (car cues) context))) icons)))))))))

(ert-deftest emacsvox-aural-ui-callback-feedback-is-scoped-to-first-speech ()
  "Opening supports both speech paths, with no cue leaking past the callback."
  (emacsvox-test--with-aural-tools
    (with-temp-buffer
      (emacsvox-aural-interface-mode)
      (dolist (speaker '(tts-speak emacsvox-aural-ui-speak))
        (let (results)
          (cl-letf (((symbol-function 'tts-speak)
                     (lambda (text)
                       (push (emacsvox-aural-prepare-text text) results))))
            (emacsvox-aural-ui--call-with-feedback
             'open-object
             (lambda ()
               (funcall speaker "First")
               (funcall speaker "Second"))
             'aural-interface-opened)
            (should-error
             (emacsvox-aural-ui--call-with-feedback
              'button (lambda () (user-error "Cancelled"))))
            (emacsvox-aural-ui-speak "After cancellation"))
          (setq results (nreverse results))
          (should (equal results '("First" "Second" "After cancellation")))
          (should
           (equal
            (mapcar (lambda (text)
                      (mapcar #'emacsvox-aural-concrete-action-cue
                              (emacsvox-aural-concrete-plan-before
                               (emacsvox-aural-concrete-plan-at 0 text))))
                    results)
            '((open-object) nil nil))))))))

(ert-deftest emacsvox-aural-ui-voice-editor-feedback-retains-cue ()
  "Common editor announcements retain their cues without starting a voice preview."
  (emacsvox-test--with-aural-tools
    (with-temp-buffer
      (emacsvox-aural-voice-editor-mode)
      (let ((emacsvox-aural-ui-speech-function nil)
            prepared)
        (cl-letf (((symbol-function 'tts-preview-voices)
                   (lambda (&rest _) (ert-fail "Interface cues need normal presentation")))
                  ((symbol-function 'tts-speak)
                   (lambda (text) (setq prepared (emacsvox-aural-prepare-text text)))))
          (emacsvox-aural-ui--speak-feedback "Pitch 5" 'select-object))
        (should (equal prepared "Pitch 5"))
        (should (equal (mapcar #'emacsvox-aural-concrete-action-cue
                               (emacsvox-aural-concrete-plan-before
                                (emacsvox-aural-concrete-plan-at 0 prepared)))
                       '(select-object)))))))

(ert-deftest emacsvox-aural-ui-close-combines-destination-and-draft-warning ()
  "Returning speaks one result and retains the dismissed panel's rule context."
  (emacsvox-test--with-aural-tools
    (save-window-excursion
      (with-temp-buffer
        (let ((destination (current-buffer)) prepared (calls 0))
          (with-temp-buffer
            (emacsvox-aural-interface-mode)
            (setq-local emacsvox-aural-ui-dismiss-warning-function
                        (lambda () "The draft remains unsaved."))
            (cl-letf (((symbol-function 'quit-window)
                       (lambda (&optional _) (set-buffer destination)))
                      ((symbol-function 'tts-speak)
                       (lambda (text)
                         (cl-incf calls)
                         (setq prepared (emacsvox-aural-prepare-text text)))))
              (emacsvox-aural-quit)))
          (should (= calls 1))
          (should (string-match-p (regexp-quote (buffer-name destination)) prepared))
          (should (string-match-p "The draft remains unsaved" prepared))
          (let* ((plan (emacsvox-aural-concrete-plan-at 0 prepared))
                 (context (emacsvox-aural-concrete-plan-context plan)))
            (should (eq (plist-get context :mode) 'emacsvox-aural-interface-mode))
            (should (equal (mapcar #'emacsvox-aural-concrete-action-cue
                                   (emacsvox-aural-concrete-plan-before plan))
                           '(close-object)))))))))

(ert-deftest emacsvox-aural-panel-navigation-uses-hidden-visibility ()
  "Rows contain only their content, while navigation presents visibility cues."
  (emacsvox-test--with-aural-tools
    (emacsvox-aural-register-workflow-provider)
    (with-temp-buffer
      (emacsvox-test--open-rule-panel)
      (should-not (string-match-p "\\b\\(expanded\\|collapsed\\)\\b" (buffer-string)))
      (let (prepared)
        (cl-letf (((symbol-function 'tts-speak)
                   (lambda (text) (setq prepared (emacsvox-aural-prepare-text text)))))
          (emacsvox-aural-editor--panel-speak))
        (let ((plan (emacsvox-aural-concrete-plan-at 0 prepared)))
          (should (eq (plist-get (emacsvox-aural-concrete-plan-context plan) :occasion) 'navigation))
          (should (eq (emacsvox-aural-concrete-action-cue
                       (car (emacsvox-aural-concrete-plan-before plan))) 'close-object)))))))

(ert-deftest emacsvox-aural-editor-panel-back-follows-nested-settings ()
  "q closes the nearest section, keeping sibling sections and the draft intact."
  (emacsvox-test--with-aural-tools
    (with-temp-buffer
      (emacsvox-test--open-rule-panel)
      (emacsvox-aural-editor-edit-rule)
      (dolist (path '((:render :content) (:render :content :voice)))
        (should (emacsvox-aural-editor--panel-goto (list 'field path)))
        (emacsvox-aural-editor-edit-rule))
      (emacsvox-aural-editor--panel-goto '(choice (:render :content :voice) bolden))
      (emacsvox-aural-editor-edit-rule)
      (let ((draft (copy-tree emacsvox-aural-editor-rules)) spoken)
        (cl-letf (((symbol-function 'tts-speak) (lambda (text) (setq spoken text))))
          (call-interactively (key-binding (kbd "q")))
          (should (equal (get-text-property (point) 'emacsvox-aural-editor--field)
                         '(field (:render :content :voice))))
          (should (equal spoken "voice"))
          (should (member '(:render :content) emacsvox-aural-editor--expanded))
          (call-interactively (key-binding (kbd "q")))
          (should (equal (get-text-property (point) 'emacsvox-aural-editor--field)
                         '(field (:render :content))))
          (should (equal spoken "Content"))
          (should (equal emacsvox-aural-editor--expanded '((:match))))
          (call-interactively (key-binding (kbd "q")))
          (should-not emacsvox-aural-editor--panel-rule)
          (should (equal (get-text-property (point) 'emacsvox-aural-editor--field)
                         '(rule authors)))
          (should emacsvox-aural-editor-dirty)
          (should (equal draft emacsvox-aural-editor-rules)))))))

(ert-deftest emacsvox-aural-editor-panel-matching-retains-exclusions-on-reopen ()
  "Rule matching toggles are retained when the panel is closed and reopened."
  (emacsvox-test--with-aural-tools
    (with-temp-buffer
      (emacsvox-test--open-rule-panel)
      (emacsvox-aural-editor-edit-rule)
      (should (emacsvox-aural-editor--panel-goto '(criterion (:states (unread)))))
      (emacsvox-aural-editor-edit-rule)
      (should-not (plist-get (plist-get (car emacsvox-aural-editor-rules) :match) :states))
      (cl-letf (((symbol-function 'yes-or-no-p)
                 (lambda (&rest _) (ert-fail "Closing a panel must keep the draft"))))
        (emacsvox-aural-editor-quit)
        (should (equal (get-text-property (point) 'emacsvox-aural-editor--field)
                       '(field (:match))))
        (emacsvox-aural-editor-quit))
      (should emacsvox-aural-editor-dirty)
      (emacsvox-aural-editor-edit-rule)
      (emacsvox-aural-editor-edit-rule)
      (should (emacsvox-aural-editor--panel-goto '(criterion (:states (unread)))))
      (should (string-match-p "Excluded" (thing-at-point 'line t)))
      (emacsvox-aural-editor-edit-rule)
      (should (equal (plist-get (plist-get (car emacsvox-aural-editor-rules) :match) :states) '(unread))))))

(ert-deftest emacsvox-aural-editor-panel-navigation-visits-expanded-fields ()
  "n and p visit settings and choices while preserving their rule identity."
  (emacsvox-test--with-aural-tools
    (with-temp-buffer
      (emacsvox-test--open-rule-panel)
      (emacsvox-aural-editor-edit-rule)
      (emacsvox-aural-editor-next-rule)
      (should (equal (get-text-property (point) 'emacsvox-aural-editor--field)
                     '(criterion (:role field))))
      (should (= 0 (emacsvox-aural-editor--index-at-point)))
      (emacsvox-aural-editor-previous-rule)
      (should (equal (get-text-property (point) 'emacsvox-aural-editor--field) '(field (:match)))))))

(ert-deftest emacsvox-aural-editor-panel-edits-an-action-field-and-cancels-safely ()
  "Editing an existing action changes just its selected field; quitting preserves it."
  (emacsvox-test--with-aural-tools
    (with-temp-buffer
      (emacsvox-test--open-rule-panel)
      (let ((original (copy-tree (car emacsvox-aural-editor-rules))))
        (dolist (path '((:render :after) (:render :after :append) (:render :after :append 0)))
          (should (emacsvox-aural-editor--panel-goto (list 'field path)))
          (emacsvox-aural-editor-edit-rule))
        (should (emacsvox-aural-editor--panel-goto '(field (:render :after :append 0 :duration))))
        (cl-letf (((symbol-function 'read-number) (lambda (&rest _) 100)))
          (emacsvox-aural-editor-edit-rule))
        (should (equal (car emacsvox-aural-editor-rules)
                       (emacsvox-aural-editor--path-set original '(:render :after :append 0 :duration) 100)))
        (let ((before (copy-tree emacsvox-aural-editor-rules)))
          (cl-letf (((symbol-function 'read-number) (lambda (&rest _) (signal 'quit nil))))
            (condition-case nil (emacsvox-aural-editor-edit-rule) (quit nil)))
          (should (equal before emacsvox-aural-editor-rules)))))))

(ert-deftest emacsvox-aural-editor-designs-one-tone-in-the-working-rule ()
  (emacsvox-test--with-aural-tools
    (with-temp-buffer
      (emacsvox-test--open-rule-panel)
      (require 'emacsvox-tone-editor)
      (let* ((path '(:render :after :append 0))
             (action '(:id custom-tone :kind tone :tone line-empty :anchor object :audio-mode insert))
             (original (emacsvox-aural-editor--path-set (car emacsvox-aural-editor-rules) path action))
             (other (copy-tree (cadr emacsvox-aural-editor-rules)))
             provider saved)
        (setcar emacsvox-aural-editor-rules original)
        (setq emacsvox-aural-editor--expanded (list '(:render :after) '(:render :after :append) path))
        (emacsvox-aural-editor-refresh)
        (should (emacsvox-aural-editor--panel-goto (list 'design-tone path)))
        (cl-letf (((symbol-function 'emacsvox-tone-editor--open)
                   (lambda (_context value) (setq provider value))))
          (emacsvox-aural-editor-edit-rule))
        (let* ((draft (funcall (plist-get provider :read)))
               (new (plist-put (copy-tree draft) :volume 42)))
          (funcall (plist-get provider :apply) draft nil)
          (should (equal original (car emacsvox-aural-editor-rules)))
          (cl-letf (((symbol-function 'emacsvox-aural-preview-play-plan) #'ignore))
            (funcall (plist-get provider :preview) new nil)
            (funcall (plist-get provider :preview) new t))
          (should (equal original (car emacsvox-aural-editor-rules)))
          (cl-letf (((symbol-function 'emacsvox-aural-editor-save) (lambda () (setq saved t))))
            (funcall (plist-get provider :apply) new t))
          (should saved)
          (should (equal (emacsvox-aural-editor--path-value (car emacsvox-aural-editor-rules) path)
                         (append action '(:volume 0.42))))
          (should (equal other (cadr emacsvox-aural-editor-rules)))
          (setcar emacsvox-aural-editor-rules original)
          (should-error (funcall (plist-get provider :apply) new nil) :type 'user-error))))))

(ert-deftest emacsvox-aural-editor-panel-inherit-removes-only-the-voice ()
  "Inherit removes the voice property, retaining volume, space, and surrounding actions."
  (emacsvox-test--with-aural-tools
    (with-temp-buffer
      (emacsvox-test--open-rule-panel)
      (let ((original (copy-tree (car emacsvox-aural-editor-rules))))
        (dolist (path '((:render :content) (:render :content :voice)))
          (emacsvox-aural-editor--panel-goto (list 'field path))
          (emacsvox-aural-editor-edit-rule))
        (emacsvox-aural-editor--panel-goto '(inherit (:render :content :voice)))
        (emacsvox-aural-editor-edit-rule)
        (should (equal (car emacsvox-aural-editor-rules)
                       (emacsvox-aural-editor--path-set original '(:render :content :voice) nil t)))))))

(ert-deftest emacsvox-aural-editor-panel-invalid-match-keeps-the-working-rule ()
  "A toggle that violates semantic dependencies leaves the original rule intact."
  (emacsvox-test--with-aural-tools
    (with-temp-buffer
      (emacsvox-test--open-rule-panel)
      (emacsvox-aural-editor-edit-rule)
      (let ((original (copy-tree emacsvox-aural-editor-rules)))
        (emacsvox-aural-editor--panel-goto '(criterion (:role field)))
        (should-error (emacsvox-aural-editor-edit-rule) :type 'emacsvox-aural-rule-error)
        (should (equal original emacsvox-aural-editor-rules))
        (should-not emacsvox-aural-editor-dirty)))))

(ert-deftest emacsvox-aural-editor-panel-alternative-criterion-replaces-its-value ()
  "Restoring an earlier attribute value replaces its alternative, not other facts."
  (emacsvox-test--with-aural-tools
    (with-temp-buffer
      (emacsvox-test--open-rule-panel)
      (emacsvox-aural-editor-edit-rule)
      (emacsvox-aural-editor--panel-goto '(add-criterion))
      (let ((answers '("field-kind" "tags")))
        (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) (pop answers)))
                  ((symbol-function 'read-string) (lambda (&rest _) (pop answers))))
          (emacsvox-aural-editor-edit-rule)))
      (should (eq (plist-get (plist-get (car emacsvox-aural-editor-rules) :match) :field-kind) 'tags))
      (should (emacsvox-aural-editor--panel-goto '(criterion (:field-kind authors))))
      (emacsvox-aural-editor-edit-rule)
      (let ((match (plist-get (car emacsvox-aural-editor-rules) :match)))
        (should (eq (plist-get match :field-kind) 'authors))
        (should (eq (plist-get match :module) 'notmuch))
        (should (equal (plist-get match :states) '(unread)))))))

(ert-deftest emacsvox-aural-editor-panel-can-edit-roles-and-required-attributes ()
  "The panel retains advanced matching for role changes and template guarantees."
  (emacsvox-test--with-aural-tools
    (let ((rule '(:id example :match (:role field) :render (:content (:voice lighten))))
          (answers '("heading" "requires" "level")))
      (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) (pop answers))))
        (setq rule (emacsvox-aural-editor--panel-add-criterion rule))
        (setq rule (emacsvox-aural-editor--panel-add-criterion rule)))
      (let ((compiled (emacsvox-aural-compile-rule rule 'user)))
        (should (emacsvox-aural-rule-matches-p
                 compiled (emacsvox-aural-normalize-input '(:role heading :level 2))))
        (should-not (emacsvox-aural-rule-matches-p
                     compiled (emacsvox-aural-normalize-input '(:role heading))))))))

(ert-deftest emacsvox-aural-advanced-editor-speaks-full-prompt-context ()
  "Advanced rule prompts identify both the selected rule and requested field."
  (emacsvox-test--with-aural-tools
    (with-temp-buffer
      (emacsvox-aural-scheme-editor-mode)
      (setq
       emacsvox-aural-editor-scope 'session
       emacsvox-aural-editor-target (current-buffer)
       emacsvox-aural-editor-rules
       '((:id directory-rule
          :match (:role filesystem-entry :entry-kind directory)
          :render (:content (:voice bolden)))))
      (emacsvox-aural-editor-refresh)
      (goto-char
       (text-property-any
        (point-min) (point-max)
        emacsvox-aural-editor-rule-index-property 0))
      (emacsvox-aural-editor-edit-rule)
      (emacsvox-aural-editor--panel-goto '(field (:id)))
      (let ((minibuffer-setup-hook nil)
            spoken)
        (cl-letf
            (((symbol-function 'emacsvox-aural-editor--panel-read-value)
              (lambda (_path old)
                (cl-letf (((symbol-function 'minibuffer-prompt)
                           (lambda () "Rule identifier: ")))
                  (run-hooks 'minibuffer-setup-hook))
                old))
             ((symbol-function 'tts-speak)
              (lambda (text) (setq spoken (concat spoken " " text)))))
          (emacsvox-aural-editor-edit-rule))
        (should (string-match-p "directory-rule" spoken))
        (should (string-match-p "voice bolden" spoken))
        (should (string-match-p "Rule identifier" spoken))))))

(ert-deftest emacsvox-aural-advanced-editor-speaks-metadata-prompts ()
  "Advanced metadata prompts identify the fragment and requested field."
  (emacsvox-test--with-aural-tools
    (with-temp-buffer
      (emacsvox-aural-scheme-editor-mode)
      (setq
       emacsvox-aural-editor-scope 'fragment
       emacsvox-aural-editor-target 'navigation-details
       emacsvox-aural-editor-scheme-data
       '(:summary "Navigation details" :rules nil)
       emacsvox-aural-editor-rules nil)
      (let ((minibuffer-setup-hook nil)
            spoken)
        (cl-letf
            (((symbol-function 'read-string)
              (lambda (_prompt initial &rest _)
                (cl-letf (((symbol-function 'minibuffer-prompt)
                           (lambda () "Presentation Option summary: ")))
                  (run-hooks 'minibuffer-setup-hook))
                initial))
             ((symbol-function 'tts-speak)
              (lambda (text) (setq spoken text))))
          (emacsvox-aural-editor-edit-metadata))
        (should (string-match-p "navigation-details" spoken))
        (should (string-match-p "Navigation details" spoken))
        (should (string-match-p "Presentation Option summary" spoken))))))

(ert-deftest emacsvox-aural-editor-voices-follow-active-profile-palette ()
  "Voice choices honor the profile override and explain their ordering."
  (let ((emacsvox-aural-voice-palette-registry
         (make-hash-table :test #'eq))
        (emacsvox-aural-voice-palette-override 'profile-palette))
    (emacsvox-aural-register-voice-palette
     'acss-default :summary "Standard fixture" :entries nil :built-in t)
    (emacsvox-aural-register-voice-palette
     'base-palette
     :summary "Inherited voices"
     :entries '((zeta . voice-bolden) (alpha . voice-lighten)))
    (emacsvox-aural-register-voice-palette
     'profile-palette
     :summary "Profile voices"
     :parent 'base-palette
     :entries '((dired_directory . voice-bolden) (alerts . voice-brighten)))
    (should
     (equal
      (emacsvox-aural-editor-voice-candidates 'zeta)
      '("zeta" "default" "inaudible" "alerts" "dired_directory"
        "alpha")))))

(ert-deftest emacsvox-aural-editor-builds-safe-semantic-speech-template ()
  "The advanced editor builds data-only speech templates."
  (cl-letf
      (((symbol-function 'completing-read)
        (lambda (prompt &rest _)
          (cond
           ((string-match-p "Action kind" prompt) "speech")
           ((string-match-p "Action lifetime" prompt) "inferred")
           ((string-match-p "Speech wording" prompt) "semantic template")
           ((string-match-p "Annotation voice" prompt) "default")
           ((string-match-p "spatial placement" prompt) "unchanged")
           (t (ert-fail (format "Unexpected prompt %s" prompt))))))
       ((symbol-function 'read-string)
        (lambda (prompt &rest _)
          (if (string-match-p "identifier" prompt)
              "heading-level-label"
            "Heading {level}"))))
    (let ((action
           (emacsvox-aural-editor--read-action
            'heading-rule 'before 0)))
      (should
       (equal
        action
        '(:id heading-level-label :kind speech
          :text-template "Heading {level}")))
      (should
       (emacsvox-aural-compile-rule
        (list
         :id 'heading-rule
         :match '(:role heading :requires (level))
         :render (list :before (list action)))
        'user)))))

(ert-deftest emacsvox-aural-editor-toggle-reorder-and-save-session ()
  "The accessible working model toggles, reorders, validates, and commits."
  (emacsvox-test--with-aural-tools
    (let ((first
           '(:id first :match (:role heading)
             :render (:content (:voice bolden))))
          (second
           '(:id second :match (:role heading)
             :render (:content (:voice lighten)))))
      (with-temp-buffer
        (emacsvox-aural-scheme-editor-mode)
        (setq
         emacsvox-aural-editor-scope 'session
         emacsvox-aural-editor-target (current-buffer)
         emacsvox-aural-editor-rules (list first second))
        (emacsvox-aural-editor-refresh)
        (goto-char
         (text-property-any
          (point-min) (point-max)
          emacsvox-aural-editor-rule-index-property 0))
        (emacsvox-aural-editor-toggle-rule)
        (goto-char
         (text-property-any
          (point-min) (point-max)
          emacsvox-aural-editor-rule-index-property 1))
        (emacsvox-aural-editor-move-rule-up)
        (let (spoken)
          (cl-letf (((symbol-function 'tts-speak) (lambda (text) (setq spoken text))))
            (emacsvox-aural-editor-save))
          (should (string-prefix-p "Applied temporarily:" spoken)))
        (should
         (equal
          (mapcar
           (lambda (rule) (plist-get rule :id))
           emacsvox-aural-session-rules)
          '(second first)))
        (should-not (plist-get (cadr emacsvox-aural-session-rules) :enabled))
        (should-not emacsvox-aural-editor-dirty)))))

(ert-deftest emacsvox-aural-editor-saves-personal-feature-fragment ()
  "Fragment scope validates and atomically persists edited rules."
  (emacsvox-test--with-aural-tools
    (let* ((directory (make-temp-file "emacsvox-editor-fragment-" t))
           (emacsvox-aural-schemes-file
            (expand-file-name "schemes.el" directory))
           (data
            '(:schema-version 1
              :id personal-fragment
              :summary "Personal fragment"
              :rules
              ((:id original-fragment-rule
                :match (:role heading)
                :render (:content (:speak t)))))))
      (unwind-protect
          (progn
            (emacsvox-aural-register-feature-fragment
             data :source emacsvox-aural-schemes-file)
            (emacsvox-aural-set-enabled-feature-fragments
             '(personal-fragment))
            (with-temp-buffer
              (emacsvox-aural-scheme-editor-mode)
              (setq
               emacsvox-aural-editor-scope 'fragment
               emacsvox-aural-editor-target 'personal-fragment
               emacsvox-aural-editor-scheme-data (copy-tree data)
               emacsvox-aural-editor-rules
               (copy-tree (plist-get data :rules))
               emacsvox-aural-editor-dirty t)
              (setf
               (plist-get
                (car emacsvox-aural-editor-rules)
                :enabled)
               nil)
              (let (spoken)
                (cl-letf (((symbol-function 'tts-speak) (lambda (text) (setq spoken text))))
                  (emacsvox-aural-editor-save))
                (should (string-match-p "Saved\\|Applied temporarily" spoken))))
            (let* ((entry
                    (emacsvox-aural-feature-fragment-entry
                     'personal-fragment))
                   (saved
                    (car
                     (plist-get
                      (emacsvox-aural-feature-fragment-entry-data entry)
                      :rules))))
              (should-not (plist-get saved :enabled))
              (should
               (equal
                emacsvox-aural-enabled-feature-fragments
                '(personal-fragment))))
            (should (file-exists-p emacsvox-aural-schemes-file)))
        (delete-directory directory t)))))

(ert-deftest emacsvox-aural-editor-saves-to-original-buffer-scope ()
  "Buffer scope applies working rules to the source, not the editor buffer."
  (emacsvox-test--with-aural-tools
    (let ((source (generate-new-buffer " *aural-editor-source*"))
          (rule
           '(:id local
             :match (:role heading)
             :render (:content (:voice bolden)))))
      (unwind-protect
          (with-temp-buffer
            (emacsvox-aural-scheme-editor-mode)
            (setq
             emacsvox-aural-editor-scope 'buffer
             emacsvox-aural-editor-target source
             emacsvox-aural-editor-rules (list rule))
            (let (spoken)
                (cl-letf (((symbol-function 'tts-speak) (lambda (text) (setq spoken text))))
                  (emacsvox-aural-editor-save))
                (should (string-match-p "Saved\\|Applied temporarily" spoken)))
            (should-not emacsvox-aural-buffer-rules)
            (with-current-buffer source
              (should
               (equal
                (plist-get (car emacsvox-aural-buffer-rules) :id)
                'local))))
        (kill-buffer source)))))

(ert-deftest emacsvox-aural-home-training-details-do-not-toggle ()
  "RET reviews training; only the explicit toggle applies a session change."
  (emacsvox-test--with-home-context
    (emacsvox-aural-home--goto 'training)
    (emacsvox-aural-home-activate)
    (should-not emacsvox-aural-training-mode)
    (emacsvox-aural-home-toggle-training)
    (should emacsvox-aural-training-mode)))

(ert-deftest emacsvox-aural-option-actions-reject-collection-edits ()
  "Collection rows do not offer leaf changes or ordering commands."
  (emacsvox-test--with-aural-tools
    (with-temp-buffer
      (emacsvox-aural-feature-fragments-mode)
      (setq tabulated-list-entries
            (list (list '(collection . navigation)
                        ["Navigation" "Collapsed" "Collection" "0" "Valid" "Examples"])))
      (tabulated-list-print)
      (goto-char (point-min))
      (let ((commands (mapcar #'cdr (emacsvox-aural-ui-action-candidates))))
          (should (emacsvox-aural-feature-fragments--action-applicable-p
                   'emacsvox-aural-feature-fragments-toggle-collection))
          (dolist (command '(emacsvox-aural-feature-fragments-edit emacsvox-aural-delete-feature-fragment
                             emacsvox-aural-feature-fragments-preview emacsvox-aural-feature-fragments-toggle
                             emacsvox-aural-feature-fragments-move-up emacsvox-aural-feature-fragments-move-down))
            (should-not (memq command commands)))))))

(ert-deftest emacsvox-aural-ui-offline-manual-retains-source-and-return ()
  "The actual Info task node opens offline and q restores the same source and row."
  (emacsvox-test--with-home-context
    (let ((home (current-buffer)) (position (point)))
      (emacsvox-aural-ui-open-manual)
      (should (derived-mode-p 'Info-mode))
      (should (equal Info-current-node "Aural Home"))
      (should (eq emacsvox-aural-ui-source-buffer source))
      (should (eq (key-binding (kbd "q")) #'emacsvox-aural-ui-help-quit))
      (emacsvox-aural-ui-open-manual)
      (emacsvox-aural-ui-help-quit)
      (should (eq (current-buffer) home))
      (should (= (point) position)))))

(ert-deftest emacsvox-aural-ui-help-links-to-the-originating-task ()
  "Help includes an offline link, and nested visits keep the interface's node."
  (emacsvox-test--with-home-context
    (emacsvox-aural-home-help)
    (pop-to-buffer (help-buffer))
    (goto-char (point-min))
    (search-forward "Read the offline task manual")
    (should (button-at (1- (point))))
    (should (equal (emacsvox-aural-ui--manual-node) "Aural Home"))
    (emacsvox-aural-ui-open-manual)
    (should (equal Info-current-node "Aural Home"))
    (emacsvox-aural-ui-help-quit)
    (should (equal (buffer-name) (help-buffer)))))

(ert-deftest emacsvox-aural-ui-manual-covers-all-task-interfaces ()
  "Task mappings resolve to maintained offline nodes, including the common editor."
  (require 'info)
  (require 'emacsvox-aural-voice-editor)
  (with-temp-buffer
    (Info-mode)
    (dolist (entry emacsvox-aural-ui-manual-nodes)
      (ert-info ((format "Manual node for %s" (car entry)))
        ;; Info follows the indirect table when the manual is split into files.
        (Info-find-node (expand-file-name "emacsvox.info" emacsvox-info-directory)
                        (cdr entry))
        (should (equal Info-current-node (cdr entry))))))
  (with-temp-buffer
    (emacsvox-aural-voice-editor-mode)
    (should (equal (emacsvox-aural-ui--manual-node) "Editing Named Voices"))
    (should (eq (key-binding (kbd "C-c C-i")) #'emacsvox-aural-ui-open-manual))))

(ert-deftest emacsvox-aural-editor-rejects-unresolved-voice-before-save ()
  "The editor rejects nested missing references before writing or applying."
  (emacsvox-test--with-aural-tools
    (with-temp-buffer
      (emacsvox-aural-scheme-editor-mode)
      (setq emacsvox-aural-editor-scope 'personal
            emacsvox-aural-editor-rules
            '((:id missing :match (:role heading)
               :render (:content (:voice (:preset missing-editor-voice :stress 0))))))
      (cl-letf (((symbol-function 'emacsvox-aural-save-user-data)
                 (lambda (&rest _) (ert-fail "Invalid data reached persistence"))))
        (should-error (emacsvox-aural-editor-save) :type 'emacsvox-aural-resource-error)))))

(ert-deftest emacsvox-aural-tools-recent-feedback-row-keeps-voices-and-silence ()
  "Space uses the same recorded voices and mutes as the Content cell."
  (let* ((tts-speaker-process (make-pipe-process :name "review" :noquery t))
         (tts-notify-process tts-speaker-process)
         (tts-program "log-null")
         (tts-quiet nil)
         (emacsvox-use-icons nil)
         (emacsvox-aural-history-record-interface-presentations nil)
         (emacsvox-aural-presentation-history-limit 8)
         (emacsvox-aural-presentation-history nil))
    (unwind-protect
        (cl-letf (((symbol-function 'tts-voice-reset-code) (lambda () "")))
          (with-temp-buffer
            (let ((voice-lock-mode t))
              (emacsvox-aural-submit
               (concat "Alpha " (propertize "Bravo" 'personality 'voice-animate)
                       " " (propertize "Sample" 'personality 'inaudible) " Delta.")
               :module 'core :occasion 'continuous)
              (emacsvox-aural-flush-pending-deliveries tts-speaker-process)))
          (let ((record (car emacsvox-aural-presentation-history)))
            (with-temp-buffer
              (emacsvox-aural-recent-feedback-mode)
              (setq tabulated-list-entries
                    (list (emacsvox-aural-recent-feedback--entry record)))
              (tabulated-list-print)
              (emacsvox-aural-ui-goto-row (emacsvox-aural-presentation-record-id record))
              (dolist (key '("." "SPC"))
                (let* (queued plans
                       (emacsvox-aural--presented-plan-collector
                        (lambda (plan) (push plan plans))))
                  (cl-letf (((symbol-function 'tts--protocol-queue-text)
                             (lambda (text) (push text queued))))
                    (call-interactively (key-binding (kbd key)))
                    (emacsvox-aural-flush-pending-deliveries tts-speaker-process))
                  (let ((words (apply #'concat (nreverse queued))))
                    (should-not (string-search "Sample" words))
                    (should (string-match-p (rx "Alpha Bravo" (+ space) "Delta") words))
                    (when (equal key "SPC")
                      (should (string-search "Delta. Object" words))
                      (should (string-search "Queued at" words))
                      (should-not (string-search "Heard at" words))
                      (should (string-search "Occasion continuous" words))))
                  (let* ((plan (cl-find "Bravo" plans :test #'equal
                                        :key (lambda (item)
                                               (emacsvox-aural-concrete-content-text
                                                (emacsvox-aural-concrete-plan-content item)))))
                         (context (emacsvox-aural-concrete-plan-context (should plan))))
                    (should (eq (emacsvox-aural-concrete-content-voice-request
                                 (emacsvox-aural-concrete-plan-content plan))
                                'animate))
                    (when (equal key "SPC")
                      (should (eq (plist-get (emacsvox-aural-concrete-plan-facts plan) :role)
                                  'aural-interface))
                      (should (equal (emacsvox-aural-concrete-plan-object-id plan)
                                     (list 'recent-feedback (tabulated-list-get-id)))))
                    (should (eq (plist-get context :module) 'aural-tools))
                    (should (eq (plist-get context :occasion) 'navigation))))
                (should (equal emacsvox-aural-presentation-history (list record)))))))
      (delete-process tts-speaker-process))))

(ert-deftest emacsvox-aural-tools-retained-content-on-ordinary-lines ()
  "Line review in each feedback view keeps deliberate emphasis and silence."
  (require 'emacsvox-test-speech)
  (require 'emacsvox-aural-change-feedback)
  (let ((emacsvox-aural-history-record-interface-presentations nil)
        (emacsvox-aural-presentation-history-limit 8)
        (emacsvox-aural-ui--inhibit-opening-feedback t)
        record)
    (emacsvox-test--command-output
     (lambda ()
       (interactive)
       (let ((voice-lock-mode t))
         (emacsvox-aural-submit
          (concat "Green " (propertize "Apples" 'personality 'voice-animate)
                  " " (propertize "Limes" 'personality 'inaudible))
          :module 'core :occasion 'continuous)
         (emacsvox-aural-flush-pending-deliveries tts-speaker-process)
         (setq record (car emacsvox-aural-presentation-history)))))
    (should record)
    (cl-labels
        ((read-at
          (word)
          (goto-char (point-min))
          (should (search-forward word nil t))
          (let* ((voice-lock-mode t)
                 (emacsvox-aural-history-record-interface-presentations t)
                 (out (emacsvox-test--command-output 'emacsvox-speak-line))
                 (wire (car out))
                 (plans (emacsvox-aural-presentation-record-effective-plans
                         (car (read (nth 2 out))))))
            (should-not (string-search "Limes" wire))
            (when (equal word "Apples")
              (should (string-search "Apples" wire))
              (should
               (cl-some
                (lambda (plan)
                  (let ((content (emacsvox-aural-concrete-plan-content plan)))
                    (and (eq 'animate (emacsvox-aural-concrete-content-voice-request content))
                         (equal "Apples" (emacsvox-aural-concrete-content-text content)))))
                plans)))))
         (review ()
           (read-at "Apples")
           (read-at "Limes")))
      (with-temp-buffer
        (emacsvox-aural-recent-feedback-mode)
        (let ((emacsvox-aural-presentation-history (list record)))
          (emacsvox-aural-recent-feedback-refresh))
        (review))
      (with-temp-buffer
        (emacsvox-aural-feedback-details-mode)
        (setq emacsvox-aural-feedback-details--record record
              emacsvox-aural-feedback-details--expanded
              (emacsvox-aural-feedback-details--groups record))
        (emacsvox-aural-feedback-details--render)
        (review))
      (save-window-excursion
        (let ((editor (emacsvox-aural-change-feedback record)))
          (unwind-protect
              (with-current-buffer editor (review))
            (kill-buffer editor)))))))

(ert-deftest emacsvox-aural-tools-fully-muted-feedback-keeps-its-label ()
  "Keep deliberate muting separate from inspecting a suppression rule."
  (require 'emacsvox-test-speech)
  (dolist (voice '(inaudible default))
    (let* ((emacsvox-aural-history-record-interface-presentations nil)
           (emacsvox-aural-presentation-history-limit 8)
           (content (emacsvox-aural--make-concrete-content
                     :speak nil :voice-request voice :text "Limes"))
           (plan (emacsvox-aural--make-concrete-plan
                  :context (emacsvox-aural-capture-context 'core 'navigation)
                  :facts '(:role field) :content content))
           (emacsvox-aural-presentation-history nil))
      (emacsvox-aural-record-presentation plan)
      (with-temp-buffer
        (emacsvox-aural-recent-feedback-mode)
        (emacsvox-aural-recent-feedback-refresh)
        (should (string-search "Limes" (buffer-string)))
        (dolist (key '("." "SPC"))
          (let ((wire (car (emacsvox-test--command-output (key-binding (kbd key))))))
            (should (string-search "Content suppressed" wire))
            (should (eq (eq voice 'default) (and (string-search "Limes" wire) t)))))))))

(ert-deftest emacsvox-aural-tools-recent-feedback-one-review-per-entry ()
  "Recording interface speech keeps the reviewed object in a short history."
  (let* ((tts-speaker-process (make-pipe-process :name "interface" :noquery t))
         (tts-notify-process tts-speaker-process)
         (tts-program "log-null") (tts-quiet nil) (emacsvox-use-icons nil)
         (emacsvox-aural-history-record-interface-presentations t)
         (emacsvox-aural-presentation-history-limit 3)
         (emacsvox-aural-presentation-history nil))
    (unwind-protect
        (cl-letf (((symbol-function 'tts-voice-reset-code) (lambda () "")))
          (with-temp-buffer
            (let ((voice-lock-mode t))
              (emacsvox-aural-submit
               (concat "An " (propertize "important" 'personality 'voice-animate)
                       " detail.")
               :module 'core :occasion 'continuous)
              (emacsvox-aural-flush-pending-deliveries tts-speaker-process)))
          (let ((source (car emacsvox-aural-presentation-history)) ids)
            (with-temp-buffer
              (emacsvox-aural-recent-feedback-mode)
              (emacsvox-aural-recent-feedback-refresh)
              (dolist (key '("." "SPC"))
                (call-interactively (key-binding (kbd key)))
                (emacsvox-aural-flush-pending-deliveries tts-speaker-process)
                (should (eq (emacsvox-aural-recent-feedback--record) source))
                (let* ((entry (car emacsvox-aural-presentation-history))
                       (id (emacsvox-aural-presentation-record-transaction-id entry))
                       (runs (emacsvox-aural-presentation-record-runs entry)))
                  (should (string-search "An important detail."
                                         (mapconcat #'cadr runs "")))
                  (should (and (natnump id) (not (member id ids))))
                  (push id ids)
                  (should (= (length emacsvox-aural-presentation-history)
                             (1+ (length ids)))))))))
      (delete-process tts-speaker-process))))

(provide 'emacsvox-aural-tools-tests)
;;; emacsvox-aural-tools-tests.el ends here
